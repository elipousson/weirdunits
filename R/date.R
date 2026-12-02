#' Convert Wikidata times to messy dates
#'
#' Wikidata stores each date as a timestamp with a *precision*: "1886" is saved
#' as `+1886-00-00T00:00:00Z` with year precision, not as 1 January 1886.
#' `as_weird_date()` converts these values to [messydates::mdate] vectors, which
#' use the Extended Date/Time Format (EDTF) to keep that imprecision, and can
#' hold dates before the common era that [base::Date] handles awkwardly.
#'
#' @section Supported precisions:
#' | Wikidata precision | Example | Result |
#' |---|---|---|
#' | `11` (day) | `+1887-05-12T00:00:00Z` | `"1887-05-12"` |
#' | `10` (month) | `+1887-05-00T00:00:00Z` | `"1887-05"` |
#' | `9` (year) | `+1886-00-00T00:00:00Z` | `"1886"` |
#' | `8` (decade) | `+1889-00-00T00:00:00Z` | `"188X"` |
#' | `7` (century) | `+1601-00-00T00:00:00Z` | `"1601..1700"` |
#'
#' Wikidata's Nth century is the years (N - 1) * 100 + 1 to N * 100, so it is
#' returned as a range rather than as `"17XX"`, which would mean 1700 to 1799.
#' The year stored with a decade or century can be any year in it.
#'
#' Coarser precisions (millennium and up), unknown values, and years outside
#' -9999 to 9999 are returned as `NA` with a warning.
#'
#' @section Years before the common era:
#' Wikidata has no year 0, so `-0044` is 44 BCE. EDTF uses astronomical
#' numbering, where 44 BCE is `-0043` and 1 BCE is `0000`. `as_weird_date()`
#' makes that shift for you. Decades and centuries before the common era are not supported.
#'
#' @section Calendars:
#' Wikidata dates may be in the Julian or proleptic Gregorian calendar.
#' Values are **not** converted between calendars, so a Julian date at day or
#' month precision is returned as written, with a warning.
#'
#' @param x A character vector of Wikidata times, such as
#'   `"+1886-00-00T00:00:00Z"`.
#' @param precision An integer vector of Wikidata precisions (0 to 14), the same
#'   length as `x` or length 1.
#' @param calendar Optional. A character vector of Wikidata calendar model URLs
#'   or IDs (`"Q1985727"` for Gregorian, `"Q1985786"` for Julian), the same
#'   length as `x` or length 1.
#' @returns A [messydates::mdate] vector the same length as `x`.
#' @seealso [as_weird_duration()] for lengths of time.
#' @examplesIf rlang::is_installed("messydates")
#' as_weird_date("+1886-00-00T00:00:00Z", precision = 9)
#'
#' # 44 BCE
#' as_weird_date("-0044-03-15T00:00:00Z", precision = 11)
#' @export
as_weird_date <- function(x, precision, calendar = NULL) {
  call <- rlang::current_env()
  rlang::check_installed("messydates")

  messydates::as_messydate(
    wikidata_time_to_edtf(x, precision, calendar, call = call)
  )
}

#' Convert Wikidata times to EDTF strings
#'
#' The conversion behind [as_weird_date()], which doesn't need messydates.
#' @inheritParams as_weird_date
#' @returns A character vector of EDTF dates the same length as `x`.
#' @noRd
wikidata_time_to_edtf <- function(
  x,
  precision,
  calendar = NULL,
  call = rlang::caller_env()
) {
  if (!is.character(x)) {
    cli::cli_abort(
      "{.arg x} must be a character vector, not {.obj_type_friendly {x}}.",
      call = call
    )
  }

  n <- length(x)

  precision <- recycle_arg(precision, n, "precision", call)
  calendar <- if (is.null(calendar)) {
    rep(NA_character_, n)
  } else {
    recycle_arg(as.character(calendar), n, "calendar", call)
  }

  pattern <- "^([+-]?)([0-9]{4,})-([0-9]{2})-([0-9]{2})T"
  parts <- stringr::str_match(x, pattern)

  bad_format <- !is.na(x) & is.na(parts[, 1])
  if (any(bad_format)) {
    cli::cli_abort(
      c(
        "{.arg x} must contain Wikidata times like {.val +1886-00-00T00:00:00Z}.",
        "x" = "Can't read {.val {utils::head(x[bad_format], 3)}}."
      ),
      call = call
    )
  }

  sign <- parts[, 2]
  year <- as.numeric(parts[, 3])
  month <- parts[, 4]
  day <- parts[, 5]

  # Wikidata has no year 0: -0001 is 1 BCE, which EDTF calls year 0
  bce <- sign %in% "-"
  year[bce] <- year[bce] - 1

  unsupported <- !is.na(x) &
    (!precision %in% 7:11 |
      year > 9999 |
      (bce & precision %in% 7:8) |
      # Wikidata has placeholder values like +0000-00-00 at century precision
      (!bce & year == 0 & precision == 7))

  if (any(unsupported)) {
    cli::cli_warn(
      c(
        "Can't convert {sum(unsupported)} Wikidata time{?s} to a messy date.",
        "i" = "Supported: day to century precision, for years from -9999 to 9999 (decades and centuries from year 1 CE).",
        "i" = "Returning {.code NA} for the affected values."
      ),
      class = "weirdunits_unsupported_precision",
      call = call
    )
  }

  year_chr <- dplyr::if_else(
    bce,
    sprintf("-%04d", as.integer(year)),
    sprintf("%04d", as.integer(year))
  )
  # BCE years became negative above; 1 BCE is year 0
  year_chr[bce & year == 0] <- "0000"

  edtf <- dplyr::case_when(
    unsupported | is.na(x) ~ NA_character_,
    precision == 11 ~ paste(year_chr, month, day, sep = "-"),
    precision == 10 ~ paste(year_chr, month, sep = "-"),
    precision == 9 ~ year_chr,
    precision == 8 ~ paste0(substr(year_chr, 1, 3), "X"),
    precision == 7 ~ sprintf(
      "%04d..%04d",
      as.integer((ceiling(year / 100) - 1) * 100 + 1),
      as.integer(ceiling(year / 100) * 100)
    )
  )

  julian <- !is.na(edtf) &
    precision >= 10 &
    stringr::str_detect(calendar, "Q1985786$") %in% TRUE

  if (any(julian)) {
    cli::cli_warn(
      c(
        "{sum(julian)} date{?s} {?is/are} in the Julian calendar.",
        "i" = "Values are returned as written, without converting to the Gregorian calendar."
      ),
      class = "weirdunits_julian_calendar",
      call = call
    )
  }

  edtf
}

# TODO: Replace recycle_arg w/ vctrs::vec_recycle if possible

#' @noRd
recycle_arg <- function(arg, n, name, call) {
  if (length(arg) == 1L) {
    return(rep(arg, n))
  }

  if (length(arg) != n) {
    cli::cli_abort(
      "{.arg {name}} must have length 1 or the same length as {.arg x} ({n}), not {length(arg)}.",
      call = call
    )
  }

  arg
}
