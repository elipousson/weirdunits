#' Convert a Wikidata unit label to a udunits-compatible string
#'
#' Handles the "square ", "cubic " prefixes and "X per Y" labels, see
#' <https://www.wikidata.org/wiki/Wikidata:Units>.
#'
#' @param label A single unit label, e.g. "square kilometre" or "metre per
#'   second".
#' @returns A single string, e.g. "kilometre^2" or "metre/second".
#' @noRd
wikidata_unit_string <- function(label) {
  parts <- stringr::str_split_1(label, " per ")

  parts <- dplyr::case_when(
    stringr::str_detect(parts, "^square ") ~
      paste0(stringr::str_remove(parts, "^square "), "^2"),
    stringr::str_detect(parts, "^cubic ") ~
      paste0(stringr::str_remove(parts, "^cubic "), "^3"),
    .default = parts
  )

  paste(parts, collapse = "/")
}

#' Create a units object from a Wikidata amount and unit label
#'
#' @param amount Amount as a number.
#' @param label Wikidata unit label. If `NA`, `NA` is returned.
#' @returns A [units::units] object, or `NA` (with a warning) if `label` is not
#'   recognized by udunits.
#' @noRd
as_wikidata_units <- function(amount, label, call = rlang::caller_env()) {
  if (is.na(label)) {
    return(NA)
  }

  unit <- wikidata_unit_string(label)

  tryCatch(
    units::as_units(amount, unit),
    error = function(cnd) {
      # udunits can list the same unparsed symbol thousands of times, so the
      # cause is shortened rather than passed on as `parent`.
      cause <- stringr::str_trunc(rlang::cnd_message(cnd), 150)

      cli::cli_warn(
        c(
          "!" = "Can't convert unit label {.val {label}} to a {.cls units} object.",
          "x" = "{cause}",
          "i" = "Returning {.code NA}. Use {.fn install_weird_unit} to define it first."
        ),
        call = call
      )
      NA
    }
  )
}
