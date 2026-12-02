#' Convert Wikidata durations to lubridate durations
#'
#' Wikidata records many lengths of time, such as the half-life of an isotope
#' or the gestation period of an animal (see `wikidata_quantity_property`, where
#' `lubridate_class` is `"Duration"`). `as_weird_duration()` converts them to
#' [lubridate::duration()] objects, which can be added to dates and times or
#' used to [define a unit][install_weird_unit()].
#'
#' A Duration is an exact number of seconds, so it is what Wikidata amounts
#' convert to. A lubridate Period, such as "3 months", has no fixed length and
#' isn't supported.
#'
#' @section How units are converted:
#' If `x` is the `properties` tibble from [tw_get_qualified_property()],
#' each amount is converted using Wikidata's own "conversion to SI unit"
#' ([unit_property]`$conversion_to_SI_unit`) for its unit, e.g. 86,400 seconds
#' for a day. Wikidata has no conversion for a year or month because their length
#' varies, so those use lubridate's definitions ([lubridate::dyears()] and
#' [lubridate::dmonths()]), and any other unit without a conversion is converted
#' by udunits if it is a unit of time.
#'
#' If `x` is a [units][units::as_units] object (for example the
#' `unit_value` column), it is converted by udunits, which doesn't need to
#' request anything from Wikidata, but may define a year or month differently
#' than Wikidata does.
#'
#' @param x One of:
#'   - the `properties` tibble from [tw_get_qualified_property()], which needs
#'     the `value`, `unit`, and `unit_label` columns
#'   - a `units` object with a unit of time
#'   - a list of `units` objects, such as the `unit_value` column. `NA` elements
#'     are kept as `NA`.
#' @returns A [lubridate::Duration-class] vector the same length as the number of
#'   rows or elements of `x`. Values that can't be converted are `NA`, with a
#'   warning.
#' @seealso [install_weird_unit()], which accepts a single Duration as `def`.
#' @examplesIf rlang::is_installed("lubridate")
#' as_weird_duration(units::as_units(2, "hours"))
#'
#' # Use a duration to define a unit of time
#' gestation <- as_weird_duration(units::as_units(9, "months"))
#' install_weird_unit("Human gestation", def = gestation, symbol_fmt = "full")
#' units::set_units(units::as_units(1, "year"), "Human_gestation", mode = "standard")
#' @export
as_weird_duration <- function(x) {
  call <- rlang::current_env()
  rlang::check_installed("lubridate")

  seconds <- if (is.data.frame(x)) {
    statement_seconds(x, call = call)
  } else if (inherits(x, "units")) {
    units_seconds(x, call = call)
  } else if (is.list(x)) {
    vapply(
      x,
      \(element) {
        if (
          is.null(element) || (!inherits(element, "units") && is.na(element))
        ) {
          return(NA_real_)
        }
        units_seconds(element, call = call)
      },
      numeric(1)
    )
  } else {
    cli::cli_abort(
      c(
        "{.arg x} must be a {.cls units} object, a list of them, or the {.code properties} tibble from {.fn tw_get_qualified_property}, not {.obj_type_friendly {x}}.",
        "i" = "A {.cls Duration} or {.cls Period} is already a lubridate object."
      ),
      call = call
    )
  }

  lubridate::dseconds(seconds)
}

#' Is a units object a unit of time?
#'
#' udunits treats a unit and its reciprocal as convertible (hertz and seconds),
#' so this checks that dividing by a second is dimensionless instead.
#' @noRd
is_time_units <- function(x) {
  ratio <- x / units::as_units(1, "s")
  units::ud_are_convertible(units::deparse_unit(ratio), "1")
}

#' @noRd
units_seconds <- function(x, call = rlang::caller_env()) {
  not_time <- !purrr::map_lgl(seq_along(x), \(i) is_time_units(x[[i]]))

  if (any(not_time)) {
    cli::cli_warn(
      c(
        "{.arg x} has {sum(not_time)} value{?s} not in a unit of time.",
        "i" = "Returning {.code NA} for the affected values."
      ),
      class = "weirdunits_not_duration",
      call = call
    )
  }

  seconds <- rep(NA_real_, length(x))

  if (!all(not_time)) {
    seconds[!not_time] <- as.numeric(
      units::set_units(x[!not_time], "s", mode = "standard")
    )
  }

  seconds
}

#' Convert the statements of a property to seconds
#' @param x Tibble with `value`, `unit`, and `unit_label` columns.
#' @noRd
statement_seconds <- function(x, call = rlang::caller_env()) {
  missing_columns <- setdiff(c("value", "unit", "unit_label"), names(x))

  if (length(missing_columns) > 0) {
    cli::cli_abort(
      c(
        "{.arg x} must have the column{?s} {.val {missing_columns}}.",
        "i" = "Use the {.code properties} tibble from {.fn tw_get_qualified_property}."
      ),
      call = call
    )
  }

  rlang::check_installed(c("tidywikidatar", "httr2"), call = call)

  units <- unique(x[["unit"]][!is.na(x[["unit"]])])
  per_second <- purrr::map_dbl(
    rlang::set_names(units),
    \(unit) {
      wikidata_unit_seconds(unit, x[["unit_label"]][match(unit, x[["unit"]])])
    }
  )

  factor <- unname(per_second[x[["unit"]]])
  failed <- !is.na(x[["unit"]]) & is.na(factor)

  if (any(failed)) {
    cli::cli_warn(
      c(
        "Can't convert {sum(failed)} value{?s} to a duration.",
        "x" = "Not a unit of time: {.val {unique(x[['unit_label']][failed])}}.",
        "i" = "Returning {.code NA} for the affected values."
      ),
      class = "weirdunits_not_duration",
      call = call
    )
  }

  as.numeric(x[["value"]]) * factor
}

#' Get the length of a Wikidata unit of time in seconds
#'
#' Uses the unit's "conversion to SI unit" statement. Wikidata has none for
#' units whose length varies (a year, a month), so lubridate's definitions are
#' used for those, and udunits for anything else that is a unit of time.
#' @param unit Wikidata ID of the unit, e.g. `"Q573"`.
#' @param label English label of the unit.
#' @returns Seconds as a number, or `NA` if `unit` isn't a unit of time.
#' @noRd
wikidata_unit_seconds <- function(unit, label) {
  item <- get_wikidata_item(unit)
  conversion <- parse_quantity_statements(
    item[["claims"]][["P2370"]],
    unit,
    "P2370"
  )

  if (nrow(conversion) > 0) {
    # Wikidata's second is Q11574. A conversion to another SI unit (e.g. a
    # hertz to 1/s) means this isn't a unit of time.
    if (identical(conversion[["unit"]][[1]], "Q11574")) {
      return(as.numeric(conversion[["amount"]][[1]]))
    }

    return(NA_real_)
  }

  if (identical(label, "year")) {
    return(as.numeric(lubridate::dyears(1)))
  }

  if (identical(label, "month")) {
    return(as.numeric(lubridate::dmonths(1)))
  }

  parsed <- suppressWarnings(as_wikidata_units(1, label))

  if (inherits(parsed, "units") && is_time_units(parsed)) {
    return(as.numeric(units::set_units(parsed, "s", mode = "standard")))
  }

  NA_real_
}
