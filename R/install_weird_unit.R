#' Install a weird unit
#'
#' [install_weird_unit()] is a wrapper for [units::install_unit()] with some
#' small convenience features: `name` is cleaned up so that udunits can parse
#' it again, a `symbol` is made for you if you don't supply one, and `def` can
#' be a `units` object.
#'
#' [units::install_unit()] accepts names and symbols that can't be used
#' afterwards. udunits reads `"^"`, `"/"`, `"-"`, and spaces as operators and a
#' trailing digit as an exponent (`"m2"` is `m^2`), so a unit named
#' `"Route 66"` or `"St. Paul's"` installs without error but then fails in
#' [units::set_units()]. To avoid this, [install_weird_unit()] cleans up `name`
#' and checks `symbol`.
#'
#' Installed units are added to the udunits database for the current R session
#' only. They are not saved and have to be installed again in each new session.
#' udunits also won't install two units with exactly the same definition, so
#' defining a second unit as, for example, `"1 m"` fails if another unit
#' already has that definition.
#'
#' @param name Name(s) for the unit, e.g. `"Horse length"`. Each run of
#'   characters other than letters, digits, and underscores is replaced with a
#'   single underscore, and an underscore is added before a leading digit and
#'   after a trailing digit. `"Horse length"` can then be used as
#'   `"Horse_length"` and `"Route 66"` as `"Route_66_"`. Letters outside
#'   Latin-1, such as an "O" with a macron, can't be parsed by udunits and are replaced too. See
#'   [units::install_unit()] for details.
#' @param symbol Symbol(s) for the unit. Symbols you supply are not changed.
#'   They can only contain letters, digits, and underscores, and can't start or
#'   end with a digit, or an error is thrown with a suggested fix. If `NULL`,
#'   `symbol_fmt` decides what to do.
#' @param def Definition of the unit. Either a string such as `"8 ft"` or a
#'   single `units` value such as
#'   `units::as_units(8, "ft")`, which is converted to a string by combining the
#'   value and the unit, or a single lubridate Duration (see
#'   [as_weird_duration()]), which is defined in seconds. Use `character(0)` to
#'   install a new base unit.
#' @param symbol_fmt What to do when `symbol` is `NULL`. Ignored if `symbol` is
#'   supplied. The symbol is what `units` prints after a value, so this also
#'   controls how converted values look. One of:
#'   - `"abbreviated"` (default): remove vowels (including `y`), `%`
#'     characters, and spaces from `name`, so `"Horse length"` becomes
#'     `"Hrs_lngth"`. If nothing is left (e.g. `"Aeiou"`), a message is shown
#'     and the unit is installed without a symbol.
#'   - `"full"`: use the sanitized name, so `"Horse length"` becomes
#'     `"Horse_length"`.
#'   - `"required"`: throw an error. Use this to make sure every unit you
#'     install has a symbol you chose.
#'   - `"none"`: install the unit without a symbol.
#'
#' @returns Invisibly, the sanitized `name` that the unit was installed under.
#' @examples
#' install_weird_unit("Horse length", def = "8 ft")
#'
#' units::set_units(units::as_units(1, "km"), "Horse_length")
#'
#' # Print converted values with the full name instead of an abbreviation
#' install_weird_unit("Bus length", def = "12 m", symbol_fmt = "full")
#'
#' units::set_units(units::as_units(1, "km"), "Bus_length")
#'
#' # Use a units object as the definition
#' install_weird_unit(
#'   "Football field",
#'   symbol = "ftbl",
#'   def = units::as_units(100, "yd")
#' )
#' @export
install_weird_unit <- function(
  name = character(0),
  symbol = NULL,
  def = character(0),
  symbol_fmt = c("abbreviated", "full", "required", "none")
) {
  call <- rlang::current_env()
  symbol_fmt <- rlang::arg_match(symbol_fmt, error_call = call)
  name <- name %||% character(0)

  if (!is.character(name) || anyNA(name)) {
    cli::cli_abort(
      "{.arg name} must be a character vector without missing values, not {.obj_type_friendly {name}}.",
      call = call
    )
  }

  def <- weird_unit_def(def, call = call)
  name <- weird_unit_name(name)

  if (is.null(symbol)) {
    symbol <- weird_unit_default_symbol(name, symbol_fmt, call = call)
  } else {
    check_weird_unit_symbol(symbol, call = call)
  }

  tryCatch(
    units::install_unit(
      name = name,
      symbol = symbol,
      def = def
    ),
    error = function(cnd) {
      cli::cli_abort(
        c(
          "Can't install the unit {.val {name}}.",
          "i" = "Units must have a unique name and symbol, and a definition that isn't already used by another unit."
        ),
        parent = cnd,
        call = call
      )
    }
  )

  invisible(name)
}

#' Make a name that udunits accepts
#' @param name Character vector.
#' @noRd
weird_unit_name <- function(name) {
  name |>
    stringr::str_replace_all(weird_unit_invalid_chars, "_") |>
    weird_unit_pad_digits()
}

# Letters (ASCII and Latin-1), digits, and underscores are the only characters
# that can be used in a unit name or symbol and parsed again by udunits.
# Anything else, such as spaces, "%", "^", "/", "-", ".", "'" or "(", is read as
# an operator or can't be parsed, even though `units::install_unit()` accepts
# it. Letters outside Latin-1 (e.g. "O" with a macron) can't be parsed either.
weird_unit_invalid_chars <- "[^A-Za-z0-9_\\x{C0}-\\x{D6}\\x{D8}-\\x{F6}\\x{F8}-\\x{FF}]+"

#' Add underscores around leading and trailing digits
#'
#' udunits reads a trailing digit as an exponent ("m2" is m^2) and can't parse a
#' leading digit, so "Route_66" has to become "Route_66_".
#' @param x Character vector.
#' @noRd
weird_unit_pad_digits <- function(x) {
  x |>
    stringr::str_replace("^(?=[0-9])", "_") |>
    stringr::str_replace("(?<=[0-9])$", "_")
}

#' Check that user-supplied symbols can be parsed by udunits
#' @param symbol Character vector.
#' @param call Passed to [cli::cli_abort()].
#' @noRd
check_weird_unit_symbol <- function(symbol, call = rlang::caller_env()) {
  if (!is.character(symbol) || anyNA(symbol)) {
    cli::cli_abort(
      "{.arg symbol} must be {.code NULL} or a character vector without missing values, not {.obj_type_friendly {symbol}}.",
      call = call
    )
  }

  fixed <- weird_unit_name(symbol)
  invalid <- symbol != fixed | !nzchar(symbol)

  if (any(invalid)) {
    cli::cli_abort(
      c(
        "Can't use {.val {symbol[invalid]}} as a {.arg symbol}.",
        "x" = "A symbol can only contain letters, digits, and underscores, and can't start or end with a digit. udunits reads a trailing digit as an exponent, so {.val tw6} means {.code tw^6}.",
        "i" = "Did you mean {.val {fixed[invalid]}}?"
      ),
      call = call
    )
  }

  invisible(symbol)
}

#' Make a symbol for a unit installed without one
#' @param name Sanitized name, see `weird_unit_name()`.
#' @param symbol_fmt One of the `symbol_fmt` values of [install_weird_unit()].
#' @param call Passed to [cli::cli_abort()].
#' @returns Character vector to use as `symbol`, possibly `character(0)`.
#' @noRd
weird_unit_default_symbol <- function(
  name,
  symbol_fmt,
  call = rlang::caller_env()
) {
  switch(
    symbol_fmt,
    required = cli::cli_abort(
      c(
        "{.arg symbol} is required when {.code symbol_fmt = \"required\"}.",
        "i" = "Supply a symbol for {.val {name}}, or use a different {.arg symbol_fmt}."
      ),
      call = call
    ),
    none = character(0),
    full = name,
    abbreviated = {
      symbol <- weird_unit_symbol(name)

      if (length(symbol) > 0 && !all(nzchar(symbol))) {
        cli::cli_inform(
          c(
            "i" = "Can't abbreviate {.val {name}} to a symbol, installing without one.",
            "*" = "Supply {.arg symbol} or use {.code symbol_fmt = \"full\"}."
          )
        )
        symbol <- character(0)
      }

      symbol
    }
  )
}

#' Make a symbol by removing vowels, "y", "%", and spaces from a name
#' @param name Character vector.
#' @returns Character vector the same length as `name`. Elements are `""` when
#'   nothing is left.
#' @noRd
weird_unit_symbol <- function(name) {
  symbol <- stringr::str_remove_all(name, "(?i)[aeiouy%]|[:space:]")

  # Removing vowels can expose a digit at the start, e.g. "A1b" -> "1b".
  dplyr::if_else(nzchar(symbol), weird_unit_pad_digits(symbol), symbol)
}

#' Convert a unit definition to a string
#' @param def A string, `character(0)`, or a single units value.
#' @param call Passed to [cli::cli_abort()].
#' @noRd
weird_unit_def <- function(def, call = rlang::caller_env()) {
  if (inherits(def, "units")) {
    if (length(def) != 1 || is.na(def)) {
      cli::cli_abort(
        "{.arg def} must be a single, non-missing {.cls units} value, not a vector of length {length(def)}.",
        call = call
      )
    }

    # `attr()` partial matches by default, so be explicit about the attribute.
    return(paste(
      as.character(unclass(def)),
      as.character(attr(def, "units", exact = TRUE))
    ))
  }

  # lubridate is only suggested, so the classes are checked by name.
  if (inherits(def, "Period")) {
    cli::cli_abort(
      c(
        "{.arg def} can't be a {.cls Period}, which has no fixed length.",
        "i" = "Use a {.cls Duration}, e.g. from {.fn as_weird_duration}."
      ),
      call = call
    )
  }

  if (inherits(def, "Duration")) {
    if (length(def) != 1 || is.na(def)) {
      cli::cli_abort(
        "{.arg def} must be a single, non-missing {.cls Duration}, not a vector of length {length(def)}.",
        call = call
      )
    }

    return(paste(as.character(as.numeric(def)), "s"))
  }

  if (!is.character(def) || length(def) > 1 || anyNA(def)) {
    cli::cli_abort(
      "{.arg def} must be a single string, a single {.cls units} or {.cls Duration} value, or {.code character(0)}, not {.obj_type_friendly {def}}.",
      call = call
    )
  }

  def
}
