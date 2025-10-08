#' Install a weird units
#'
#' [install_weird_unit()] is a wrapper for [units::install_unit()] with some
#' small convenience features.
#'
#' @param name Name(s) for unit. See [units::install_unit()] for details.
#' @param symbol If `NULL`, `symbol` is set to match name without vowels, spaces
#'  or "%" characters.
#' @param def If a `units` object is supplied the def value and unit attribute
#' are combined.
#' @export
install_weird_unit <- function(
  name = character(0),
  symbol = NULL,
  def = character(0),
  def_fmt = c("short", "")
) {
  if (length(def) == 1 && inherits(def, "units")) {
    def <- paste(def, attr(def, "unit"))
  }

  name <- stringr::str_replace_all(name, "[:space:]", "_")

  if (is.null(symbol) && !is.null(name) && length(name) > 0) {
    symbol <- stringr::str_remove_all(name, "a|e|i|o|u|y|%|[:space:]")
  }

  units::install_unit(
    name = name,
    symbol = symbol %||%
      character(0),
    def = def
  )
}
