#' Wikidata properties that take a unit
#'
#' A named list of Wikidata property IDs for quantity properties that are
#' commonly useful for defining or comparing units. Pass an element to the
#' `property_id` argument of [tw_get_qualified_property()].
#'
#' Most of these properties are physical dimensions that [units::as_units()]
#' can parse (e.g. `height`, `area`, `mass`). A few are not:
#'
#' - `budget` and `capital_cost` use currencies as units.
#' - `maximum_capacity` uses countable things (e.g. "human", "bed", "passenger")
#'   as units.
#' - `conversion_to_SI_unit` is the property used on a *unit* item to give its
#'   value in SI units, which is what [install_weird_unit()] needs for items
#'   such as a horse length.
#'
#' Property labels and allowed units were last checked against Wikidata on
#' 2026-12-01. The script that builds this object is in
#' `data-raw/unit_property.R`. Every ID here is also a row in
#' [wikidata_quantity_property], which describes a much wider set of
#' properties and can be used to find more.
#'
#' @format A named list of 14 character strings, each a Wikidata property ID
#'   (e.g. `"P2048"`). The names are the lower-case, underscore-separated
#'   property labels, e.g. `height`, `elevation_above_sea_level`. Use
#'   `names(unit_property)` for the full set.
#' @source <https://www.wikidata.org/wiki/Wikidata:List_of_properties>
#' @examples
#' unit_property$height
#'
#' unit_property[c("length", "width")]
"unit_property"

#' Wikidata quantity and time properties
#'
#' A reference table of every Wikidata property with a Quantity or Time
#' datatype, classified by the kind of value it holds. [unit_property] is a
#' curated subset. Use this table to find other properties that could be used
#' with [tw_get_qualified_property()] or to define a unit with
#' [install_weird_unit()].
#'
#' ## Kinds
#'
#' `kind` is worked out from each property's "allowed units" constraint on
#' Wikidata, not from its label:
#'
#' - `"physical"`: the allowed units are a physical dimension (see `dimension`).
#'   This includes durations such as `gestation_period` and `half_life`.
#' - `"money"`: most allowed units are currencies, e.g. `budget`.
#' - `"ratio"`: dimensionless units other than "1", e.g. "percent".
#' - `"count"`: the allowed unit is "1", Wikidata's marker for a plain count.
#' - `"other"`: allowed units that [units::as_units()] can't parse, such as
#'   "human" or "bed" (`maximum_capacity`), or compound units like
#'   "watt per metre-kelvin". Some of these are physical properties that this
#'   classification can't recognize.
#' - `"unspecified"`: a Quantity with no allowed-units constraint. These are
#'   usually plain numbers, e.g. `population`.
#' - `"date"`: a Time datatype property such as `point_in_time`. Values are
#'   dates, not durations, so they can't be used to define a unit directly.
#'
#' `dimension` is only filled in for `"physical"` and `"ratio"` properties. It is
#' the dimension covering at least half of the allowed units that could be
#' parsed, or `"mixed"` if no dimension does (`conversion_to_si_unit`).
#'
#' @format A tibble with one row per property and these columns:
#' \describe{
#'   \item{id}{Wikidata property ID, e.g. `"P2048"`.}
#'   \item{name}{Snake-case version of `label`. If two labels collide, the
#'     lower-case ID is appended.}
#'   \item{label}{English label.}
#'   \item{description}{English description.}
#'   \item{datatype}{`"quantity"` or `"time"`.}
#'   \item{kind}{One of the kinds listed above.}
#'   \item{dimension}{Physical dimension, e.g. `"length"`, `"duration"`, or
#'     `NA`.}
#'   \item{allowed_units}{List column of English labels of the units allowed
#'     by the property's constraint. Empty if there is no constraint.}
#' }
#'
#' The date the data was retrieved is stored in `attr(, "retrieved")`.
#' Wikidata properties and constraints change, so rebuild the table with
#' `data-raw/wikidata_quantity_property.R` before relying on it.
#'
#' @source Wikidata Query Service, <https://query.wikidata.org/>.
#' @examples
#' # Properties whose values are durations
#' subset(
#'   wikidata_quantity_property,
#'   dimension %in% "duration",
#'   c(id, name)
#' )
#'
#' table(wikidata_quantity_property$kind)
"wikidata_quantity_property"
