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
#'   \item{lubridate_class}{`"Duration"` for properties that
#'     [as_weird_duration()] can convert, otherwise `NA`. Properties with a
#'     duration `dimension` that aren't a length of time (a UTC offset and a
#'     time index) are `NA`.}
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

#' Notable buildings and other structures
#'
#' Measurements of notable buildings, towers, bridges, dams, monuments, and
#' other structures, taken from Wikidata. Each measurement is a
#' [units][units::as_units] value, so a row can be used to define a unit with
#' [install_weird_unit()].
#'
#' ## Selection
#'
#' Notability is approximated by the number of Wikimedia sites (Wikipedia
#' languages and sister projects) that have a page about the item, which
#' Wikidata calls "sitelinks". The table has up to 40 structures from each of
#' the classes in `class`, which have at least 15 sitelinks, an English
#' Wikipedia article, and at least one measurement. Items that are an instance of
#' a subclass of a class are included, e.g. a "clock tower" is a "tower".
#'
#' Structures that are small (no dimension of 5 meters or more, and an area under
#' 25 square meters) are left out, so museum sculptures are not included.
#'
#' ## Data quality
#'
#' The measurements are Wikidata values converted to meters, square meters,
#' cubic meters, or kilograms. Some things to know:
#'
#' - Statements that are about a part of a structure, such as the exhibition
#'   area of the Colosseum, are ignored. Structures with no other value, such as
#'   Stonehenge, are left out. A few qualifiers describe the whole structure
#'   (e.g. "height to pinnacle" for the Eiffel Tower, or "dam" for the Hoover
#'   Dam) and are not ignored.
#' - Wikidata doesn't always say when a value is for a component, such as a tower
#'   of a larger building, so some values may describe part of a structure.
#' - If a structure has several values for a measurement, an architectural
#'   height is used for `height`, and otherwise the largest value.
#' - Values that are out of range for a structure (e.g. an area of less than 100
#'   square meters or more than 100 square kilometers for a notable building) are
#'   set to missing.
#' - Some structures are proposed, unfinished, or demolished, and Wikidata can
#'   record planned dimensions.
#'
#' ## Improving the data
#'
#' Wikidata can be edited by anyone, so wrong values can be fixed at the source
#' for everyone who uses them. `data-raw/wikidata_issues.csv` in the
#' [source repository](https://github.com/elipousson/weirdunits) lists the
#' values this table works around, with a link to each item. If you find a
#' value that is wrong, correct it on Wikidata and cite a source. Add an
#' "applies to part" qualifier to a measurement that is about a part of a
#' structure. See [Wikidata:Introduction](https://www.wikidata.org/wiki/Wikidata:Introduction)
#' to get started. Changes show up here when `data-raw/buildings.R` is run again.
#'
#' @format A tibble with one row per structure and these columns:
#' \describe{
#'   \item{qid}{Wikidata item ID, e.g. `"Q243"`.}
#'   \item{name}{Title of the English Wikipedia article. This is a good `name`
#'     for [install_weird_unit()].}
#'   \item{label}{English label on Wikidata.}
#'   \item{description}{English description on Wikidata.}
#'   \item{class}{Type of structure, e.g. `"skyscraper"`. Structures that are
#'     in more than one class have the first of the classes in the order they
#'     are searched, from the most to the least specific.}
#'   \item{sitelinks}{Number of Wikimedia sites with a page about the structure.}
#'   \item{height, length, width, diameter}{Length [units][units::as_units] in
#'     meters.}
#'   \item{area}{Area in square meters.}
#'   \item{volume}{Volume in cubic meters.}
#'   \item{mass}{Mass in kilograms.}
#' }
#' Missing measurements are `NA`. The date the data was retrieved is stored in
#' `attr(, "retrieved")`.
#'
#' @source Wikidata Query Service, <https://query.wikidata.org/>. Wikidata is
#'   available under the CC0 license.
#' @examples
#' # How many Eiffel Towers tall is the tallest structure in the table?
#' eiffel_tower <- subset(notable_structures, name == "Eiffel Tower")
#'
#' install_weird_unit(
#'   eiffel_tower$name,
#'   def = eiffel_tower$height,
#'   symbol_fmt = "full"
#' )
#'
#' tallest <- notable_structures[which.max(notable_structures$height), ]
#' units::set_units(tallest$height, "Eiffel_Tower", mode = "standard")
"notable_structures"
