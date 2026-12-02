# Build `wikidata_quantity_property`: a reference table of every Wikidata
# property with a Quantity or Time datatype, classified by the kind of value it
# holds. `unit_property` (see data-raw/unit_property.R) is a curated subset.
#
# Run from the package root. Needs network access and the httr2, jsonlite,
# janitor, devtools, and usethis packages (none are package dependencies).

devtools::load_all()

# Query ------------------------------------------------------------------

# One row per property and allowed unit. Properties with no "allowed units"
# constraint get a single row with empty ?u. `?isCurrency` is TRUE when the unit
# is (a subclass of) currency, Q8142.
query <- '
SELECT ?p ?pLabel ?pDescription ?type ?u ?uLabel ?isCurrency WHERE {
  VALUES ?type { wikibase:Quantity wikibase:Time }
  ?p wikibase:propertyType ?type .
  OPTIONAL {
    ?p p:P2302 [ ps:P2302 wd:Q21514353 ; pq:P2305 ?u ] .
    BIND(EXISTS { ?u wdt:P31/wdt:P279* wd:Q8142 } AS ?isCurrency)
  }
  SERVICE wikibase:label { bd:serviceParam wikibase:language "en". }
}'

resp <- httr2::request("https://query.wikidata.org/sparql") |>
  httr2::req_url_query(query = query, format = "json") |>
  # Wikimedia asks automated clients to identify themselves. Add your own
  # contact details here if you run this often.
  httr2::req_user_agent("R data-raw script (httr2)") |>
  httr2::req_retry(max_tries = 3) |>
  httr2::req_perform()

bindings <- httr2::resp_body_json(resp)$results$bindings

value_of <- function(field) {
  vapply(
    bindings,
    \(x) x[[field]]$value %||% NA_character_,
    character(1)
  )
}

long <- tibble::tibble(
  id = basename(value_of("p")),
  label = value_of("pLabel"),
  description = value_of("pDescription"),
  datatype = tolower(sub("^.*#", "", value_of("type"))),
  unit_id = basename(value_of("u")),
  unit_label = value_of("uLabel"),
  is_currency = value_of("isCurrency") == "true"
)

# Classify units ---------------------------------------------------------

# Reference units used to decide which physical dimension a unit belongs to.
reference_units <- c(
  length = "m",
  area = "m^2",
  volume = "m^3",
  mass = "kg",
  duration = "s",
  speed = "m/s",
  acceleration = "m/s^2",
  frequency = "Hz",
  force = "N",
  pressure = "Pa",
  energy = "J",
  power = "W",
  current = "A",
  voltage = "V",
  temperature = "K",
  density = "kg/m^3",
  dimensionless = "1"
)

unit_dimension <- function(label) {
  if (is.na(label)) {
    return(NA_character_)
  }

  unit <- wikidata_unit_string(label)

  are_convertible <- function(from, to) {
    isTRUE(tryCatch(
      units::ud_are_convertible(from, to),
      error = \(cnd) FALSE
    ))
  }

  # udunits treats a unit and its reciprocal as convertible (e.g. "hertz" and
  # "s", or "1/m" and "m"), so convertibility alone can't separate durations
  # from frequencies. Instead test that `unit / reference` is dimensionless.
  if (are_convertible(unit, "1")) {
    return("dimensionless")
  }

  for (dimension in setdiff(names(reference_units), "dimensionless")) {
    ratio <- paste0("(", unit, ")/(", reference_units[[dimension]], ")")
    if (are_convertible(ratio, "1")) {
      return(dimension)
    }
  }

  NA_character_
}

unit_lookup <- long |>
  dplyr::filter(!is.na(.data$unit_id)) |>
  dplyr::distinct(.data$unit_id, .data$unit_label) |>
  dplyr::mutate(
    dimension = purrr::map_chr(.data$unit_label, unit_dimension)
  )

long <- long |>
  dplyr::left_join(
    unit_lookup,
    by = c("unit_id", "unit_label")
  )

# Classify properties ----------------------------------------------------

# Kinds:
# - date: Time datatype, no unit.
# - unspecified: Quantity with no allowed-units constraint (usually a plain
#   number, e.g. population).
# - money: most allowed units are currencies (a few historical units such as
#   "ducat" aren't classed as currencies in Wikidata).
# - physical: allowed units parse as a physical dimension. `dimension` is the
#   dimension covering at least half of the parsed units, otherwise "mixed".
# - ratio: dimensionless units other than "1", e.g. "percent".
# - count: the unit is "1", Wikidata's marker for a plain count.
# - other: units udunits can't parse, e.g. "human" or "bed".
classify_property <- function(datatype, unit_label, is_currency, dimension) {
  if (datatype[[1]] == "time") {
    return(list(kind = "date", dimension = NA_character_))
  }

  if (all(is.na(unit_label))) {
    return(list(kind = "unspecified", dimension = NA_character_))
  }

  if (mean(is_currency, na.rm = TRUE) >= 0.5) {
    return(list(kind = "money", dimension = NA_character_))
  }

  physical <- dimension[!is.na(dimension) & dimension != "dimensionless"]

  if (length(physical) > 0) {
    shares <- sort(table(physical) / length(physical), decreasing = TRUE)
    top <- if (shares[[1]] >= 0.5) names(shares)[[1]] else "mixed"
    return(list(kind = "physical", dimension = top))
  }

  if (any(dimension == "dimensionless" & unit_label != "1", na.rm = TRUE)) {
    return(list(kind = "ratio", dimension = "dimensionless"))
  }

  if (any(unit_label == "1", na.rm = TRUE)) {
    return(list(kind = "count", dimension = NA_character_))
  }

  list(kind = "other", dimension = NA_character_)
}

# Properties whose units are durations but that are not a length of time in the
# usual sense: a UTC offset (P2907) and a time index (P4895), a position in a
# recording. as_weird_duration() is not meant for them.
not_durations <- c("P2907", "P4895")

wikidata_quantity_property <- long |>
  dplyr::summarise(
    classified = list(
      classify_property(
        .data$datatype,
        .data$unit_label,
        .data$is_currency,
        .data$dimension
      )
    ),
    allowed_units = list(sort(unique(stats::na.omit(.data$unit_label)))),
    .by = c("id", "label", "description", "datatype")
  ) |>
  dplyr::mutate(
    kind = purrr::map_chr(.data$classified, "kind"),
    dimension = purrr::map_chr(.data$classified, "dimension"),
    # Snake-case name for use as a list name or column name. Appending the ID
    # to duplicates keeps names unique.
    name = janitor::make_clean_names(.data$label),
    name = dplyr::if_else(
      vctrs::vec_duplicate_detect(.data$name),
      paste(.data$name, tolower(.data$id), sep = "_"),
      .data$name
    )
  ) |>
  dplyr::mutate(
    # The lubridate class that as_weird_duration() and friends return. Only
    # durations for now.
    lubridate_class = dplyr::if_else(
      .data$dimension %in% "duration" & !.data$id %in% not_durations,
      "Duration",
      NA_character_
    ),
    id_number = as.integer(sub("^P", "", .data$id))
  ) |>
  dplyr::arrange(.data$id_number) |>
  dplyr::select(
    "id",
    "name",
    "label",
    "description",
    "datatype",
    "kind",
    "dimension",
    "lubridate_class",
    "allowed_units"
  )

attr(wikidata_quantity_property, "retrieved") <- Sys.Date()

stopifnot(
  anyDuplicated(wikidata_quantity_property$id) == 0,
  anyDuplicated(wikidata_quantity_property$name) == 0
)

usethis::use_data(wikidata_quantity_property, overwrite = TRUE)
