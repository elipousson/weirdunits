# Build `notable_structures`: notable buildings and other structures with
# measurements that can be used to define units, e.g.
#
#   install_weird_unit(
#     notable_structures$name[1],
#     def = notable_structures$height[1]
#   )
#
# Notability is approximated by the number of Wikipedia (and other Wikimedia)
# sites that have a page about the item, which Wikidata calls "sitelinks". Only
# items with an English Wikipedia article are included.
#
# Run from the package root. Needs network access and the httr2, jsonlite,
# devtools, and usethis packages (none are package dependencies). The Wikidata
# Query Service times out on broad queries, so this makes a few queries per
# class of structure and then one query per batch of items for their
# measurements. Expect it to take several minutes.

library(dplyr)

# Settings -----------------------------------------------------------------

# Classes ("instance of") of structures to include. Listed from specific to
# general: an item in more than one class is labelled with the first. Most
# notable structures are an instance of a more specific class than these (e.g.
# the Hoover Dam is an "arch-gravity dam"), so `subclasses` includes every
# subclass of the class. That is too broad for "monument" (over 1,400
# subclasses) and "building", so only those exact classes are used.
structure_classes <- tibble::tribble(
  ~class                , ~qid       , ~subclasses ,
  "skyscraper"          , "Q11303"   , TRUE        ,
  "tower block"         , "Q18142"   , TRUE        ,
  "tower"               , "Q12518"   , TRUE        ,
  "suspension bridge"   , "Q12570"   , TRUE        ,
  "cable-stayed bridge" , "Q158555"  , TRUE        ,
  "bridge"              , "Q12280"   , TRUE        ,
  "tunnel"              , "Q44377"   , TRUE        ,
  "dam"                 , "Q12323"   , TRUE        ,
  "pyramid"             , "Q12516"   , TRUE        ,
  "lighthouse"          , "Q39715"   , TRUE        ,
  "statue"              , "Q179700"  , TRUE        ,
  "monument"            , "Q4989906" , FALSE       ,
  "stadium"             , "Q483110"  , TRUE        ,
  "arena"               , "Q641226"  , TRUE        ,
  "cathedral"           , "Q2977"    , TRUE        ,
  "church building"     , "Q16970"   , TRUE        ,
  "mosque"              , "Q32815"   , TRUE        ,
  "temple"              , "Q44539"   , TRUE        ,
  "castle"              , "Q23413"   , TRUE        ,
  "palace"              , "Q16560"   , TRUE        ,
  "office building"     , "Q1021645" , TRUE        ,
  "building"            , "Q41176"   , FALSE
)

# Classes per query. Queries that list many classes can time out.
classes_per_query <- 100

# Smallest number of sitelinks for an item to be included, and the most items
# to take from each class.
min_sitelinks <- 15
max_per_class <- 40

# Measurements to get, as Wikidata property IDs. Normalized values are in SI
# units: metres, square metres, cubic metres, and kilograms. See `unit_property`
# in this package.
measurements <- c(
  height = "P2048",
  length = "P2043",
  width = "P2049",
  diameter = "P2386",
  area = "P2046",
  volume = "P2234",
  mass = "P2067"
)

# Wikidata items used to choose between statements.
architectural_height <- "Q24192182"

# Query helpers --------------------------------------------------------------

# Set the environment variable `WEIRDUNITS_QUERY_CACHE` to a folder to keep the
# results of each query there, so that changing the code after the queries
# doesn't mean repeating them. Delete the folder to get fresh data.
query_cache_path <- function(query) {
  folder <- Sys.getenv("WEIRDUNITS_QUERY_CACHE")

  if (!nzchar(folder)) {
    return(NULL)
  }

  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  file.path(folder, paste0(rlang::hash(query), ".rds"))
}

query_wikidata <- function(query) {
  cache_path <- query_cache_path(query)

  if (!is.null(cache_path) && file.exists(cache_path)) {
    return(readRDS(cache_path))
  }

  out <- query_wikidata_uncached(query)

  if (!is.null(cache_path)) {
    saveRDS(out, cache_path)
  }

  out
}

query_wikidata_uncached <- function(query) {
  resp <- httr2::request("https://query.wikidata.org/sparql") |>
    httr2::req_url_query(query = query, format = "json") |>
    # Wikimedia asks automated clients to identify themselves. Add your own
    # contact details here if you run this often.
    httr2::req_user_agent("R data-raw script (httr2)") |>
    # The query service answers 502 and 504 when it is overloaded or a query
    # times out, which httr2 doesn't retry by default.
    httr2::req_retry(
      max_tries = 4,
      is_transient = \(resp) {
        httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)
      },
      backoff = \(i) 5 * i
    ) |>
    httr2::req_throttle(rate = 0.5) |>
    httr2::req_perform()

  bindings <- httr2::resp_body_json(resp)$results$bindings

  # A query with no matches is not an error, e.g. when none of a batch of
  # classes has a notable instance.
  if (length(bindings) == 0) {
    return(tibble::tibble())
  }

  # Missing values are left out of a binding, so look each field up by name.
  fields <- unique(unlist(lapply(bindings, names)))
  out <- lapply(
    rlang::set_names(fields),
    \(field) {
      vapply(
        bindings,
        \(x) x[[field]]$value %||% NA_character_,
        character(1)
      )
    }
  )

  tibble::as_tibble(out)
}

as_qid <- function(x) basename(x)

# Optional variables that nothing matched are not in the results at all.
ensure_columns <- function(x, columns) {
  for (column in setdiff(columns, names(x))) {
    x[[column]] <- NA_character_
  }

  x
}

# Find notable structures --------------------------------------------------

get_subclasses <- function(class_qid) {
  query_wikidata(
    sprintf("SELECT DISTINCT ?c WHERE { ?c wdt:P279* wd:%s }", class_qid)
  ) |>
    pull("c") |>
    as_qid()
}

get_candidates <- function(class_qids) {
  query_wikidata(
    sprintf(
      '
SELECT DISTINCT ?item ?itemLabel ?itemDescription ?sl ?title WHERE {
  VALUES ?class { %s }
  ?item wdt:P31 ?class ;
        wikibase:sitelinks ?sl .
  FILTER(?sl >= %d)
  ?article schema:about ?item ;
           schema:isPartOf <https://en.wikipedia.org/> ;
           schema:name ?title .
  FILTER(%s)
  SERVICE wikibase:label { bd:serviceParam wikibase:language "en". }
} ORDER BY DESC(?sl) LIMIT %d',
      paste0("wd:", class_qids, collapse = " "),
      min_sitelinks,
      # Must have at least one measurement
      paste0(
        sprintf("EXISTS { ?item wdt:%s [] }", measurements),
        collapse = " || "
      ),
      max_per_class
    )
  )
}

get_class_candidates <- function(class, qid, subclasses) {
  class_qids <- if (subclasses) get_subclasses(qid) else qid

  cli::cli_inform(
    "Finding {.val {class}} structures in {length(class_qids)} class{?es}"
  )

  found <- split(
    class_qids,
    ceiling(seq_along(class_qids) / classes_per_query)
  ) |>
    purrr::map(get_candidates) |>
    purrr::list_rbind() |>
    ensure_columns("itemDescription")

  if (nrow(found) == 0) {
    return(NULL)
  }

  found |>
    distinct(item, .keep_all = TRUE) |>
    mutate(sl = as.integer(sl)) |>
    slice_max(sl, n = max_per_class, with_ties = FALSE) |>
    mutate(class = class)
}

candidates <- purrr::pmap(structure_classes, get_class_candidates) |>
  purrr::list_rbind() |>
  transmute(
    qid = as_qid(item),
    name = title,
    label = itemLabel,
    description = itemDescription,
    class = class,
    sitelinks = sl
  ) |>
  # Items in more than one class keep the first (most specific) one.
  distinct(qid, .keep_all = TRUE) |>
  arrange(desc(sitelinks))

# Get measurements -----------------------------------------------------------

# Qualifiers ("applies to part" or "of") that describe the whole structure.
# Anything else is treated as a component and left out.
whole_part_pattern <- paste(
  c(
    "pinnacle",
    "^dam$",
    "^dam crest$",
    "level of foundation",
    "floor area",
    "^building$",
    "^bridge$",
    "^tower$"
  ),
  collapse = "|"
)

get_measurements <- function(qids) {
  query_wikidata(
    sprintf(
      '
SELECT ?item ?prop ?amount ?part ?partLabel ?of ?ofLabel ?crit WHERE {
  VALUES ?item { %s }
  VALUES ?prop { %s }
  ?prop wikibase:claim ?claim ;
        wikibase:statementValueNormalized ?psn .
  ?item ?claim ?st .
  ?st a wikibase:BestRank ;
      ?psn ?node .
  ?node wikibase:quantityAmount ?amount .
  OPTIONAL { ?st pq:P518 ?part }
  OPTIONAL { ?st pq:P642 ?of }
  OPTIONAL { ?st pq:P1013 ?crit }
  SERVICE wikibase:label { bd:serviceParam wikibase:language "en". }
}',
      paste0("wd:", qids, collapse = " "),
      paste0("wd:", measurements, collapse = " ")
    )
  )
}

batches <- split(
  candidates$qid,
  ceiling(seq_along(candidates$qid) / 100)
)

cli::cli_inform("Getting measurements for {nrow(candidates)} structures")

statements <- purrr::map(batches, get_measurements) |>
  purrr::list_rbind() |>
  ensure_columns(c("part", "partLabel", "of", "ofLabel", "crit")) |>
  transmute(
    qid = as_qid(item),
    measurement = names(measurements)[match(as_qid(prop), measurements)],
    amount = as.numeric(amount),
    has_part = !is.na(part) | !is.na(of),
    part_label = coalesce(partLabel, ofLabel),
    architectural = coalesce(as_qid(crit) == architectural_height, FALSE)
  ) |>
  filter(amount > 0) |>
  left_join(select(candidates, qid, label), by = "qid") |>
  mutate(
    # Statements about a part of the item (e.g. the exhibition area of the
    # Colosseum, or the stone circle at Stonehenge) have an "applies to part" or
    # "of" qualifier. Some qualifiers name the whole structure, though: the
    # Eiffel Tower's only height is "height to pinnacle", and the Hoover Dam's
    # is for the "dam". Those are kept.
    names_whole = coalesce(
      stringr::str_detect(
        stringr::str_to_lower(part_label),
        whole_part_pattern
      ) |
        part_label == label,
      FALSE
    ),
    is_part = has_part & !names_whole
  ) |>
  select(-label, -has_part, -names_whole)

# Wikidata issues -------------------------------------------------------------

# Problems in Wikidata that this script works around. They are written to
# `data-raw/wikidata_issues.csv`, so that they can be fixed on Wikidata, which
# helps everyone who uses the data and improves this table the next time the
# script is run.

whole_statements <- filter(statements, !is_part)

issues_only_part <- statements |>
  filter(is_part) |>
  anti_join(whole_statements, by = c("qid", "measurement")) |>
  summarise(
    value = max(amount),
    detail = paste0(
      "Only has a value for a part of the structure: ",
      paste(unique(part_label), collapse = ", ")
    ),
    .by = c(qid, measurement)
  ) |>
  mutate(issue = "only a part has a value")

issues_several_values <- whole_statements |>
  summarise(
    n_values = n_distinct(signif(amount, 6)),
    any_architectural = any(architectural),
    value = max(amount),
    detail = paste0(
      "Several values, using the largest: ",
      paste(sort(unique(signif(amount, 6))), collapse = ", ")
    ),
    .by = c(qid, measurement)
  ) |>
  filter(n_values > 1, !any_architectural) |>
  select(qid, measurement, value, detail) |>
  mutate(issue = "several values with no preferred value")

# Choose one value per item and measurement. Statements about a part of the
# item are dropped, even if they are the only ones: a part's size is not the
# size of the structure. An item can still have several statements, e.g. a
# height to the roof and a height to the tip of the antenna. An architectural
# height is preferred, and otherwise the largest value.
#
# Wikidata doesn't always flag when a value is for a part (e.g. a tower of a
# building), so some values can still describe a component.
measurements_wide <- statements |>
  filter(!is_part) |>
  arrange(desc(architectural), desc(amount)) |>
  slice(1, .by = c(qid, measurement)) |>
  tidyr::pivot_wider(
    id_cols = qid,
    names_from = measurement,
    values_from = amount
  )

# Combine ----------------------------------------------------------------------

measurement_units <- c(
  height = "m",
  length = "m",
  width = "m",
  diameter = "m",
  area = "m^2",
  volume = "m^3",
  mass = "kg"
)

# Measurements missing for every structure are not in `measurements_wide`.
for (measurement in setdiff(names(measurements), names(measurements_wide))) {
  measurements_wide[[measurement]] <- NA_real_
}

# Some Wikidata values are wrong by orders of magnitude (e.g. a mosque with an
# area of 26 square meters, or a castle of 300,000 square kilometers). Values
# outside these ranges, as a (minimum, maximum) in the units above, are set to
# missing.
plausible_range <- list(
  height = c(1, 2000),
  length = c(1, 2e5),
  width = c(1, 1e4),
  diameter = c(1, 1e4),
  area = c(100, 1e8),
  volume = c(1e3, 1e10),
  mass = c(1e3, 1e10)
)

issues_implausible <- list()

for (measurement in names(plausible_range)) {
  range <- plausible_range[[measurement]]
  x <- measurements_wide[[measurement]]
  is_plausible <- x >= range[[1]] & x <= range[[2]]

  issues_implausible[[measurement]] <- tibble::tibble(
    qid = measurements_wide$qid[!is_plausible & !is.na(x)],
    measurement = measurement,
    value = x[!is_plausible & !is.na(x)],
    detail = sprintf(
      "Outside the plausible range of %s to %s",
      format(range[[1]], scientific = FALSE, big.mark = ","),
      format(range[[2]], scientific = FALSE, big.mark = ",")
    ),
    issue = "implausible value"
  )

  measurements_wide[[measurement]] <- if_else(is_plausible, x, NA_real_)
}

# Keep structures, not objects: at least one dimension of 5 meters (or an area
# of 25 square meters) is needed to leave out, for example, museum sculptures.
min_extent <- 5

is_structure_sized <- with(
  measurements_wide,
  pmax(height, length, width, diameter, na.rm = TRUE) >= min_extent |
    coalesce(area >= min_extent^2, FALSE)
)

measurements_wide <- measurements_wide[coalesce(is_structure_sized, FALSE), ]

notable_structures <- candidates |>
  inner_join(measurements_wide, by = "qid") |>
  mutate(
    across(
      all_of(names(measurements)),
      \(x) {
        units::set_units(
          x,
          measurement_units[[cur_column()]],
          mode = "standard"
        )
      }
    )
  ) |>
  select(
    "qid",
    "name",
    "label",
    "description",
    "class",
    "sitelinks",
    all_of(names(measurements))
  ) |>
  arrange(desc(sitelinks), name)

attr(notable_structures, "retrieved") <- Sys.Date()

wikidata_issues <- bind_rows(
  issues_only_part,
  issues_several_values,
  bind_rows(issues_implausible)
) |>
  inner_join(
    select(candidates, qid, name, label, sitelinks),
    by = "qid"
  ) |>
  mutate(
    property = measurements[measurement],
    # In SI units: meters, square meters, cubic meters, or kilograms
    value = signif(value, 6),
    url = paste0("https://www.wikidata.org/wiki/", qid, "#", property)
  ) |>
  arrange(desc(sitelinks), name, measurement) |>
  select(
    "name",
    "label",
    "qid",
    "measurement",
    "property",
    "issue",
    "value",
    "detail",
    "url"
  )

utils::write.csv(
  wikidata_issues,
  "data-raw/wikidata_issues.csv",
  row.names = FALSE,
  na = ""
)

cli::cli_inform(
  c(
    "i" = "Wrote {nrow(wikidata_issues)} possible issues to {.file data-raw/wikidata_issues.csv}.",
    " " = "{.val {table(wikidata_issues$issue)}} {names(table(wikidata_issues$issue))}"
  )
)

stopifnot(
  nrow(notable_structures) > 0,
  anyDuplicated(notable_structures$qid) == 0,
  anyDuplicated(notable_structures$name) == 0
)

usethis::use_data(notable_structures, overwrite = TRUE)
