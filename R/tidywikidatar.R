#' Get properties and qualifiers for Wikidata entities
#'
#' Gets the values of a property, the units of quantity values (as
#' [units][units::as_units] objects), and any qualifiers for one or more
#' Wikidata entities.
#'
#' The result always has the same three elements and columns, so it is safe to
#' index (e.g. `result$properties$unit_value[[1]]`) without checking which parts
#' were found. When the property isn't found for any entity, `properties` and
#' `qualifiers` are zero-row tibbles and a warning is thrown.
#'
#' This function needs the tidywikidatar and httr2 packages, which weirdunits
#' only suggests. You are asked to install them if they are missing.
#'
#' ## Limiting requests
#'
#' Wikidata is queried once per entity (and once per qualifier), so large
#' inputs are slow and may be rate limited. To keep requests down:
#'
#' - Turn on the tidywikidatar cache with [tidywikidatar::tw_enable_cache()] and
#'   [tidywikidatar::tw_set_cache_folder()], e.g. using
#'   `tools::R_user_dir("weirdunits", "cache")`, so values are only requested
#'   once.
#' - Identify yourself with [tidywikidatar::tw_set_user_agent()], as Wikimedia
#'   asks and rate limits clients that don't. This is used for the requests made
#'   by this package and by tidywikidatar.
#' - Set the option `weirdunits.wikidata_wait` to the number of seconds to wait
#'   between requests (default `0.25`) and `weirdunits.wikidata_retry` to the
#'   number of times to try a request that is rate limited (default `3`,
#'   tidywikidatar's default is 10).
#'
#' Items fetched by this package are also kept for the rest of the R session.
#'
#' @param data A vector of Wikidata entity ID values or a data frame returned by
#'   [tidywikidatar::tw_get_wikipedia_page_qid()] that has a column named
#'   "qid".
#' @param property_id A single Wikidata property ID, e.g. `"P2048"` (height).
#'   See [unit_property] and [wikidata_quantity_property] for properties that
#'   take a unit.
#' @param language Language code used for labels. Default is `"en"`.
#'
#' @returns A list with three elements:
#'
#'   - `data`: `data` as supplied.
#'   - `properties`: A tibble with one row per statement and the columns `id`,
#'     `property`, `value`, `rank`, `unit` (Wikidata ID of the unit), `unit_label`,
#'     and `unit_value`. `unit_value` is a list column of
#'     [units][units::as_units] objects, or `NA` where the value has no unit or
#'     the unit can't be converted (a warning is thrown for the latter). Pass an
#'     element to [install_weird_unit()] to define a unit.
#'   - `qualifiers`: A tibble with one row per qualifier and the columns `id`,
#'     `who`, `property`, `did`, `qualifier_id`, `what`, `qualifier_property`,
#'     `how`, `qualifier_value`, `value`, `date`, and `set`. Zero rows if there
#'     are no qualifiers. `date` is only filled in for qualifiers that are
#'     times (such as start time), as a [messydates::mdate] that keeps the
#'     precision and handles years before the common era (see
#'     [as_weird_date()]), or as a character vector of EDTF dates if
#'     messydates isn't installed. For times, `value` is the timestamp's date
#'     as Wikidata numbers it (a minus sign marks years before the common era,
#'     and there is no year 0), without its precision.
#'
#' @examplesIf interactive()
#' qid <- tidywikidatar::tw_get_wikipedia_page_qid(
#'   "https://en.wikipedia.org/wiki/Horse_length"
#' )
#'
#' horse_length <- tw_get_qualified_property(qid, unit_property$conversion_to_SI_unit)
#'
#' horse_length$properties
#' @export
tw_get_qualified_property <- function(
  data,
  property_id,
  language = "en"
) {
  call <- rlang::current_env()

  rlang::check_installed(c("tidywikidatar", "httr2"), call = call)

  check_property_id(property_id, call = call)
  qid <- get_qid(data, call = call)

  properties <- tidywikidatar::tw_get_property(
    id = qid,
    p = property_id,
    language = language,
    wait = wikidata_wait(),
    retry = wikidata_retry()
  )

  # `tw_get_property()` returns a row of NAs for entities without the property.
  properties <- properties[!is.na(properties[["property"]]), , drop = FALSE]

  not_found <- setdiff(unique(qid), properties[["id"]])

  if (length(not_found) > 0) {
    cli::cli_warn(
      c(
        "!" = "Property {.val {property_id}} not found for {length(not_found)} entit{?y/ies}: {.val {not_found}}."
      ),
      class = "weirdunits_property_not_found",
      call = call
    )
  }

  if (nrow(properties) == 0) {
    return(
      list(
        data = data,
        properties = empty_properties(),
        qualifiers = empty_qualifiers()
      )
    )
  }

  list(
    data = data,
    properties = get_property_units(properties, property_id),
    qualifiers = get_qualifiers(properties, language)
  )
}

#' @noRd
check_property_id <- function(property_id, call = rlang::caller_env()) {
  if (
    !is.character(property_id) ||
      length(property_id) != 1 ||
      !grepl("^P[0-9]+$", property_id)
  ) {
    cli::cli_abort(
      c(
        "{.arg property_id} must be a single Wikidata property ID like {.val P2048}, not {.obj_type_friendly {property_id}}.",
        "i" = "See {.code unit_property} for examples."
      ),
      call = call
    )
  }

  invisible(property_id)
}

#' @noRd
get_qid <- function(data, call = rlang::caller_env()) {
  if (is.data.frame(data)) {
    if (!rlang::has_name(data, "qid")) {
      cli::cli_abort(
        "{.arg data} must have a column named {.val qid} if it is a data frame.",
        call = call
      )
    }

    return(data[["qid"]])
  }

  if (!is.character(data) || anyNA(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame with a {.val qid} column or a character vector of Wikidata IDs without missing values, not {.obj_type_friendly {data}}.",
      call = call
    )
  }

  data
}

#' Add `unit`, `unit_label`, and `unit_value` to properties
#' @param properties Tibble from [tidywikidatar::tw_get_property()].
#' @noRd
get_property_units <- function(properties, property_id) {
  statements <- tw_get_quantity_statements(properties[["id"]], property_id)

  statements[["unit_label"]] <- rep(NA_character_, nrow(statements))

  has_unit <- !is.na(statements[["unit"]])

  if (any(has_unit)) {
    units <- unique(statements[["unit"]][has_unit])
    labels <- tidywikidatar::tw_get_label(
      units,
      wait = wikidata_wait(),
      retry = wikidata_retry()
    )

    statements[["unit_label"]] <- unname(rlang::set_names(labels, units)[
      statements[["unit"]]
    ])
  }

  properties <- add_unit_values(properties, statements)

  dplyr::select(
    properties,
    "id",
    "property",
    "value",
    "rank",
    "unit",
    "unit_label",
    "unit_value"
  )
}

#' Get labelled qualifiers for properties
#' @param properties Tibble from [tidywikidatar::tw_get_property()].
#' @noRd
get_qualifiers <- function(properties, language) {
  # tw_get_qualifiers() requests the item again on every call, ignoring its
  # cache and sending the wrong user agent. Passing the items we already have
  # in `id_l` avoids the request.
  ids <- unique(properties[["id"]])
  items <- ids |>
    rlang::set_names() |>
    purrr::map(\(id) rlang::set_names(list(get_wikidata_item(id)), id))

  qualifiers <- properties |>
    dplyr::distinct(.data$id, .data$property) |>
    purrr::pmap(
      \(id, property) {
        # tw_get_qualifiers takes one id and property pair at a time
        tidywikidatar::tw_get_qualifiers(
          id,
          property,
          language = language,
          wait = wikidata_wait(),
          retry = wikidata_retry(),
          id_l = items
        )
      }
    ) |>
    purrr::list_rbind()

  if (all(is.na(qualifiers[["qualifier_id"]]))) {
    return(empty_qualifiers())
  }

  # One lookup per distinct ID, not one per row.
  labels <- function(id) {
    id_labels <- unique(id[!is.na(id)])
    if (length(id_labels) == 0) {
      return(rep(NA_character_, length(id)))
    }

    out <- tidywikidatar::tw_get_label(
      id = id_labels,
      language = language,
      wait = wikidata_wait(),
      retry = wikidata_retry()
    )
    unname(rlang::set_names(out, id_labels)[id])
  }

  property_labels <- function(property) {
    id_labels <- unique(property[!is.na(property)])
    if (length(id_labels) == 0) {
      return(rep(NA_character_, length(property)))
    }

    out <- tidywikidatar::tw_get_property_label(
      property = id_labels,
      language = language,
      wait = wikidata_wait()
    )
    unname(rlang::set_names(out, id_labels)[property])
  }

  time_details <- qualifier_time_details(qualifiers, items)
  edtf <- wikidata_time_to_edtf(
    dplyr::if_else(
      is.na(time_details[["precision"]]),
      NA_character_,
      qualifiers[["qualifier_value"]]
    ),
    precision = time_details[["precision"]],
    calendar = time_details[["calendar"]]
  )

  # from tidywikidatar documentation
  qualifiers |>
    dplyr::transmute(
      id = .data$id,
      who = labels(.data$id),
      property = .data$property,
      did = property_labels(.data$property),
      qualifier_id = .data$qualifier_id,
      what = labels(.data$qualifier_id),
      qualifier_property = .data$qualifier_property,
      how = property_labels(.data$qualifier_property),
      qualifier_value = .data$qualifier_value,
      # Items are labelled, anything else is kept only if it is a date.
      value = dplyr::coalesce(
        labels(dplyr::if_else(
          stringr::str_starts(.data$qualifier_value, "Q") %in% TRUE,
          .data$qualifier_value,
          NA_character_
        )),
        stringr::str_extract(
          string = .data$qualifier_value,
          # Keep the minus sign of years before the common era
          pattern = "-?[[:digit:]]{4}-[[:digit:]]{2}-[[:digit:]]{2}"
        )
      ),
      date = as_date_column(edtf),
      set = as.integer(.data$set)
    )
}

#' Find the precision and calendar of time qualifiers
#'
#' [tidywikidatar::tw_get_qualifiers()] only keeps the timestamp, so
#' `+1900-00-00` could be a year, a decade, or a century. This looks up the
#' qualifier in the item, which has the precision and calendar. A statement is
#' matched by `set` (its position in the item), qualifier property, and
#' timestamp.
#' @param qualifiers Tibble from [tidywikidatar::tw_get_qualifiers()].
#' @param items Items by ID, in the structure `get_qualifiers()` passes to
#'   `id_l`.
#' @returns A tibble with `precision` and `calendar` (`NA` if the qualifier
#'   isn't a time or can't be found) for each row of `qualifiers`.
#' @noRd
qualifier_time_details <- function(qualifiers, items) {
  # tidywikidatar drops the plus sign of positive years
  strip_sign <- \(x) sub("^[+]", "", x)

  n <- nrow(qualifiers)
  types <- qualifiers[["qualifier_value_type"]] %||% rep(NA_character_, n)
  # Without a type, go by what the value looks like
  looks_like_time <- grepl(
    "^[+-]?[0-9]{4,}-[0-9]{2}-[0-9]{2}T",
    qualifiers[["qualifier_value"]]
  )
  types[is.na(types) & looks_like_time] <- "time"

  details <- purrr::pmap(
    list(
      qualifiers[["id"]],
      qualifiers[["property"]],
      qualifiers[["set"]],
      qualifiers[["qualifier_property"]],
      qualifiers[["qualifier_value"]],
      types
    ),
    \(id, property, set, qualifier_property, qualifier_value, type) {
      missing <- list(precision = NA_real_, calendar = NA_character_)

      if (!identical(type, "time") || is.na(set)) {
        return(missing)
      }

      statement <- items[[id]][[id]][["claims"]][[property]][[set]]
      candidates <- statement[["qualifiers"]][[qualifier_property]]

      for (candidate in candidates) {
        value <- candidate[["datavalue"]][["value"]]

        if (identical(strip_sign(value[["time"]]), strip_sign(qualifier_value))) {
          return(list(
            precision = as.numeric(value[["precision"]] %||% NA_real_),
            calendar = as.character(value[["calendarmodel"]] %||% NA_character_)
          ))
        }
      }

      missing
    }
  )

  tibble::tibble(
    precision = purrr::map_dbl(details, "precision"),
    calendar = purrr::map_chr(details, "calendar")
  )
}

#' Messy dates if messydates is installed, otherwise EDTF strings
#' @noRd
as_date_column <- function(edtf) {
  if (is_messydates_installed()) {
    return(messydates::as_messydate(edtf))
  }

  edtf
}

#' @noRd
is_messydates_installed <- function() {
  rlang::is_installed("messydates")
}
