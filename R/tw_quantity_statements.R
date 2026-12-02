#' Get the amount and unit of quantity statements
#'
#' Reads statements straight from the item returned by `get_wikidata_item()`.
#' [tidywikidatar::tw_get_property_with_details()]
#' does the same job but, as of tidywikidatar 0.6.2, returns no rows for every
#' item because it expects claims that were simplified into a data frame.
#'
#' @param id Vector of Wikidata entity IDs.
#' @param property_id A single Wikidata property ID.
#' @returns A tibble with one row per statement and the columns `id`,
#'   `property`, `amount`, and `unit`. `unit` is the Wikidata entity ID of the
#'   unit (e.g. `"Q11573"`), or `NA` if the statement has no unit or isn't a
#'   quantity.
#' @noRd
tw_get_quantity_statements <- function(id, property_id) {
  id <- unique(id)

  purrr::map(
    id,
    \(x) {
      item <- get_wikidata_item(x)
      parse_quantity_statements(item[["claims"]][[property_id]], x, property_id)
    }
  ) |>
    purrr::list_rbind()
}

#' Parse the statements for one property from an item's claims
#' @param statements The list of statements for a property, i.e.
#'   `item$claims[[property_id]]`. May be `NULL`.
#' @param id,property_id Wikidata IDs to put in the result.
#' @inheritParams tw_get_quantity_statements
#' @noRd
parse_quantity_statements <- function(statements, id, property_id) {
  values <- purrr::map(
    statements,
    \(x) x[["mainsnak"]][["datavalue"]][["value"]]
  )

  # Only quantity values are lists with an amount. Items, strings, and "no
  # value" or "unknown value" snaks have no amount to return.
  values <- purrr::keep(values, \(x) is.list(x) && !is.null(x[["amount"]]))

  tibble::tibble(
    id = rep_len(id, length(values)),
    property = rep_len(property_id, length(values)),
    amount = purrr::map_chr(values, "amount"),
    unit = purrr::map_chr(
      values,
      \(x) basename(x[["unit"]] %||% NA_character_)
    )
  )
}

#' Add unit labels and units values to properties
#'
#' @param properties Tibble from [tidywikidatar::tw_get_property()].
#' @param statements Tibble from `tw_get_quantity_statements()` with a
#'   `unit_label` column.
#' @returns `properties` with the added columns `unit`, `unit_label`, and
#'   `unit_value`. `unit_value` is a list column of [units::units] objects, or
#'   `NA` where there is no unit.
#' @noRd
add_unit_values <- function(properties, statements) {
  statements <- statements |>
    dplyr::rename(value = "amount") |>
    dplyr::distinct(.data$id, .data$property, .data$value, .keep_all = TRUE)

  properties |>
    dplyr::left_join(
      statements[c("id", "property", "value", "unit", "unit_label")],
      by = c("id", "property", "value")
    ) |>
    dplyr::mutate(
      unit_value = purrr::map2(
        .data$value,
        .data$unit_label,
        \(x, y) as_wikidata_units(as.numeric(x), y)
      )
    )
}

empty_properties <- function() {
  tibble::tibble(
    id = character(),
    property = character(),
    value = character(),
    rank = character(),
    unit = character(),
    unit_label = character(),
    unit_value = list()
  )
}

empty_qualifiers <- function() {
  tibble::tibble(
    id = character(),
    who = character(),
    property = character(),
    did = character(),
    qualifier_id = character(),
    what = character(),
    qualifier_property = character(),
    how = character(),
    qualifier_value = character(),
    value = character(),
    date = character(),
    set = integer()
  )
}
