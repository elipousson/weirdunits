#' Get properties and qualifiers for a
#'
#' @param data A vector of Wikidata entity ID values or a data frame returned by
#' [tidywikidatar::tw_get_wikipedia_page_qid()] that has a column named "qid".
#' @export
tw_get_qualified_property <- function(
  data,
  property_id,
  language = "en"
) {
  rlang::check_installed(c("tidywikidatar"))

  if (is.data.frame(data)) {
    qid <- data[["qid"]]
  } else {
    qid <- data
  }

  obj_properties <- tidywikidatar::tw_get_property(
    id = qid,
    p = property_id,
    language = language
  )

  if (nrow(obj_properties) == 0) {
    cli::cli_bullets(
      c(
        "!" = "Property {.str {property_id}} not found for provided entity data."
      )
    )

    property_out <- list(
      data = data
    )

    return(property_out)
  }

  obj_properties_detailed <- qid |>
    tidywikidatar::tw_get_property_with_details(property_id)

  if (
    all(
      rlang::has_name(
        obj_properties_detailed,
        c("p", "amount", "unit")
      )
    )
  ) {
    obj_properties_combined <- obj_properties |>
      dplyr::left_join(
        obj_properties_detailed |>
          dplyr::rename(
            property = p,
            value = amount
          ) |>
          dplyr::mutate(
            unit = basename(unit),
            unit_label = tidywikidatar::tw_get_label(unit)
          ),
        by = dplyr::join_by(id, property, value)
      ) |>
      dplyr::mutate(
        unit_value = purrr::map2(
          value,
          unit_label,
          \(x, y) {
            if (!is.na(y)) {
              units::as_units(
                readr::parse_number(x),
                # https://www.wikidata.org/wiki/Wikidata:Units
                if (stringr::str_detect(y, "^square ")) {
                  paste0(stringr::str_remove(y, "^square "), "^2")
                } else if (stringr::str_detect(y, "^cubic ")) {
                  paste0(stringr::str_remove(y, "^cubic "), "^3")
                } else if (stringr::str_detect(y, " per ")) {
                  paste0(stringr::str_remove(y, " per "), "/")
                } else {
                  y
                }
              )
            } else {
              NA
            }
          }
        )
      )
  } else {
    obj_properties_combined <- obj_properties
  }

  obj_qualifiers <- obj_properties |>
    dplyr::distinct(id, property) |>
    purrr::pmap(
      \(id, property) {
        # tw_get_qualifiers takes one id and property pair at a time
        tidywikidatar::tw_get_qualifiers(id, property)
      }
    ) |>
    purrr::list_rbind()

  if (all(is.na(obj_qualifiers[["qualifier_id"]]))) {
    property_out <- list(
      data = data,
      properties = obj_properties_combined
    )

    return(property_out)
  }

  # from tidywikidatar documentation
  obj_qualifiers_labelled <- obj_qualifiers |>
    dplyr::transmute(
      id = id,
      who = tidywikidatar::tw_get_label(id = id, language = language),
      property = property,
      did = tidywikidatar::tw_get_property_label(
        property = property,
        language = language
      ),
      qualifier_id = qualifier_id,
      what = tidywikidatar::tw_get_label(
        id = qualifier_id,
        language = language
      ),
      qualifier_property = qualifier_property,
      how = tidywikidatar::tw_get_property_label(
        property = qualifier_property,
        language = language
      ),
      qualifier_value = qualifier_value,
      value = purrr::map_chr(
        .x = qualifier_value,
        .f = function(x) {
          if (is.na(x)) {
            NA_character_
          } else if (
            stringr::str_starts(
              string = x,
              pattern = "Q"
            )
          ) {
            tidywikidatar::tw_get_label(
              id = x,
              language = language
            )
          } else {
            stringr::str_extract(
              string = x,
              pattern = "[[:digit:]]{4}-[[:digit:]]{2}-[[:digit:]]{2}"
            )
          }
        }
      ),
      set = set
    )

  list(
    data = data,
    properties = obj_properties_combined,
    qualifiers = obj_qualifiers_labelled
  )
}
