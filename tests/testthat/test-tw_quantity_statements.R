# Statements as returned by `tidywikidatar::tw_get_item()`: an unsimplified list.
quantity_statement <- function(
  amount,
  unit = "http://www.wikidata.org/entity/Q11573"
) {
  list(
    mainsnak = list(
      snaktype = "value",
      property = "P2370",
      datavalue = list(
        value = list(amount = amount, unit = unit),
        type = "quantity"
      ),
      datatype = "quantity"
    ),
    type = "statement",
    rank = "normal"
  )
}

test_that("parse_quantity_statements() reads amount and unit ID", {
  out <- parse_quantity_statements(
    list(quantity_statement("+2.4")),
    "Q1",
    "P2370"
  )

  expect_equal(
    out,
    tibble::tibble(
      id = "Q1",
      property = "P2370",
      amount = "+2.4",
      unit = "Q11573"
    )
  )
})

test_that("parse_quantity_statements() keeps every statement", {
  out <- parse_quantity_statements(
    list(
      quantity_statement("+453"),
      quantity_statement("+1500", "http://www.wikidata.org/entity/Q3710")
    ),
    "Q9188",
    "P2048"
  )

  expect_equal(out$amount, c("+453", "+1500"))
  expect_equal(out$unit, c("Q11573", "Q3710"))
})

test_that("parse_quantity_statements() handles unitless and non-quantity values", {
  unitless <- quantity_statement("+12", "1")
  item_value <- list(
    mainsnak = list(
      snaktype = "value",
      datavalue = list(value = list("entity-type" = "item", id = "Q5"))
    )
  )
  no_value <- list(mainsnak = list(snaktype = "novalue"))

  out <- parse_quantity_statements(
    list(unitless, item_value, no_value),
    "Q1",
    "P1"
  )

  expect_equal(out$amount, "+12")
  expect_equal(out$unit, "1")
})

test_that("parse_quantity_statements() returns an empty tibble for no statements", {
  expected <- tibble::tibble(
    id = character(),
    property = character(),
    amount = character(),
    unit = character()
  )

  expect_equal(parse_quantity_statements(NULL, "Q1", "P1"), expected)
  expect_equal(parse_quantity_statements(list(), "Q1", "P1"), expected)
})

test_that("add_unit_values() adds units objects", {
  properties <- tibble::tibble(
    id = c("Q1", "Q2", "Q3"),
    property = "P2046",
    value = c("+10", "+20", "+30"),
    rank = "normal"
  )
  statements <- tibble::tibble(
    id = c("Q1", "Q2"),
    property = "P2046",
    amount = c("+10", "+20"),
    unit = c("Q25343", NA),
    unit_label = c("square kilometre", NA)
  )

  out <- add_unit_values(properties, statements)

  expect_named(
    out,
    c("id", "property", "value", "rank", "unit", "unit_label", "unit_value")
  )
  expect_equal(out$unit_value[[1]], units::as_units(10, "kilometre^2"))
  expect_identical(out$unit_value[[2]], NA)
  # No statement was found for Q3 at all
  expect_identical(out$unit_value[[3]], NA)
  expect_equal(nrow(out), 3)
})

test_that("add_unit_values() doesn't duplicate rows for repeated statements", {
  properties <- tibble::tibble(
    id = "Q1",
    property = "P1",
    value = "+10",
    rank = "normal"
  )
  statements <- tibble::tibble(
    id = "Q1",
    property = "P1",
    amount = c("+10", "+10"),
    unit = "Q11573",
    unit_label = "metre"
  )

  expect_equal(nrow(add_unit_values(properties, statements)), 1)
})

test_that("add_unit_values() warns and uses NA for unknown units", {
  properties <- tibble::tibble(
    id = "Q1",
    property = "P1",
    value = "+1",
    rank = "normal"
  )
  statements <- tibble::tibble(
    id = "Q1",
    property = "P1",
    amount = "+1",
    unit = "Q99",
    unit_label = "football pitch"
  )

  expect_warning(
    out <- add_unit_values(properties, statements),
    "football pitch"
  )
  expect_identical(out$unit_value[[1]], NA)
})

test_that("empty_properties() and empty_qualifiers() are zero-row tibbles", {
  expect_equal(nrow(empty_properties()), 0)
  expect_equal(nrow(empty_qualifiers()), 0)
  expect_type(empty_properties()$unit_value, "list")
  expect_type(empty_qualifiers()$set, "integer")
})

test_that("check_property_id() requires a single property ID", {
  expect_silent(check_property_id("P2048"))
  expect_error(check_property_id("Q2048"), "property ID")
  expect_error(check_property_id(c("P1", "P2")), "property ID")
  expect_error(check_property_id(NA_character_), "property ID")
  expect_error(check_property_id(2048), "property ID")
  expect_error(check_property_id(NULL), "property ID")
})

test_that("get_qid() accepts data frames with qid and character vectors", {
  expect_equal(get_qid(tibble::tibble(qid = c("Q1", "Q2"))), c("Q1", "Q2"))
  expect_equal(get_qid("Q1"), "Q1")
  expect_error(get_qid(tibble::tibble(id = "Q1")), "qid")
  expect_error(get_qid(1), "must be")
  expect_error(get_qid(NA_character_), "must be")
})

test_that("tw_get_qualified_property() validates input before using the network", {
  skip_if_not_installed("tidywikidatar")
  skip_if_not_installed("httr2")
  expect_error(tw_get_qualified_property("Q1", "height"), "property ID")
  expect_error(tw_get_qualified_property(tibble::tibble(a = 1), "P2048"), "qid")
})

test_that("tw_get_qualified_property() returns the same shape when nothing is found", {
  skip_if_not_installed("tidywikidatar")
  skip_if_not_installed("httr2")
  local_mocked_bindings(
    tw_get_property = function(...) {
      tibble::tibble(
        id = "Q1",
        property = NA_character_,
        value = NA_character_,
        rank = NA_character_
      )
    },
    .package = "tidywikidatar"
  )

  expect_warning(
    out <- tw_get_qualified_property("Q1", "P2048"),
    class = "weirdunits_property_not_found"
  )

  expect_named(out, c("data", "properties", "qualifiers"))
  expect_equal(out$data, "Q1")
  expect_equal(out$properties, empty_properties())
  expect_equal(out$qualifiers, empty_qualifiers())
})

test_that("tw_get_qualified_property() returns units and no qualifiers", {
  skip_if_not_installed("tidywikidatar")
  skip_if_not_installed("httr2")
  local_mocked_bindings(
    get_wikidata_item = function(id, ...) {
      list(
        claims = list(
          P2046 = list(
            quantity_statement("+10", "http://www.wikidata.org/entity/Q25343")
          )
        )
      )
    }
  )
  local_mocked_bindings(
    tw_get_property = function(...) {
      tibble::tibble(
        id = "Q1",
        property = "P2046",
        value = "+10",
        rank = "normal"
      )
    },
    tw_get_label = function(id, ...) rep("square kilometre", length(id)),
    tw_get_qualifiers = function(id, p, ...) {
      tibble::tibble(
        id = id,
        property = p,
        qualifier_id = NA_character_,
        qualifier_property = NA_character_,
        qualifier_value = NA_character_,
        set = NA_real_
      )
    },
    .package = "tidywikidatar"
  )

  out <- tw_get_qualified_property("Q1", "P2046")

  expect_named(out, c("data", "properties", "qualifiers"))
  expect_equal(names(out$properties), names(empty_properties()))
  expect_equal(
    out$properties$unit_value[[1]],
    units::as_units(10, "kilometre^2")
  )
  expect_equal(out$qualifiers, empty_qualifiers())
})

test_that("tw_get_qualified_property() warns for entities without the property", {
  skip_if_not_installed("tidywikidatar")
  skip_if_not_installed("httr2")
  local_mocked_bindings(
    get_wikidata_item = function(id, ...) {
      list(claims = list(P2046 = list(quantity_statement("+10"))))
    }
  )
  local_mocked_bindings(
    tw_get_property = function(...) {
      tibble::tibble(
        id = c("Q1", "Q2"),
        property = c("P2046", NA),
        value = c("+10", NA),
        rank = c("normal", NA)
      )
    },
    tw_get_label = function(id, ...) rep("metre", length(id)),
    tw_get_qualifiers = function(id, p, ...) {
      tibble::tibble(
        id = id,
        property = p,
        qualifier_id = NA_character_,
        qualifier_property = NA_character_,
        qualifier_value = NA_character_,
        set = NA_real_
      )
    },
    .package = "tidywikidatar"
  )

  expect_warning(
    out <- tw_get_qualified_property(c("Q1", "Q2"), "P2046"),
    "Q2",
    class = "weirdunits_property_not_found"
  )
  expect_equal(out$properties$id, "Q1")
})

test_that("tw_get_qualified_property() passes fetched items to tw_get_qualifiers()", {
  skip_if_not_installed("tidywikidatar")
  skip_if_not_installed("httr2")
  item <- list(claims = list(P2046 = list(quantity_statement("+10"))))
  local_mocked_bindings(get_wikidata_item = function(id, ...) item)

  passed <- NULL
  local_mocked_bindings(
    tw_get_property = function(...) {
      tibble::tibble(
        id = "Q1",
        property = "P2046",
        value = "+10",
        rank = "normal"
      )
    },
    tw_get_label = function(id, ...) rep("metre", length(id)),
    tw_get_qualifiers = function(id, p, ..., id_l = NULL) {
      passed <<- id_l
      tibble::tibble(
        id = id,
        property = p,
        qualifier_id = NA_character_,
        qualifier_property = NA_character_,
        qualifier_value = NA_character_,
        set = NA_real_
      )
    },
    .package = "tidywikidatar"
  )

  tw_get_qualified_property("Q1", "P2046")

  # Same structure as `tidywikidatar::tw_get_item()`: item list by ID, with the
  # entity named by ID inside
  expect_equal(passed, list(Q1 = list(Q1 = item)))
})

test_that("tw_get_qualified_property() labels qualifiers with one lookup per ID", {
  skip_if_not_installed("tidywikidatar")
  skip_if_not_installed("httr2")
  item <- list(claims = list(P2048 = list(quantity_statement("+453"))))
  local_mocked_bindings(get_wikidata_item = function(id, ...) item)

  label_calls <- list()
  local_mocked_bindings(
    tw_get_property = function(...) {
      tibble::tibble(
        id = "Q1",
        property = "P2048",
        value = "+453",
        rank = "normal"
      )
    },
    tw_get_label = function(id, ...) {
      label_calls[[length(label_calls) + 1]] <<- id
      ifelse(id == "Q11573", "metre", paste("label", id))
    },
    tw_get_property_label = function(property, ...) paste("property", property),
    tw_get_qualifiers = function(id, p, ..., id_l = NULL) {
      tibble::tibble(
        id = "Q1",
        property = "P2048",
        qualifier_id = c("Q10", "Q10", "Q11"),
        qualifier_property = "P1013",
        qualifier_value = c("Q20", "Q20", "Q21"),
        set = c(1, 1, 2)
      )
    },
    .package = "tidywikidatar"
  )

  out <- tw_get_qualified_property("Q1", "P2048")

  expect_equal(nrow(out$qualifiers), 3)
  expect_equal(out$qualifiers$value, c("label Q20", "label Q20", "label Q21"))
  expect_equal(out$qualifiers$what, c("label Q10", "label Q10", "label Q11"))
  expect_equal(out$qualifiers$how, rep("property P1013", 3))
  expect_type(out$qualifiers$set, "integer")
  # No label is looked up twice within a call
  expect_false(any(vapply(label_calls, anyDuplicated, integer(1)) > 0))
})

test_that("as_wikidata_units() keeps long udunits errors short", {
  # udunits reads "Q5000" as Q^5000 and lists "Q" 5000 times in its error.
  label <- "thing Q5000"
  expect_gt(
    nchar(tryCatch(units::as_units(1, label), error = conditionMessage)),
    5000
  )

  warn <- tryCatch(as_wikidata_units(1, label), warning = identity)

  expect_s3_class(warn, "warning")
  expect_lt(nchar(conditionMessage(warn)), 600)
})

test_that("add_unit_values() parses Wikidata amounts", {
  properties <- tibble::tibble(
    id = "Q1",
    property = "P1",
    value = c("+10", "-5", "+0.00012", "+1.5e3"),
    rank = "normal"
  )
  statements <- tibble::tibble(
    id = "Q1",
    property = "P1",
    amount = properties$value,
    unit = "Q11573",
    unit_label = "metre"
  )

  out <- add_unit_values(properties, statements)

  expect_equal(
    vapply(out$unit_value, as.numeric, numeric(1)),
    c(10, -5, 0.00012, 1500)
  )
})
