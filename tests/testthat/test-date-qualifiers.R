# Items shaped like `get_wikidata_item()`: one statement of P39 with two time
# qualifiers, and a second statement with a year-precision start time.
time_value <- function(time, precision, calendar = "Q1985727") {
  list(
    datavalue = list(
      value = list(
        time = time,
        precision = precision,
        calendarmodel = paste0("http://www.wikidata.org/entity/", calendar)
      ),
      type = "time"
    )
  )
}

time_items <- function() {
  list(
    Q1 = list(
      Q1 = list(
        claims = list(
          P39 = list(
            list(
              qualifiers = list(
                P580 = list(time_value("-0049-10-01T00:00:00Z", 11, "Q1985786")),
                P582 = list(time_value("-0044-03-15T00:00:00Z", 11, "Q1985786"))
              )
            ),
            list(
              qualifiers = list(
                P580 = list(time_value("+1900-00-00T00:00:00Z", 7)),
                # Same timestamp, different precision
                P582 = list(
                  time_value("+1900-00-00T00:00:00Z", 9)
                )
              )
            )
          )
        )
      )
    )
  )
}

test_that("qualifier_time_details() finds precision and calendar in the item", {
  qualifiers <- tibble::tibble(
    id = "Q1",
    property = "P39",
    qualifier_property = c("P580", "P582", "P580", "P582", "P580"),
    qualifier_value = c(
      "-0049-10-01T00:00:00Z",
      "-0044-03-15T00:00:00Z",
      "+1900-00-00T00:00:00Z",
      "1900-00-00T00:00:00Z",
      "-0001-00-00T00:00:00Z"
    ),
    qualifier_value_type = "time",
    set = c(1, 1, 2, 2, 2)
  )

  out <- qualifier_time_details(qualifiers, time_items())

  # The same timestamp is told apart by qualifier property, and a missing
  # plus sign is matched
  expect_equal(out$precision, c(11, 11, 7, 9, NA))
  expect_equal(
    out$calendar,
    c(
      "http://www.wikidata.org/entity/Q1985786",
      "http://www.wikidata.org/entity/Q1985786",
      "http://www.wikidata.org/entity/Q1985727",
      "http://www.wikidata.org/entity/Q1985727",
      NA
    )
  )
})

test_that("qualifier_time_details() ignores qualifiers that aren't times", {
  qualifiers <- tibble::tibble(
    id = "Q1",
    property = "P39",
    qualifier_property = "P642",
    qualifier_value = "Q5",
    qualifier_value_type = "wikibase-item",
    set = 1
  )

  out <- qualifier_time_details(qualifiers, time_items())
  expect_equal(out$precision, NA_real_)
  expect_equal(out$calendar, NA_character_)
})

test_that("get_qualifiers() adds dates that keep their precision", {
  local_mocked_bindings(get_wikidata_item = function(id, ...) {
    time_items()[[id]][[id]]
  })
  local_mocked_bindings(
    tw_get_qualifiers = function(id, p, ...) {
      tibble::tibble(
        id = id,
        property = p,
        qualifier_id = c("Q10", "Q10", "Q10"),
        qualifier_property = c("P580", "P582", "P580"),
        qualifier_value = c(
          "-0049-10-01T00:00:00Z",
          "-0044-03-15T00:00:00Z",
          "+1900-00-00T00:00:00Z"
        ),
        qualifier_value_type = "time",
        rank = "normal",
        set = c(1, 1, 2)
      )
    },
    tw_get_label = function(id, ...) rep("a label", length(id)),
    tw_get_property_label = function(property, ...) {
      rep("a property", length(property))
    },
    .package = "tidywikidatar"
  )

  properties <- tibble::tibble(id = "Q1", property = "P39")

  expect_warning(
    out <- get_qualifiers(properties, "en"),
    class = "weirdunits_julian_calendar"
  )

  expect_s3_class(out$date, "mdate")
  # 50 BCE to 45 BCE in astronomical years, and the 19th century
  expect_equal(
    as.character(out$date),
    c("-0048-10-01", "-0043-03-15", "1801..1900")
  )
  expect_named(out, names(empty_qualifiers()))

  # `value` keeps the minus sign of years before the common era, so 49 BCE
  # isn't read as 49 CE, and drops the plus sign
  expect_equal(out$value, c("-0049-10-01", "-0044-03-15", "1900-00-00"))
})

test_that("get_qualifiers() returns date strings without messydates", {
  local_mocked_bindings(get_wikidata_item = function(id, ...) {
    time_items()[[id]][[id]]
  })
  local_mocked_bindings(
    tw_get_qualifiers = function(id, p, ...) {
      tibble::tibble(
        id = id,
        property = p,
        qualifier_id = "Q10",
        qualifier_property = "P580",
        qualifier_value = "+1900-00-00T00:00:00Z",
        qualifier_value_type = "time",
        rank = "normal",
        set = 2
      )
    },
    tw_get_label = function(id, ...) "a label",
    tw_get_property_label = function(property, ...) "a property",
    .package = "tidywikidatar"
  )
  local_mocked_bindings(is_messydates_installed = function() FALSE)

  out <- get_qualifiers(tibble::tibble(id = "Q1", property = "P39"), "en")

  expect_type(out$date, "character")
  expect_equal(out$date, "1801..1900")
})

test_that("empty_qualifiers() has a date column", {
  expect_true("date" %in% names(empty_qualifiers()))
})
