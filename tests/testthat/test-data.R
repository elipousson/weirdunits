test_that("unit_property is a subset of wikidata_quantity_property", {
  expect_true(
    all(unlist(unit_property) %in% wikidata_quantity_property[["id"]])
  )
})

test_that("wikidata_quantity_property has unique IDs and names", {
  expect_false(anyDuplicated(wikidata_quantity_property[["id"]]) > 0)
  expect_false(anyDuplicated(wikidata_quantity_property[["name"]]) > 0)
})

test_that("wikidata_quantity_property uses the documented kinds", {
  expect_in(
    wikidata_quantity_property[["kind"]],
    c("physical", "money", "ratio", "count", "other", "unspecified", "date")
  )
  expect_true(all(
    wikidata_quantity_property[["datatype"]][
      wikidata_quantity_property[["kind"]] == "date"
    ] ==
      "time"
  ))
})

test_that("notable_structures has the documented columns and units", {
  expect_named(
    notable_structures,
    c(
      "qid",
      "name",
      "label",
      "description",
      "class",
      "sitelinks",
      "height",
      "length",
      "width",
      "diameter",
      "area",
      "volume",
      "mass"
    )
  )

  expected_units <- c(
    height = "m",
    length = "m",
    width = "m",
    diameter = "m",
    area = "m^2",
    volume = "m^3",
    mass = "kg"
  )

  for (measurement in names(expected_units)) {
    x <- notable_structures[[measurement]]
    expect_s3_class(x, "units")
    expect_equal(
      units::deparse_unit(x),
      units::deparse_unit(units::as_units(1, expected_units[[measurement]])),
      label = measurement
    )
  }
})

test_that("notable_structures has one row per structure", {
  expect_match(notable_structures$qid, "^Q[0-9]+$")
  expect_false(anyDuplicated(notable_structures$qid) > 0)
  expect_false(anyNA(notable_structures$name))
  expect_false(anyNA(notable_structures$class))
  expect_type(notable_structures$sitelinks, "integer")
})

test_that("notable_structures names can be installed as units", {
  names <- weird_unit_name(notable_structures$name)

  expect_true(all(nzchar(names)))
  expect_false(anyDuplicated(names) > 0)
})

test_that("every structure in notable_structures has a measurement", {
  measurements <- c(
    "height",
    "length",
    "width",
    "diameter",
    "area",
    "volume",
    "mass"
  )
  has_value <- vapply(
    measurements,
    \(x) !is.na(notable_structures[[x]]),
    logical(nrow(notable_structures))
  )

  expect_true(all(rowSums(has_value) > 0))
})

test_that("notable_structures values are plausible for structures", {
  in_range <- function(x, min, max) {
    all(is.na(x) | (as.numeric(x) >= min & as.numeric(x) <= max))
  }

  expect_true(in_range(notable_structures$height, 1, 2000))
  expect_true(in_range(notable_structures$length, 1, 2e5))
  expect_true(in_range(notable_structures$width, 1, 1e4))
  expect_true(in_range(notable_structures$area, 100, 1e8))
  expect_true(in_range(notable_structures$volume, 1e3, 1e10))
  expect_true(in_range(notable_structures$mass, 1e3, 1e10))
})

test_that("a row of notable_structures can define a unit", {
  structure <- notable_structures[which.max(notable_structures$sitelinks), ]
  name <- weird_unit_name(structure$name)
  # Not every structure has a height
  measurement <- structure$height

  skip_if(is.na(measurement), "Most notable structure has no height.")

  suppressMessages(install_weird_unit(structure$name, def = measurement))
  withr::defer(suppressMessages(units::remove_unit(name = name)))

  expect_equal(
    as.numeric(
      units::set_units(2 * measurement, name, mode = "standard")
    ),
    2
  )
})
