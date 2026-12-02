test_that("wikidata_unit_string() translates Wikidata labels", {
  expect_equal(wikidata_unit_string("metre"), "metre")
  expect_equal(wikidata_unit_string("square kilometre"), "kilometre^2")
  expect_equal(wikidata_unit_string("cubic metre"), "metre^3")
  expect_equal(wikidata_unit_string("kilometre per hour"), "kilometre/hour")
  expect_equal(
    wikidata_unit_string("square metre per second"),
    "metre^2/second"
  )
})

test_that("as_wikidata_units() returns units objects", {
  expect_equal(
    as_wikidata_units(2, "square mile"),
    units::as_units(2, "mile^2")
  )
  expect_equal(
    units::set_units(as_wikidata_units(60, "kilometre per hour"), "km/h"),
    units::as_units(60, "km/h")
  )
})

test_that("as_wikidata_units() passes NA labels through", {
  expect_identical(as_wikidata_units(1, NA_character_), NA)
})

test_that("as_wikidata_units() warns and returns NA for unknown units", {
  expect_warning(
    out <- as_wikidata_units(1, "football pitch"),
    "football pitch"
  )
  expect_identical(out, NA)
})
