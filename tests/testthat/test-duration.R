# A unit item with a "conversion to SI unit" (P2370) statement
unit_item <- function(
  amount = NULL,
  unit = "http://www.wikidata.org/entity/Q11574"
) {
  claims <- list()

  if (!is.null(amount)) {
    claims$P2370 <- list(list(
      mainsnak = list(
        datavalue = list(
          value = list(amount = amount, unit = unit)
        )
      )
    ))
  }

  list(claims = claims)
}

mock_unit_items <- function(env = parent.frame()) {
  items <- list(
    Q11574 = unit_item("+1"), # second
    Q573 = unit_item("+86400"), # day
    Q577 = unit_item(), # year: no conversion in Wikidata
    Q5151 = unit_item(), # month: no conversion in Wikidata
    Q25343 = unit_item("+1", "http://www.wikidata.org/entity/Q25343"), # not time
    Q39369 = unit_item("+1", "http://www.wikidata.org/entity/Q11574") # "hertz"
  )

  testthat::local_mocked_bindings(
    get_wikidata_item = function(id, ...) items[[id]],
    .env = env
  )
}

test_that("is_time_units() separates time from frequency", {
  expect_true(is_time_units(units::as_units(5, "min")))
  expect_true(is_time_units(units::as_units(1, "fortnight")))
  # udunits says hertz and seconds are convertible
  expect_false(is_time_units(units::as_units(1, "Hz")))
  expect_false(is_time_units(units::as_units(1, "m")))
})

test_that("as_weird_duration() converts units objects", {
  skip_if_not_installed("lubridate")

  out <- as_weird_duration(units::as_units(2, "hours"))
  expect_s4_class(out, "Duration")
  expect_equal(as.numeric(out), 7200)

  expect_equal(as.numeric(as_weird_duration(units::as_units(3, "d"))), 259200)
})

test_that("as_weird_duration() converts a list of units, keeping NA", {
  skip_if_not_installed("lubridate")

  out <- as_weird_duration(
    list(units::as_units(1, "min"), NA, units::as_units(1, "h"))
  )

  expect_equal(as.numeric(out), c(60, NA, 3600))
})

test_that("as_weird_duration() warns and returns NA for other units", {
  skip_if_not_installed("lubridate")

  expect_warning(
    out <- as_weird_duration(units::as_units(1:2, "m")),
    class = "weirdunits_not_duration"
  )
  expect_equal(as.numeric(out), c(NA_real_, NA_real_))

  expect_warning(
    hertz <- as_weird_duration(units::as_units(1, "Hz")),
    class = "weirdunits_not_duration"
  )
  expect_true(is.na(hertz))
})

test_that("as_weird_duration() rejects other input", {
  skip_if_not_installed("lubridate")

  expect_error(as_weird_duration("1 day"), "units")
  expect_error(as_weird_duration(1), "units")
  expect_error(as_weird_duration(tibble::tibble(value = "1")), "unit_label")
})

test_that("as_weird_duration() uses Wikidata's conversion for statements", {
  skip_if_not_installed("lubridate")
  skip_if_not_installed("tidywikidatar")
  skip_if_not_installed("httr2")
  mock_unit_items()

  properties <- tibble::tibble(
    id = "Q1",
    value = c("+2", "+1.5"),
    unit = c("Q573", "Q11574"),
    unit_label = c("day", "second")
  )

  expect_equal(as.numeric(as_weird_duration(properties)), c(172800, 1.5))
})

test_that("as_weird_duration() falls back to lubridate for years and months", {
  skip_if_not_installed("lubridate")
  skip_if_not_installed("tidywikidatar")
  skip_if_not_installed("httr2")
  mock_unit_items()

  properties <- tibble::tibble(
    id = "Q1",
    value = c("+1", "+3"),
    unit = c("Q577", "Q5151"),
    unit_label = c("year", "month")
  )

  out <- as_weird_duration(properties)

  expect_equal(out[[1]], lubridate::dyears(1))
  expect_equal(out[[2]], lubridate::dmonths(3))
})

test_that("as_weird_duration() warns for statements that aren't durations", {
  skip_if_not_installed("lubridate")
  skip_if_not_installed("tidywikidatar")
  skip_if_not_installed("httr2")
  mock_unit_items()

  properties <- tibble::tibble(
    id = "Q1",
    value = c("+4", "+1", "+2"),
    unit = c("Q25343", NA, "Q573"),
    unit_label = c("square kilometre", NA, "day")
  )

  expect_warning(
    out <- as_weird_duration(properties),
    class = "weirdunits_not_duration"
  )

  # A missing unit is NA but not an error
  expect_equal(as.numeric(out), c(NA, NA, 172800))
})

test_that("install_weird_unit() accepts a Duration", {
  skip_if_not_installed("lubridate")

  name <- install_weird_unit(
    "Test fortnight sprint",
    def = lubridate::ddays(14),
    symbol_fmt = "full"
  ) |>
    suppressMessages()
  withr::defer(suppressMessages(units::remove_unit(name = name)))

  expect_equal(
    as.numeric(
      units::set_units(units::as_units(28, "d"), name, mode = "standard")
    ),
    2
  )
})

test_that("install_weird_unit() rejects a Period or a Duration vector", {
  skip_if_not_installed("lubridate")

  expect_error(
    install_weird_unit("Test period", def = lubridate::period(3, "months")),
    "Period"
  )
  expect_error(
    install_weird_unit("Test vector", def = lubridate::ddays(1:2)),
    "single"
  )
  expect_error(
    install_weird_unit("Test na", def = lubridate::dseconds(NA)),
    "single"
  )
})

test_that("wikidata_quantity_property marks the durations", {
  durations <- wikidata_quantity_property[
    wikidata_quantity_property$lubridate_class %in% "Duration",
  ]

  expect_gt(nrow(durations), 30)
  expect_true(all(durations$dimension == "duration"))
  expect_false(any(c("P2907", "P4895") %in% durations$id))
  expect_true("P2114" %in% durations$id)
  expect_true(all(
    wikidata_quantity_property$lubridate_class %in% c("Duration", NA)
  ))
})
