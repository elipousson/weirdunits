skip_if_not_installed("messydates")

test_that("as_weird_date() keeps the precision of Wikidata times", {
  out <- as_weird_date(
    c(
      "+2021-04-25T00:00:00Z",
      "+1887-05-00T00:00:00Z",
      "+1886-00-00T00:00:00Z",
      "+1880-00-00T00:00:00Z"
    ),
    precision = c(11, 10, 9, 8)
  )

  expect_s3_class(out, "mdate")
  expect_equal(
    as.character(out),
    c("2021-04-25", "1887-05", "1886", "188X")
  )
})

test_that("as_weird_date() converts Wikidata BCE years to astronomical years", {
  # Wikidata's -0044 is 44 BCE; messydates (EDTF) has a year 0, so 44 BCE is -0043
  out <- as_weird_date("-0044-03-15T00:00:00Z", precision = 11)
  expect_equal(as.character(out), "-0043-03-15")

  # 1 BCE is year 0
  out <- as_weird_date("-0001-00-00T00:00:00Z", precision = 9)
  expect_equal(as.character(out), "0000")
})

test_that("as_weird_date() returns NA for missing and unsupported values", {
  expect_warning(
    out <- as_weird_date(
      c("+1886-00-00T00:00:00Z", "+2000-00-00T00:00:00Z", NA),
      precision = c(9, 6, 9)
    ),
    class = "weirdunits_unsupported_precision"
  )
  expect_equal(as.character(out), c("1886", NA, NA))

  # Decades and centuries before the common era aren't supported
  expect_warning(
    out <- as_weird_date(
      c("-0100-00-00T00:00:00Z", "-0100-00-00T00:00:00Z"),
      precision = c(8, 7)
    ),
    class = "weirdunits_unsupported_precision"
  )
  expect_equal(as.character(out), c(NA_character_, NA_character_))

  # Year 0 isn't a century (Wikidata has some placeholder values like this)
  expect_warning(
    as_weird_date("+0000-00-00T00:00:00Z", precision = 7),
    class = "weirdunits_unsupported_precision"
  )
})

test_that("as_weird_date() warns about Julian calendar dates", {
  julian <- "http://www.wikidata.org/entity/Q1985786"
  gregorian <- "http://www.wikidata.org/entity/Q1985727"

  expect_warning(
    out <- as_weird_date(
      c("-0044-03-15T00:00:00Z", "+2021-04-25T00:00:00Z"),
      precision = 11,
      calendar = c(julian, gregorian)
    ),
    class = "weirdunits_julian_calendar"
  )
  expect_equal(as.character(out), c("-0043-03-15", "2021-04-25"))

  # Year precision doesn't depend on the calendar
  expect_no_warning(
    as_weird_date("+1886-00-00T00:00:00Z", precision = 9, calendar = julian)
  )
})

test_that("as_weird_date() checks its input", {
  expect_error(as_weird_date(1886, precision = 9), "character")
  expect_error(
    as_weird_date(c("+1886-00-00T00:00:00Z"), precision = c(9, 9)),
    "precision"
  )
  expect_error(
    as_weird_date("1886", precision = 9),
    "Wikidata time"
  )
})

test_that("as_weird_date() converts centuries to year ranges", {
  # Wikidata's Nth century is years (N - 1) * 100 + 1 to N * 100, and the
  # stored year can be anywhere in it: +1600 is the 16th century, +1601 the 17th.
  century <- function(year) {
    as.character(as_weird_date(
      sprintf("+%04d-00-00T00:00:00Z", year),
      precision = 7
    ))
  }

  expect_equal(century(1600), "1501..1600")
  expect_equal(century(1601), "1601..1700")
  expect_equal(century(1700), "1601..1700")
  expect_equal(century(1701), "1701..1800")
  expect_equal(century(1800), "1701..1800")
  # Stored years from real floruit statements
  expect_equal(century(1578), "1501..1600")
  expect_equal(century(1676), "1601..1700")
  # The first century CE
  expect_equal(century(1), "0001..0100")
  expect_equal(century(100), "0001..0100")
})

test_that("as_weird_date() converts any year in a decade to that decade", {
  decade <- function(year) {
    as.character(as_weird_date(
      sprintf("+%04d-00-00T00:00:00Z", year),
      precision = 8
    ))
  }

  expect_equal(decade(1880), "188X")
  expect_equal(decade(1881), "188X")
  expect_equal(decade(1889), "188X")
  expect_equal(decade(1890), "189X")
  expect_equal(decade(880), "088X")
})

test_that("as_weird_date() accepts times without a plus sign", {
  # tidywikidatar::tw_get_qualifiers() keeps the sign only for negative years
  expect_equal(
    as.character(as_weird_date("1887-05-00T00:00:00Z", precision = 10)),
    "1887-05"
  )
})
