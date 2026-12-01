# Installed units live in the global udunits database, so tests that install
# one use a unique name and size, and remove it afterwards.
local_weird_unit <- function(name, ..., env = parent.frame()) {
  suppressMessages(install_weird_unit(name, ...))
  withr::defer(
    suppressMessages(units::remove_unit(name = gsub(" ", "_", name))),
    envir = env
  )
}

test_that("weird_unit_name() replaces spaces and removes %", {
  expect_equal(weird_unit_name("Horse length"), "Horse_length")
  expect_equal(weird_unit_name("50% mile"), "_50_mile")
  expect_equal(weird_unit_name(c("a b", "c")), c("a_b", "c"))
  expect_equal(weird_unit_name(character(0)), character(0))
})

test_that("weird_unit_name() makes names udunits can parse", {
  expect_equal(weird_unit_name("St. Paul's Cathedral"), "St_Paul_s_Cathedral")
  expect_equal(weird_unit_name("Tower (building)"), "Tower_building_")
  expect_equal(weird_unit_name("Foo^2/bar-baz"), "Foo_2_bar_baz")
  expect_equal(weird_unit_name("a   b"), "a_b")
  # Leading and trailing digits get an underscore
  expect_equal(weird_unit_name("Route 66"), "Route_66_")
  expect_equal(weird_unit_name("3 body"), "_3_body")
  expect_equal(weird_unit_name("Apollo 11"), "Apollo_11_")
  expect_equal(weird_unit_name("A2B"), "A2B")
  # Latin-1 letters are kept, others replaced
  expect_equal(weird_unit_name("Caf\u00e9 length"), "Caf\u00e9_length")
  expect_equal(weird_unit_name("\u014csaka castle"), "_saka_castle")
})

test_that("weird_unit_symbol() removes vowels regardless of case", {
  expect_equal(weird_unit_symbol("Horse_length"), "Hrs_lngth")
  expect_equal(weird_unit_symbol("Alpha_Yard"), "lph_rd")
  expect_equal(weird_unit_symbol("Aeiou"), "")
  expect_equal(weird_unit_symbol("50% mile"), "_50ml")
  expect_equal(weird_unit_symbol("Apollo_11_"), "pll_11_")
  # Removing vowels can expose a leading digit
  expect_equal(weird_unit_symbol("A1b"), "_1b")
  expect_equal(weird_unit_symbol(c("Aeiou", "Horse")), c("", "Hrs"))
})

test_that("check_weird_unit_symbol() rejects symbols udunits can't parse", {
  expect_silent(check_weird_unit_symbol(c(
    "hrs",
    "a2b",
    "q",
    "tw_6_",
    "Caf\u00e9"
  )))

  expect_error(check_weird_unit_symbol("tw6"), "tw6_")
  expect_error(check_weird_unit_symbol("ab12"), "ab12_")
  expect_error(check_weird_unit_symbol("2ab"), "_2ab")
  expect_error(check_weird_unit_symbol("a b"), "a_b")
  expect_error(check_weird_unit_symbol("m^2"), "m_2_")
  expect_error(check_weird_unit_symbol(""), "Can't use")
  expect_error(check_weird_unit_symbol(NA_character_), "must be")
  expect_error(check_weird_unit_symbol(1), "must be")
  # Reports every invalid symbol
  expect_error(check_weird_unit_symbol(c("ok", "bad1", "bad2")), "bad1")
})

test_that("weird_unit_def() handles strings and units values", {
  expect_equal(weird_unit_def("8 ft"), "8 ft")
  expect_equal(weird_unit_def(character(0)), character(0))
  expect_equal(weird_unit_def(units::as_units(5, "m")), "5 m")
  expect_equal(weird_unit_def(units::as_units(5, "m/s")), "5 m/s")
})

test_that("weird_unit_def() rejects bad input", {
  expect_error(weird_unit_def(NA_character_), "single string")
  expect_error(weird_unit_def(c("1 m", "2 m")), "single string")
  expect_error(weird_unit_def(1), "single string")
  expect_error(weird_unit_def(units::as_units(1:2, "m")), "single")
  expect_error(weird_unit_def(units::as_units(NA_real_, "m")), "single")
})

test_that("install_weird_unit() installs a unit usable by name", {
  local_weird_unit("Test widget one", def = "7.5 m")

  expect_equal(
    as.numeric(units::set_units(units::as_units(15, "m"), "Test_widget_one")),
    2
  )
})

test_that("install_weird_unit() accepts a units object as def", {
  local_weird_unit("Test widget two", def = units::as_units(3, "km"))

  expect_equal(
    as.numeric(units::set_units(units::as_units(6, "km"), "Test_widget_two")),
    2
  )
})

test_that("install_weird_unit() returns the sanitized name invisibly", {
  withr::defer(suppressMessages(units::remove_unit(name = "Test_widget_three")))

  expect_invisible(
    out <- suppressMessages(
      install_weird_unit("Test widget three", def = "11.5 m")
    )
  )
  expect_equal(out, "Test_widget_three")
})

test_that("install_weird_unit() copes with % and names with no symbol", {
  local_weird_unit("Test 50% unit", def = "13.5 m")
  expect_equal(
    as.numeric(units::set_units(units::as_units(27, "m"), "Test_50_unit")),
    2
  )

  expect_message(
    install_weird_unit("Aeiou", def = "17.5 m"),
    "Can't abbreviate"
  )
  withr::defer(suppressMessages(units::remove_unit(name = "Aeiou")))
})

test_that("weird_unit_default_symbol() follows symbol_fmt", {
  expect_equal(
    weird_unit_default_symbol("Horse_length", "abbreviated"),
    "Hrs_lngth"
  )
  expect_equal(
    weird_unit_default_symbol("Horse_length", "full"),
    "Horse_length"
  )
  expect_equal(weird_unit_default_symbol("Horse_length", "none"), character(0))
  expect_error(
    weird_unit_default_symbol("Horse_length", "required"),
    "required"
  )
  expect_message(
    out <- weird_unit_default_symbol("Aeiou", "abbreviated"),
    "Can't abbreviate"
  )
  expect_equal(out, character(0))
  expect_equal(weird_unit_default_symbol(character(0), "full"), character(0))
})

test_that("install_weird_unit() uses symbol_fmt = \"full\" as the printed symbol", {
  local_weird_unit("Test widget five", def = "29.5 m", symbol_fmt = "full")

  expect_equal(
    format(units::set_units(units::as_units(59, "m"), "Test_widget_five")),
    "2 [Test_widget_five]"
  )
})

test_that("install_weird_unit(symbol_fmt = \"required\") errors before installing", {
  expect_error(
    install_weird_unit(
      "Test widget six",
      def = "31.5 m",
      symbol_fmt = "required"
    ),
    "required"
  )
  expect_error(
    units::set_units(units::as_units(1, "m"), "Test_widget_six"),
    "not recognized"
  )

  local_weird_unit(
    "Test widget six",
    symbol = "twsix",
    def = "31.5 m",
    symbol_fmt = "required"
  )
  expect_equal(
    format(units::set_units(units::as_units(63, "m"), "twsix")),
    "2 [twsix]"
  )
})

test_that("install_weird_unit() ignores symbol_fmt when symbol is supplied", {
  local_weird_unit(
    "Test widget seven",
    symbol = "twsvn",
    def = "37.5 m",
    symbol_fmt = "full"
  )
  expect_equal(
    format(units::set_units(units::as_units(75, "m"), "twsvn")),
    "2 [twsvn]"
  )
})

test_that("install_weird_unit() validates symbol_fmt", {
  expect_error(
    install_weird_unit("x", def = "1 m", symbol_fmt = "bogus"),
    "symbol_fmt"
  )
})

test_that("install_weird_unit() reports unit and cause on failure", {
  local_weird_unit("Test widget four", def = "19.5 m")

  expect_error(
    suppressMessages(install_weird_unit("Test widget four", def = "23.5 m")),
    "Can't install the unit"
  )
})

test_that("install_weird_unit() validates name", {
  expect_error(install_weird_unit(1, def = "1 m"), "must be a character")
  expect_error(
    install_weird_unit(NA_character_, def = "1 m"),
    "must be a character"
  )
})

test_that("install_weird_unit() makes units that can be used afterwards", {
  # `install_unit()` accepts these names, but `set_units()` only works
  # on the cleaned-up version.
  cases <- list(
    c("Test Route 66", "Test_Route_66_", "41.5"),
    c("Test St. Paul's", "Test_St_Paul_s", "43.5"),
    c("Test 3 body", "Test_3_body", "47.5"),
    c("Test (building) x", "Test_building_x", "53.5"),
    c("Test Caf\u00e9 y", "Test_Caf\u00e9_y", "59.5"),
    c("Test \u014csaka z", "Test_saka_z", "61.5")
  )

  for (case in cases) {
    local_weird_unit(case[[1]], def = paste(case[[3]], "m"))

    expect_equal(
      as.numeric(
        units::set_units(
          units::as_units(2 * as.numeric(case[[3]]), "m"),
          case[[2]],
          mode = "standard"
        )
      ),
      2,
      label = case[[1]]
    )
  }
})

test_that("install_weird_unit() rejects symbols that would break set_units()", {
  expect_error(
    install_weird_unit("Test widget eight", symbol = "tw8", def = "67.5 m"),
    "tw8_"
  )
  # Nothing was installed
  expect_error(
    units::set_units(units::as_units(1, "m"), "Test_widget_eight"),
    "not recognized"
  )
})

test_that("install_weird_unit(symbol_fmt = \"abbreviated\") makes usable symbols", {
  local_weird_unit("Test Route 77", def = "71.5 m")

  expect_equal(
    format(units::set_units(units::as_units(143, "m"), "Test_Route_77_")),
    "2 [Tst_Rt_77_]"
  )
})
