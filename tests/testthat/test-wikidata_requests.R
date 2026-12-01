skip_if_not_installed("httr2")
skip_if_not_installed("tidywikidatar")

entity_response <- function(id = "Q1", claims = list()) {
  httr2::response_json(
    body = list(
      entities = rlang::set_names(list(list(id = id, claims = claims)), id)
    )
  )
}

local_clean_item_cache <- function(env = parent.frame()) {
  rm(list = ls(wikidata_item_cache), envir = wikidata_item_cache)
  withr::defer(
    rm(list = ls(wikidata_item_cache), envir = wikidata_item_cache),
    envir = env
  )
}

test_that("wikidata_wait() and wikidata_retry() use options", {
  expect_equal(wikidata_wait(), 0.25)
  expect_equal(wikidata_retry(), 3)

  withr::local_options(
    weirdunits.wikidata_wait = 2,
    weirdunits.wikidata_retry = 5
  )
  expect_equal(wikidata_wait(), 2)
  expect_equal(wikidata_retry(), 5)
})

test_that("get_wikidata_item() returns the entity", {
  local_clean_item_cache()
  withr::local_options(weirdunits.wikidata_wait = 0)
  httr2::local_mocked_responses(list(entity_response("Q1", list(P1 = "x"))))

  item <- get_wikidata_item("Q1")

  expect_equal(item$id, "Q1")
  expect_equal(item$claims$P1, "x")
})

test_that("get_wikidata_item() requests the item once per session", {
  local_clean_item_cache()
  withr::local_options(weirdunits.wikidata_wait = 0)

  n <- 0
  httr2::local_mocked_responses(function(req) {
    n <<- n + 1
    entity_response("Q1")
  })

  get_wikidata_item("Q1")
  get_wikidata_item("Q1")

  expect_equal(n, 1)
})

test_that("get_wikidata_item() sends the tidywikidatar user agent", {
  local_clean_item_cache()
  withr::local_options(weirdunits.wikidata_wait = 0)
  withr::defer(tidywikidatar::tw_set_user_agent(NULL))
  tidywikidatar::tw_set_user_agent("test-agent/1.0")

  agent <- NULL
  httr2::local_mocked_responses(function(req) {
    agent <<- req$options$useragent
    entity_response("Q1")
  })

  get_wikidata_item("Q1")

  # tidywikidatar::tw_get_item() sends the string "user_agent" instead.
  expect_equal(agent, "test-agent/1.0")
})

test_that("get_wikidata_item() retries and throttles using the options", {
  local_clean_item_cache()
  withr::local_options(
    weirdunits.wikidata_wait = 0.5,
    weirdunits.wikidata_retry = 4
  )

  policies <- NULL
  httr2::local_mocked_responses(function(req) {
    policies <<- req$policies
    entity_response("Q1")
  })

  get_wikidata_item("Q1")

  expect_equal(policies$retry_max_tries, 4)
  expect_false(is.null(policies$throttle))
})

test_that("get_wikidata_item() doesn't throttle if the wait is 0", {
  local_clean_item_cache()
  withr::local_options(weirdunits.wikidata_wait = 0)

  policies <- NULL
  httr2::local_mocked_responses(function(req) {
    policies <<- req$policies
    entity_response("Q1")
  })

  get_wikidata_item("Q1")

  expect_null(policies$throttle)
})

test_that("get_wikidata_item() explains failed requests and doesn't cache them", {
  local_clean_item_cache()
  withr::local_options(
    weirdunits.wikidata_wait = 0,
    weirdunits.wikidata_retry = 1
  )

  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 429)
  })

  expect_error(get_wikidata_item("Q1"), "Can't get Wikidata item")
  expect_null(wikidata_item_cache[["Q1"]])
})

test_that("get_wikidata_item() returns an empty list if there is no entity", {
  local_clean_item_cache()
  withr::local_options(weirdunits.wikidata_wait = 0)
  httr2::local_mocked_responses(list(httr2::response_json(
    body = list(entities = list())
  )))

  expect_equal(get_wikidata_item("Q1"), list())
})

# Live tests make real requests to Wikidata, which rate limits. Opt in with
# `WEIRDUNITS_LIVE_TESTS=true`.
test_that("tw_get_qualified_property() works against Wikidata", {
  skip_on_cran()
  skip_if_offline("www.wikidata.org")
  skip_if_not(
    identical(Sys.getenv("WEIRDUNITS_LIVE_TESTS"), "true"),
    "Set WEIRDUNITS_LIVE_TESTS=true to run tests that use Wikidata."
  )

  local_clean_item_cache()
  withr::defer(tidywikidatar::tw_disable_cache())
  tidywikidatar::tw_enable_cache(SQLite = TRUE)
  tidywikidatar::tw_set_cache_folder(withr::local_tempdir())

  out <- tw_get_qualified_property(
    "Q7061741",
    unit_property$conversion_to_SI_unit
  )

  expect_equal(out$properties$unit_label, "metre")
  expect_equal(out$properties$unit_value[[1]], units::as_units(2.4, "m"))
})
