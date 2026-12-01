# Requests to Wikidata
#
# tidywikidatar::tw_get_item() can't be used here: it has no cache, no wait,
# and (as of 0.6.2) calls `httr2::req_user_agent(string = "user_agent")`, so
# every request is sent with the literal user agent "user_agent" no matter what
# `tidywikidatar::tw_set_user_agent()` is set to. Wikimedia asks clients to
# identify themselves and rate limits those that don't.

#' Seconds to wait between Wikidata requests
#'
#' Set the option `weirdunits.wikidata_wait` to change it. Passed to the `wait`
#' argument of tidywikidatar functions and used to throttle requests made by
#' this package.
#' @noRd
wikidata_wait <- function() {
  getOption("weirdunits.wikidata_wait", 0.25)
}

#' Maximum number of tries for a Wikidata request
#'
#' Set the option `weirdunits.wikidata_retry` to change it. tidywikidatar
#' defaults to 10, which can wait for minutes when Wikidata is rate limiting.
#' @noRd
wikidata_retry <- function() {
  getOption("weirdunits.wikidata_retry", 3)
}

# Items already fetched in this R session, by ID.
wikidata_item_cache <- new.env(parent = emptyenv())

#' Get a Wikidata item
#'
#' Requests are throttled, retried (honoring `Retry-After`), identify
#' themselves with [tidywikidatar::tw_get_user_agent()], and are cached for the
#' rest of the R session.
#'
#' @param id A single Wikidata entity ID.
#' @returns The entity as a list (labels, claims, and so on).
#' @noRd
get_wikidata_item <- function(id, call = rlang::caller_env()) {
  cached <- wikidata_item_cache[[id]]

  if (!is.null(cached)) {
    return(cached)
  }

  req <- httr2::request("https://www.wikidata.org/w/api.php") |>
    httr2::req_url_query(action = "wbgetentities", ids = id, format = "json") |>
    httr2::req_user_agent(tidywikidatar::tw_get_user_agent()) |>
    httr2::req_retry(max_tries = max(1, wikidata_retry()))

  if (wikidata_wait() > 0) {
    req <- httr2::req_throttle(req, rate = 1 / wikidata_wait())
  }

  resp <- tryCatch(
    httr2::req_perform(req),
    error = function(cnd) {
      cli::cli_abort(
        c(
          "Can't get Wikidata item {.val {id}}.",
          "i" = "Wikidata may be rate limiting requests. Wait a few minutes, enable caching with {.fn tidywikidatar::tw_enable_cache}, or increase the {.code weirdunits.wikidata_wait} option."
        ),
        parent = cnd,
        call = call
      )
    }
  )

  entities <- httr2::resp_body_json(resp)[["entities"]]

  # `wbgetentities` returns the entity under the ID it resolves to, which is
  # different from `id` if the item is a redirect.
  item <- if (length(entities) > 0) entities[[1]] else list()

  assign(id, item, envir = wikidata_item_cache)

  item
}
