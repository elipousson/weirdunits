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
    ] == "time"
  ))
})
