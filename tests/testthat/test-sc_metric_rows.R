test_that("malformed StreamCat selectors fail before a request", {
  query <- function(...) sc_get_data(metric = "fert", aoi = "cat", ...)
  expect_error(query(comid = c("179", "abc123")), "abc123")
  expect_error(query(state = "ZZ"), "Invalid StreamCat state: ZZ")
  expect_error(query(county = "Benton"), "five-digit county FIPS")
  expect_error(query(region = "01"), "Region01")
})

test_that("empty StreamCat responses identify the requested selector", {
  empty <- jsonlite::fromJSON('{"items":[]}')
  expect_error(.sc_metric_rows(empty, "comid", "947090060", NULL), "947090060")
  expect_error(.sc_metric_rows(empty, "county", "99999", NULL), "county = 99999")
  expect_error(.sc_metric_rows(list(), "state", "OR", NULL), "missing 'items'")
  expect_error(.sc_metric_rows(list(items = list(message = "bad request")),
                               "county", "99999", NULL), "county = 99999")
})

test_that("mixed COMID results retain matches and identify missing IDs", {
  response <- list(items = data.frame(fertcat = NA_real_, comid = 179L))
  expect_warning(rows <- .sc_metric_rows(response, "comid", c("179", "947090060"), NULL),
                 "No StreamCat records returned for COMID\\(s\\): 947090060")
  expect_identical(rows, response$items[c("comid", "fertcat")])
  expect_silent(.sc_metric_rows(response, "state", "OR", NULL))
  counts <- list(items = data.frame(rowcount = 1L, columncount = 2L))
  expect_identical(.sc_metric_rows(counts, "comid", "179", TRUE), counts$items)
})
