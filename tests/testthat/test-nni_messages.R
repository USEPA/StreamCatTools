test_that("both NNI wrappers accept metric columns missing from the catalog", {
  response <- data.frame(comid = 179L, n_ags_2017ws = 1, p_cr_2017cat = 2)
  fetch <- function(metric, ...) {
    expect_false(any(strsplit(metric, ",", fixed = TRUE)[[1]] == ""))
    .metric_name_message("catalog mismatch", c("n_ags_2017", "p_cr_2017"))
    response
  }
  testthat::local_mocked_bindings(sc_get_data = fetch, lc_get_data = fetch)
  for (get_nni in list(sc_get_nni, lc_get_nni)) {
    expect_silent(out <- get_nni(year = "2017", aoi = "cat,ws", comid = 179))
    expect_identical(out, response)
  }
})

test_that("NNI catalog diagnostics survive incomplete results and failures", {
  fetch <- function(result) {
    .metric_name_message("catalog mismatch", "n_ags_2017")
    result
  }
  for (result in list(NULL, data.frame(n_ags_2017ws = numeric()),
                      data.frame(comid = 179L, p_cr_2017ws = 1),
                      data.frame(rowcount = 1L))) {
    expect_message(.with_nni_catalog_check(fetch(result)), "catalog mismatch")
  }
  expect_message(expect_error(.with_nni_catalog_check(fetch(stop("request failed"))),
                              "request failed"), "catalog mismatch")
  expect_message(.with_nni_catalog_check(message("other diagnostic")), "other diagnostic")
  expect_message(fetch(NULL), "catalog mismatch")
})
