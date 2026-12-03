context("Test that sc_get_nlcd is pulling in StreamCat API data")

test_that("sc_get_nlcd validates every year before querying", {
  testthat::local_mocked_bindings(sc_get_data = function(metric, ...) metric)
  for (years in list(c("2019", "2020"), "2019, 2020")) {
    expect_error(sc_get_nlcd(year = years), "Invalid NLCD year: 2020.*2016, 2019")
  }
  metrics <- strsplit(sc_get_nlcd(year = "2016, 2019"), ",", fixed = TRUE)[[1]]
  expect_length(metrics, 32L)
  expect_setequal(sub(".*([0-9]{4})$", "\\1", metrics), c("2016", "2019"))
})


test_that("sc_get_nlcd for a sample COMID returns a data frame", {
  testthat::skip_on_cran()
  df <- sc_get_nlcd(year='2019', aoi='cat',
                comid='179,1337,1337420')
  skip_if_api_unavailable(df, "StreamCat NLCD API")
  expect_true(exists("df"))
  expect_equal(nrow(df), 3)
  expect_equal(ncol(df), 17)
})

test_that("sc_get_nlcd for a county and ws metrics returns a data frame", {
  testthat::skip_on_cran()
  df <- sc_get_nlcd(year='2006, 2019', aoi='ws',
                county='41003')
  skip_if_api_unavailable(df, "StreamCat NLCD API")
  expect_true(exists("df"))
  expect_equal(nrow(df), 632)
  expect_equal(ncol(df), 33)
})
