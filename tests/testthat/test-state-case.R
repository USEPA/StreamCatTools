test_that("StreamCat and LakeCat send uppercase state abbreviations", {
  testthat::local_mocked_bindings(sc_get_params = function(param) "fert")
  for (fetch in list(sc_get_data, lc_get_data)) {
    for (state in list("RI", "ri", "Ri", c("ri", " Ma "), "ri, ma")) {
      sent <- NULL
      httr2::with_mocked_responses(function(req) {
        sent <<- utils::URLdecode(as.character(req$body$data$state))
        httr2::response(body = charToRaw('{"items":[{"comid":179,"fertcat":1}]}'))
      }, fetch(state = state, metric = "fert", aoi = "cat"))
      expect_identical(sent, if (identical(toupper(state), "RI")) "RI" else "RI,MA")
    }
  }
  expect_error(sc_get_data(state = "zz", metric = "fert", aoi = "cat"), "Invalid StreamCat state: ZZ")
})
