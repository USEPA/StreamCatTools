context("Test that sc_get_comid is getting NHDPlusV21 comid for location data")

gages = readr::read_csv(system.file("extdata","Gages_flowdata.csv", 
                                                package = "StreamCatTools"))
gages <- gages[c('SOURCE_FEA','STATION_NM','LON_SITE','LAT_SITE')]

# convert to sf points (WGS84)
gages_sf <- sf::st_as_sf(gages, coords = c('LON_SITE','LAT_SITE'), crs = 4269)

test_that("sc_get_comid for sample gage coordinates (ArcGIS batch)", {
  testthat::skip_on_cran()
  gages_coms <- sc_get_comid(gages_sf)
  # Independent NLDI nwissite COMIDs, keyed by USGS station number.
  reference <- c(`14361500` = 23930602L, `14344500` = 23923164L,
                 `10378500` = 24043081L, `14341500` = 23923080L,
                 `14343000` = 23923174L, `13092500` = 24491078L,
                 `10378000` = 24043197L, `10376500` = 24044867L,
                 `14378000` = 23945035L)
  expect_equal(gages_coms, unname(reference[as.character(gages$SOURCE_FEA)]))
})
