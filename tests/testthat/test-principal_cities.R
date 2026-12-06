test_that("lu_match_principal_cities enforces -pop majority-area matching, UTF-8, and conus_only", {
  mk_poly <- function(xmin, xmax, ymin, ymax) {
    sf::st_polygon(list(rbind(
      c(xmin, ymin), c(xmax, ymin), c(xmax, ymax), c(xmin, ymax), c(xmin, ymin)
    )))
  }

  # 4 CBSAs: two CONUS (with UTF-8 names), Anchorage AK, San Juan PR
  cbsa_sf <- sf::st_sf(
    GEOID = c("15860", "21580", "11260", "41980"),
    NAME = c("Cañon City, CO", "Española, NM", "Anchorage, AK", "San Juan-Bayamón, PR"),
    geometry = sf::st_sfc(
      mk_poly(0, 10000, 1000000, 1010000),
      mk_poly(10000, 20000, 1000000, 1010000),
      mk_poly(50000, 60000, 1000000, 1010000),
      mk_poly(70000, 80000, 1000000, 1010000),
      crs = 5070L
    )
  )

  # Convert one name to latin1 to test UTF-8 normalization
  latin_nm <- iconv("Cañon City", from = "UTF-8", to = "latin1")

  # Places:
  # - Big straddler (pop 500k) has 40% inside 15860 and 60% inside 21580 -> matches 21580, skipped by 15860!
  # - Tie-break test in 15860: P_B (pop 20k) vs P_A (pop 20k) -> deterministic P_A wins!
  places_sf <- sf::st_sf(
    GISJOIN = c("G08_STRAD", "G08_B", "G08_A", "G02_ANC", "G72_SJU"),
    NAME = c("Española", "Tie B", latin_nm, "Anchorage", "San Juan"),
    geometry = sf::st_sfc(
      mk_poly(6000, 16000, 1002000, 1008000), # 40% in 15860, 60% in 21580
      mk_poly(1000, 3000, 1001000, 1003000),  # 100% in 15860
      mk_poly(4000, 6000, 1001000, 1003000),  # 100% in 15860
      mk_poly(51000, 55000, 1001000, 1005000),# 100% in 11260
      mk_poly(71000, 75000, 1001000, 1005000),# 100% in 41980
      crs = 5070L
    )
  )

  pop_dt <- data.table::data.table(
    GISJOIN = c("G08_STRAD", "G08_B", "G08_A", "G02_ANC", "G72_SJU"),
    pop = c(500000, 20000, 20000, 290000, 340000)
  )

  # CONUS-only default
  res_conus <- lu_match_principal_cities(cbsa_sf, places_sf, pop_dt, conus_only = TRUE)
  expect_equal(nrow(res_conus), 2L)
  expect_equal(res_conus$GEOID, c("15860", "21580"))
  expect_equal(res_conus$place_GISJOIN, c("G08_A", "G08_STRAD"))
  expect_true(all(res_conus$overlap_share > 0.5))
  expect_true(all(validUTF8(res_conus$NAME)))
  expect_true(all(validUTF8(res_conus$place_NAME)))
  expect_s3_class(res_conus$place_centroid, "sfc_POINT")

  # Full US + PR (File 10 compat mode)
  res_all <- lu_match_principal_cities(cbsa_sf, places_sf, pop_dt, conus_only = FALSE)
  expect_equal(nrow(res_all), 4L)
  expect_equal(data.table::uniqueN(res_all$place_GISJOIN), 4L)
  expect_equal(res_all$place_GISJOIN[res_all$GEOID == "11260"], "G02_ANC")
  expect_equal(res_all$place_GISJOIN[res_all$GEOID == "41980"], "G72_SJU")

  # M-6: overlap_thresh strictly in (0, 1)
  expect_error(lu_match_principal_cities(cbsa_sf, places_sf, pop_dt, overlap_thresh = 1), "\\(0, 1\\)")
  expect_error(lu_match_principal_cities(cbsa_sf, places_sf, pop_dt, overlap_thresh = 0), "\\(0, 1\\)")
})
