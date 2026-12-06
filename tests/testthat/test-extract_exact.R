test_that("lu_extract_exact computes Option A1 shares, bitmask unions, and empty geometry guards", {
  tmp_dir <- tempfile("lu_extract_test_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  # 20 x 20 raster at 30m in EPSG:5070: x in [0, 600], y in [0, 600]
  r <- terra::rast(nrows = 20, ncols = 20, xmin = 0, xmax = 600, ymin = 0, ymax = 600, crs = "EPSG:5070")
  mat <- matrix(0L, nrow = 20, ncol = 20)
  # Top half (rows 1..10, y in [300, 600]): CA (22)
  mat[1:10, ] <- 22L
  # Bottom-left (rows 11..20, cols 1..5): steep + wetlands overlap (bit0 + bit2 = 5)
  mat[11:20, 1:5] <- 5L
  # Bottom-mid-left (rows 11..20, cols 6..10): ocean (21)
  mat[11:20, 6:10] <- 21L
  # Bottom-right (rows 11..20, cols 11..20): US dry flat (0)
  terra::values(r) <- as.vector(t(mat))
  lu_path <- file.path(tmp_dir, "lu_phys.tif")
  terra::writeRaster(r, lu_path, datatype = "INT1U", overwrite = TRUE)

  mk_poly <- function(xmin, xmax, ymin, ymax) {
    sf::st_polygon(list(rbind(
      c(xmin, ymin), c(xmax, ymin), c(xmax, ymax), c(xmin, ymax), c(xmin, ymin)
    )))
  }

  geoms <- sf::st_sf(
    GEOID = c("straddle_ca", "pure_ca", "us_only", "empty_geom", "zero_area"),
    tag = c("a", "b", "c", "d", "e"),
    geometry = sf::st_sfc(
      mk_poly(0, 600, 0, 600),        # 50% CA, 12.5% code5, 12.5% ocean, 25% dry
      mk_poly(0, 300, 300, 600),      # 100% CA -> us_plus_water_area = 0, shares NA
      mk_poly(0, 600, 0, 300),        # 25% code5 (slope & wet), 25% ocean, 50% dry
      sf::st_polygon(),               # Empty geometry
      sf::st_polygon(list(rbind(c(10, 10), c(10, 10), c(10, 10), c(10, 10)))), # Zero area
      crs = 5070L
    )
  )

  out <- lu_extract_exact(lu_path, geoms, id_col = "GEOID", extra_id_cols = "tag", chunk_size = 2L)
  expect_s3_class(out, "data.table")
  expect_equal(nrow(out), 5L)
  expect_equal(out$GEOID, geoms$GEOID)
  expect_equal(out$tag, geoms$tag)

  # straddle_ca: 50% CA => us_plus_water_area is 50% of 0.36 km2 = 0.18 km2
  # Over us_plus_water: 25% steep, 25% wetlands, 25% ocean, total_unavail_union = 50% (NOT 75%!)
  r1 <- out[GEOID == "straddle_ca"]
  expect_equal(r1$total_area_km2, 0.36, tolerance = 1e-8)
  expect_equal(r1$us_plus_water_area_km2, 0.18, tolerance = 1e-8)
  expect_equal(r1$foreign_ca_pct, 50, tolerance = 1e-6)
  expect_equal(r1$slope_pct, 25, tolerance = 1e-6)
  expect_equal(r1$wetlands_pct, 25, tolerance = 1e-6)
  expect_equal(r1$ocean_pct, 25, tolerance = 1e-6)
  expect_equal(r1$water_pct, 25, tolerance = 1e-6)
  expect_equal(r1$total_unavail_union_pct, 50, tolerance = 1e-6)

  # pure_ca
  r2 <- out[GEOID == "pure_ca"]
  expect_equal(r2$us_plus_water_area_km2, 0, tolerance = 1e-12)
  expect_true(is.na(r2$slope_pct))
  expect_true(is.na(r2$total_unavail_union_pct))
  expect_equal(r2$foreign_ca_pct, 100, tolerance = 1e-6)

  # empty and zero-area
  for (id in c("empty_geom", "zero_area")) {
    rr <- out[GEOID == id]
    expect_equal(rr$total_area_km2, 0)
    expect_equal(rr$us_plus_water_area_km2, 0)
    expect_true(is.na(rr$slope_pct))
    expect_true(is.na(rr$foreign_ca_pct))
  }
})

test_that("lu_extract_buildable computes SDL metrics and straddler 30m routing", {
  tmp_dir <- tempfile("lu_buildable_test_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  # 10 x 10 30m raster: x in [0, 300], y in [0, 300]
  r30 <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 300, ymin = 0, ymax = 300, crs = "EPSG:5070")
  mat <- matrix(0L, nrow = 10, ncol = 10)
  mat[1:5, 1:5] <- 1L   # 25% dev_flat
  mat[1:5, 6:10] <- 2L  # 25% dev_steep
  mat[6:10, 1:5] <- 3L  # 25% park_open
  # [6:10, 6:10] -> 25% buildable_open (0)
  terra::values(r30) <- as.vector(t(mat))
  p30 <- file.path(tmp_dir, "b30.tif")
  terra::writeRaster(r30, p30, datatype = "INT1U", overwrite = TRUE)

  # Matching 150m 7-band raster (2 x 2)
  bands <- lapply(0:6, function(k) {
    rk <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 300, ymin = 0, ymax = 300, crs = "EPSG:5070")
    v <- c(
      mean(mat[1:5, 1:5] == k), mean(mat[1:5, 6:10] == k),
      mean(mat[6:10, 1:5] == k), mean(mat[6:10, 6:10] == k)
    )
    terra::values(rk) <- v
    rk
  })
  r150 <- terra::rast(bands)
  names(r150) <- c("buildable_open", "dev_flat", "dev_steep", "park_open", "park_dev", "phys_unavail", "foreign")
  p150 <- file.path(tmp_dir, "b150.tif")
  terra::writeRaster(r150, p150, datatype = "FLT4S", overwrite = TRUE)

  full_box <- sf::st_sf(
    GEOID = c("full", "empty"),
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0, 0), c(300, 0), c(300, 300), c(0, 300), c(0, 0)))),
      sf::st_polygon(),
      crs = 5070L
    )
  )

  res <- lu_extract_buildable(p150, full_box, straddler_30m_rast_path = p30)
  r_full <- res[GEOID == "full"]
  # us_dry_developable = 0.25 + 0.25 + 0.25 = 0.75 of 0.09 km2 = 0.0675 km2
  expect_equal(r_full$us_dry_developable_km2, 0.0675, tolerance = 1e-8)
  expect_equal(r_full$sdl_all_dev, (0.25 + 0.25) / 0.75, tolerance = 1e-6)
  expect_equal(r_full$sdl_flat, 0.25 / (0.25 + 0.25), tolerance = 1e-6)
  expect_equal(r_full$tol_1000km2, r_full$buildable_open_km2 / 1000, tolerance = 1e-10)

  r_emp <- res[GEOID == "empty"]
  expect_equal(r_emp$total_area_km2, 0)
  expect_true(is.na(r_emp$sdl_all_dev))
  expect_true(is.na(r_emp$sdl_flat))
})

test_that("lu_extract_exact handles GEOMETRYCOLLECTION inputs with single and holed polygons", {
  tmp_dir <- tempfile("lu_gc_test_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 300, ymin = 0, ymax = 300, crs = "EPSG:5070")
  mat <- matrix(0L, nrow = 10, ncol = 10)
  mat[1:5, ] <- 1L # top half steep slope (y in [150, 300])
  terra::values(r) <- as.vector(t(mat))
  p <- file.path(tmp_dir, "lu.tif")
  terra::writeRaster(r, p, datatype = "INT1U", overwrite = TRUE)

  poly_simple <- sf::st_polygon(list(rbind(c(0, 0), c(300, 0), c(300, 300), c(0, 300), c(0, 0))))
  gc1 <- sf::st_geometrycollection(list(poly_simple, sf::st_point(c(150, 150))))

  outer_r <- rbind(c(0, 0), c(300, 0), c(300, 300), c(0, 300), c(0, 0))
  hole_r <- rbind(c(60, 150), c(60, 240), c(240, 240), c(240, 150), c(60, 150))
  poly_hole <- sf::st_polygon(list(outer_r, hole_r))
  gc2 <- sf::st_geometrycollection(list(
    poly_hole,
    sf::st_linestring(rbind(c(0, 0), c(300, 300)))
  ))

  gc_sf <- sf::st_sf(
    GEOID = c("gc_simple", "gc_hole"),
    geometry = sf::st_sfc(gc1, gc2, crs = 5070L)
  )
  out <- lu_extract_exact(p, gc_sf)
  expect_equal(nrow(out), 2L)
  expect_equal(out[GEOID == "gc_simple"]$slope_pct, 50, tolerance = 1e-6)
  # Hole removes 180x90 = 16,200 m2 from top (slope) half (45,000 -> 28,800 m2), total = 90,000 - 16,200 = 73,800 m2
  expect_equal(out[GEOID == "gc_hole"]$total_area_km2, 0.0738, tolerance = 1e-8)
  expect_equal(out[GEOID == "gc_hole"]$slope_pct, 100 * 28800 / 73800, tolerance = 1e-6)
})

test_that("lu_extract_buildable and lu_extract_exact enforce C-1/M-1/M-6 coverage, shoreline straddler, and CRS/layer guards", {
  tmp_dir <- tempfile("lu_guards_test_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  # 50 x 50 30m raster (1500m x 1500m = 2.25 km2 > 1.0 km2!)
  r30 <- terra::rast(nrows = 50, ncols = 50, xmin = 0, xmax = 1500, ymin = 0, ymax = 1500, crs = "EPSG:5070")
  mat30 <- matrix(0L, nrow = 50, ncol = 50)
  mat30[1:25, ] <- 1L    # top half: dev_flat (1)
  mat30[26:30, ] <- 5L   # thin shoreline/phys_unavail band (5) -> creates 0 < f5 < 1 straddler on >= 1 km2 poly!
  terra::values(r30) <- as.vector(t(mat30))
  p30 <- file.path(tmp_dir, "b30.tif")
  terra::writeRaster(r30, p30, datatype = "INT1U", overwrite = TRUE)

  # Matching 150m 7-band raster (10 x 10) WITH C-1 zero-truncation on bottom 5 rows (rows 6..10)
  block5 <- function(m) {
    a <- matrix(as.numeric(m), nrow = 50, ncol = 50)
    dim(a) <- c(5L, 10L, 5L, 10L)
    apply(a, c(2L, 4L), mean)
  }
  r150_good <- terra::rast(lapply(0:6, function(k) {
    rk <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 1500, ymin = 0, ymax = 1500, crs = "EPSG:5070")
    terra::values(rk) <- as.vector(t(block5(mat30 == k)))
    rk
  }))
  names(r150_good) <- c("buildable_open", "dev_flat", "dev_steep", "park_open", "park_dev", "phys_unavail", "foreign")
  p150_good <- file.path(tmp_dir, "b150_good.tif")
  terra::writeRaster(r150_good, p150_good, datatype = "FLT4S", overwrite = TRUE)

  # Corrupt bottom half of 150m raster (rows 6..10 -> all 0.0 across all 7 bands)
  r150_bad <- terra::rast(lapply(0:6, function(k) {
    rk <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 1500, ymin = 0, ymax = 1500, crs = "EPSG:5070")
    m <- block5(mat30 == k)
    m[6:10, ] <- 0
    terra::values(rk) <- as.vector(t(m))
    rk
  }))
  names(r150_bad) <- names(r150_good)
  p150_bad <- file.path(tmp_dir, "b150_bad.tif")
  terra::writeRaster(r150_bad, p150_bad, datatype = "FLT4S", overwrite = TRUE)

  # Large polygon (>= 1.0 km2) straddling both f5 band and corrupted bottom seam
  big_poly <- sf::st_sf(
    GEOID = "big_strad",
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0, 0), c(1500, 0), c(1500, 1500), c(0, 1500), c(0, 0)))),
      crs = 5070L
    )
  )

  # 1. Without 30m fallback, corrupted 150m raster MUST error on f_covered < 1 - 1e-3
  expect_error(lu_extract_buildable(p150_bad, big_poly), "invalid class coverage")

  # 2. With 30m fallback, f_cov < 1 - 1e-4 routes seam straddler to 30m and matches 30m exactly
  res_rescued <- lu_extract_buildable(p150_bad, big_poly, straddler_30m_rast_path = p30)
  res_30 <- lu_extract_buildable(p30, big_poly)
  expect_equal(res_rescued$us_dry_developable_km2, res_30$us_dry_developable_km2, tolerance = 1e-10)
  expect_equal(res_rescued$sdl_all_dev, res_30$sdl_all_dev, tolerance = 1e-10)

  # 3. Shoreline/phys_unavail straddler (0 < f5 < 1) on >= 1 km2 polygon routes to 30m
  #    Build a polygon cutting mid-150m-cell through the f5 band (y in [600, 1500] + 60m offset = 1.26 km2)
  shore_poly <- sf::st_sf(
    GEOID = "shore_big",
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0, 660), c(1500, 660), c(1500, 1500), c(0, 1500), c(0, 660)))),
      crs = 5070L
    )
  )
  res_shore_hyb <- lu_extract_buildable(p150_good, shore_poly, straddler_30m_rast_path = p30)
  res_shore_30 <- lu_extract_buildable(p30, shore_poly)
  expect_equal(res_shore_hyb$us_dry_developable_km2, res_shore_30$us_dry_developable_km2, tolerance = 1e-10)

  # 4. straddler_30m_rast_path layer-count and CRS validation
  expect_error(
    lu_extract_buildable(p150_good, big_poly, straddler_30m_rast_path = p150_good),
    "1-layer raster"
  )
  r30_4326 <- terra::rast(nrows = 10, ncols = 10, xmin = -96, xmax = -95, ymin = 39, ymax = 40, crs = "EPSG:4326")
  terra::values(r30_4326) <- 0L
  p30_4326 <- file.path(tmp_dir, "b30_4326.tif")
  terra::writeRaster(r30_4326, p30_4326, datatype = "INT1U", overwrite = TRUE)
  expect_error(
    lu_extract_buildable(p150_good, big_poly, straddler_30m_rast_path = p30_4326),
    "CRS mismatch"
  )

  # 5. lu_extract_exact rejects corrupted multi-band (f_covered < 1 - 1e-3) and invalid 1-layer codes
  r10_bad <- terra::rast(lapply(1:10, function(k) {
    rk <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 1500, ymin = 0, ymax = 1500, crs = "EPSG:5070")
    terra::values(rk) <- if (k == 10) c(rep(1, 50), rep(0, 50)) else 0
    rk
  }))
  names(r10_bad) <- c("slope", "ocean", "great_lakes", "inland_water", "wetlands",
                      "ice_snow", "union_phys", "foreign_ca", "foreign_mx", "us_plus_water")
  p10_bad <- file.path(tmp_dir, "lu10_bad.tif")
  terra::writeRaster(r10_bad, p10_bad, datatype = "FLT4S", overwrite = TRUE)
  expect_error(lu_extract_exact(p10_bad, big_poly), "invalid class coverage")

  # Invalid 1-layer physical code (e.g. 19) is rejected by f_covered guard
  r_badcode <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 300, ymin = 0, ymax = 300, crs = "EPSG:5070")
  terra::values(r_badcode) <- 19L
  p_badcode <- file.path(tmp_dir, "lu_badcode.tif")
  terra::writeRaster(r_badcode, p_badcode, datatype = "INT1U", overwrite = TRUE)
  small_poly <- sf::st_sf(
    GEOID = "p1",
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0, 0), c(300, 0), c(300, 300), c(0, 300), c(0, 0)))),
      crs = 5070L
    )
  )
  expect_error(lu_extract_exact(p_badcode, small_poly), "invalid class coverage")

  # Truly OOB polygon on healthy multi-band raster returns 0 area / NA shares without crashing
  far_poly <- sf::st_sf(
    GEOID = "far_oob",
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(5000, 5000), c(6000, 5000), c(6000, 6000), c(5000, 6000), c(5000, 5000)))),
      crs = 5070L
    )
  )
  oob_res <- lu_extract_buildable(p150_good, far_poly)
  expect_equal(oob_res$us_dry_developable_km2, 0)
  expect_true(is.na(oob_res$sdl_all_dev))
})
