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
