f_has_python_gis <- function() {
  py <- Sys.which("python3")
  if (!nzchar(py)) return(FALSE)
  res <- suppressWarnings(system2(
    py,
    args = c("-B", "-c", shQuote("import numpy, scipy, osgeo.gdal")),
    stdout = TRUE, stderr = TRUE
  ))
  is.null(attr(res, "status")) || identical(attr(res, "status"), 0L)
}

test_that("f_run_master_raster_pipeline builds 4-bit physical, 7-state buildable, flood-fill, EDT fill, and coarse COGs", {
  skip_if_not(f_has_python_gis(), "python3 with numpy/scipy/osgeo.gdal not available")

  tmp_root <- tempfile("lu_build_test_")
  dir.create(tmp_root, recursive = TRUE)
  on.exit(unlink(tmp_root, recursive = TRUE, force = TRUE), add = TRUE)

  # 100 x 100 grid at 30m in EPSG:5070 (divisible by 5 and 10 -> 20x20 150m, 10x10 300m)
  # Center near lon = -96, lat ~ 35..45 so lat=40 residual snap can be exercised if needed
  # In EPSG:5070, x in [0, 3000], y in [1800000, 1803000]
  ext <- c(0, 3000, 1800000, 1803000)
  tmpl <- terra::rast(nrows = 100, ncols = 100, xmin = ext[1], xmax = ext[2],
                      ymin = ext[3], ymax = ext[4], crs = "EPSG:5070")

  # Two DEM tiles: older (2014-01-01) has a -9999 void patch; newer (2016-01-01) patches half of it,
  # leaving 4 pixels as intentional CONUS DEM voids to test pre-clamp QA scan
  r_dem_old <- tmpl
  terra::values(r_dem_old) <- 100.0
  # Make rows 10..20 steep (> 20% grade -> 6m rise per 30m)
  mat_old <- matrix(100.0, nrow = 100, ncol = 100)
  for (r in 10:25) mat_old[r, ] <- 100.0 + (r - 10) * 10.0
  mat_old[30:35, 30:35] <- -9999.0
  terra::values(r_dem_old) <- as.vector(t(mat_old))
  dem_old_f <- file.path(tmp_root, "dem_old.tif")
  terra::writeRaster(r_dem_old, dem_old_f, overwrite = TRUE)

  r_dem_new <- tmpl
  mat_new <- matrix(NA_real_, nrow = 100, ncol = 100)
  mat_new[30:35, 30:33] <- 100.0  # patches cols 30..33, leaves 34..35 void
  terra::values(r_dem_new) <- as.vector(t(mat_new))
  dem_new_f <- file.path(tmp_root, "dem_new.tif")
  terra::writeRaster(r_dem_new, dem_new_f, overwrite = TRUE, NAflag = -9999)

  # NLCD 2011 & 2001 (with interior 0 sliver inside US to test EDT fill)
  nlcd11_mat <- matrix(41L, nrow = 100, ncol = 100)  # Forest (open buildable)
  nlcd11_mat[15:20, 40:50] <- 90L  # Wetlands overlapping steep slope rows 15..20 -> bit0 | bit2 = 5!
  nlcd11_mat[40:50, 40:50] <- 11L  # Inland water -> bit1 = 2
  nlcd11_mat[55:60, 40:50] <- 12L  # Ice/snow -> bit3 = 8
  nlcd11_mat[65:70, 40:50] <- 22L  # Developed (flat) -> buildable code 1
  nlcd11_mat[12:14, 60:65] <- 23L  # Developed on steep slope -> buildable code 2
  nlcd11_mat[75:77, 75:77] <- 0L   # Interior US sliver to be filled via halo-padded EDT from 41
  r_n11 <- tmpl
  terra::values(r_n11) <- as.vector(t(nlcd11_mat))
  n11_f <- file.path(tmp_root, "nlcd2011.tif")
  terra::writeRaster(r_n11, n11_f, datatype = "INT1U", overwrite = TRUE)

  nlcd01_mat <- nlcd11_mat
  nlcd01_mat[65:70, 40:50] <- 41L  # Undeveloped in 2001
  r_n01 <- tmpl
  terra::values(r_n01) <- as.vector(t(nlcd01_mat))
  n01_f <- file.path(tmp_root, "nlcd2001.tif")
  terra::writeRaster(r_n01, n01_f, datatype = "INT1U", overwrite = TRUE)

  # Vector masks:
  # US: x in [300, 2700], y in [1800300, 1802700] (cols 11..90, rows 11..90)
  # CA: x in [0, 3000], y in [1802700, 1803000] (top 10 rows -> code 22)
  # GL water: seals top-right bay x in [2400, 2700], y in [1800300, 1802700]
  # Outer ocean: left/bottom/right edges flood in where walkable -> code 21
  mk_poly <- function(xmin, xmax, ymin, ymax) {
    sf::st_polygon(list(rbind(
      c(xmin, ymin), c(xmax, ymin), c(xmax, ymax), c(xmin, ymax), c(xmin, ymin)
    )))
  }
  us_sf <- sf::st_sf(id = 1L, geometry = sf::st_sfc(mk_poly(300, 2400, 1800300, 1802700), crs = 5070L))
  ca_sf <- sf::st_sf(id = 1L, geometry = sf::st_sfc(mk_poly(0, 3000, 1802700, 1803000), crs = 5070L))
  mx_sf <- sf::st_sf(id = character(0), geometry = sf::st_sfc(crs = 5070L))
  gl_sf <- sf::st_sf(id = 1L, geometry = sf::st_sfc(mk_poly(2400, 2700, 1800300, 1802700), crs = 5070L))

  # NPS parks: one valid park, one excluded MISS, one NA UNIT_CODE ("LOWE")
  parks_sf <- sf::st_sf(
    UNIT_CODE = c("YELL", "MISS", NA_character_),
    STATE = c("WY", "MN", "MA"),
    geometry = sf::st_sfc(
      mk_poly(330, 510, 1800330, 1800510),   # open park (code 3)
      mk_poly(540, 660, 1800330, 1800510),   # excluded -> buildable_open (code 0)
      mk_poly(1200, 1500, 1800900, 1801050), # NA UNIT_CODE preserved -> park_dev / park_open
      crs = 5070L
    )
  )

  # Duplicate Step-A longlat slope tiles
  r_s1 <- terra::rast(nrows = 20, ncols = 20, xmin = -96.5, xmax = -96.0, ymin = 39.0, ymax = 39.5, crs = "EPSG:4269")
  terra::values(r_s1) <- 5.0
  r_s2 <- r_s1
  terra::values(r_s2) <- 15.0
  s1_f <- file.path(tmp_root, "slope_dup1.tif")
  s2_f <- file.path(tmp_root, "slope_dup2.tif")
  terra::writeRaster(r_s1, s1_f, overwrite = TRUE)
  terra::writeRaster(r_s2, s2_f, overwrite = TRUE)

  out_dir <- file.path(tmp_root, "out")
  work_dir <- file.path(tmp_root, "work")

  res <- LandUnavailabilityR:::f_run_master_raster_pipeline(
    dem_files = c(dem_new_f, dem_old_f),
    dem_pub_dates = c("2016-01-01", "2014-01-01"),  # intentionally unsorted input
    nlcd_2011_files = n11_f,
    nlcd_2001_files = n01_f,
    us_states_sf = us_sf,
    ca_mask_sf = ca_sf,
    mx_mask_sf = mx_sf,
    gl_water_sf = gl_sf,
    nps_parks_sf = parks_sf,
    out_dir = out_dir,
    work_dir = work_dir,
    slope11_files = c(s1_f, s2_f),
    build_step_a_slope = TRUE,
    grid_extent = ext,
    grid_res = 30
  )

  expect_true(file.exists(res$master_dem_slope))
  expect_true(file.exists(res$master_lu_phys))
  expect_true(file.exists(res$master_lu_phys_150m))
  expect_true(file.exists(res$master_lu_phys_300m))
  expect_true(file.exists(res$master_buildable_2001))
  expect_true(file.exists(res$master_buildable_2011))
  expect_true(file.exists(res$master_buildable_2001_150m))
  expect_true(file.exists(res$master_buildable_2011_150m))
  expect_true(file.exists(res$master_step_a_slope11))

  # QA checks
  expect_gt(res$qa$dem_void_count, 0)
  expect_equal(res$qa$interior_fill_2011_count, 9) # 3x3 sliver filled via EDT
  expect_equal(res$qa$step_a_dedup_pairs, 1)

  # Check 4-bit physical raster values
  r_phys <- terra::rast(res$master_lu_phys)
  vals_phys <- terra::values(r_phys, mat = FALSE)
  expect_false(anyNA(vals_phys))
  expect_true(all(vals_phys %in% c(0:15, 20:23)))
  # Check bit0 + bit2 overlap (code 5) exists!
  expect_true(any(vals_phys == 5))
  expect_true(any(vals_phys == 20)) # GL
  expect_true(any(vals_phys == 21)) # Ocean flood
  expect_true(any(vals_phys == 22)) # CA

  # Check Step-A VRT native longlat average (5 + 15)/2 = 10
  r_stepa <- terra::rast(res$master_step_a_slope11)
  expect_true(terra::is.lonlat(r_stepa))
  expect_equal(unique(as.numeric(terra::values(r_stepa))), 10, tolerance = 1e-5)

  # Check 150m & 300m coarse grids match exact 30m mean
  r_300 <- terra::rast(res$master_lu_phys_300m)
  expect_equal(terra::nlyr(r_300), 10L)
  expect_equal(terra::ncol(r_300), 10L)
  expect_equal(terra::nrow(r_300), 10L)
  mean_ca_30m <- mean(vals_phys == 22)
  mean_ca_300m <- mean(terra::values(r_300[["foreign_ca"]], mat = FALSE))
  expect_equal(mean_ca_300m, mean_ca_30m, tolerance = 1e-6)
})
