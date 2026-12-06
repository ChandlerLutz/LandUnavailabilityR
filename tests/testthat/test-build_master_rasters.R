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

f_python_script_dir <- function() {
  sf_py <- system.file("python", "build_rasters.py", package = "LandUnavailabilityR")
  if (!nzchar(sf_py) || !file.exists(sf_py)) {
    sf_py <- file.path("inst", "python", "build_rasters.py")
  }
  dirname(sf_py)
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

  # Check 150m & 300m coarse grids match exact 30m mean and satisfy exact band-sum == 1.0
  r_150 <- terra::rast(res$master_lu_phys_150m)
  expect_equal(terra::nlyr(r_150), 10L)
  lu150_part <- terra::values(r_150[["foreign_ca"]], mat = FALSE) +
    terra::values(r_150[["foreign_mx"]], mat = FALSE) +
    terra::values(r_150[["us_plus_water"]], mat = FALSE)
  expect_true(all(abs(lu150_part - 1.0) < 1e-5))

  r_300 <- terra::rast(res$master_lu_phys_300m)
  expect_equal(terra::nlyr(r_300), 10L)
  expect_equal(terra::ncol(r_300), 10L)
  expect_equal(terra::nrow(r_300), 10L)
  lu300_part <- terra::values(r_300[["foreign_ca"]], mat = FALSE) +
    terra::values(r_300[["foreign_mx"]], mat = FALSE) +
    terra::values(r_300[["us_plus_water"]], mat = FALSE)
  expect_true(all(abs(lu300_part - 1.0) < 1e-5))
  mean_ca_30m <- mean(vals_phys == 22)
  mean_ca_300m <- mean(terra::values(r_300[["foreign_ca"]], mat = FALSE))
  expect_equal(mean_ca_300m, mean_ca_30m, tolerance = 1e-6)

  # Check 30m and 150m buildable rasters (2001 & 2011) have valid codes and band sum == 1.0
  for (b30_key in c("master_buildable_2001", "master_buildable_2011")) {
    rb30 <- terra::rast(res[[b30_key]])
    vb30 <- terra::values(rb30, mat = FALSE)
    expect_false(anyNA(vb30))
    expect_true(all(vb30 %in% 0:6))
  }
  for (b150_key in c("master_buildable_2001_150m", "master_buildable_2011_150m")) {
    rb150 <- terra::rast(res[[b150_key]])
    expect_equal(terra::nlyr(rb150), 7L)
    mat_b150 <- terra::values(rb150, mat = TRUE)
    expect_false(anyNA(mat_b150))
    expect_true(all(abs(rowSums(mat_b150) - 1.0) < 1e-5))
  }

  # Eager deletion of intermediate BigTIFFs in work_dir
  expect_false(file.exists(file.path(work_dir, "tmp_master_buildable_2011.tif")))
  expect_false(file.exists(file.path(work_dir, "tmp_buildable_2011_150m.tif")))
  expect_false(file.exists(file.path(work_dir, "tmp_master_lu_phys.tif")))
  expect_false(file.exists(file.path(work_dir, "tmp_lu_phys_150m.tif")))
})

test_that("H-1/M-6/C-1 topological partition handles bays, GL harbors, CA+GL precedence, breakwater pockets, MX slivers, M-6 erosion, and 512-row seams", {
  skip_if_not(f_has_python_gis(), "python3 with numpy/scipy/osgeo.gdal not available")

  tmp_root <- tempfile("lu_h1_test_")
  dir.create(tmp_root, recursive = TRUE)
  on.exit(unlink(tmp_root, recursive = TRUE, force = TRUE), add = TRUE)

  # 600 rows x 120 cols at 30m (> 512-row streaming block seam AND divisible by 10!)
  # x in [0, 3600], y in [1500000, 1518000] (~36.5 deg N, strictly < 40 deg N!)
  nrow_g <- 600L
  ncol_g <- 120L
  ext <- c(0, ncol_g * 30, 1500000, 1500000 + nrow_g * 30)
  tmpl <- terra::rast(nrows = nrow_g, ncols = ncol_g, xmin = ext[1], xmax = ext[2],
                      ymin = ext[3], ymax = ext[4], crs = "EPSG:5070")

  # Helper: pixel rectangle (0-indexed inclusive [r0, r1], [c0, c1]) -> EPSG:5070 polygon
  px_poly <- function(r0, r1, c0, c1) {
    xmin <- ext[1] + c0 * 30
    xmax <- ext[1] + (c1 + 1) * 30
    ymax <- ext[4] - r0 * 30
    ymin <- ext[4] - (r1 + 1) * 30
    sf::st_polygon(list(rbind(
      c(xmin, ymin), c(xmax, ymin), c(xmax, ymax), c(xmin, ymax), c(xmin, ymin)
    )))
  }

  # Flat DEM (100m everywhere)
  r_dem <- tmpl
  terra::values(r_dem) <- 100.0
  dem_f <- file.path(tmp_root, "dem.tif")
  terra::writeRaster(r_dem, dem_f, overwrite = TRUE)

  # NLCD 2011: 11 (open water) everywhere except 41 (forest) inside main US body;
  # For M-6 erosion test inside Scenario 1 coastal bay (0-idx rows 200..202, cols 10..12):
  # nlcd11 = 11 (water), nlcd01 = 41 (forest in 2001 that eroded by 2011)
  n11_mat <- matrix(11L, nrow = nrow_g, ncol = ncol_g)
  n11_mat[11:590, 6:100] <- 41L # R 1-indexed (0-idx rows 10..589, cols 5..99)
  # Carve NLCD=11 water inside all test pockets so they enter is_res_gap (not is_ext_us):
  # 1. Enclosed coastal bay (0-idx rows 200..210, cols 10..18)
  n11_mat[201:211, 11:19] <- 11L
  # 2. US GL harbor touching GL (0-idx rows 150..160, cols 90..99)
  n11_mat[151:161, 91:100] <- 11L
  # 3. CA+GL channel touching CA (row 9) & GL (col 100) (0-idx rows 10..20, cols 90..99)
  n11_mat[11:21, 91:100] <- 11L
  # 4. Breakwater-isolated GL pocket (0-idx rows 250..260, cols 90..95)
  n11_mat[251:261, 91:96] <- 11L
  # 5a. MX-touching border sliver (0-idx rows 580..589, cols 50..60)
  n11_mat[581:590, 51:61] <- 11L
  # 5b. Isolated (F,F,F) MX border pocket (0-idx rows 580..585, cols 70..78)
  n11_mat[581:586, 71:79] <- 11L
  # 6a. Cross-seam pocket ending at row 511 (0-idx rows 508..511, cols 30..36)
  n11_mat[509:512, 31:37] <- 11L
  # 6b. Cross-seam pocket starting at row 512 (0-idx rows 512..515, cols 50..56)
  n11_mat[513:516, 51:57] <- 11L

  n01_mat <- n11_mat
  # M-6: 2001 forest -> 2011 open water in corner of Scenario 1 coastal bay (0-idx rows 200..202, cols 10..12)
  n01_mat[201:203, 11:13] <- 41L

  r_n11 <- tmpl
  terra::values(r_n11) <- as.vector(t(n11_mat))
  n11_f <- file.path(tmp_root, "n11.tif")
  terra::writeRaster(r_n11, n11_f, datatype = "INT1U", overwrite = TRUE)

  r_n01 <- tmpl
  terra::values(r_n01) <- as.vector(t(n01_mat))
  n01_f <- file.path(tmp_root, "n01.tif")
  terra::writeRaster(r_n01, n01_f, datatype = "INT1U", overwrite = TRUE)

  # Vector masks:
  # Left cols 0..4 stay open to outer border -> ocean flood (21)
  # Top rows 0..9: CA (22), PLUS two cross-seam CA strips:
  #   - for 6a: row 512..513, cols 30..36 (immediately BELOW 511 seam!)
  #   - for 6b: row 510..511, cols 50..56 (immediately ABOVE 512 seam!)
  ca_sf <- sf::st_sf(
    id = 1:3,
    geometry = sf::st_sfc(
      px_poly(0, 9, 0, 119),
      px_poly(512, 513, 30, 36),
      px_poly(510, 511, 50, 56),
      crs = 5070L
    )
  )

  # Bottom rows 590..599: MX (23)
  mx_sf <- sf::st_sf(
    id = 1L,
    geometry = sf::st_sfc(px_poly(590, 599, 0, 119), crs = 5070L)
  )

  # Right side rows 10..400, cols 100..119: GL (20), PLUS two GL flank patches for 6a & 6b
  # (so if cross-seam CA touch were missed, 6a/6b would wrongly classify as GL (20)!)
  gl_sf <- sf::st_sf(
    id = 1:3,
    geometry = sf::st_sfc(
      px_poly(10, 400, 100, 119),
      px_poly(508, 511, 37, 38),
      px_poly(512, 515, 57, 58),
      crs = 5070L
    )
  )

  # US polygon = main interior [rows 10..589, cols 5..99] + [rows 401..589, cols 100..119]
  # minus all 8 carved walkable pockets and the tiny cross-seam CA/GL patches
  us_base <- sf::st_union(sf::st_sfc(
    px_poly(10, 589, 5, 99),
    px_poly(401, 589, 100, 119),
    crs = 5070L
  ))
  holes <- sf::st_union(sf::st_sfc(
    px_poly(200, 210, 10, 18),  # 1: coastal bay
    px_poly(150, 160, 90, 99),  # 2: US GL harbor
    px_poly(10, 20, 90, 99),    # 3: CA+GL channel
    px_poly(250, 260, 90, 95),  # 4: breakwater GL pocket
    px_poly(580, 589, 50, 60),  # 5a: MX-touching sliver
    px_poly(580, 585, 70, 78),  # 5b: isolated MX pocket
    px_poly(508, 511, 30, 36),  # 6a: cross-seam (ends row 511)
    px_poly(512, 513, 30, 36),  # 6a CA below seam
    px_poly(508, 511, 37, 38),  # 6a GL flank
    px_poly(512, 515, 50, 56),  # 6b: cross-seam (starts row 512)
    px_poly(510, 511, 50, 56),  # 6b CA above seam
    px_poly(512, 515, 57, 58),  # 6b GL flank
    crs = 5070L
  ))
  us_geom <- sf::st_difference(us_base, holes)
  us_sf <- sf::st_sf(id = 1L, geometry = us_geom)
  parks_sf <- sf::st_sf(UNIT_CODE = character(0), STATE = character(0), geometry = sf::st_sfc(crs = 5070L))

  out_dir <- file.path(tmp_root, "out")
  work_dir <- file.path(tmp_root, "work")

  res <- LandUnavailabilityR:::f_run_master_raster_pipeline(
    dem_files = dem_f,
    dem_pub_dates = "2020-01-01",
    nlcd_2011_files = n11_f,
    nlcd_2001_files = n01_f,
    us_states_sf = us_sf,
    ca_mask_sf = ca_sf,
    mx_mask_sf = mx_sf,
    gl_water_sf = gl_sf,
    nps_parks_sf = parks_sf,
    out_dir = out_dir,
    work_dir = work_dir,
    build_step_a_slope = FALSE,
    grid_extent = ext,
    grid_res = 30
  )

  # Read outputs as row-major matrices [1..600, 1..120] (R 1-idx = 0-idx + 1)
  to_mat <- function(path) {
    r <- terra::rast(path)
    matrix(terra::values(r, mat = FALSE), nrow = nrow_g, ncol = ncol_g, byrow = TRUE)
  }
  phys <- to_mat(res$master_lu_phys)
  slp <- to_mat(res$master_dem_slope)
  b01 <- to_mat(res$master_buildable_2001)
  b11 <- to_mat(res$master_buildable_2011)

  # Scenario 1 (non-eroded coastal bay pixels at ~36.5N): MUST be ocean (21), NOT foreign_mx (23)!
  expect_true(all(phys[204:211, 11:19] == 21L))
  expect_true(all(slp[204:211, 11:19] == 254L))
  expect_true(all(b11[204:211, 11:19] == 5L))

  # Scenario 7 (M-6 eroded 2001 land inside Scenario 1 pocket): US water (2) in phys,
  # buildable_open (0) in 2001, phys_unavail (5) in 2011
  expect_true(all(phys[201:203, 11:13] == 2L))
  expect_true(all(b01[201:203, 11:13] == 0L))
  expect_true(all(b11[201:203, 11:13] == 5L))

  # Scenario 2 (US Great Lakes harbor touching GL): MUST be great_lakes (20)
  expect_true(all(phys[151:161, 91:100] == 20L))
  expect_true(all(slp[151:161, 91:100] == 254L))

  # Scenario 3 (Canadian GL water touching CA + GL): CA precedence -> foreign_ca (22)
  expect_true(all(phys[11:21, 91:100] == 22L))
  expect_true(all(slp[11:21, 91:100] == 255L))
  expect_true(all(b11[11:21, 91:100] == 6L))

  # Scenario 4 (breakwater-isolated (F,F,F) GL pocket): nearest EDT -> great_lakes (20)
  expect_true(all(phys[251:261, 91:96] == 20L))

  # Scenario 5a & 5b (MX-touching sliver + isolated MX border pocket): foreign_mx (23)
  expect_true(all(phys[581:590, 51:61] == 23L))
  expect_true(all(phys[581:586, 71:79] == 23L))

  # Scenario 6a (cross-512-row seam: pocket ends row 511, touches CA ONLY at row 512 + GL on flank)
  expect_true(all(phys[509:512, 31:37] == 22L))

  # Scenario 6b (cross-512-row seam: pocket starts row 512, touches CA ONLY at row 511 + GL on flank)
  expect_true(all(phys[513:516, 51:57] == 22L))

  # QA telemetry includes new residual_gl_count and residual_ocean_count
  expect_gt(res$qa$residual_ocean_count, 0)
  expect_gt(res$qa$residual_gl_count, 0)
  expect_gt(res$qa$residual_ca_count, 0)
  expect_gt(res$qa$residual_mx_count, 0)

  # C-1 multi-tile height check (> 512 rows): ALL rows of 30m & 150m buildable_2011 populated
  expect_true(all(b11[513:600, ] %in% 0:6))
  expect_gt(sum(b11[513:600, ]), 0)
  rb11_150 <- terra::rast(res$master_buildable_2011_150m)
  mat_b11_150 <- terra::values(rb11_150, mat = TRUE)
  expect_equal(nrow(mat_b11_150), (nrow_g / 5L) * (ncol_g / 5L))
  expect_true(all(abs(rowSums(mat_b11_150) - 1.0) < 1e-5))

  # Verify coarse-EDT path (edt_ds_fac = 10, i.e., 300m downsampling) also works cleanly
  py <- Sys.which("python3")
  script_dir <- f_python_script_dir()
  py_code <- sprintf(
    paste(
      "import sys, os; sys.path.insert(0, %s)",
      "import build_rasters as br",
      "wd = %s",
      "oc, rr, ng, fac = br.run_streaming_rle_flood_fill(",
      "  os.path.join(wd, 'mask_us_state.tif'), os.path.join(wd, 'mask_ca_land.tif'),",
      "  os.path.join(wd, 'mask_mx_land.tif'), os.path.join(wd, 'mask_gl_water.tif'),",
      "  600, 120, res=30.0, edt_ds_fac=10)",
      "assert fac == 10 and ng is not None and ng.shape == (60, 12)",
      "assert ng[20, 1] == 21, f'bay got {ng[20, 1]}'",
      "assert ng[25, 9] == 20, f'gl breakwater got {ng[25, 9]}'",
      "assert ng[58, 7] == 23, f'mx pocket got {ng[58, 7]}'",
      sep = "\n"
    ),
    shQuote(script_dir), shQuote(work_dir)
  )
  py_res <- suppressWarnings(system2(py, args = c("-B", "-c", shQuote(py_code)), stdout = TRUE, stderr = TRUE))
  expect_true(is.null(attr(py_res, "status")) || identical(attr(py_res, "status"), 0L))
})

test_that("H-5 build_step_a_slope_vrt preserves Float64 -1.7e308 nodata on mixed singleton + duplicate-pair tiles", {
  skip_if_not(f_has_python_gis(), "python3 with numpy/scipy/osgeo.gdal not available")

  tmp_root <- tempfile("lu_h5_test_")
  dir.create(tmp_root, recursive = TRUE)
  on.exit(unlink(tmp_root, recursive = TRUE, force = TRUE), add = TRUE)

  py <- Sys.which("python3")
  script_dir <- f_python_script_dir()

  out_dir <- file.path(tmp_root, "out")
  dir.create(out_dir, recursive = TRUE)

  # Build 1 singleton + 1 duplicate pair in Float64 with -1.7e308 nodata, then invoke build_step_a_slope_vrt
  py_code <- sprintf(
    paste(
      "import sys, os, numpy as np",
      "from osgeo import gdal, osr",
      "gdal.UseExceptions()",
      "sys.path.insert(0, %s)",
      "import build_rasters as br",
      "td = %s; out_dir = %s",
      "srs = osr.SpatialReference(); srs.ImportFromEPSG(4269); wkt = srs.ExportToWkt()",
      "nd = -1.7e308",
      "def mk(name, xmin, arr):",
      "    p = os.path.join(td, name)",
      "    ds = gdal.GetDriverByName('GTiff').Create(p, 20, 20, 1, gdal.GDT_Float64)",
      "    ds.SetGeoTransform((xmin, 0.025, 0, 39.5, 0, -0.025)); ds.SetProjection(wkt)",
      "    b = ds.GetRasterBand(1); b.SetNoDataValue(nd); b.WriteArray(arr)",
      "    br.close_dataset(ds, p); return p",
      "a_sing = np.full((20, 20), 7.5, dtype=np.float64); a_sing[0, 0] = nd",
      "a_d1 = np.full((20, 20), 5.0, dtype=np.float64); a_d1[0, 0] = nd; a_d1[0, 1] = nd",
      "a_d2 = np.full((20, 20), 15.0, dtype=np.float64); a_d2[0, 0] = nd; a_d2[0, 1] = 12.0",
      "f_s = mk('sing.tif', -97.0, a_sing)",
      "f_d1 = mk('dup1.tif', -96.5, a_d1)",
      "f_d2 = mk('dup2.tif', -96.5, a_d2)",
      "vrt_path, n_dedup = br.build_step_a_slope_vrt([f_s, f_d1, f_d2], out_dir)",
      "assert n_dedup == 1",
      "ds_d = gdal.Open(os.path.join(out_dir, 'step_a_slope11_dedup', 'dedup_0001.tif'), gdal.GA_ReadOnly)",
      "assert ds_d.GetRasterBand(1).DataType == gdal.GDT_Float64",
      "assert ds_d.GetRasterBand(1).GetNoDataValue() == nd",
      "br.close_dataset(ds_d, 'dedup_0001.tif', flush=False)",
      sep = "\n"
    ),
    shQuote(script_dir), shQuote(tmp_root), shQuote(out_dir)
  )
  py_res <- suppressWarnings(system2(py, args = c("-B", "-c", shQuote(py_code)), stdout = TRUE, stderr = TRUE))
  expect_true(is.null(attr(py_res, "status")) || identical(attr(py_res, "status"), 0L))

  vrt_path <- file.path(out_dir, "master_step_a_slope11.vrt")
  expect_true(file.exists(vrt_path))
  r_vrt <- terra::rast(vrt_path)
  expect_true(terra::is.lonlat(r_vrt))
  expect_equal(terra::nrow(r_vrt), 20L)
  expect_equal(terra::ncol(r_vrt), 40L)

  mat_v <- matrix(terra::values(r_vrt, mat = FALSE), nrow = 20L, ncol = 40L, byrow = TRUE)
  # Left half (cols 1..20): singleton tile = 7.5 with [1, 1] = NA
  expect_true(is.na(mat_v[1, 1]))
  expect_equal(mat_v[10, 10], 7.5, tolerance = 1e-12)
  # Right half (cols 21..40): dedup tile = 10.0 average, [1, 21] = NA, [1, 22] = 12.0 (only d2 valid)
  expect_true(is.na(mat_v[1, 21]))
  expect_equal(mat_v[1, 22], 12.0, tolerance = 1e-12)
  expect_equal(mat_v[10, 30], 10.0, tolerance = 1e-12)
  # Verify zero -9999 or -Inf sentinel leakage
  fin_vals <- mat_v[!is.na(mat_v)]
  expect_true(all(is.finite(fin_vals) & fin_vals > 0))
})

test_that("C-1 post-COG verifiers reject zeroed bottom stripes on both 150m float and 30m uint8 COGs", {
  skip_if_not(f_has_python_gis(), "python3 with numpy/scipy/osgeo.gdal not available")

  tmp_root <- tempfile("lu_c1_verify_")
  dir.create(tmp_root, recursive = TRUE)
  on.exit(unlink(tmp_root, recursive = TRUE, force = TRUE), add = TRUE)

  py <- Sys.which("python3")
  script_dir <- f_python_script_dir()

  py_code <- sprintf(
    paste(
      "import sys, os, numpy as np",
      "from osgeo import gdal, osr",
      "gdal.UseExceptions()",
      "sys.path.insert(0, %s)",
      "import build_rasters as br",
      "td = %s",
      "srs = osr.SpatialReference(); srs.ImportFromEPSG(5070); wkt = srs.ExportToWkt()",
      "# 1. Truncated 7-band float COG (bottom half zeroed)",
      "src_f = os.path.join(td, 'bad_f_src.tif'); cog_f = os.path.join(td, 'bad_f.tif')",
      "ds = br.create_tiled_tif(src_f, 20, 20, 7, gdal.GDT_Float32, (0, 150, 0, 3000, 0, -150), wkt, predictor=3)",
      "arr = np.zeros((20, 20), dtype=np.float32); arr[:10, :] = 1.0",
      "ds.GetRasterBand(1).WriteArray(arr)",
      "for b in range(2, 8): ds.GetRasterBand(b).WriteArray(np.zeros((20, 20), dtype=np.float32))",
      "br.close_dataset(ds, src_f)",
      "br.translate_to_cog(src_f, cog_f, is_float=True)",
      "caught_f = False",
      "try:",
      "    br.verify_float_cog_stripes(cog_f, 20, 20, {1,2,3,4,5,6,7}, is_150m=True)",
      "except RuntimeError:",
      "    caught_f = True",
      "assert caught_f, 'verify_float_cog_stripes failed to catch zeroed bottom stripe!'",
      "# 2. Truncated uint8 COG (bottom row zeroed vs non-zero expected sum)",
      "src_u = os.path.join(td, 'bad_u_src.tif'); cog_u = os.path.join(td, 'bad_u.tif')",
      "ds2 = br.create_tiled_tif(src_u, 20, 20, 1, gdal.GDT_Byte, (0, 30, 0, 600, 0, -30), wkt)",
      "au = np.full((20, 20), 5, dtype=np.uint8); au[19, :] = 0",
      "ds2.GetRasterBand(1).WriteArray(au)",
      "br.close_dataset(ds2, src_u)",
      "br.translate_to_cog(src_u, cog_u, is_float=False)",
      "caught_u = False",
      "try:",
      "    br.verify_u8_cog_stripes(cog_u, 20, 20, {0: 100, 10: 100, 19: 100}, list(range(7)))",
      "except RuntimeError:",
      "    caught_u = True",
      "assert caught_u, 'verify_u8_cog_stripes failed to catch zeroed bottom stripe!'",
      sep = "\n"
    ),
    shQuote(script_dir), shQuote(tmp_root)
  )
  py_res <- suppressWarnings(system2(py, args = c("-B", "-c", shQuote(py_code)), stdout = TRUE, stderr = TRUE))
  expect_true(is.null(attr(py_res, "status")) || identical(attr(py_res, "status"), 0L))
})
