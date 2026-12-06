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

test_that("lu_extract_fft_rings matches 30m exactextractr and guards foreign/empty points", {
  skip_if_not(f_has_python_gis(), "python3 with numpy/scipy/osgeo.gdal not available")

  tmp_dir <- tempfile("lu_fft_test_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  # Build synthetic 30m physical LU raster: 1500 x 1500 px = 45 km x 45 km
  # and exact 10x10 block-averaged 300m 10-band grid: 150 x 150 px
  ncol30 <- 1500L
  nrow30 <- 1500L
  ext <- c(0, 45000, 1000000, 1045000)
  r30 <- terra::rast(nrows = nrow30, ncols = ncol30, xmin = ext[1], xmax = ext[2],
                     ymin = ext[3], ymax = ext[4], crs = "EPSG:5070")

  mat30 <- matrix(0L, nrow = nrow30, ncol = ncol30)
  # Left strip (cols 1..300, x in [0, 9000]): CA (22)
  mat30[, 1:300] <- 22L
  # Right strip (cols 1001..1500, x in [30000, 45000]): steep slope (1)
  mat30[, 1001:1500] <- 1L
  # Bottom strip (rows 1151..1500, y in [1000000, 1010500]): wetlands (4) where not CA
  mat30[1151:1500, 301:1000] <- 4L
  mat30[1151:1500, 1001:1500] <- 5L # slope + wetlands

  terra::values(r30) <- as.vector(t(mat30))
  p30 <- file.path(tmp_dir, "lu30.tif")
  terra::writeRaster(r30, p30, datatype = "INT1U", overwrite = TRUE)

  # Aggregate 10x10 into 300m 10-band Float32 raster
  block_avg <- function(ind_mat) {
    m <- matrix(as.numeric(ind_mat), nrow = nrow30, ncol = ncol30)
    dim(m) <- c(10L, nrow30 %/% 10L, 10L, ncol30 %/% 10L)
    apply(m, c(2L, 4L), mean)
  }
  is_us <- mat30 <= 15L
  bands_mat <- list(
    slope = block_avg(is_us & (bitwAnd(mat30, 1L) != 0L)),
    ocean = block_avg(mat30 == 21L),
    great_lakes = block_avg(mat30 == 20L),
    inland_water = block_avg(is_us & (bitwAnd(mat30, 2L) != 0L)),
    wetlands = block_avg(is_us & (bitwAnd(mat30, 4L) != 0L)),
    ice_snow = block_avg(is_us & (bitwAnd(mat30, 8L) != 0L)),
    union_phys = block_avg((is_us & mat30 >= 1L) | mat30 == 20L | mat30 == 21L),
    foreign_ca = block_avg(mat30 == 22L),
    foreign_mx = block_avg(mat30 == 23L),
    us_plus_water = block_avg(mat30 <= 21L)
  )
  r_list <- lapply(bands_mat, function(bm) {
    rb <- terra::rast(nrows = 150L, ncols = 150L, xmin = ext[1], xmax = ext[2],
                      ymin = ext[3], ymax = ext[4], crs = "EPSG:5070")
    terra::values(rb) <- as.vector(t(bm))
    rb
  })
  r300 <- terra::rast(r_list)
  names(r300) <- names(bands_mat)
  p300 <- file.path(tmp_dir, "lu300.tif")
  terra::writeRaster(r300, p300, datatype = "FLT4S", overwrite = TRUE)

  pts <- sf::st_sf(
    GEOID = c("center_pt", "border_pt", "pure_ca_pt", "empty_pt"),
    geometry = sf::st_sfc(
      sf::st_point(c(22120, 1022180)), # off-grid coordinates, hits slope in (5,10] & wetlands in (10,15]
      sf::st_point(c(16550, 1018500)), # hits CA, slope, wetlands across (5,15] while staying in-bounds
      sf::st_point(c(4500, 1025000)),  # [0, 4.5] km inside CA -> [0, 5] km nearly all CA
      sf::st_point(),
      crs = 5070L
    )
  )

  # Test pure CA with [0, 3] km check via pure_ca_pt + full 0..15 km parity
  radii <- c(0, 5, 10, 15)
  out_fft <- lu_extract_fft_rings(
    grid_300m_path = p300,
    points_sf = pts,
    id_col = "GEOID",
    radii_km = radii,
    exact_30m_rast_path = p30,
    exact_radii_max_km = 5
  )

  expect_s3_class(out_fft, "data.table")
  expect_equal(nrow(out_fft), 4L * 3L)

  # Pure CA sub-test (point completely inside CA with 4 km radius -> us_plus_water_share == 0 => NA shares)
  ca_pt <- sf::st_sf(GEOID = "ca_only", geometry = sf::st_sfc(sf::st_point(c(4500, 1025000)), crs = 5070L))
  ca_res <- lu_extract_fft_rings(p300, ca_pt, radii_km = c(0, 4), exact_radii_max_km = 0)
  expect_true(is.na(ca_res$slope_pct))
  expect_equal(ca_res$foreign_ca_pct, 100, tolerance = 1e-6)

  # Empty point has 0 areas and NA shares
  emp <- out_fft[GEOID == "empty_pt"]
  expect_true(all(emp$total_area_km2 == 0))
  expect_true(all(is.na(emp$slope_pct)))

  # Parity check against 30m exactextractr on center_pt and border_pt
  valid_pts <- pts[1:2, ]
  rings_exact <- lu_make_rings(valid_pts, radii_km = radii)
  out_exact <- lu_extract_exact(p30, rings_exact, extra_id_cols = c("ring_label", "r_inner_km", "r_outer_km"))

  m <- merge(out_fft[GEOID %in% c("center_pt", "border_pt")], out_exact,
             by = c("GEOID", "ring_label"), suffixes = c("_fft", "_ex"))

  # [0, 5] km exact routing must match bit-for-bit
  m_inner <- m[ring_label == "ring_00_05km"]
  expect_equal(m_inner$slope_pct_fft, m_inner$slope_pct_ex, tolerance = 1e-10)
  expect_equal(m_inner$total_unavail_union_pct_fft, m_inner$total_unavail_union_pct_ex, tolerance = 1e-10)

  # (5, 10] & (10, 15] km FFT parity (< 0.025 pp across step discontinuities)
  m_outer <- m[ring_label != "ring_00_05km"]
  expect_lt(max(abs(m_outer$slope_pct_fft - m_outer$slope_pct_ex)), 0.025)
  expect_lt(max(abs(m_outer$wetlands_pct_fft - m_outer$wetlands_pct_ex)), 0.025)
  expect_lt(max(abs(m_outer$foreign_ca_pct_fft - m_outer$foreign_ca_pct_ex)), 0.025)
  expect_lt(max(abs(m_outer$total_unavail_union_pct_fft - m_outer$total_unavail_union_pct_ex)), 0.025)

  # L-1: Positive irfft2 roundoff noise (< 1e-12) must snap to exact 0.0 on zero bands
  center_outer <- out_fft[GEOID == "center_pt" & ring_label != "ring_00_05km"]
  expect_true(all(center_outer$ocean_pct == 0))
  expect_true(all(center_outer$great_lakes_pct == 0))
  expect_true(all(center_outer$foreign_mx_pct == 0))

  # M-6 & L-1 input guards: unique non-NA id_col, meter CRS, exact_30m CRS match, exact_radii_max_km
  dup_pts <- sf::st_sf(
    GEOID = c("dup", "dup"),
    geometry = sf::st_sfc(sf::st_point(c(22000, 1022000)), sf::st_point(c(23000, 1022000)), crs = 5070L)
  )
  expect_error(lu_extract_fft_rings(p300, dup_pts, radii_km = c(0, 5)), "unique non-NA")

  na_pts <- sf::st_sf(
    GEOID = c("ok", NA_character_),
    geometry = sf::st_sfc(sf::st_point(c(22000, 1022000)), sf::st_point(c(23000, 1022000)), crs = 5070L)
  )
  expect_error(lu_extract_fft_rings(p300, na_pts, radii_km = c(0, 5)), "unique non-NA")

  expect_error(lu_extract_fft_rings(p300, ca_pt, radii_km = c(0, 5), exact_radii_max_km = -1), "exact_radii_max_km")

  # Geographic CRS rejected for FFT grid
  r_ll <- terra::rast(lapply(1:10, function(k) {
    rk <- terra::rast(nrows = 5, ncols = 5, xmin = -96, xmax = -95, ymin = 39, ymax = 40, crs = "EPSG:4326")
    terra::values(rk) <- if (k == 10) 1 else 0
    rk
  }))
  names(r_ll) <- names(bands_mat)
  p_ll <- file.path(tmp_dir, "lu_ll.tif")
  terra::writeRaster(r_ll, p_ll, datatype = "FLT4S", overwrite = TRUE)
  expect_error(lu_extract_fft_rings(p_ll, ca_pt, radii_km = c(0, 5)), "projected meter-based CRS")

  # CRS mismatch between exact_30m_rast_path and grid_300m_path rejected
  r_ex_ll <- terra::rast(nrows = 5, ncols = 5, xmin = -96, xmax = -95, ymin = 39, ymax = 40, crs = "EPSG:4326")
  terra::values(r_ex_ll) <- 0L
  p_ex_ll <- file.path(tmp_dir, "ex_ll.tif")
  terra::writeRaster(r_ex_ll, p_ex_ll, datatype = "INT1U", overwrite = TRUE)
  expect_error(
    lu_extract_fft_rings(p300, ca_pt, radii_km = c(0, 5), exact_30m_rast_path = p_ex_ll),
    "CRS mismatch"
  )
})
