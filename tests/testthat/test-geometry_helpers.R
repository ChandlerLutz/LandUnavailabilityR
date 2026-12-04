test_that("lu_buffer_sf validates inputs and preserves custom WKT CRS (no $epsg NA bug)", {
  expect_error(lu_buffer_sf(data.frame(x = 1), meters = 100), "requires an 'sf' or 'sfc'")

  no_crs_sf <- sf::st_sf(
    GEOID = "A",
    geometry = sf::st_sfc(sf::st_polygon(list(rbind(
      c(0, 0), c(1000, 0), c(1000, 1000), c(0, 1000), c(0, 0)
    ))))
  )
  expect_error(lu_buffer_sf(no_crs_sf, meters = 100), "non-NA CRS")
  expect_error(lu_buffer_sf(sf::st_set_crs(no_crs_sf, 5070L)), "non-NULL")
  expect_error(lu_buffer_sf(sf::st_set_crs(no_crs_sf, 5070L), meters = 10, percent = 0.1), "mutually exclusive")
  expect_error(lu_buffer_sf(sf::st_set_crs(no_crs_sf, 5070L), meters = -5), ">= 0")

  # Custom NLCD-style Albers WKT where $epsg is NA
  nlcd_proj <- "+proj=aea +lat_1=29.5 +lat_2=45.5 +lat_0=23 +lon_0=-96 +x_0=0 +y_0=0 +ellps=GRS80 +towgs84=0,0,0,0,0,0,0 +units=m +no_defs"
  custom_crs <- sf::st_crs(nlcd_proj)
  expect_true(is.na(custom_crs$epsg))

  sq1 <- sf::st_polygon(list(rbind(c(0, 1e6), c(1000, 1e6), c(1000, 1001000), c(0, 1001000), c(0, 1e6))))
  sq2 <- sf::st_polygon(list(rbind(c(5000, 1e6), c(7000, 1e6), c(7000, 1002000), c(5000, 1002000), c(5000, 1e6))))
  test_sf <- sf::st_sf(GEOID = c("sq1", "sq2"), geometry = sf::st_sfc(sq1, sq2, crs = custom_crs))

  # Zero buffer on sf and sfc
  buf0_sf <- lu_buffer_sf(test_sf, meters = 0)
  expect_s3_class(buf0_sf, "sf")
  expect_equal(sf::st_crs(buf0_sf), custom_crs)
  expect_equal(buf0_sf$GEOID, c("sq1", "sq2"))

  buf0_sfc <- lu_buffer_sf(sf::st_geometry(test_sf), percent = 0)
  expect_s3_class(buf0_sfc, "sfc")
  expect_equal(sf::st_crs(buf0_sfc), custom_crs)

  # Meters buffer + out_crs = 4326
  buf_m <- lu_buffer_sf(test_sf, meters = 500, out_crs = 4326L)
  expect_equal(sf::st_crs(buf_m)$epsg, 4326L)
  expect_true(all(as.numeric(sf::st_area(sf::st_transform(buf_m, 5070L))) > as.numeric(sf::st_area(sf::st_transform(test_sf, 5070L)))))

  # Elementwise percent buffer (sq2 has 2x side length => 2x buffer distance)
  buf_pct <- lu_buffer_sf(test_sf, percent = 0.1)
  expect_equal(sf::st_crs(buf_pct), custom_crs)
  a_orig <- as.numeric(sf::st_area(sf::st_transform(test_sf, 5070L)))
  a_buf <- as.numeric(sf::st_area(sf::st_transform(buf_pct, 5070L)))
  expect_equal(a_buf[2] / a_orig[2], a_buf[1] / a_orig[1], tolerance = 1e-4)
})

test_that("lu_local_north_deg measures meridian convergence accurately", {
  pts <- sf::st_sf(
    GEOID = c("center", "east", "west"),
    geometry = sf::st_sfc(
      sf::st_point(c(-96, 40)),
      sf::st_point(c(-74, 40.7)),
      sf::st_point(c(-122.4, 37.8)),
      crs = 4326L
    )
  )
  pts_5070 <- sf::st_transform(pts, 5070L)
  ang <- lu_local_north_deg(pts_5070)
  expect_length(ang, 3L)
  expect_lt(abs(ang[1]), 0.1)
  expect_lt(ang[2], -10)
  expect_gt(ang[3], 10)
})

test_that("lu_make_rings builds 11 valid disjoint annuli and supports clip_sf", {
  pt <- sf::st_sf(GEOID = "10001", geometry = sf::st_sfc(sf::st_point(c(0, 1500000)), crs = 5070L))
  rings <- lu_make_rings(pt)
  expect_equal(nrow(rings), 11L)
  expect_true(all(sf::st_is_valid(rings)))
  expect_equal(rings$ring_label[1], "ring_00_05km")
  expect_equal(rings$ring_label[11], "ring_90_100km")
  expect_equal(rings$r_inner_km, c(0, 5, 10, 20, 30, 40, 50, 60, 70, 80, 90))
  expect_equal(rings$r_outer_km, c(5, 10, 20, 30, 40, 50, 60, 70, 80, 90, 100))

  total_area_km2 <- sum(as.numeric(sf::st_area(rings))) / 1e6
  expect_equal(total_area_km2, pi * 100^2, tolerance = 1e-3)

  # Clip to 15 km square around centroid -> outer rings > 15 km drop cleanly
  clip_box <- sf::st_sf(
    GEOID = "10001",
    geometry = sf::st_sfc(sf::st_polygon(list(rbind(
      c(-15000, 1485000), c(15000, 1485000), c(15000, 1515000), c(-15000, 1515000), c(-15000, 1485000)
    ))), crs = 5070L)
  )
  clipped <- lu_make_rings(pt, clip_sf = clip_box)
  expect_true(all(sf::st_is_valid(clipped)))
  expect_true(nrow(clipped) < 11L)
  expect_equal(sum(as.numeric(sf::st_area(clipped))) / 1e6, 900, tolerance = 1e-2)
})

test_that("lu_make_wedges builds 8 True-North-aligned sectors per ring", {
  # Test far east (NYC) where True North diverges from grid +Y
  pt_nyc <- sf::st_transform(
    sf::st_sf(GEOID = "35620", geometry = sf::st_sfc(sf::st_point(c(-74.0, 40.7)), crs = 4326L)),
    5070L
  )
  wedges <- lu_make_wedges(pt_nyc, radii_km = c(0, 5, 10))
  expect_equal(nrow(wedges), 16L)
  expect_true(all(sf::st_is_valid(wedges)))
  expect_equal(unique(wedges$wedge_name), c("N", "NE", "E", "SE", "S", "SW", "W", "NW"))

  # Total area of 8 wedges in (5, 10] km equals pi * (10^2 - 5^2)
  outer_w <- wedges[wedges$ring_label == "ring_05_10km", ]
  expect_equal(sum(as.numeric(sf::st_area(outer_w))) / 1e6, pi * 75, tolerance = 1e-3)

  # North wedge centroid should align with True North azimuth (~ -13.6 deg), not 0 deg
  n_cent <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(outer_w[outer_w$wedge_name == "N", ])))
  p0 <- sf::st_coordinates(pt_nyc)
  az_n <- unname(atan2(n_cent[1, 1] - p0[1, 1], n_cent[1, 2] - p0[1, 2]) * 180 / pi)
  expected_az <- unname(lu_local_north_deg(pt_nyc))
  expect_equal(az_n, expected_az, tolerance = 0.5)
})

test_that("f_extract_polygonal handles single-polygon and holed GEOMETRYCOLLECTIONs", {
  poly_simple <- sf::st_polygon(list(rbind(c(0, 0), c(10, 0), c(10, 10), c(0, 10), c(0, 0))))
  gc_simple <- sf::st_geometrycollection(list(poly_simple, sf::st_point(c(20, 20))))
  out_simple <- LandUnavailabilityR:::f_extract_polygonal(gc_simple)
  expect_s3_class(out_simple, "sfg")
  expect_true(as.character(sf::st_geometry_type(out_simple)) %in% c("POLYGON", "MULTIPOLYGON"))
  expect_equal(as.numeric(sf::st_area(out_simple)), 100)

  outer_r <- rbind(c(0, 0), c(10, 0), c(10, 10), c(0, 10), c(0, 0))
  hole_r <- rbind(c(2, 2), c(2, 6), c(6, 6), c(6, 2), c(2, 2))
  poly_hole <- sf::st_polygon(list(outer_r, hole_r))
  gc_hole <- sf::st_geometrycollection(list(
    poly_hole,
    sf::st_linestring(rbind(c(-5, -5), c(15, 15)))
  ))
  out_hole <- LandUnavailabilityR:::f_extract_polygonal(gc_hole)
  expect_s3_class(out_hole, "sfg")
  expect_true(as.character(sf::st_geometry_type(out_hole)) %in% c("POLYGON", "MULTIPOLYGON"))
  expect_equal(as.numeric(sf::st_area(out_hole)), 84)
})
