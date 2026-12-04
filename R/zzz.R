if (getRversion() >= "2.15.1") {
  utils::globalVariables(c(
    ".", ".N", ".SD",
    "r_inner_km", "r_outer_km", "ring_label",
    "total_area_km2", "us_plus_water_area_km2",
    "us_dry_developable_km2", "dev_flat_km2", "dev_steep_km2",
    "buildable_open_km2", "tol_1000km2", "park_open_km2", "park_dev_km2",
    "sdl_all_dev", "sdl_flat",
    "slope_pct", "ocean_pct", "great_lakes_pct", "inland_water_pct",
    "water_pct", "wetlands_pct", "ice_snow_pct", "total_unavail_union_pct",
    "foreign_ca_pct", "foreign_mx_pct"
  ))
}
