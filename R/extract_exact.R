#' Prepare Valid Polygonal Geometries for exactextractr
#' @keywords internal
f_prep_extract_geoms <- function(sf_geom, target_crs, id_col, extra_id_cols) {
  if (!inherits(sf_geom, "sf")) {
    stop("sf_geom must be an 'sf' object.")
  }
  if (!is.character(id_col) || length(id_col) != 1L || !(id_col %in% names(sf_geom))) {
    stop("id_col '", id_col, "' not found in sf_geom.")
  }
  if (!is.null(extra_id_cols)) {
    missing_cols <- setdiff(extra_id_cols, names(sf_geom))
    if (length(missing_cols) > 0L) {
      stop("extra_id_cols not found in sf_geom: ", paste(missing_cols, collapse = ", "))
    }
  }
  if (is.na(sf::st_crs(sf_geom))) {
    stop("sf_geom must have a valid non-NA CRS.")
  }

  sf_proj <- if (sf::st_crs(sf_geom) != sf::st_crs(target_crs)) {
    sf::st_transform(sf_geom, crs = target_crs)
  } else {
    sf_geom
  }

  n_rows <- nrow(sf_proj)
  if (n_rows == 0L) {
    return(list(
      sf_proj = sf_proj,
      areas_m2 = numeric(0L),
      valid_idx = integer(0L),
      id_dt = data.table::as.data.table(sf::st_drop_geometry(sf_proj))[, c(id_col, extra_id_cols), with = FALSE]
    ))
  }

  geom_col <- sf::st_geometry(sf_proj)
  gtypes <- as.character(sf::st_geometry_type(geom_col, by_geometry = TRUE))
  gc_idx <- which(gtypes == "GEOMETRYCOLLECTION")
  if (length(gc_idx) > 0L) {
    geom_list <- as.list(geom_col)
    for (i in gc_idx) {
      geom_list[[i]] <- f_extract_polygonal(geom_list[[i]])
    }
    sf::st_geometry(sf_proj) <- sf::st_sfc(geom_list, crs = sf::st_crs(sf_proj))
  }

  gtypes <- as.character(sf::st_geometry_type(sf::st_geometry(sf_proj), by_geometry = TRUE))
  is_poly <- gtypes %in% c("POLYGON", "MULTIPOLYGON")
  is_empty <- sf::st_is_empty(sf_proj)
  areas_m2 <- rep(0, n_rows)
  non_empty_poly <- which(!is_empty & is_poly)
  if (length(non_empty_poly) > 0L) {
    a_vals <- as.numeric(sf::st_area(sf::st_geometry(sf_proj)[non_empty_poly]))
    a_vals[is.na(a_vals) | a_vals < 0] <- 0
    areas_m2[non_empty_poly] <- a_vals
  }

  valid_idx <- which(!is_empty & is_poly & areas_m2 > 0)
  id_dt <- data.table::as.data.table(sf::st_drop_geometry(sf_proj))[, c(id_col, extra_id_cols), with = FALSE]

  list(
    sf_proj = sf_proj,
    areas_m2 = areas_m2,
    valid_idx = valid_idx,
    id_dt = id_dt
  )
}

#' Parse Physical LU Fractions from Single-Layer or Multi-Band exact_extract Output
#' @keywords internal
f_parse_lu_frac_df <- function(df, n_lyr, layer_names) {
  n <- nrow(df)
  zero <- rep(0, n)
  res <- list(
    f_slope = zero,
    f_ocean = zero,
    f_gl = zero,
    f_inland = zero,
    f_wet = zero,
    f_ice = zero,
    f_union = zero,
    f_ca = zero,
    f_mx = zero,
    f_covered = zero
  )

  if (n_lyr == 1L) {
    any_hit <- rep(FALSE, n)
    for (col_nm in names(df)) {
      if (!grepl("^frac_", col_nm)) next
      code <- suppressWarnings(as.integer(sub("^frac_", "", col_nm)))
      if (is.na(code)) next
      v_raw <- as.numeric(df[[col_nm]])
      hit_k <- !is.na(v_raw) & (v_raw > 0)
      any_hit <- any_hit | hit_k
      v <- v_raw
      v[is.na(v)] <- 0
      if (code >= 0L && code <= 15L) {
        res$f_covered <- res$f_covered + v
        if (bitwAnd(code, 1L) != 0L) res$f_slope <- res$f_slope + v
        if (bitwAnd(code, 2L) != 0L) res$f_inland <- res$f_inland + v
        if (bitwAnd(code, 4L) != 0L) res$f_wet <- res$f_wet + v
        if (bitwAnd(code, 8L) != 0L) res$f_ice <- res$f_ice + v
        if (code >= 1L) res$f_union <- res$f_union + v
      } else if (code == 20L) {
        res$f_covered <- res$f_covered + v
        res$f_gl <- res$f_gl + v
        res$f_union <- res$f_union + v
      } else if (code == 21L) {
        res$f_covered <- res$f_covered + v
        res$f_ocean <- res$f_ocean + v
        res$f_union <- res$f_union + v
      } else if (code == 22L) {
        res$f_covered <- res$f_covered + v
        res$f_ca <- res$f_ca + v
      } else if (code == 23L) {
        res$f_covered <- res$f_covered + v
        res$f_mx <- res$f_mx + v
      }
    }
    res$f_covered[!any_hit] <- NA_real_
  } else {
    canonical <- c(
      "slope", "ocean", "great_lakes", "inland_water",
      "wetlands", "ice_snow", "union_phys", "foreign_ca",
      "foreign_mx", "us_plus_water"
    )
    get_band <- function(nm, pos) {
      cand1 <- paste0("mean.", nm)
      cand2 <- paste0("mean.", layer_names[pos])
      col_hit <- if (cand1 %in% names(df)) {
        cand1
      } else if (cand2 %in% names(df)) {
        cand2
      } else if (pos <= ncol(df)) {
        names(df)[pos]
      } else {
        NULL
      }
      if (is.null(col_hit)) return(rep(NA_real_, n))
      as.numeric(df[[col_hit]])
    }
    res$f_slope <- get_band("slope", 1L)
    res$f_ocean <- get_band("ocean", 2L)
    res$f_gl <- get_band("great_lakes", 3L)
    res$f_inland <- get_band("inland_water", 4L)
    res$f_wet <- get_band("wetlands", 5L)
    res$f_ice <- get_band("ice_snow", 6L)
    res$f_union <- get_band("union_phys", 7L)
    res$f_ca <- get_band("foreign_ca", 8L)
    res$f_mx <- get_band("foreign_mx", 9L)
    f_uspw <- get_band("us_plus_water", 10L)
    any_finite <- !is.na(f_uspw) | !is.na(res$f_ca) | !is.na(res$f_mx)
    res$f_covered <- ifelse(
      any_finite,
      ifelse(is.na(f_uspw), 0, f_uspw) +
        ifelse(is.na(res$f_ca), 0, res$f_ca) +
        ifelse(is.na(res$f_mx), 0, res$f_mx),
      NA_real_
    )
  }
  res
}

#' Extract Disaggregated Physical Land Unavailability via exactextractr
#'
#' Computes exact coverage-fraction-weighted physical land unavailability shares
#' (Option A1, \code{[0, 100]} scale) from \code{master_lu_phys.tif} (or a
#' multi-band \code{150m}/\code{300m} physical LU COG). Empty or zero-area
#' geometries are handled safely without crashing, returning \code{0} areas and
#' \code{NA_real_} shares.
#'
#' @param lu_rast_path Path to \code{master_lu_phys.tif} (or multi-band physical
#'   LU grid).
#' @param sf_geom An \code{sf} polygon/multipolygon object.
#' @param id_col Primary identifier column name (default \code{"GEOID"}).
#' @param extra_id_cols Optional character vector of additional identifier
#'   columns from \code{sf_geom} to retain in the output.
#' @param chunk_size Integer chunk size for batched \code{exact_extract()} calls
#'   (default \code{5000L}).
#' @return A \code{data.table} with \code{id_col}, \code{extra_id_cols},
#'   \code{total_area_km2}, \code{us_plus_water_area_km2}, \code{slope_pct},
#'   \code{ocean_pct}, \code{great_lakes_pct}, \code{inland_water_pct},
#'   \code{water_pct}, \code{wetlands_pct}, \code{ice_snow_pct},
#'   \code{total_unavail_union_pct}, \code{foreign_ca_pct}, and
#'   \code{foreign_mx_pct}.
#' @importFrom data.table ":=" as.data.table copy fifelse
#' @importFrom exactextractr exact_extract
#' @importFrom sf st_area st_crs st_drop_geometry st_geometry st_geometry_type
#'   st_is_empty st_transform
#' @importFrom terra crs names nlyr rast
#' @export
lu_extract_exact <- function(lu_rast_path,
                             sf_geom,
                             id_col = "GEOID",
                             extra_id_cols = NULL,
                             chunk_size = 5000L) {
  if (!is.character(lu_rast_path) || length(lu_rast_path) != 1L || !file.exists(lu_rast_path)) {
    stop("lu_rast_path does not exist: ", lu_rast_path)
  }
  chunk_size <- as.integer(chunk_size)
  if (length(chunk_size) != 1L || is.na(chunk_size) || chunk_size < 1L) {
    stop("chunk_size must be a positive integer.")
  }

  r <- terra::rast(lu_rast_path)
  n_lyr <- terra::nlyr(r)
  if (n_lyr != 1L && n_lyr < 10L) {
    stop("lu_rast_path must have 1 layer (30m) or at least 10 bands (150m/300m); got ", n_lyr, ".")
  }
  layer_names <- terra::names(r)
  target_crs <- sf::st_crs(terra::crs(r))
  if (is.na(target_crs)) {
    stop("lu_rast_path must have a valid non-NA CRS.")
  }

  prep <- f_prep_extract_geoms(sf_geom, target_crs, id_col, extra_id_cols)
  n_rows <- nrow(prep$sf_proj)

  out_dt <- data.table::copy(prep$id_dt)
  out_dt[, total_area_km2 := prep$areas_m2 / 1e6]
  out_dt[, us_plus_water_area_km2 := 0]
  pct_cols <- c(
    "slope_pct", "ocean_pct", "great_lakes_pct", "inland_water_pct",
    "water_pct", "wetlands_pct", "ice_snow_pct", "total_unavail_union_pct",
    "foreign_ca_pct", "foreign_mx_pct"
  )
  for (col_nm in pct_cols) {
    out_dt[, (col_nm) := NA_real_]
  }

  if (n_rows == 0L || length(prep$valid_idx) == 0L) {
    return(out_dt)
  }

  valid_idx <- prep$valid_idx
  n_valid <- length(valid_idx)
  extract_fun <- if (n_lyr == 1L) "frac" else "mean"

  f_slope <- numeric(n_valid)
  f_ocean <- numeric(n_valid)
  f_gl <- numeric(n_valid)
  f_inland <- numeric(n_valid)
  f_wet <- numeric(n_valid)
  f_ice <- numeric(n_valid)
  f_union <- numeric(n_valid)
  f_ca <- numeric(n_valid)
  f_mx <- numeric(n_valid)
  f_covered <- numeric(n_valid)

  starts <- seq.int(1L, n_valid, by = chunk_size)
  for (s in starts) {
    e <- min(s + chunk_size - 1L, n_valid)
    sub_idx <- valid_idx[s:e]
    sf_sub <- prep$sf_proj[sub_idx, , drop = FALSE]
    df_sub <- exactextractr::exact_extract(
      r, sf_sub,
      fun = extract_fun,
      force_df = TRUE,
      progress = FALSE
    )
    parsed <- f_parse_lu_frac_df(df_sub, n_lyr, layer_names)
    pos <- s:e
    f_slope[pos] <- parsed$f_slope
    f_ocean[pos] <- parsed$f_ocean
    f_gl[pos] <- parsed$f_gl
    f_inland[pos] <- parsed$f_inland
    f_wet[pos] <- parsed$f_wet
    f_ice[pos] <- parsed$f_ice
    f_union[pos] <- parsed$f_union
    f_ca[pos] <- parsed$f_ca
    f_mx[pos] <- parsed$f_mx
    f_covered[pos] <- parsed$f_covered
  }

  bad_cov <- !is.na(f_covered) & (f_covered < (1 - 1e-3) | f_covered > (1 + 1e-3))
  if (any(bad_cov)) {
    stop(
      "lu_extract_exact(): invalid class coverage (f_covered outside [1 - 1e-3, 1 + 1e-3]) for ",
      sum(bad_cov), " polygon(s); min f_covered = ", sprintf("%.6f", min(f_covered[bad_cov])),
      ", max f_covered = ", sprintf("%.6f", max(f_covered[bad_cov])),
      ". Check raster integrity or class codes."
    )
  }

  has_cov <- !is.na(f_covered) & (f_covered > 0)
  tot_km2 <- prep$areas_m2[valid_idx] / 1e6
  uspw_share <- pmax(0, pmin(1, 1 - f_ca - f_mx))
  uspw_km2 <- data.table::fifelse(has_cov, tot_km2 * uspw_share, 0)

  valid_denom <- has_cov & !is.na(uspw_km2) & (uspw_km2 >= 1e-9) & (uspw_share > 0)
  clamp_pct <- function(x) pmax(0, pmin(100, x))

  out_dt[valid_idx, us_plus_water_area_km2 := uspw_km2]
  out_dt[valid_idx, foreign_ca_pct := data.table::fifelse(has_cov, clamp_pct(100 * f_ca), NA_real_)]
  out_dt[valid_idx, foreign_mx_pct := data.table::fifelse(has_cov, clamp_pct(100 * f_mx), NA_real_)]

  v_idx <- valid_idx[valid_denom]
  if (length(v_idx) > 0L) {
    denom <- uspw_share[valid_denom]
    s_pct <- clamp_pct(100 * f_slope[valid_denom] / denom)
    o_pct <- clamp_pct(100 * f_ocean[valid_denom] / denom)
    g_pct <- clamp_pct(100 * f_gl[valid_denom] / denom)
    i_pct <- clamp_pct(100 * f_inland[valid_denom] / denom)
    w_pct <- clamp_pct(100 * f_wet[valid_denom] / denom)
    c_pct <- clamp_pct(100 * f_ice[valid_denom] / denom)
    u_pct <- clamp_pct(100 * f_union[valid_denom] / denom)

    out_dt[v_idx, slope_pct := s_pct]
    out_dt[v_idx, ocean_pct := o_pct]
    out_dt[v_idx, great_lakes_pct := g_pct]
    out_dt[v_idx, inland_water_pct := i_pct]
    out_dt[v_idx, water_pct := clamp_pct(o_pct + g_pct + i_pct)]
    out_dt[v_idx, wetlands_pct := w_pct]
    out_dt[v_idx, ice_snow_pct := c_pct]
    out_dt[v_idx, total_unavail_union_pct := u_pct]
  }

  out_dt
}

#' Parse Buildable Land Fractions from 1-Layer or 7-Band exact_extract Output
#' @keywords internal
f_parse_buildable_frac_df <- function(df, n_lyr, layer_names) {
  n <- nrow(df)
  zero <- rep(0, n)
  out <- list(
    f0 = zero, f1 = zero, f2 = zero, f3 = zero,
    f4 = zero, f5 = zero, f6 = zero, f_covered = zero
  )
  if (n_lyr == 1L) {
    any_hit <- rep(FALSE, n)
    for (col_nm in names(df)) {
      if (!grepl("^frac_", col_nm)) next
      v_raw <- as.numeric(df[[col_nm]])
      any_hit <- any_hit | (!is.na(v_raw) & (v_raw > 0))
    }
    for (k in 0:6) {
      col_nm <- paste0("frac_", k)
      if (col_nm %in% names(df)) {
        v <- as.numeric(df[[col_nm]])
        v[is.na(v)] <- 0
        out[[paste0("f", k)]] <- v
        out$f_covered <- out$f_covered + v
      }
    }
    out$f_covered[!any_hit] <- NA_real_
  } else {
    canonical <- c(
      "buildable_open", "dev_flat", "dev_steep",
      "park_open", "park_dev", "phys_unavail", "foreign"
    )
    any_hit <- rep(FALSE, n)
    for (pos in seq_len(7L)) {
      nm <- canonical[pos]
      cand1 <- paste0("mean.", nm)
      cand2 <- paste0("mean.", layer_names[pos])
      col_hit <- if (cand1 %in% names(df)) {
        cand1
      } else if (cand2 %in% names(df)) {
        cand2
      } else if (pos <= ncol(df)) {
        names(df)[pos]
      } else {
        NULL
      }
      if (!is.null(col_hit)) {
        v_raw <- as.numeric(df[[col_hit]])
        any_hit <- any_hit | !is.na(v_raw)
        v <- v_raw
        v[is.na(v)] <- 0
        out[[paste0("f", pos - 1L)]] <- v
        out$f_covered <- out$f_covered + v
      }
    }
    out$f_covered[!any_hit] <- NA_real_
  }
  out
}

#' Extract Buildable Land and Share of Developed Land (SDL)
#'
#' Extracts 7-state buildable land areas and share-of-developed-land
#' (\code{sdl_all_dev}, \code{sdl_flat}) metrics from \code{master_buildable_*.tif}
#' or a \code{150m} multi-band buildable COG. When extracting from a \code{150m}
#' grid with \code{straddler_30m_rast_path} supplied, units with
#' \code{total_area_km2 < 1.0} or partial boundary straddling are automatically
#' routed to the \code{30m} raster for exact sub-pixel resolution.
#'
#' @param buildable_rast_path Path to \code{master_buildable_*.tif} (or
#'   \code{150m} multi-band buildable COG).
#' @param sf_geom An \code{sf} polygon/multipolygon object.
#' @param id_col Primary identifier column name (default \code{"GEOID"}).
#' @param extra_id_cols Optional character vector of additional identifier
#'   columns from \code{sf_geom} to retain.
#' @param straddler_30m_rast_path Optional path to the \code{30m} buildable COG
#'   used for small or boundary-straddling polygons when
#'   \code{buildable_rast_path} is a \code{150m} grid.
#' @param chunk_size Integer chunk size for batched \code{exact_extract()} calls.
#' @return A \code{data.table} with \code{id_col}, \code{extra_id_cols},
#'   \code{total_area_km2}, \code{us_dry_developable_km2}, \code{dev_flat_km2},
#'   \code{dev_steep_km2}, \code{buildable_open_km2}, \code{tol_1000km2},
#'   \code{park_open_km2}, \code{park_dev_km2}, \code{sdl_all_dev}, and
#'   \code{sdl_flat}.
#' @importFrom data.table copy fifelse
#' @importFrom exactextractr exact_extract
#' @importFrom sf st_crs
#' @importFrom terra crs names nlyr rast
#' @export
lu_extract_buildable <- function(buildable_rast_path,
                                 sf_geom,
                                 id_col = "GEOID",
                                 extra_id_cols = NULL,
                                 straddler_30m_rast_path = NULL,
                                 chunk_size = 5000L) {
  if (!is.character(buildable_rast_path) || length(buildable_rast_path) != 1L ||
      !file.exists(buildable_rast_path)) {
    stop("buildable_rast_path does not exist: ", buildable_rast_path)
  }
  if (!is.null(straddler_30m_rast_path) &&
      (!is.character(straddler_30m_rast_path) || length(straddler_30m_rast_path) != 1L ||
       !file.exists(straddler_30m_rast_path))) {
    stop("straddler_30m_rast_path does not exist: ", straddler_30m_rast_path)
  }
  chunk_size <- as.integer(chunk_size)
  if (length(chunk_size) != 1L || is.na(chunk_size) || chunk_size < 1L) {
    stop("chunk_size must be a positive integer.")
  }

  r <- terra::rast(buildable_rast_path)
  n_lyr <- terra::nlyr(r)
  if (n_lyr != 1L && n_lyr < 7L) {
    stop("buildable_rast_path must have 1 layer (30m) or at least 7 bands (150m); got ", n_lyr, ".")
  }
  layer_names <- terra::names(r)
  target_crs <- sf::st_crs(terra::crs(r))
  if (is.na(target_crs)) {
    stop("buildable_rast_path must have a valid non-NA CRS.")
  }

  r30 <- NULL
  if (n_lyr > 1L && !is.null(straddler_30m_rast_path)) {
    r30 <- terra::rast(straddler_30m_rast_path)
    if (terra::nlyr(r30) != 1L) {
      stop("straddler_30m_rast_path must be a 1-layer raster; got ", terra::nlyr(r30), ".")
    }
    r30_crs <- sf::st_crs(terra::crs(r30))
    if (is.na(r30_crs) || r30_crs != target_crs) {
      stop("CRS mismatch between buildable_rast_path and straddler_30m_rast_path.")
    }
  }

  prep <- f_prep_extract_geoms(sf_geom, target_crs, id_col, extra_id_cols)
  n_rows <- nrow(prep$sf_proj)

  out_dt <- data.table::copy(prep$id_dt)
  out_dt[, total_area_km2 := prep$areas_m2 / 1e6]
  km2_cols <- c(
    "us_dry_developable_km2", "dev_flat_km2", "dev_steep_km2",
    "buildable_open_km2", "tol_1000km2", "park_open_km2", "park_dev_km2"
  )
  for (col_nm in km2_cols) {
    out_dt[, (col_nm) := 0]
  }
  out_dt[, sdl_all_dev := NA_real_]
  out_dt[, sdl_flat := NA_real_]

  if (n_rows == 0L || length(prep$valid_idx) == 0L) {
    return(out_dt)
  }

  valid_idx <- prep$valid_idx
  n_valid <- length(valid_idx)
  extract_fun <- if (n_lyr == 1L) "frac" else "mean"

  f0 <- numeric(n_valid)
  f1 <- numeric(n_valid)
  f2 <- numeric(n_valid)
  f3 <- numeric(n_valid)
  f4 <- numeric(n_valid)
  f5 <- numeric(n_valid)
  f6 <- numeric(n_valid)
  f_cov <- numeric(n_valid)

  starts <- seq.int(1L, n_valid, by = chunk_size)
  for (s in starts) {
    e <- min(s + chunk_size - 1L, n_valid)
    sf_sub <- prep$sf_proj[valid_idx[s:e], , drop = FALSE]
    df_sub <- exactextractr::exact_extract(
      r, sf_sub,
      fun = extract_fun,
      force_df = TRUE,
      progress = FALSE
    )
    parsed <- f_parse_buildable_frac_df(df_sub, n_lyr, layer_names)
    pos <- s:e
    f0[pos] <- parsed$f0
    f1[pos] <- parsed$f1
    f2[pos] <- parsed$f2
    f3[pos] <- parsed$f3
    f4[pos] <- parsed$f4
    f5[pos] <- parsed$f5
    f6[pos] <- parsed$f6
    f_cov[pos] <- parsed$f_covered
  }

  # Route small or boundary-straddling units to 30m raster when extracting on 150m grid
  if (n_lyr > 1L && !is.null(r30)) {
    tot_km2_valid <- prep$areas_m2[valid_idx] / 1e6
    straddler_pos <- which(
      tot_km2_valid < 1.0 |
      is.na(f_cov) |
      f_cov < (1 - 1e-4) |
      (f5 > 0 & f5 < 1) |
      (f6 > 0 & f6 < 1) |
      ((f3 + f4) > 0 & (f3 + f4) < 1)
    )
    if (length(straddler_pos) > 0L) {
      strad_starts <- seq.int(1L, length(straddler_pos), by = chunk_size)
      for (s in strad_starts) {
        e <- min(s + chunk_size - 1L, length(straddler_pos))
        pos <- straddler_pos[s:e]
        sf_sub <- prep$sf_proj[valid_idx[pos], , drop = FALSE]
        df_sub <- exactextractr::exact_extract(
          r30, sf_sub,
          fun = "frac",
          force_df = TRUE,
          progress = FALSE
        )
        parsed <- f_parse_buildable_frac_df(df_sub, 1L, terra::names(r30))
        f0[pos] <- parsed$f0
        f1[pos] <- parsed$f1
        f2[pos] <- parsed$f2
        f3[pos] <- parsed$f3
        f4[pos] <- parsed$f4
        f5[pos] <- parsed$f5
        f6[pos] <- parsed$f6
        f_cov[pos] <- parsed$f_covered
      }
    }
  }

  bad_cov <- !is.na(f_cov) & (f_cov < (1 - 1e-3) | f_cov > (1 + 1e-3))
  if (any(bad_cov)) {
    stop(
      "lu_extract_buildable(): invalid class coverage (f_covered outside [1 - 1e-3, 1 + 1e-3]) for ",
      sum(bad_cov), " polygon(s); min f_covered = ", sprintf("%.6f", min(f_cov[bad_cov])),
      ", max f_covered = ", sprintf("%.6f", max(f_cov[bad_cov])),
      ". Check raster integrity or class codes."
    )
  }

  tot_km2 <- prep$areas_m2[valid_idx] / 1e6
  has_cov <- !is.na(f_cov) & (f_cov > 0)
  clamp01 <- function(x) pmax(0, pmin(1, x))

  b_open_km2 <- data.table::fifelse(has_cov, tot_km2 * f0, 0)
  d_flat_km2 <- data.table::fifelse(has_cov, tot_km2 * f1, 0)
  d_steep_km2 <- data.table::fifelse(has_cov, tot_km2 * f2, 0)
  p_open_km2 <- data.table::fifelse(has_cov, tot_km2 * f3, 0)
  p_dev_km2 <- data.table::fifelse(has_cov, tot_km2 * f4, 0)
  us_dev_km2 <- b_open_km2 + d_flat_km2 + d_steep_km2

  out_dt[valid_idx, buildable_open_km2 := b_open_km2]
  out_dt[valid_idx, tol_1000km2 := b_open_km2 / 1000]
  out_dt[valid_idx, dev_flat_km2 := d_flat_km2]
  out_dt[valid_idx, dev_steep_km2 := d_steep_km2]
  out_dt[valid_idx, us_dry_developable_km2 := us_dev_km2]
  out_dt[valid_idx, park_open_km2 := p_open_km2]
  out_dt[valid_idx, park_dev_km2 := p_dev_km2]
  out_dt[valid_idx, sdl_all_dev := data.table::fifelse(
    has_cov & us_dev_km2 > 1e-12,
    clamp01((d_flat_km2 + d_steep_km2) / us_dev_km2),
    NA_real_
  )]
  out_dt[valid_idx, sdl_flat := data.table::fifelse(
    has_cov & (b_open_km2 + d_flat_km2) > 1e-12,
    clamp01(d_flat_km2 / (b_open_km2 + d_flat_km2)),
    NA_real_
  )]

  out_dt
}
