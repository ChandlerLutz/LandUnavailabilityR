#' Extract Disaggregated Ring Land Unavailability via Hybrid 30m + 2D FFT
#'
#' Computes disaggregated physical land unavailability (Option A1, \code{[0, 100]}
#' scale) across concentric annular rings around \code{points_sf}. When
#' \code{exact_30m_rast_path} is supplied and \code{exact_radii_max_km > 0},
#' inner rings with \code{r_outer_km <= exact_radii_max_km} (default
#' \code{[0, 5] km}) are routed to exact polygon extraction via
#' \code{lu_make_rings()} + \code{lu_extract_exact()}, while outer rings are
#' computed via overlap-save 2D FFT convolution in \code{inst/python/fft_rings.py}
#' invoked via \code{system2()}.
#'
#' @param grid_300m_path Path to the 10-band \code{300m} Float32 physical LU COG.
#' @param points_sf An \code{sf} object with \code{POINT} geometries.
#' @param id_col Character scalar giving the identifier column name.
#' @param radii_km Strictly increasing numeric vector of ring boundaries in km.
#'   Defaults to \code{c(0, 5, 10, 20, 30, 40, 50, 60, 70, 80, 90, 100)}.
#' @param exact_30m_rast_path Optional path to \code{master_lu_phys.tif}
#'   (\code{30m}) for exact inner-ring polygon extraction.
#' @param exact_radii_max_km Maximum outer radius (km) routed to exact
#'   \code{30m} extraction when \code{exact_30m_rast_path} is provided
#'   (default \code{5}).
#' @param python_bin Path to Python 3 executable with \code{numpy},
#'   \code{scipy}, and \code{osgeo.gdal}. Defaults to \code{Sys.which("python3")}.
#' @param n_workers Integer SciPy FFT worker count passed to
#'   \code{fft_rings.py} via \code{--workers} (default \code{1L} to prevent CPU
#'   oversubscription inside parallel \code{crew} workers; pass \code{-1L} to
#'   use all cores in single-process runs).
#' @return A \code{data.table} with one row per \code{id x ring} and columns:
#'   \code{id_col}, \code{ring_label}, \code{r_inner_km}, \code{r_outer_km},
#'   \code{total_area_km2}, \code{us_plus_water_area_km2}, \code{slope_pct},
#'   \code{ocean_pct}, \code{great_lakes_pct}, \code{inland_water_pct},
#'   \code{water_pct}, \code{wetlands_pct}, \code{ice_snow_pct},
#'   \code{total_unavail_union_pct}, \code{foreign_ca_pct}, and
#'   \code{foreign_mx_pct}.
#' @importFrom data.table ":=" data.table fread rbindlist setnames uniqueN
#' @importFrom sf st_coordinates st_crs st_geometry_type st_is_empty
#'   st_transform
#' @importFrom terra crs is.lonlat linearUnits ncol nlyr nrow rast
#' @export
lu_extract_fft_rings <- function(grid_300m_path,
                                 points_sf,
                                 id_col = "GEOID",
                                 radii_km = c(0, 5, 10, 20, 30, 40, 50, 60, 70, 80, 90, 100),
                                 exact_30m_rast_path = NULL,
                                 exact_radii_max_km = 5,
                                 python_bin = Sys.which("python3"),
                                 n_workers = 1L) {
  if (!is.character(grid_300m_path) || length(grid_300m_path) != 1L ||
      !file.exists(grid_300m_path)) {
    stop("grid_300m_path does not exist: ", grid_300m_path)
  }
  if (!is.null(exact_30m_rast_path) &&
      (!is.character(exact_30m_rast_path) || length(exact_30m_rast_path) != 1L ||
       !file.exists(exact_30m_rast_path))) {
    stop("exact_30m_rast_path does not exist: ", exact_30m_rast_path)
  }
  if (!is.numeric(exact_radii_max_km) || length(exact_radii_max_km) != 1L ||
      is.na(exact_radii_max_km) || !is.finite(exact_radii_max_km) ||
      exact_radii_max_km < 0) {
    stop("exact_radii_max_km must be a finite numeric scalar >= 0.")
  }
  if (!is.numeric(n_workers) || length(n_workers) != 1L || is.na(n_workers) ||
      !(as.integer(n_workers) >= 1L || as.integer(n_workers) == -1L)) {
    stop("n_workers must be a positive integer or -1L.")
  }
  n_workers <- as.integer(n_workers)

  pts_5070 <- f_prep_ring_inputs(points_sf, id_col, radii_km)
  orig_id_chr <- as.character(pts_5070[[id_col]])
  if (anyNA(orig_id_chr) || data.table::uniqueN(orig_id_chr) != nrow(pts_5070)) {
    stop("points_sf[['", id_col, "']] must contain unique non-NA identifiers.")
  }

  r_grid <- terra::rast(grid_300m_path)
  if (terra::nrow(r_grid) < 1L || terra::ncol(r_grid) < 1L) {
    stop("grid_300m_path raster must have at least 1 row and 1 column.")
  }
  if (terra::nlyr(r_grid) < 10L) {
    stop("grid_300m_path must be a 10-band physical LU raster; got ", terra::nlyr(r_grid), ".")
  }
  target_crs <- sf::st_crs(terra::crs(r_grid))
  if (is.na(target_crs)) {
    stop("grid_300m_path must have a valid non-NA CRS.")
  }
  if (isTRUE(suppressWarnings(terra::is.lonlat(r_grid))) ||
      abs(terra::linearUnits(r_grid) - 1) > 1e-6) {
    stop("grid_300m_path must use a projected meter-based CRS (linearUnits == 1).")
  }
  if (!is.null(exact_30m_rast_path)) {
    r_ex <- terra::rast(exact_30m_rast_path)
    if (terra::nrow(r_ex) < 1L || terra::ncol(r_ex) < 1L) {
      stop("exact_30m_rast_path raster must have at least 1 row and 1 column.")
    }
    if (terra::nlyr(r_ex) != 1L && terra::nlyr(r_ex) < 10L) {
      stop("exact_30m_rast_path must have 1 layer (30m) or at least 10 bands; got ", terra::nlyr(r_ex), ".")
    }
    ex_crs <- sf::st_crs(terra::crs(r_ex))
    if (is.na(ex_crs) || ex_crs != target_crs) {
      stop("CRS mismatch between exact_30m_rast_path and grid_300m_path.")
    }
  }
  if (sf::st_crs(pts_5070) != target_crs) {
    pts_5070 <- sf::st_transform(pts_5070, crs = target_crs)
  }

  n_rings <- length(radii_km) - 1L
  r_in_all <- radii_km[seq_len(n_rings)]
  r_out_all <- radii_km[-1L]
  labels_all <- f_format_ring_label(r_in_all, r_out_all)

  col_order <- c(
    id_col, "ring_label", "r_inner_km", "r_outer_km",
    "total_area_km2", "us_plus_water_area_km2",
    "slope_pct", "ocean_pct", "great_lakes_pct", "inland_water_pct",
    "water_pct", "wetlands_pct", "ice_snow_pct",
    "total_unavail_union_pct", "foreign_ca_pct", "foreign_mx_pct"
  )

  if (nrow(pts_5070) == 0L) {
    empty_dt <- data.table::data.table(
      id = pts_5070[[id_col]][0L],
      ring_label = character(0L),
      r_inner_km = numeric(0L),
      r_outer_km = numeric(0L),
      total_area_km2 = numeric(0L),
      us_plus_water_area_km2 = numeric(0L),
      slope_pct = numeric(0L),
      ocean_pct = numeric(0L),
      great_lakes_pct = numeric(0L),
      inland_water_pct = numeric(0L),
      water_pct = numeric(0L),
      wetlands_pct = numeric(0L),
      ice_snow_pct = numeric(0L),
      total_unavail_union_pct = numeric(0L),
      foreign_ca_pct = numeric(0L),
      foreign_mx_pct = numeric(0L)
    )
    data.table::setnames(empty_dt, "id", id_col)
    return(empty_dt)
  }

  orig_ids <- pts_5070[[id_col]]
  is_empty <- sf::st_is_empty(pts_5070)
  valid_pt_idx <- which(!is_empty)

  parts <- list()

  # Handle empty geometries safely
  if (any(is_empty)) {
    empty_ids <- orig_ids[is_empty]
    dt_empty <- data.table::data.table(
      id = rep(empty_ids, each = n_rings),
      ring_label = rep(labels_all, times = length(empty_ids)),
      r_inner_km = rep(r_in_all, times = length(empty_ids)),
      r_outer_km = rep(r_out_all, times = length(empty_ids)),
      total_area_km2 = 0,
      us_plus_water_area_km2 = 0,
      slope_pct = NA_real_,
      ocean_pct = NA_real_,
      great_lakes_pct = NA_real_,
      inland_water_pct = NA_real_,
      water_pct = NA_real_,
      wetlands_pct = NA_real_,
      ice_snow_pct = NA_real_,
      total_unavail_union_pct = NA_real_,
      foreign_ca_pct = NA_real_,
      foreign_mx_pct = NA_real_
    )
    data.table::setnames(dt_empty, "id", id_col)
    parts[[length(parts) + 1L]] <- dt_empty
  }

  if (length(valid_pt_idx) > 0L) {
    valid_pts <- pts_5070[valid_pt_idx, , drop = FALSE]

    use_exact <- !is.null(exact_30m_rast_path) &&
      is.numeric(exact_radii_max_km) &&
      length(exact_radii_max_km) == 1L &&
      exact_radii_max_km > 0

    exact_mask <- if (use_exact) (r_out_all <= exact_radii_max_km) else rep(FALSE, n_rings)
    fft_mask <- !exact_mask

    if (any(exact_mask)) {
      ex_idx <- which(exact_mask)
      # Build contiguous sub-radii groups for exact extraction
      ex_radii <- sort(unique(c(r_in_all[ex_idx], r_out_all[ex_idx])))
      rings_ex <- lu_make_rings(valid_pts, id_col = id_col, radii_km = ex_radii)
      keep_labels <- labels_all[ex_idx]
      rings_ex <- rings_ex[rings_ex$ring_label %in% keep_labels, , drop = FALSE]
      dt_ex <- lu_extract_exact(
        lu_rast_path = exact_30m_rast_path,
        sf_geom = rings_ex,
        id_col = id_col,
        extra_id_cols = c("ring_label", "r_inner_km", "r_outer_km"),
        chunk_size = 5000L
      )
      parts[[length(parts) + 1L]] <- dt_ex[, col_order, with = FALSE]
    }

    if (any(fft_mask)) {
      if (!is.character(python_bin) || length(python_bin) != 1L || !nzchar(python_bin) ||
          !file.exists(python_bin)) {
        stop("python_bin not found: '", python_bin, "'.")
      }

      script_path <- system.file("python", "fft_rings.py", package = "LandUnavailabilityR")
      if (!nzchar(script_path) || !file.exists(script_path)) {
        fallback <- file.path("inst", "python", "fft_rings.py")
        if (file.exists(fallback)) {
          script_path <- fallback
        } else {
          stop("Cannot locate inst/python/fft_rings.py in LandUnavailabilityR.")
        }
      }

      pts_csv <- tempfile(pattern = "lu_fft_pts_", fileext = ".csv")
      out_csv <- tempfile(pattern = "lu_fft_out_", fileext = ".csv")
      on.exit(unlink(c(pts_csv, out_csv), force = TRUE), add = TRUE)

      coords <- sf::st_coordinates(valid_pts)
      pts_dt <- data.table::data.table(
        id = as.character(valid_pts[[id_col]]),
        x = coords[, 1L],
        y = coords[, 2L]
      )
      data.table::fwrite(pts_dt, pts_csv)

      fft_idx <- which(fft_mask)
      r_in_fft <- r_in_all[fft_idx]
      r_out_fft <- r_out_all[fft_idx]
      is_contig <- length(fft_idx) == 1L ||
        all(abs(r_in_fft[-1L] - r_out_fft[-length(r_out_fft)]) < 1e-12)

      ring_args <- if (is_contig) {
        c("--radii", paste(c(r_in_fft[1L], r_out_fft), collapse = ","))
      } else {
        c("--intervals", paste(paste0(r_in_fft, ":", r_out_fft), collapse = ","))
      }

      cmd_args <- c("-B", shQuote(c(
        script_path,
        "--grid", grid_300m_path,
        "--points", pts_csv,
        ring_args,
        "--workers", as.character(n_workers),
        "--out", out_csv
      )))
      res_out <- suppressWarnings(system2(python_bin, args = cmd_args, stdout = TRUE, stderr = TRUE))
      status <- attr(res_out, "status")
      if (!is.null(status) && status != 0L) {
        stop(
          "fft_rings.py failed with exit status ", status, ":\n",
          paste(res_out, collapse = "\n")
        )
      }
      if (!file.exists(out_csv)) {
        stop("fft_rings.py did not produce output CSV: ", out_csv)
      }

      dt_fft <- data.table::fread(
        out_csv,
        colClasses = list(character = c("id", "ring_label")),
        na.strings = c("NA", "NaN", "nan", "")
      )
      data.table::setnames(dt_fft, "id", id_col)

      # Cast id_col back to match input type if integer/numeric
      if (is.integer(orig_ids)) {
        dt_fft[, (id_col) := as.integer(get(id_col))]
      } else if (is.numeric(orig_ids)) {
        dt_fft[, (id_col) := as.numeric(get(id_col))]
      }
      parts[[length(parts) + 1L]] <- dt_fft[, col_order, with = FALSE]
    }
  }

  out <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)

  # Restore deterministic input point order x ring order
  id_rank <- match(as.character(out[[id_col]]), as.character(orig_ids))
  ord <- order(id_rank, out$r_inner_km)
  out <- out[ord]
  out[, col_order, with = FALSE]
}
