#' Escape String for Minimal JSON Serialization
#' @keywords internal
f_json_str <- function(x) {
  if (is.null(x)) return("null")
  x <- gsub("\\\\", "\\\\\\\\", x)
  x <- gsub("\"", "\\\\\"", x)
  paste0("\"", x, "\"")
}

#' Write Master Raster Pipeline JSON Config Without External JSON Dependencies
#' @keywords internal
f_write_build_config_json <- function(cfg, path) {
  str_arr <- function(vec) {
    if (is.null(vec)) return("null")
    if (length(vec) == 0L) return("[]")
    paste0("[", paste(vapply(vec, f_json_str, character(1L)), collapse = ", "), "]")
  }
  num_arr <- function(vec) {
    paste0("[", paste(format(vec, scientific = FALSE, digits = 15), collapse = ", "), "]")
  }
  lines <- c(
    "{",
    paste0("  \"dem_files_sorted\": ", str_arr(cfg$dem_files_sorted), ","),
    paste0("  \"nlcd_2011_files\": ", str_arr(cfg$nlcd_2011_files), ","),
    paste0("  \"nlcd_2001_files\": ", str_arr(cfg$nlcd_2001_files), ","),
    paste0("  \"us_states_gpkg\": ", f_json_str(cfg$us_states_gpkg), ","),
    paste0("  \"ca_mask_gpkg\": ", f_json_str(cfg$ca_mask_gpkg), ","),
    paste0("  \"mx_mask_gpkg\": ", f_json_str(cfg$mx_mask_gpkg), ","),
    paste0("  \"gl_water_gpkg\": ", f_json_str(cfg$gl_water_gpkg), ","),
    paste0("  \"nps_parks_gpkg\": ", f_json_str(cfg$nps_parks_gpkg), ","),
    paste0("  \"out_dir\": ", f_json_str(cfg$out_dir), ","),
    paste0("  \"work_dir\": ", f_json_str(cfg$work_dir), ","),
    paste0("  \"grid_extent\": ", num_arr(cfg$grid_extent), ","),
    paste0("  \"grid_res\": ", format(cfg$grid_res, scientific = FALSE, digits = 15), ","),
    paste0("  \"build_step_a_slope\": ", if (isTRUE(cfg$build_step_a_slope)) "true" else "false", ","),
    paste0("  \"slope11_files\": ", str_arr(cfg$slope11_files), ","),
    paste0("  \"qa_json\": ", f_json_str(cfg$qa_json)),
    "}"
  )
  writeLines(lines, con = path, useBytes = TRUE)
}

#' Prepare Validated EPSG:5070 GeoPackage Mask File
#' @keywords internal
f_write_mask_gpkg <- function(sf_obj, path) {
  if (!inherits(sf_obj, "sf")) {
    stop("Mask input must be an 'sf' object.")
  }
  if (is.na(sf::st_crs(sf_obj))) {
    stop("Mask sf object must have a valid non-NA CRS.")
  }
  if (nrow(sf_obj) == 0L) {
    return(NULL)
  }
  sf_5070 <- sf::st_make_valid(sf::st_transform(sf_obj, crs = 5070L))
  sf_5070 <- sf_5070[!sf::st_is_empty(sf_5070), , drop = FALSE]
  if (nrow(sf_5070) == 0L) {
    return(NULL)
  }
  sf_min <- sf::st_sf(mask_id = seq_len(nrow(sf_5070)), geometry = sf::st_geometry(sf_5070))
  sf::st_write(sf_min, path, driver = "GPKG", delete_dsn = TRUE, quiet = TRUE)
  path
}

#' Internal Master Raster Pipeline Runner (Configurable Grid for Testing)
#' @keywords internal
f_run_master_raster_pipeline <- function(dem_files,
                                         dem_pub_dates,
                                         nlcd_2011_files,
                                         nlcd_2001_files,
                                         us_states_sf,
                                         ca_mask_sf,
                                         mx_mask_sf,
                                         gl_water_sf,
                                         nps_parks_sf,
                                         out_dir,
                                         work_dir = "/var/tmp/lu_build",
                                         slope11_files = NULL,
                                         build_step_a_slope = FALSE,
                                         grid_extent = c(-2506185, 2408415, 119115, 3322815),
                                         grid_res = 30,
                                         python_bin = getOption("LandUnavailabilityR.python_bin", Sys.which("python3"))) {
  if (!is.character(dem_files) || length(dem_files) == 0L || any(!file.exists(dem_files))) {
    stop("dem_files must be a non-empty character vector of existing file paths.")
  }
  if (length(dem_pub_dates) != length(dem_files) || anyNA(dem_pub_dates)) {
    stop("dem_pub_dates must match length(dem_files) with no NAs.")
  }
  if (!is.character(nlcd_2011_files) || length(nlcd_2011_files) == 0L || any(!file.exists(nlcd_2011_files))) {
    stop("nlcd_2011_files must be a non-empty character vector of existing file paths.")
  }
  if (!is.character(nlcd_2001_files) || length(nlcd_2001_files) == 0L || any(!file.exists(nlcd_2001_files))) {
    stop("nlcd_2001_files must be a non-empty character vector of existing file paths.")
  }
  if (isTRUE(build_step_a_slope)) {
    if (is.null(slope11_files) || !is.character(slope11_files) || length(slope11_files) == 0L ||
        any(!file.exists(slope11_files))) {
      stop("slope11_files must be existing file paths when build_step_a_slope = TRUE.")
    }
  }
  if (!is.character(python_bin) || length(python_bin) != 1L || !nzchar(python_bin) ||
      !file.exists(python_bin)) {
    stop("python_bin not found: '", python_bin, "'.")
  }

  script_path <- system.file("python", "build_rasters.py", package = "LandUnavailabilityR")
  if (!nzchar(script_path) || !file.exists(script_path)) {
    fallback <- file.path("inst", "python", "build_rasters.py")
    if (file.exists(fallback)) {
      script_path <- fallback
    } else {
      stop("Cannot locate inst/python/build_rasters.py in LandUnavailabilityR.")
    }
  }

  # Sort DEM tiles ascending by publicationDate (tie-break by basename)
  pub_dates <- as.Date(dem_pub_dates)
  if (anyNA(pub_dates)) {
    stop("dem_pub_dates could not be coerced to Date without NAs.")
  }
  ord_dem <- order(pub_dates, basename(dem_files))
  dem_files_sorted <- normalizePath(dem_files[ord_dem], mustWork = TRUE)

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)
  out_dir_abs <- normalizePath(out_dir, mustWork = TRUE)
  work_dir_abs <- normalizePath(work_dir, mustWork = TRUE)

  # Filter NPS parks to CONUS and exclude linear/waterways per spec
  if (!inherits(nps_parks_sf, "sf")) {
    stop("nps_parks_sf must be an 'sf' object.")
  }
  if (!inherits(us_states_sf, "sf")) {
    stop("us_states_sf must be an 'sf' object.")
  }
  if (is.na(sf::st_crs(nps_parks_sf)) || is.na(sf::st_crs(us_states_sf))) {
    stop("us_states_sf and nps_parks_sf must have valid non-NA CRSs.")
  }

  us_5070 <- sf::st_make_valid(sf::st_transform(us_states_sf, crs = 5070L))
  nps_5070 <- sf::st_make_valid(sf::st_transform(nps_parks_sf, crs = 5070L))

  if (nrow(nps_5070) > 0L) {
    if ("STATE" %in% names(nps_5070)) {
      st_vals <- as.character(nps_5070$STATE)
      nps_5070 <- nps_5070[is.na(st_vals) | !(st_vals %chin% c("AK", "HI", "PR", "VI", "GU", "AS", "MP")), , drop = FALSE]
    }
    if ("UNIT_CODE" %in% names(nps_5070)) {
      uc_vals <- as.character(nps_5070$UNIT_CODE)
      excl_codes <- c("ILMI", "GRSP", "MISS", "EBLA", "TIMU", "UPDE", "MNRR", "NIOB")
      nps_5070 <- nps_5070[is.na(uc_vals) | !(uc_vals %chin% excl_codes), , drop = FALSE]
    }
    if (nrow(nps_5070) > 0L && nrow(us_5070) > 0L) {
      in_conus <- lengths(sf::st_intersects(nps_5070, us_5070)) > 0L
      nps_5070 <- nps_5070[in_conus, , drop = FALSE]
    }
  }

  us_gpkg <- f_write_mask_gpkg(us_5070, file.path(work_dir_abs, "us_states_5070.gpkg"))
  ca_gpkg <- f_write_mask_gpkg(ca_mask_sf, file.path(work_dir_abs, "ca_mask_5070.gpkg"))
  mx_gpkg <- f_write_mask_gpkg(mx_mask_sf, file.path(work_dir_abs, "mx_mask_5070.gpkg"))
  gl_gpkg <- f_write_mask_gpkg(gl_water_sf, file.path(work_dir_abs, "gl_water_5070.gpkg"))
  pk_gpkg <- f_write_mask_gpkg(nps_5070, file.path(work_dir_abs, "nps_parks_5070.gpkg"))

  cfg_path <- file.path(work_dir_abs, "build_config.json")
  qa_json <- file.path(work_dir_abs, "build_qa.json")

  cfg <- list(
    dem_files_sorted = dem_files_sorted,
    nlcd_2011_files = normalizePath(nlcd_2011_files, mustWork = TRUE),
    nlcd_2001_files = normalizePath(nlcd_2001_files, mustWork = TRUE),
    us_states_gpkg = us_gpkg,
    ca_mask_gpkg = ca_gpkg,
    mx_mask_gpkg = mx_gpkg,
    gl_water_gpkg = gl_gpkg,
    nps_parks_gpkg = pk_gpkg,
    out_dir = out_dir_abs,
    work_dir = work_dir_abs,
    grid_extent = as.numeric(grid_extent),
    grid_res = as.numeric(grid_res),
    build_step_a_slope = isTRUE(build_step_a_slope),
    slope11_files = if (!is.null(slope11_files)) normalizePath(slope11_files, mustWork = TRUE) else NULL,
    qa_json = qa_json
  )
  f_write_build_config_json(cfg, cfg_path)

  res_out <- suppressWarnings(system2(
    python_bin,
    args = c("-B", shQuote(c(script_path, "--config", cfg_path))),
    stdout = TRUE,
    stderr = TRUE
  ))
  status <- attr(res_out, "status")
  if (!is.null(status) && status != 0L) {
    stop(
      "build_rasters.py failed with exit status ", status, ":\n",
      paste(res_out, collapse = "\n")
    )
  }

  paths_dt <- data.table::fread(file.path(work_dir_abs, "qa_paths.csv"), colClasses = "character")
  scalars_dt <- data.table::fread(file.path(work_dir_abs, "qa_scalars.csv"))
  void_locs_dt <- data.table::fread(file.path(work_dir_abs, "qa_void_locs.csv"))
  nlcd11_dt <- data.table::fread(file.path(work_dir_abs, "qa_nlcd_2011_counts.csv"))
  nlcd01_dt <- data.table::fread(file.path(work_dir_abs, "qa_nlcd_2001_counts.csv"))

  get_path <- function(k) {
    v <- paths_dt$path[paths_dt$key == k]
    if (length(v) == 0L || !nzchar(v)) NULL else v
  }
  get_scalar <- function(k) {
    v <- scalars_dt$value[scalars_dt$metric == k]
    if (length(v) == 0L) NA_integer_ else as.numeric(v[1L])
  }

  list(
    master_dem_slope = get_path("master_dem_slope"),
    master_lu_phys = get_path("master_lu_phys"),
    master_lu_phys_150m = get_path("master_lu_phys_150m"),
    master_lu_phys_300m = get_path("master_lu_phys_300m"),
    master_buildable_2001 = get_path("master_buildable_2001"),
    master_buildable_2011 = get_path("master_buildable_2011"),
    master_buildable_2001_150m = get_path("master_buildable_2001_150m"),
    master_buildable_2011_150m = get_path("master_buildable_2011_150m"),
    master_step_a_slope11 = get_path("master_step_a_slope11"),
    qa = list(
      dem_void_count = get_scalar("dem_void_count"),
      dem_void_locations = void_locs_dt,
      nlcd_2011_pre_fill_counts = nlcd11_dt,
      nlcd_2001_pre_fill_counts = nlcd01_dt,
      interior_fill_2011_count = get_scalar("interior_fill_2011_count"),
      interior_fill_2001_count = get_scalar("interior_fill_2001_count"),
      marine_flood_count = get_scalar("marine_flood_count"),
      residual_ca_count = get_scalar("residual_ca_count"),
      residual_mx_count = get_scalar("residual_mx_count"),
      residual_gl_count = get_scalar("residual_gl_count"),
      residual_ocean_count = get_scalar("residual_ocean_count"),
      step_a_dedup_pairs = get_scalar("step_a_dedup_pairs")
    )
  )
}

#' Build Master Physical Land Unavailability and Buildable Land ZSTD COGs
#'
#' Builds the canonical \code{EPSG:5070} \code{30m} ZSTD COGs
#' (\code{master_dem_slope.tif}, \code{master_lu_phys.tif},
#' \code{master_buildable_2001.tif}, \code{master_buildable_2011.tif}), exact
#' block-averaged \code{150m} and \code{300m} Float32 multi-band COGs, and an
#' optional native-longlat Step-A slope VRT on the locked CONUS grid
#' (\code{extent = c(-2506185, 2408415, 119115, 3322815)}, \code{res = 30},
#' \code{163820 x 106790}).
#'
#' @param dem_files Character vector of raw USGS DEM GeoTIFF paths.
#' @param dem_pub_dates Date or character vector of \code{publicationDate}
#'   values matching \code{dem_files} (sorted ascending so newer tiles overwrite
#'   older voids).
#' @param nlcd_2011_files Character vector of raw NLCD 2011 GeoTIFF paths.
#' @param nlcd_2001_files Character vector of raw NLCD 2001 GeoTIFF paths.
#' @param us_states_sf \code{sf} polygon layer of CONUS US states.
#' @param ca_mask_sf \code{sf} polygon layer of Canadian land boundaries.
#' @param mx_mask_sf \code{sf} polygon layer of Mexican land boundaries.
#' @param gl_water_sf \code{sf} polygon layer of Great Lakes water + connecting
#'   rivers sealing the St. Lawrence River.
#' @param nps_parks_sf \code{sf} polygon layer of NPS park boundaries.
#' @param out_dir Output directory for finished \code{512x512} ZSTD COGs.
#' @param work_dir Scratch directory for intermediate BigTIFFs (default
#'   \code{"/var/tmp/lu_build"}).
#' @param slope11_files Optional character vector of legacy degree-slope files
#'   for Step-A native-longlat VRT construction.
#' @param build_step_a_slope Logical; if \code{TRUE}, constructs
#'   \code{master_step_a_slope11.vrt} in native \code{longlat} with duplicate
#'   tile pairs averaged.
#' @return Named list of output COG file paths and a \code{qa} metadata list
#'   (pre-clamp CONUS DEM void count/locations, pre-fill NLCD code tables,
#'   interior EDT fill counts, flood-fill/residual counts).
#' @importFrom data.table "%chin%" fread
#' @importFrom sf st_crs st_geometry st_intersects st_is_empty st_make_valid
#'   st_sf st_transform st_write
#' @export
lu_build_master_rasters <- function(dem_files,
                                    dem_pub_dates,
                                    nlcd_2011_files,
                                    nlcd_2001_files,
                                    us_states_sf,
                                    ca_mask_sf,
                                    mx_mask_sf,
                                    gl_water_sf,
                                    nps_parks_sf,
                                    out_dir,
                                    work_dir = "/var/tmp/lu_build",
                                    slope11_files = NULL,
                                    build_step_a_slope = FALSE) {
  f_run_master_raster_pipeline(
    dem_files = dem_files,
    dem_pub_dates = dem_pub_dates,
    nlcd_2011_files = nlcd_2011_files,
    nlcd_2001_files = nlcd_2001_files,
    us_states_sf = us_states_sf,
    ca_mask_sf = ca_mask_sf,
    mx_mask_sf = mx_mask_sf,
    gl_water_sf = gl_water_sf,
    nps_parks_sf = nps_parks_sf,
    out_dir = out_dir,
    work_dir = work_dir,
    slope11_files = slope11_files,
    build_step_a_slope = build_step_a_slope,
    grid_extent = c(-2506185, 2408415, 119115, 3322815),
    grid_res = 30
  )
}
