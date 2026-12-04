#' Ensure Character Vector Uses Valid UTF-8 Encoding
#' @keywords internal
f_ensure_utf8 <- function(x) {
  if (!is.character(x)) {
    x <- as.character(x)
  }
  if (length(x) == 0L) {
    return(x)
  }
  bad <- !is.na(x) & (!validUTF8(x) | Encoding(x) == "latin1")
  if (any(bad)) {
    x[bad] <- iconv(x[bad], from = "latin1", to = "UTF-8", sub = "")
  }
  enc2utf8(x)
}

#' Detect Non-CONUS CBSAs (AK, HI, PR, Territories)
#' @keywords internal
f_detect_non_conus_cbsa <- function(cbsa_sf, name_col) {
  n <- nrow(cbsa_sf)
  non_conus <- rep(FALSE, n)
  non_conus_st <- c("02", "15", "72", "60", "66", "69", "78",
                    "AK", "HI", "PR", "VI", "GU", "AS", "MP")

  for (scol in c("STATEFP", "STATEFP10", "STATEFP20", "STATEA", "STATE")) {
    if (scol %in% names(cbsa_sf)) {
      vals <- as.character(cbsa_sf[[scol]])
      non_conus <- non_conus | (!is.na(vals) & (vals %in% non_conus_st))
    }
  }

  if (!is.null(name_col) && name_col %in% names(cbsa_sf)) {
    nms <- f_ensure_utf8(cbsa_sf[[name_col]])
    non_conus <- non_conus | grepl(
      ",\\s*([A-Z]{2}-)*?(AK|HI|PR|VI|GU|AS|MP)(\\s|$|-)",
      nms,
      perl = TRUE
    )
  }
  non_conus
}

#' Detect Non-CONUS Places (AK, HI, PR, Territories)
#' @keywords internal
f_detect_non_conus_places <- function(places_sf, place_id_col, name_col) {
  n <- nrow(places_sf)
  non_conus <- rep(FALSE, n)
  non_conus_fp <- c("02", "15", "72", "60", "66", "69", "78")
  non_conus_abbr <- c("AK", "HI", "PR", "VI", "GU", "AS", "MP")

  for (scol in c("STATEFP", "STATEFP10", "STATEFP20", "STATEA", "STATE")) {
    if (scol %in% names(places_sf)) {
      vals <- as.character(places_sf[[scol]])
      vals_pad <- ifelse(!is.na(vals) & grepl("^[0-9]+$", vals),
                         sprintf("%02d", as.integer(vals)), vals)
      non_conus <- non_conus | (!is.na(vals_pad) & (vals_pad %in% c(non_conus_fp, non_conus_abbr)))
    }
  }

  if (place_id_col %in% names(places_sf)) {
    ids <- as.character(places_sf[[place_id_col]])
    non_conus <- non_conus | grepl("^G(02|15|72|60|66|69|78)0", ids)
  }

  if (!is.null(name_col) && name_col %in% names(places_sf)) {
    nms <- f_ensure_utf8(places_sf[[name_col]])
    non_conus <- non_conus | grepl(",\\s*(AK|HI|PR|VI|GU|AS|MP)\\b", nms, perl = TRUE)
  }
  non_conus
}

#' Resolve Name Column from sf Object
#' @keywords internal
f_resolve_name_col <- function(sf_obj, label) {
  for (cand in c("NAME", "NAME10", "NAME20", "NAMELSAD", "NAMELSAD10", "NAMELSAD20")) {
    if (cand %in% names(sf_obj)) {
      return(cand)
    }
  }
  stop("Could not find a NAME column in ", label, ".")
}

#' Match Each CBSA to Its Most Populous Majority-Contained Principal City
#'
#' Matches each CBSA polygon to the highest-population intersecting Census place
#' whose area overlap inside the CBSA strictly exceeds \code{overlap_thresh}
#' (default \code{0.5}), breaking population ties deterministically by
#' \code{place_id_col}. Enforces strict uniqueness (zero duplicate matched
#' places across CBSAs), zero missing matches, positive population, and valid
#' UTF-8 names.
#'
#' @param cbsa_sf An \code{sf} polygon object of CBSAs.
#' @param places_sf An \code{sf} polygon object of Census places.
#' @param pop_dt A \code{data.frame} or \code{data.table} containing
#'   \code{place_id_col} and \code{pop_col}.
#' @param cbsa_id_col Character scalar CBSA ID column name (default
#'   \code{"GEOID"}).
#' @param place_id_col Character scalar place ID column name (default
#'   \code{"GISJOIN"}).
#' @param pop_col Character scalar population column name in \code{pop_dt}
#'   (default \code{"pop"}).
#' @param overlap_thresh Numeric scalar overlap threshold in \code{(0, 1]}
#'   (default \code{0.5}).
#' @param conus_only Logical; if \code{TRUE} (default), filters \code{cbsa_sf}
#'   and \code{places_sf} to CONUS (excluding AK, HI, PR, and territories).
#' @return An \code{sf} object in \code{EPSG:5070} with active geometry column
#'   \code{place_geometry}, centroid column \code{place_centroid}, and columns
#'   \code{cbsa_id_col}, \code{NAME}, \code{paste0("place_", place_id_col)},
#'   \code{place_NAME}, \code{pop}, and \code{overlap_share}.
#' @importFrom data.table ":=" as.data.table copy uniqueN
#' @importFrom sf st_area st_bbox st_centroid st_crop st_crs st_drop_geometry
#'   st_geometry st_intersection st_intersects st_is_empty st_make_valid
#'   st_sf st_sfc st_transform
#' @export
lu_match_principal_cities <- function(cbsa_sf,
                                      places_sf,
                                      pop_dt,
                                      cbsa_id_col = "GEOID",
                                      place_id_col = "GISJOIN",
                                      pop_col = "pop",
                                      overlap_thresh = 0.5,
                                      conus_only = TRUE) {
  if (!inherits(cbsa_sf, "sf")) {
    stop("cbsa_sf must be an 'sf' object.")
  }
  if (!inherits(places_sf, "sf")) {
    stop("places_sf must be an 'sf' object.")
  }
  if (!is.data.frame(pop_dt)) {
    stop("pop_dt must be a data.frame or data.table.")
  }
  if (!(cbsa_id_col %in% names(cbsa_sf))) {
    stop("cbsa_id_col '", cbsa_id_col, "' not found in cbsa_sf.")
  }
  if (!(place_id_col %in% names(places_sf))) {
    stop("place_id_col '", place_id_col, "' not found in places_sf.")
  }
  if (!(place_id_col %in% names(pop_dt))) {
    stop("place_id_col '", place_id_col, "' not found in pop_dt.")
  }
  if (!(pop_col %in% names(pop_dt))) {
    stop("pop_col '", pop_col, "' not found in pop_dt.")
  }
  if (is.na(sf::st_crs(cbsa_sf)) || is.na(sf::st_crs(places_sf))) {
    stop("cbsa_sf and places_sf must both have valid non-NA CRSs.")
  }
  if (!is.numeric(overlap_thresh) || length(overlap_thresh) != 1L ||
      is.na(overlap_thresh) || overlap_thresh <= 0 || overlap_thresh >= 1) {
    stop("overlap_thresh must be a numeric scalar in (0, 1).")
  }

  cbsa_name_col <- f_resolve_name_col(cbsa_sf, "cbsa_sf")
  place_name_col <- f_resolve_name_col(places_sf, "places_sf")

  pop_clean <- data.table::as.data.table(data.table::copy(pop_dt))
  pop_clean <- pop_clean[, c(place_id_col, pop_col), with = FALSE]
  pop_clean[, (place_id_col) := as.character(get(place_id_col))]
  pop_clean[, (pop_col) := as.numeric(get(pop_col))]
  pop_clean <- pop_clean[!is.na(get(place_id_col)) & !is.na(get(pop_col)) & get(pop_col) > 0]
  if (data.table::uniqueN(pop_clean[[place_id_col]]) != nrow(pop_clean)) {
    stop("pop_dt contains duplicate ", place_id_col, " entries.")
  }

  non_conus_cbsa <- f_detect_non_conus_cbsa(cbsa_sf, cbsa_name_col)
  non_conus_places <- f_detect_non_conus_places(places_sf, place_id_col, place_name_col)

  if (isTRUE(conus_only)) {
    cbsa_work <- cbsa_sf[!non_conus_cbsa, , drop = FALSE]
    places_work <- places_sf[!non_conus_places, , drop = FALSE]
    is_conus_flag <- rep(TRUE, nrow(cbsa_work))
  } else {
    cbsa_work <- cbsa_sf
    places_work <- places_sf
    is_conus_flag <- !non_conus_cbsa
  }

  if (nrow(cbsa_work) == 0L) {
    stop("No target CBSAs remain after filtering.")
  }

  cbsa_5070 <- sf::st_make_valid(sf::st_transform(cbsa_work, crs = 5070L))
  places_5070 <- sf::st_make_valid(sf::st_transform(places_work, crs = 5070L))

  cbsa_5070$.lu_cbsa_name <- f_ensure_utf8(cbsa_5070[[cbsa_name_col]])
  places_5070$.lu_place_name <- f_ensure_utf8(places_5070[[place_name_col]])
  places_5070$.lu_place_id <- as.character(places_5070[[place_id_col]])

  # Join positive population
  pop_lookup <- pop_clean[[pop_col]]
  names(pop_lookup) <- pop_clean[[place_id_col]]
  places_5070$.lu_pop <- unname(pop_lookup[places_5070$.lu_place_id])
  places_5070 <- places_5070[!is.na(places_5070$.lu_pop) & places_5070$.lu_pop > 0, , drop = FALSE]

  p_areas <- as.numeric(sf::st_area(places_5070))
  keep_p <- !sf::st_is_empty(places_5070) & !is.na(p_areas) & p_areas > 0
  places_5070 <- places_5070[keep_p, , drop = FALSE]
  p_areas <- p_areas[keep_p]

  if (nrow(places_5070) == 0L) {
    stop("No valid places with pop > 0 remain.")
  }

  # Deterministic descending population sort, tie-broken by place_id_col
  ord_p <- order(-places_5070$.lu_pop, places_5070$.lu_place_id)
  places_5070 <- places_5070[ord_p, , drop = FALSE]
  p_areas <- p_areas[ord_p]

  hits <- sf::st_intersects(cbsa_5070, places_5070)
  cbsa_geoms <- sf::st_geometry(cbsa_5070)
  place_geoms <- sf::st_geometry(places_5070)

  n_cbsa <- nrow(cbsa_5070)
  matched_idx <- rep(NA_integer_, n_cbsa)
  matched_share <- rep(NA_real_, n_cbsa)

  for (i in seq_len(n_cbsa)) {
    cand <- hits[[i]]
    if (length(cand) == 0L) {
      next
    }
    # Ensure deterministic -pop, place_id order
    cand <- cand[order(-places_5070$.lu_pop[cand], places_5070$.lu_place_id[cand])]
    c_geom <- cbsa_geoms[i]
    c_bbox <- sf::st_bbox(c_geom)

    for (j in cand) {
      p_crop <- suppressWarnings(sf::st_crop(place_geoms[j], c_bbox))
      if (length(p_crop) == 0L || all(sf::st_is_empty(p_crop))) {
        next
      }
      inter <- suppressWarnings(sf::st_intersection(p_crop, c_geom))
      if (length(inter) == 0L || all(sf::st_is_empty(inter))) {
        next
      }
      inter_area <- sum(as.numeric(sf::st_area(inter)), na.rm = TRUE)
      share <- inter_area / p_areas[j]
      if (!is.na(share) && share > overlap_thresh) {
        matched_idx[i] <- j
        matched_share[i] <- share
        break
      }
    }
  }

  if (anyNA(matched_idx)) {
    miss_ids <- as.character(cbsa_5070[[cbsa_id_col]][is.na(matched_idx)])
    stop(
      "lu_match_principal_cities() failed to match ", length(miss_ids),
      " CBSA(s) with overlap_share > ", overlap_thresh, ": ",
      paste(miss_ids[seq_len(min(10L, length(miss_ids)))], collapse = ", ")
    )
  }

  matched_place_id <- places_5070[[place_id_col]][matched_idx]
  matched_place_name <- places_5070$.lu_place_name[matched_idx]
  matched_pop <- places_5070$.lu_pop[matched_idx]
  matched_geom <- place_geoms[matched_idx]
  matched_centroid <- suppressWarnings(sf::st_centroid(matched_geom))

  # Strict invariant assertions (globally and on CONUS subset)
  stopifnot(
    length(matched_idx) == n_cbsa,
    !anyNA(matched_place_id),
    !anyNA(matched_place_name),
    !anyNA(matched_pop),
    all(matched_pop > 0),
    !anyNA(matched_share),
    all(matched_share > overlap_thresh),
    data.table::uniqueN(as.character(matched_place_id)) == n_cbsa,
    all(validUTF8(cbsa_5070$.lu_cbsa_name)),
    all(validUTF8(matched_place_name))
  )

  if (any(is_conus_flag)) {
    conus_pid <- as.character(matched_place_id[is_conus_flag])
    stopifnot(
      !anyNA(conus_pid),
      data.table::uniqueN(conus_pid) == length(conus_pid),
      all(matched_pop[is_conus_flag] > 0)
    )
  }

  out_place_col <- paste0("place_", place_id_col)
  out_df <- data.frame(
    cbsa_id = cbsa_5070[[cbsa_id_col]],
    NAME = cbsa_5070$.lu_cbsa_name,
    place_id = matched_place_id,
    place_NAME = matched_place_name,
    pop = matched_pop,
    overlap_share = matched_share,
    stringsAsFactors = FALSE
  )
  names(out_df)[1L] <- cbsa_id_col
  names(out_df)[3L] <- out_place_col
  out_df$place_geometry <- matched_geom
  out_df$place_centroid <- matched_centroid

  sf::st_sf(
    out_df,
    sf_column_name = "place_geometry",
    crs = 5070L
  )
}
