#' Buffer an sf or sfc Object in Equal-Area Coordinates
#'
#' Buffers each geometry in an \code{sf} or \code{sfc} object by either a fixed
#' distance in meters or a fraction of \code{sqrt(area)}. Captures the full
#' input \code{crs} object (rather than \code{$epsg}) so custom WKT projections
#' without an EPSG code are preserved cleanly.
#'
#' @param sf_obj An \code{sf} or \code{sfc} object with a valid non-missing CRS.
#' @param meters Non-negative numeric scalar buffer distance in meters, or
#'   \code{NULL}. Mutually exclusive with \code{percent}.
#' @param percent Non-negative numeric scalar buffer multiplier applied to
#'   \code{sqrt(area)} in \code{transform_crs}, or \code{NULL}. Mutually
#'   exclusive with \code{meters}.
#' @param transform_crs Target CRS used for buffering. Defaults to \code{5070L}
#'   (CONUS Albers Equal Area).
#' @param out_crs Output CRS for the returned object. If \code{NULL} (default),
#'   restores the full original CRS of \code{sf_obj}.
#' @return A buffered \code{sf} or \code{sfc} object (matching the input class)
#'   in \code{out_crs}.
#' @importFrom sf st_area st_buffer st_crs st_transform
#' @export
lu_buffer_sf <- function(sf_obj,
                         meters = NULL,
                         percent = NULL,
                         transform_crs = 5070L,
                         out_crs = NULL) {
  if (!inherits(sf_obj, c("sf", "sfc"))) {
    stop("lu_buffer_sf() requires an 'sf' or 'sfc' object.")
  }

  orig_crs <- sf::st_crs(sf_obj)
  if (is.na(orig_crs)) {
    stop("lu_buffer_sf() requires sf_obj to have a valid non-NA CRS.")
  }

  if (is.null(meters) && is.null(percent)) {
    stop("lu_buffer_sf() requires either 'meters' or 'percent' to be non-NULL.")
  }
  if (!is.null(meters) && !is.null(percent)) {
    stop("lu_buffer_sf() 'meters' and 'percent' are mutually exclusive.")
  }

  if (!is.null(meters)) {
    if (!is.numeric(meters) || length(meters) != 1L || is.na(meters) ||
        !is.finite(meters) || meters < 0) {
      stop("lu_buffer_sf() 'meters' must be a finite numeric scalar >= 0.")
    }
  }
  if (!is.null(percent)) {
    if (!is.numeric(percent) || length(percent) != 1L || is.na(percent) ||
        !is.finite(percent) || percent < 0) {
      stop("lu_buffer_sf() 'percent' must be a finite numeric scalar >= 0.")
    }
  }

  if (is.null(out_crs)) {
    out_crs <- orig_crs
  }

  sf_trans <- sf::st_transform(sf_obj, crs = transform_crs)

  if ((!is.null(meters) && meters == 0) || (!is.null(percent) && percent == 0)) {
    return(sf::st_transform(sf_trans, crs = out_crs))
  }

  if (!is.null(meters)) {
    sf_buf <- sf::st_buffer(sf_trans, dist = meters)
  } else {
    areas <- as.numeric(sf::st_area(sf_trans))
    areas[is.na(areas) | areas < 0] <- 0
    dist_vec <- sqrt(areas) * percent
    sf_buf <- sf::st_buffer(sf_trans, dist = dist_vec)
  }

  sf::st_transform(sf_buf, crs = out_crs)
}

#' Compute Clockwise Angle from EPSG:5070 Grid +Y to True Geographic North
#'
#' Perturbs each point north in \code{EPSG:4326} and transforms back to
#' \code{EPSG:5070} to measure the local clockwise azimuth (in degrees) from
#' grid \code{+Y} to true geographic North.
#'
#' @param pts_5070 An \code{sf} or \code{sfc} object containing \code{POINT}
#'   geometries (in \code{EPSG:5070}, or any valid CRS which will be transformed
#'   to \code{EPSG:5070}).
#' @return Numeric vector of clockwise angles in degrees from grid \code{+Y} to
#'   true North, one element per input point.
#' @importFrom sf st_coordinates st_crs st_geometry st_geometry_type st_is_empty
#'   st_point st_sfc st_transform
#' @export
lu_local_north_deg <- function(pts_5070) {
  if (!inherits(pts_5070, c("sf", "sfc"))) {
    stop("lu_local_north_deg() requires an 'sf' or 'sfc' object.")
  }

  geom <- if (inherits(pts_5070, "sf")) sf::st_geometry(pts_5070) else pts_5070
  if (is.na(sf::st_crs(geom))) {
    stop("lu_local_north_deg() requires a valid non-NA CRS.")
  }

  if (length(geom) == 0L) {
    return(numeric(0L))
  }

  gtypes <- as.character(sf::st_geometry_type(geom, by_geometry = TRUE))
  if (!all(gtypes == "POINT")) {
    stop("lu_local_north_deg() requires POINT geometries.")
  }

  geom_5070 <- sf::st_transform(geom, crs = 5070L)
  empty_flag <- sf::st_is_empty(geom_5070)
  out_deg <- rep(NA_real_, length(geom_5070))

  if (all(empty_flag)) {
    return(out_deg)
  }

  valid_idx <- which(!empty_flag)
  g_valid <- geom_5070[valid_idx]
  coords_0 <- sf::st_coordinates(g_valid)

  g_4326 <- sf::st_transform(g_valid, crs = 4326L)
  coords_4326 <- sf::st_coordinates(g_4326)

  pts_north_4326 <- sf::st_sfc(
    lapply(seq_len(nrow(coords_4326)), function(i) {
      sf::st_point(c(coords_4326[i, 1L], coords_4326[i, 2L] + 0.001))
    }),
    crs = 4326L
  )
  pts_north_5070 <- sf::st_transform(pts_north_4326, crs = 5070L)
  coords_n <- sf::st_coordinates(pts_north_5070)

  dx <- coords_n[, 1L] - coords_0[, 1L]
  dy <- coords_n[, 2L] - coords_0[, 2L]
  out_deg[valid_idx] <- atan2(dx, dy) * 180 / pi
  out_deg
}

#' Format Canonical Ring Label
#' @keywords internal
f_format_ring_label <- function(r_in_km, r_out_km) {
  fmt_one <- function(x) {
    if (abs(x - round(x)) < 1e-9) {
      sprintf("%02d", as.integer(round(x)))
    } else {
      gsub("\\.", "p", as.character(x))
    }
  }
  vapply(seq_along(r_in_km), function(i) {
    paste0("ring_", fmt_one(r_in_km[i]), "_", fmt_one(r_out_km[i]), "km")
  }, character(1L))
}

#' Validate Ring Inputs and Return Prepared Centroids in EPSG:5070
#' @keywords internal
f_prep_ring_inputs <- function(centroids_sf, id_col, radii_km) {
  if (!inherits(centroids_sf, "sf")) {
    stop("centroids_sf must be an 'sf' object.")
  }
  if (!is.character(id_col) || length(id_col) != 1L || !(id_col %in% names(centroids_sf))) {
    stop("id_col '", id_col, "' not found in centroids_sf.")
  }
  if (is.na(sf::st_crs(centroids_sf))) {
    stop("centroids_sf must have a valid non-NA CRS.")
  }
  if (!is.numeric(radii_km) || length(radii_km) < 2L || anyNA(radii_km) ||
      any(!is.finite(radii_km)) || radii_km[1L] < 0 || any(diff(radii_km) <= 0)) {
    stop("radii_km must be a strictly increasing finite numeric vector with radii_km[1] >= 0.")
  }

  pts_5070 <- sf::st_transform(centroids_sf, crs = 5070L)
  gtypes <- as.character(sf::st_geometry_type(pts_5070, by_geometry = TRUE))
  if (length(gtypes) > 0L && !all(gtypes == "POINT")) {
    stop("centroids_sf must contain POINT geometries.")
  }
  pts_5070
}

#' Extract Polygonal Geometry Components Safely
#' @keywords internal
f_extract_polygonal <- function(geom) {
  if (length(geom) == 0L || sf::st_is_empty(geom)) {
    return(sf::st_polygon())
  }
  gtype <- as.character(sf::st_geometry_type(geom))
  if (gtype %in% c("POLYGON", "MULTIPOLYGON")) {
    return(geom)
  }
  if (gtype == "GEOMETRYCOLLECTION") {
    polys <- suppressWarnings(sf::st_collection_extract(sf::st_sfc(geom), "POLYGON"))
    if (length(polys) == 0L || all(sf::st_is_empty(polys))) {
      return(sf::st_polygon())
    }
    if (length(polys) > 1L) {
      polys <- sf::st_union(polys)
    }
    return(polys[[1L]])
  }
  sf::st_polygon()
}

#' Intersect Annulus or Wedge Geometries with Matching clip_sf Polygons
#' @keywords internal
f_clip_rings_by_id <- function(rings_sf, clip_sf, id_col) {
  if (!inherits(clip_sf, "sf")) {
    stop("clip_sf must be an 'sf' object.")
  }
  if (!(id_col %in% names(clip_sf))) {
    stop("id_col '", id_col, "' not found in clip_sf.")
  }
  if (is.na(sf::st_crs(clip_sf))) {
    stop("clip_sf must have a valid non-NA CRS.")
  }

  clip_5070 <- sf::st_transform(clip_sf, crs = 5070L)
  clip_5070 <- sf::st_make_valid(clip_5070)
  clip_ids <- as.character(clip_5070[[id_col]])
  clip_geom <- sf::st_geometry(clip_5070)

  ring_ids <- as.character(rings_sf[[id_col]])
  ring_geom <- sf::st_geometry(rings_sf)

  # Pre-group clip geometries by id_col in case clip_sf has multiple rows per ID
  id_to_clip <- split(seq_along(clip_ids), clip_ids)

  n_rings <- nrow(rings_sf)
  out_geoms <- vector("list", n_rings)
  keep <- logical(n_rings)

  for (i in seq_len(n_rings)) {
    if (sf::st_is_empty(ring_geom[[i]])) {
      next
    }
    idx_c <- id_to_clip[[ring_ids[i]]]
    if (is.null(idx_c) || length(idx_c) == 0L) {
      next
    }
    c_geom <- if (length(idx_c) == 1L) {
      clip_geom[idx_c]
    } else {
      sf::st_union(clip_geom[idx_c])
    }
    if (all(sf::st_is_empty(c_geom))) {
      next
    }
    inter <- suppressWarnings(sf::st_intersection(ring_geom[i], c_geom))
    if (length(inter) == 0L || all(sf::st_is_empty(inter))) {
      next
    }
    poly_i <- f_extract_polygonal(inter[[1L]])
    if (!sf::st_is_empty(poly_i)) {
      area_i <- as.numeric(sf::st_area(poly_i))
      if (!is.na(area_i) && area_i > 0) {
        poly_i <- sf::st_make_valid(sf::st_sfc(poly_i, crs = 5070L))[[1L]]
        if (!sf::st_is_empty(poly_i) && as.numeric(sf::st_area(poly_i)) > 0) {
          out_geoms[[i]] <- poly_i
          keep[i] <- TRUE
        }
      }
    }
  }

  if (!any(keep)) {
    empty_df <- sf::st_drop_geometry(rings_sf)[0L, , drop = FALSE]
    return(sf::st_sf(empty_df, geometry = sf::st_sfc(crs = 5070L)))
  }

  out_df <- sf::st_drop_geometry(rings_sf)[keep, , drop = FALSE]
  rownames(out_df) <- NULL
  out_sfc <- sf::st_sfc(out_geoms[keep], crs = 5070L)
  sf::st_sf(out_df, geometry = out_sfc)
}

#' Construct Disjoint Annular Ring Polygons Around Centroids
#'
#' Constructs disjoint concentric annular rings in \code{EPSG:5070} with
#' OGC-valid ring winding, optionally clipped to matching polygons in
#' \code{clip_sf}.
#'
#' @details Each circular boundary is discretized as a 256-vertex regular
#'   polygon, whose area is \code{-0.010\%} below analytical \eqn{\pi r^2}
#'   (negligible impact on share-weighted extractions).
#'
#' @param centroids_sf An \code{sf} object with \code{POINT} geometries.
#' @param id_col Character scalar giving the identifier column name.
#' @param radii_km Strictly increasing numeric vector of ring boundaries in km.
#'   Defaults to \code{c(0, 5, 10, 20, 30, 40, 50, 60, 70, 80, 90, 100)}
#'   (11 disjoint annuli).
#' @param clip_sf Optional \code{sf} polygon object containing \code{id_col} to
#'   intersect with each annulus. Empty intersections are dropped cleanly.
#' @return An \code{sf} object in \code{EPSG:5070} with columns \code{id_col},
#'   \code{ring_label}, \code{r_inner_km}, \code{r_outer_km}, and \code{geometry}.
#' @importFrom sf st_area st_collection_extract st_coordinates st_crs
#'   st_drop_geometry st_geometry st_geometry_type st_intersection st_is_empty
#'   st_make_valid st_polygon st_sf st_sfc st_transform st_union
#' @export
lu_make_rings <- function(centroids_sf,
                          id_col = "GEOID",
                          radii_km = c(0, 5, 10, 20, 30, 40, 50, 60, 70, 80, 90, 100),
                          clip_sf = NULL) {
  pts_5070 <- f_prep_ring_inputs(centroids_sf, id_col, radii_km)
  n_pts <- nrow(pts_5070)
  n_rings <- length(radii_km) - 1L
  r_in_vec <- radii_km[seq_len(n_rings)]
  r_out_vec <- radii_km[-1L]
  ring_labels <- f_format_ring_label(r_in_vec, r_out_vec)

  if (n_pts == 0L) {
    empty_df <- data.frame(
      id = pts_5070[[id_col]][0L],
      ring_label = character(0L),
      r_inner_km = numeric(0L),
      r_outer_km = numeric(0L),
      stringsAsFactors = FALSE
    )
    names(empty_df)[1L] <- id_col
    return(sf::st_sf(empty_df, geometry = sf::st_sfc(crs = 5070L)))
  }

  n_seg <- 256L
  theta <- seq(0, 2 * pi, length.out = n_seg + 1L)
  cos_t <- cos(theta)
  sin_t <- sin(theta)

  ids <- pts_5070[[id_col]]
  geom_pts <- sf::st_geometry(pts_5070)
  empty_pt <- sf::st_is_empty(geom_pts)

  total_rows <- n_pts * n_rings
  out_id <- rep(ids, each = n_rings)
  out_label <- rep(ring_labels, times = n_pts)
  out_rin <- rep(r_in_vec, times = n_pts)
  out_rout <- rep(r_out_vec, times = n_pts)
  poly_list <- vector("list", total_rows)

  idx <- 1L
  for (i in seq_len(n_pts)) {
    if (empty_pt[i]) {
      for (k in seq_len(n_rings)) {
        poly_list[[idx]] <- sf::st_polygon()
        idx <- idx + 1L
      }
      next
    }
    xy <- sf::st_coordinates(geom_pts[i])
    cx <- xy[1L, 1L]
    cy <- xy[1L, 2L]
    for (k in seq_len(n_rings)) {
      r_in_m <- r_in_vec[k] * 1000
      r_out_m <- r_out_vec[k] * 1000
      outer_ring <- cbind(cx + r_out_m * cos_t, cy + r_out_m * sin_t)
      outer_ring[n_seg + 1L, ] <- outer_ring[1L, ]
      if (r_in_m == 0) {
        poly_list[[idx]] <- sf::st_polygon(list(outer_ring))
      } else {
        inner_ring <- cbind(cx + r_in_m * cos_t, cy + r_in_m * sin_t)
        inner_ring[n_seg + 1L, ] <- inner_ring[1L, ]
        rev_inner_ring <- inner_ring[rev(seq_len(n_seg + 1L)), , drop = FALSE]
        poly_list[[idx]] <- sf::st_polygon(list(outer_ring, rev_inner_ring))
      }
      idx <- idx + 1L
    }
  }

  out_df <- data.frame(
    id = out_id,
    ring_label = out_label,
    r_inner_km = out_rin,
    r_outer_km = out_rout,
    stringsAsFactors = FALSE
  )
  names(out_df)[1L] <- id_col

  out_sfc <- sf::st_make_valid(sf::st_sfc(poly_list, crs = 5070L))
  out_sf <- sf::st_sf(out_df, geometry = out_sfc)

  if (!is.null(clip_sf)) {
    out_sf <- f_clip_rings_by_id(out_sf, clip_sf, id_col)
  }

  out_sf
}

#' Construct True-North-Aligned Directional Wedges Around Centroids
#'
#' Partitions each concentric annulus into \code{n_wedges} equal angular
#' sectors centered on true geographic North (via \code{lu_local_north_deg()})
#' in \code{EPSG:5070}.
#'
#' @param centroids_sf An \code{sf} object with \code{POINT} geometries.
#' @param id_col Character scalar giving the identifier column name.
#' @param radii_km Strictly increasing numeric vector of ring boundaries in km.
#' @param n_wedges Integer number of angular wedges (default \code{8L},
#'   producing \code{N}, \code{NE}, \code{E}, \code{SE}, \code{S}, \code{SW},
#'   \code{W}, \code{NW} 45-degree sectors).
#' @param clip_sf Optional \code{sf} polygon object containing \code{id_col} to
#'   intersect with each wedge. Empty intersections are dropped cleanly.
#' @return An \code{sf} object in \code{EPSG:5070} with columns \code{id_col},
#'   \code{ring_label}, \code{wedge_idx}, \code{wedge_name}, and \code{geometry}.
#' @importFrom sf st_coordinates st_crs st_geometry st_is_empty st_make_valid
#'   st_polygon st_sf st_sfc
#' @export
lu_make_wedges <- function(centroids_sf,
                           id_col = "GEOID",
                           radii_km = c(0, 5, 10, 20, 30, 40, 50, 60, 70, 80, 90, 100),
                           n_wedges = 8L,
                           clip_sf = NULL) {
  n_wedges <- as.integer(n_wedges)
  if (length(n_wedges) != 1L || is.na(n_wedges) || n_wedges < 1L) {
    stop("n_wedges must be a positive integer scalar.")
  }

  pts_5070 <- f_prep_ring_inputs(centroids_sf, id_col, radii_km)
  n_pts <- nrow(pts_5070)
  n_rings <- length(radii_km) - 1L
  r_in_vec <- radii_km[seq_len(n_rings)]
  r_out_vec <- radii_km[-1L]
  ring_labels <- f_format_ring_label(r_in_vec, r_out_vec)

  wedge_names <- if (n_wedges == 8L) {
    c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
  } else {
    paste0("W", seq_len(n_wedges))
  }

  if (n_pts == 0L) {
    empty_df <- data.frame(
      id = pts_5070[[id_col]][0L],
      ring_label = character(0L),
      wedge_idx = integer(0L),
      wedge_name = character(0L),
      stringsAsFactors = FALSE
    )
    names(empty_df)[1L] <- id_col
    return(sf::st_sf(empty_df, geometry = sf::st_sfc(crs = 5070L)))
  }

  alpha_deg <- lu_local_north_deg(pts_5070)
  sector_deg <- 360 / n_wedges
  half_sector <- sector_deg / 2
  n_arc <- 32L

  ids <- pts_5070[[id_col]]
  geom_pts <- sf::st_geometry(pts_5070)
  empty_pt <- sf::st_is_empty(geom_pts)

  n_per_pt <- n_rings * n_wedges
  total_rows <- n_pts * n_per_pt

  out_id <- rep(ids, each = n_per_pt)
  out_ring <- rep(rep(ring_labels, each = n_wedges), times = n_pts)
  out_widx <- rep(seq_len(n_wedges), times = n_pts * n_rings)
  out_wname <- rep(wedge_names, times = n_pts * n_rings)
  poly_list <- vector("list", total_rows)

  idx <- 1L
  for (i in seq_len(n_pts)) {
    if (empty_pt[i]) {
      for (m in seq_len(n_per_pt)) {
        poly_list[[idx]] <- sf::st_polygon()
        idx <- idx + 1L
      }
      next
    }
    xy <- sf::st_coordinates(geom_pts[i])
    cx <- xy[1L, 1L]
    cy <- xy[1L, 2L]
    a_i <- alpha_deg[i]

    # Precompute arc unit vectors for all wedges of this point
    arc_cos <- vector("list", n_wedges)
    arc_sin <- vector("list", n_wedges)
    for (w in seq_len(n_wedges)) {
      b0 <- (w - 1L) * sector_deg - half_sector
      b1 <- b0 + sector_deg
      phi0 <- (b0 + a_i) * pi / 180
      phi1 <- (b1 + a_i) * pi / 180
      # Decreasing phi goes CCW in (X = sin(phi), Y = cos(phi))
      phi_ccw <- seq(phi1, phi0, length.out = n_arc + 1L)
      arc_cos[[w]] <- cos(phi_ccw)
      arc_sin[[w]] <- sin(phi_ccw)
    }

    for (k in seq_len(n_rings)) {
      r_in_m <- r_in_vec[k] * 1000
      r_out_m <- r_out_vec[k] * 1000
      for (w in seq_len(n_wedges)) {
        sx <- arc_sin[[w]]
        cy_u <- arc_cos[[w]]
        outer_xy <- cbind(cx + r_out_m * sx, cy + r_out_m * cy_u)
        if (r_in_m == 0) {
          coords <- rbind(c(cx, cy), outer_xy, c(cx, cy))
        } else {
          inner_xy <- cbind(cx + r_in_m * rev(sx), cy + r_in_m * rev(cy_u))
          coords <- rbind(outer_xy, inner_xy, outer_xy[1L, , drop = FALSE])
        }
        poly_list[[idx]] <- sf::st_polygon(list(coords))
        idx <- idx + 1L
      }
    }
  }

  out_df <- data.frame(
    id = out_id,
    ring_label = out_ring,
    wedge_idx = out_widx,
    wedge_name = out_wname,
    stringsAsFactors = FALSE
  )
  names(out_df)[1L] <- id_col

  out_sfc <- sf::st_make_valid(sf::st_sfc(poly_list, crs = 5070L))
  out_sf <- sf::st_sf(out_df, geometry = out_sfc)

  if (!is.null(clip_sf)) {
    out_sf <- f_clip_rings_by_id(out_sf, clip_sf, id_col)
  }

  out_sf
}
