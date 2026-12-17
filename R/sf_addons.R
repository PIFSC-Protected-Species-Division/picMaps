#' @title Expand Spatial Bounding Box
#' @description Expand an \code{sf} bounding box by an expansion factor.
#' @param bbox An \code{sf}, \code{sfc}, or \code{bbox} object. See \code{\link[sf:st_bbox]{sf::st_bbox}}.
#' @param ef Numeric expansion factor of length 1, 2, or 4.
#' If \code{length(ef) == 1}, the expansion factor is applied equally in all 4 directions.
#' If \code{length(ef) == 2}, the first applies to the \code{x} coordinate
#' and the second applies to the \code{y} coordinate. If \code{length(ef) == 4},
#' the first 2 apply to the west and east of the \code{x} coordinate, and the last 2
#' expand the \code{y} coordinate in the south and north directions respectively.
#' @author Josh M. London
#' @importFrom sf st_bbox st_crs
#' @export
st_expand <- function(bbox, ef) {
  if (!is.numeric(ef) || !length(ef) %in% c(1L, 2L, 4L)) {
    stop("'ef' argument must be a numeric vector of length 1, 2, or 4.", call. = FALSE)
  }
  if (length(ef) == 1L) ef <- c(ef, ef, ef, ef)
  if (length(ef) == 2L) ef <- c(ef[1], ef[1], ef[2], ef[2])

  bbox <- sf::st_bbox(bbox)
  xmin <- unname(bbox[["xmin"]])
  xmax <- unname(bbox[["xmax"]])
  ymin <- unname(bbox[["ymin"]])
  ymax <- unname(bbox[["ymax"]])

  x_min <- xmin - ef[1] * (xmax - xmin)
  x_max <- xmax + ef[2] * (xmax - xmin)
  y_min <- ymin - ef[3] * (ymax - ymin)
  y_max <- ymax + ef[4] * (ymax - ymin)

  sf::st_bbox(
    c(xmin = x_min, xmax = x_max, ymax = y_max, ymin = y_min),
    crs = sf::st_crs(bbox)
  )
}


#' @title \code{sf::st_bbox} for a list of \code{sf} or \code{sfc} objects
#' @param x A list of \code{sf}, \code{sfc}, or \code{bbox} objects.
#' @param union Logical. Should the bounding box of the combined objects be returned
#' instead of a list of bounding boxes?
#' @param as_sfc Logical. Should the bounding box (or boxes) be returned as \code{sfc} objects?
#' @importFrom sf st_bbox st_as_sfc st_crs st_transform
#' @export
#' @author Devin S. Johnson
st_bbox_list <- function(x, union = TRUE, as_sfc = FALSE) {
  if (!is.list(x) || length(x) == 0L) {
    stop("`x` must be a non-empty list of sf, sfc, or bbox objects.", call. = FALSE)
  }
  boxes <- lapply(x, sf::st_bbox)
  if (union) {
    sfc_list <- lapply(boxes, sf::st_as_sfc)
    target_crs <- sf::st_crs(sfc_list[[1]])
    sfc_list <- lapply(sfc_list, function(g) {
      if (!is.na(target_crs) && !is.na(sf::st_crs(g)) && sf::st_crs(g) != target_crs) {
        sf::st_transform(g, target_crs)
      } else {
        g
      }
    })
    out <- sf::st_bbox(do.call(c, sfc_list))
    if (as_sfc) out <- sf::st_as_sfc(out)
  } else {
    out <- if (as_sfc) lapply(boxes, sf::st_as_sfc) else boxes
  }
  return(out)
}


#' @title \code{sf::st_union} for a list of \code{sf} or \code{sfc} objects
#' @param x A list of \code{sf} or \code{sfc} objects.
#' @importFrom sf st_union st_geometry st_crs st_transform
#' @export
#' @author Devin S. Johnson
st_union_list <- function(x) {
  if (!is.list(x) || length(x) == 0L) {
    stop("`x` must be a non-empty list of sf or sfc objects.", call. = FALSE)
  }
  geoms <- lapply(x, sf::st_geometry)
  target_crs <- sf::st_crs(geoms[[1]])
  geoms <- lapply(geoms, function(g) {
    if (!is.na(target_crs) && !is.na(sf::st_crs(g)) && sf::st_crs(g) != target_crs) {
      sf::st_transform(g, target_crs)
    } else {
      g
    }
  })
  sf::st_union(do.call(c, geoms))
}


#' @title Predicate function for \code{st_filter}
#' @description Predicate function to use with \code{st_filter} such that
#' elements of \code{x} are selected if they are not contained within \code{y}.
#' See \code{\link[sf:st_within]{sf::st_within}}.
#' @param x Object of class \code{sf}, \code{sfc}, or \code{sfg}.
#' @param y Object of class \code{sf}, \code{sfc}, or \code{sfg}; defaults to \code{x}.
#' @param sparse Logical; should a sparse index list be returned (\code{TRUE}) or a dense
#' logical matrix? See \code{\link[sf:st_within]{sf::st_within}}.
#' @param prepared Logical; prepare geometry for \code{x} before looping over \code{y}?
#' See \code{\link[sf:st_within]{sf::st_within}}.
#' @param ... Passed on to \code{s2_options}.
#' @import sf
#' @export
st_not_within <- function(x, y = x, sparse = TRUE, prepared = TRUE, ...) {
  y_geom <- sf::st_union(sf::st_geometry(y))
  if (length(y_geom) == 0L || all(sf::st_is_empty(y_geom))) {
    y_geom <- sf::st_sfc(sf::st_polygon(), crs = sf::st_crs(x))
  }
  !sf::st_within(x, y_geom, sparse = sparse, prepared = prepared, ...)
}


#' @title Calculate cellsize value for hexagon grid
#' @description Calculates the appropriate \code{cellsize} argument for making
#' a hexagon grid with \code{\link[sf]{st_make_grid}}.
#' @param area A value (m^2, or a \code{units} area object) for the resulting area of a full hexagon cell.
#' @param radius The distance (m, or a \code{units} length object) from the centroid to the edge
#' midpoint (apothem/inradius) of a full hexagon cell.
#' @param sep The distance (m, or a \code{units} length object) between adjacent centroids of the hexagon grid.
#' @author Devin S. Johnson
#' @references See \url{https://github.com/r-spatial/sf/issues/1505}
#' @importFrom units set_units
#' @export
hex_size <- function(area = NULL, radius = NULL, sep = NULL) {
  n_spec <- (!is.null(area)) + (!is.null(radius)) + (!is.null(sep))
  if (n_spec == 0L) {
    stop("One of `area`, `radius`, or `sep` must be specified.", call. = FALSE)
  }
  if (n_spec > 1L) {
    warning("Multiple arguments supplied to `hex_size()`; using the first in order `area`, `radius`, `sep`.", call. = FALSE)
  }

  if (!is.null(area)) {
    area <- units::set_units(area, "m^2")
    return(as.numeric(sqrt(2 * area / sqrt(3))))
  }
  if (!is.null(radius)) {
    radius <- units::set_units(radius, "m")
    return(2 * as.numeric(radius))
  }
  sep <- units::set_units(sep, "m")
  as.numeric(sep)
}


#' @title Divide a polygon into k approximately equal-area polygons
#' @description Uses k-means clustering and Voronoi tessellation to divide a polygon
#' into \code{k} approximately equal-area sub-polygons.
#' @param polygon The \code{sf} or \code{sfc} polygon object to be divided.
#' @param k The number of resulting polygons.
#' @param n_samples The number of regular sample points used to perform k-means clustering.
#' @param seed Optional integer seed passed to \code{set.seed()} for reproducible clustering.
#' Defaults to \code{NULL} (leaves session RNG state untouched).
#' @author Google Gemini and Devin S. Johnson
#' @import sf
#' @importFrom stats kmeans
#' @export
st_divide_poly <- function(polygon, k, n_samples = 10000, seed = NULL) {
  if (!is.null(seed)) {
    set.seed(seed)
  }

  pts <- sf::st_sample(polygon, size = n_samples, type = "regular")
  coords <- sf::st_coordinates(pts)
  km <- stats::kmeans(coords[, c("X", "Y"), drop = FALSE], centers = k)

  centers <- sf::st_as_sf(
    as.data.frame(km$centers),
    coords = c("X", "Y"),
    crs = sf::st_crs(polygon)
  )

  voronoi <- sf::st_voronoi(sf::st_combine(centers), envelope = sf::st_geometry(polygon)) %>%
    sf::st_collection_extract("POLYGON") %>%
    sf::st_sf(crs = sf::st_crs(polygon))

  suppressWarnings(sf::st_intersection(voronoi, polygon))
}


#' @title Divide a polygon into Voronoi tessellations around inner polygons
#' @param outer_poly The \code{sf} or \code{sfc} polygon object to be divided.
#' @param inner_polys An \code{sf} data frame containing inner polygons used to partition \code{outer_poly}.
#' @param inner_id Optional string naming a column in \code{inner_polys} used to label the partitions.
#' @param sample_density Approximate number of regular points sampled across \code{inner_polys}
#' to capture their shape. Defaults to \code{5000}.
#' @author Google Gemini and Devin S. Johnson
#' @import sf
#' @importFrom dplyr group_by summarise
#' @export
st_partition_by_inner_polygons <- function(outer_poly, inner_polys, inner_id, sample_density = 5000) {
  .data <- NULL
  if (!is.na(sf::st_crs(outer_poly)) && !is.na(sf::st_crs(inner_polys)) &&
      sf::st_crs(inner_polys) != sf::st_crs(outer_poly)) {
    inner_polys <- sf::st_transform(inner_polys, sf::st_crs(outer_poly))
  }

  if (missing(inner_id)) {
    inner_polys$id <- seq_len(nrow(inner_polys))
    inner_id <- "id"
  } else if (!inner_id %in% names(inner_polys)) {
    stop("Column '", inner_id, "' not found in `inner_polys`.", call. = FALSE)
  }

  pts <- sf::st_sample(inner_polys, size = sample_density, type = "regular") %>%
    sf::st_as_sf()
  pts_idx <- sf::st_nearest_feature(pts, inner_polys)
  pts[[inner_id]] <- inner_polys[[inner_id]][pts_idx]

  voronoi <- sf::st_voronoi(sf::st_combine(pts), envelope = sf::st_geometry(outer_poly)) %>%
    sf::st_collection_extract("POLYGON") %>%
    sf::st_sf(crs = sf::st_crs(outer_poly)) %>%
    sf::st_make_valid()

  cell_idx <- sf::st_nearest_feature(sf::st_point_on_surface(sf::st_geometry(voronoi)), pts)
  voronoi[[inner_id]] <- pts[[inner_id]][cell_idx]

  partitioned <- voronoi %>%
    dplyr::group_by(.data[[inner_id]]) %>%
    dplyr::summarise()

  suppressWarnings(sf::st_intersection(partitioned, outer_poly))
}


#' @title Check for 0-360 vs -180-180 longitude convention
#' @param x An \code{sf}, \code{sfc}, or \code{bbox} object in geographic (lon/lat) coordinates.
#' @importFrom sf st_bbox st_crs st_is_longlat
#' @export
st_check_lon <- function(x) {
  if (!inherits(x, c("sf", "sfc", "bbox"))) {
    stop("Input must be an sf, sfc, or bbox object.", call. = FALSE)
  }
  if (is.na(sf::st_crs(x)) || !isTRUE(sf::st_is_longlat(x))) {
    stop("Input `x` must have a geographic (lon/lat) coordinate reference system.", call. = FALSE)
  }

  bb <- sf::st_bbox(x)
  xmin <- bb[["xmin"]]
  xmax <- bb[["xmax"]]

  if (xmin < 0 || xmax < 0) {
    return("-180-180")
  } else if (xmin > 180 || xmax > 180) {
    return("0-360")
  } else {
    return("ambiguous")
  }
}


#' @title Check if spatial data bounds overlap the antimeridian (dateline)
#' @param x An \code{sf}, \code{sfc}, or \code{bbox} spatial data object.
#' @import sf
#' @export
st_overlap_dateline <- function(x) {
  is_bb <- inherits(x, "bbox")
  if (is_bb) {
    x_geom <- sf::st_as_sfc(x)
  } else {
    x_geom <- sf::st_geometry(x)
  }

  if (is.na(sf::st_crs(x_geom))) {
    stop("`x` must have a valid coordinate reference system.", call. = FALSE)
  }
  if (!isTRUE(sf::st_is_longlat(x_geom))) {
    x_geom <- sf::st_transform(x_geom, 4326)
  }

  bb <- sf::st_bbox(x_geom)
  if (bb[["xmin"]] > bb[["xmax"]] || (bb[["xmin"]] < 180 && bb[["xmax"]] > 180)) {
    return(TRUE)
  }

  if (!is_bb && bb[["xmin"]] < 0 && bb[["xmax"]] > 0 && (bb[["xmax"]] - bb[["xmin"]]) > 180) {
    bb_360 <- sf::st_bbox(suppressWarnings(sf::st_shift_longitude(x_geom)))
    if ((bb_360[["xmax"]] - bb_360[["xmin"]]) < (bb[["xmax"]] - bb[["xmin"]]) &&
        bb_360[["xmin"]] < 180 && bb_360[["xmax"]] > 180) {
      return(TRUE)
    }
  }

  return(FALSE)
}
