#' @title Get A Coastline \code{sf} Polygon Object For Plotting and Mapping
#' @description Uses downloaded OSM data to construct an \code{sf} polygon coastline object.
#' Prior to using this function you must run \code{\link[picMaps]{osm_download}} or
#' \code{\link[picMaps]{osm_install}}.
#' @param x An \code{sf}, \code{sfc}, or \code{bbox} spatial object defining the query bounding box.
#' @param keep Numeric in \code{(0, 1]}; proportion of vertices retained after simplification
#' with \code{\link[rmapshaper]{ms_simplify}}. Set \code{keep = 1} for no simplification.
#' @param union Logical. Should the returned coastline be unioned into a single \code{MULTIPOLYGON}?
#' @param crop Logical. If \code{FALSE} (default), full polygons intersecting the bounding box of \code{x}
#' are returned. Set \code{TRUE} to clip coastline polygons strictly to the bounding box.
#' @author Josh M. London and Devin S. Johnson
#' @import sf
#' @importFrom rmapshaper ms_simplify
#' @export
osm_coast <- function(x, keep = 0.2, union = FALSE, crop = FALSE) {
  if (!is.numeric(keep) || length(keep) != 1L || is.na(keep) || keep <= 0 || keep > 1) {
    stop("`keep` must be a single numeric value in (0, 1].", call. = FALSE)
  }

  f <- file.path(get_data_loc(), "osm_coast", "osm_coast.gpkg")
  if (!file.exists(f)) {
    stop("OSM data has not been previously downloaded.\nSee ?picMaps::osm_download", call. = FALSE)
  }

  if (inherits(x, "bbox")) {
    x <- sf::st_as_sfc(x)
  }
  x_crs <- sf::st_crs(x)
  if (is.na(x_crs)) {
    stop("`x` must have a valid coordinate reference system.", call. = FALSE)
  }

  is_shifted <- isTRUE(sf::st_is_longlat(x)) && any(sf::st_bbox(x)[c("xmin", "xmax")] > 180)
  geom_4326 <- sf::st_transform(sf::st_geometry(x), 4326)
  bb <- sf::st_bbox(geom_4326)

  if (bb[["xmin"]] <= -179.9 && bb[["xmax"]] >= 179.9) {
    geom_shifted <- suppressWarnings(sf::st_shift_longitude(geom_4326))
    bb_shifted <- sf::st_bbox(geom_shifted)
    if ((bb_shifted[["xmax"]] - bb_shifted[["xmin"]]) < (bb[["xmax"]] - bb[["xmin"]])) {
      bb <- bb_shifted
    }
  }

  if ((bb[["xmax"]] - bb[["xmin"]]) >= 360) {
    qboxes <- list(sf::st_bbox(c(xmin = -180, ymin = bb[["ymin"]], xmax = 180, ymax = bb[["ymax"]]), crs = 4326))
  } else if (bb[["xmin"]] < 180 && bb[["xmax"]] > 180) {
    qboxes <- list(
      sf::st_bbox(c(xmin = bb[["xmin"]], ymin = bb[["ymin"]], xmax = 180, ymax = bb[["ymax"]]), crs = 4326),
      sf::st_bbox(c(xmin = -180, ymin = bb[["ymin"]], xmax = bb[["xmax"]] - 360, ymax = bb[["ymax"]]), crs = 4326)
    )
  } else if (bb[["xmin"]] >= 180 || bb[["xmax"]] > 180) {
    qboxes <- list(sf::st_bbox(
      c(xmin = bb[["xmin"]] - 360, ymin = bb[["ymin"]], xmax = bb[["xmax"]] - 360, ymax = bb[["ymax"]]),
      crs = 4326
    ))
  } else {
    qboxes <- list(sf::st_bbox(bb, crs = 4326))
  }

  land_list <- list()
  for (i in seq_along(qboxes)) {
    q_sfc <- sf::st_as_sfc(qboxes[[i]])
    bbox_wkt <- sf::st_as_text(q_sfc)
    tmp_geom <- sf::st_geometry(sf::st_read(dsn = f, wkt_filter = bbox_wkt, quiet = TRUE))
    if (length(tmp_geom) > 0L) {
      if (isTRUE(crop)) {
        tmp_geom <- suppressWarnings(sf::st_crop(tmp_geom, qboxes[[i]]))
        tmp_geom <- tmp_geom[!sf::st_is_empty(tmp_geom)]
        if (length(tmp_geom) > 0L && any(sf::st_is(tmp_geom, "GEOMETRYCOLLECTION"))) {
          tmp_geom <- suppressWarnings(sf::st_collection_extract(tmp_geom, "POLYGON"))
        }
        tmp_geom <- tmp_geom[
          sf::st_is(tmp_geom, c("POLYGON", "MULTIPOLYGON")) & !sf::st_is_empty(tmp_geom)
        ]
      }
      if (length(tmp_geom) > 0L) {
        land_list[[length(land_list) + 1L]] <- tmp_geom
      }
    }
  }

  if (length(land_list) == 0L) {
    return(sf::st_sf(geometry = sf::st_sfc(crs = x_crs)))
  }

  land_geom <- do.call(c, land_list)
  if (inherits(land_geom, "sfc_GEOMETRY")) {
    land_geom <- sf::st_cast(land_geom, "MULTIPOLYGON")
  }
  land_geom <- sf::st_transform(land_geom, crs = x_crs)
  if (is_shifted) land_geom <- sf::st_shift_longitude(land_geom)

  land <- sf::st_sf(geometry = land_geom)
  if (keep < 1) land <- rmapshaper::ms_simplify(land, keep = keep)
  if (union) land <- sf::st_sf(geometry = sf::st_union(sf::st_geometry(land)))
  sf::st_geometry(land) <- "geometry"

  return(land)
}
