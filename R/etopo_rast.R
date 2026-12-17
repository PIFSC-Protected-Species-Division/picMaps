#' @title Extract Bathymetry Data From Downloaded ETOPO 2022 Data
#' @param x An \code{sf}, \code{sfc}, or \code{bbox} spatial object defining the extent of the bathymetry raster.
#' @param resolution Resolution of the ETOPO bathymetry raster, either \code{60} or \code{30} arc-seconds.
#' Defaults to \code{60}.
#' @param keep_crs Logical. If \code{TRUE} (default) and \code{x} is in a CRS other than \code{EPSG:4326},
#' the cropped bathymetry raster is reprojected to \code{sf::st_crs(x)} via \code{terra::project()}.
#' @param ... Additional arguments passed to \code{terra::\link[terra]{project}} when \code{keep_crs = TRUE}.
#' @description Portions of this workflow were adapted from \code{topotools}
#' (\url{https://github.com/BigelowLab/topotools}) and modified for \code{picMaps}.
#' @references
#' \itemize{
#' \item NOAA National Centers for Environmental Information. 2022:
#' ETOPO 2022 15 Arc-Second Global Relief Model. NOAA National Centers for
#' Environmental Information. DOI: 10.25921/fd45-gt74.
#' \item \url{https://github.com/BigelowLab/topotools}
#' }
#' @importFrom terra rast ext crop shift merge project
#' @importFrom sf st_crs st_is_longlat st_as_sfc st_transform st_bbox st_shift_longitude st_geometry
#' @export
etopo_rast <- function(x, resolution = 60, keep_crs = TRUE, ...) {
  dir <- file.path(get_data_loc(), "etopo")
  if (resolution == 60) {
    f <- "ETOPO_2022_v1_60s_N90W180_bed.nc"
  } else if (resolution == 30) {
    f <- "ETOPO_2022_v1_30s_N90W180_bed.nc"
  } else {
    stop("`resolution` must be either 60 or 30 arc-secs!", call. = FALSE)
  }

  filename <- file.path(dir, f)
  if (!file.exists(filename)) {
    stop(
      "ETOPO data does not seem to be downloaded for this resolution. ",
      "See ?picMaps::set_data_storage() and ?picMaps::etopo_download().",
      call. = FALSE
    )
  }

  if (inherits(x, "bbox")) {
    x <- sf::st_as_sfc(x)
  }
  x_crs <- sf::st_crs(x)
  if (is.na(x_crs)) {
    stop("`x` must have a valid coordinate reference system.", call. = FALSE)
  }

  need_project <- isTRUE(keep_crs) && (x_crs != sf::st_crs(4326))
  geom_4326 <- sf::st_transform(sf::st_geometry(x), 4326)
  bb <- sf::st_bbox(geom_4326)

  # Rescue dateline-split [-180, 180] geometries before reducing to bbox
  if (bb[["xmin"]] <= -179.9 && bb[["xmax"]] >= 179.9) {
    geom_shifted <- suppressWarnings(sf::st_shift_longitude(geom_4326))
    bb_shifted <- sf::st_bbox(geom_shifted)
    if ((bb_shifted[["xmax"]] - bb_shifted[["xmin"]]) < (bb[["xmax"]] - bb[["xmin"]])) {
      bb <- bb_shifted
    }
  }

  pad <- if (need_project) 0.1 else 0
  ymin <- max(-90, bb[["ymin"]] - pad)
  ymax <- min(90, bb[["ymax"]] + pad)
  xmin <- bb[["xmin"]] - pad
  xmax <- bb[["xmax"]] + pad

  bathy <- terra::rast(filename)

  if ((xmax - xmin) >= 360) {
    out <- terra::crop(bathy, terra::ext(-180, 180, ymin, ymax))
  } else if (xmin < 180 && xmax > 180) {
    # Crosses antimeridian: crop west & east windows directly without rotating the full global grid
    r_west <- terra::crop(bathy, terra::ext(max(-180, xmin), 180, ymin, ymax))
    r_east <- terra::crop(bathy, terra::ext(-180, min(180, xmax - 360), ymin, ymax))
    r_east <- terra::shift(r_east, dx = 360)
    out <- terra::merge(r_west, r_east)
  } else if (xmin >= 180 || xmax > 180) {
    # [0, 360] region strictly east of the antimeridian (e.g., Hawaii in 0-360)
    out <- terra::crop(bathy, terra::ext(xmin - 360, xmax - 360, ymin, ymax))
    out <- terra::shift(out, dx = 360)
  } else {
    out <- terra::crop(bathy, terra::ext(max(-180, xmin), min(180, xmax), ymin, ymax))
  }

  if (need_project) {
    out <- terra::project(out, x_crs$wkt, ...)
    target_bb <- sf::st_bbox(x)
    out <- terra::crop(
      out,
      terra::ext(target_bb[["xmin"]], target_bb[["xmax"]], target_bb[["ymin"]], target_bb[["ymax"]])
    )
  }

  return(out)
}
