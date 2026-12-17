#' @title Coast polygons for Main Hawaiian Islands
#' @param keep See \code{\link[picMaps]{osm_coast}}.
#' @param union See \code{\link[picMaps]{osm_coast}}.
#' @param crs A coordinate reference system object; see \code{\link[sf]{st_transform}}.
#' Defaults to \code{EPSG:4326} with 0-360 longitude values.
#' @export
#' @importFrom sf st_bbox st_as_sfc st_as_sf st_transform st_crs st_shift_longitude
hawaii_coast <- function(keep = 0.5, union = TRUE, crs = 4326) {
  x <- sf::st_bbox(c(xmin = 198.5, xmax = 206, ymin = 18.5, ymax = 23), crs = 4326) |>
    sf::st_as_sfc() |>
    sf::st_as_sf()
  x <- sf::st_transform(x, crs = crs)
  y <- osm_coast(x, keep = keep, union = union)
  if (sf::st_crs(crs) == sf::st_crs(4326)) {
    y <- sf::st_shift_longitude(y)
  }
  sf::st_geometry(y) <- "geometry"
  return(y)
}

#' @title Coast polygons for the Mariana Islands
#' @param keep See \code{\link[picMaps]{osm_coast}}.
#' @param union See \code{\link[picMaps]{osm_coast}}.
#' @param crs A coordinate reference system object; see \code{\link[sf]{st_transform}}.
#' Defaults to \code{EPSG:4326} with 0-360 longitude values.
#' @export
#' @importFrom sf st_bbox st_as_sfc st_as_sf st_transform st_crs st_shift_longitude
mariana_coast <- function(keep = 0.5, union = TRUE, crs = 4326) {
  x <- sf::st_bbox(c(xmin = 144, xmax = 146.5, ymin = 13, ymax = 20.6), crs = 4326) |>
    sf::st_as_sfc() |>
    sf::st_as_sf()
  x <- sf::st_transform(x, crs = crs)
  y <- osm_coast(x, keep = keep, union = union)
  if (sf::st_crs(crs) == sf::st_crs(4326)) {
    y <- sf::st_shift_longitude(y)
  }
  sf::st_geometry(y) <- "geometry"
  return(y)
}
