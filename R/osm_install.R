#' @title Install OpenStreetMap Coastline Shapefile From Local Zip Archive
#' @description Builds the local OSM coastline \code{.gpkg} database from a manually downloaded
#' \code{land-polygons-complete-4326.zip} file.
#' @param zip_file Path to \code{land-polygons-complete-4326.zip}. If omitted in an interactive
#' session, a file browser opens so you can select it. See \code{\link{osm_download}} to download
#' and install automatically.
#' @param force Logical. If data has previously been installed, \code{TRUE} forces a rebuild.
#' @param clean_shp Logical. If \code{TRUE} (default), the unpacked shapefile directory is deleted
#' after building the \code{.gpkg} database.
#' @references Info: \url{https://osmdata.openstreetmap.de/data/land-polygons.html};
#' direct archive: \url{https://osmdata.openstreetmap.de/download/land-polygons-complete-4326.zip}
#' @author Devin S. Johnson and Josh M. London
#' @importFrom utils unzip
#' @importFrom sf st_read st_write st_geometry st_is_valid st_make_valid
#' @export
osm_install <- function(zip_file, force = FALSE, clean_shp = TRUE) {
  if (missing(zip_file)) {
    zip_file <- file.choose()
  }
  if (!file.exists(zip_file)) {
    stop("File does not exist: ", zip_file, call. = FALSE)
  }
  if (basename(zip_file) != "land-polygons-complete-4326.zip") {
    stop("This does not appear to be the expected archive: 'land-polygons-complete-4326.zip'.", call. = FALSE)
  }

  dir <- file.path(get_data_loc(), "osm_coast")
  gpkg_path <- file.path(dir, "osm_coast.gpkg")
  if (file.exists(gpkg_path) && !force) {
    stop("OSM data has already been installed. Use 'force = TRUE' to update.", call. = FALSE)
  }

  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  .build_osm_gpkg(
    zip_path = zip_file,
    dir = dir,
    gpkg_path = gpkg_path,
    clean_shp = clean_shp,
    remove_zip = FALSE
  )
}
