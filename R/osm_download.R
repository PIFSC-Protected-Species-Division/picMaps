.extract_valid_polys <- function(g_sfc) {
  crs_g <- sf::st_crs(g_sfc)
  out_list <- lapply(seq_along(g_sfc), function(k) {
    gk <- g_sfc[k]
    if (sf::st_is_empty(gk)) return(NULL)
    if (any(sf::st_is(gk, "GEOMETRYCOLLECTION"))) {
      gk <- suppressWarnings(sf::st_collection_extract(gk, "POLYGON"))
    }
    gk <- gk[sf::st_is(gk, c("POLYGON", "MULTIPOLYGON")) & !sf::st_is_empty(gk)]
    if (length(gk) == 0L) return(NULL)
    if (length(gk) > 1L) gk <- sf::st_union(gk)
    gk[[1]]
  })
  out_list <- Filter(Negate(is.null), out_list)
  sf::st_sfc(out_list, crs = crs_g)
}

.repair_osm_geoms <- function(geom) {
  old_s2 <- sf::sf_use_s2()
  on.exit(suppressMessages(sf::sf_use_s2(old_s2)), add = TRUE)

  suppressMessages(sf::sf_use_s2(FALSE))
  chk_planar <- sf::st_is_valid(geom)
  ind_p <- which(!chk_planar | is.na(chk_planar))

  ind_s2 <- integer(0)
  if (isTRUE(old_s2)) {
    suppressMessages(sf::sf_use_s2(TRUE))
    chk_s2 <- sf::st_is_valid(geom)
    ind_s2 <- which(!chk_s2 | is.na(chk_s2))
  }

  ind <- sort(unique(c(ind_p, ind_s2)))
  if (length(ind) > 0L) {
    message("Repairing ", length(ind), " invalid polygon(s) ...")
    # Repair self-intersections & enforce CCW ring orientation in planar GEOS first
    suppressMessages(sf::sf_use_s2(FALSE))
    rep_g <- .extract_valid_polys(sf::st_make_valid(geom[ind]))

    # Verify spherical validity if S2 is active
    if (isTRUE(old_s2) && length(rep_g) > 0L) {
      suppressMessages(sf::sf_use_s2(TRUE))
      chk_rep <- sf::st_is_valid(rep_g)
      bad_s2 <- which(!chk_rep | is.na(chk_rep))
      if (length(bad_s2) > 0L) {
        rep_s2 <- .extract_valid_polys(sf::st_make_valid(rep_g[bad_s2]))
        rep_g <- c(rep_g[-bad_s2], rep_s2)
      }
    }

    geom <- c(geom[-ind], rep_g)
  }

  if (inherits(geom, "sfc_GEOMETRY")) {
    geom <- sf::st_cast(geom, "MULTIPOLYGON")
  }
  geom
}

# Internal helper shared by osm_download() and osm_install()
.build_osm_gpkg <- function(zip_path, dir, gpkg_path, clean_shp = TRUE, remove_zip = FALSE) {
  message("Unpacking polygons ...")
  utils::unzip(zip_path, exdir = dir)
  if (remove_zip && file.exists(zip_path)) {
    unlink(zip_path)
  }

  shp_dir <- file.path(dir, "land-polygons-complete-4326")
  if (clean_shp) {
    on.exit(unlink(shp_dir, recursive = TRUE), add = TRUE)
  }

  land_path <- file.path(shp_dir, "land_polygons.shp")
  if (!file.exists(land_path)) {
    stop("Expected shapefile not found inside archive: ", land_path, call. = FALSE)
  }

  message("Checking polygons for validity ...")
  geom <- sf::st_geometry(sf::st_read(land_path, quiet = TRUE))
  geom <- .repair_osm_geoms(geom)

  message("Saving coast data to .gpkg database ...")
  sf::st_write(
    geom,
    dsn = gpkg_path,
    layer = "osm_coast",
    driver = "GPKG",
    delete_dsn = TRUE,
    quiet = TRUE
  )

  readme_src <- file.path(shp_dir, "README.txt")
  readme_dst <- file.path(dir, "README.txt")
  if (file.exists(readme_src)) {
    file.copy(from = readme_src, to = readme_dst, overwrite = TRUE)
    unlink(readme_src)
    message(paste(readLines(readme_dst, warn = FALSE), collapse = "\n"))
  }

  invisible(gpkg_path)
}


#' @title Download OpenStreetMap Coastline Shapefile
#' @description Downloads OSM land polygons for plotting telemetry data and use distributions.
#' @param force Logical. If data has previously been downloaded, \code{TRUE} forces a fresh
#' download and rebuild of the OSM database.
#' @param clean_shp Logical. If \code{TRUE} (default), the unpacked shapefile directory is deleted
#' after building the \code{.gpkg} database.
#' @references \url{https://osmdata.openstreetmap.de/data/land-polygons.html}
#' @author Devin S. Johnson and Josh M. London
#' @importFrom curl multi_download
#' @importFrom utils unzip
#' @importFrom sf st_read st_write st_geometry st_is_valid st_make_valid
#' @export
osm_download <- function(force = FALSE, clean_shp = TRUE) {
  data_loc <- get_data_loc()
  dir <- file.path(data_loc, "osm_coast")
  gpkg_path <- file.path(dir, "osm_coast.gpkg")
  zip_name <- "land-polygons-complete-4326.zip"
  zip_dest <- file.path(dir, zip_name)
  external_zip <- file.path(data_loc, zip_name)

  if (file.exists(gpkg_path) && !force) {
    stop("OSM data has already been downloaded. Use 'force = TRUE' to update.", call. = FALSE)
  }

  use_zip <- file.exists(external_zip)
  if (interactive() && !identical(Sys.getenv("TESTTHAT"), "true")) {
    prompt_msg <- if (use_zip) {
      paste0(
        "'", zip_name, "' file detected. This file will be used.\n",
        "If this is not desired, please delete or move it to another directory.\n",
        "Continue? [y/n]: "
      )
    } else {
      "This function will download a considerable amount of coastline data (~925 MB).\nAre you sure you want to proceed? [y/n]: "
    }
    inp <- readline(prompt = prompt_msg)
    if (tolower(trimws(inp)) %in% c("n", "no")) {
      stop("OSM download canceled.", call. = FALSE)
    }
  }

  dir.create(dir, recursive = TRUE, showWarnings = FALSE)

  if (use_zip) {
    moved <- suppressWarnings(file.rename(from = external_zip, to = zip_dest))
    if (!moved) {
      cp <- file.copy(from = external_zip, to = zip_dest, overwrite = TRUE)
      if (cp) file.remove(external_zip)
    }
  } else {
    if (force && file.exists(zip_dest)) {
      unlink(zip_dest)
    }
    message("Downloading land polygons (resumes automatically if interrupted) ...")
    url <- "https://osmdata.openstreetmap.de/download/land-polygons-complete-4326.zip"
    res <- curl::multi_download(
      urls = url,
      destfiles = zip_dest,
      resume = TRUE,
      progress = TRUE
    )
    if (!isTRUE(res$success) || (!is.na(res$status_code) && res$status_code >= 400)) {
      stop(
        "Download failed (HTTP ", res$status_code, "): ", res$error,
        "\nRe-run `osm_download()` to resume from the partial download.",
        call. = FALSE
      )
    }
  }

  .build_osm_gpkg(
    zip_path = zip_dest,
    dir = dir,
    gpkg_path = gpkg_path,
    clean_shp = clean_shp,
    remove_zip = TRUE
  )
}
