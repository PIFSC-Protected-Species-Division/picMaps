# Per-test isolated config + data storage directory
local_test_storage <- function(.env = parent.frame()) {
  cfg_dir <- withr::local_tempdir("picmaps_cfg_", .local_envir = .env)
  data_dir <- withr::local_tempdir("picmaps_data_", .local_envir = .env)
  withr::local_envvar(c(R_USER_CONFIG_DIR = cfg_dir), .local_envir = .env)
  set_data_storage(data_dir)
}

# Build a counter-clockwise multi-vertex island polygon in EPSG:4326
make_island_poly <- function(lon0, lat0, rx = 0.4, ry = 0.4, n = 64L) {
  theta <- seq(0, 2 * pi, length.out = n + 1L)
  theta[n + 1L] <- theta[1L]
  coords <- cbind(lon0 + rx * cos(theta), lat0 + ry * sin(theta))
  sf::st_polygon(list(coords))
}

# Synthetic global [-180, 180] ETOPO file where depth varies smoothly with 0-360 longitude
write_mock_etopo <- function(storage_dir, resolution = 60, res_deg = 1) {
  etopo_dir <- file.path(storage_dir, "etopo")
  dir.create(etopo_dir, recursive = TRUE, showWarnings = FALSE)
  fname <- paste0("ETOPO_2022_v1_", resolution, "s_N90W180_bed.nc")
  dest <- file.path(etopo_dir, fname)

  r <- terra::rast(
    xmin = -180, xmax = 180, ymin = -90, ymax = 90,
    resolution = res_deg, crs = "EPSG:4326"
  )
  xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  lon360 <- xy[, 1] %% 360
  terra::values(r) <- -4000 + lon360 + 0.1 * xy[, 2]

  tryCatch(
    suppressWarnings(terra::writeRaster(r, dest, filetype = "netCDF", overwrite = TRUE)),
    error = function(e) {
      tryCatch(
        suppressWarnings(terra::writeCDF(r, dest, overwrite = TRUE)),
        error = function(e2) {
          terra::writeRaster(r, dest, filetype = "GTiff", overwrite = TRUE)
        }
      )
    }
  )
  dest
}

# Synthetic OSM coastline .gpkg with islands in MHI, Marianas, and across the antimeridian
write_mock_osm_gpkg <- function(storage_dir) {
  osm_dir <- file.path(storage_dir, "osm_coast")
  dir.create(osm_dir, recursive = TRUE, showWarnings = FALSE)
  gpkg_path <- file.path(osm_dir, "osm_coast.gpkg")

  polys <- sf::st_sfc(
    make_island_poly(-157.8, 21.4, rx = 0.35, ry = 0.25), # O'ahu
    make_island_poly(-155.5, 19.6, rx = 0.55, ry = 0.55), # Hawai'i Island
    make_island_poly(145.7, 15.2, rx = 0.25, ry = 0.25),  # Saipan
    make_island_poly(179.0, -17.0, rx = 0.40, ry = 0.40), # West of dateline
    make_island_poly(-179.0, -17.0, rx = 0.40, ry = 0.40), # East of dateline
    crs = 4326,
    check_ring_dir = TRUE
  )

  sf::st_write(
    polys,
    dsn = gpkg_path,
    layer = "osm_coast",
    driver = "GPKG",
    delete_dsn = TRUE,
    quiet = TRUE
  )
  gpkg_path
}

# Synthetic land-polygons-complete-4326.zip containing one valid and one self-intersecting polygon
write_mock_osm_zip <- function(dest_dir, zip_name = "land-polygons-complete-4326.zip") {
  zip_cmd <- Sys.getenv("R_ZIPCMD", "zip")
  if (!nzchar(Sys.which(zip_cmd))) {
    testthat::skip("System `zip` utility not available on PATH.")
  }

  scratch <- tempfile("osm_zip_build_")
  shp_dir <- file.path(scratch, "land-polygons-complete-4326")
  dir.create(shp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)

  valid_isle <- make_island_poly(-157.8, 21.4, rx = 0.3, ry = 0.2)
  bowtie <- sf::st_polygon(list(rbind(
    c(-156.0, 20.0),
    c(-155.0, 21.0),
    c(-155.0, 20.0),
    c(-156.0, 21.0),
    c(-156.0, 20.0)
  )))

  sfc <- sf::st_sfc(valid_isle, bowtie, crs = 4326)
  sf_obj <- sf::st_sf(fid = 1:2, geometry = sfc)
  suppressWarnings(sf::st_write(sf_obj, file.path(shp_dir, "land_polygons.shp"), quiet = TRUE))
  writeLines("Mock OSM land polygons README", file.path(shp_dir, "README.txt"))

  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  zip_path <- file.path(normalizePath(dest_dir, winslash = "/"), zip_name)

  withr::with_dir(scratch, {
    status <- utils::zip(zipfile = zip_path, files = "land-polygons-complete-4326", flags = "-rq9X")
    if (!identical(status, 0L)) {
      testthat::skip("`utils::zip()` could not create test archive on this system.")
    }
  })
  zip_path
}

# Mock replacement generator for CopernicusMarine::cms_download_subset()
make_mock_cms_subset <- function(call_log = NULL) {
  function(product, layer, variable, region, timerange,
           verticalrange = NULL, asset = "ARCO", progress = FALSE,
           username = NULL, password = NULL, ...) {
    if (is.environment(call_log)) {
      call_log$calls <- c(call_log$calls, list(list(
        product = product,
        layer = layer,
        variable = variable,
        region = region,
        timerange = timerange,
        verticalrange = verticalrange
      )))
    }

    all_lon <- seq(-180, 180 - 1/12, by = 1/12)
    all_lat <- seq(-80, 90 - 1/12, by = 1/12)
    lon_sub <- all_lon[all_lon >= (region[["xmin"]] - 1/24) & all_lon <= (region[["xmax"]] + 1/24)]
    lat_sub <- all_lat[all_lat >= (region[["ymin"]] - 1/24) & all_lat <= (region[["ymax"]] + 1/24)]

    t_bounds <- as.POSIXct(timerange, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
    by_step <- if (grepl("P1M", layer, fixed = TRUE)) "1 month" else "1 day"
    time_seq <- seq(from = t_bounds[1], to = t_bounds[2], by = by_step)

    nx <- length(lon_sub)
    ny <- length(lat_sub)
    nt <- length(time_seq)
    lon360 <- lon_sub %% 360

    if (is.null(verticalrange)) {
      dn <- list(longitude = NULL, latitude = NULL, time = NULL)
      var_list <- lapply(seq_along(variable), function(vi) {
        arr <- array(0, dim = c(nx, ny, nt), dimnames = dn)
        for (ti in seq_len(nt)) {
          arr[, , ti] <- outer(lon360, lat_sub * 0.01, `+`) + vi * 10 + ti
        }
        arr
      })
      names(var_list) <- variable
      dims_obj <- stars::st_dimensions(
        longitude = lon_sub,
        latitude = lat_sub,
        time = time_seq,
        .raster = c("longitude", "latitude")
      )
      st <- stars::st_as_stars(var_list, dimensions = dims_obj)
    } else {
      cms_depths <- c(-0.5, -5, -10, -25, -50, -100)
      vmin <- min(verticalrange)
      vmax <- max(verticalrange)
      depth_sub <- cms_depths[cms_depths >= vmin & cms_depths <= vmax]
      if (length(depth_sub) == 0L) {
        depth_sub <- cms_depths[which.min(abs(cms_depths - mean(verticalrange)))]
      }
      nz <- length(depth_sub)
      dn <- list(longitude = NULL, latitude = NULL, elevation = NULL, time = NULL)

      var_list <- lapply(seq_along(variable), function(vi) {
        arr <- array(0, dim = c(nx, ny, nz, nt), dimnames = dn)
        for (ti in seq_len(nt)) {
          for (zi in seq_len(nz)) {
            arr[, , zi, ti] <- outer(lon360, lat_sub * 0.01, `+`) + vi * 10 + zi * 0.1 + ti
          }
        }
        arr
      })
      names(var_list) <- variable
      dims_obj <- stars::st_dimensions(
        longitude = lon_sub,
        latitude = lat_sub,
        elevation = depth_sub,
        time = time_seq,
        .raster = c("longitude", "latitude")
      )
      st <- stars::st_as_stars(var_list, dimensions = dims_obj)
      attr(st, "dimensions")$elevation$offset <- NA_real_
      attr(st, "dimensions")$elevation$delta <- NA_real_
      attr(st, "dimensions")$elevation$values <- depth_sub
    }

    sf::st_crs(st) <- 4326
    attr(st, "dimensions")$longitude$offset <- NA_real_
    attr(st, "dimensions")$longitude$delta <- NA_real_
    attr(st, "dimensions")$longitude$values <- lon_sub
    attr(st, "dimensions")$latitude$offset <- NA_real_
    attr(st, "dimensions")$latitude$delta <- NA_real_
    attr(st, "dimensions")$latitude$values <- lat_sub
    attr(st, "dimensions")$time$offset <- NA_real_
    attr(st, "dimensions")$time$delta <- NA_real_
    attr(st, "dimensions")$time$values <- time_seq

    st
  }
}
