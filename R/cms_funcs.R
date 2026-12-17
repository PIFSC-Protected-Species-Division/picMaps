.cms_vars_2d <- c("zos", "mlotst", "bottomT", "siconc", "sithick", "usi", "vsi")
.cms_vars_3d <- c("thetao", "so", "uo", "vo")

.resolve_cms_layer <- function(layer) {
  if (identical(layer, "daily")) {
    "cmems_mod_glo_phy_my_0.083deg_P1D-m"
  } else if (identical(layer, "monthly")) {
    "cmems_mod_glo_phy_my_0.083deg_P1M-m"
  } else {
    stop("Unrecognized `layer` specification! Must be 'daily' or 'monthly'.", call. = FALSE)
  }
}

.prep_cms_region <- function(region) {
  if (is.na(sf::st_crs(region))) {
    stop("`region` must have a valid coordinate reference system (CRS).", call. = FALSE)
  }
  if (inherits(region, "bbox")) {
    region <- sf::st_as_sfc(region)
  }
  geom <- sf::st_transform(region, 4326)
  bb_raw <- sf::st_bbox(geom)

  # Rescue dateline-split [-180, 180] geometries before reducing to bbox
  if (bb_raw[["xmin"]] <= -179.9 && bb_raw[["xmax"]] >= 179.9) {
    geom_shifted <- suppressWarnings(sf::st_shift_longitude(geom))
    bb_shifted <- sf::st_bbox(geom_shifted)
    if ((bb_shifted[["xmax"]] - bb_shifted[["xmin"]]) < (bb_raw[["xmax"]] - bb_raw[["xmin"]])) {
      geom <- geom_shifted
      bb_raw <- bb_shifted
    }
  }

  use_360 <- any(bb_raw[c("xmin", "xmax")] > 180)
  box_sfc <- sf::st_as_sfc(bb_raw)
  overlap <- (bb_raw[["xmin"]] < 180 && bb_raw[["xmax"]] > 180) || st_overlap_dateline(box_sfc)

  list(box_sfc = box_sfc, bbox = bb_raw, use_360 = use_360, overlap_dateline = overlap)
}

.regularize_cms_stars <- function(cmsd, shift_lon = FALSE) {
  dims <- dim(cmsd)
  drop_z <- names(dims) %in% c("elevation", "depth") & dims == 1L
  if (any(drop_z)) {
    cmsd <- abind::adrop(cmsd, drop = which(drop_z))
  }

  lon_vals <- as.numeric(stars::st_get_dimension_values(cmsd, "longitude"))
  lat_vals <- as.numeric(stars::st_get_dimension_values(cmsd, "latitude"))
  lon_offset <- min(lon_vals) - 1/24 + if (shift_lon) 360 else 0

  attributes(cmsd)$dimensions$longitude$offset <- lon_offset
  attributes(cmsd)$dimensions$longitude$delta <- 1/12
  attributes(cmsd)$dimensions$longitude["values"] <- list(NULL)

  if (length(lat_vals) > 1L && lat_vals[2] < lat_vals[1]) {
    attributes(cmsd)$dimensions$latitude$offset <- max(lat_vals) + 1/24
    attributes(cmsd)$dimensions$latitude$delta <- -1/12
  } else {
    attributes(cmsd)$dimensions$latitude$offset <- min(lat_vals) - 1/24
    attributes(cmsd)$dimensions$latitude$delta <- 1/12
  }
  attributes(cmsd)$dimensions$latitude["values"] <- list(NULL)

  cmsd
}

.cms_stars_to_sds <- function(cmsd) {
  nms <- names(cmsd)
  dim_names <- names(dim(cmsd))
  time_vals <- if ("time" %in% dim_names) {
    stars::st_get_dimension_values(cmsd, "time")
  } else {
    NULL
  }
  z_name <- intersect(c("elevation", "depth"), dim_names)
  z_vals <- if (length(z_name) == 1L) {
    as.numeric(stars::st_get_dimension_values(cmsd, z_name))
  } else {
    NULL
  }

  d_orig <- attr(cmsd, "dimensions")
  crs_orig <- sf::st_crs(cmsd)

  rast_list <- lapply(nms, function(var) {
    sub_st <- cmsd[var]
    if (length(dim(sub_st)) == 4L) {
      # Collapse (depth, time) into a single 3rd "band" axis for terra:::from_stars()
      arr <- unclass(sub_st[[1]])
      attr(arr, "units") <- NULL
      sub_dnames <- names(dim(sub_st))
      if (length(z_name) == 1L && identical(sub_dnames[3:4], c("time", z_name))) {
        arr <- aperm(arr, c(1L, 2L, 4L, 3L))
      }
      d4 <- dim(arr)
      dim(arr) <- c(d4[1], d4[2], d4[3] * d4[4])
      arr_list <- list(arr)
      names(arr_list) <- var
      sub_st <- stars::st_as_stars(arr_list)
      new_dims <- attr(sub_st, "dimensions")
      new_dims[[1]] <- d_orig[[1]]
      new_dims[[2]] <- d_orig[[2]]
      names(new_dims) <- c(names(d_orig)[1:2], "band")
      attr(new_dims, "raster") <- attr(d_orig, "raster")
      attr(sub_st, "dimensions") <- new_dims
      sf::st_crs(sub_st) <- crs_orig
    } else if (length(dim(sub_st)) == 3L && !names(dim(sub_st))[3] %in% c("band", "time")) {
      new_dims <- attr(sub_st, "dimensions")
      names(new_dims)[3] <- "band"
      attr(sub_st, "dimensions") <- new_dims
    }

    r <- terra::rast(sub_st)
    if (!is.null(z_vals) && !is.null(time_vals)) {
      nz <- length(z_vals)
      nt <- length(time_vals)
      if (terra::nlyr(r) == nz * nt) {
        terra::time(r) <- rep(time_vals, each = nz)
        terra::depth(r) <- rep(z_vals, times = nt)
      }
    } else if (!is.null(time_vals) && terra::nlyr(r) == length(time_vals)) {
      terra::time(r) <- time_vals
    }
    r
  })
  names(rast_list) <- nms
  terra::sds(rast_list)
}

.download_cms_phys <- function(
    region,
    vars,
    layer,
    timerange,
    verticalrange = NULL,
    return_type = c("raster", "stars"),
    progress = FALSE,
    asset = "ARCO",
    username = NULL,
    password = NULL
) {
  return_type <- match.arg(return_type)
  if (is.null(username)) username <- CopernicusMarine::cms_get_username()
  if (is.null(password)) password <- CopernicusMarine::cms_get_password()

  if (length(timerange) == 1L) timerange <- rep(timerange, 2L)
  timerange <- strftime(timerange, "%Y-%m-%dT%H:%M:%S", tz = "UTC")

  if (!is.null(verticalrange) && length(verticalrange) == 1L) {
    verticalrange <- rep(verticalrange, 2L)
  }

  cms_layer <- .resolve_cms_layer(layer)
  reg <- .prep_cms_region(region)

  dl_subset <- function(bb_sub) {
    args <- list(
      product   = "GLOBAL_MULTIYEAR_PHY_001_030",
      layer     = cms_layer,
      variable  = vars,
      region    = bb_sub,
      timerange = timerange,
      asset     = asset,
      progress  = progress,
      username  = username,
      password  = password
    )
    if (!is.null(verticalrange)) {
      args$verticalrange <- verticalrange
    }
    do.call(CopernicusMarine::cms_download_subset, args)
  }

  if (reg$overlap_dateline) {
    region_360 <- suppressWarnings(sf::st_shift_longitude(reg$box_sfc))
    bb_e <- bb_w <- sf::st_bbox(region_360)
    bb_e["xmax"] <- 180 - 1/12
    bb_e["xmin"] <- min(bb_e[["xmin"]], 180 - 1/12)
    bb_w["xmin"] <- -180
    bb_w["xmax"] <- max(bb_w[["xmax"]] - 360, -180)

    message("Downloading CMS data west of dateline...")
    raw_e <- dl_subset(bb_e)
    lon_e <- as.numeric(stars::st_get_dimension_values(raw_e, "longitude"))
    cmsd_e <- .regularize_cms_stars(raw_e, shift_lon = FALSE)

    message("Downloading CMS data east of dateline...")
    raw_w <- dl_subset(bb_w)
    lon_w <- as.numeric(stars::st_get_dimension_values(raw_w, "longitude"))
    cmsd_w <- .regularize_cms_stars(raw_w, shift_lon = TRUE)

    if (return_type == "stars" && abs((min(lon_w) + 360) - max(lon_e) - 1/12) < 1e-4) {
      nms <- names(cmsd_e)
      merged_vars <- lapply(nms, function(var) c(cmsd_e[var], cmsd_w[var], along = 1L))
      out <- do.call(c, merged_vars)
      names(out) <- nms
      attributes(out)$dimensions$longitude$offset <- attributes(cmsd_e)$dimensions$longitude$offset
      attributes(out)$dimensions$longitude$delta <- 1/12
      attributes(out)$dimensions$longitude["values"] <- list(NULL)
      return(out)
    }

    r_cmsd_e <- .cms_stars_to_sds(cmsd_e)
    r_cmsd_w <- .cms_stars_to_sds(cmsd_w)
    nms <- names(r_cmsd_e)
    merged_rasts <- lapply(nms, function(var) {
      m <- terra::merge(r_cmsd_e[[var]], r_cmsd_w[[var]])
      t_vals <- terra::time(r_cmsd_e[[var]])
      if (!is.null(t_vals) && length(t_vals) == terra::nlyr(m) && !all(is.na(t_vals))) {
        terra::time(m) <- t_vals
      }
      d_vals <- terra::depth(r_cmsd_e[[var]])
      if (!is.null(d_vals) && length(d_vals) == terra::nlyr(m)) {
        terra::depth(m) <- d_vals
      }
      m
    })
    names(merged_rasts) <- nms
    r_sds <- terra::sds(merged_rasts)

    if (return_type == "stars") {
      st_list <- lapply(nms, function(var) stars::st_as_stars(r_sds[[var]]))
      out <- do.call(c, st_list)
      names(out) <- nms
      return(out)
    }
    return(r_sds)
  } else {
    bb <- reg$bbox
    if (bb[["xmin"]] > 180) bb["xmin"] <- bb[["xmin"]] - 360
    if (bb[["xmax"]] > 180) bb["xmax"] <- bb[["xmax"]] - 360

    message("Downloading CMS data...")
    cmsd <- .regularize_cms_stars(dl_subset(bb), shift_lon = reg$use_360)
    if (return_type == "stars") {
      return(cmsd)
    }
    return(.cms_stars_to_sds(cmsd))
  }
}


#' @title Download Copernicus Marine Service physical oceanography data (surface values)
#' @param region An `sf`, `sfc`, or `bbox` object. The bounding box will be used as the bounds
#' for CMS data subsetting and download.
#' @param variable Variables from the `GLOBAL_MULTIYEAR_PHY_001_030` product for download.
#' @param layer One of `"daily"` or `"monthly"` for either temporal resolution.
#' @param timerange A 2-element vector of start and end dates (`POSIXt`, `Date`, or ISO strings).
#' @param return_type One of `"raster"` (a `terra::SpatRasterDataset`, default) or `"stars"`.
#' @param progress Output progress of download.
#' @param asset See `?CopernicusMarine::cms_download_subset`.
#' @param username Copernicus Marine Service account username;
#' see `?CopernicusMarine::cms_download_subset` and `?CopernicusMarine::cms_get_username`.
#' @param password Copernicus Marine Service password;
#' see `?CopernicusMarine::cms_download_subset` and `?CopernicusMarine::cms_get_password`.
#' @import CopernicusMarine stars sf
#' @rawNamespace import(terra, except = c(intersect, union, tail))
#' @importFrom abind adrop
#' @author Devin S. Johnson
#' @export
fetch_cms_phys_surface <- function(
    region,
    variable,
    layer,
    timerange,
    return_type = c("raster", "stars"),
    progress = FALSE,
    asset = "ARCO",
    username = NULL,
    password = NULL
) {
  return_type <- match.arg(return_type)
  if (is.null(username)) username <- CopernicusMarine::cms_get_username()
  if (is.null(password)) password <- CopernicusMarine::cms_get_password()

  unknown_vars <- setdiff(variable, c(.cms_vars_2d, .cms_vars_3d))
  if (length(unknown_vars) > 0L) {
    warning("Ignoring unrecognized CMS variable(s): ", paste(unknown_vars, collapse = ", "), call. = FALSE)
  }

  vars_2d <- variable[variable %in% .cms_vars_2d]
  vars_3d <- variable[variable %in% .cms_vars_3d]

  cms_data_2d <- if (length(vars_2d) > 0L) {
    message("Downloading 2D CMS variables...")
    fetch_cms_phys_2d(
      region      = region,
      variable    = vars_2d,
      layer       = layer,
      timerange   = timerange,
      return_type = return_type,
      progress    = progress,
      asset       = asset,
      username    = username,
      password    = password
    )
  } else {
    NULL
  }

  cms_data_3d <- if (length(vars_3d) > 0L) {
    message("Downloading 3D CMS variables...")
    fetch_cms_phys_3d(
      region        = region,
      variable      = vars_3d,
      layer         = layer,
      timerange     = timerange,
      verticalrange = 0,
      return_type   = return_type,
      progress      = progress,
      asset         = asset,
      username      = username,
      password      = password
    )
  } else {
    NULL
  }

  if (is.null(cms_data_2d)) return(cms_data_3d)
  if (is.null(cms_data_3d)) return(cms_data_2d)

  if (return_type == "stars" && identical(dim(cms_data_2d), dim(cms_data_3d))) {
    stars::st_dimensions(cms_data_3d) <- stars::st_dimensions(cms_data_2d)
  }
  c(cms_data_2d, cms_data_3d)
}


#' @title Download Copernicus Marine Service physical oceanography data (3d variables)
#' @param region An `sf`, `sfc`, or `bbox` object. The bounding box will be used as the bounds
#' for CMS data subsetting and download.
#' @param variable Variables from the `GLOBAL_MULTIYEAR_PHY_001_030` product for download. Must be
#' any subset of `c("thetao", "so", "uo", "vo")`; any other variables will be ignored.
#' @param layer One of `"daily"` or `"monthly"` for either temporal resolution.
#' @param timerange A 2-element vector of start and end dates (`POSIXt`, `Date`, or ISO strings).
#' @param verticalrange Range of depth values to download, e.g., `c(0, -100)` will download
#' all CMS depth layers between 0 and 100 m. Default is `0` for the surface layer.
#' @param return_type One of `"raster"` (a `terra::SpatRasterDataset`, default) or `"stars"`.
#' @param progress Output progress of download.
#' @param asset See `?CopernicusMarine::cms_download_subset`.
#' @param username Copernicus Marine Service account username;
#' see `?CopernicusMarine::cms_download_subset` and `?CopernicusMarine::cms_get_username`.
#' @param password Copernicus Marine Service password;
#' see `?CopernicusMarine::cms_download_subset` and `?CopernicusMarine::cms_get_password`.
#' @import CopernicusMarine stars sf
#' @rawNamespace import(terra, except = c(intersect, union, tail))
#' @importFrom abind adrop
#' @author Devin S. Johnson
#' @export
fetch_cms_phys_3d <- function(
    region,
    variable,
    layer,
    timerange,
    verticalrange = 0,
    return_type = c("raster", "stars"),
    progress = FALSE,
    asset = "ARCO",
    username = NULL,
    password = NULL
) {
  return_type <- match.arg(return_type)
  vars <- variable[variable %in% .cms_vars_3d]
  if (length(vars) == 0L) {
    message("There are no 3d variables to download...")
    return(NULL)
  }

  .download_cms_phys(
    region        = region,
    vars          = vars,
    layer         = layer,
    timerange     = timerange,
    verticalrange = verticalrange,
    return_type   = return_type,
    progress      = progress,
    asset         = asset,
    username      = username,
    password      = password
  )
}


#' @title Download Copernicus Marine Service physical oceanography data (2d variables)
#' @param region An `sf`, `sfc`, or `bbox` object. The bounding box will be used as the bounds
#' for CMS data subsetting and download.
#' @param variable Variables from the `GLOBAL_MULTIYEAR_PHY_001_030` product for download. Must be
#' any subset of `c("zos", "mlotst", "bottomT", "siconc", "sithick", "usi", "vsi")`;
#' any other variables will be ignored.
#' @param layer One of `"daily"` or `"monthly"` for either temporal resolution.
#' @param timerange A 2-element vector of start and end dates (`POSIXt`, `Date`, or ISO strings).
#' @param return_type One of `"raster"` (a `terra::SpatRasterDataset`, default) or `"stars"`.
#' @param progress Output progress of download.
#' @param asset See `?CopernicusMarine::cms_download_subset`.
#' @param username Copernicus Marine Service account username;
#' see `?CopernicusMarine::cms_download_subset` and `?CopernicusMarine::cms_get_username`.
#' @param password Copernicus Marine Service password;
#' see `?CopernicusMarine::cms_download_subset` and `?CopernicusMarine::cms_get_password`.
#' @import CopernicusMarine stars sf
#' @rawNamespace import(terra, except = c(intersect, union, tail))
#' @importFrom abind adrop
#' @author Devin S. Johnson
#' @export
fetch_cms_phys_2d <- function(
    region,
    variable,
    layer,
    timerange,
    return_type = c("raster", "stars"),
    progress = FALSE,
    asset = "ARCO",
    username = NULL,
    password = NULL
) {
  return_type <- match.arg(return_type)
  vars <- variable[variable %in% .cms_vars_2d]
  if (length(vars) == 0L) {
    message("There are no 2d variables to download...")
    return(NULL)
  }

  .download_cms_phys(
    region        = region,
    vars          = vars,
    layer         = layer,
    timerange     = timerange,
    verticalrange = NULL,
    return_type   = return_type,
    progress      = progress,
    asset         = asset,
    username      = username,
    password      = password
  )
}
