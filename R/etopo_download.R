#' @title Download ETOPO 2022 Bathymetry Data
#' @description Downloads NOAA ETOPO 2022 bed elevation/bathymetry NetCDF data for map making.
#' @param resolution Numeric resolution in arc-seconds (one of \code{30} or \code{60}). Defaults to \code{60}.
#' @param force Logical. If data has previously been downloaded, \code{TRUE} forces a fresh download.
#' @references \url{https://www.ncei.noaa.gov/products/etopo-global-relief-model}
#' @author Devin S. Johnson
#' @importFrom curl multi_download
#' @export
etopo_download <- function(resolution = 60, force = FALSE) {
  dir <- file.path(get_data_loc(), "etopo")
  if (resolution == 30) {
    f <- "ETOPO_2022_v1_30s_N90W180_bed.nc"
    etopo_url <- "https://www.ngdc.noaa.gov/thredds/fileServer/global/ETOPO2022/30s/30s_bed_elev_netcdf/ETOPO_2022_v1_30s_N90W180_bed.nc"
  } else if (resolution == 60) {
    f <- "ETOPO_2022_v1_60s_N90W180_bed.nc"
    etopo_url <- "https://www.ngdc.noaa.gov/thredds/fileServer/global/ETOPO2022/60s/60s_bed_elev_netcdf/ETOPO_2022_v1_60s_N90W180_bed.nc"
  } else {
    stop("`resolution` should be one of 30 or 60 arc-secs.", call. = FALSE)
  }

  dest <- file.path(dir, f)
  if (file.exists(dest) && !force) {
    stop("ETOPO data with specified resolution has already been downloaded. Use 'force = TRUE' to update.", call. = FALSE)
  }

  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (force && file.exists(dest)) {
    unlink(dest)
  }

  old_opts <- options(timeout = max(1000, getOption("timeout")))
  on.exit(options(old_opts), add = TRUE)

  message("\nThis download may take some time (resumes automatically if interrupted). Why not grab some coffee?\n")
  res <- curl::multi_download(
    urls = etopo_url,
    destfiles = dest,
    resume = TRUE,
    progress = TRUE
  )

  if (!isTRUE(res$success) || (!is.na(res$status_code) && res$status_code >= 400)) {
    if (!is.na(res$status_code) && res$status_code >= 400 && file.exists(dest)) {
      unlink(dest)
    }
    stop(
      "ETOPO download failed (HTTP ", res$status_code, "): ", res$error,
      call. = FALSE
    )
  }

  message("Download successful; access the relief data with `picMaps::etopo_rast()`.")
  invisible(dest)
}
