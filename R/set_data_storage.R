#' @title Set Data Storage Directory
#' @param path A directory path specifying where spatial data will be stored for the package.
#' @description
#' The directory specified by \code{path} will be used to store downloaded spatial data.
#' The configuration is saved in your user-level R config directory
#' (\code{tools::R_user_dir("picMaps", "config")}), so both your downloaded data and
#' storage path setting persist across package updates.
#' @importFrom tools R_user_dir
#' @export
set_data_storage <- function(path = "~/.picmaps_data") {
  path <- path.expand(path)
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
  }
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  cfg_dir <- tools::R_user_dir("picMaps", which = "config")
  if (!dir.exists(cfg_dir)) {
    dir.create(cfg_dir, recursive = TRUE, showWarnings = FALSE)
  }
  saveRDS(path, file.path(cfg_dir, "data_loc.rds"))
  invisible(path)
}


#' @title Show picMaps Data Storage Directory
#' @description
#' This function provides the location where `picMaps` is storing and retrieving spatial data.
#' @importFrom tools R_user_dir
#' @export
get_data_loc <- function() {
  cfg_file <- file.path(tools::R_user_dir("picMaps", which = "config"), "data_loc.rds")
  if (!file.exists(cfg_file)) {
    # Fallback to legacy package-directory location if present
    legacy <- system.file("data_loc.rds", package = "picMaps")
    if (!nzchar(legacy)) {
      legacy <- file.path(system.file(package = "picMaps"), "inst", "data_loc.rds")
    }
    if (nzchar(legacy) && file.exists(legacy)) {
      return(normalizePath(path.expand(readRDS(legacy)), winslash = "/", mustWork = FALSE))
    }
    stop("The data storage location needs to be specified! See ?set_data_storage()", call. = FALSE)
  }
  normalizePath(path.expand(readRDS(cfg_file)), winslash = "/", mustWork = FALSE)
}
