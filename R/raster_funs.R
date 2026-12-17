#' @title Z-transform a raster
#' @param r A \code{SpatRaster} object from the \code{terra} package.
#' @importFrom terra global
#' @export
raster_z <- function(r) {
  m <- terra::global(r, "mean", na.rm = TRUE)[, 1]
  s <- terra::global(r, "sd", na.rm = TRUE)[, 1]
  (r - m) / s
}


#' @title Bhattacharyya overlap coefficient or distance for 2 raster probability densities
#' @param r \code{SpatRaster} object containing non-negative values.
#' @param s \code{SpatRaster} object containing non-negative values on the same grid as \code{r}.
#' @param type Either \code{"coefficient"} (default; Bhattacharyya coefficient \eqn{BC \in [0, 1]},
#' where 1 indicates identical normalized distributions) or \code{"distance"}
#' (Bhattacharyya distance \eqn{D_B = -\ln(BC) \in [0, \infty)}, where 0 indicates identical distributions).
#' @details
#' Both rasters are first normalized so each layer sums to 1 across non-\code{NA} cells.
#' @importFrom terra global compareGeom
#' @export
bc_raster <- function(r, s, type = c("coefficient", "distance")) {
  type <- match.arg(type)
  terra::compareGeom(r, s, stopOnError = TRUE)

  r_min <- terra::global(r, "min", na.rm = TRUE)[, 1]
  s_min <- terra::global(s, "min", na.rm = TRUE)[, 1]
  if (any(r_min < 0, na.rm = TRUE) || any(s_min < 0, na.rm = TRUE)) {
    stop("`r` and `s` must contain non-negative values.", call. = FALSE)
  }

  r_norm <- r / terra::global(r, "sum", na.rm = TRUE)[, 1]
  s_norm <- s / terra::global(s, "sum", na.rm = TRUE)[, 1]
  bc <- terra::global(sqrt(r_norm * s_norm), "sum", na.rm = TRUE)[, 1]

  if (type == "distance") -log(bc) else bc
}


#' @title Find gradient field of an elevation or bathymetry raster
#' @param r Single-layer \code{SpatRaster} object.
#' @param scale Logical. If \code{TRUE} (default), returns cell-step elevation differences
#' (\eqn{\Delta_x z = h_x \partial z / \partial x}, \eqn{\Delta_y z = h_y \partial z / \partial y}).
#' If \code{FALSE}, divides by coordinate resolution \code{terra::res(r)} to return partial derivatives
#' (\eqn{\partial z / \partial x}, \eqn{\partial z / \partial y}) in units of value per coordinate unit.
#' @details
#' Uses Horn's (1981) 3x3 weighted central finite-difference kernel, with \code{dx} positive eastward
#' and \code{dy} positive northward (upslope \eqn{+\nabla z}).
#' @importFrom terra focal res nlyr
#' @export
get_grad <- function(r, scale = TRUE) {
  if (terra::nlyr(r) != 1L) {
    stop("`get_grad()` expects a single-layer SpatRaster.", call. = FALSE)
  }
  h <- terra::res(r)
  kx <- matrix(c(-1, 0, 1, -2, 0, 2, -1, 0, 1) / 8, nrow = 3, byrow = TRUE)
  ky <- matrix(c(1, 2, 1, 0, 0, 0, -1, -2, -1) / 8, nrow = 3, byrow = TRUE)

  dx <- terra::focal(r, w = kx, fun = "sum", na.rm = FALSE)
  dy <- terra::focal(r, w = ky, fun = "sum", na.rm = FALSE)

  if (!scale) {
    dx <- dx / h[1]
    dy <- dy / h[2]
  }

  out <- c(dx, dy)
  names(out) <- c("dx", "dy")
  return(out)
}


fill_in <- function(r) {
  n_total <- terra::ncell(r)
  na_prev <- terra::global(r, "isNA")[1, 1]
  if (na_prev == 0) return(r)
  if (na_prev >= n_total) {
    warning("Raster layer contains only NA values and cannot be filled.", call. = FALSE)
    return(r)
  }

  while (na_prev > 0) {
    r <- terra::focal(r, w = 3, fun = "mean", na.policy = "only", na.rm = TRUE)
    na_curr <- terra::global(r, "isNA")[1, 1]
    if (na_curr >= na_prev) break
    na_prev <- na_curr
  }
  return(r)
}


#' @title Fill raster holes and NAs with local interpolation
#' @param r \code{SpatRaster} object.
#' @details
#' Iteratively applies a 3x3 focal mean to infill \code{NA} cells until all reachable holes are filled.
#' @importFrom terra focal global ncell nlyr rast time depth
#' @export
raster_fill <- function(r) {
  nms <- names(r)
  t_vals <- terra::time(r)
  d_vals <- terra::depth(r)

  layers <- lapply(seq_len(terra::nlyr(r)), function(i) fill_in(r[[i]]))
  out <- terra::rast(layers)
  names(out) <- nms

  if (!is.null(t_vals) && length(t_vals) == terra::nlyr(out) && !all(is.na(t_vals))) {
    terra::time(out) <- t_vals
  }
  if (!is.null(d_vals) && length(d_vals) == terra::nlyr(out)) {
    terra::depth(out) <- d_vals
  }
  return(out)
}
