test_that("raster_z standardizes each layer independently", {
  r1 <- terra::rast(nrows = 10, ncols = 10, vals = as.numeric(1:100))
  v2 <- 500 + 25 * as.numeric(1:100)
  v2[c(5, 25, 75)] <- NA
  r2 <- terra::rast(nrows = 10, ncols = 10, vals = v2)
  s <- c(r1, r2)
  names(s) <- c("lyr1", "lyr2")

  z <- raster_z(s)
  means <- terra::global(z, "mean", na.rm = TRUE)[, 1]
  sds <- terra::global(z, "sd", na.rm = TRUE)[, 1]

  expect_equal(unname(means), c(0, 0), tolerance = 1e-10)
  expect_equal(unname(sds), c(1, 1), tolerance = 1e-10)
})

test_that("bc_raster computes Bhattacharyya coefficient and distance and validates inputs", {
  r <- terra::rast(nrows = 5, ncols = 5, vals = seq(1, 25))
  s_same <- r * 10
  expect_equal(bc_raster(r, s_same, type = "coefficient"), 1, tolerance = 1e-10)
  expect_equal(bc_raster(r, s_same, type = "distance"), 0, tolerance = 1e-10)

  left <- terra::rast(nrows = 4, ncols = 4, vals = c(rep(1, 8), rep(0, 8)))
  right <- terra::rast(nrows = 4, ncols = 4, vals = c(rep(0, 8), rep(1, 8)))
  expect_equal(bc_raster(left, right, type = "coefficient"), 0)
  expect_equal(bc_raster(left, right, type = "distance"), Inf)

  neg <- terra::rast(nrows = 5, ncols = 5, vals = seq(-5, 19))
  expect_error(bc_raster(r, neg), "non-negative")

  other_grid <- terra::rast(nrows = 6, ncols = 6, vals = 1:36)
  expect_error(bc_raster(r, other_grid))
})

test_that("get_grad recovers exact planar slopes and preserves 0 on flat cells", {
  r <- terra::rast(xmin = 0, xmax = 20, ymin = 0, ymax = 50, resolution = c(2, 5), crs = "EPSG:32604")
  xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  terra::values(r) <- 3 * xy[, 1] + 4 * xy[, 2]

  g_scaled <- get_grad(r, scale = TRUE)
  expect_named(g_scaled, c("dx", "dy"))
  mid_cell <- terra::cellFromRowCol(r, 5, 5)
  expect_equal(as.numeric(g_scaled[["dx"]][mid_cell]), 6, tolerance = 1e-10)
  expect_equal(as.numeric(g_scaled[["dy"]][mid_cell]), 20, tolerance = 1e-10)

  g_deriv <- get_grad(r, scale = FALSE)
  expect_equal(as.numeric(g_deriv[["dx"]][mid_cell]), 3, tolerance = 1e-10)
  expect_equal(as.numeric(g_deriv[["dy"]][mid_cell]), 4, tolerance = 1e-10)

  flat <- terra::rast(xmin = 0, xmax = 10, ymin = 0, ymax = 10, resolution = 1, vals = 42)
  g_flat <- get_grad(flat)
  inner_cell <- terra::cellFromRowCol(flat, 5, 5)
  expect_equal(as.numeric(g_flat[["dx"]][inner_cell]), 0)
  expect_equal(as.numeric(g_flat[["dy"]][inner_cell]), 0)

  expect_error(get_grad(c(flat, flat)), "single-layer")
})

test_that("raster_fill interpolates interior holes, preserves metadata, and terminates on all-NA layers", {
  r1 <- terra::rast(nrows = 7, ncols = 7, vals = 10)
  r1[25] <- NA
  r2 <- terra::rast(nrows = 7, ncols = 7, vals = 20)
  r2[c(17, 18, 24, 25)] <- NA
  stk <- c(r1, r2)
  names(stk) <- c("surface", "mid")
  t_stamp <- as.Date(c("2025-01-01", "2025-01-02"))
  terra::time(stk) <- t_stamp

  filled <- raster_fill(stk)
  expect_equal(names(filled), c("surface", "mid"))
  expect_equal(terra::time(filled), t_stamp)
  expect_equal(unname(terra::global(filled, "isNA")[, 1]), c(0, 0))
  expect_equal(as.numeric(filled[["surface"]][25]), 10, tolerance = 1e-8)

  all_na <- terra::rast(nrows = 5, ncols = 5, vals = NA_real_)
  expect_warning(res_na <- raster_fill(all_na), "only NA values")
  expect_equal(terra::global(res_na, "isNA")[1, 1], 25)
})
