test_that("CMS functions forward monthly layer, preserve single-day time, and support multi-depth", {
  skip_on_cran()
  log_env <- new.env(parent = emptyenv())
  log_env$calls <- list()

  testthat::local_mocked_bindings(
    cms_download_subset = make_mock_cms_subset(log_env),
    cms_get_username = function() "mock_user",
    cms_get_password = function() "mock_pass",
    .package = "CopernicusMarine"
  )

  bb_hi <- sf::st_bbox(c(xmin = 200, ymin = 19, xmax = 202, ymax = 21), crs = 4326)
  t_single <- as.POSIXct(c("2024-06-01", "2024-06-01"), tz = "UTC")

  res_2d <- fetch_cms_phys_2d(
    region = bb_hi,
    variable = "zos",
    layer = "monthly",
    timerange = t_single,
    return_type = "raster"
  )

  expect_s4_class(res_2d, "SpatRasterDataset")
  expect_equal(log_env$calls[[1]]$layer, "cmems_mod_glo_phy_my_0.083deg_P1M-m")
  expect_equal(terra::nlyr(res_2d[["zos"]]), 1L)
  expect_equal(as.Date(terra::time(res_2d[["zos"]])), as.Date("2024-06-01"))
  expect_gt(terra::xmin(res_2d[["zos"]]), 180)

  t_two <- as.POSIXct(c("2024-06-01", "2024-06-02"), tz = "UTC")
  res_3d <- fetch_cms_phys_3d(
    region = bb_hi,
    variable = c("thetao", "so"),
    layer = "daily",
    timerange = t_two,
    verticalrange = c(0, -12),
    return_type = "raster"
  )

  expect_s4_class(res_3d, "SpatRasterDataset")
  expect_equal(names(res_3d), c("thetao", "so"))
  expect_equal(terra::nlyr(res_3d[["thetao"]]), 6L)
  expect_length(terra::time(res_3d[["thetao"]]), 6L)
  expect_equal(terra::depth(res_3d[["thetao"]]), rep(c(-0.5, -5, -10), times = 2L))
})

test_that("fetch_cms_phys_surface handles 2D-only, 3D-only, and combined requests", {
  skip_on_cran()
  testthat::local_mocked_bindings(
    cms_download_subset = make_mock_cms_subset(),
    cms_get_username = function() "mock_user",
    cms_get_password = function() "mock_pass",
    .package = "CopernicusMarine"
  )

  bb <- sf::st_bbox(c(xmin = -159, ymin = 20, xmax = -157, ymax = 22), crs = 4326)
  tr <- as.POSIXct(c("2024-05-01", "2024-05-02"), tz = "UTC")

  only_2d <- fetch_cms_phys_surface(bb, variable = "zos", layer = "daily", timerange = tr, return_type = "raster")
  expect_s4_class(only_2d, "SpatRasterDataset")
  expect_equal(names(only_2d), "zos")

  only_3d <- fetch_cms_phys_surface(bb, variable = "thetao", layer = "daily", timerange = tr, return_type = "raster")
  expect_s4_class(only_3d, "SpatRasterDataset")
  expect_equal(names(only_3d), "thetao")

  both_rast <- fetch_cms_phys_surface(
    bb, variable = c("zos", "thetao"), layer = "daily", timerange = tr, return_type = "raster"
  )
  expect_s4_class(both_rast, "SpatRasterDataset")
  expect_equal(names(both_rast), c("zos", "thetao"))

  both_stars <- fetch_cms_phys_surface(
    bb, variable = c("zos", "thetao"), layer = "daily", timerange = tr, return_type = "stars"
  )
  expect_s3_class(both_stars, "stars")
  expect_equal(names(both_stars), c("zos", "thetao"))

  expect_warning(
    res_unknown <- fetch_cms_phys_surface(bb, variable = "not_a_var", layer = "daily", timerange = tr),
    "unrecognized"
  )
  expect_null(res_unknown)
})

test_that("CMS downloads stitch seamlessly across the antimeridian for raster and stars outputs", {
  skip_on_cran()
  testthat::local_mocked_bindings(
    cms_download_subset = make_mock_cms_subset(),
    cms_get_username = function() "mock_user",
    cms_get_password = function() "mock_pass",
    .package = "CopernicusMarine"
  )

  bb_dl <- sf::st_bbox(c(xmin = 179, ymin = -1, xmax = 181, ymax = 1), crs = 4326)
  tr <- as.POSIXct(c("2024-07-01", "2024-07-02"), tz = "UTC")

  sds_dl <- fetch_cms_phys_2d(bb_dl, variable = "zos", layer = "daily", timerange = tr, return_type = "raster")
  expect_s4_class(sds_dl, "SpatRasterDataset")
  r_zos <- sds_dl[["zos"]]
  expect_lt(terra::xmin(r_zos), 180)
  expect_gt(terra::xmax(r_zos), 180)
  expect_equal(terra::nlyr(r_zos), 2L)

  cells <- terra::cellFromXY(r_zos[[1]], cbind(c(179.25, 179.75, 180.25, 180.75), 0))
  vals <- as.numeric(terra::values(r_zos[[1]])[cells, 1])
  expect_true(all(diff(vals) > 0))

  st_dl <- fetch_cms_phys_2d(bb_dl, variable = "zos", layer = "daily", timerange = tr, return_type = "stars")
  expect_s3_class(st_dl, "stars")
  expect_lt(sf::st_bbox(st_dl)[["xmin"]], 180)
  expect_gt(sf::st_bbox(st_dl)[["xmax"]], 180)
})
