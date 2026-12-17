test_that("etopo_download validates arguments, restores timeout option, and handles HTTP failures", {
  skip_on_cran()
  storage_dir <- local_test_storage()

  expect_error(etopo_download(resolution = 15), "30 or 60")

  withr::local_options(list(timeout = 123))
  testthat::local_mocked_bindings(
    multi_download = function(urls, destfiles, ...) {
      writeBin(as.raw(1:16), destfiles)
      data.frame(success = TRUE, status_code = 200L, error = NA_character_)
    },
    .package = "curl"
  )

  dest <- etopo_download(resolution = 60, force = FALSE)
  expect_true(file.exists(dest))
  expect_equal(getOption("timeout"), 123)
  expect_error(etopo_download(resolution = 60, force = FALSE), "force = TRUE")

  testthat::local_mocked_bindings(
    multi_download = function(urls, destfiles, ...) {
      writeLines("Service Unavailable", destfiles)
      data.frame(success = TRUE, status_code = 503L, error = "HTTP 503")
    },
    .package = "curl"
  )
  expect_error(etopo_download(resolution = 30, force = TRUE), "503")
  expect_false(file.exists(file.path(storage_dir, "etopo", "ETOPO_2022_v1_30s_N90W180_bed.nc")))
  expect_equal(getOption("timeout"), 123)
})

test_that("etopo_rast handles [-180, 180], [0, 360], antimeridian crossing, and projected CRSs", {
  storage_dir <- local_test_storage()
  write_mock_etopo(storage_dir, resolution = 60, res_deg = 1)

  expect_error(
    etopo_rast(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 5, ymax = 5), crs = 4326), resolution = 30),
    "etopo_download"
  )
  expect_error(
    etopo_rast(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 5, ymax = 5), crs = 4326), resolution = 15),
    "60 or 30"
  )

  bb_180 <- sf::st_bbox(c(xmin = -160, ymin = 18, xmax = -154, ymax = 23), crs = 4326)
  bb_360 <- sf::st_bbox(c(xmin = 200, ymin = 18, xmax = 206, ymax = 23), crs = 4326)

  r_180 <- etopo_rast(bb_180)
  r_360 <- etopo_rast(bb_360)
  expect_lt(terra::xmax(r_180), 0)
  expect_gt(terra::xmin(r_360), 180)
  expect_equal(as.numeric(terra::values(r_180)), as.numeric(terra::values(r_360)), tolerance = 1e-5)

  bb_cross <- sf::st_bbox(c(xmin = 175, ymin = -2, xmax = 185, ymax = 2), crs = 4326)
  r_cross <- etopo_rast(bb_cross)
  expect_lte(terra::xmin(r_cross), 175.01)
  expect_gte(terra::xmax(r_cross), 184.99)
  cells <- terra::cellFromXY(r_cross, cbind(c(176.5, 179.5, 180.5, 183.5), 0))
  transect <- as.numeric(terra::values(r_cross)[cells, 1])
  expect_true(all(diff(transect) > 0))

  x_utm <- sf::st_transform(sf::st_as_sfc(bb_180), 32604)
  r_utm <- etopo_rast(x_utm, keep_crs = TRUE, method = "bilinear")
  expect_true(sf::st_crs(terra::crs(r_utm)) == sf::st_crs(32604))

  r_unproj <- etopo_rast(x_utm, keep_crs = FALSE)
  expect_true(terra::is.lonlat(r_unproj))
})

test_that("osm_coast, hawaii_coast, and mariana_coast handle open ocean, dateline, crop, and st_crs objects", {
  storage_dir <- local_test_storage()
  write_mock_osm_gpkg(storage_dir)

  expect_error(osm_coast(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 1, ymax = 1), crs = 4326), keep = 0), "keep")
  expect_error(osm_coast(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 1, ymax = 1), crs = 4326), keep = 1.5), "keep")

  open_ocean_utm <- sf::st_bbox(c(xmin = -162, ymin = 15, xmax = -160, ymax = 17), crs = 4326) |>
    sf::st_as_sfc() |>
    sf::st_transform(32604)
  empty_res <- osm_coast(open_ocean_utm)
  expect_s3_class(empty_res, "sf")
  expect_equal(nrow(empty_res), 0L)
  expect_true(sf::st_crs(empty_res) == sf::st_crs(32604))

  dl_box <- sf::st_bbox(c(xmin = 178, ymin = -18, xmax = 182, ymax = -16), crs = 4326)
  dl_coast <- osm_coast(dl_box, keep = 1, union = FALSE)
  expect_equal(nrow(dl_coast), 2L)
  expect_gt(sf::st_bbox(dl_coast)[["xmax"]], 180)

  half_hi <- sf::st_bbox(c(xmin = -155.5, ymin = 19.0, xmax = -154.5, ymax = 20.5), crs = 4326)
  uncropped <- osm_coast(half_hi, keep = 1, crop = FALSE)
  cropped <- osm_coast(half_hi, keep = 1, crop = TRUE)
  expect_lt(sf::st_bbox(uncropped)[["xmin"]], -155.5)
  expect_gte(sf::st_bbox(cropped)[["xmin"]], -155.5 - 1e-3)

  hi_4326 <- hawaii_coast(keep = 0.5, union = TRUE, crs = sf::st_crs(4326))
  expect_s3_class(hi_4326, "sf")
  expect_gt(sf::st_bbox(hi_4326)[["xmin"]], 180)

  hi_utm <- hawaii_coast(keep = 0.5, union = FALSE, crs = sf::st_crs(32604))
  expect_true(sf::st_crs(hi_utm) == sf::st_crs(32604))

  mar_4326 <- mariana_coast(keep = 0.5, union = TRUE, crs = sf::st_crs(4326))
  expect_s3_class(mar_4326, "sf")
  expect_gt(nrow(mar_4326), 0L)
})

test_that("osm_install and osm_download unpack archives, repair invalid polygons, and clean shapefiles", {
  storage_dir <- local_test_storage()
  zip_dir <- withr::local_tempdir("zip_src_")

  bad_zip <- file.path(zip_dir, "wrong-name.zip")
  writeLines("dummy", bad_zip)
  expect_error(osm_install(bad_zip), "land-polygons-complete-4326.zip")

  zip_path <- write_mock_osm_zip(zip_dir)
  gpkg_out <- osm_install(zip_path, force = FALSE, clean_shp = TRUE)
  expect_true(file.exists(gpkg_out))
  expect_false(dir.exists(file.path(storage_dir, "osm_coast", "land-polygons-complete-4326")))
  expect_true(file.exists(file.path(storage_dir, "osm_coast", "README.txt")))

  repaired <- sf::st_read(gpkg_out, quiet = TRUE)
  expect_true(all(sf::st_is_valid(repaired)))
  expect_error(osm_install(zip_path, force = FALSE), "force = TRUE")

  storage_dir2 <- local_test_storage()
  write_mock_osm_zip(storage_dir2)
  gpkg_dl <- osm_download(force = FALSE, clean_shp = TRUE)
  expect_true(file.exists(gpkg_dl))
  expect_false(file.exists(file.path(storage_dir2, "land-polygons-complete-4326.zip")))
})
