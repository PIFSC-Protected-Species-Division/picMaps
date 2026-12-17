test_that("bundled EEZ and management polygon loaders resolve via system.file()", {
  skip_if_not(
    nzchar(system.file("hi_eez", "hi_eez.shp", package = "picMaps")),
    "Bundled shapefiles not present in installation."
  )

  loaders <- list(
    hawaii_eez = hawaii_eez,
    mariana_eez = mariana_eez,
    papahanaumokuakea = papahanaumokuakea,
    am_samoa_eez = am_samoa_eez,
    howland_baker_eez = howland_baker_eez,
    jarvis_eez = jarvis_eez,
    johnston_eez = johnston_eez,
    palmyra_kingman_eez = palmyra_kingman_eez,
    wake_eez = wake_eez,
    nwhi = nwhi,
    pfkw_mgmt = pfkw_mgmt,
    longline_exclusion = longline_exclusion
  )

  for (nm in names(loaders)) {
    obj <- loaders[[nm]]()
    expect_s3_class(obj, "sf")
    expect_gt(nrow(obj), 0L)
    expect_equal(attr(obj, "sf_column"), "geometry")
    expect_true(sf::st_crs(obj) == sf::st_crs(4326))
    expect_gte(sf::st_bbox(obj)[["xmin"]], 0)
  }

  eez6 <- all_eez(include_all = FALSE)
  expect_setequal(
    unique(eez6$eez),
    c("Hawaii", "Howland_Baker", "Jarvis", "Palmyra_Kingman", "Wake", "Johnston")
  )

  eez8 <- all_eez(include_all = TRUE)
  expect_true(all(c("Mariana", "American_Samoa") %in% eez8$eez))

  cp <- cenpac()
  expect_s3_class(cp, "sf")
  expect_equal(unname(sf::st_bbox(cp)[c("xmin", "ymin", "xmax", "ymax")]), c(175, 0, 228, 40))

  ll <- lalo()
  expect_s3_class(ll, "sf")
  expect_gte(sf::st_bbox(ll)[["xmin"]], 0)
})

test_that("State of Hawaii coastline and watershed layers load cleanly", {
  skip_if_not(
    nzchar(system.file("hi_state", "Coastline", "Coastline.shp", package = "picMaps")),
    "hi_state/Coastline/Coastline.shp not bundled."
  )
  coast <- hi_coast_state()
  expect_s3_class(coast, "sf")
  expect_true(all(coast$water == 0))

  skip_if_not(
    nzchar(system.file("hi_state", "Region_Ridge_to_Reef", "Region_Ridge_to_Reef_(DAR).shp", package = "picMaps")) &&
      nzchar(system.file("hi_state", "Watersheds", "Watersheds.shp", package = "picMaps")) &&
      nzchar(system.file("hi_state", "Watersheds_(DAR)", "Watersheds_(DAR_Version).shp", package = "picMaps")),
    "hi_state watershed shapefiles not bundled."
  )

  expect_s3_class(hi_ridge_to_reef(), "sf")
  ws_dar <- hi_watersheds("DAR")
  ws_reg <- hi_watersheds("regular")
  expect_s3_class(ws_dar, "sf")
  expect_s3_class(ws_reg, "sf")
  expect_error(hi_watersheds("invalid_type"))

  vis <- withVisible(hi_full_watersheds())
  expect_true(vis$visible)
  full_ws <- vis$value
  expect_s3_class(full_ws, "sf")
  n_kahoolawe <- sum(full_ws$isle == "Kahoolawe", na.rm = TRUE)
  expect_gt(n_kahoolawe, 0L)
  expect_equal(nrow(full_ws), nrow(ws_dar) + n_kahoolawe)
})

# test_that("oahu_roads loads when Oahu_Roads shapefile is bundled", {
#   skip_if_not(
#     nzchar(system.file("hi_state", "Oahu_Roads", "Oahu_Roads.shp", package = "picMaps")),
#     "hi_state/Oahu_Roads/Oahu_Roads.shp not bundled."
#   )
#   expect_s3_class(oahu_roads(), "sf")
# })

test_that("hi_benthic_habitat loads when Benthic_Habitat shapefile is bundled", {
  skip_if_not(
    nzchar(system.file("hi_state", "Benthic_Habitat", "Benthic_Habitat.shp", package = "picMaps")),
    "hi_state/Benthic_Habitat/Benthic_Habitat.shp not bundled."
  )
  expect_s3_class(hi_benthic_habitat(), "sf")
})

test_that("mhi_region constructs buffered convex hull in [0, 360] coordinates", {
  storage_dir <- local_test_storage()
  write_mock_osm_gpkg(storage_dir)

  reg <- mhi_region()
  expect_s3_class(reg, "sf")
  expect_true(sf::st_crs(reg) == sf::st_crs(4326))
  expect_gt(sf::st_bbox(reg)[["xmin"]], 180)
})
