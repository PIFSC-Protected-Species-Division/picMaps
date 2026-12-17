test_that("st_expand expands bounding boxes for length 1, 2, and 4 factors", {
  bb <- sf::st_bbox(c(xmin = 0, ymin = 10, xmax = 10, ymax = 30), crs = 4326)

  e1 <- st_expand(bb, 0.25)
  expect_equal(unname(e1[c("xmin", "ymin", "xmax", "ymax")]), c(-2.5, 5, 12.5, 35))
  expect_equal(sf::st_crs(e1), sf::st_crs(4326))

  e2 <- st_expand(bb, c(0.1, 0.5))
  expect_equal(unname(e2[c("xmin", "ymin", "xmax", "ymax")]), c(-1, 0, 11, 40))

  e4 <- st_expand(bb, c(0.1, 0.2, 0.0, 0.5))
  expect_equal(unname(e4[c("xmin", "ymin", "xmax", "ymax")]), c(-1, 10, 12, 40))

  # Accepts an sf object directly
  sf_obj <- sf::st_as_sf(sf::st_as_sfc(bb))
  expect_equal(st_expand(sf_obj, 0.1), st_expand(bb, 0.1))

  expect_error(st_expand(bb, c(0.1, 0.2, 0.3)), "length 1, 2, or 4")
  expect_error(st_expand(bb, "0.2"), "numeric")
})

test_that("st_union_list and st_bbox_list work on both sf and sfc lists", {
  b1 <- sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 2, ymax = 2), crs = 32604))
  b2 <- sf::st_as_sfc(sf::st_bbox(c(xmin = 1, ymin = 1, xmax = 4, ymax = 5), crs = 32604))
  sf_list <- list(
    sf::st_sf(id = 1L, geometry = b1),
    sf::st_sf(id = 2L, geometry = b2)
  )

  u <- st_union_list(sf_list)
  expect_s3_class(u, "sfc")
  expect_equal(unname(sf::st_bbox(u)[c("xmin", "ymin", "xmax", "ymax")]), c(0, 0, 4, 5))

  bb_u <- st_bbox_list(sf_list, union = TRUE, as_sfc = FALSE)
  expect_s3_class(bb_u, "bbox")
  expect_equal(unname(bb_u[c("xmin", "ymin", "xmax", "ymax")]), c(0, 0, 4, 5))

  bb_sfc <- st_bbox_list(sf_list, union = TRUE, as_sfc = TRUE)
  expect_s3_class(bb_sfc, "sfc")

  bb_each <- st_bbox_list(sf_list, union = FALSE, as_sfc = FALSE)
  expect_type(bb_each, "list")
  expect_length(bb_each, 2L)

  expect_error(st_union_list(list()), "non-empty list")
  expect_error(st_bbox_list(list()), "non-empty list")
})

test_that("st_not_within filters points across multi-polygon targets", {
  p1 <- sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 2, ymax = 2), crs = 32604))
  p2 <- sf::st_as_sfc(sf::st_bbox(c(xmin = 5, ymin = 0, xmax = 7, ymax = 2), crs = 32604))
  polys <- sf::st_sf(zone = c("A", "B"), geometry = c(p1, p2))

  pts <- sf::st_as_sf(
    data.frame(name = c("in_A", "in_B", "outside"), x = c(1, 6, 10), y = c(1, 1, 1)),
    coords = c("x", "y"),
    crs = 32604
  )

  out <- sf::st_filter(pts, polys, .predicate = st_not_within)
  expect_equal(nrow(out), 1L)
  expect_equal(out$name, "outside")

  dense <- st_not_within(pts, polys, sparse = FALSE)
  expect_equal(as.logical(dense), c(FALSE, FALSE, TRUE))

  # Empty polygon target retains all features
  empty_polys <- polys[0, ]
  out_empty <- sf::st_filter(pts, empty_polys, .predicate = st_not_within)
  expect_equal(nrow(out_empty), 3L)
})

test_that("hex_size matches sf::st_make_grid cell area, apothem, and centroid spacing", {
  target_sep <- 1000
  target_radius <- 500
  target_area <- (sqrt(3) / 2) * target_sep^2

  cs_area <- hex_size(area = target_area)
  cs_rad <- hex_size(radius = target_radius)
  cs_sep <- hex_size(sep = target_sep)

  expect_equal(cs_area, 1000, tolerance = 1e-8)
  expect_equal(cs_rad, 1000, tolerance = 1e-8)
  expect_equal(cs_sep, 1000, tolerance = 1e-8)

  # End-to-end geometric check with sf::st_make_grid
  domain <- sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 5000, ymax = 5000), crs = 32604))
  grid <- sf::st_make_grid(domain, cellsize = cs_area, square = FALSE)
  cell_areas <- as.numeric(sf::st_area(grid))
  expect_equal(stats::median(cell_areas), target_area, tolerance = 1e-4)

  cents <- sf::st_centroid(grid)
  min_dist <- min(as.numeric(sf::st_distance(cents[1], cents[-1])))
  expect_equal(min_dist, target_sep, tolerance = 1e-4)

  expect_error(hex_size(), "must be specified")
  expect_warning(hex_size(area = target_area, sep = target_sep), "Multiple arguments")
})

test_that("st_divide_poly and st_partition_by_inner_polygons partition area accurately", {
  outer_sq <- sf::st_sf(
    outer_id = 1L,
    geometry = sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 1000, ymax = 1000), crs = 32604))
  )

  div1 <- st_divide_poly(outer_sq, k = 4, n_samples = 2500, seed = 101)
  div2 <- st_divide_poly(outer_sq, k = 4, n_samples = 2500, seed = 101)
  expect_equal(nrow(div1), 4L)
  expect_equal(as.numeric(sf::st_area(div1)), as.numeric(sf::st_area(div2)))
  expect_equal(sum(as.numeric(sf::st_area(div1))), 1e6, tolerance = 1e-3)

  # Inner-polygon Voronoi partitioning
  outer_rect <- sf::st_sf(
    id = 1L,
    geometry = sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 1000, ymax = 400), crs = 32604))
  )
  west_isle <- sf::st_as_sfc(sf::st_bbox(c(xmin = 150, ymin = 150, xmax = 250, ymax = 250), crs = 32604))
  east_isle <- sf::st_as_sfc(sf::st_bbox(c(xmin = 750, ymin = 150, xmax = 850, ymax = 250), crs = 32604))
  inner <- sf::st_sf(site = c("west", "east"), geometry = c(west_isle, east_isle))

  part <- st_partition_by_inner_polygons(outer_rect, inner, inner_id = "site", sample_density = 400)
  expect_equal(nrow(part), 2L)
  expect_setequal(part$site, c("west", "east"))
  expect_false(anyNA(part$site))
  expect_equal(sum(as.numeric(sf::st_area(part))), 400000, tolerance = 1e-3)
  expect_equal(as.numeric(sf::st_area(part)), c(200000, 200000), tolerance = 0.02)
})

test_that("st_check_lon and st_overlap_dateline classify coordinate conventions accurately", {
  bb_180 <- sf::st_bbox(c(xmin = -160, ymin = 18, xmax = -154, ymax = 23), crs = 4326)
  bb_360 <- sf::st_bbox(c(xmin = 198, ymin = 18, xmax = 206, ymax = 23), crs = 4326)
  bb_amb <- sf::st_bbox(c(xmin = 144, ymin = 13, xmax = 146, ymax = 20), crs = 4326)
  bb_utm <- sf::st_bbox(c(xmin = 500000, ymin = 2100000, xmax = 600000, ymax = 2200000), crs = 32604)

  expect_equal(st_check_lon(bb_180), "-180-180")
  expect_equal(st_check_lon(bb_360), "0-360")
  expect_equal(st_check_lon(bb_amb), "ambiguous")
  expect_error(st_check_lon(bb_utm), "geographic")

  expect_false(st_overlap_dateline(bb_180))
  expect_false(st_overlap_dateline(bb_360))

  bb_cross <- sf::st_bbox(c(xmin = 175, ymin = -10, xmax = 185, ymax = 10), crs = 4326)
  expect_true(st_overlap_dateline(bb_cross))

  # Dateline-split [-180, 180] geometry
  w_piece <- sf::st_as_sfc(sf::st_bbox(c(xmin = 178, ymin = -5, xmax = 180, ymax = 5), crs = 4326))
  e_piece <- sf::st_as_sfc(sf::st_bbox(c(xmin = -180, ymin = -5, xmax = -178, ymax = 5), crs = 4326))
  split_sf <- sf::st_sf(id = 1:2, geometry = c(w_piece, e_piece))
  expect_true(st_overlap_dateline(split_sf))
})
