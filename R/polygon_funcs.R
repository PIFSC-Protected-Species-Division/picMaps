# Internal helpers for packaged shapefiles
.pkg_shp <- function(...) {
  p <- system.file(..., package = "picMaps")
  if (!nzchar(p) || !file.exists(p)) {
    stop("Bundled shapefile not found: ", paste(c(...), collapse = "/"), call. = FALSE)
  }
  p
}

.read_bundled_poly <- function(..., shift = TRUE, cast_polygon = FALSE) {
  x <- .pkg_shp(...)
  y <- sf::read_sf(x) |>
    sf::st_geometry() |>
    sf::st_transform(4326) |>
    sf::st_as_sf()
  if (shift) {
    y <- suppressWarnings(sf::st_shift_longitude(y))
  }
  sf::st_geometry(y) <- "geometry"
  if (cast_polygon) {
    y <- sf::st_cast(y, "POLYGON")
  }
  y
}


#' @title Main Hawaiian Islands Region Boundary
#' @importFrom sf st_transform st_buffer st_convex_hull st_shift_longitude
#' @export
mhi_region <- function() {
  hi <- hawaii_coast(keep = 0.75) %>% st_transform(32604) %>% st_buffer(72000)
  out <- st_convex_hull(hi)
  out <- st_transform(out, 4326) %>% st_shift_longitude()
  return(out)
}


#' @title Hawaiian Island EEZ boundary polygon
#' @import sf
#' @export
hawaii_eez <- function() {
  .read_bundled_poly("hi_eez", "hi_eez.shp")
}

#' @title Mariana Islands US EEZ boundary polygon
#' @import sf
#' @export
mariana_eez <- function() {
  .read_bundled_poly("CNMIeez", "CNMIeez.shp")
}

#' @title Papahānaumokuākea boundary polygon
#' @import sf
#' @export
papahanaumokuakea <- function() {
  .read_bundled_poly("pmnm", "pmnm.shp")
}

#' @title American Samoa US EEZ boundary polygon
#' @import sf
#' @export
am_samoa_eez <- function() {
  .read_bundled_poly("american_samoa_eez", "american_samoa_eez.shp")
}

#' @title Howland and Baker Islands US EEZ boundary polygon
#' @import sf
#' @export
howland_baker_eez <- function() {
  .read_bundled_poly("howland_baker_eez", "howland_baker_eez.shp")
}

#' @title Jarvis Islands US EEZ boundary polygon
#' @import sf
#' @export
jarvis_eez <- function() {
  .read_bundled_poly("jarvis_eez", "jarvis_eez.shp")
}

#' @title Johnston Atoll US EEZ boundary polygon
#' @import sf
#' @export
johnston_eez <- function() {
  .read_bundled_poly("johnston_eez", "johnston_eez.shp")
}

#' @title Palmyra Kingman US EEZ boundary polygon
#' @import sf
#' @export
palmyra_kingman_eez <- function() {
  .read_bundled_poly("palmyra_kingman_eez", "palmyra_kingman_eez.shp")
}

#' @title Wake Island US EEZ boundary polygon
#' @import sf
#' @export
wake_eez <- function() {
  .read_bundled_poly("wake_eez", "wake_eez.shp")
}


#' @title All Pacific Island US EEZ
#' @param include_all Logical. If `FALSE` (default), returns the 6 Central/North
#' Pacific EEZs (`Hawaii`, `Howland_Baker`, `Jarvis`, `Palmyra_Kingman`, `Wake`,
#' and `Johnston`). Set `TRUE` to also include `Mariana` and `American_Samoa`.
#' @import sf
#' @export
all_eez <- function(include_all = FALSE) {
  eez_list <- list(
    Hawaii = hawaii_eez(),
    Howland_Baker = howland_baker_eez(),
    Jarvis = jarvis_eez(),
    Palmyra_Kingman = palmyra_kingman_eez(),
    Wake = wake_eez(),
    Johnston = johnston_eez()
  )
  if (isTRUE(include_all)) {
    eez_list$Mariana <- mariana_eez()
    eez_list$American_Samoa <- am_samoa_eez()
  }
  for (nm in names(eez_list)) {
    eez_list[[nm]]$eez <- nm
  }

  out <- do.call("rbind", unname(eez_list))
  out <- sf::st_as_sf(out)
  out <- suppressWarnings(sf::st_shift_longitude(out))
  return(out)
}


################################################################################

#' @title NW Hawaiian Islands polygons
#' @import sf
#' @export
nwhi <- function() {
  .read_bundled_poly("nwhi_coast", "Coastline.shp")
}

#' @title Pelagic False Killer Whale Management Area Polygon
#' @import sf
#' @export
pfkw_mgmt <- function() {
  .read_bundled_poly("pelagicFKW", "pFKW_MgmtArea_line.shp", cast_polygon = TRUE)
}

#' @title Main Hawaiian Islands Longline Exclusion Zone
#' @import sf
#' @export
longline_exclusion <- function() {
  .read_bundled_poly("mhi_lez", "LonglineZonePoly.shp", cast_polygon = TRUE)
}

#' @title Central Pacific Boundary for Pelagic False Killer Whales
#' @importFrom sf st_bbox st_as_sfc st_as_sf
#' @export
cenpac <- function() {
  bounds <- c(xmin = 175, ymin = 0, xmax = 228, ymax = 40)
  out <- sf::st_as_sfc(sf::st_bbox(bounds), crs = 4326) %>% sf::st_as_sf(crs = 4326)
  return(out)
}

#' @title Lalo Islands
#' @import sf
#' @export
lalo <- function() {
  x <- .pkg_shp("lalo", "lalo.shp")
  y <- sf::read_sf(x)
  y <- sf::st_shift_longitude(y)
  return(y)
}

########################
### State of HI data ###
########################

# #' @title Oahu roads
# #' @importFrom sf read_sf
# #' @export
# oahu_roads <- function() {
#   x <- .pkg_shp("hi_state", "Oahu_Roads", "Oahu_Roads.shp")
#   sf::read_sf(x)
# }

#' @title Watershed zones out to 3mi
#' @importFrom sf read_sf
#' @export
hi_ridge_to_reef <- function() {
  x <- .pkg_shp("hi_state", "Region_Ridge_to_Reef", "Region_Ridge_to_Reef_(DAR).shp")
  sf::read_sf(x)
}

#' @title Watersheds
#' @param type DAR version (`type = "DAR"`; default) or `type = "regular"`.
#' @importFrom sf read_sf
#' @export
hi_watersheds <- function(type = c("DAR", "regular")) {
  type <- match.arg(type)
  if (type == "regular") {
    x <- .pkg_shp("hi_state", "Watersheds", "Watersheds.shp")
  } else {
    x <- .pkg_shp("hi_state", "Watersheds_(DAR)", "Watersheds_(DAR_Version).shp")
  }
  sf::read_sf(x)
}

#' @title HI Official State Coastline
#' @importFrom sf read_sf
#' @export
hi_coast_state <- function() {
  x <- .pkg_shp("hi_state", "Coastline", "Coastline.shp")
  y <- sf::read_sf(x)
  y <- y[y$water == 0, ]
  return(y)
}

#' @title Compile full layer of Main Hawaiian Island watersheds
#' @import sf
#' @import dplyr
#' @export
hi_full_watersheds <- function() {
  region_nam <- region_id <- hawn_name <- isle <- NULL
  hi <- sf::st_make_valid(hi_coast_state())
  wsr <- sf::st_make_valid(hi_ridge_to_reef())
  ws <- sf::st_make_valid(hi_watersheds("DAR"))

  r2r_cols <- dplyr::select(wsr, region_nam, region_id, hawn_name)
  isle_cols <- dplyr::select(hi, isle)

  ws <- suppressWarnings(sf::st_join(ws, r2r_cols, largest = TRUE))
  ws <- suppressWarnings(sf::st_join(ws, isle_cols, largest = TRUE))

  ## Add Kaho'olawe
  kahoolawe <- hi[tolower(hi$isle) == "kahoolawe", ]
  ws2 <- sf::st_make_valid(hi_watersheds("regular"))[kahoolawe, ]
  ws2 <- suppressWarnings(sf::st_join(ws2, r2r_cols, largest = TRUE))
  ws2$isle <- "Kahoolawe"
  ws2$objectid <- 2000 + ws2$objectid

  out <- dplyr::bind_rows(ws, ws2)
  return(out)
}

#' @title Import benthic habitat data for the Main Hawaiian Islands
#' @importFrom sf read_sf st_make_valid
#' @export
hi_benthic_habitat <- function() {
  x <- .pkg_shp("hi_state", "Benthic_Habitat", "Benthic_Habitat.shp")
  y <- sf::read_sf(x)
  y <- sf::st_make_valid(y)
  return(y)
}
