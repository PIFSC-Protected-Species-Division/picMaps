
<!-- README.md is generated from README.Rmd. Please edit that file -->

# picMaps: Mapping & Spatial Utilities for the Pacific Ocean

<p align="center">
  <img src="logo/picMaps_hex.png" height="250" align="middle" />
  &nbsp;&nbsp;&nbsp;&nbsp;
  <img src="logo/noaa_fisheries.png" height="175" align="middle" />
</p>

[![picMaps status
badge](https://pifsc-protected-species-division.r-universe.dev/badges/picMaps)](https://pifsc-protected-species-division.r-universe.dev/picMaps)
[![License:
CC0](https://img.shields.io/badge/License-CC0_1.0-lightgrey.svg)](https://creativecommons.org/publicdomain/zero/1.0/)

`picMaps` provides spatial datasets, data downloaders, and
geometry/raster utilities tailored for marine research and cartography
in the Pacific Ocean. Because Pacific study domains routinely span the
180° antimeridian (International Date Line), `picMaps` handles
`[0, 360]` and `[-180, 180]` coordinate conventions, antimeridian
cropping/stitching, and local projections behind the scenes.

### Key Capabilities

- **Offline Coastlines & Bathymetry:** One-time downloaders and fast
  spatial extractors for global OpenStreetMap land polygons
  (`osm_coast()`) and NOAA ETOPO 2022 30- or 60-arc-second bathymetry
  (`etopo_rast()`).
- **Bundled Pacific Islands Boundaries:** Ready-to-use polygons for all
  8 U.S. Pacific Island Exclusive Economic Zones (`all_eez()`),
  Papahānaumokuākea Marine National Monument (`papahanaumokuakea()`),
  fisheries management areas (`pfkw_mgmt()`, `longline_exclusion()`),
  and State of Hawaiʻi coastlines, watersheds, ridge-to-reef zones, and
  benthic habitats.
- **Spatial Sampling & Tessellation:** Utilities for hexagonal grid
  sizing (`hex_size()`), ocean-only spatial filtering
  (`st_not_within()`), equal-area polygon partitioning
  (`st_divide_poly()`), and coastline-aware nearest-island Voronoi zones
  (`st_partition_by_inner_polygons()`).
- **Oceanography & Raster Analysis:** Antimeridian-aware downloaders for
  Copernicus Marine Service 2D and 3D physical oceanography
  (`fetch_cms_phys_surface()`, `fetch_cms_phys_2d()`,
  `fetch_cms_phys_3d()`), plus seafloor gradients (`get_grad()`), hole
  interpolation (`raster_fill()`), Z-scoring (`raster_z()`), and
  Bhattacharyya overlap metrics (`bc_raster()`).

------------------------------------------------------------------------

## Installation

### R-Universe (Recommended)

``` r
# Pre-compiled binary (macOS / Windows)
install.packages(
  "picMaps",
  repos = c(
    "[https://pifsc-protected-species-division.r-universe.dev](https://pifsc-protected-species-division.r-universe.dev)",
    "[https://cloud.r-project.org](https://cloud.r-project.org)"
  )
)

# Or from source
install.packages(
  "picMaps",
  type = "source",
  repos = c(
    "[https://pifsc-protected-species-division.r-universe.dev](https://pifsc-protected-species-division.r-universe.dev)",
    "[https://cloud.r-project.org](https://cloud.r-project.org)"
  )
)
```

### GitHub

*Requires a C++ compiler and system geospatial libraries (`GDAL`,
`GEOS`, `PROJ`) for `sf` and `terra`.*

``` r
remotes::install_github("pifsc-protected-species-division/picMaps")
```

------------------------------------------------------------------------

## One-Time Data Setup

High-resolution global coastline and bathymetry files are stored outside
the R package library so they persist across package updates. Your
configured storage path is saved in your user-level R configuration
directory (`tools::R_user_dir("picMaps", "config")`).

``` r
library(picMaps)

# 1. Configure persistent local storage directory (created if missing)
set_data_storage(path = "~/.picmaps_data")
get_data_loc()

# 2. Download & build searchable OpenStreetMap coastline GeoPackage (~925 MB download)
osm_download(force = FALSE, clean_shp = TRUE)

# 3. Download NOAA ETOPO 2022 global relief NetCDF (60 or 30 arc-second resolution)
etopo_download(resolution = 60, force = FALSE)
```

> **Manual OSM archive fallback:** If corporate/agency firewall rules
> block large automated downloads, download **Format: Shapefile,
> Projection: WGS84 (Large polygons not split)**
> (`land-polygons-complete-4326.zip`) from
> <https://osmdata.openstreetmap.de/data/land-polygons.html> and pass
> its path directly to
> `osm_install(zip_file = "path/to/land-polygons-complete-4326.zip")`.

------------------------------------------------------------------------

## Examples

### 1. Pacific-Wide EEZs & Antimeridian Bathymetry

`all_eez()`, management polygon loaders, and `etopo_rast()` operate
seamlessly across the 180° antimeridian without splitting polygons or
rotating the full global ETOPO grid in memory:

``` r
library(sf)
library(terra)
library(dplyr)
library(ggplot2)
library(picMaps)

# Load all 8 U.S. Pacific Island EEZs and protected species management boundaries
eez <- all_eez(include_all = TRUE)
pmnm <- papahanaumokuakea()
fkw <- pfkw_mgmt()

# Expand bounding box by 5% and extract ETOPO 2022 bathymetry across 180°
pac_bbox <- st_expand(eez, ef = 0.05)
bathy_pac <- etopo_rast(pac_bbox, resolution = 60)
bathy_pac[bathy_pac > 0] <- NA

# Regular downsample for fast basin-scale plotting
bathy_small <- spatSample(bathy_pac, size = 120000, method = "regular", as.raster = TRUE)
names(bathy_small) <- "depth"
bathy_df <- as.data.frame(bathy_small, xy = TRUE, na.rm = TRUE)

tropic_ocean <- rev(c("#8aeed5", "#63b9db", "#4479e1", "#2645e0", "#071eed"))

ggplot() +
  geom_raster(data = bathy_df, aes(x = x, y = y, fill = depth)) +
  scale_fill_gradientn(colours = tropic_ocean, name = "Depth (m)") +
  geom_sf(data = eez, fill = NA, colour = "white", linewidth = 0.45) +
  geom_sf(data = pmnm, fill = NA, colour = "#ffd166", linewidth = 0.65, linetype = "dashed") +
  geom_sf(data = fkw, fill = NA, colour = "#ff6b6b", linewidth = 0.65) +
  geom_vline(xintercept = 180, colour = "white", alpha = 0.35, linetype = "dotted") +
  coord_sf(
    xlim = c(pac_bbox[["xmin"]], pac_bbox[["xmax"]]),
    ylim = c(pac_bbox[["ymin"]], pac_bbox[["ymax"]]),
    expand = FALSE
  ) +
  labs(
    title = "U.S. Pacific Islands EEZs & Management Boundaries",
    subtitle = "ETOPO 2022 bathymetry stitched across 180° with Papahānaumokuākea (gold) and Pelagic FKW area (coral)",
    x = NULL, y = NULL
  ) +
  theme_bw()
```

<img src="man/figures/README-pac_overview-1.png" alt="" width="100%" style="display: block; margin: auto;" />

### 2. Regional Mapping & Bathymetric Gradients in Local Projections

When `x` uses a projected CRS, both `osm_coast(x)` and `etopo_rast(x)`
return spatial objects directly in that target projection. From the
projected bathymetry, `get_grad()` computes eastward (`dx`) and
northward (`dy`) seafloor slopes:

``` r
library(crsuggest)
library(ggspatial)

# Project Main Hawaiian Islands extent to optimal local UTM CRS
x <- st_bbox(c(xmin = 198.5, xmax = 206, ymin = 18.5, ymax = 23), crs = 4326) |>
  st_as_sfc()
prj <- as.numeric(suggest_crs(x)$crs_code[[1]])
x_proj <- st_transform(x, prj) |> st_as_sf()

# Extract simplified coastline (20% vertices), projected bathymetry, and Longline Exclusion Zone
mhi <- osm_coast(x_proj, keep = 0.2, union = FALSE)
lez <- st_transform(longline_exclusion(), prj)

bathy <- etopo_rast(x_proj, resolution = 60)
bathy[bathy > 0] <- NA

ggplot() +
  layer_spatial(data = bathy) +
  scale_fill_gradientn(colours = tropic_ocean, name = "Depth (m)", na.value = NA) +
  geom_sf(data = lez, fill = NA, colour = "#ffd166", linewidth = 0.75, linetype = "dashed") +
  layer_spatial(data = mhi, fill = "#d9c5a0", colour = "grey30", linewidth = 0.25) +
  coord_sf(crs = prj, expand = FALSE) +
  labs(
    title = "Main Hawaiian Islands Bathymetry & Longline Exclusion Zone",
    subtitle = "OSM coastline and ETOPO 2022 bathymetry projected to local UTM"
  ) +
  theme_bw()
```

<img src="man/figures/README-mhi_map-1.png" alt="" width="100%" style="display: block; margin: auto;" />

``` r
# Compute directional seafloor gradients (m/m) and standardized slope magnitude
grad <- get_grad(bathy, scale = FALSE)
slope_z <- raster_z(sqrt(grad[["dx"]]^2 + grad[["dy"]]^2))
names(slope_z) <- "slope_z"
slope_z
#> class       : SpatRaster
#> size        : 286, 449, 1  (nrow, ncol, nlyr)
#> resolution  : 1766.376, 1766.376  (x, y)
#> extent      : 235906.7, 1029009, 2047953, 2553136  (xmin, xmax, ymin, ymax)
#> coord. ref. : NAD83(PA11) / UTM zone 4N (EPSG:6634)
#> source(s)   : memory
#> name        :   slope_z
#> min value   : -0.671982
#> max value   :  6.724217
```

### 3. Nearest-Island Voronoi Zones & Ocean-Only Hexagonal Grids

For survey design and spatial modeling,
`st_partition_by_inner_polygons()` partitions marine regions by
proximity to actual island coastlines (rather than point centroids),
`hex_size()` computes exact `sf::st_make_grid()` cell sizes from a
target area or spacing, and `st_not_within()` filters features to open
water:

``` r
# Dissolve bundled State of Hawaiʻi coastline polygons by island in UTM Zone 4N
islands <- hi_coast_state() |>
  st_make_valid() |>
  filter(!is.na(isle)) |>
  mutate(isle = tools::toTitleCase(tolower(isle))) |>
  group_by(isle) |>
  summarise() |>
  st_transform(32604)

mhi_bnd <- st_transform(mhi_region(), 32604)

# Partition MHI waters by proximity to each island's coastline
island_zones <- st_partition_by_inner_polygons(
  outer_poly = mhi_bnd,
  inner_polys = islands,
  inner_id = "isle",
  sample_density = 3000
)

# Generate a 1,500 km^2 hexagonal grid and retain ocean-only survey centroids
hex_grid <- st_make_grid(mhi_bnd, cellsize = hex_size(area = 1500 * 1e6), square = FALSE) |>
  st_sf() |>
  st_filter(mhi_bnd)

ocean_stations <- st_centroid(hex_grid) |>
  st_filter(islands, .predicate = st_not_within)

ggplot() +
  geom_sf(data = island_zones, aes(fill = isle), alpha = 0.45, colour = "white", linewidth = 0.4) +
  geom_sf(data = hex_grid, fill = NA, colour = "grey25", alpha = 0.35, linewidth = 0.25) +
  geom_sf(data = islands, fill = "grey25", colour = "grey15", linewidth = 0.2) +
  geom_sf(data = ocean_stations, size = 0.9, colour = "grey10") +
  scale_fill_brewer(palette = "Set2", name = "Nearest Island") +
  coord_sf(expand = FALSE) +
  labs(
    title = "Coastline-Proximity Marine Zones & Ocean-Only Hexagonal Survey Grid",
    subtitle = "1,500 km² hexagonal cells and centroids filtered off land via st_not_within()"
  ) +
  theme_bw()
```

<img src="man/figures/README-spatial_grid-1.png" alt="" width="100%" style="display: block; margin: auto;" />

### 4. State of Hawaiʻi Watersheds & Ridge-to-Reef Zones

`picMaps` bundles official State of Hawaiʻi terrestrial and nearshore
layers, including `hi_full_watersheds()` (which compiles DAR watersheds,
Kahoʻolawe watersheds, island names, and ridge-to-reef management
regions):

``` r
ws_all <- hi_full_watersheds()
ws_oahu <- ws_all |>
  filter(grepl("o.?ahu", isle, ignore.case = TRUE))

r2r_oahu <- hi_ridge_to_reef() |>
  st_make_valid() |>
  st_filter(ws_oahu)

ggplot() +
  geom_sf(data = r2r_oahu, aes(fill = region_nam), alpha = 0.3, colour = "grey40", linewidth = 0.3) +
  geom_sf(data = ws_oahu, aes(fill = region_nam), colour = "white", linewidth = 0.2) +
  scale_fill_brewer(palette = "Paired", name = "DAR Region", na.translate = FALSE) +
  labs(
    title = "Oʻahu Watersheds & 3-Mile Ridge-to-Reef Regions",
    subtitle = "Compiled from bundled State of Hawaiʻi Division of Aquatic Resources (DAR) layers"
  ) +
  theme_bw()
```

<img src="man/figures/README-oahu_r2r-1.png" alt="" width="100%" style="display: block; margin: auto;" />

### 5. Copernicus Marine Service Physical Oceanography

With a free [Copernicus Marine Service](https://marine.copernicus.eu/)
account (configured via `CopernicusMarine::cms_set_username()` /
`cms_set_password()` or passed directly), `picMaps` downloads daily or
monthly 2D and 3D reanalysis fields (`GLOBAL_MULTIYEAR_PHY_001_030`) and
stitches subsets across the antimeridian automatically:

``` r
# Surface 2D + 3D variables (sea surface height, mixed layer depth, SST, surface currents)
cms_surf <- fetch_cms_phys_surface(
  region      = papahanaumokuakea(),
  variable    = c("zos", "mlotst", "thetao", "uo", "vo"),
  layer       = "monthly",
  timerange   = as.POSIXct(c("2024-01-01", "2024-03-01"), tz = "UTC"),
  return_type = "raster" # SpatRasterDataset (or "stars")
)

# Depth-resolved 3D temperature and salinity from 0 to 100 m
cms_3d <- fetch_cms_phys_3d(
  region        = cenpac(),
  variable      = c("thetao", "so"),
  layer         = "daily",
  timerange     = as.POSIXct(c("2024-07-01", "2024-07-05"), tz = "UTC"),
  verticalrange = c(0, -100),
  return_type   = "raster"
)

# Interpolate small coastal NA gaps if needed
sst_filled <- raster_fill(cms_surf[["thetao"]])
```

------------------------------------------------------------------------

## Function Reference

| Category | Functions | Description |
|:---|:---|:---|
| **Setup & Downloads** | `set_data_storage()`, `get_data_loc()`, `osm_download()`, `osm_install()`, `etopo_download()` | Configure persistent local data directory and download/build OSM coastline & ETOPO 2022 databases |
| **Coastlines & Bathymetry** | `osm_coast()`, `hawaii_coast()`, `mariana_coast()`, `etopo_rast()` | Crop, simplify, and project OSM coastlines and ETOPO 2022 bathymetry across any Pacific extent |
| **Pacific EEZs & Management** | `all_eez()`, `hawaii_eez()`, `mariana_eez()`, `am_samoa_eez()`, `howland_baker_eez()`, `jarvis_eez()`, `johnston_eez()`, `palmyra_kingman_eez()`, `wake_eez()`, `papahanaumokuakea()`, `pfkw_mgmt()`, `longline_exclusion()`, `cenpac()`, `mhi_region()`, `nwhi()`, `lalo()` | Bundled U.S. Pacific Island EEZs, monuments, and protected species management boundaries (`[0, 360]` EPSG:4326) |
| **State of Hawaiʻi Layers** | `hi_coast_state()`, `hi_watersheds()`, `hi_ridge_to_reef()`, `hi_full_watersheds()`, `hi_benthic_habitat()` | Bundled State of Hawaiʻi coastlines, DAR/regular watersheds, 3-mile ridge-to-reef zones, and benthic habitats |
| **Spatial & Grid Helpers** | `st_expand()`, `st_bbox_list()`, `st_union_list()`, `st_not_within()`, `hex_size()`, `st_divide_poly()`, `st_partition_by_inner_polygons()`, `st_check_lon()`, `st_overlap_dateline()` | Bounding box expansion, hexagonal grid sizing, spatial predicates, Voronoi tessellations, and antimeridian checks |
| **Raster & CMS Oceanography** | `fetch_cms_phys_surface()`, `fetch_cms_phys_2d()`, `fetch_cms_phys_3d()`, `get_grad()`, `raster_fill()`, `raster_z()`, `bc_raster()` | Copernicus Marine Service physical oceanography downloaders and raster gradient, infill, Z-score, and Bhattacharyya overlap tools |

------------------------------------------------------------------------

## Disclaimer

<img src="logo/noaa_fisheries.png" alt="NOAA Fisheries" width="160" />

*This software package is developed and maintained by scientists at the
NOAA Fisheries Pacific Islands Fisheries Science Center and should be
considered a fundamental research communication. The recommendations and
conclusions presented here are those of the authors and this software
should not be construed as official communication by NMFS, NOAA, or the
U.S. Dept. of Commerce. In addition, reference to trade names does not
imply endorsement by the National Marine Fisheries Service, NOAA. While
the best efforts have been made to insure the highest quality, tools
such as this are under constant development and are subject to change.*
