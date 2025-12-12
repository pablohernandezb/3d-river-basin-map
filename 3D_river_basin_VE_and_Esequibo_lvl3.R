

libs <- c(
  "tidyverse", "sf", "giscoR",
  "elevatr", "terra", "rayshader"
)

installed_libs <- libs %in% rownames(
  installed.packages()
)

if(any(installed_libs == F)){
  installed.packages(
    libs[!installed_libs]
  )
}

invisible(
  lapply(
    libs, library, character.only = T
  )
)

sf::sf_use_s2(F)

#### 1. Country SF ####

country_sf <- st_read("Estados_Venezuela.shp")

country_bbox <- sf::st_bbox(
  country_sf
)

#### 2. Get Rivers ####

url <- "https://data.hydrosheds.org/file/HydroRIVERS/HydroRIVERS_v10_sa_shp.zip"
destfile <- basename(url)

download.file(
  url = url,
  destfile = destfile,
  mode = "wb"
)

unzip(destfile)

filename <- list.files(
  path = "HydroRIVERS_v10_sa_shp",
  pattern = ".shp",
  full.names = T
)

print(country_bbox)

#xmin        ymin        xmax        ymax 
#-73.3817602   0.6405533 -58.1786343  12.1947044 

bbox_wkt <- "POLYGON((
    -73.3817602 0.6405533,
    -73.3817602 12.1947044,
    -58.1786343 12.1947044,
    -58.1786343 0.6405533,
    -73.3817602 0.6405533
))
"

country_rivers <- sf::st_read(
  filename,
  wkt_filter = bbox_wkt
) |>
sf::st_transform(st_crs(country_sf))

plot(sf::st_geometry(country_sf), col = "red")
plot(sf::st_geometry(country_rivers), add=T)

#### 3. Get basins ####

url <- "https://data.hydrosheds.org/file/HydroBASINS/customized_with_lakes/hybas_lake_sa_lev03_v1c.zip"
destfile <- basename(url)

download.file(
  url = url,
  destfile = destfile,
  mode = "wb"
)

unzip(destfile)

list.files()

country_basin <- sf::st_read(
  "hybas_lake_sa_lev03_v1c.shp"
) |>
sf::st_transform(st_crs(country_sf)) |> 
sf::st_intersection(country_sf) |>
  dplyr::select(HYBAS_ID)

country_basin

#### 4. Clip rivers to basins ####

country_river_basin <- sf::st_intersection(
  country_rivers,
  country_basin
)

unique(country_river_basin$HYBAS_ID)

#### 5. Color Palette ####

palette <- hcl.colors(
  n = 6,
  palette = "Dark 3"
) |>
sample()

pal <- colorRampPalette(
  palette
)(6)

names(pal) <- unique(
  country_river_basin$HYBAS_ID
)

pale <- as.data.frame(
  pal
) |>
tibble::rownames_to_column(
  "HYBAS_ID"
) |>
dplyr::mutate(
  HYBAS_ID = as.numeric(HYBAS_ID)
)

country_river_basin_pal <- country_river_basin |>
  dplyr::left_join(
    pale,
    by = "HYBAS_ID"
  )

crs_country <- "+proj=longlat +ellps=intl +towgs84=-270.933,115.599,-360.226,-5.266,-1.238,2.381,-5.109 +no_defs +type=crs"

country_basin_pal <- sf::st_transform(
  country_basin,
  crs = crs_country
) |>
  dplyr::mutate(
    HYBAS_ID = as.factor(HYBAS_ID)
  )

#### 6. Width ####

unique(country_river_basin_pal$ORD_FLOW)

country_river_width <- country_river_basin_pal |>
  dplyr::mutate(
    width = as.numeric(
      ORD_FLOW
    ),
    width = dplyr::case_when(
      width == 2 ~ 8,
      width == 3 ~ 6,
      width == 4 ~ 4,
      width == 5 ~ 2,
      width == 6 ~ 1,
      width == 7 ~ 0.5,
      width == 8 ~ 0.25,
      width == 9 ~ 0.125,
      width == 10 ~ 0.0625,
      TRUE ~ 0
    )
  ) |>
  sf::st_as_sf() |>
  sf::st_transform(crs = crs_country)

#### 7. DEM ####

elevation_raster <- elevatr::get_elev_raster(
  locations = country_sf,
  z = 6, clip = "locations"
) |>
  terra::rast() |>
  terra::project(crs_country)

elevation_matrix <- rayshader::raster_to_matrix(
  elevation_raster
)

#### 8. Render Scene ####

h <- nrow(elevation_raster)
w <- ncol(elevation_raster)

elevation_matrix |>
  rayshader::height_shade(
    texture = colorRampPalette(
      c(
        "grey90",
        "grey60"
      )
    )(256)
  ) |>
  rayshader::add_overlay(
    rayshader::generate_polygon_overlay(
      geometry = country_basin_pal,
      extent = elevation_raster,
      heightmap = elevation_matrix,
      linecolor = pal,
      palette = pal,
      data_column_fill = "HYBAS_ID"
    ), alphalayer = .6
  ) |>
  rayshader::add_overlay(
    rayshader::generate_line_overlay(
      geometry = country_river_width,
      extent = elevation_raster,
      heightmap = elevation_matrix,
      color = country_river_width$pal,
      linewidth = country_river_width$width,
      data_column_width = "width"
    ), alphalayer = 1
  ) |>
  rayshader::plot_3d(
    elevation_matrix,
    zscale = 40,
    solid = F,
    shadow = F,
    background = "gray10",
    windowsize = c(w/2,h/2),
    zoom = .5,
    phi = 89,
    theta = 0
  )

rayshader::render_camera(
  zoom = .8
)

#### 9. Render Scene ####

u <- "https://dl.polyhaven.org/file/ph-assets/HDRIs/hdr/4k/limpopo_golf_course_4k.hdr"

download.file(
  url = u,
  destfile= basename(u),
  mode = "wb"
)

rayshader::render_highquality(
  filename = "venezuela-3d-river-basins-lvl3.png",
  preview = T,
  light = F,
  #lightdirection = 225,         # azimuth (where the sun comes from, in degrees)
  #lightaltitude = 75,           # height above horizon (0 = side, 90 = top-down)
  #lightintensity = 600,
  environment_light = basename(u),
  rotate_env = 0,
  intensity_env = .85,
  interactive = F,
  parallel = T,
  width = w*1.85,
  height = h*1.85
)