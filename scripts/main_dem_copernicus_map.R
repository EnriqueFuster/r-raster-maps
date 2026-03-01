# Define paths ------------------------------------------------------------
STORAGE_FOLDER_PATH = "C:/Users/Usuario/Documents/data-projects/dem_physical_maps"

# Define bounding box -----------------------------------------------------
top_right_limit <- c(35.02240298753197, 39.23852788074146)
bottom_left_limit <- c(29.04080776398062, 32.09850213608791) 

# Load packages -----------------------------------------------------------
libs <- c(
  "sf","sp", "terra", 
  "ggplot2", "ggspatial", "ggnewscale",
  "dplyr", "purrr",
  "classInt",
  "rayshader"
)

invisible(lapply(libs, require, character.only = TRUE))

# Load scripts ------------------------------------------------------------
source("./scripts/get_copernicus_dem.R")


# Process bounding box -----------------------------------------------------
ext_roi <- ext(bottom_left_limit[2], top_right_limit[2], bottom_left_limit[1], top_right_limit[1])

bbox_sp <- as(
  raster::extent(
    bottom_left_limit[2], top_right_limit[2],
    bottom_left_limit[1], top_right_limit[1]
  ),
  "SpatialPolygons"
)
crs_longlat <- "+proj=longlat +ellps=WGS84 +datum=WGS84 +no_defs"
sp::proj4string(bbox_sp) <- crs_longlat


# Load elevation data -----------------------------------------------------
# elev_raster <- elevatr::get_elev_raster(locations = land_sf, z = 9, clip = "locations")
elev_raster <- download_copernicus_dem(bbox = ext_roi)
elev_df <- as.data.frame(elev_raster, xy = TRUE) %>% na.omit()
names(elev_df)[3] <- "elevation"



# Define color palette and stepped breaks ---------------------------------
topo_palette = c('#528aa9','#DCDFA0','#e3e9c7','#f4e1af','#eedfb2','#DECEA6','#cebd99','#b7a78a','#a49776','#746149')

intervals <- classIntervals(
  elev_df$elevation,
  n = length(topo_palette),
  style = "fisher"
)

steps <- c(
  min(elev_df$elevation),
  0, 50, 100, 200, 300,
  500, 700, 1000, 2000, max(elev_df$elevation)
)

intervals <- classIntervals(round(elev_df$elevation), style = "fixed", fixedBreaks = steps)
labels <- names(print(intervals, under = "<", over = ">", cutlabels = FALSE))

palette_func <- colorRampPalette(topo_palette)
elev_df$elevation_step <- cut(elev_df$elevation, intervals$brks, labels = labels, include.lowest = TRUE)

# Hydrography -------------------------------------------------------------

# sources_dir <- file.path(STORAGE_FOLDER_PATH, "sources")
# if (!dir.exists(sources_dir)) dir.create(sources_dir, recursive = TRUE)
# download_and_unzip <- function(url, dest_folder) {
#   zip_file <- file.path(dest_folder, basename(url))
#   download.file(url, zip_file, mode = "wb")
#   unzip(zip_file, exdir = dest_folder)
#   file.remove(zip_file)
# }
# 
# urls <- c(
#   "https://naturalearth.s3.amazonaws.com/10m_physical/ne_10m_lakes_pluvial.zip",
#   "https://naturalearth.s3.amazonaws.com/10m_physical/ne_10m_lakes.zip" #,            
#   # https://www.hydrosheds.org/products/hydrorivers                # Manual download
# )
# 
# for (u in urls) {
#   download_and_unzip(u, sources_dir)
# }
#  
# roi_vect = as.polygons(ext_roi)
# crs(roi_vect) <- "EPSG:4326"   # asignar CRS en terra
# roi_sf <- st_as_sf(roi_vect) 
# lakes_clipped <- st_intersection(st_make_valid(lakes_sf), roi_sf)
# pluvial_rivers_clipped = st_intersection(st_make_valid(pluvial_rivers_sf), roi_sf) 
# rivers_clipped <- st_intersection(st_make_valid(rivers_sf), st_transform(roi_sf,st_crs(rivers_sf))) %>%
#   sf::st_cast("MULTILINESTRING")

# rivers_width <- rivers_clipped %>%
#   dplyr::mutate(
#     width = as.numeric(ORD_FLOW),
#     width = dplyr::case_when(
#       width == 3 ~ 1,
#       width == 4 ~ 0.8,
#       width == 5 ~ 0.6,
#       width == 6 ~ 0.4,
#       width == 7 ~ 0.2,
#       width == 8 ~ 0.2,
#       width == 9 ~ 0.1,
#       width == 10 ~ 0.1,
#       TRUE ~ 0
#     )
#   ) %>%
#   sf::st_as_sf() 


# Terrain derivatives -----------------------------------------------------
slope <- terrain(elev_raster, "slope", unit = "radians")
aspect <- terrain(elev_raster, "aspect", unit = "radians")
hill_dirs <- c(270, 15, 60, 330)
hill_layers <- map(
  hill_dirs,
  ~ shade(
    slope,
    aspect,
    angle = 45,
    direction = .x,
    normalize = TRUE
  )
)
hill_sum <- app(rast(hill_layers), sum)
hill_sum <- sum(stack(hill_layers))
hill_sum[!is.finite(hill_sum)] <- NA
hill_df <- as.data.frame(hill_sum, xy = TRUE, na.rm = TRUE)
names(hill_df)[3] <- "hillshade"
 
# Plot --------------------------------------------------------------------
map_physical = 
  ggplot() +
  # Background
  geom_sf(data = st_as_sf(bbox_sp), fill='#baced0', color = 'transparent') +
  
  # Hillshade
  geom_raster(data = hill_df,
              aes(x, y, fill = hillshade),
              show.legend = FALSE) +
  scale_fill_distiller(palette = "Greys")+
  new_scale_fill() +
  
  # Elevation
  geom_raster(
    data = elev_df,
    aes(x = x, y = y, fill = elevation_step, color= elevation_step), 
    size = 0.01 , alpha = 0.7 
  ) + 
  scale_fill_manual(values = palette_func(length(steps))) +
  
  # Hydrography
  # new_scale_fill() +
  # # geom_sf(data = land_sf, fill='transparent', color = '#94a091', lwd =0.2 )+
  # # geom_sf(data = lakes_sf, fill='#528aa9', color = 'transparent')+
  # # geom_sf(data = st_buffer(rivers_sf, 50), fill='#528aa9', color = '#528aa9')+
  # ggnewscale::new_scale_color() +
  # geom_sf(
  #   data = rivers_width,
  #   aes(
  #     color = factor(ORD_FLOW), size = factor(width),
  #     alpha = ORD_FLOW
  #   )
  # ) +
  # scale_color_manual(
  #   name = "",
  #   values = c(
  #     "#08306b", "#08519c", "#2171b5",
  #     "#4292c6", "#6baed6", "#9ecae1",
  #     "#c6dbef", "#deebf7"
  #   )
  # ) +
  # scale_size_manual(values = c(
  #   "1"   = 1,
  #   "0.8" = 0.8,
  #   "0.6" = 0.6,
  #   "0.4" = 0.4,
  #   "0.2" = 0.2,
  #   "0.1" = 0.1,
  #   "0"   = 0
  #   )
  # ) +
  
  # Coord & theme
  coord_sf(crs = crs_longlat) +
  theme_minimal() +
  theme(
    axis.line = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    legend.position = "none",
    panel.grid = element_blank(),
    panel.background = element_rect(fill = "white", color = NA),
    panel.border = element_blank()
  ) 
 
map_physical

ggsave(file.path(STORAGE_FOLDER_PATH, 'results', 'img', 'topography_hillshade.png'),
       map_physical,
       width = 7, height = 8.5, 
       dpi = 700)

writeRaster(elev_raster,
            file = file.path(STORAGE_FOLDER_PATH, 'results', 'raster', 'topography_hillshade.tif'),
            overwrite = TRUE)
