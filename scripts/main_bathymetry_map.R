# ------------------------------------------------------------------------------
# Load Libraries
# ------------------------------------------------------------------------------
libs <- c("sf", "terra", "raster", "httr")
pacman::p_load(char = libs, install = FALSE)

# Load scripts  ----------------------------------------------------------------------
source("./scripts/get_copernicus_dem.R")
source("./scripts/get_copernicus_dem_parallel.R")
source("./scripts/get_gebco_dem.R")

# Define paths & parameters -----------------------------------------------------------
STORAGE_FOLDER_PROJECT <- "C:/Users/Usuario/Documents/Blender/Projects/GIS/Persian Gulf"
STORAGE_FOLDER_GENERAL_DATA <- "C:/Users/Usuario/Documents/data-projects/sources"
DIR_SOURCES   <- file.path(STORAGE_FOLDER_PROJECT, "sources")
DIR_PROCESS   <- file.path(STORAGE_FOLDER_PROJECT, "processing")
DIR_RESULTS   <- file.path(STORAGE_FOLDER_PROJECT, "results")

TARGET_CRS <- "EPSG:3395" 

# Upper-left and lower-right coordinates (WGS84)
# Doggerland
# UL <- c(61.81686934528886, -10.473841482401467)
# LR <- c(46.681452789956, 11.448537446658577)
# 
# Black Sea
# UL <- c(48.580326002663796, 22.272041943976625)
# LR <- c(37.108522050568, 48.875515683956344)  

# Persian Gulf
# UL <- c(34.59055787270722, 38.46400046142977) 
# LR <- c(11.594004323606653, 69.70723654228892)  

UL <- c(39.996814932539785, 27.616741147281274)
LR <- c(7.4425265604159, 71.18727622591454)


# Extent -----------------------------------------------------------------------
ext_roi <- ext(UL[2], LR[2], LR[1], UL[1])


# DEM --------------------------------------------------------------------------
# Load dem files ---------------------------------------------------------------
r_sea = get_gebco_dem(ext_roi = ext_roi,
                      tif_dir = file.path(STORAGE_FOLDER_GENERAL_DATA,"raster","gebco_2025_sub_ice_topo_geotiff"))
# r_land <- get_copernicus_dem(bbox = ext_roi)
r_land <- get_copernicus_dem_parallel(bbox = ext_roi)

# Project to target crs --------------------------------------------------------
r_sea_utm  <- project(r_sea,  TARGET_CRS)
r_land_utm <- project(r_land, TARGET_CRS)

# Align resolutions ------------------------------------------------------------
r_sea_resampled <- resample(r_sea_utm, r_land_utm, method = "bilinear")

# Create land/sea masks --------------------------------------------------------
r_sea_mask  <- ifel(r_land_utm <= 0, 1, NA)
r_land_mask <- ifel(r_land_utm > 0, 1, NA)
 
# Clean land DEM using mask ---------------------------------------------------- 
r_land_clean <- mask(r_land_utm, r_land_mask)

# Merge sea + land DEM ---------------------------------------------------------
dem_final <- cover(r_land_clean, r_sea_resampled)

# Fill DEM gaps using iterative focal smoothing --------------------------------
kernel <- matrix(1, 3, 3)

dem_filled <- dem_final
for (i in 1:10) {
  dem_filled <- focal(dem_filled, kernel, fun = mean, na.rm = TRUE)
}
dem_filled[is.na(dem_filled)] <- 0


# Satellite imagery ------------------------------------------------------------
r_sat    <- rast(file.path(DIR_SOURCES, "satellite/satellite.tif"))

# Project to target crs --------------------------------------------------------
bbox_poly     <- as.polygons(ext_roi, crs = TARGET_CRS)
bbox_poly_utm <- project(bbox_poly, TARGET_CRS) 

# Reproject & crop -------------------------------------------------------------
r_sat_utm   <- project(r_sat, TARGET_CRS)
r_sat_crop  <- crop(r_sat_utm, bbox_poly_utm)

# Align satellite to DEM resolution --------------------------------------------
r_sat_resampled <- resample(r_sat_crop, r_sea_utm, method = "bilinear")


# Save -------------------------------------------------------------------------
# Save workspace ---------------------------------------------------------------
save(
  r_sea_utm,
  r_land_resampled,
  coast_sf,
  coast_buffered,
  coast_utm,
  r_land_clean,
  r_sea_mask,
  dem_final,
  dem_filled,
  r_sat_resampled,
  file = file.path(DIR_PROCESS, "rasters.RData")
)

# Write rasters ----------------------------------------------------------------
writeRaster(r_land,
            file.path(DIR_PROCESS, "dem_land.tif"),
            overwrite = TRUE)

writeRaster(r_sat_resampled,
            file.path(DIR_PROCESS, "satellite.tif"),
            overwrite = TRUE)

writeRaster(r_sea_mask,
            file.path(DIR_PROCESS, "sea_mask.tif"),
            overwrite = TRUE)
