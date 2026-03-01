download_copernicus_dem <- function(bbox) {
  require(terra)
  require(httr)
  
  # Extract bounding box coordinates
  lon_min <- bbox[1]
  lon_max <- bbox[2]
  lat_min <- bbox[3]
  lat_max <- bbox[4]
  
  # Compute required tile indices (1° x 1° tiles)
  lon_tiles <- floor(lon_min):ceiling(lon_max)
  lat_tiles <- floor(lat_min):ceiling(lat_max)
  
  cat(sprintf(
    "Required tiles: %d (lon) x %d (lat) = %d tiles\n",
    length(lon_tiles), length(lat_tiles),
    length(lon_tiles) * length(lat_tiles)
  ))
  
  # Prepare list to store downloaded rasters
  rasters_list <- list()
  counter <- 0
  total_tiles <- length(lon_tiles) * length(lat_tiles)
  
  for (lat in lat_tiles) {
    for (lon in lon_tiles) {
      counter <- counter + 1
      
      # Tile name formatting (Copernicus convention)
      lat_str <- sprintf("%s%02d_00", ifelse(lat >= 0, "N", "S"), abs(lat))
      lon_str <- sprintf("%s%03d_00", ifelse(lon >= 0, "E", "W"), abs(lon))
      
      tile_name <- sprintf("Copernicus_DSM_COG_10_%s_%s_DEM", lat_str, lon_str)
      
      # Public HTTPS path
      url <- sprintf(
        "https://copernicus-dem-30m.s3.amazonaws.com/%s/%s.tif",
        tile_name, tile_name
      )
      
      temp_file <- tempfile(fileext = ".tif")
      
      cat(sprintf("[%d/%d] Downloading tile: %s ... ",
                  counter, total_tiles, tile_name))
      
      # Try downloading file
      tryCatch({
        response <- GET(url, write_disk(temp_file, overwrite = TRUE), progress())
        
        if (status_code(response) == 200) {
          r <- rast(temp_file)
          rasters_list[[length(rasters_list) + 1]] <- r
          cat("✅\n")
        } else {
          cat(sprintf("❌ (HTTP %d)\n", status_code(response)))
        }
        
      }, error = function(e) {
        cat(sprintf("❌ (Error: %s)\n", e$message))
      })
      
      Sys.sleep(0.5)
    }
  }
  
  # If at least one tile was downloaded successfully
  if (length(rasters_list) > 0) {
    cat("\nMerging downloaded tiles...\n")
    
    dem_full <-
      if (length(rasters_list) == 1) rasters_list[[1]]
    else do.call(merge, rasters_list)
    
    cat("Clipping to bounding box...\n")
    
    # Clip to original bbox
    dem_clipped <- crop(dem_full, ext(lon_min, lon_max, lat_min, lat_max))
    
    return(dem_clipped)
  } else {
    cat("❌ No tiles could be downloaded.\n")
    return(NULL)
  }
}