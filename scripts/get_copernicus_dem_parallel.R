get_copernicus_dem_parallel <- function(bbox, n_workers = NULL) {
  require(terra)
  require(httr)
  require(future)
  require(furrr)
  
  lon_min <- bbox[1]; lon_max <- bbox[2]
  lat_min <- bbox[3]; lat_max <- bbox[4]
  
  lon_tiles <- floor(lon_min):ceiling(lon_max)
  lat_tiles <- floor(lat_min):ceiling(lat_max)
  
  # Build full tile grid as a dataframe
  tile_grid <- expand.grid(lon = lon_tiles, lat = lat_tiles)
  total_tiles <- nrow(tile_grid)
  
  cat(sprintf(
    "Required tiles: %d (lon) x %d (lat) = %d tiles\n",
    length(lon_tiles), length(lat_tiles), total_tiles
  ))
  
  # Auto-detect workers: cap at tile count and leave 1 core free
  if (is.null(n_workers)) {
    n_workers <- min(total_tiles, max(1, parallel::detectCores() - 1))
  }
  cat(sprintf("Downloading with %d parallel workers...\n", n_workers))
  
  # Set up parallel plan (multisession works on all OS)
  plan(multisession, workers = n_workers)
  on.exit(plan(sequential), add = TRUE)  # always restore on exit
  
  # Download function for a single tile
  download_tile <- function(lon, lat, idx, total) {
    lat_str  <- sprintf("%s%02d_00", ifelse(lat >= 0, "N", "S"), abs(lat))
    lon_str  <- sprintf("%s%03d_00", ifelse(lon >= 0, "E", "W"), abs(lon))
    tile_name <- sprintf("Copernicus_DSM_COG_10_%s_%s_DEM", lat_str, lon_str)
    url <- sprintf(
      "https://copernicus-dem-30m.s3.amazonaws.com/%s/%s.tif",
      tile_name, tile_name
    )
    temp_file <- tempfile(fileext = ".tif")
    
    tryCatch({
      response <- httr::GET(url, httr::write_disk(temp_file, overwrite = TRUE))
      if (httr::status_code(response) == 200) {
        list(status = "ok", path = temp_file, tile = tile_name)
      } else {
        list(status = "fail", path = NULL,
             tile = tile_name, reason = paste("HTTP", httr::status_code(response)))
      }
    }, error = function(e) {
      list(status = "error", path = NULL, tile = tile_name, reason = e$message)
    })
  }
  
  # Run downloads in parallel (progress bar included)
  results <- furrr::future_map2(
    tile_grid$lon,
    tile_grid$lat,
    ~ download_tile(.x, .y),
    .options = furrr::furrr_options(seed = NULL),
    .progress = TRUE
  )
  
  # Report results
  statuses <- sapply(results, `[[`, "status")
  cat(sprintf(
    "\nDownload complete: %d succeeded, %d failed\n",
    sum(statuses == "ok"), sum(statuses != "ok")
  ))
  failed <- results[statuses != "ok"]
  if (length(failed) > 0) {
    cat("Failed tiles:\n")
    for (f in failed) cat(sprintf("  - %s: %s\n", f$tile, f$reason))
  }
  
  # Load successful rasters
  ok_paths <- Filter(Negate(is.null), lapply(results[statuses == "ok"], `[[`, "path"))
  
  if (length(ok_paths) == 0) {
    cat("❌ No tiles downloaded successfully.\n")
    return(NULL)
  }
  
  cat("Merging tiles...\n")
  rasters_list <- lapply(ok_paths, terra::rast)
  
  dem_full <-
    if (length(rasters_list) == 1) rasters_list[[1]]
  else terra::merge(terra::sprc(rasters_list))
  
  cat("Clipping to bounding box...\n")
  dem_clipped <- terra::crop(dem_full, terra::ext(lon_min, lon_max, lat_min, lat_max))
  
  return(dem_clipped)
}