get_gebco_dem <- function(ext_roi,
                          tif_dir = "C:/Users/Usuario/Documents/data-projects/maps/raster/gebco_2025_sub_ice_topo_geotiff") {
  
  xmin <- ext_roi[1]
  xmax <- ext_roi[2]
  ymin <- ext_roi[3]
  ymax <- ext_roi[4]
  
  tif_files <- list.files(tif_dir, pattern = "\\.tif$", full.names = TRUE)
  
  parse_tile_extent <- function(filepath) {
    fname <- basename(filepath)
    list(
      n = as.numeric(sub(".*_n([\\-0-9.]+)_s.*",  "\\1", fname, perl = TRUE)),
      s = as.numeric(sub(".*_s([\\-0-9.]+)_w.*",  "\\1", fname, perl = TRUE)),
      w = as.numeric(sub(".*_w([\\-0-9.]+)_e.*",  "\\1", fname, perl = TRUE)),
      e = as.numeric(sub(".*_e([\\-0-9.]+)\\.tif", "\\1", fname, perl = TRUE))
    )
  }
  
  matching_files <- Filter(function(f) {
    e <- parse_tile_extent(f)
    !(e$e <= xmin | e$w >= xmax | e$n <= ymin | e$s >= ymax)
  }, tif_files)
  
  if (length(matching_files) == 0) stop("No tiles found covering the given bounding box.")
  
  r <- if (length(matching_files) == 1) {
    rast(matching_files)
  } else {
    do.call(mosaic, lapply(matching_files, rast))
  }
  
  crop(r, ext_roi)
}