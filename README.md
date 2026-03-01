This repository is a collection of R scripts designed for generating maps from raster and vector data. Its main purpose is to provide a modular, reusable workflow for downloading, processing, and visualizing digital elevation data (DEM) and other spatial datasets to create topographic and hydrographic maps.

> **Note:** Input data and output results are stored **outside of this repository**, defined via the `STORAGE_FOLDER_PATH` variable in `main.R`. This ensures the repository remains lightweight and version-control friendly.

---

## Setup Instructions

### 1. R and Package Requirements

- R >= 4.2
- Required packages:  
  `sf`, `sp`, `terra`, `ggplot2`, `ggspatial`, `ggnewscale`, `dplyr`, `purrr`, `classInt`, `rayshader`

### 2. Using `renv` for Reproducibility

This project uses [`renv`](https://rstudio.github.io/renv/) to manage R package dependencies. After cloning the repository, run:

```r
install.packages("renv")       # If renv is not already installed
renv::restore()                # Installs the exact package versions