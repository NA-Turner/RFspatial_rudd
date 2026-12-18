## --------------------------------------------------------------#
## Script name: script00-01_load_packages.R
##
## Purpose of script:
##    Single place to load all packages used in the project.
##    Core packages are attached with library(). Packages used in only
##    one or two places are called with pkg::fn() in those scripts and
##    listed here as a reference, so they are not attached by default.
##


### Core packages (attached)
#----------------------------#
suppressPackageStartupMessages({
  library(tidyverse)   # dplyr, tidyr, readr, purrr, ggplot2, lubridate, stringr
  library(data.table)
  library(sf)
  library(terra)
  library(here)
  library(readxl)
  library(patchwork)
  library(ranger)
})

### Modelling (attached when needed by modelling scripts)
#----------------------------#
# mlr, iml, tmap, raster, ggmap, openair, spatialRF
# Load these in the specific script with library() or pkg::fn().
# Note: raster and plyr mask dplyr/tidyr functions, so avoid attaching them globally.

### Source project helper functions
#----------------------------#
helper_file <- here::here("02_scripts", "01_functions", "function01-01_helper_functions.R")
if (file.exists(helper_file)) {
  source(helper_file)
} else {
  message("Helper file not found: ", helper_file)
}

### Adjust settings
#----------------------------#
theme_set(theme_classic())
plots <- list()



