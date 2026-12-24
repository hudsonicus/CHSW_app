##==================== Shiny App for Chimney swifts ============================
#======================= Camille B?gin Marchand ================================
# First version created May 31st 2022 ==========================================
# Version 2024

# install packages if needed

list.of.packages <- c("sf", "dplyr", "readxl", "ggplot2", "plotly", "scales", "shiny", "leaflet")
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

# packages
library(sf)
library(dplyr)
library(readxl)
library(ggplot2)
library(plotly)
library(scales)
library(shiny)
library(leaflet)
library(lubridate)
library(shiny)
library(conflicted)
library(readr)
library(bslib)
library(tidyverse)
library(shinythemes)

# clear working environment to release memory
rm(list = ls())
source("validate.R")

# load data that have been previsouly listed
daily_by_id <- readRDS("daily_by_id.rds")
runs_by_id <- readRDS("runs_by_id.rds")
sig_by_id <- readRDS("sig_by_id.rds")
station_geometry <- readRDS("station_geometry.rds")
roostsites <- st_read("dortoir_shiny.shp")

# Define the custom icon
custom_icon <- makeIcon(
  iconUrl = "Image_dortoir.png",
  iconWidth = 10, iconHeight = 20,
  iconAnchorX = 5, iconAnchorY = 5, # Point of the icon corresponding to marker's location
  #shadowUrl = "https://leafletjs.com",
  #shadowWidth = 50, shadowHeight = 64,
  #shadowAnchorX = 4, shadowAnchorY = 62
)

# create a vector for dates and tags ID
date_ranges <- lapply(daily_by_id, function(x) {
  c(
    min = as.Date(min(x$date, na.rm = TRUE), origin = "1970-01-01"),
    max = as.Date(max(x$date, na.rm = TRUE), origin = "1970-01-01")
  )
})

# select unique tag ID for the app
tags <- c(158, 184, 192, 261)


# variable choices for the heatmap 
choices1 <- c("n_hits", "tot_time"#, "ratio_hitnrun", "mean_max_sig"
              )

# variable choices for the timeline
# choices2 <- c("n_hits_run", "max_sig_run")

# Scale 0-1
# scale01 <- function(x) {
#   
#   rng <- range(x, na.rm = TRUE)
#   
#   if (!all(is.finite(rng)) || diff(rng) == 0) {
#     return(rep(1, length(x)))
#   }
#   
#   (x - rng[1]) / diff(rng)
# }
