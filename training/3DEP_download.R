#Code written by Cynthia L. Norton, Univserity of Arizona, 2021 
# load the raster and rgdal libraries
library(tidyverse)
library(dplyr)
library(exactextractr)
library(sf)
library(tidyr)
library(terra)
#install.packages("EBIimage")
library(tibble)
library(reshape2)
library(ggplot2)
library(ExtractTrainData)
library(rLiDAR)
library(lidR)
#loadlibraries
library(doParallel)
library(foreach)
library("ForestTools")
#Install.packages('ForestTools')
#library(ggplot)

setwd("//snow/projects/RaBET_CLN/RaBET_upscale/Utah")
options(scipen = 100, digits = 4)

###DOWNLOADING 3DEP LAZ FILES
# Path to the text file with URLs
urls_file <- "//snow/projects/RaBET_CLN/RaBET_upscale/Utah/MOABsite/data/3DEP.txt"

# Directory to save files
save_dir <- "//snow/projects/RaBET_CLN/RaBET_upscale/Utah/MOABsite/data/LiDAR"

# Read URLs from the text file
urls <- readLines(urls_file)
options(timeout=500)

# Function to download files
download_laz <- function(url, dest_dir) {
  file_name <- basename(url)
  dest_file <- file.path(dest_dir, file_name)
  download.file(url, dest_file, mode = "wb")
}

# Download all files
for (url in urls) {
  download_laz(url, save_dir)
}

# Optional: Check the files
list.files(save_dir)

warnings()
