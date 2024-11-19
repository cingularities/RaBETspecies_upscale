#Script written by Cynthia L. Norton, University of Arizona
#metrics on a segmented point cloud 
#https://rdrr.io/github/bi0m3trics/spanner/man/eigen_metrics.html


Packages <- c('RCSF','dbscan','terra','raster','stars','viridis','RANN','fields','VoxR','remotes','readxl',"dplR","dplyr","tidyr", "lidR",   "sf","tibble","ggplot2","tidyverse")
#lapply(Packages, install.packages, character.only = TRUE)
lapply(Packages, library, character.only = TRUE)

#library('rTLS')
#library(TreeLS)
#library(tidyverse)
#install.packages("RCSF")
setwd("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/")
gc()
options(scipen = 100, digits = 4)
##raster metrics mosaic
##CHM for loop
output_folder <- "//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/outputs/lidar metrics/"

##raster metrics mosaic
##CHM for loop
##segmentatiomn if needed
#skyscope_WGEW_ALS = readLAS('//snow/projects/RaBET_CLN/RaBET_upscale/Files/RaBET_WGER_2022_ARS/Tombstone, AZ Project/Lidar Tiles/USDA-Tombstone, AZ WGS84 UTM12N_m_B2.las')
#UA_WGEW_UAV = readLAS("//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_UAV/WGEW_UAV.las")
#skyscope_WGEW_rgb<-list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/RaBET_WGER_2022_ARS/Tombstone, AZ Project/4-Band Ortho Tiles',pattern="*.tif$", full.names=TRUE)


#UAV_points_MtB = readLAS('//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/data/NorthAmerica Data/Mt.Bigelow_lidarFlight/Mt_Bigelow_2022_Final.las')
#limbs = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/foliage/',pattern="*.las$", full.names=TRUE)


#USGS_MtB = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/USGS_ARIZONA/bigelow/',pattern="*.laz$", full.names=TRUE)
#USGS_WGEW = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/USGS_ARIZONA/walnutgultch/',pattern="*.laz$", full.names=TRUE)
USGS_ONAQ = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/data/LiDAR/',pattern="*.laz$", full.names=TRUE)
USGS_MOAB = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Utah/MOABsite/data/LiDAR/',pattern="*.laz$", full.names=TRUE)

#Function to process each LAS file
process_lidar_file <- function(file) {
  # Read the LAS file
  las <- lidR::readLAS("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/data/LiDAR/USGS_LPC_UT_Central_QL2_2018_12TUK6644_LAS_2019.laz")

  las_classify <- classify_ground(las, algorithm = csf(sloop_smooth = TRUE, class_threshold = 1, cloth_resolution = 1, rigidness = 2))
  
  # Filter ground and tree points
  las_ground <- filter_poi(las_classify, Classification == 2)
  las_tree <- filter_poi(las_classify, Classification != 2)
  
  # Generate DTM
  las_DTM <- grid_terrain(las_ground, res = 1, algorithm = knnidw(k = 10, p = 2))
  
  # Normalize height
  las_normalized_height <- normalize_height(las_classify, algorithm = las_DTM)
  
  # Filter AGL points
  las_AGL_clean <- filter_poi(las_normalized_height, Z >= 0.1, Z <= 40)
  
  # Create CHM
  las_CHM <- rasterize_canopy(las_normalized_height, res = 1)
  
  # Locate tree tops
  las_ttops <- locate_trees(las_CHM, lmf(5))
  
  # Segment trees
  las_segmented <- segment_trees(las_AGL_clean, dalponte2016(las_CHM, las_ttops))
  
  # Calculate metrics
  eigm <- pixel_metrics(las_segmented, .stdshapemetrics, 1)
  metrics <- pixel_metrics(las_segmented, .stdmetrics, 1)
  gapFrac <- pixel_metrics(las_segmented, func = gap_fraction_profile(max(Z)), res = 1)
  vci <- pixel_metrics(las_segmented, func = VCI(Z, by = 1, zmax = 20), res = 1)
  
  simplified_crs <- "EPSG:32612" # NAD83 / UTM zone 12N
  terra::crs(las_CHM) <-  simplified_crs
  terra::crs(vci) <-  simplified_crs
  terra::crs(metrics) <-  simplified_crs
  terra::crs(eigm) <-  simplified_crs
  terra::crs(gapFrac) <-  simplified_crs
  # Export metrics as TIFF files
  file_base <- tools::file_path_sans_ext(basename(file))
  
  terra::writeRaster(eigm, file.path(output_folder, paste0( "eigm_111424_",file_base,'.tif')), overwrite = TRUE)
  terra::writeRaster(metrics, file.path(output_folder, paste0("metrics_111424_",file_base, '.tif')), overwrite = TRUE)
  terra::writeRaster(gapFrac, file.path(output_folder, paste0("gapFrac_111424_",file_base, '.tif')), overwrite = TRUE)
  terra::writeRaster(vci, file.path(output_folder, paste0("vci_111424_",file_base,'.tif' )), overwrite = TRUE)
  terra::writeRaster(las_CHM, file.path(output_folder, paste0("CHM_111424_",file_base, '.tif')), overwrite = TRUE)
}

lapply(USGS_ONAQ, process_lidar_file)



##merge metrics
CHM <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Utah/outputs/lidar metrics/CHM/", pattern = ".tif$", full.names = TRUE)
CHM <- lapply(CHM, rast)
CHM_list <- sprc(CHM)
CHM_merge <- merge(CHM_list)
terra::writeRaster(CHM_merge,
            file= "CHM_onaq_080524.tif",
            overwrite=TRUE)

vci <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Utah/outputs/lidar metrics/vci/", pattern = ".tif$", full.names = TRUE)
vci <- lapply(vci, rast)
vci_list <- sprc(vci)
vci_merge <- merge(vci_list)
terra::writeRaster(vci_merge,
                   file= "vci_onaq_080524.tif",
                   overwrite=TRUE)
gc()
metrics <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Utah/outputs/lidar metrics/metrics/", pattern = ".tif$", full.names = TRUE)
metrics <- lapply(metrics, rast)
metrics_list <- sprc(metrics)
metrics_merge <- merge(metrics_list)
# Using stars package
metrics_merge <- st_as_stars(metrics_merge)
write_stars(metrics_merge, "metrics_onaq_080524.tif", options = "INTERLEAVE=BAND")
gc()

eigm <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Utah/outputs/lidar metrics/eigm/", pattern = ".tif$", full.names = TRUE)
eigm <- lapply(eigm, rast)
eigm_list <- sprc(eigm)
eigm_merge <- merge(eigm_list)
eigm_merge <- st_as_stars(eigm_merge)
write_stars(eigm_merge, "eigm_onaq_080524.tif", options = "INTERLEAVE=BAND")

gc()
gapFrac <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Utah/outputs/lidar metrics/gapFrac/", pattern = ".tif$", full.names = TRUE)
gapFrac <- lapply(gapFrac, rast)
gapFrac_list <- sprc(gapFrac)
gapFrac_merge <- merge(gapFrac_list)
gapFrac_merge <- st_as_stars(gapFrac_merge)
write_stars(gapFrac_merge, "gapFrac_onaq_080524.tif", options = "INTERLEAVE=BAND")


