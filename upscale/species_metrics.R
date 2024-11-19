#Script written by Cynthia L. Norton, University of Arizona
#metrics on a segmented point cloud 
#https://rdrr.io/github/bi0m3trics/spanner/man/eigen_metrics.html


Packages <- c('RCSF','dbscan','terra','raster','viridis','RANN','fields','VoxR','remotes','readxl',"dplR","dplyr","tidyr", "lidR",   "sf","tibble","ggplot2","tidyverse")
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
output_folder <- "//snow/projects/RaBET_CLN/RaBET_upscale/Utah/data/LiDAR"

##raster metrics mosaic
##CHM for loop
##segmentatiomn if needed
USDA_WGEW_ALS = readLAS('//snow/projects/RaBET_CLN/RaBET_upscale/Files/RaBET_WGER_2022_ARS/Tombstone, AZ Project/Lidar Tiles/USDA-Tombstone, AZ WGS84 UTM12N_m_B2.las')
UA_WGEW_UAV = readLAS("//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_UAV/WGEW_UAV.las")
#USDA_WGEW_rgb<-list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/RaBET_WGER_2022_ARS/Tombstone, AZ Project/4-Band Ortho Tiles',pattern="*.tif$", full.names=TRUE)


#UAV_points_MtB = readLAS('//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/data/NorthAmerica Data/Mt.Bigelow_lidarFlight/Mt_Bigelow_2022_Final.las')
#limbs = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/foliage/',pattern="*.las$", full.names=TRUE)


#USGS_MtB = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/USGS_ARIZONA/bigelow/',pattern="*.laz$", full.names=TRUE)
#USGS_WGEW = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/USGS_ARIZONA/walnutgultch/',pattern="*.laz$", full.names=TRUE)
USGS_ONAQ = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Utah/data/LiDAR/',pattern="*.laz$", full.names=TRUE)

#USDA_WGEW<- readLAS(USDA_WGEW[[6]])
#USGS_MtB<- readLAS(USGS_MtB[[1]])
USGS_ONAQ<- readLAS(USGS_ONAQ[[1]])
plot(USGS_ONAQ)

USDA_WGEW_ALS_clip = clip_circle(USDA_WGEW_ALS, 597169.59, 3511714.27, 30)
UA_WGEW_UAV_clip = clip_circle(UA_WGEW_UAV, 597169.59, 3511714.27, 30)
gc()
###USDA WGEW
##writeLAS(MBA_points_voxel, "//snow/projects/Babst_Lidar_treering/payson_thinned.las")
USDA_WGEW_classify = lidR::classify_ground(USDA_WGEW_ALS, algorithm = csf(sloop_smooth = TRUE, class_threshold = 0.1, cloth_resolution =  0.5, rigidness = 2))
USDA_WGEW_ground = filter_poi(USDA_WGEW_classify, Classification == 2)
USDA_WGEW_tree = filter_poi(USDA_WGEW_classify, Classification != 2)
USDA_WGEW_DTM = grid_terrain(USDA_WGEW_ground, res = 0.5, algorithm = knnidw(k = 10, p = 2))
USDA_WGEW_normalized_height = lidR::normalize_height(las = USDA_WGEW_classify, algorithm = USDA_WGEW_DTM)
USDA_WGEW_AGL_clean = filter_poi(USDA_WGEW_normalized_height, Z >= 0.1, Z <= 40)
USDA_WGEW_CHM = lidR::rasterize_canopy(USDA_WGEW_normalized_height, res = 0.5)
USDA_WGEW_ttops <- locate_trees(USDA_WGEW_CHM, lmf(5))
USDA_WGEW_segmented <- segment_trees(USDA_WGEW_AGL_clean, dalponte2016(USDA_WGEW_CHM, USDA_WGEW_ttops)) # segment point cloud
writeLAS(USDA_WGEW_segmented, 'USDA_WGEW_segmented_full.las')
gc()


###metrics for lead, wood and all tree
UAV_WGEW_segmented<-lidR::readLAS("//snow/projects/RaBET_CLN/RaBET_upscale/Files/foliage/UAV_WGEW_segmented.las")
USDA_WGEW_segmented<-lidR::readLAS("//snow/projects/RaBET_CLN/RaBET_upscale/Files/foliage/USDA_WGEW_segmented.las")
UAV_WGEW_CHM = lidR::rasterize_canopy(UAV_WGEW_segmented, res = 1)
lidR::plot(UAV_WGEW_segmented, color="treeID")
lidR::plot(USDA_WGEW_segmented, color="treeID")

###UAV WGEW
##writeLAS(MBA_points_voxel, "//snow/projects/Babst_Lidar_treering/payson_thinned.las")
UAV_WGEW_classify = lidR::classify_ground(UA_WGEW_UAV, algorithm = csf(sloop_smooth = TRUE, class_threshold = 0.1, cloth_resolution =  0.1, rigidness = 2))
UAV_WGEW_ground = filter_poi(UAV_WGEW_classify, Classification == 2)
UAV_WGEW_tree = filter_poi(UAV_WGEW_classify, Classification != 2)
UAV_WGEW_DTM = grid_terrain(UAV_WGEW_classify, res = 0.5, algorithm = knnidw(k = 10, p = 2))
UAV_WGEW_normalized_height = lidR::normalize_height(las = UAV_WGEW_classify, algorithm = UAV_WGEW_DTM)
UAV_WGEW_AGL_clean = filter_poi(UAV_WGEW_normalized_height, Z >= 0.1, Z <= 40)
UAV_WGEW_CHM = lidR::rasterize_canopy(UAV_WGEW_normalized_height, res = 0.5)
UAV_WGEW_ttops <- locate_trees(UAV_WGEW_CHM, lmf(5))
UAV_WGEW_segmented <- segment_trees(UAV_WGEW_AGL_clean, dalponte2016(UAV_WGEW_CHM, UAV_WGEW_ttops)) # segment point cloud
writeLAS(UAV_WGEW_segmented, 'UAV_WGEW_segmented_full.las')



###UAV MtB
##writeLAS(MBA_points_voxel, "//snow/projects/Babst_Lidar_treering/payson_thinned.las")
#UA_MtB_classify = lidR::classify_ground(UAV_points_MtB, algorithm = csf(sloop_smooth = TRUE, class_threshold = 0.1, cloth_resolution =  0.5, rigidness = 2))
#UA_MtB_ground = filter_poi(UA_MtB_classify, Classification == 2)
#UA_MtB_tree = filter_poi(UA_MtB_classify, Classification != 2)
#UA_MtB_DTM = grid_terrain(UA_MtB_ground, res = 0.5, algorithm = knnidw(k = 10, p = 2))
#UA_MtB_normalized_height = lidR::normalize_height(las = UA_MtB_classify, algorithm = UA_MtB_DTM)
#UA_MtB_AGL_clean = filter_poi(UA_MtB_normalized_height, Z >= 0.1, Z <= 40)
#UA_MtB_CHM = lidR::rasterize_canopy(UA_MtB_normalized_height, res = 0.5)
#crs(UA_MtB_CHM) <- crs(USGS_bigelow_las)
#plot(UA_MtB_CHM)
#crs(UA_MtB_CHM)



#Function to process each LAS file
process_lidar_file <- function(file) {
  # Read the LAS file
  las <- readLAS(file)
  if (is.empty(las)) {
    warning(paste("Empty LAS file:", file))
    return(NULL)
  }
  
  # Classify ground points
  las_classify <- classify_ground(las, algorithm = csf(sloop_smooth = TRUE, class_threshold = 1, cloth_resolution = 1, rigidness = 2))
  
  # Filter ground and tree points
  las_ground <- filter_poi(las_classify, Classification == 2)
  las_tree <- filter_poi(las_classify, Classification != 2)
  
  # Generate DTM
  las_DTM <- grid_terrain(las_ground, res = 0.5, algorithm = knnidw(k = 10, p = 2))
  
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
  
  # Export metrics as TIFF files
  file_base <- tools::file_path_sans_ext(basename(file))
  
  terra::writeRaster(eigm, file.path(output_folder, paste0(file_base, "_eigm.tif")), overwrite = TRUE)
  terra::writeRaster(metrics, file.path(output_folder, paste0(file_base, "_metrics.tif")), overwrite = TRUE)
  terra::writeRaster(gapFrac, file.path(output_folder, paste0(file_base, "_gapFrac.tif")), overwrite = TRUE)
  terra::writeRaster(vci, file.path(output_folder, paste0(file_base, "_vci.tif")), overwrite = TRUE)
  terra::writeRaster(las_CHM, file.path(output_folder, paste0(file_base, "_CHM.tif")), overwrite = TRUE)
}

lapply(USGS_ONAQ, process_lidar_file)





































############IRIS################
library(lidR)
library(gstat)
library(terra)

metrics_df <- data.frame(PlotID = character(), Year = character(), easting = numeric(), northing = numeric(), mean.max.canopy.ht.aop = numeric(), max.canopy.ht.aop = numeric(), rumple.aop = numeric(), deepgaps.aop = numeric(), deepgap.fraction.aop = numeric(),cover.fraction.aop = numeric(), top.rugosity.aop = numeric(), vert.sd.aop = numeric(), sd.sd.aop = numeric(), entropy.aop = numeric(), GFP.AOP.aop = numeric(), VAI.AOP.aop = numeric(), VCI.AOP.aop = numeric(), stringsAsFactors = FALSE)

setwd("C:/Users/IER/OneDrive - University of Arizona/_Structural Diversity and Ecosystem health/R files/outputs/lidar")
getwd()

# Call values from lasoutput2_df and process each las file
lasoutput2_df <- read.csv("lasoutput2_df.csv")

for (i in 1:nrow(lasoutput2_df)) {
  Lasname <- lasoutput2_df$Lasname[i] 
  x <- lasoutput2_df$X[i]
  y <- lasoutput2_df$Y[i]
  PlotID <- lasoutput2_df$PlotID[i]
  Year <- lasoutput2_df$Year[i]
  
  ##start
  data.40m <- readLAS(Lasname)
  
  #GENERATE CANOPY HEIGHT MODEL (CHM) (i.e. a 1 m2 raster grid of 
  #vegetations heights)
  #res argument specifies pixel size in meters and dsmtin is 
  #for raster interpolation
  chm <- grid_canopy(data.40m, res = 1, dsmtin())  
  
  #visualize CHM
  plot(chm, main=Lasname)
  writeRaster(chm, file=paste0(PlotID, "_", Year, "_CHM"), format="GTiff", overwrite=TRUE)
  
  #MEAN OUTER CANOPY HEIGHT (MOCH)
  #calculate MOCH, the mean CHM height value
  mean.max.canopy.ht <- mean(chm@data@values, na.rm = TRUE) 
  
  #MAX CANOPY HEIGHT
  #calculate HMAX, the maximum CHM height value
  max.canopy.ht <- max(chm@data@values, na.rm=TRUE) 
  
  #RUMPLE
  #calculate rumple, a ratio of outer canopy surface area to 
  #ground surface area (1600 m^2)
  rumple <- rumple_index(chm) 
  
  #TOP RUGOSITY
  #top rugosity, the standard deviation of pixel values in chm and 
  #is a measure of outer canopy roughness
  top.rugosity <- sd(chm@data@values, na.rm = TRUE) 
  
  #DEEP GAPS & DEEP GAP FRACTION
  #number of cells in raster (also area in m2)

    chm.0 <- chm
  chm.0[is.na(chm.0)] <- 0 #replace NAs with zeros in CHM
  #create variable for the number of deep gaps, 1 m^2 canopy gaps
  zeros <- which(chm.0@data@values == 0) 
  deepgaps <- length(zeros) #number of deep gaps
  #deep gap fraction, the number of deep gaps in the chm relative 
  #to total number of chm pixels
  deepgap.fraction <- deepgaps/cells 
  
  #COVER FRACTION
  #cover fraction, the inverse of deep gap fraction
  cover.fraction <- 1 - deepgap.fraction 
  
  #HEIGHT SD
  #height SD, the standard deviation of height values for all points
  #in the plot point cloud
  vert.sd <- cloud_metrics(data.40m, sd(Z, na.rm = TRUE)) 
  
  #SD of VERTICAL SD of HEIGHT
  #rasterize plot point cloud and calculate the standard deviation 
  #of height values at a resolution of 1 m^2
  sd.1m2 <- grid_metrics(data.40m, sd(Z), 1)
  #standard deviation of the calculated standard deviations 
  #from previous line 
  #This is a measure of internal and external canopy complexity
  #sd.sd <- sd(sd.1m2[,3], na.rm = TRUE) # this uses only the 
  #3rd column of sd.1m2 data grid
  sd.sd <- sd(sd.1m2@data@values, na.rm = TRUE) # this uses all values
  
  #some of the next few functions won't handle NAs, so we need 
  #to filter these out of a vector of Z points
  Zs <- data.40m@data$Z
  Zs <- Zs[!is.na(Zs)]
  
  #ENTROPY 
  #entropy, quantifies diversity & evenness of point cloud heights 
  #by = 1 partitions point cloud in 1 m tall horizontal slices 
  #ranges from 0-1, with 1 being more evenly distributed points 
  #across the 1 m tall slices 
  entro <- entropy(Zs, by = 1) 
  
  #GAP FRACTION PROFILE 
  #gap fraction profile, assesses the distribution of gaps in the 
  #canopy volume 
  #dz = 1 partitions point cloud in 1 m horizontal slices 
  #z0 is set to a reasonable height based on the age and height of 
  #the study sites 
  #z0 measures the bottom limit of the gap profile 
  #(note this is still above the z_val floor initially set)
  gap_frac <- gap_fraction_profile(Zs, dz = 1, z0=1) 
  #defines gap fraction profile as the average gap fraction in each 
  #1 m horizontal slice assessed in the previous line
  GFP.AOP <- mean(gap_frac$gf) 
  
  #VAI
  #leaf area density, assesses leaf area in the canopy volume 
  #k = 0.5 is a standard extinction coefficient for foliage 
  #dz = 1 partitions point cloud in 1 m horizontal slices 
  #z0 is set to the same height as gap fraction profile above
  LADen<-LAD(Zs, dz = 1, k=0.5, z0=1) 
  #vegetation area index, sum of leaf area density values for 
  #all horizontal slices assessed in previous line
  VAI.AOP <- sum(LADen$lad, na.rm=TRUE) 
  
  #VCI
  #vertical complexity index, fixed normalization of entropy 
  #metric calculated above
  #set zmax comfortably above maximum canopy height
  #by = 1 assesses the metric based on 1 m horizontal slices in 
  #the canopy
  VCI.AOP <- VCI(Zs, by = 1, zmax=100) 
  
  
  ## ----output-plot-metrics-------------------------------------------------------
  # append the results to dataframe
  
  metrics_df <- rbind(metrics_df, data.frame(PlotID = PlotID, Year = Year, easting = x, northing = y, mean.max.canopy.ht.aop = mean.max.canopy.ht, max.canopy.ht.aop = max.canopy.ht, rumple.aop = rumple, deepgaps.aop = deepgaps, deepgap.fraction.aop = deepgap.fraction, cover.fraction.aop = cover.fraction, top.rugosity.aop = top.rugosity, vert.sd.aop = vert.sd, sd.sd.aop = sd.sd, entropy.aop = entro, GFP.AOP.aop = GFP.AOP, VAI.AOP.aop = VAI.AOP, VCI.AOP.aop = VCI.AOP, stringsAsFactors = FALSE))
  
}

print(metrics_df)
write.csv(metrics_df, "metrics_df.csv", row.names=FALSE)

#################################################################################
###############################################################################













plan(multisession, gc = TRUE, workers = 18)
#Bulk Processing
#Bring point cloud into Rstudio
NEONpoints2017 = readLAScatalog("P:/RaBET/Subset/2017/LAS/")
NEONpoints2018 = list.files("P:/RaBET/Subset/2018/LAS/",pattern="*.las$", full.names=TRUE)
NEONpoints2019 = list.files("P:/RaBET/Subset/2019/LAS/",pattern="*.las$", full.names=TRUE)

opt_output_files(NEONpoints2017) <- paste0(tempdir(), "{*}_NEON_DSM")
NEON_DSM = normalize_height(NEONpoints2017, algorithm = knnidw(k = 12, p = 2))

opt_output_files(NEON_DSM) <- paste0(tempdir(), "{*}_NEON_DSM_clean")
NEON_DSM_clean = filter_poi(NEON_DSM, Z < 15)

opt_output_files(NEON_DSM_clean) <- "P:/RaBET/LiDARmodels/2017/{ORIGINALFILENAME}_CHM"
NEON_CHM = grid_canopy(NEON_DSM_clean, res = 1, p2r(0.25))




opt_output_files(NEONpoints2017) <- paste0(tempdir(), "{*}_NEONpoints_classified")

##NEONfileName < - readLAS(NEONpoints)
NEONpoints_classified = classify_ground(NEONpoints2017, algorithm = csf(sloop_smooth = TRUE, class_threshold = 0.55, cloth_resolution =  0.2, rigidness = 2))

opt_output_files(NEONpoints_classified) <- paste0(tempdir(), "{*}_ground_NEONpoints")
ground_NEONpoints = filter_poi(NEONpoints_classified, Classification == 2)

opt_output_files(NEONpoints_classified) <- paste0(tempdir(), "{*}_canopy_NEONpoints")
canopy_NEONpoints = filter_poi(NEONpoints_classified, Classification == 1)

opt_output_files(ground_NEONpoints) <- "P:/RaBET/Subset/2018/LAS/{ORIGINALFILENAME}_DEM"
NEON_DTM = grid_terrain(ground_NEONpoints, res = 1, algorithm = knnidw(k = 12, p = 2))






