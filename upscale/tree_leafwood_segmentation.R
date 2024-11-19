##segmentation leaf and wood
#Script written by Cynthia L. Norton, University of Arizona
#tls segmentation

setwd("//snow/projects/RaBET_CLN/RaBET_upscale/Files/")
#Script written by Cynthia L. Norton, University of Arizona
#############################TLS XYZ DATA PREP######################
#Script written by Cynthia L. Norton, University of Arizona
#install.packages("remotes")
#remotes::install_github('bi0m3trics/spanner')
#remotes::install_github("Jean-Romain/lidR", dependencies=TRUE)
remotes::install_github('tiagodc/TreeLS',dependencies=TRUE, build=FALSE)
3#install.packages(c('spanner','readxl',"dplR","dplyr","tidyr", "geosphere", "lidR", "raster", "TreeLS", "rgdal", "rgeos", "sp","sf","tibble","ggplot2","tidyverse"),dependencies=TRUE)
#install.packages('VoxR')

#install.packages("fields")
#install.packages('spanner')

Packages <- c('dbscan','terra','raster','viridis','RANN','fields','VoxR','remotes','readxl',"dplR","dplyr","tidyr", "lidR",   "sf","tibble","ggplot2","tidyverse")
lapply(Packages, library, character.only = TRUE)
#library('rTLS')
library(spanner)
library(tidyverse)
library(TreeLS)

setwd("//snow/projects/RaBET_CLN/RaBET_upscale/Files/foliage")
gc()
options(scipen = 100, digits = 4)
############################################ Preprocessing ####################################################
#SET the path for folder where you have the file stored, each function will load the data format



#################SKY SCOPE########################
##raster metrics mosaic
##CHM for loop
USDA_WGEW_las = readLAS('//snow/projects/RaBET_CLN/RaBET_upscale/Files/RaBET_WGER_2022_ARS/Tombstone, AZ Project/Lidar Tiles/USDA-Tombstone, AZ WGS84 UTM12N_m_B2.las')
WGEW_drone = readLAS("//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_UAV/WGEW_UAV.las")
#USGS_MtB_las = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/USGS_ARIZONA/bigelow/',pattern="*.laz$", full.names=TRUE)
#USGS_WGEW_las = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/USGS_ARIZONA/walnutgultch/',pattern="*.laz$", full.names=TRUE)


# Calculate center point of the point cloud
#easting_x = mean(USDA_points_WGEW@data$X)
#northin_y = mean(USDA_points_WGEW@data$Y)

#clip points
USDA_points_WGEW_clip = clip_circle(USDA_WGEW_las, 597169.59, 3511714.27, 30)

##Voxelize to reduce point cloud density to 1 pnt/3 cubic cm
#MBA_points_voxel = voxelize_points(MBA_points, 0.5)
plot(USDA_points_WGEW_clip, color ='Z')

##writeLAS(MBA_points_voxel, "//snow/projects/Babst_Lidar_treering/payson_thinned.las")
USDA_WGEW_classify = lidR::classify_ground(USDA_points_WGEW_clip, algorithm = csf(sloop_smooth = TRUE, class_threshold = 0.1, cloth_resolution =  0.1, rigidness = 2))
USDA_WGEW_ground = filter_poi(USDA_WGEW_classify, Classification == 2)
USDA_WGEW_tree = filter_poi(USDA_WGEW_classify, Classification != 2)
USDA_WGEW_DTM = grid_terrain(USDA_WGEW_ground, res = 0.5, algorithm = knnidw(k = 10, p = 2))
USDA_WGEW_normalized_height = lidR::normalize_height(las = USDA_WGEW_classify, algorithm = USDA_WGEW_DTM)
USDA_WGEW_AGL_clean = filter_poi(USDA_WGEW_normalized_height, Z >= 0.1, Z <= 40)
USDA_WGEW_CHM = lidR::rasterize_canopy(USDA_WGEW_normalized_height, res = 0.5)


#########################################################
#The eigen method seems to find more tree occurrences than the hough method
####################XYZ DATA PREP##########  
USDA_WGEW_ttops <- locate_trees(USDA_WGEW_CHM, lmf(5))


USDA_WGEW_segmented <- segment_trees(USDA_WGEW_AGL_clean, dalponte2016(USDA_WGEW_CHM, USDA_WGEW_ttops)) # segment point cloud

windows()
hist(USDA_WGEW_segmented@data$Intensity)

###################INTENSITY###########################
gc()
# Define a custom metric function
USDA_WGEW_limb_metric <- USDA_WGEW_segmented@data %>%
#  subset()
  mutate(limb = ifelse(Intensity > 29000, 1, 2))%>%
 # mutate(limb_class = ifelse(Intensity > 29000, 'leaf', 'stem'))%>%
  dplyr::select(limb)%>% as_vector()



# Add the custom metric as a new attribute
USDA_WGEW_segmented <- add_lasattribute(USDA_WGEW_segmented, USDA_WGEW_limb_metric,'limb',"limb")

USDA_WGEW_tree <- filter_poi(USDA_WGEW_segmented,treeID =='4')

USDA_WGEW_leaf <- filter_poi(USDA_WGEW_segmented,limb == 1)
USDA_WGEW_wood <- filter_poi(USDA_WGEW_segmented,limb == 2)

USDA_WGEW_tree_leaf <- filter_poi(USDA_WGEW_tree,limb == 1)
USDA_WGEW_tree_wood <- filter_poi(USDA_WGEW_tree,limb == 2)


plot(USDA_WGEW_segmented, bg = "white", size = 4, color = "limb") # visualize trees
plot(USDA_WGEW_tree, bg = "white", size = 4, color = "limb") # visualize trees

writeLAS(USDA_WGEW_leaf,'USDA_WGEW_leaf.las')
writeLAS(USDA_WGEW_wood,'USDA_WGEW_wood.las')



#############################DBSCAN clustering#####################################################
# load 'dbscan' and 'lidR' library loaded

coordinates <- USDA_WGEW_segmented@data[, c("X", "Y", "Z")]
coordinates_df <- USDA_WGEW_segmented@data[, c("X", "Y", "Z")] %>% rownames_to_column()%>% rename(pointID = 'rowname')
# Perform DBSCAN clustering
dbscan_result <- dbscan::dbscan(coordinates, eps = 5, minPts = 5)
dbscan_result_df <-dbscan_result$cluster%>% data.frame()%>%
  rownames_to_column()%>% rename(cluster = '.',pointID = 'rowname')

##tree level DBSCAN
USDA_WGEW_segmented_df <- USDA_WGEW_segmented@data

USDA_WGEW_segmented_cluster <- USDA_WGEW_segmented_df %>%
  group_by(treeID) %>%
  mutate(
    dbscan_cluster = dbscan::dbscan(
      data.frame(X, Y, Z),
      eps = 1,
      minPts = 5
    )[["cluster"]]
  )


#plot(USDA_WGEW_segmented, bg = "white", size = 4, color = "limb") # visualize trees
#plot(USDA_WGEW_tree, bg = "white", size = 4, color = "limb") # visualize trees





# Define DBSCAN clustering function
#dbscan_clustering <- function(X, Y, Z, eps, minPts) {
#  # Perform DBSCAN clustering
#  dbscan_result <- dbscan::dbscan(cbind(X, Y, Z), eps = eps, minPts = minPts)
#  
#  # Return the count of unique cluster labels
#  return(length(unique(dbscan_result$cluster)))
#}


# Call voxel_metrics with dbscan_clustering
#USDA_WGEW_segmented_dbs <- tree_metrics(USDA_WGEW_segmented, ~dbscan_clustering(X, Y, Z, eps = 2, minPts = 5), res = 1, all_voxels = FALSE)


#################################Spectral Signal####################################################
#overlap RGB if no RGB
tif_folder <- list.files("//snow/projects/RaBET_CLN/RaBET_upscale/Files/Tombstone, AZ Project/4-Band Ortho Tiles/","*.tif")
rgb<- rast(tif_folder)
raster_list <- list()

# Loop through each raster file and read it into a terra raster object
for (file in tif_folder) {
  # Construct the full path by combining the working directory and file name
  full_path <- file.path(getwd(), file)
  
  # Read the raster only if the file exists
  if (file.exists(full_path)) {
    raster <- rast(full_path)
    raster_list[[file]] <- raster
  } else {
    warning(paste("File not found:", full_path))
  }
}
rsrc <- sprc(raster_list)

mosaic_4band <- mosaic(rsrc)

CHM   <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Files/walnutgulch_merge.tif")
plot(rgb)
crs(rgb)
crs(USDA_WGEW_segmented)
crs(rgb) <- crs(USDA_WGEW_segmented)

# Points are classified as TRUE if in a polygon
USDA_WGEW_segmented_rgb    <- merge_spatial(USDA_WGEW_segmented, rgb, attribute = 'chm')    








#############classification rf vs xboost#############
#install.packages("xgboost")
library(xgboost)


# Train/Test Split
set.seed(123)  # for reproducibility
train_indices <- sample(1:nrow(USDA_WGEW_segmented_cluster), 0.7 * nrow(USDA_WGEW_segmented_cluster))
USDA_train <- USDA_WGEW_segmented_cluster[train_indices, ]
USDA_test <- USDA_WGEW_segmented_cluster[-train_indices, ]

# Define features and labels
features_train <- as.matrix(USDA_train[, c("Intensity", "Z")])
labels_train <- as.numeric(as.factor(USDA_train$limb))

# Train the XGBoost model
xgb_model <- xgboost(
  data = features_train,
  label = labels_train,
  max.depth = 3,
  nrounds = 10,
  objective = "multi:softmax",
  num_class = 3,
  eval_metric = "mlogloss"  # Use appropriate evaluation metric
)

# Example test data
test_features <- as.matrix(USDA_test[, c("Intensity", "Z")])

# Make predictions
predictions <- predict(xgb_model, test_features)
# Example test labels
test_labels <- as.numeric(as.factor(USDA_test$limb))

# Calculate accuracy
accuracy <- sum(predictions == test_labels) / length(test_labels)
print(paste("Accuracy:", round(accuracy, 2)))







#randomforest
#install.packages("randomForest")
library(randomForest)

# Train the Random Forest model
rf_model <- randomForest(x = features, y = labels, ntree = 500, importance = TRUE)


# Make predictions
rf_predictions <- predict(rf_model, newdata = test_features)

# Example test labels

# Calculate accuracy
rf_accuracy <- sum(rf_predictions == test_labels) / length(test_labels)
print(paste("Accuracy:", round(rf_accuracy, 2)))


########################SKY SCOPE#####################


































































gc()
########################WGEW UAV#####################
WGEW_UAV = readLAS("//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_UAV/WGEW_UAV.las")

# Calculate center point of the point cloud
#easting_x = mean(WGEW_UAV@data$X)
#northin_y = mean(WGEW_UAV@data$Y)

#clip points
WGEW_UAV_clip = clip_circle(WGEW_UAV, 597169.59, 3511714.27, 30)

##Voxelize to reduce point cloud density to 1 pnt/3 cubic cm
#MBA_points_voxel = voxelize_points(MBA_points, 0.5)
plot(WGEW_UAV_clip, color ='Z')

##writeLAS(MBA_points_voxel, "//snow/projects/Babst_Lidar_treering/payson_thinned.las")
WGEW_UAV_classify = lidR::classify_ground(WGEW_UAV_clip, algorithm = csf(sloop_smooth = TRUE, class_threshold = 0.1, cloth_resolution =  0.1, rigidness = 2))
WGEW_UAV_ground = filter_poi(WGEW_UAV_classify, Classification == 2)
WGEW_UAV_tree = filter_poi(WGEW_UAV_classify, Classification != 2)
WGEW_UAV_DTM = grid_terrain(WGEW_UAV_ground, res = 0.5, algorithm = knnidw(k = 10, p = 2))
WGEW_UAV_normalized_height = lidR::normalize_height(las = WGEW_UAV_classify, algorithm = WGEW_UAV_DTM)
WGEW_UAV_AGL_clean = filter_poi(WGEW_UAV_normalized_height, Z >= 0.1, Z <= 40)
WGEW_UAV_CHM = lidR::rasterize_canopy(WGEW_UAV_normalized_height, res = 0.5)


#########################################################
#The eigen method seems to find more tree occurrences than the hough method
####################XYZ DATA PREP##########  
WGEW_UAV_ttops <- locate_trees(WGEW_UAV_CHM, lmf(3))


WGEW_UAV_segmented <- segment_trees(WGEW_UAV_AGL_clean, dalponte2016(WGEW_UAV_CHM, WGEW_UAV_ttops)) # segment point cloud

windows()
hist(WGEW_UAV_segmented@data$R)

###################INTENSITY###########################
gc()
# Define a custom metric function
WGEW_UAV_limb_metric <- WGEW_UAV_segmented@data %>%
  #  subset()
  mutate(ExG = 2*G-R-B)%>%
  mutate(NGRDI= ((G-R)/(G+R)))%>%
  mutate(ExR = 1.4*R-G)%>%
  mutate(GR = G/R)%>%
  mutate(VARI = ((G - R)/(G + R - B)))%>%
  mutate(limb = ifelse(ExG > 0 & NGRDI > 0 , 1,2)) 

#https://www.mdpi.com/2072-4292/13/24/5173
#https://www.mdpi.com/2072-4292/14/15/3811


# Add the custom metric as a new attribute
WGEW_UAV_segmented <- add_lasattribute(WGEW_UAV_segmented, WGEW_UAV_limb_metric$limb,'limb',"limb")
WGEW_UAV_segmented <- add_lasattribute(WGEW_UAV_segmented, WGEW_UAV_limb_metric$ExG,'ExG',"ExG")
WGEW_UAV_segmented <- add_lasattribute(WGEW_UAV_segmented, WGEW_UAV_limb_metric$NGRDI,'NGRDI',"NGRDI")
WGEW_UAV_segmented <- add_lasattribute(WGEW_UAV_segmented, WGEW_UAV_limb_metric$ExR,'ExR',"ExR")
WGEW_UAV_segmented <- add_lasattribute(WGEW_UAV_segmented, WGEW_UAV_limb_metric$GR,'GR',"GR")
WGEW_UAV_segmented <- add_lasattribute(WGEW_UAV_segmented, WGEW_UAV_limb_metric$VARI,'VARI',"VARI")


WGEW_UAV_trees<- filter_poi(WGEW_UAV_segmented,treeID !='0')

windows()
hist(WGEW_UAV_trees@data$Intensity)
windows()
hist(WGEW_UAV_trees@data$ExG)
windows()
hist(WGEW_UAV_trees@data$ExR)
windows()
hist(WGEW_UAV_trees@data$NGRDI)
windows()
hist(WGEW_UAV_trees@data$GR)
windows()
hist(WGEW_UAV_trees@data$VARI)

plot(WGEW_UAV_trees, bg = "white", size = 4, color = "limb") # visualize trees
plot(WGEW_UAV_trees, bg = "white", size = 4, color = "ExG") # visualize trees
plot(WGEW_UAV_trees, bg = "white", size = 4, color = "NGRDI") # visualize trees
plot(WGEW_UAV_trees, bg = "white", size = 4, color = "ExR") # visualize trees
plot(WGEW_UAV_trees, bg = "white", size = 4, color = "GR") # visualize trees
plot(WGEW_UAV_trees, bg = "white", size = 4, color = "VARI") # visualize trees


WGEW_UAV_leaf <- filter_poi(WGEW_UAV_segmented,limb == 1)
WGEW_UAV_wood <- filter_poi(WGEW_UAV_segmented,limb == 2)

WGEW_UAV_tree_leaf <- filter_poi(WGEW_UAV_tree,limb == 1)
WGEW_UAV_tree_wood <- filter_poi(WGEW_UAV_tree,limb == 2)

plot(WGEW_UAV_leaf, bg = "white", size = 4, color = "treeID") # visualize trees
plot(WGEW_UAV_wood, bg = "white", size = 4, color = "treeID") # visualize trees

writeLAS(WGEW_UAV_leaf,'UAV_WGEW_leaf.las')
writeLAS(WGEW_UAV_wood,'UAV_WGEW_wood.las')

getwd()





#############################DBSCAN clustering#####################################################
# load 'dbscan' and 'lidR' library loaded

coordinates <- WGEW_UAV_segmented@data[, c("X", "Y", "Z")]
coordinates_df <- WGEW_UAV_segmented@data[, c("X", "Y", "Z")] %>% rownames_to_column()%>% rename(pointID = 'rowname')
# Perform DBSCAN clustering
dbscan_result <- dbscan::dbscan(coordinates, eps = 5, minPts = 5)
dbscan_result_df <-dbscan_result$cluster%>% data.frame()%>%
  rownames_to_column()%>% rename(cluster = '.',pointID = 'rowname')

##tree level DBSCAN
WGEW_UAV_segmented_df <- WGEW_UAV_segmented@data

WGEW_UAV_segmented_cluster <- WGEW_UAV_segmented_df %>%
  group_by(treeID) %>%
  mutate(
    dbscan_cluster = dbscan::dbscan(
      data.frame(X, Y, Z),
      eps = 1,
      minPts = 5
    )[["cluster"]]
  )


#plot(WGEW_UAV_segmented, bg = "white", size = 4, color = "limb") # visualize trees
#plot(WGEW_UAV_tree, bg = "white", size = 4, color = "limb") # visualize trees





# Define DBSCAN clustering function
#dbscan_clustering <- function(X, Y, Z, eps, minPts) {
#  # Perform DBSCAN clustering
#  dbscan_result <- dbscan::dbscan(cbind(X, Y, Z), eps = eps, minPts = minPts)
#  
#  # Return the count of unique cluster labels
#  return(length(unique(dbscan_result$cluster)))
#}


# Call voxel_metrics with dbscan_clustering
#WGEW_UAV_segmented_dbs <- tree_metrics(WGEW_UAV_segmented, ~dbscan_clustering(X, Y, Z, eps = 2, minPts = 5), res = 1, all_voxels = FALSE)



#############classification rf vs xboost#############
#install.packages("xgboost")
library(xgboost)


# Train/Test Split
set.seed(123)  # for reproducibility
train_indices <- sample(1:nrow(WGEW_UAV_segmented_cluster), 0.7 * nrow(WGEW_UAV_segmented_cluster))
USDA_train <- WGEW_UAV_segmented_cluster[train_indices, ]
USDA_test <- WGEW_UAV_segmented_cluster[-train_indices, ]

# Define features and labels
features_train <- as.matrix(USDA_train[, c("Intensity", "Z")])
labels_train <- as.numeric(as.factor(USDA_train$limb))

# Train the XGBoost model
xgb_model <- xgboost(
  data = features_train,
  label = labels_train,
  max.depth = 3,
  nrounds = 10,
  objective = "multi:softmax",
  num_class = 3,
  eval_metric = "mlogloss"  # Use appropriate evaluation metric
)

# Example test data
test_features <- as.matrix(USDA_test[, c("Intensity", "Z")])

# Make predictions
predictions <- predict(xgb_model, test_features)
# Example test labels
test_labels <- as.numeric(as.factor(USDA_test$limb))

# Calculate accuracy
accuracy <- sum(predictions == test_labels) / length(test_labels)
print(paste("Accuracy:", round(accuracy, 2)))







#randomforest
#install.packages("randomForest")
library(randomForest)

# Train the Random Forest model
rf_model <- randomForest(x = features, y = labels, ntree = 500, importance = TRUE)


# Make predictions
rf_predictions <- predict(rf_model, newdata = test_features)

# Example test labels

# Calculate accuracy
rf_accuracy <- sum(rf_predictions == test_labels) / length(test_labels)
print(paste("Accuracy:", round(rf_accuracy, 2)))





########################WGEW UAV#####################


















































MBA_xyz <- "//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/data/NorthAmerica Data/TLS Data/MountBigelow/TLS_Bigelow_A_PCGR_112823.xyz"
MBB_xyz <- "//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/outputs/TLS_Bigelow_B.xyz"
MBC_xyz <- "//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/outputs/TLS_Bigelow_C_PCGR_0913.xyz"


TLS_points = readTLSLAS(MBC_xyz)
##Delete the points on periphery of the cloud that are outside of the 'plot'
##This clipping procedure will be based on user defined plot center coordinate (GPS) and radius of plot
#The plot center coordinates and radii are currently found in the file 'Site_overview_SantaRitaMts_October2021.xls
TLS_points_center_coord_easting_x = mean(TLS_points@data$X)
TLS_points_center_coord_northin_y = mean(TLS_points@data$Y)


TLS_points_voxel_clip = clip_circle(TLS_points, TLS_points_center_coord_easting_x, TLS_points_center_coord_northin_y, 30)

##writeLAS(TLS_points_voxel_clip, 'psyson_clipped.las')
#plot(points_voxel_clip, color = 'Z')
gc()
##Separate trees from ground using lidr
TLS_points_classify = lidR::classify_ground(TLS_points_voxel_clip, algorithm = csf(sloop_smooth = TRUE, class_threshold = 0.1, cloth_resolution =  0.5, rigidness = 2))

#plot(points_classify, color = 'Classification')
##Make a point cloud file for just ground points
TLS_ground_points = filter_poi(TLS_points_classify, Classification == 2)

#plot(TLS_ground_points)
#Make a point cloud file for just non-ground (trees) points
TLS_tree_points = filter_poi(TLS_points_classify, Classification != 2)

##writeLAS(TLS_tree_points, "//snow/projects/Babst_Lidar_treering/payson_trees.las")

#plot(tree_points)
##Create a grided digital terrain model from ground points
TLS_DTM = grid_terrain(TLS_ground_points, res = 0.5, algorithm = knnidw(k = 10, p = 2))

##Calculate vertical distance of each tree point above the DTM. This creates a vegetation height point cloud.
TLS_normalized_height = lidR::normalize_height(las = TLS_points_classify, algorithm = TLS_DTM)

##Remove points that are below 0
TLS_AGL_clean = filter_poi(TLS_normalized_height, Z >= 0.1, Z <= 40)

##writeLAS(MBB_AGL_clean,"MBB_AGL_clean_111323.las")
##writeLAS(MBC_AGL_clean,"MBC_AGL_clean_111323.las")

plot(TLS_AGL_clean)
#AGL_clean_understory = filter_poi(AGL_clean, Z >= 1, Z <= 15)
#AGL_clean_overstory = filter_poi(AGL_clean, Z >= 15, Z  <= 40)
#plot(AGL_clean_understory, color = 'Z')
#plot(AGL_clean_overstory, color = 'Z')

##Export normalized point cloud to .las
##writeLAS(TLS_points, "//snow/projects/Babst_Lidar_treering/payson.las")
##Create canopy height model raster. I don't think this is totally necessary. 

crs(TLS_CHM) <-  "+proj=utm +zone=12 +datum=WGS84 +units=m +no_defs"

#drone_CHM = wkt(drone_CHM)
#drone_CHM = sp::CRS(drone_CHM,  "+proj=utm +zone=12 +datum=WGS84 +units=m +no_defs")
##writeRaster(TLS_CHM,'TLS_CHM_112723.tiff')
##writeRaster(MBB_CHM,'MBB_CHM_111423.tiff')
##writeRaster(MBC_CHM,'MBC_CHM_111423.tiff')

#########################################################
#The eigen method seems to find more tree occurrences than the hough method
####################XYZ DATA PREP##########  

gc()
set_lidr_threads(8)
library(spanner)
############TreeLS and spanner####
##ITD###
las_check(TLS_normalized_height)

TLS_myTreeLocs = spanner::get_raster_eigen_treelocs(las = TLS_normalized_height, res = 0.05, 
                                                    pt_spacing = 0.0254, 
                                                    dens_threshold = 0.2, 
                                                    neigh_sizes=c(0.333, 0.166, 0.5), 
                                                    eigen_threshold = 0.5, 
                                                    grid_slice_min = 0.6666, 
                                                    grid_slice_max = 2.0,
                                                    minimum_polygon_area = 0.025, 
                                                    cylinder_fit_type = "ransac", 
                                                    output_location = "//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/outputs", 
                                                    max_dia=0.5, 
                                                    SDvert = 0.25)




#########SEGMENT TREE POINTS#######
TLS_myTreeGraph = segment_graph(las = TLS_AGL_clean, tree.locations = TLS_myTreeLocs, k = 50, 
                                distance.threshold = 0.5,
                                use.metabolic.scale = FALSE,
                                subsample.graph = 0.1, 
                                return.dense = FALSE,
                                output_location = getwd()) 

names(TLS_myTreeGraph@data)[6] = 'treeID'

#TLS_myTreeLocs <- tibble::rownames_to_column(TLS_myTreeLocs,var = "treeID"))
#TLS_myTreeLocs$treeID <- as.numeric(TLS_myTreeLocs$treeID)


st_crs(TLS_AGL_clean) <- 32612

terra::crs(TLS_CHM) <- "+proj=utm +zone=12 +datum=WGS84 +units=m +no_defs"
TLS_CHM <- terra::project(TLS_CHM,"+proj=utm +zone=12 +datum=WGS84 +units=m +no_defs")

coords_TLS <- st_coordinates(UAV_TLS_ttops$geometry)

# Plot UAV_MtB_CHM
plot(TLS_CHM, col = terrain.colors(100))
# Add points from UAV_MtB_ttops
points(MBC_ground$X, MBC_ground$Y, col = "red", pch = 16)
points(TLS_MtB_ttops, col = "blue") # Adjust col and other parameters as needed
# Add points from MBC_ground
# Add text labels at the coordinates
text(coords_TLSk, labels = TLS_MtB_ttops$treeID, col = "black", cex = 0.7, pos = 3) 
















gc()

#######################MOUNT BIGELOW######################
################USGS_bigelow_las = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/USGS_ARIZONA/bigelow/',pattern="*.laz$", full.names=TRUE)
#USGS_points_mtB = lidR::readLAS(USGS_bigelow_las[[2]])
#TLS_points_MtB = readLAS('//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/data/NorthAmerica Data/Mt.Bigelow_lidarFlight/Mt_Bigelow_2022_Final.las')

UAV_points_MtB = lidR::readLAS('//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/data/NorthAmerica Data/Mt.Bigelow_lidarFlight/Mt_Bigelow_2022_Final.las')
MBA_drone <- lidR::readLAS("//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/outputs/MBA_drone_points_classify_GR_V4.las")
MBB_drone <-  lidR::readLAS("//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/outputs/MBB_drone_AGL_clean_transformed_11323.las")
MBC_drone <-  lidR::readLAS("//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/outputs/MBC_drone_AGL_clean_transformed_11323.las")
MBC_ground = read_csv('//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/outputs/mtb_C_121222.csv')

USGS_bigelow_las = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/USGS_ARIZONA/bigelow/',pattern="*.laz$", full.names=TRUE)
USGS_bigelow_las = readLAS(USGS_bigelow_las[[1]])

# Calculate center point of the point cloud
easting_x = mean(UAV_points_MtB@data$X)
northin_y = mean(UAV_points_MtB@data$Y)

#clip points
UAV_points_MtB_clip = clip_circle(UAV_points_MtB, easting_x, northin_y, 30)

##Voxelize to reduce point cloud density to 1 pnt/3 cubic cm
#MBA_points_voxel = voxelize_points(MBA_points, 0.5)
plot(MBC_drone, color ='Z')

##writeLAS(MBA_points_voxel, "//snow/projects/Babst_Lidar_treering/payson_thinned.las")
UAV_MtB_classify = lidR::classify_ground(MBC_drone, algorithm = csf(sloop_smooth = TRUE, class_threshold = 0.1, cloth_resolution =  0.1, rigidness = 1))
UAV_MtB_ground = filter_poi(UAV_MtB_classify, Classification == 2)
UAV_MtB_tree = filter_poi(UAV_MtB_classify, Classification != 2)
UAV_MtB_DTM = grid_terrain(UAV_MtB_ground, res = 0.5, algorithm = knnidw(k = 10, p = 2))
UAV_MtB_normalized_height = lidR::normalize_height(las = UAV_MtB_classify, algorithm = UAV_MtB_DTM)
UAV_MtB_AGL_clean = filter_poi(UAV_MtB_normalized_height, Z >= 0.1, Z <= 40)
UAV_MtB_CHM = lidR::rasterize_canopy(UAV_MtB_normalized_height, res = 0.5)

crs(UAV_MtB_CHM) <- crs(USGS_bigelow_las)
#plot(UAV_MtB_ground)
#plot(UAV_MtB_tree)






#########################################################
#The eigen method seems to find more tree occurrences than the hough method
####################XYZ DATA PREP##########  
#liDR
UAV_MtB_ttops <- locate_trees(UAV_MtB_CHM, lmf(5))
UAV_MtB_segmented <- segment_trees(UAV_MtB_AGL_clean, dalponte2016(UAV_MtB_CHM, UAV_MtB_ttops))  # segment point cloud
#UAV_MtB_segmented_stem = stemPoints(UAV_MtB_segmented, stm.hough())
#UAV_MtB_segmented_stem_isolated = filter_poi(UAV_MtB_segmented_stem, Stem == TRUE)

coords_UAV <- st_coordinates(UAV_MtB_ttops$geometry)

# Plot UAV_MtB_CHM
plot(UAV_MtB_CHM, col = terrain.colors(100))
# Add points from UAV_MtB_ttops
points(MBC_ground$X, MBC_ground$Y, col = "red", pch = 16)
points(UAV_MtB_ttops, col = "blue") # Adjust col and other parameters as needed
# Add points from MBC_ground
# Add text labels at the coordinates
text(coords_UAV, labels = UAV_MtB_ttops$treeID, col = "black", cex = 0.7, pos = 3) 


plot(UAV_MtB_segmented, color="treeID",treetops = TRUE)
#las_check(UAV_MtB_normalized_height)

#isolate trees
tree83 = filter_poi(UAV_MtB_segmented, treeID==83)
tree80 = filter_poi(UAV_MtB_segmented, treeID==80)
tree68 = filter_poi(UAV_MtB_segmented, treeID==68)

tree92 = filter_poi(UAV_MtB_segmented, treeID==92)
tree79 = filter_poi(UAV_MtB_segmented, treeID==79)
tree69 = filter_poi(UAV_MtB_segmented, treeID==69)

tree88 = filter_poi(UAV_MtB_segmented, treeID==88)
tree57 = filter_poi(UAV_MtB_segmented, treeID==57)
tree40 = filter_poi(UAV_MtB_segmented, treeID==40)



plot(tree83)
plot(tree80)
plot(tree68)
plot(tree92)
plot(tree79)
plot(tree69)
plot(tree88)
plot(tree57)
plot(tree40)

#UAV_MtB_segmented@header@VLR <- list()
writeLAS(UAV_MtB_segmented,"UAV_MtB_segmented.las")

writeLAS(tree83,"tree83.las")
writeLAS(tree80,"tree80.las")
writeLAS(tree68,"tree68.las")
writeLAS(tree92,"tree92.las")
writeLAS(tree79,"tree79.las")
writeLAS(tree69,"tree69.las")
writeLAS(tree88,"tree88.las")
writeLAS(tree57,"tree57.las")
writeLAS(tree40,"tree40.las")












































windows()
hist(UAV_MtB_segmented@data$Intensity)
windows()
hist(UAV_MtB_segmented@data$R)
windows()
hist(UAV_MtB_segmented@data$G)
windows()
hist(UAV_MtB_segmented@data$B)


###################INTENSITY###########################
gc()
# Define a custom metric function
UAV_MtB_limb_metric <- UAV_MtB_segmented@data %>%
  #  subset()
  mutate(ExG = 2*G-R-B)%>%
  mutate(NGRDI= ((G-R)/(G+R)))%>%
  mutate(ExR = 1.4*R-G)%>%
  mutate(GR = G/R)%>%
  mutate(VARI = ((G - R)/(G + R - B)))%>%
  mutate(limb = ifelse(Intensity > 55 & ExG > 30000 & NGRDI > 30000 & ExR > 30000, 1,2)) 
  
  #https://www.mdpi.com/2072-4292/13/24/5173
  #https://www.mdpi.com/2072-4292/14/15/3811
  
  
  # Add the custom metric as a new attribute
UAV_MtB_segmented <- add_lasattribute(UAV_MtB_segmented, UAV_MtB_limb_metric$limb,'limb',"limb")
UAV_MtB_segmented <- add_lasattribute(UAV_MtB_segmented, UAV_MtB_limb_metric$ExG,'ExG',"ExG")
UAV_MtB_segmented <- add_lasattribute(UAV_MtB_segmented, UAV_MtB_limb_metric$NGRDI,'NGRDI',"NGRDI")
UAV_MtB_segmented <- add_lasattribute(UAV_MtB_segmented, UAV_MtB_limb_metric$ExR,'ExR',"ExR")
UAV_MtB_segmented <- add_lasattribute(UAV_MtB_segmented, UAV_MtB_limb_metric$GR,'GR',"GR")
UAV_MtB_segmented <- add_lasattribute(UAV_MtB_segmented, UAV_MtB_limb_metric$VARI,'VARI',"VARI")

windows()
hist(UAV_MtB_segmented@data$Intensity)
windows()
hist(UAV_MtB_segmented@data$ExG)
windows()
hist(UAV_MtB_segmented@data$ExR)
windows()
hist(UAV_MtB_segmented@data$NGRDI)
windows()
hist(UAV_MtB_segmented@data$GR)
windows()
hist(UAV_MtB_segmented@data$VARI)

UAV_MtB_trees<- filter_poi(UAV_MtB_segmented,treeID !='0')
UAV_MtB_trees<- filter_poi(UAV_MtB_segmented,Classification !='2')

plot(UAV_MtB_trees, bg = "white", size = 4, color = "limb") # visualize trees
plot(UAV_MtB_trees, bg = "white", size = 4, color = "ExG") # visualize trees
plot(UAV_MtB_trees, bg = "white", size = 4, color = "NGRDI") # visualize trees
plot(UAV_MtB_trees, bg = "white", size = 4, color = "ExR") # visualize trees
plot(UAV_MtB_trees, bg = "white", size = 4, color = "GR") # visualize trees
plot(UAV_MtB_trees, bg = "white", size = 4, color = "VARI") # visualize trees
plot(UAV_MtB_trees, bg = "white", size = 4, color = "treeID") # visualize trees
plot(UAV_MtB_trees, bg = "white", size = 4, color = "Classification") # visualize trees


plot(UAV_MtB_trees, bg = "white", size = 4, color = "RGB") # visualize trees





#############################DBSCAN clustering#####################################################
# load 'dbscan' and 'lidR' library loaded

coordinates <- UAV_MtB_segmented@data[, c("X", "Y", "Z")]
coordinates_df <- UAV_MtB_segmented@data[, c("X", "Y", "Z")] %>% rownames_to_column()%>% rename(pointID = 'rowname')
# Perform DBSCAN clustering
dbscan_result <- dbscan::dbscan(coordinates, eps = 5, minPts = 5)
dbscan_result_df <-dbscan_result$cluster%>% data.frame()%>%
  rownames_to_column()%>% rename(cluster = '.',pointID = 'rowname')

##tree level DBSCAN
UAV_MtB_segmented_df <- UAV_MtB_segmented@data

UAV_MtB_segmented_cluster <- UAV_MtB_segmented_df %>%
  group_by(treeID) %>%
  mutate(
    dbscan_cluster = dbscan::dbscan(
      data.frame(X, Y, Z),
      eps = 1,
      minPts = 5
    )[["cluster"]]
  )


plot(UAV_MtB_segmented, bg = "white", size = 4, color = "dbscan_cluster") # visualize trees
#plot(UAV_MtB_tree, bg = "white", size = 4, color = "limb") # visualize trees





# Define DBSCAN clustering function
#dbscan_clustering <- function(X, Y, Z, eps, minPts) {
#  # Perform DBSCAN clustering
#  dbscan_result <- dbscan::dbscan(cbind(X, Y, Z), eps = eps, minPts = minPts)
#  
#  # Return the count of unique cluster labels
#  return(length(unique(dbscan_result$cluster)))
#}


# Call voxel_metrics with dbscan_clustering
#UAV_MtB_segmented_dbs <- tree_metrics(UAV_MtB_segmented, ~dbscan_clustering(X, Y, Z, eps = 2, minPts = 5), res = 1, all_voxels = FALSE)



















#############classification rf vs xboost#############
#install.packages("xgboost")
library(xgboost)







# Train/Test Split
set.seed(123)  # for reproducibility
train_indices <- sample(1:nrow(UAV_MtB_segmented_df), 0.7 * nrow(UAV_MtB_segmented_df))
UA_train <- UAV_MtB_segmented_df[train_indices, ]
UA_test <- UAV_MtB_segmented_df[-train_indices, ]

# Define features and labels
features_train <- as.matrix(UA_train[, c("Intensity", "Z",'R','G','B')])
labels_train <- as.numeric(as.factor(UA_train$limb))

# Train the XGBoost model
#library(xgboost)
xgb_model <- xgboost(
  data = features_train,
  label = labels_train,
  max.depth = 3,
  nrounds = 10,
  objective = "multi:softmax",
  num_class = 3,
  eval_metric = "mlogloss"   # Use appropriate evaluation metric
)

# Example test data
test_features <- as.matrix(UA_test[, c("Intensity", "Z",'R','G','B')])

# Make predictions
predictions <- predict(xgb_model, test_features)

# Example test labels
test_labels <- as.numeric(as.factor(UA_test$limb))

# Calculate accuracy
accuracy <- sum(predictions == test_labels) / length(test_labels)
print(paste("Accuracy:", round(accuracy, 2)))







#randomforest
#install.packages("randomForest")
library(randomForest)
# Define features and labels
rf_features_train <- as.vector(UA_train[, c('limb',"Intensity", "Z",'R','G','B')])
rf_labels_train <- as.vector(as.factor(UA_train$limb))
rf_test_features <- as.vector(UA_test[, c("Intensity", "Z",'R','G','B')])
rf_labels <- as.vector(labels)
# Train the Random Forest model
rf_model <- randomForest(limb~.,data = rf_features_train, ntree = 500, importance = TRUE)


# Make predictions
rf_predictions <- predict(rf_model, newdata = rf_test_features)

# Example test labels

# Calculate accuracy
rf_accuracy <- sum(rf_predictions == test_labels) / length(test_labels)
print(paste("Accuracy:", round(rf_accuracy, 2)))












































##training trees
UAV_WGEW_segmented<-lidR::readLAS("//snow/projects/RaBET_CLN/RaBET_upscale/Files/foliage/UAV_WGEW_segmented.las")
USDA_WGEW_segmented<-lidR::readLAS("//snow/projects/RaBET_CLN/RaBET_upscale/Files/foliage/USDA_WGEW_segmented.las")
UAV_MtB_segmented<-lidR::readLAS("//snow/projects/RaBET_CLN/RaBET_upscale/Files/foliage/UAV_MtB_segmented.las")
MBA_xyz <- "//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/data/NorthAmerica Data/TLS Data/MountBigelow/TLS_Bigelow_A_PCGR_112823.xyz"
MBB_xyz <- "//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/outputs/TLS_Bigelow_B.xyz"
MBC_xyz <- "//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/outputs/TLS_Bigelow_C_PCGR_0913.xyz"
MBA_drone <- readLAS("//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/outputs/MBA_drone_points_classify_GR_V4.las")
MBB_drone <- readLAS("//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/outputs/MBB_drone_AGL_clean_transformed_11323.las")
MBC_drone <-  readLAS("//snow/projects/Babst_Lidar_treering_CLN/CLNorton/TLiDAR/outputs/MBC_drone_AGL_clean_transformed_11323.las")

lidR::plot(UAV_WGEW_segmented, color='treeID')
lidR::plot(USDA_WGEW_segmented, color='treeID')
lidR::plot(UAV_MtB_segmented, color='treeID')


##writeLAS(MBA_points_voxel, "//snow/projects/Babst_Lidar_treering/payson_thinned.las")
UAV_MtB_classify = lidR::classify_ground(MBA_drone, algorithm = csf(sloop_smooth = TRUE, class_threshold = 0.1, cloth_resolution =  0.1, rigidness = 1))
UAV_MtB_ground = filter_poi(UAV_MtB_classify, Classification == 2)
UAV_MtB_tree = filter_poi(UAV_MtB_classify, Classification != 2)
UAV_MtB_DTM = grid_terrain(UAV_MtB_ground, res = 0.5, algorithm = knnidw(k = 10, p = 2))
UAV_MtB_normalized_height = lidR::normalize_height(las = UAV_MtB_classify, algorithm = UAV_MtB_DTM)
UAV_MtB_AGL_clean = filter_poi(UAV_MtB_normalized_height, Z >= 0.1, Z <= 40)
UAV_MtB_CHM = lidR::rasterize_canopy(UAV_MtB_normalized_height, res = 0.5)


#########################################################
#The eigen method seems to find more tree occurrences than the hough method
####################XYZ DATA PREP##########  
#liDR
UAV_MtB_ttops <- locate_trees(UAV_MtB_CHM, lmf(5))
UAV_MtB_segmented <- segment_trees(UAV_MtB_AGL_clean, dalponte2016(UAV_MtB_CHM, UAV_MtB_ttops))  # segment point cloud
#=UAV_MtB_segmented_stem = stemPoints(UAV_MtB_segmented, stm.hough())
#UAV_MtB_segmented_stem_isolated = filter_poi(UAV_MtB_segmented_stem, Stem == TRUE)
plot(UAV_MtB_segmented, color="treeID")
#las_check(UAV_MtB_normalized_height)

#UAV_MtB_segmented@header@VLR <- list()
writeLAS(UAV_MtB_segmented,"UAV_MtB_segmented.las")







