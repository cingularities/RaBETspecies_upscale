#Code written by Cynthia L. Norton, Univserity of Arizona, 2021 
#Written to extract training polygon from RaBET species CHM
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
#library(rLiDAR)
library(lidR)
#loadlibraries
library(doParallel)
library(foreach)
library("ForestTools")
#Install.packages('ForestTools')
#library(ggplot)

setwd("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/")
options(scipen = 100, digits = 4)

#ONAQ#
#####SKYSCOPE and UAV######
ONAQ_lidar_rgb <-rast('//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/outputs/onaq_rgb_lidar_081924.tif')

trainPoints <- shapefile("//snow/projects/RaBET_CLN/RaBET_species/RESULTS/ONAQ/FinalOutputs/ONAQ_points_112122_AC_CLN.shp") #when creating Pointsgons, make sure to create a code column as a double.
#proj4string(CHM_2018)

trainPoints_df <-trainPoints@coords
###TRAINING DATA
#trainPoints <- sp::spTransform(trainPoints, sp::CRS(CHM_2018))
trainPoints <- vect(trainPoints) #when creating Pointsgons, make sure to create a code column as a double.



# Check if the CRS matches and reproject if necessary
if (!st_crs(trainPoints) == st_crs(ONAQ_lidar_rgb)) {
  trainPoints <- st_transform(trainPoints, st_crs(ONAQ_lidar_rgb))
}

# Extract raster values at point locations
raster_values <- terra::extract(ONAQ_lidar_rgb, trainPoints, ID = FALSE)

# Combine raster values with point attributes
train_data <- cbind(trainPoints, raster_values)

# Ensure the data is in a clean tabular format
train_data <- st_drop_geometry(train_data) %>% 
  as_tibble()

# Inspect the training data
head(train_data)

# Save the training data to a CSV for further use
write.csv(train_data, "//snow/projects/RaBET_CLN/RaBET_species/RESULTS/ONAQ/FinalOutputs/ONAQ_training_data_111924.csv", row.names = FALSE)









##########FROM ALREADY CLASSIFIED IMAGE###########
# read data    
tif <- terra::rast("//snow/projects/RaBET_CLN/RaBET_species/RESULTS/ONAQ/FinalOutputs/speciesspecific_RF_113022_ONAQ_nosaltbush.tif")
CHM <- terra::rast("//snow/projects/RaBET_CLN/RaBET_species/RESULTS/ONAQ/FinalOutputs/CHM2021final_ONAQ.tif")
#pasture_ONAQ <- vect("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQ_studyarea_08102023.shp")  %>% st_as_sf()


##CHM and species###
class7 <- tif
class7[class7 != 7] = NA
class7_project<- terra::project(class7,CHM)
class7_chm <- mask(CHM, class7_project)
plot(class7_chm)
plot(class7_project)
writerast(class7_chm, file = "rabbitbrush_chm_ONAQ.tif")


class6 <- tif
class6[class6 != 6] = NA
class6_project<- terra::project(class6,CHM)
class6_chm <- mask(CHM, class6_project)
terra::writeRaster(class6_chm, file = "rabbitbrush_chm_ONAQ_062824.tif",overwrite=TRUE)


class5 <- tif
class5[class5 != 5] = NA
class5_project<- terra::project(class5,CHM)
class5_chm <- mask(CHM, class5_project)
terra::writeRaster(class5_chm, file = "cliffrose_chm_ONAQ_062824.tif",overwrite=TRUE)

class4 <- tif
class4[class4 != 4] = NA
class4_project<- terra::project(class4,CHM)
class4_chm <- mask(CHM, class4_project)
terra::writeRaster(class4_chm, file = "juniper_chm_ONAQ_062824.tif",overwrite=TRUE)

class3 <- tif
class3[class3 != 3] = NA
class3_project<- terra::project(class3,CHM)
class3_chm <- mask(CHM, class3_project)
terra::writeRaster(class3_chm, file = "sagebrush_chm_ONAQ_062824.tif",overwrite=TRUE)


class2 <- tif
class2[class2 != 2] = NA
terra::writeRaster(class2, file = "grass_ONAQ_062824.tif",overwrite=TRUE)

class1 <- tif
class1[class1 != 1] = NA
terra::writeRaster(class1, file = "bareground_chm_ONAQ_062824.tif",overwrite=TRUE)



e <- extent(pasture_ONAQ)



sagebrush_chm = rast('"//snow/projects/RaBET_CLN/RaBET_upscale/Utah/sagebrush_chm_ONAQ.tif')
sagebrush_chm_crop <- crop(sagebrush_chm, e) 
#mask based on study area extent
sagebrush_chm_mask <- mask(sagebrush_chm_crop, pasture_ONAQ)

cliffrose_chm = rast('"//snow/projects/RaBET_CLN/RaBET_upscale/Utah/cliffrose_chm_ONAQ.tif')
cliffrose_chm_crop <- crop(cliffrose_chm, e) 
#mask based on study area extent
cliffrose_chm_mask <- mask(cliffrose_chm_crop, pasture_ONAQ)

juniper_chm = rast('"//snow/projects/RaBET_CLN/RaBET_upscale/Utah/juniper_chm_ONAQ.tif')
juniper_chm_crop <- crop(juniper_chm, e) 
#mask based on study area extent
juniper_chm_mask <- mask(juniper_chm_crop, pasture_ONAQ)

rabbitbrush_chm = rast('"//snow/projects/RaBET_CLN/RaBET_upscale/Utah/rabbitbrush_chm_ONAQ.tif')
rabbitbrush_chm_crop <- crop(rabbitbrush_chm, e) 
#mask based on study area extent
rabbitbrush_chm_mask <- mask(rabbitbrush_chm_crop, pasture_ONAQ)


#writerast(sagebrush_chm_mask, file = "sagebrush_chm_mask_ONAQ_082223.tif")
#writerast(cliffrose_chm_mask, file = "cliffrose_chm_mask_ONAQ_082223.tif")
#writerast(juniper_chm_mask, file = "juniper_chm_mask_ONAQ_082223.tif")
#writerast(rabbitbrush_chm_mask, file = "rabbitbrush_chm_mask_ONAQ_082223.tif")


###ITD and Crown area#####
# Smoothing CHM

ft_win <- function(x){x * 0.06 + 0.5}
# Setting the fws:
#fws<-7 # dimention 5x5
# Setting the specified height above ground for detectionbreak
#minht<-1.0
# Getting the individual tree detection list
schm_sagebrush<-CHMsmoothing(sagebrush_chm, "mean", 5)
schm_cliffrose<-CHMsmoothing(cliffrose_chm, "mean", 5)
schm_juniper<-CHMsmoothing(juniper_chm, "mean", 5)
schm_rabbitbrush<-CHMsmoothing(rabbitbrush_chm, "mean", 5)


sagebrush_chm <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/outputs/sagebrush_chm_ONAQ_062824.tif")
juniper_chm <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/outputs/juniper_chm_ONAQ_062824.tif")
cliffrose_chm <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/outputs/cliffrose_chm_ONAQ_062824.tif")
rabbitbrush_chm <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/outputs/rabbitbrush_chm_ONAQ_062824.tif")


#sagebrushtops_ftools <- vwf(CHM = sagebrush_chm, winFun = ft_win, minHeight = 1)
#sagebrushtops_rlidr<- FindTreesCHM(schm_sagebrush, fws, minht)
sagebrushtops_lidr <- lidR::locate_trees(sagebrush_chm,lidR::lmf(5, hmin = 0))
sagebrushtops_lidr = sf::st_zm(sagebrushtops_lidr)
sf::st_write(sagebrushtops_lidr, "sagebrush_treetops_lidr_5lmf_ONAQ_062824.shp", overwrite=TRUE)

cliffrosetops_lidr <- lidR::locate_trees(cliffrose_chm,lidR::lmf(5, hmin = 0))
cliffrosetops_lidr = sf::st_zm(cliffrosetops_lidr)
sf::st_write(cliffrosetops_lidr, "cliffrose_treetops_lidr_5lmf_ONAQ_062824.shp", overwrite=TRUE)

junipertops_lidr <- lidR::locate_trees(juniper_chm,lidR::lmf(5, hmin = 0, shape = "circular"))
junipertops_lidr = sf::st_zm(junipertops_lidr)
sf::st_write(junipertops_lidr, "juniper_treetops_lidr_5lmf_ONAQ_062824.shp", overwrite=TRUE)

rabbitbrushtops_lidr <- lidR::locate_trees(rabbitbrush_chm,lidR::lmf(5, hmin = 0, shape = "circular"))
rabbitbrushtops_lidr = sf::st_zm(rabbitbrushtops_lidr)
sf::st_write(rabbitbrushtops_lidr, "rabbitbrush_treetops_lidr_5lmf_ONAQ_062824.shp", overwrite=TRUE)




urbantops_lidr <- lidR::locate_trees(urban_chm,lidR::lmf(5, hmin = 0, shape = "circular"))
urbantops_lidr = sf::st_zm(urbantops_lidr)
sf::st_write(urbantops_lidr, "urban_treetops_lidr_5lmf_ONAQ_061824.shp", overwrite=TRUE)




















#sagebrushtops_ftools = sagebrushtops_ftools %>% st_set_crs(st_crs(pasture_ONAQ))
# Plotting the individual tree location on the CHM

#XY<-SpatialPoints(sagebrushtops_rlidr[,1:2]) %>% st_as_sf() # Spatial points

#st_write(XY, "sagebrush_treetops_rlidar_7fws.shp", overwrite=TRUE,append=FALSE)
#st_write(sagebrushtops_ftools, "sagebrush_treetops_ftools_5vwf.shp", overwrite=TRUE)


####crown area assessment###
sagebrush_lidR_ttops <- vect("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/sagebrush_treetops_lidr_5lmf_ONAQ_062824.shp")%>% st_as_sf()
sagebrush_chm_mask <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/sagebrush_chm_ONAQ_062824.tif")
sagebrush_lidR_crown <- ForestTools::mcws(treetops = sagebrush_lidR_ttops, CHM = sagebrush_chm_mask, format = "polygons", minHeight = 1)
sagebrush_lidR_crown = sagebrush_lidR_crown%>% st_as_sf() %>% st_set_crs(st_crs(sagebrush_lidR_ttops))


juniper_lidR_ttops <- vect("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/juniper_treetops_lidr_5lmf_ONAQ_062824.shp")%>% st_as_sf()
juniper_chm_mask <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/juniper_chm_ONAQ_062824.tif")
juniper_lidR_crown <-  ForestTools::mcws(treetops = juniper_lidR_ttops, CHM = juniper_chm_mask, format = "polygons", minHeight = 1) 
juniper_lidR_crown = juniper_lidR_crown%>% st_as_sf() %>% st_set_crs(st_crs(juniper_lidR_ttops))

cliffrose_lidR_ttops <- vect("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/cliffrose_treetops_lidr_5lmf_ONAQ_062824.shp")%>% st_as_sf()
cliffrose_chm_mask <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/cliffrose_chm_ONAQ_062824.tif")
cliffrose_lidR_crown <-  ForestTools::mcws(treetops = cliffrose_lidR_ttops, CHM = cliffrose_chm_mask, format = "polygons", minHeight = 1) 
cliffrose_lidR_crown = cliffrose_lidR_crown%>% st_as_sf() %>% st_set_crs(st_crs(cliffrose_lidR_ttops))

rabbitbrush_lidR_ttops <- vect("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/rabbitbrush_treetops_lidr_5lmf_ONAQ_062824.shp")%>% st_as_sf()
rabbitbrush_chm_mask <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/rabbitbrush_chm_ONAQ_062824.tif")
rabbitbrush_lidR_crown <-  ForestTools::mcws(treetops = rabbitbrush_lidR_ttops, CHM = rabbitbrush_chm_mask, format = "polygons", minHeight = 1) 
rabbitbrush_lidR_crown = rabbitbrush_lidR_crown%>% st_as_sf() %>% st_set_crs(st_crs(rabbitbrush_lidR_ttops))

st_write(sagebrush_lidR_crown, "ONAQ_sagebrush_062824_crown.shp")
st_write(juniper_lidR_crown, "ONAQ_juniper_062824_crown.shp")
st_write(cliffrose_lidR_crown, "ONAQ_cliffrose_062824_crown.shp")
st_write(rabbitbrush_lidR_crown, "ONAQ_rabbitbrush_062824_crown.shp")

ONAQ_sagebrush_lidR_crown <- vect("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQ_sagebrush_082223_crown.shp") %>% st_as_sf()
ONAQ_juniper_lidR_crown <- vect("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQ_juniper_082223_crown.shp")%>% st_as_sf()
ONAQ_cliffrose_lidR_crown <- vect("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQ_cliffrose_082223_crown.shp")%>% st_as_sf()
ONAQ_rabbitbrush_lidR_crown <- vect("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQ_rabbitbrush_082223_crown.shp")%>% st_as_sf()
windows()
plot(ONAQ_juniper_lidR_crown)


getwd()
##las files
pre_2019<-list.files("//snow/projects/Mcclaran_SFM_2023_CLN/2019 MAY/", pattern = "\\.tif$", full.names = TRUE)
post_2019<-list.files("//snow/projects/Mcclaran_SFM_2023_CLN/2019 SEPT/", pattern = "\\.tif$", full.names = TRUE)

pre_2023<-list.files("//snow/projects/Mcclaran_SFM_2023_CLN/2023 JUNE/", pattern = "\\.tif$", full.names = TRUE)
post_2023<-list.files("//snow/projects/Mcclaran_SFM_2023_CLN/2023 OCT/", pattern = "\\.tif$", full.names = TRUE)

pre_2019_las<-list.files("//snow/projects/Mcclaran_SFM_2023_CLN/2019 MAY/", pattern = "\\.las$", full.names = TRUE)
post_2019_las<-list.files("//snow/projects/Mcclaran_SFM_2023_CLN/2019 SEPT/", pattern = "\\.las$", full.names = TRUE)

pre_2023_las<-list.files("//snow/projects/Mcclaran_SFM_2023_CLN/JUNE SURVEY/LAS/", pattern = "\\.las$", full.names = TRUE)
post_2023_las<-list.files("//snow/projects/Mcclaran_SFM_2023_CLN/OCTOBER SURVEY/LAS/", pattern = "\\.las$", full.names = TRUE)


species_chm <- terra::rast(post_2023[[2]])
terra::crs(CHM)

# Locate tree tops
species_ttops <- lidR::locate_trees(species_chm, lidR::lmf(5, hmin = 1))
species_ttops <- sf::st_zm(species_ttops)

# Segment tree crowns
species_crown <- ForestTools::mcws(treetops = species_ttops, CHM = species_chm, format = "polygons", minHeight = 1)
species_crown <- species_crown %>% st_as_sf() %>% st_set_crs(st_crs(species_ttops))



###DOWNLOADING 3DEP LAZ FILES
# Path to the text file with URLs
urls_file <- "//snow/projects/RaBET_CLN/RaBET_upscale/Utah/data/3DEP.txt"

# Directory to save files
save_dir <- "//snow/projects/RaBET_CLN/RaBET_upscale/Utah/data/LiDAR"

# Read URLs from the text file
urls <- readLines(urls_file)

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













































#WGEW#

