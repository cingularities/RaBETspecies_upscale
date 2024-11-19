#Script Written by Cynthia L. Norton
#neuralnet for classification
#Install necessary packages if not already installed
setwd("//snow/projects/RaBET_CLN/RaBET_upscale/")

# Load necessary libraries
library(terra)
library(sf)
library(ForestTools)
library(dplyr)
library(keras)
library(tensorflow)
library(abind)

# Load data
onaq_rgb_lidar <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/onaq_rgb_lidar_081924.tif")
onaq_chm <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/onaq_chm_082124.tif")
onaq_points <- st_read("//snow/projects/RaBET_CLN/RaBET_species/RESULTS/ONAQ/FinalOutputs/ONAQ_points_112122_AC_CLN.shp")


#Code written by Cynthia L. Norton, Univserity of Arizona, 2020 
#The code was used to classify ONAQ scenes for species specific woody vegetation using LiDAR and Hyperspectral data.
#loadlibraries
library(doParallel)
library(foreach)
library(randomForest)
library(rpart)
library(tidyverse)
library(rgdal)
library(tcltk)
library(rgeos)
library(broom)
library(caret)
library(terra)
library(dismo)
library(cubeview)
library(e1071)
library(dplyr)
library(snow)
#library(C50)

#.libPaths()
##Import indices and Elevation Models
#Trait variables
#2019

#setting working directory
setwd("//snow/projects/RaBET/RaBET_species/RESULTS/ONAQ/") 

#input raster stack
ONAQ_indices <-stack("//snow/projects/RaBET/RaBET_species/RESULTS/ONAQ/WGER_indices_chm_2018_082123.tif") %>% dropLayer(18)

#renaming raster layers to match training points
names(ONAQ_indices) <- c('NDVI_2018','NDWI_2018','PRI_2018','SWIRI_2018','SAVI_2018',
                         'PRI2_2018','CACTI_2018','CACTI2_2018','MTCI_2018','CI_2018',
                         'CAI_2018','CELL_2018','CELL2_2018','NDNI_2018','CONIFER_2018','SPRUCE_2018', 'NDRE_2018','CHM_2018') #renaming raster layers to match training points

#if more than oneyear, stack all years 
ONAQ_indices <- stack(ONAQ_2021_indices,ONAQ_2018_indices,ONAQ_2017_indices)

#rename all years layers
names(ONAQ_indices) <- c('NDVI_2021','NDWI_2021','PRI_2021','SWIRI_2021','SAVI_2021',
                         'PRI2_2021','CACTI_2021','CACTI2_2021','MTCI_2021','CI_2021',
                         'CAI_2021','CELL_2021','CELL2_2021','NDNI_2021','CHM_2021',
                         'NDVI_2018','NDWI_2018','PRI_2018','SWIRI_2018','SAVI_2018',
                         'PRI2_2018','CACTI_2018','CACTI2_2018','MTCI_2018','CI_2018',
                         'CAI_2018','CELL_2018','CELL2_2018','NDNI_2018','CHM_2018',
                         'NDVI_2017','NDWI_2017','PRI_2017','SWIRI_2017','SAVI_2017',
                         'PRI2_2017','CACTI_2017','CACTI2_2017','MTCI_2017','CI_2017',
                         'CAI_2017','CELL_2017','CELL2_2017','NDNI_2017','CHM_2017')


#TRAINING
#read in traindata CSV removing ID column
trainData_indices <- read.csv("//snow/projects/RaBET/RaBET_species/RESULTS/ONAQ/ONAQ_trainingindices_2018_082123.csv") %>% dplyr::select(-c(X))%>% select(-c(18)) #read in traindata CSV removing ID column
names(trainData_indices) <- c('NDVI_2018','NDWI_2018','PRI_2018','SWIRI_2018','SAVI_2018',
                              'PRI2_2018','CACTI_2018','CACTI2_2018','MTCI_2018','CI_2018',
                              'CAI_2018','CELL_2018','CELL2_2018','NDNI_2018','CONIFER_2018','SPRUCE_2018', 'NDRE_2018','CHM_2018','class') #renaming raster layers to match training points


trainData_indices <- read.delim("//gaea/projects/RaBET/RaBET_species/landuse/training_ONAQ_082123.txt", sep = ",")%>%
  rename(class = 2, species=3,NDVI_2018 = 4, NDWI_2018 = 5,PRI_2018= 6,SWIRI_2018= 7,SAVI_2018= 8,
         PRI2_2018= 9,CACTI_2018= 10,CACTI2_2018= 11,MTCI_2018= 12,CI_2018= 13,
         CAI_2018= 14,CELL_2018= 15,CELL2_2018= 16,NDNI_2018= 17,CONIFER_2018= 18,SPRUCE_2018= 19, NDRE_2018= 20, CHM_2018 = 22) %>%
  select(-c(1,3,21))



#RANDOMFOREST
### Starts timer.
ptm <- proc.time()

#RANDOM FOREST CLASSIFICATON
#creating the model
modelRF<-randomForest(as.factor(class)~.,data=trainData_indices,ntree=500,importance=TRUE, na.action = na.exclude) 


#Predict
#starting a cluster for faster processing
beginCluster(10)

#starting a cluster and applying the classification model to 
speciesspecific_rf_SRER <- clusterR(ONAQ_indices, predict, args=list(modelRF, na.rm=T,type="class")) 

#end cluster
endCluster()


### Stops timer.
proc.time() - ptm

#Export raster
writeRaster(speciesspecific_rf_SRER, 
            filename="speciesspecific_RF_082123_ONAQ_2018.tif",
            format="GTiff",
            options="COMPRESS=LZW",
            overwrite = TRUE,
            NAflag = -9999)
#plot(speciesspecific_rf_SRERÛ)





















































#CART CLASSIFICATION
ptm <- proc.time()
modelCART <- rpart(class~., data=trainData_indices, method = 'class',minsplit = 5)



#Predict
#speciesspecific_cart <- predict(ONAQ_indices, modelCART, type='class', na.rm=TRUE)
beginCluster(15)

speciesspecific_cart_indices <- clusterR(ONAQ_indices, predict, args=list(modelCART, na.rm=T,type="class"))


endCluster()



SRER_masked <- mask(speciesspecific_cart_indices, crop)

#plot(modelCART)
#text(modelCART, digits = 3)
#ONAQclass <- c("bareground", "grass", "mesquite","cactus","lotebush", "paloverde", "creosote")
#classdf <- data.frame(classvalue1 = c(1,2,3,4,5,6,7), classnames1 = ONAQclass)
### Stops timer.
proc.time() - ptm

#PLOT
#plot(speciesspecific_cart)

#Export
#writeRaster(SRER_masked, 
#            filename="speciesspecific_cart_102821_naomit_outliers.rm_5minsplit.tif",
#            format="GTiff",
#            options="COMPRESS=LZW",
#            overwrite = TRUE,
#            NAflag = -9999)

gc()
#plot(SRER_masked)







setwd("P:/RaBET/Results")
























### Starts timer.
ptm <- proc.time()



#SVM CLASSIFICATION
modelSVM <- svm(class~., data=trainData_indices, kernel ="linear", type = 'C-classification',  cost = 0.125, gamma = 128,scale = TRUE, na.action = na.exclude)

#Predict
#speciesspecific_svm <- predict(ONAQ_indices, modelSVM)
beginCluster(15)

speciesspecific_svm_indices <- clusterR(ONAQ_indices, raster::predict, args=list(modelSVM))


endCluster()


SRER_masked <- mask(speciesspecific_svm_indices, crop)
### Stops timer.
proc.time() - ptm

ONAQclass <- c("bareground", "grass", "mesquite","cactus","lotebush", "paloverde", "creosote")
classdf <- data.frame(classvalue1 = c(1,2,3,4,5,6,7), classnames1 = ONAQclass)

#PLOT
#plot(speciesspecific_cart)

#Export
#writeRaster(SRER_masked, 
#            filename="speciesspecific_SVM_102821_naomit_indices_outliers.rm_cost0.125_gamm128.tif",
#            format="GTiff",
#            options="COMPRESS=LZW",
#            overwrite = TRUE,
#           NAflag = -9999)

gc()
#plot(SRER_masked)


summary(modelSVM)

