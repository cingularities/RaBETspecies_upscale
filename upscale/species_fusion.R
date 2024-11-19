#Code Written by Cynthia L. Norton for RaBET and ARSC
#mosaic and upscaling
setwd("//snow/projects/RaBET_CLN/RaBET_upscale/")
#library(raster)
#install.packages('stars')
library(stars)
library(terra)

#update.packages("terra")
gc()
sessionInfo()
unlink(".Rdata")

############ONAQ###################
#rabetflight
onaq_rgb <- list.files("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/outputs/imagery", pattern = ".tif$", full.names = TRUE)
onaq_rgb <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/outputs/onaq_rgb_081424.tif")
onaq_gap <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/outputs/onaq_gap_082124.tif")
onaq_vci <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/outputs/onaq_vci_082124.tif")
onaq_metrics <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/outputs/onaq_metrics_082024.tif")
onaq_eigm <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/outputs/onaq_eigm_082024.tif")
onaq_chm <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/outputs/onaq_chm_082124.tif")
onaq_boundary <- vect("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/ONAQsite/outputs/boundary_ONAQ.shp")

#onaq_rgb <- lapply(onaq_rgb, rast)
#onaq_rgb <- do.call(mosaic, onaq_rgb)
#onaq_rgb <- st_as_stars(onaq_rgb)
# Assuming `onaq_rgb` is a SpatRaster object
#stars::write_stars(onaq_rgb, 'onaq_rgb_081424.tif')

terra::ext(onaq_rgb)
terra::ext(onaq_chm)
terra::ext(onaq_vci)
terra::crs(onaq_rgb)
terra::crs(onaq_chm)
terra::crs(onaq_vci)

#crop and mask CHM based on respective index years
simplified_crs <- "EPSG:32612" # NAD83 / UTM zone 12N


terra::crs(onaq_chm) <-  simplified_crs
terra::crs(onaq_vci) <-  simplified_crs
terra::crs(onaq_metrics) <-  simplified_crs
terra::crs(onaq_eigm) <-  simplified_crs
terra::crs(onaq_gap) <-  simplified_crs
terra::crs(onaq_rgb) <-  simplified_crs


onaq_gap <- terra::project(onaq_gap,simplified_crs)
onaq_vci <- terra::project(onaq_vci,simplified_crs)
onaq_metrics <- terra::project(onaq_metrics,simplified_crs)
onaq_chm <- terra::project(onaq_chm,simplified_crs)
onaq_eigm <- terra::project(onaq_eigm,simplified_crs)
onaq_rgb <- terra::project(onaq_rgb,simplified_crs)

#plot(onaq_rgb_lidar)
onaq_metrics <- st_as_stars(onaq_metrics,along = 56)
onaq_eigm <- st_as_stars(onaq_eigm,along = 9)
onaq_gap <- st_as_stars(onaq_gap,along = 2)

# Assuming `onaq_rgb` is a SpatRaster object
stars::write_stars(onaq_metrics, 'onaq_metrics_082124.tif', along = 56, overwrite = TRUE)
stars::write_stars(onaq_eigm, 'onaq_eigm_082124.tif', along = 9, overwrite = TRUE)
stars::write_stars(onaq_gap, 'onaq_gap_082124.tif', along = 2, overwrite = TRUE)

#plot(onaq_rgb_lidar)
writeRaster(onaq_vci,'onaq_vci_082124.tif', overwrite = TRUE)
writeRaster(onaq_chm,'onaq_chm_082124.tif', overwrite = TRUE)

# Assuming `onaq_rgb` is a SpatRaster object

terra::crs(onaq_rgb)
terra::crs(onaq_chm)
terra::crs(onaq_vci)
terra::crs(onaq_metrics)
terra::crs(onaq_gap)
terra::crs(onaq_eigm)

#check extent
ext(onaq_gap)
ext(onaq_vci)
ext(onaq_chm)
ext(onaq_metrics)
ext(onaq_eigm)
ext(onaq_rgb)

onaq_lidar <- c(onaq_gap, onaq_vci,onaq_metrics,onaq_eigm,onaq_chm)
onaq_lidar_crop <- terra::crop(onaq_lidar,terra::ext(onaq_boundary),extend=TRUE)
ext(onaq_rgb_crop)


onaq_rgb_lidar <- c(onaq_rgb, onaq_lidar_crop)
onaq_lidar_crop <- terra::crop(onaq_lidar,terra::ext(onaq_rgb),extend=TRUE)

#plot(onaq_rgb_lidar)
onaq_rgb_lidar <- st_as_stars(onaq_rgb_lidar,along = 111)

# Assuming `onaq_rgb` is a SpatRaster object
stars::write_stars(onaq_rgb_lidar, 'onaq_rgb_lidar_081924.tif')

windows()
plot(onaq_rgb_lidar[[1]])






























































































##WGEW###
##raster metrics mosaic
#Spectral
#rabetflight
wgew_rgb_list <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/4-Band Ortho Tiles/", pattern = ".tif$", full.names = TRUE)
wgew_rgb_list_2 <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Files/Tucson, AZ 4-Band Imagery Project/4-Band Ortho Tiles/", pattern = ".tif$", full.names = TRUE)

wgew_gap_list <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/gap/", pattern = ".tif$", full.names = TRUE)
wgew_vci_list <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/vci/", pattern = ".tif$", full.names = TRUE)
wgew_metrics_list <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/metrics/", pattern = ".tif$", full.names = TRUE)
wgew_eigm_list <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/eigm/", pattern = ".tif$", full.names = TRUE)
wgew_rumple_list <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/rumple/", pattern = ".tif$", full.names = TRUE)
wgew_chm_list <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/CHM/", pattern = ".tif$", full.names = TRUE)

##CHM for loop
walnutgultch_las = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/Tombstone, AZ Project/Lidar Tiles',pattern="*.las$", full.names=TRUE)
#bigelow_las = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/USGS_ARIZONA/bigelow/',pattern="*.laz$", full.names=TRUE)
limbs_las = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/foliage/',pattern="*.las$", full.names=TRUE)

#wgew <- lapply(wgew, raster)
#wgew_rgb<- do.call(merge, c(wgew, tolerance = 1))
#writeRaster(wgew_merge,
#            file= "wgew_merge.tif",
#            format="GTiff",
#            overwrite=TRUE)

wgew_rgb <- lapply(wgew_rgb_list, rast) 
wgew_gap <- lapply(wgew_gap_list, rast)  
wgew_vci <- lapply(wgew_vci_list, rast)  
wgew_metrics <- lapply(wgew_metrics_list, rast)  
wgew_eigm <- lapply(wgew_eigm_list, rast)  
wgew_rumple <- lapply(wgew_rumple_list, rast)  
wgew_chm <- lapply(wgew_chm_list, rast)  

wgew_rgb_sprc <- sprc(wgew_rgb)
wgew_gap_sprc <- sprc(wgew_gap)
wgew_vci_sprc <- sprc(wgew_vci)
wgew_metrics_sprc <- sprc(wgew_metrics)
wgew_eigm_sprc <- sprc(wgew_eigm)
wgew_rumple_sprc <- sprc(wgew_rumple)
wgew_chm_sprc <- sprc(wgew_chm)

wgew_rgb_mosaic <- terra::mosaic(wgew_rgb_sprc)
wgew_gap_mosaic <- terra::mosaic(wgew_gap_sprc)
wgew_vci_mosaic <- terra::mosaic(wgew_vci_sprc)
wgew_metrics_mosaic <- terra::mosaic(wgew_metrics_sprc)
wgew_eigm_mosaic <- terra::mosaic(wgew_eigm_sprc)
wgew_rumple_mosaic <- terra::mosaic(wgew_rumple_sprc)
wgew_chm_mosaic <- terra::mosaic(wgew_chm_sprc)

windows()
plot(wgew_rgb_mosaic)

windows()
plot(wgew_gap_mosaic)

windows()
plot(wgew_vci_mosaic)

windows()
plot(wgew_metrics_mosaic)

windows()
plot(wgew_eigm_mosaic)

windows()
plot(wgew_rumple_mosaic)

windows()
plot(wgew_chm_mosaic)


#multispectral
terra::writeRaster(wgew_rgb_mosaic,
                    file= "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/4-Band Ortho Tiles/wgew_skyscope_rgb_060324.tif",
                    datatype = "INT1U",overwrite=TRUE)


#multispectral
terra::writeRaster(wgew_gap_mosaic,
                   file= "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/4-Band Ortho Tiles/wgew_skyscope_gap_060324.tif",
                   overwrite=TRUE)

#multispectral
terra::writeRaster(wgew_vci_mosaic,
                   file= "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/4-Band Ortho Tiles/wgew_skyscope_vci_060324.tif",
                   overwrite=TRUE)

#multispectral
terra::writeRaster(wgew_metrics_mosaic,
                   file= "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/4-Band Ortho Tiles/wgew_skyscope_metrics_060324.tif",
                   overwrite=TRUE)

#multispectral
terra::writeRaster(wgew_eigm_mosaic,
                   file= "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/4-Band Ortho Tiles/wgew_skyscope_eigm_060324.tif",
                   overwrite=TRUE)

#multispectral
terra::writeRaster(wgew_rumple_mosaic,
                   file= "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/4-Band Ortho Tiles/wgew_skyscope_rumple_060324.tif",
                   overwrite=TRUE)

#multispectral
terra::writeRaster(wgew_chm_mosaic,
                   file= "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/4-Band Ortho Tiles/wgew_skyscope_chm_060324.tif",
                   overwrite=TRUE)



##LiDAR metric rasters
#wgew_rgb_mosaic <- terra::rast("//snow/projects/RaBET_CLN/RaBET_upscale/Files/metrics/wgew_skyscope_rgb_060324.tif")
wgew_gap_mosaic <- terra::rast("//snow/projects/RaBET_CLN/RaBET_upscale/Files/metrics/wgew_skyscope_gap_060324.tif")
wgew_vci_mosaic <- terra::rast("//snow/projects/RaBET_CLN/RaBET_upscale/Files/metrics/wgew_skyscope_vci_060324.tif")
wgew_metrics_mosaic <- terra::rast("//snow/projects/RaBET_CLN/RaBET_upscale/Files/metrics/wgew_skyscope_metrics_060324.tif")
wgew_eigm_mosaic <- terra::rast("//snow/projects/RaBET_CLN/RaBET_upscale/Files/metrics/wgew_skyscope_eigm_060324.tif")
wgew_rumple_mosaic <- terra::rast("//snow/projects/RaBET_CLN/RaBET_upscale/Files/metrics/wgew_skyscope_rumple_060324.tif")
wgew_chm_mosaic <- terra::rast("//snow/projects/RaBET_CLN/RaBET_upscale/Files/metrics/wgew_skyscope_chm_060324.tif")

















#CROP and mask or resample if needed, all layers must STACK
getwd()
tif<- raster('//snow/2018/WGEW/camera/WGER_RGB.tif')

#load crop shapefile
crop <- shapefile("//snow/projects/RaBET/RaBET_species/NEON_WGEW/WG_Ownership/WG_dissolve.shp") #WGER_crop.shp")
plot(crop)
e <- extent(crop)


#crop and mask CHM based on respective index years
CHM_2021_crop <- crop(CHM_2021, NDVI_2021)
CHM_2021_mask <- mask(CHM_2021_crop, NDVI_2021)



plot(NDVI_2020)
plot(NDVI_2019)
plot(NDVI_2018)

#stack all layers
NEON_2021 <- stack(NDVI_2021,NDWI_2021,PRI_2021,SWIRI_2021,SAVI_2021, 
                   PRI2_2021,CACTI_2021,CACTI2_2021,MTCI_2021,CI_2021,
                   CAI_2021,CELL_2021,CELL2_2021,NDNI_2021, CHM_2021)


#crop layers based on study area extent
NEON_2021_crop <- crop(NEON_2021, e) 

#mask based on study area extent
NEON_2021_mask <- mask(NEON_2021_crop, crop)


WGEW_crop <- crop(tif, e) 
WGEW_crop_mask <- mask(tif, crop)
writeRaster(WGEW_crop_mask, filename = "WGEW_crop_mask.tif",overwrite=TRUE)=
  
  gc()
#export
writeRaster(NEON_2021_mask, filename = "NEON_WGEW_indices_2021_mask.tif",overwrite=TRUE)
writeRaster(NEON_2020_mask, filename = "NEON_WGEW_indices_2020_mask.tif",overwrite=TRUE)
writeRaster(NEON_2019_mask, filename = "NEON_WGEW_indices_2019_mask.tif",overwrite=TRUE)
writeRaster(NEON_2018_mask, filename = "NEON_WGEW_indices_2018_mask.tif",overwrite=TRUE)# warnings()
writeRaster(NEON_2017_mask, filename = "NEON_WGEW_indices_2017_mask.tif",overwrite=TRUE)







































#might be needed
NEON_2021_extent <- setExtent(NEON_2021_mask, e)
NEON_2021_resample <- resample(NEON_2021_mask, NDVI_2021)
NEON_2020_extent <- setExtent(NEON_2020_mask, e)
NEON_2020_resample <- resample(NEON_2020_mask, NDVI_2021)
NEON_2019_extent <- setExtent(NEON_2019_mask, e)
NEON_2019_resample <- resample(NEON_2019_mask, NDVI_2021)
NEON_2018_extent <- setExtent(NEON_2018_mask, e)
NEON_2018_resample <- resample(NEON_2018_mask, NDVI_2021)
NEON_2017_extent <- setExtent(NEON_2017_mask, e)
NEON_2017_resample <- resample(NEON_2017_mask, NDVI_2021)

#NDRE_2018 <- setExtent(NDRE_2018, NDVI_2018)
#NDRE_2018 <- resample(NDRE_2018, NDVI_2018)

#SPRUCE_2018 <- setExtent(SPRUCE_2018, NDVI_2018)
#SPRUCE_2018 <- resample(SPRUCE_2018, NDVI_2018)


#CONIFER_2018 <- setExtent(CONIFER_2018, NDVI_2018)
#CONIFER_2018 <- resample(CONIFER_2018, NDVI_2018)
















for(fileName in bigelow_las){
  #Bring point cloud into Rstudio
  #Identify ground points using a cloth simulation filter algorithm
  
  NEONpoints = readLAS(fileName)
  NEON_DTM = lidR::rasterize_terrain(NEONpoints)
  lidR::plot(NEON_DTM)
  #Calculate vegetation height above the ground
  NEON_DSM = lidR::normalize_height(NEONpoints_classified, NEON_DTM)
  #Remove points that are below 0
  #NEON_DSM_clean = lidR::filter_poi(NEON_DSM, Z < 15,Z > 0)
  
  
  #plot(NEON_DSM_clean)
  
  #Create canopy height model(raster) from the normalized canopy points
  NEON_CHM = rasterize_canopy(NEON_DSM, res = 0.5, p2r(subcircle = 0.3, na.fill = NULL))
  windows()
  lidR::plot(NEON_CHM)
  #Export the Canopy Height Model to a .tif
  writeRaster(NEON_CHM,   
              filename = paste("//snow/projects/Mcclaran_SFM_2023/JUNE_SURVEY/CHM/",substr(fileName, 51,54),"_CHM"),
              format="GTiff",
              overwrite=TRUE)
}

terra::writeRaster(NEON_CHM,   
                   "//snow/projects/Mcclaran_SFM_2023/JUNE_SURVEY/CHM/21_2_CHM.tif",
                   overwrite=TRUE)

fileName




CHM2018 <- list.files(path = "//snow/projects/RaBET/RaBET_species/NEON_SRER/lidar", pattern = ".tif$", full.names = TRUE)
CHM2018 <- lapply(CHM2018, raster)
CHM2018final <- do.call(merge, c(CHM2018, tolerance = 1))
writeRaster(CHM2018final,
            file= "CHM2018final_SRER",
            format="GTiff",
            overwrite=TRUE)
getwd()

CHM2019 <- list.files(path = "//snow/projects/RaBET/RaBET_species/NEON_SRER/lidar/RaBET_SRER_2022_ARS", pattern = ".tif$", full.names = TRUE)
CHM2019 <- lapply(CHM2019, raster)
CHM2019final <- do.call(merge, c(CHM2019, tolerance = 1))
writeRaster(CHM2019final,
            file= "CHM2022final_SRER_rabet",
            format="GTiff",
            overwrite=TRUE)
getwd()

DTM2018 <- list.files(path = "//snow/projects/RaBET/RaBET_species/NEON_WGER/lidar/DTM", pattern = ".tif$", full.names = TRUE)
DTM2018 <- lapply(DTM2018, raster)
DTM2018final <- do.call(merge, c(DTM2018, tolerance = 1))
writeRaster(DTM2018final,
            file= "DTM2018final_WGER",
            format="GTiff",
            overwrite=TRUE)




crop <- shapefile("P:/RaBET/Subset/crop.shp")



variables <- raster('P:/RaBET/Results/CHM2017final.tif')
e <- extent(crop)
x <- crop(variables, e) 
mask <- mask(x, crop)
writeRaster(mask, filename = "crop_CHM2017final.tif")


variables <- raster('P:/RaBET/Results/CHM2018final.tif')
e <- extent(crop)
x <- crop(variables, e) 
mask <- mask(x, crop)
writeRaster(mask, filename = "crop_CHM2018final.tif")



variables <- raster('P:/RaBET/Results/CHM2019final.tif')
e <- extent(crop)
x <- crop(variables, e) 
mask <- mask(x, crop)
writeRaster(mask, filename = "crop_CHM2019final.tif")






















##upscale state lidar

