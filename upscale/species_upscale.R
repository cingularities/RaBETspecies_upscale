#Code Written by Cynthia L. Norton for RaBET and ARSC
#mosaic and upscaling
setwd("//snow/projects/RaBET_CLN/RaBET_upscale/Files/")
#library(raster)
library(terra)
sessionInfo()
unlink(".Rdata")
#Spectral
#rabetflight
walnutgulch <- list.files(path = "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/4-Band Ortho Tiles/", pattern = ".tif$", full.names = TRUE)
#walnutgulch <- lapply(walnutgulch, raster)
#walnutgulch_rgb<- do.call(merge, c(walnutgulch, tolerance = 1))
#writeRaster(walnutgulch_merge,
#            file= "walnutgulch_merge.tif",
#            format="GTiff",
#            overwrite=TRUE)

walnutgulch_rgb <- lapply(walnutgulch, rast)  
walnutgulch_sprc <- sprc(walnutgulch_rgb)
walnutgulch_rgb_mosaic <- terra::mosaic(walnutgulch_sprc)

plot(walnutgulch_rgb_mosaic)
terra::writeRaster(walnutgulch_rgb_mosaic, file= "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/4-Band Ortho Tiles/wgew_skyscope_RGB_mosaic_43024.tif",
            filetype = "GTiff", overwrite = TRUE, 
            datatype = "INT1U", options = "COMPRESS=LZW")

#multispectral
terra::writeRaster(walnutgulch_rgb_mosaic,
            file= "//snow/projects/RaBET_CLN/RaBET_upscale/Files/WGEW_ARS_2022/Tombstone, AZ Project/4-Band Ortho Tiles/wgew_skyscope_RGB_mosaic_43024.tif",
            overwrite=TRUE)



##raster metrics mosaic
##CHM for loop
walnutgultch_las = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/Tombstone, AZ Project/Lidar Tiles',pattern="*.las$", full.names=TRUE)
bigelow_las = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/USGS_ARIZONA/bigelow/',pattern="*.laz$", full.names=TRUE)
limbs_las = list.files('//snow/projects/RaBET_CLN/RaBET_upscale/Files/foliage/',pattern="*.las$", full.names=TRUE)



#metrics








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

