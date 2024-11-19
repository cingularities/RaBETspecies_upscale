# 20230807 Rodden 
# code for 2017, 2018 and 2019 because 2021 has different extensions (.laz instead of .las); easier just to make a new script for it
# code so far:
# 1. loop to input all SRER plots and generate a list of tile coordinates. Handy to have entire list of plots available for future analysis

# 2. Using 3 test plots, loop to change file path names with new years and coords and make a dataframe (lasoutput_df) that has the filenames along with a wildcard symbol because some of the filenames in RaBET have an extra word appended to the end.

# 3. Parse the actual file names in the directory and convert the wildcard names into actual names in a new dataframe (lasoutput2_df) so they can be read into a las file. Also enumerate the LAS 40x40 plot output names in order to call them in the structural analysis operation. Print lasoutput2_df.csv so as to be able to call it later without rerunning everything

#4. Read in lasoutput2_df, read in the las tiles, clean and clip them to 40m2 and output them with appropriate (above) names. FIX CUSTOM DIRECTORY PATHS IN CODE

#5. Read in the created las 40m2 tiles and output the structural calculations into a data matrix. Append these metrics for each plot and year into a new dataframe.

#6. Structural metrics: sd.sd calculation changed from 3rd column (40 values) of sd.1m2 to sd of all 1600 values of sd.1m2. "sd.sd <- sd(sd.1m2[,3], na.rm = TRUE)" is changed to "sd(sd.1m2@data@values, na.rm = TRUE)"

############### Packages ################### 
library(lidR)
library(gstat)
library(raster)

############### Set working directory ######
#set the working of the downloaded tutorial folder

wd <- "C:/Users/IER/OneDrive - University of Arizona/_Structural Diversity and Ecosystem health/R files/outputs/lidar"
setwd(wd)
getwd()

##############################################################################################
# Loop to generate tile coords from plot coords
############################################################################################

# 2023-06-21
# Data table of all SRER plot locations
Plots <- data.frame(
  PlotID = c("SRER_001", "SRER_002", "SRER_003", "SRER_004", "SRER_005", "SRER_006", "SRER_007", "SRER_008", "SRER_009", "SRER_010", "SRER_011", "SRER_012", "SRER_013", "SRER_014", "SRER_015", "SRER_016", "SRER_017", "SRER_018", "SRER_019", "SRER_020", "SRER_021", "SRER_022", "SRER_023", "SRER_024", "SRER_025", "SRER_026", "SRER_027", "SRER_028", "SRER_029", "SRER_030"),
  
  x = c(517136.8785, 513565.119, 507836.419, 517468.1152, 516657.4077, 508498.1811, 511827.4391, 517526.9164, 515637.9048, 508586.857, 512217.0163, 514166.5479, 510057.1188, 510687.6924, 518486.7336, 514467.0567, 510476.1293, 508676.8076, 514767.6278, 511707.2517, 513657.9084, 503516.8047, 513446.9681, 518306.8206, 507327.9574, 514796.723, 516086.0747, 509546.6185, 512546.2981, 515905.8444),
  
  y = c(3525169.037, 3526071.748, 3522771.024, 3530117.18, 3521477.49, 3517789.018, 3529099.347, 3525709.643, 3523220.363, 3518330.139, 3523309.351, 3526041.471, 3519352.972, 3526487.705, 3517641.99, 3529970.647, 3528560.566, 3529129.143, 3524987.57, 3515210.648, 3517278.041, 3520640.178, 3524121.186, 3519800.186, 3515598.574, 3521990.024, 3523970.902, 3526970.537, 3526490.517, 3530872.961)
  
)



# Loop over rows and print values
for (i in 1:nrow(Plots)) {
  PlotID <- Plots$PlotID[i]
  x <- Plots$x[i] # plot centroid
  y <- Plots$y[i]
  xx <- floor(x / 1000) * 1000 # SW coord of relevant tile
  yy <- floor(y / 1000) * 1000
  cat("plot:", PlotID, "plot centroid:", x, y, ";", "tile:", xx, yy, "\n") 
  
  
}

##########################################################################
#*************************************************************************
# Loop to change file path names with new years and coords and make a dataframe
#########################################################################

library
library(lidR)
library(gstat)
library(raster)
library(fs)

# Create an empty dataframe to store iterative outputs
lasoutput_df <- data.frame(PlotID = character(), Year = character(), Pathname = character(), X = numeric(), Y = numeric(), stringsAsFactors = FALSE)

# Data table of NEON plot centroids
Plots <- data.frame(
  PlotID = c("SRER10", "SRER07", "SRER14"),
  x = c(508587, 511827, 510688),
  y = c(3518330, 3529099, 3526488)
)

# list directory for later pattern matching
known_directory <- "V:/RaBET/RaBET_species/NEON_SRER/" 
# List all files in the known drive or root directory
# all_files <- list.files(path = known_directory, recursive = TRUE, full.names = TRUE)

# Loop over rows and print values
for (i in 1:nrow(Plots)) {
  PlotID <- Plots$PlotID[i]
  x <- Plots$x[i]
  y <- Plots$y[i]
  xx <- floor(x / 1000) * 1000 # SW coord of relevant tile
  yy <- floor(y / 1000) * 1000
  
  print(PlotID) # ID for each set of pathnames
  cat("plot centroid:", x, y, "\n")
  cat("tile coordinates:", xx, yy, "\n")
  
  # List of filenames of a sample tile for each desired index
  filenames <- "V:/RaBET/RaBET_species/NEON_SRER/2017/pointcloud/NEON_D14_SRER_DP1_508000_3518000_classified_point_cloud.las"
  
  
  # List of years
  years <- c(2017, 2018, 2019)
  
  # Function to replace the year and coordinates in the filename
  replace_year <- function(filepath, year) {
    # Replace the year in the file path
    
    new_filepath <- gsub("\\b20\\d{2}(?!\\d)", as.character(year), filepath, perl = TRUE) # matches a 4-digit number starting with "20" but ensures that it is not part of a larger number.
    new_filepath <- sub("_\\d{6}_", paste0("_", xx, "_"), new_filepath) # replace 6-digit x coord
    new_filepath <- sub("_\\d{7}_", paste0("_", yy, "_"), new_filepath) # replace 7-digit y coord
    new_filepath <- sub("cloud.las", paste0("cloud*.las"), new_filepath) #add wildcard
    
    return(new_filepath)
  }
  
  # # Replace the year in each filename with each year in the list
  new_filename <- sapply(filenames, function(filename) {
    sapply(years, function(year) replace_year(filename, year))
  })
  
  # Output the new filenames
  print(new_filename)
  
  
  
  # Generate the output for each iteration
  lasoutput <- paste0(new_filename)
  
  
  
  # Append the output to the dataframe
  lasoutput_df <- rbind(lasoutput_df, data.frame(PlotID = PlotID, Year = years, Pathname = lasoutput, X = x, Y = y, stringsAsFactors = FALSE))
  
}

print(lasoutput_df)

#####################################################################################
# Change the wildcarded pathnames into the actual pathnames by pattern matching
# Put the outputs into a new dataframe: lasoutput2_df

# Create an empty dataframe to store iterative outputs
lasoutput2_df <- data.frame(PlotID = character(), Year = character(), Pathname = character(), Lasname = character(), X = numeric(), Y = numeric(), stringsAsFactors = FALSE)

# Call values from lasoutput_df

for (i in 1:nrow(lasoutput_df)) {
  unique_filename <- lasoutput_df$Pathname[i] 
  x <- lasoutput_df$X[i]
  y <- lasoutput_df$Y[i]
  PlotID <- lasoutput_df$PlotID[i]
  Year <- lasoutput_df$Year[i]
  
  
  # Find all files that match the wildcard pattern in the known drive or root directory
  matching_files <- fs::dir_ls(path = path(known_directory), glob = unique_filename, recurse = TRUE)
  
  # Convert the file paths to character vector
  matching_files <- as.character(matching_files)
  output <- paste0(matching_files)
  print(output)
  
  lasname <- paste0(PlotID, "_", Year, ".las") # create unique file name
  print(lasname)
  
  lasoutput2_df <- rbind(lasoutput2_df, data.frame(PlotID = PlotID, Year = Year, Pathname = output, Lasname = lasname, X = x, Y = y, stringsAsFactors = FALSE))
}

print(lasoutput2_df)
write.csv(lasoutput2_df, "C:/Users/IER/OneDrive - University of Arizona/_Structural Diversity and Ecosystem health/R files/outputs/lidar/lasoutput2_df.csv", row.names=FALSE)


##############################################################################
# Crop the DF outputs to 40x40 plots
##############################################################################
getwd()
lasoutput2_df = read.csv("C:/Users/IER/OneDrive - University of Arizona/_Structural Diversity and Ecosystem health/R files/outputs/lidar/lasoutput2_df.csv")

for (i in 1:nrow(lasoutput2_df)) {
  Pathname <- lasoutput2_df$Pathname[i] # define the elements of the dataframe
  x <- lasoutput2_df$X[i]
  y <- lasoutput2_df$Y[i]
  PlotID <- lasoutput2_df$PlotID[i]
  Year <- lasoutput2_df$Year[i]
  
  
  lasfile <-readLAS(Pathname) # read in tile
  cleanlas <- classify_noise(lasfile, sor(k = 10, m = 3, quantile = FALSE))
  cleanedtile <- filter_poi(cleanlas, Classification != LASNOISE)
  
  #Cut out a 200 x 200 m buffer by adding 100 m to easting and 
  #northing coordinates (x,y).
  data.200m <- 
    clip_rectangle(cleanedtile,
                   xleft = (x - 100), ybottom = (y - 100),
                   xright = (x + 100), ytop = (y + 100))
  
  #Correct for ground height using a kriging function to interpolate 
  #elevation from ground points in the .laz file.
  #If the function will not run, then you may need to checkfor outliers
  #by adjusting the 'drop_z_' arguments when reading in the .laz files.
  dtm <- grid_terrain(data.200m, 1, kriging(k = 10L))
  data.200m <- normalize_height(data.200m, dtm)
  
  
  #Clip 20 m out from each side of the easting and northing 
  #coordinates (x,y).
  data.40m <- 
    clip_rectangle(data.200m, 
                   xleft = (x - 20), ybottom = (y - 20),
                   xright = (x + 20), ytop = (y + 20))
  
  data.40m@data$Z[data.40m@data$Z <= .2] <- NA  
  #This line filters out all z_vals below .2 m as we are more 
  #interested in shrubs/trees and not tiny grasses. 
  #Can be changed to zero or another height depending on interests. 
  
  lasname <- paste0(PlotID, "_", Year, ".las") # create unique file name
  print(lasname)
  writeLAS(data.40m, lasname)
  plot(data.40m)
  
}

################################################################################


#************************************************************8



## ----calculate-structural-diversity-metrics

############# Structural diversity metrics  ######
library(lidR)
library(gstat)
library(raster)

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
  cells <- length(chm@data@values) 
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

