#Code written by Cynthia L. Norton, Univserity of Arizona, 2021 
# load the raster and rgdal libraries

setwd("//snow/projects/RaBET_CLN/RaBET_upscale/41")
options(scipen = 100, digits = 4)


library(sf)
library(dplyr)
library(httr)
library(jsonlite)
library(terra)
library(purrr)
library(sf)
library(terra)
library(dplyr)

# Read AOI shapefile and transform to WGS84
aoi <- st_read('//snow/projects/RaBET_CLN/RaBET_upscale/41_subset.shp')

# Transform AOI to a projected CRS (UTM Zone 12N for Arizona, change as needed)
aoi_proj <- st_transform(aoi, crs = 32612)  # Change to an appropriate UTM zone for your region

# Define grid size in meters (adjust based on study needs)
n_grids <- 20
grid_size <- sqrt(st_area(aoi_proj) / n_grids)  # Approximate grid size per cell

# Generate grid in projected CRS
grid_proj <- st_make_grid(aoi_proj, cellsize = grid_size, square = TRUE)

# Convert to sf object
grid_proj <- st_sf(geometry = grid_proj)

# Filter only grid cells intersecting with AOI
grid_proj <- grid_proj[st_intersects(grid_proj, aoi_proj, sparse = FALSE), ]

# Transform grid back to WGS84
grid <- st_transform(grid_proj, crs = 4326)


dev.off()
par(mar = c(2, 2, 2, 2))  # Reduce margins
# Plot to visualize
plot(st_geometry(grid), col = NA, border = "red")
plot(st_geometry(aoi), add = TRUE, col = "blue", border = "black")

# Save grid as shapefile (optional)
st_write(grid, "aoi_grid_20.shp", delete_dsn = TRUE)

print("Grid creation complete!")











# Convert bounding boxes to API-friendly format
bbox_list <- lapply(1:nrow(grid), function(i) {
  bbox <- st_bbox(grid[i, ])
  paste(bbox$xmin, bbox$ymin, bbox$xmax, bbox$ymax, sep = ",")
})

print("Grid creation complete!")

# Output directory for LAS/LAZ files
output_dir <- "//snow/projects/RaBET_CLN/RaBET_upscale/41/41_subset"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)







# Loop through the list of bounding boxes
for (bbox in bbox_list) {
  # Construct API URL directly in the correct format
  url <- paste0("https://tnmaccess.nationalmap.gov/api/v1/products?bbox=", bbox, 
                "&datasets=Lidar%20Point%20Cloud%20%28LPC%29&prodFormats=LAS%2CLAZ&outputFormat=JSON")
  
  # Send GET request
  response <- GET(url)
  
  # Check if the request was successful
  if (status_code(response) == 200) {
    # Parse the JSON response
    tnm_data <- content(response, "parsed")
    
  } else {
    # Print out the error message from the API response to understand the issue
    error_message <- content(response, "text")
    message("Failed to retrieve data for bbox: ", bbox, "\nError message: ", error_message)
  }
}





options(timeout = 5000)  # Set timeout to 120 seconds

# Download all LiDAR files
for (item in tnm_data$items) {
  file_url <- item$downloadURL
  file_name <- basename(file_url)
  file_path <- file.path(output_dir, file_name)
  
  if (!file.exists(file_path)) {  # Skip if already downloaded
    success <- download.file(file_url, file_path)
    if (!success) {
      print(paste("Failed to download:", file_url))
    }
  } else {
    print(paste("File already exists:", file_path))
  }}



print("Download process completed!")  





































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

# Download all files bulk
for (url in urls) {
  download_laz(url, save_dir)
}

# Optional: Check the files
list.files(save_dir)

warnings()


























