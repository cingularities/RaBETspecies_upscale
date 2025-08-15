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

# Function to download files with retries
download_with_retry <- function(url, path, retries = 3) {
  for (i in 1:retries) {
    tryCatch({
      print(paste("Attempt", i, "- Downloading:", url))
      download.file(url, destfile = path, mode = "wb", timeout = 5000)
      return(TRUE)  # Success
    }, error = function(e) {
      print(paste("Download failed on attempt", i, ":", e$message))
    })
  }
  return(FALSE)  # Failed after retries
}

# Loop over each bounding box and make API request
tnm_url <- "https://tnmaccess.nationalmap.gov/api/v1/products"

for (bbox_str in bbox_list) {
  print(paste("Querying TNM API for bounding box:", bbox_str))
  
  query_params <- list(
    bbox = bbox_str,
    datasets = "Lidar Point Cloud (LPC)",
    outputFormat = "JSON",
    max = 10000  # Increase result limit per page
  )
  
  response <- GET(tnm_url, query = query_params)
  
  # Check response
  if (http_status(response)$category != "Success") {
    print(paste("API request failed for bbox:", bbox_str, "-", http_status(response)$message))
    next
  }
  
  # Parse JSON response
  tnm_data <- content(response, "parsed")
  
  # Check if LiDAR data exists
  if (is.null(tnm_data$items) || length(tnm_data$items) == 0) {
    print(paste("No LiDAR data found for bbox:", bbox_str))
    next
  }
  
  # Download all LiDAR files
  for (item in tnm_data$items) {
    file_url <- item$downloadURL
    file_name <- basename(file_url)
    file_path <- file.path(output_dir, file_name)
    
    if (!file.exists(file_path)) {  # Skip if already downloaded
      success <- download_with_retry(file_url, file_path)
      if (!success) {
        print(paste("Failed to download:", file_url))
      }
    } else {
      print(paste("File already exists:", file_path))
    }
  }
}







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
aoi <- st_read('//snow/projects/RaBET_CLN/RaBET_upscale/41/41_upscale_boundary.shp')
aoi <- st_read('//snow/projects/RaBET_CLN/RaBET_upscale/35/GSENM_Boundary/GSENM_Boundary.shp')

aoi_proj <- st_transform(aoi, crs = 32612)  # UTM Zone 12N for Arizona
# Define grid size to create ~30 tiles
n_grids <- 20
grid_size <- sqrt(st_area(aoi_proj) / n_grids)
grid_proj <- st_make_grid(aoi_proj, cellsize = grid_size, square = TRUE)
grid_proj <- st_sf(geometry = grid_proj)
grid_proj <- grid_proj[st_intersects(grid_proj, aoi_proj, sparse = FALSE), ]
# Transform grid back to WGS84
grid <- st_transform(grid_proj, crs = 4326)
# Optional: Save grid to file
#st_write(grid, "aoi_grid_20_MLRA35.shp", delete_dsn = TRUE)
st_write(grid, "aoi_grid_20_MLRA41.shp", delete_dsn = TRUE)
# Plot for visual confirmation
dev.off()
par(mar = c(2, 2, 2, 2))
plot(st_geometry(grid), col = NA, border = "red")
plot(st_geometry(aoi), add = TRUE, col = "blue", border = "black")
message("✅ Grid creation complete.")




library(sf)
library(httr)
#grid <- st_read("aoi_grid_20_MLRA35.shp")  # or wherever your grid is saved
grid <- st_read("aoi_grid_20_MLRA41.shp")  # or wherever your grid is saved
bbox_list <- lapply(1:nrow(grid), function(i) {
  bbox <- st_bbox(grid[i, ])
  paste(bbox$xmin, bbox$ymin, bbox$xmax, bbox$ymax, sep = ",")
})
tnm_url <- "https://tnmaccess.nationalmap.gov/api/v1/products"
total_files_to_download <- 0
for (bbox_str in bbox_list) {
  query_params <- list(
    bbox = bbox_str,
    datasets = "Lidar Point Cloud (LPC)",
    outputFormat = "JSON",
    max = 10000
  )
  response <- tryCatch(GET(tnm_url, query = query_params), error = function(e) e)
  if (!(inherits(response, "error")) && http_status(response)$category == "Success") {
    tnm_data <- content(response, "parsed")
    if (!is.null(tnm_data$items)) {
      total_files_to_download <- total_files_to_download + length(tnm_data$items)
    }
  }
}
cat("📸 Total LiDAR photos (files) available to download:", total_files_to_download, "\n")
bbox_list <- lapply(1:nrow(grid), function(i) {
  bbox <- st_bbox(grid[i, ])
  paste(bbox$xmin, bbox$ymin, bbox$xmax, bbox$ymax, sep = ",")
})
output_dir <- "//snow/projects/RaBET_CLN/RaBET_upscale/41/41_subset"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
library(curl)
download_with_retry <- function(url, final_path, retries = 6) {
  temp_path <- paste0(final_path, ".part")
  for (i in 1:retries) {
    message(sprintf("Attempt %d - Downloading: %s", i, url))
    tryCatch({
      h <- new_handle()
      handle_setopt(h,
                    timeout = 100000,            # allow up to 10 minutes total
                    low_speed_time = 30,      # fail if speed below limit for 30 sec
                    low_speed_limit = 1000    # 1000 bytes/sec = 1 KB/sec threshold
      )
      curl_download(url, destfile = temp_path, handle = h)
      if (file.exists(temp_path) && file.info(temp_path)$size > 0) {
        file.rename(temp_path, final_path)
        return(TRUE)
      } else {
        message(sprintf("⚠️ Temp file is empty or missing after attempt %d.", i))
        unlink(temp_path)
      }
    }, error = function(e) {
      message(sprintf("❌ Download failed on attempt %d: %s", i, e$message))
      Sys.sleep(2 ^ i)
      unlink(temp_path)
    })
  }
  return(FALSE)
}
tnm_url <- "https://tnmaccess.nationalmap.gov/api/v1/products"
total_files_to_download <- 0
successful_downloads <- 0
skipped_existing_files <- 0
for (bbox_str in bbox_list) {
  message(paste("🌐 Querying TNM API for:", bbox_str))
  query_params <- list(
    bbox = bbox_str,
    datasets = "Lidar Point Cloud (LPC)",
    outputFormat = "JSON",
    max = 10000
  )
  response <- tryCatch(GET(tnm_url, query = query_params), error = function(e) e)
  if (inherits(response, "error") || http_status(response)$category != "Success") {
    message(sprintf("⚠️ API request failed for bbox %s: %s", bbox_str, http_status(response)$message))
    next
  }
  tnm_data <- content(response, "parsed")
  if (is.null(tnm_data$items) || length(tnm_data$items) == 0) {
    message(sprintf("ℹ️ No LiDAR data found for bbox: %s", bbox_str))
    next
  }
  total_files_to_download <- total_files_to_download + length(tnm_data$items)
  for (item in tnm_data$items) {
    file_url <- item$downloadURL
    if (is.null(file_url)) {
      message("⚠️ Skipping item with no download URL.")
      next
    }
    file_name <- basename(file_url)
    file_path <- file.path(output_dir, file_name)
    if (!file.exists(file_path)) {
      success <- download_with_retry(file_url, file_path)
      if (!success) {
        message(paste("❌ Failed to download:", file_url))
      } else {
        message(paste("✅ Successfully downloaded:", file_name))
        successful_downloads <- successful_downloads + 1
      }
    } else {
      message(paste("📁 File already exists:", file_name))
      skipped_existing_files <- skipped_existing_files + 1
    }
  }
}
message("🎯 Download Summary:")
message(sprintf("🔢 Total files identified: %d", total_files_to_download))
message(sprintf("📥 Files downloaded: %d", successful_downloads))
message(sprintf("📂 Files already existed: %d", skipped_existing_files))
message(sprintf("❌ Failed or missing: %d", total_files_to_download - successful_downloads - skipped_existing_files))





