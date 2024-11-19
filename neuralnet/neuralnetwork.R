#Script Written by Cynthia L. Norton
#neuralnet for classification
#Install necessary packages if not already installed
# Set working directory (if not set already)
setwd("//snow/projects/RaBET_CLN/RaBET_upscale/")
# Set working directory (if not already set)
setwd("//snow/projects/RaBET_CLN/RaBET_upscale/")

# Install necessary packages
install.packages(c("reticulate", "remotes", "terra", "sf", "ForestTools", "dplyr", "keras", "tensorflow", "abind", "lidR"))

# Load required libraries
library(terra)
library(sf)
library(ForestTools)
library(dplyr)
library(keras)
library(tensorflow)
library(abind)
library(reticulate)
library(lidR)

# Install development versions of reticulate, tensorflow, and keras from GitHub
remotes::install_github(sprintf("rstudio/%s", c("reticulate", "tensorflow", "keras")))

# Step 1: Set up Python environment for TensorFlow and Keras using reticulate
# Remove any existing Miniconda setup
reticulate::miniconda_uninstall()  # Clean slate (Optional, if you're starting fresh)

# Install Miniconda
reticulate::install_miniconda()

# Install required Python packages via reticulate's conda interface
conda_install("r-reticulate", "python=3.10")
conda_install("r-reticulate", "tensorflow")

# Set the correct Python environment (adjust to your actual path)
use_python("//snow/Users/cnorton1/AppData/Local/r-miniconda/envs/r-reticulate/python310.dll", required = TRUE)

# Install Keras and TensorFlow within this Python environment
keras::install_keras()

# Check installation (optional but recommended)
tensorflow::as_tensor("Hello World")

# Step 2: Load raster and point data
onaq_rgb_lidar <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/onaq_rgb_lidar_081924.tif")
onaq_chm <- rast("//snow/projects/RaBET_CLN/RaBET_upscale/Utah/onaq_chm_082124.tif")
onaq_points <- st_read("//snow/projects/RaBET_CLN/RaBET_species/RESULTS/ONAQ/FinalOutputs/ONAQ_points_112122_AC_CLN.shp")

# Step 3: Crop CHM to match the RGB Lidar extent
onaq_chm <- crop(onaq_chm, onaq_rgb_lidar)

# Step 4: Detect tree tops
tree_tops <- locate_trees(onaq_chm, lmf(ws = 2))  # Adjust window size as needed

# Step 5: Outline canopies using the watershed algorithm
crowns <- mcws(treetops = tree_tops, CHM = onaq_chm, minHeight = 0)

# Step 6: Convert crowns to polygons
crown_polygons <- as.polygons(crowns)

# Convert crown polygons to sf object
crown_polygons_sf <- st_as_sf(crown_polygons)

# Step 7: Merge canopy outlines with ONAQ points
merged_points_polygons <- st_join(onaq_points, crown_polygons_sf, join = st_intersects) %>% na.omit()

# Step 8: Extract raster values based on polygons
# Convert the sf object to SpatVector for compatibility with `terra`
merged_points_polygons_vect <- vect(merged_points_polygons)

# Extract values from the raster stack using the SpatVector polygons
extracted_values <- terra::extract(onaq_rgb_lidar, merged_points_polygons_vect,  bind = TRUE)
extracted_values_sf <- st_as_sf(extracted_values)

# Step 9: Add woody cover classification labels (based on example thresholds)
# Ensure that extracted_values contains a column representing woody cover (adjust according to your data)
# Example: woody cover class based on a feature (e.g., NDVI or CHM height)
extracted_values_sf$class <- cut(extracted_values_sf$Id, 
                              breaks = c(1, 2, 3,4, 5, 6, 7,8),
                              labels = c("Class 1", "Class 2", "Class 3", "Class 4", "Class 5", "Class 6", "Class 7"),
                              include.lowest = TRUE)

# Step 10: Preprocess data for Keras
# Convert class labels to one-hot encoding
extracted_values$class <- as.factor(extracted_values$class)
y <- to_categorical(as.numeric(extracted_values$class) - 1, num_classes = 7)

# Select relevant features for training
X <- as.matrix(extracted_values[, -which(names(extracted_values) == "class")])

# Step 11: Split the dataset into training and validation sets
set.seed(123)  # For reproducibility
train_indices <- sample(seq_len(nrow(X)), size = 0.7 * nrow(X))

X_train <- X[train_indices, ]
y_train <- y[train_indices, ]
X_val <- X[-train_indices, ]
y_val <- y[-train_indices, ]

# Step 12: Define the Keras classification model
model <- keras_model_sequential() %>%
  layer_dense(units = 128, activation = 'relu', input_shape = ncol(X)) %>%
  layer_dropout(rate = 0.4) %>%
  layer_dense(units = 64, activation = 'relu') %>%
  layer_dropout(rate = 0.3) %>%
  layer_dense(units = 32, activation = 'relu') %>%
  layer_dense(units = 7, activation = 'softmax')  # 7 classes for woody cover

# Step 13: Compile the model
model %>% compile(
  loss = 'categorical_crossentropy',
  optimizer = optimizer_adam(),
  metrics = c('accuracy')
)

# Step 14: Train the model
history <- model %>% fit(
  X_train, y_train,
  epochs = 50,
  batch_size = 32,
  validation_data = list(X_val, y_val),
  verbose = 1
)

# Step 15: Evaluate the model on the validation data
model %>% evaluate(X_val, y_val)

# Step 16: Predict woody cover class on validation data
predictions <- model %>% predict_classes(X_val)

# Convert predictions back to class labels for interpretation
predicted_classes <- factor(predictions + 1, labels = levels(extracted_values$class))

# Step 17: Visualize the results (Confusion matrix or accuracy plot)
library(caret)

confusionMatrix(predicted_classes, as.factor(extracted_values$class[-train_indices]))

# Optional: Save the model
save_model_hdf5(model, filepath = "woody_cover_classification_model.h5")
