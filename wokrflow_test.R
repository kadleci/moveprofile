library(tidyverse)

load("data/wolf_train.rda")
load("data/wolf_test.rda")

devtools::document()
devtools::load_all()

# CREATE MVMT OBJECTS

# Create training data
data_training <- mvmt(data = wolf_train,
                      x = x,
                      y = y,
                      id = id,
                      time = timestamp,
                      crs = 3035,
                      training = TRUE,
                      behavior = behavior)

# Create test data (remove duplicates first)
wolf_test <- wolf_test |>
  distinct(id, timestamp, x, y, .keep_all = TRUE)

data_test <- mvmt(data = wolf_test |> filter(id %in% c("CZE01", "CZE15")),
                  x = x,
                  y = y,
                  id = id,
                  time = timestamp,
                  crs = 3035)

# Nested summary table (mvmt class); stage = raw
data_training
data_test

# Summary for individual animal only
data_training$AUT01_seg1
data_test$CZE15

# PLOTTING RAW DATA
plot(data_test)                        # Plot all animals in the dataset
plot(data_training)
plot(data_test, id = "CZE01")          # Plot single animal
plot(data_training, id = "AUT01")      # For training data, also visualizes movement strategies


# CALCULATE CENTROIDS
# Create centroids; interval controls aggregation: "daily" or by hours (e.g., 1, 2, 12)
# stage = centroids
centroids_training <- centroids(data = data_training,
                                interval = "daily",
                                method = "mean")

centroids_test <- centroids(data = data_test,
                            interval = "daily",
                            method = "mean")

centroids_training
centroids_test
centroids_test$AUT02

plot(centroids_training, id = "AUT01")
plot(centroids_test, id = "CZE01")
plot(centroids_test)
plot(centroids_training)


# CALCULATE NSD (Net Squared Displacement)
# Calculate NSD (type = "2D" or "3D"); for 3D, z (elevation or equivalent) is required
# stage = nsd
nsd_training <- nsd(centroids_training, type = "2D")
nsd_test <- nsd(centroids_test, type = "2D")

nsd_training
nsd_test


# PLOTTING NSD
# 3 plot variants: "trajectory" (centroid trajectory), "nsd" (NSD over time), "both"
plot(nsd_training, id = "AUT01", type = "both")
plot(nsd_training, id = "AUT01")
plot(nsd_test, id = "CZE01")
plot(nsd_test, id = "CZE15", type = "both")
plot(nsd_test)
plot(nsd_test, type = "both")

# For animals with large NSD range, use plot_interactive to find suitable bp_range
plot_interactive(data = nsd_test, id = "CZE13")


# BREAKPOINT DETECTION
# Find breakpoints; for animals without multiple strategies, leave bp_range empty
animal_bp <- nsd_test |>
  breakpoints(id = "CZE15", plot = TRUE,
              bp_range = list(c(150, 220), c(220, 300)),
              step_size = 1,
              min_points = 10,
              gap = 1) |>
  breakpoints(id = "CZE01")


# CLASSIFICATION
# Metrics used for classification
selected_metrics <- c("slope", "r_squared", "rolling_var",
                      "volatility", "reversal_rate", "autocorrelation")

# Show profile metrics for each strategy (without bootstrapping)
profiles(nsd_training, metrics = selected_metrics)

# Classification with different bootstrap options:
# - bootstrap = NULL: no bootstrap
# - bootstrap = "single": bootstrap training data only
# - bootstrap = "double": bootstrap both training and test data
#
# If id is NULL, all animals are processed
# If id = "CZE15", only that animal
# If id = c("CZE01", "CZE15"), only those 2 animals

# Without bootstrap
classify(training_data = nsd_training, animal_bp, id = "CZE01",
         metrics = selected_metrics, bootstrap = NULL, n_boot = 1000)

# Single bootstrap (training data)
classify(training_data = nsd_training, animal_bp, id = "CZE01",
         metrics = selected_metrics, bootstrap = "single", n_boot = 1000)

# Double bootstrap (training + test data)
classify(training_data = nsd_training, animal_bp, id = "CZE01",
         metrics = selected_metrics, bootstrap = "double", n_boot = 100)

# Multiple animals
classify(training_data = nsd_training, animal_bp, id = c("CZE01", "CZE15"),
         metrics = selected_metrics, bootstrap = "double", n_boot = 100)

# All animals
results <- classify(training_data = nsd_training, animal_bp,
                    metrics = selected_metrics, bootstrap = "double", n_boot = 100)


# REVIEW AND ASSIGN STRATEGIES
# Interactive review of classification results
final <- review(results)

# Add classification to GPS data
gps_classified <- add_class(animal_bp, results = final)

plot(gps_classified, id = "CZE15", type = "both")

# CONVERT TO AMT TRACK
# Convert mvmt object to amt track for further analysis
library(amt)
track_CZE01 <- mvmt_to_amt(data = gps_classified, id = "CZE01")
