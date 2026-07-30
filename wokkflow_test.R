library(tidyverse)
library(moveprofile)


data("wolf_profiles")
data("wolf_unknown")


# CREATE MVMT OBJECTS

# Create reference (profiles) data
data_profile <- mvmt(data = wolf_profiles,
                      x = x,
                      y = y,
                      id = id,
                      time = timestamp,
                      crs = 3035,
                      profile = TRUE,
                      strategy = strategy)

# Create unknown data (remove duplicates first)
wolf_unknown <- wolf_unknown |>
  distinct(id, timestamp, x, y, .keep_all = TRUE)

data_test <- mvmt(data = wolf_unknown,
                  x = x,
                  y = y,
                  id = id,
                  time = timestamp,
                  crs = 3035)

# Nested summary table (mvmt class); stage = raw
data_profile
data_test

# Summary for individual animal only
data_profile[["29456_seg1"]]
data_test[["103216"]]

# PLOTTING RAW DATA
plot(data_test)                        # Plot all animals in the dataset
plot(data_profile)
plot(data_test, id = "103216")          # Plot single animal
plot(data_profile, id = "29456") # For profile data, also visualizes movement strategies


# CALCULATE CENTROIDS
# Create centroids; interval controls aggregation: "daily" or by hours (e.g., 1, 2, 12)
# stage = centroids
centroids_profile <- centroids(data = data_profile,
                                interval = "daily",
                                method = "mean")

centroids_test <- centroids(data = data_test,
                            interval = "daily",
                            method = "mean")
centroids_profile
centroids_test
centroids_test[["103216"]]


plot(centroids_profile, id = "29456_seg1")
plot(centroids_test, id = "103216")
plot(centroids_test)
plot(centroids_profile)


# CALCULATE NSD (Net Squared Displacement)
# Calculate NSD (type = "2D" or "3D"); for 3D, z (elevation or equivalent) is required
# stage = nsd
nsd_profile <- nsd(centroids_profile, type = "2D")
nsd_test <- nsd(centroids_test, type = "2D")

nsd_profile
nsd_test


# PLOTTING NSD
# 3 plot variants: "trajectory" (centroid trajectory), "nsd" (NSD over time), "both"
plot(nsd_profile, id = "29456_seg1", type = "both")
plot(nsd_profile, id = "29456_seg1")
plot(nsd_test, id = "36930")
plot(nsd_test, id = "103216", type = "nsd")
plot(nsd_test)
plot(nsd_test, type = "both")

# For animals with large NSD range, use plot_interactive to find suitable bp_range
plot_interactive(data = nsd_test, id = "103216")


# BREAKPOINT DETECTION
# Find breakpoints; for animals without multiple strategies, leave bp_range empty
animal_bp <- nsd_test |>
  breakpoints(id = "103216", plot = TRUE,
              bp_range = list(c(150, 220), c(220, 300)),
              step_size = 1,
              min_points = 7,
              gap = 1) |>
  breakpoints(id = "36930") |>
  breakpoints(id = "36933", plot = FALSE,
              bp_range = list(c(150, 250)),
              step_size = 1, min_points = 7, gap = 1) |>
  breakpoints(id = "36929") |>
  breakpoints(id = "7422", plot = FALSE,
              bp_range = list(c(40, 80), c(150, 170)),
              step_size = 1, min_points = 7, gap = 1) |>
  breakpoints(id = "97869", plot = FALSE,
              bp_range = list(c(20, 40), c(40, 80)),
              step_size = 1, min_points = 7, gap = 1)

plot(animal_bp, id = "103216")
animal_bp[["103216"]]

# CLASSIFICATION
# Metrics used for classification
selected_metrics <- c("slope", "r_squared", "rolling_var",
                      "volatility", "reversal_rate", "autocorrelation")

# Show profile metrics for each strategy (without bootstrapping)
profiles(nsd_profile, metrics = selected_metrics)

# Classification with different bootstrap options:
# - bootstrap = NULL: no bootstrap
# - bootstrap = "single": bootstrap profile data only
# - bootstrap = "double": bootstrap both profile and test data
#
# If id is NULL, all animals are processed
# If id = "103216", only that animal
# If id = c("36930", "103216"), only those 2 animals
#
# automatic = TRUE (default): adds 'class' (best strategy) and 'credibility' columns
#   - High:    CI of best class does not overlap with any other CI
#   - Medium:  CIs overlap, but no means fall inside the other's CI
#   - Low:     one competing strategy's mean falls inside the best class CI (or vice versa)
#   - Unclear: two or more competing strategies meet the above condition
# automatic = FALSE: class and credibility columns are NA (for fully manual review)

# Without bootstrap
classify(profiles = nsd_profile, unknown_data = animal_bp, id = "36930",
         metrics = selected_metrics, bootstrap = NULL, n_boot = 1000)

# Single bootstrap (profile data)
classify(profiles = nsd_profile, unknown_data = animal_bp, id = "36930",
         metrics = selected_metrics, bootstrap = "single", n_boot = 1000)

# Double bootstrap (profile + test data)
classify(profiles = nsd_profile, unknown_data = animal_bp, id = "36930",
         metrics = selected_metrics, bootstrap = "double", n_boot = 100)

# Multiple animals
classify(profiles = nsd_profile, unknown_data = animal_bp,
         id = c("36930", "103216"),
         metrics = selected_metrics, bootstrap = "double", n_boot = 10)

# All animals
results <- classify(profiles = nsd_profile, unknown_data = animal_bp,
                    metrics = selected_metrics, bootstrap = "double", n_boot = 100)


# REVIEW AND ASSIGN STRATEGIES
# Interactive review of classification results
# if necessary
final <- review(results)

# Add classification to GPS data
gps_classified <- add_class(animal_bp, results = results)

plot(gps_classified, id = "103216", type = "both")

# CONVERT TO AMT TRACK
# Convert mvmt object to amt track for further analysis
library(amt)
track_36930 <- mvmt_to_amt(data = gps_classified, id = "36930")
