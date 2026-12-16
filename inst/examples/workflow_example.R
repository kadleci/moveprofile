# Example workflow of moveprofile
# Segmentation and profile-based classification of movement phases, shown on
# the wolf data included in the package.

library(tidyverse)
library(moveprofile)

data("wolf_profiles")
data("wolf_unknown")


# CREATE MVMT OBJECTS ----------------------------------------------------------

# Reference (profile) data: segments with movement phases labelled by experts
data_profile <- mvmt(data = wolf_profiles,
                     x = x,
                     y = y,
                     id = id,
                     time = timestamp,
                     crs = 3035,
                     profile = TRUE,
                     strategy = strategy)

# Unknown data (remove duplicates first)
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

# Single animal or segment
data_profile[["29456_seg1"]]
data_test[["103216"]]

# Fix interval of the collars, to choose the centroid interval
fix_rate(data_test)


# PLOTTING RAW DATA ------------------------------------------------------------

plot(data_test)                    # all animals in the dataset
plot(data_profile)
plot(data_test, id = "103216")     # single animal
plot(data_profile, id = "29456")   # profile data, coloured by movement phase


# CALCULATE CENTROIDS ----------------------------------------------------------
# interval controls aggregation: "daily" or hours (e.g. 1, 2, 12); use the
# same interval for profile and unknown data; stage = centroids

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


# CALCULATE NSD (Net Squared Displacement) -------------------------------------
# type = "2D" or "3D"; for 3D, z (elevation or equivalent) is required
# stage = nsd

nsd_profile <- nsd(centroids_profile, type = "2D")
nsd_test <- nsd(centroids_test, type = "2D")

nsd_profile
nsd_test

# By default, NSD is calculated from the first position of each track. The
# reference location can be changed; it only affects segmentation.
nsd(centroids_test, skip_days = 7)    # remove the first 7 days (capture effects)
nsd(centroids_test, ref_period = 7)   # centroid of the first 7 days
nsd(centroids_test,                   # centroid of a chosen period per animal
    ref_period = data.frame(id = "103216",
                            from = as.Date("2024-12-01"),
                            to = as.Date("2025-02-28")))


# PLOTTING NSD -----------------------------------------------------------------
# plot types: "trajectory" (centroid trajectory), "nsd" (NSD over time), "both"

plot(nsd_profile, id = "29456_seg1", type = "both")
plot(nsd_test, id = "36930")
plot(nsd_test, id = "103216", type = "nsd")
plot(nsd_test, type = "both")

# For animals with large NSD range, use plot_interactive() to find a suitable
# bp_range
plot_interactive(data = nsd_test, id = "103216")


# BREAKPOINT DETECTION ---------------------------------------------------------
# search ranges in days from the start of the track; animals without bp_range
# form a single segment

animal_bp <- nsd_test |>
  breakpoints(id = "103216", plot = TRUE,
              bp_range = list(c(150, 180), c(220, 300)),
              step_size = 1, min_points = 7, gap = 1) |>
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


# CLASSIFICATION ---------------------------------------------------------------
# Metrics are calculated from NSD relative to the first position of each
# segment (nsd_ref = "segment_start", default). rolling_sd and volatility are
# on the log scale. Avoid strongly correlated metrics (e.g. rolling_sd and
# volatility in the wolf data), as they receive double weight.

selected_metrics <- c("slope", "r_squared", "rolling_sd",
                      "reversal_rate", "autocorrelation")

# Profile metrics for each movement phase (mean and SD)
profiles(nsd_profile, metrics = selected_metrics)

# Classification with different bootstrap options:
# - bootstrap = NULL: no bootstrap
# - bootstrap = "single": bootstrap profile data only
# - bootstrap = "double": bootstrap both profile and unknown data
#
# If id is NULL, all animals are processed
# If id = "103216", only that animal
# If id = c("36930", "103216"), only those 2 animals
#
# automatic = TRUE (default): adds 'class' (best phase) and 'credibility'
#   - High:    CI of the best class does not overlap with any other CI
#   - Medium:  CIs overlap, but no mean falls inside the other's CI
#   - Low:     one competing phase's mean falls inside the best class CI
#              (or vice versa)
#   - Unclear: two or more competing phases meet the above condition
# automatic = FALSE: class and credibility are NA (for fully manual review)

# Without bootstrap
classify(profiles = nsd_profile, unknown_data = animal_bp, id = "36930",
         metrics = selected_metrics, bootstrap = NULL)

# Single bootstrap (profile data)
classify(profiles = nsd_profile, unknown_data = animal_bp, id = "36930",
         metrics = selected_metrics, bootstrap = "single", n_boot = 1000)

# Double bootstrap (profile + unknown data)
classify(profiles = nsd_profile, unknown_data = animal_bp, id = "36930",
         metrics = selected_metrics, bootstrap = "double", n_boot = 100)

# Multiple animals
classify(profiles = nsd_profile, unknown_data = animal_bp,
         id = c("36930", "103216"),
         metrics = selected_metrics, bootstrap = "double", n_boot = 10)

# All animals
results <- classify(profiles = nsd_profile, unknown_data = animal_bp,
                    metrics = selected_metrics, bootstrap = "double",
                    n_boot = 100)


# CUSTOM METRICS (EXPERIMENTAL) ------------------------------------------------
# Own metrics as a named list of functions; each function gets the positions
# of one segment (timestamp, x, y, t_days, nsd) and returns one number

my_metrics <- list(
  # radius of gyration around the segment centroid (km)
  rog = function(seg) {
    sqrt(mean((seg$x - mean(seg$x))^2 + (seg$y - mean(seg$y))^2)) / 1000
  }
)

profiles(nsd_profile, metrics = c(selected_metrics, "rog"),
         custom_metrics = my_metrics)

classify(profiles = nsd_profile, unknown_data = animal_bp, id = "103216",
         metrics = c(selected_metrics, "rog"), custom_metrics = my_metrics,
         bootstrap = "single", n_boot = 100)


# REVIEW AND ASSIGN MOVEMENT PHASES --------------------------------------------

# Interactive review of classification results, if necessary
final <- review(results)

# Add classification to GPS data
gps_classified <- add_class(animal_bp, results = results)

plot(gps_classified, id = "103216", type = "both")


# CONVERT TO AMT TRACK ---------------------------------------------------------
# Convert mvmt object to amt track for further analysis

library(amt)
track_36930 <- mvmt_to_amt(data = gps_classified, id = "36930")
