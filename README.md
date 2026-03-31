# moveprofile <img src="man/figures/logo.png" align="right" height="139" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/username/moveprofile/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/username/moveprofile/actions/workflows/R-CMD-check.yaml)
[![CRAN status](https://www.r-pkg.org/badges/version/moveprofile)](https://CRAN.R-project.org/package=moveprofile)
<!-- badges: end -->

Profile-based classification of animal movement strategies using GPS tracking data.

## Overview

**moveprofile** implements a framework for classifying animal movement into behavioral strategies (residential, floating, dispersal, migration) using Net Squared Displacement (NSD) metrics with bootstrap confidence intervals.

Key features:

- **Automatic segmentation** using breakpoint detection
- **Profile-based classification** with bootstrap uncertainty
- **Interactive visualization** for trajectory exploration
- **Integration with amt** package for further analysis

## Installation

```r
# Install from CRAN (when available)
install.packages("moveprofile")

# Or install development version from GitHub
# install.packages("devtools")
devtools::install_github("username/moveprofile")
```

## Usage

```r
library(moveprofile)

# Create mvmt objects
train <- mvmt(training_data, id = id, time = timestamp, x = x, y = y,
              training = TRUE, behavior = behavior)
test <- mvmt(test_data, id = id, time = timestamp, x = x, y = y)

# Calculate NSD
nsd_train <- train |> centroids() |> nsd()
nsd_test <- test |> centroids() |> nsd()

# Interactive segmentation
plot_interactive(nsd_test, id = "animal1")
segmented <- nsd_test |> breakpoints(id = "animal1")

# Classification with bootstrap CI
results <- classify(segmented, nsd_train, bootstrap = "single", n_boot = 1000)

# Review and assign final classification
final <- review(results)

# Add classification to GPS data
classified <- add_class(segmented, final)
```

## Workflow

```
mvmt() → centroids() → nsd() → breakpoints() → classify() → review() → add_class()
```

## Citation

If you use moveprofile in your research, please cite:

```
Kadlec et al. (2025). Segmentation and profile-based classification of animal 
tracking data. Methods in Ecology and Evolution. DOI: xxx
```

## License

MIT
