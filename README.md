# moveprofile <img src="man/figures/logo.png" align="right" height="139" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/kadleci/moveprofile/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/kadleci/moveprofile/actions/workflows/R-CMD-check.yaml)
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
devtools::install_github("kadleci/moveprofile")
```

## Usage

```r
library(moveprofile)

# Create mvmt objects
profiles_data <- mvmt(wolf_profiles, id = id, time = timestamp, x = x, y = y,
              training = TRUE, strategy = strategy)
unknown <- mvmt(wolf_unknown, id = id, time = timestamp, x = x, y = y)

# Calculate NSD
nsd_profiles <- profiles_data |> centroids() |> nsd()
nsd_unknown <- unknown |> centroids() |> nsd()

# Interactive segmentation
plot_interactive(nsd_unknown, id = "animal1")
segmented <- nsd_unknown |> breakpoints(id = "animal1")

# Classification with bootstrap CI
results <- classify(profiles = nsd_profiles, unknown_data = segmented, bootstrap = "single", n_boot = 1000)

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

GPL-3
