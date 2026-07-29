
<!-- README.md is generated from README.Rmd. Please edit that file -->

# moveprofile

<!-- badges: start -->

<!-- badges: end -->

**moveprofile** provides tools for classifying animal movement
strategies from GPS tracking data. It implements a profile-based
approach: reference segments with known strategies define metric
profiles (using Net Squared Displacement metrics), which are then
compared to unknown trajectories via bootstrap classification.

## Key features

- Flexible strategy definitions — any categories meaningful for your
  species
- Bootstrap confidence intervals (single or double) for uncertainty
  quantification
- Interpretable metric profiles showing which movement characteristics
  drive classification
- Interactive NSD plot for visual breakpoint placement
- Integration with the [amt](https://cran.r-project.org/package=amt)
  package

## Installation

``` r
devtools::install_github("kadleci/moveprofile")
```

## Workflow

The package follows a six-step pipeline:

    GPS data → mvmt object → centroids → NSD → breakpoints → classify → review

### Step 1: Create mvmt objects

You need two separate objects: **profile data** (expert-annotated
segments with known strategies) and **test data** (animals to classify).

``` r
library(moveprofile)
library(dplyr)
#> Warning: package 'dplyr' was built under R version 4.4.3

# Reference profiles — strategy column defines known behavioural categories
data_profile <- mvmt(
  data    = wolf_profiles,
  id      = id,
  time    = timestamp,
  x       = x,
  y       = y,
  crs     = 3035,
  profile  = TRUE,
  strategy = strategy
)
#> Warning: Found 1 duplicate id-timestamp combinations.

# Unknown animals to classify
data_test <- mvmt(
  data = wolf_unknown |> filter(id %in% c("36930", "103216")),
  id   = id,
  time = timestamp,
  x    = x,
  y    = y,
  crs  = 3035
)

data_profile
#> 
#> -- mvmtclass trajectory -- profile 
#> Stage: raw | CRS: 3035 
#> Strategies: dispersal, floating, residential 
#> Segments: 23 | Animals: 13 
#> 
#> # A tibble: 23 × 6
#>    segment_id  id     from       to             n strategy   
#>    <chr>       <chr>  <date>     <date>     <int> <fct>      
#>  1 103215_seg1 103215 2024-10-11 2025-03-01  1169 floating   
#>  2 103217_seg1 103217 2025-03-19 2025-10-14  2865 residential
#>  3 11614_seg1  11614  2017-11-11 2018-04-21  3432 residential
#>  4 11614_seg2  11614  2018-04-22 2018-05-27   784 dispersal  
#>  5 11614_seg3  11614  2018-05-28 2018-10-01  2772 residential
#>  6 20536_seg1  20536  2017-10-31 2019-02-23 10182 residential
#>  7 20536_seg2  20536  2019-02-24 2019-03-25  1189 dispersal  
#>  8 29456_seg1  29456  2019-05-09 2019-12-22   756 residential
#>  9 29456_seg2  29456  2019-12-23 2020-01-18    62 dispersal  
#> 10 29456_seg3  29456  2020-01-19 2021-06-16  2507 residential
#> # ℹ 13 more rows
data_test
#> 
#> -- mvmtclass trajectory -- test 
#> Stage: raw | CRS: 3035 
#> Animals: 2 
#> 
#> # A tibble: 2 × 4
#>   id     from       to             n
#>   <chr>  <date>     <date>     <int>
#> 1 103216 2024-10-22 2025-10-14  3668
#> 2 36930  2020-11-30 2021-07-08  2185
```

Individual animals are accessed by ID. Because IDs may start with a
number, use `[[` instead of `$`:

``` r
data_test[["36930"]]        # test animal
data_profile[["29456_seg1"]] # profile segment (format: animalID_seg#)
```

### Step 2 & 3: Centroids and NSD

``` r
nsd_profile <- data_profile |>
  centroids(interval = "daily", method = "mean") |>
  nsd(type = "2D")

nsd_test <- data_test |>
  centroids(interval = "daily", method = "mean") |>
  nsd(type = "2D")
```

For species with faster behavioural transitions (e.g. migratory birds),
use shorter centroid intervals:

``` r
centroids(data_lapwing, interval = 12, method = "median")
```

### Step 4: Breakpoint detection

Use the interactive NSD plot to identify where strategy transitions
occur, then pass search ranges to `breakpoints()`:

``` r
plot_interactive(nsd_test, id = "103216")  # zoom to find transition days
```

``` r
animal_bp <- nsd_test |>
  breakpoints(
    id       = "103216",
    bp_range = list(c(150, 220), c(220, 300)),
    step_size = 1,
    min_points = 10,
    gap      = 1,
    plot     = FALSE
  ) |>
  breakpoints(id = "36930", plot = FALSE)  # single strategy — no range needed
#> Processing: 103216 
#> Points: 358 
#> Searching for 2 breakpoint(s)
#> Testing 5748 combinations
#> Successful fits: 5696 / 5748 
#> Best breakpoints: 183, 220 
#> Segment distribution:
#>    segment1 : 184 points
#>    segment2 : 37 points
#>    segment3 : 137 points
#> Processing: 36930 
#> No breakpoints requested - single segment
```

Multiple animals are processed by piping `breakpoints()` calls.

### Step 5: Classification

``` r
selected_metrics <- c("slope", "r_squared", "rolling_var",
                      "volatility", "reversal_rate", "autocorrelation")

# View strategy profiles
profiles(nsd_profile, metrics = selected_metrics)
#> # A tibble: 18 × 5
#>    strategy    n_segments metric              mean      sd
#>    <chr>            <int> <chr>              <dbl>   <dbl>
#>  1 floating             5 slope            1.50e+0 2.51e+0
#>  2 floating             5 r_squared        4.86e-2 4.43e-2
#>  3 floating             5 rolling_var      1.68e+6 2.87e+6
#>  4 floating             5 volatility       6.03e+2 8.34e+2
#>  5 floating             5 reversal_rate    4.95e-1 6.99e-2
#>  6 floating             5 autocorrelation  6.55e-1 1.53e-1
#>  7 residential         13 slope           -1.89e-1 7.38e-1
#>  8 residential         13 r_squared        3.74e-2 4.08e-2
#>  9 residential         13 rolling_var      4.35e+4 9.72e+4
#> 10 residential         13 volatility       8.88e+1 1.32e+2
#> 11 residential         13 reversal_rate    5.91e-1 5.38e-2
#> 12 residential         13 autocorrelation  3.59e-1 2.16e-1
#> 13 dispersal            5 slope            2.96e+3 2.96e+3
#> 14 dispersal            5 r_squared        8.59e-1 6.29e-2
#> 15 dispersal            5 rolling_var      2.11e+8 3.37e+8
#> 16 dispersal            5 volatility       3.77e+3 4.10e+3
#> 17 dispersal            5 reversal_rate    3.18e-1 1.09e-1
#> 18 dispersal            5 autocorrelation  8.85e-1 3.24e-2
```

    #> # A tibble: 4 × 9
    #>   id     segment  t_start    t_end      class   credibility floating residential
    #>   <chr>  <chr>    <date>     <date>     <chr>   <chr>       <chr>    <chr>      
    #> 1 103216 segment1 2024-10-22 2025-04-23 reside… High        30.8% [… 69.0% [53.…
    #> 2 103216 segment2 2025-04-24 2025-05-30 disper… High        0.0% [0… 0.0% [0.0%…
    #> 3 103216 segment3 2025-05-31 2025-10-14 floati… High        89.6% [… 5.6% [0.0%…
    #> 4 36930  segment1 2020-11-30 2021-07-08 reside… Medium      38.1% [… 61.3% [38.…
    #> # ℹ 1 more variable: dispersal <chr>

``` r
results <- classify(
  profiles     = nsd_profile,
  unknown_data = animal_bp,
  metrics      = selected_metrics,
  bootstrap    = "double",  # or "single" or NULL
  n_boot       = 100
)
```

Three bootstrap options:

| Option     | Description                         | Output                   |
|------------|-------------------------------------|--------------------------|
| `NULL`     | No bootstrap                        | `"73.3%"`                |
| `"single"` | Resample reference profiles only    | `"81.1% [63.1%, 99.4%]"` |
| `"double"` | Resample both reference and unknown | `"82.4% [70.1%, 90.3%]"` |

### Step 6: Review and assign

`classify()` automatically assigns the most probable strategy and
evaluates credibility. For manual override:

``` r
final <- review(results)
```

Add classifications back to GPS data:

``` r
gps_classified <- add_class(animal_bp, results = results)
plot(gps_classified, id = "103216", type = "both")
```

<img src="man/figures/README-add-class-1.png" alt="" width="100%" />

## Case studies

The package includes data from two empirical applications:

| Dataset | Species | Strategies |
|----|----|----|
| `wolf_profiles` / `wolf_unknown` | Grey wolf (*Canis lupus*) | residential, floating, dispersal |
| — | Northern lapwing (*Vanellus vanellus*) | residency, floating, migration |

Coordinates in the included datasets have been shifted to protect
sensitive species locations; relative movement patterns are fully
preserved.

## Further reading

See `vignette("introduction", package = "moveprofile")` for a full
worked example including practical recommendations on profile data
requirements, centroid interval selection, and metric choice.

## License

GPL-3
