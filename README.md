
<!-- README.md is generated from README.Rmd. Please edit that file -->

# moveprofile

<!-- badges: start -->

<!-- badges: end -->

**moveprofile** provides tools for segmenting animal tracking data and
classifying the segments into movement phases, such as residency,
floating, dispersal or migration. It implements a profile-based
approach: reference segments with phases labelled by experts define
metric profiles (using Net Squared Displacement metrics), which are then
compared to unknown segments via bootstrap classification.

## Key features

- Flexible phase definitions: any categories meaningful for your species
- Bootstrap confidence intervals (single or double) for uncertainty
  quantification
- Interpretable metric profiles showing which movement characteristics
  drive classification
- Interactive NSD plot for visual breakpoint placement
- Choice of the reference location of NSD (e.g. excluding the first days
  after capture)
- User-defined metrics (experimental)
- Integration with the [amt](https://cran.r-project.org/package=amt)
  package

## Installation

``` r
devtools::install_github("kadleci/moveprofile", build_vignettes = TRUE)
```

## Workflow

The package follows a six-step pipeline:

    GPS data → mvmt object → centroids → NSD → breakpoints → classify → review

### Step 1: Create mvmt objects

You need two separate objects: **profile data** (expert-annotated
segments with known movement phases) and **test data** (animals to
classify).

``` r
library(moveprofile)
library(dplyr)
#> Warning: package 'dplyr' was built under R version 4.4.3

# Reference profiles: the strategy column holds the known movement phases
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

By default, NSD is calculated from the first position of each track. The
reference location can be changed; it only affects segmentation:

``` r
nsd(centroids_test, skip_days = 7)   # remove the first 7 days after capture
nsd(centroids_test, ref_period = 7)  # centroid of the first 7 days
```

### Step 4: Breakpoint detection

Use the interactive NSD plot to identify where transitions between
phases occur, then pass search ranges to `breakpoints()`:

``` r
plot_interactive(nsd_test, id = "103216")  # zoom to find transition days
```

``` r
animal_bp <- nsd_test |>
  breakpoints(
    id       = "103216",
    bp_range = list(c(150, 180), c(220, 300)),
    step_size = 1,
    min_points = 7,
    gap      = 1,
    plot     = FALSE
  ) |>
  breakpoints(id = "36930", plot = FALSE)  # single phase, no range needed
#> Processing: 103216 
#> Points: 358 
#> Searching for 2 breakpoint(s)
#> Testing 2511 combinations
#> Successful fits: 2511 / 2511 
#> Best breakpoints: 180, 220 
#> Segment distribution:
#>    segment1 : 181 points
#>    segment2 : 40 points
#>    segment3 : 137 points
#> Processing: 36930 
#> No breakpoints requested - single segment
```

Multiple animals are processed by piping `breakpoints()` calls.

### Step 5: Classification

``` r
selected_metrics <- c("slope", "r_squared", "rolling_sd",
                      "reversal_rate", "autocorrelation")

# View profiles of the movement phases
profiles(nsd_profile, metrics = selected_metrics)
#> # A tibble: 15 × 5
#>    strategy    n_segments metric               mean        sd
#>    <chr>            <int> <chr>               <dbl>     <dbl>
#>  1 floating             5 slope              1.34      2.54  
#>  2 floating             5 r_squared          0.0511    0.0412
#>  3 floating             5 rolling_sd         5.68      0.670 
#>  4 floating             5 reversal_rate      0.492     0.0550
#>  5 floating             5 autocorrelation    0.636     0.157 
#>  6 residential         13 slope              0.0279    0.220 
#>  7 residential         13 r_squared          0.0529    0.0488
#>  8 residential         13 rolling_sd         3.33      0.859 
#>  9 residential         13 reversal_rate      0.594     0.0566
#> 10 residential         13 autocorrelation    0.331     0.201 
#> 11 dispersal            5 slope           2798.     3100.    
#> 12 dispersal            5 r_squared          0.856     0.0665
#> 13 dispersal            5 rolling_sd         8.47      1.37  
#> 14 dispersal            5 reversal_rate      0.276     0.100 
#> 15 dispersal            5 autocorrelation    0.889     0.0289
```

    #> # A tibble: 4 × 9
    #>   id     segment  t_start    t_end      class   credibility floating residential
    #>   <chr>  <chr>    <date>     <date>     <chr>   <chr>       <chr>    <chr>      
    #> 1 103216 segment1 2024-10-22 2025-04-20 reside… High        19.7% [… 80.3% [59.…
    #> 2 103216 segment2 2025-04-21 2025-05-30 disper… High        2.1% [0… 0.0% [0.0%…
    #> 3 103216 segment3 2025-05-31 2025-10-14 floati… Low         57.1% [… 41.7% [24.…
    #> 4 36930  segment1 2020-11-30 2021-07-08 reside… High        19.3% [… 80.6% [65.…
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

Metrics are calculated from NSD relative to the first position of each
segment. Avoid strongly correlated metrics, which effectively receive
double weight; in the wolf data, `rolling_sd` and `volatility` were
strongly correlated, so only `rolling_sd` is used. Own metrics can be
added with `custom_metrics` (experimental, see the vignette).

Three bootstrap options:

| Option     | Description                         | Output                   |
|------------|-------------------------------------|--------------------------|
| `NULL`     | No bootstrap                        | `"73.3%"`                |
| `"single"` | Resample reference profiles only    | `"81.1% [63.1%, 99.4%]"` |
| `"double"` | Resample both reference and unknown | `"82.4% [70.1%, 90.3%]"` |

### Step 6: Review and assign

`classify()` automatically assigns the most probable phase and evaluates
credibility (High, Medium, Low, Unclear). For manual override:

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

| Dataset | Species | Movement phases |
|----|----|----|
| `wolf_profiles` / `wolf_unknown` | Grey wolf (*Canis lupus*) | residency (coded `residential`), floating, dispersal |
| not included | Northern lapwing (*Vanellus vanellus*) | residency, floating, migration |

Coordinates in the included datasets have been shifted to protect
sensitive species locations; relative movement patterns are fully
preserved.

## Further reading

See `vignette("introduction", package = "moveprofile")` for a full
worked example including practical recommendations on profile data
requirements, centroid interval selection, and metric choice.

A complete example script of the workflow is included in the package:

``` r
file.edit(system.file("examples/workflow_example.R", package = "moveprofile"))
```

## License

GPL-3
