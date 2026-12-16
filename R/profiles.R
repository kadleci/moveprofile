#' Calculate movement strategy profiles from reference profile data
#'
#' @description
#' Calculates mean and standard deviation of metrics for each strategy
#' from reference profile data. Used as reference for classification.
#'
#' @param data An mvmt object (reference data, after nsd())
#' @param metrics Character vector of metrics to use. Default: all available.
#' @param nsd_ref Reference point of NSD used to calculate the metrics
#'   ("segment_start", default, or "track"). See [classify()].
#' @param custom_metrics Named list of user-defined metric functions
#'   (experimental). See [classify()]. The same functions must be passed to
#'   [classify()].
#'
#' @return A tibble with profiles (mean, sd for each strategy and metric)
#'
#' @details
#' Available metrics: slope, slope_abs, r_squared, rolling_sd, volatility,
#' reversal_rate, autocorrelation, plus the names of `custom_metrics`.
#' rolling_sd and volatility are on the log scale, log(1 + x). See
#' [classify()] for definitions, units and an example of a custom metric.
#'
#' @examples
#' \dontrun{
#' profiles(reference_data)
#' profiles(reference_data, metrics = c("slope", "r_squared", "volatility"))
#' }
#'
#' @export
profiles <- function(data, metrics = NULL, nsd_ref = "segment_start",
                     custom_metrics = NULL) {

  # Validation
  if (!inherits(data, "mvmt")) {
    stop("Input must be mvmt object.", call. = FALSE)
  }

  if (!isTRUE(attr(data, "profile"))) {
    stop("Input must be profile data (profile = TRUE).", call. = FALSE)
  }

  # Check stage
  stage <- attr(data, "stage")
  if (!stage %in% c("nsd", "segmented", "classified")) {
    stop("Run nsd() first. Current stage: ", stage, call. = FALSE)
  }

  # Metrics to use (built-in and custom)
  metrics <- check_metrics_internal(metrics, custom_metrics)

  nsd_ref <- match.arg(nsd_ref, c("segment_start", "track"))

  # Get reference profile data
  profiles_full <- mvmt_data(data)

  # Re-reference NSD within each reference segment
  if (nsd_ref != "track") {
    profiles_full <- profiles_full |>
      dplyr::group_split(segment_id) |>
      lapply(rereference_nsd, nsd_ref = nsd_ref) |>
      dplyr::bind_rows()
  }

  # Calculate profiles using internal function
  profiles_list <- profiles_internal(profiles_full, metrics, custom_metrics)

  # Convert to tidy tibble
  results <- lapply(names(profiles_list), function(strat) {
    profile <- profiles_list[[strat]]

    tibble::tibble(
      strategy = strat,
      metric = names(profile$mean),
      mean = as.numeric(profile$mean),
      sd = as.numeric(profile$sd)
    )
  })

  profiles_tbl <- dplyr::bind_rows(results)

  # Add n_segments info
  segment_counts <- profiles_full |>
    dplyr::group_by(strategy) |>
    dplyr::summarise(n_segments = dplyr::n_distinct(segment_id), .groups = "drop")

  profiles_tbl <- profiles_tbl |>
    dplyr::left_join(segment_counts, by = "strategy") |>
    dplyr::select(strategy, n_segments, metric, mean, sd)

  profiles_tbl
}


#' Calculate profiles from reference data (internal)
#' @noRd
profiles_internal <- function(profiles_data, metrics, custom_metrics = NULL) {

  strategies <- as.character(unique(profiles_data$strategy))
  segment_ids <- unique(profiles_data$segment_id)

  # Calculate metrics for each reference segment
  all_metrics <- lapply(segment_ids, function(sid) {
    seg_data <- profiles_data[profiles_data$segment_id == sid, ]
    seg_metrics <- calculate_metrics_internal(seg_data, metrics, custom_metrics)
    seg_metrics$segment_id <- sid
    seg_metrics$strategy <- as.character(seg_data$strategy[1])
    seg_metrics
  })

  metrics_df <- dplyr::bind_rows(all_metrics)

  # Calculate mean and sd for each strategy
  profiles <- lapply(strategies, function(strat) {
    strat_data <- metrics_df[metrics_df$strategy == strat, metrics, drop = FALSE]

    list(
      strategy = strat,
      mean = colMeans(strat_data, na.rm = TRUE),
      sd = apply(strat_data, 2, sd, na.rm = TRUE)
    )
  })

  names(profiles) <- strategies
  profiles
}
