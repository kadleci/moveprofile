#' Calculate movement strategy profiles from reference profile data
#'
#' @description
#' Calculates mean and standard deviation of metrics for each strategy
#' from reference profile data. Used as reference for classification.
#'
#' @param data An mvmt object (reference data, after nsd())
#' @param metrics Character vector of metrics to use. Default: all available.
#'
#' @return A tibble with profiles (mean, sd for each strategy and metric)
#'
#' @details
#' Available metrics (NSD-based):
#' \itemize{
#'   \item slope - linear trend of NSD
#'   \item r_squared - R² of linear model
#'   \item nsd_cv - coefficient of variation (normalized)
#'   \item rolling_var - mean rolling variance
#'   \item volatility - mean absolute change
#'   \item reversal_rate - direction change frequency (0-1)
#'   \item autocorrelation - lag-1 autocorrelation (-1 to 1)
#' }
#'
#' @examples
#' \dontrun{
#' profiles(reference_data)
#' profiles(reference_data, metrics = c("slope", "volatility", "nsd_cv"))
#' }
#'
#' @export
profiles <- function(data, metrics = NULL) {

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

  # Default metrics (nsd_range removed - not normalized, scale-dependent)
  all_metrics <- c("slope", "slope_abs", "r_squared", "nsd_cv",
                   "rolling_var", "volatility", "reversal_rate", "autocorrelation")

  if (is.null(metrics)) {
    metrics <- all_metrics
  } else {
    invalid <- setdiff(metrics, all_metrics)
    if (length(invalid) > 0) {
      stop("Unknown metrics: ", paste(invalid, collapse = ", "),
           "\nAvailable: ", paste(all_metrics, collapse = ", "), call. = FALSE)
    }
  }

  # Get reference profile data
  profiles_full <- mvmt_data(data)

  # Calculate profiles using internal function
  profiles_list <- profiles_internal(profiles_full, metrics)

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
profiles_internal <- function(profiles_data, metrics) {

  strategies <- as.character(unique(profiles_data$strategy))
  segment_ids <- unique(profiles_data$segment_id)

  # Calculate metrics for each reference segment
  all_metrics <- lapply(segment_ids, function(sid) {
    seg_data <- profiles_data[profiles_data$segment_id == sid, ]
    seg_metrics <- calculate_metrics_internal(seg_data, metrics)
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
