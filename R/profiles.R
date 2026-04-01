#' Calculate behavior profiles from training data
#'
#' @description
#' Calculates mean and standard deviation of metrics for each behavior
#' from training data. Used as reference for classification.
#'
#' @param data An mvmt object (training data, after nsd())
#' @param metrics Character vector of metrics to use. Default: all available.
#'
#' @return A tibble with profiles (mean, sd for each behavior and metric)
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
#' profiles(training_data)
#' profiles(training_data, metrics = c("slope", "volatility", "nsd_cv"))
#'
#' @export
profiles <- function(data, metrics = NULL) {

  # Validation
  if (!inherits(data, "mvmt")) {
    stop("Input must be mvmt object.", call. = FALSE)
  }

  if (!isTRUE(attr(data, "training"))) {
    stop("Input must be training data (training = TRUE).", call. = FALSE)
  }

  # Check stage
  stage <- attr(data, "stage")
  if (!stage %in% c("nsd", "segmented", "classified")) {
    stop("Run nsd() first. Current stage: ", stage, call. = FALSE)
  }

  # Default metrics (nsd_range removed - not normalized, scale-dependent)
  all_metrics <- c("slope", "r_squared", "nsd_cv",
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

  # Get training data
  training_full <- mvmt_data(data)

  # Calculate profiles using internal function
  profiles_list <- profiles_internal(training_full, metrics)

  # Convert to tidy tibble
  results <- lapply(names(profiles_list), function(beh) {
    profile <- profiles_list[[beh]]

    tibble::tibble(
      behavior = beh,
      metric = names(profile$mean),
      mean = as.numeric(profile$mean),
      sd = as.numeric(profile$sd)
    )
  })

  profiles_tbl <- dplyr::bind_rows(results)

  # Add n_segments info
  segment_counts <- training_full |>
    dplyr::group_by(behavior) |>
    dplyr::summarise(n_segments = dplyr::n_distinct(segment_id), .groups = "drop")

  profiles_tbl <- profiles_tbl |>
    dplyr::left_join(segment_counts, by = "behavior") |>
    dplyr::select(behavior, n_segments, metric, mean, sd)

  profiles_tbl
}


#' Calculate profiles from training data (internal)
#' @noRd
profiles_internal <- function(training_data, metrics) {

  behaviors <- as.character(unique(training_data$behavior))
  segment_ids <- unique(training_data$segment_id)

  # Calculate metrics for each training segment
  all_metrics <- lapply(segment_ids, function(sid) {
    seg_data <- training_data[training_data$segment_id == sid, ]
    seg_metrics <- calculate_metrics_internal(seg_data, metrics)
    seg_metrics$segment_id <- sid
    seg_metrics$behavior <- as.character(seg_data$behavior[1])
    seg_metrics
  })

  metrics_df <- dplyr::bind_rows(all_metrics)

  # Calculate mean and sd for each behavior
  profiles <- lapply(behaviors, function(beh) {
    beh_data <- metrics_df[metrics_df$behavior == beh, metrics, drop = FALSE]

    list(
      behavior = beh,
      mean = colMeans(beh_data, na.rm = TRUE),
      sd = apply(beh_data, 2, sd, na.rm = TRUE)
    )
  })

  names(profiles) <- behaviors
  profiles
}
