#' Calculate daily centroids
#'
#' @description
#' Aggregates GPS positions to centroids (mean x, y per time interval).
#' This reduces noise and standardizes temporal resolution.
#'
#' @param data An mvmt object
#' @param interval Aggregation interval:
#'   \itemize{
#'     \item "day" or "daily" - one centroid per day (default)
#'     \item numeric (e.g., 1, 6, 12) - one centroid per N hours
#'   }
#' @param method Aggregation method for coordinates:
#'   \itemize{
#'     \item "mean" - mean x, y per interval (default)
#'     \item "median" - median x, y per interval
#'   }
#'
#' @return An mvmt object with stage = "centroids"
#'
#' @examples
#' \dontrun{
#' wolf |> centroids()
#' wolf |> centroids(interval = "daily")
#' wolf |> centroids(interval = 1)
#' wolf |> centroids(interval = 6)
#' wolf |> centroids(method = "mean")
#' }
#'
#' @export
centroids <- function(data, interval = "day", method = "mean") {

  if (!inherits(data, "mvmt")) {
    stop("Input must be mvmt object.", call. = FALSE)
  }

  method <- tolower(method)
  if (!method %in% c("mean", "median")) {
    stop("method must be 'mean' or 'median'.", call. = FALSE)
  }

  # Check stage
  current_stage <- attr(data, "stage")
  if (current_stage != "raw") {
    warning("Centroids already calculated or data is at stage '", current_stage, "'.", call. = FALSE)
  }

  # Get summary table
  summary_tbl <- data$.summary

  # Process each animal/segment
  new_data_list <- lapply(seq_len(nrow(summary_tbl)), function(i) {

    # Get GPS data for this row
    row_id <- if ("segment_id" %in% names(summary_tbl)) {
      summary_tbl$segment_id[i]
    } else {
      summary_tbl$id[i]
    }

    gps_data <- data[[row_id]]

    # Calculate centroids
    centroids <- calculate_centroids_internal(
      gps_data,
      interval = interval,
      method = method
    )

    centroids
  })

  # Update summary table
  new_summary <- summary_tbl
  new_summary$data <- new_data_list
  new_summary$n <- sapply(new_data_list, nrow)

  # Rebuild mvmt object
  if (isTRUE(attr(data, "profile"))) {
    ids_list <- setNames(new_data_list, new_summary$segment_id)
  } else {
    ids_list <- setNames(new_data_list, new_summary$id)
  }

  result <- c(ids_list, list(.summary = new_summary))

  # Format interval for display
  interval_label <- if (interval %in% c("day", "daily")) {
    "daily"
  } else {
    paste0(interval, "h")
  }

  structure(
    result,
    class = "mvmt",
    crs = attr(data, "crs"),
    profile = attr(data, "profile"),
    strategies = attr(data, "strategies"),
    stage = "centroids",
    interval = interval_label,
    created = attr(data, "created")
  )
}


#' Internal function to calculate centroids
#' @noRd
calculate_centroids_internal <- function(data, interval = "day", method = "mean") {

  # Determine aggregation
  if (interval %in% c("day", "daily")) {
    data$agg_time <- as.Date(data$timestamp)
  } else if (is.numeric(interval)) {
    # Round to nearest N hours
    epoch <- as.numeric(data$timestamp)
    interval_secs <- interval * 3600
    data$agg_time <- as.POSIXct(
      floor(epoch / interval_secs) * interval_secs,
      origin = "1970-01-01",
      tz = "UTC"
    )
  } else {
    stop("interval must be 'day', 'daily', or numeric hours (e.g., 1, 6, 12).", call. = FALSE)
  }

  agg_fun <- if (method == "mean") base::mean else stats::median

  # Aggregate to centroids
  centroids <- data |>
    dplyr::group_by(agg_time) |>
    dplyr::summarise(
      x = agg_fun(x, na.rm = TRUE),
      y = agg_fun(y, na.rm = TRUE),
      n_positions = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::arrange(agg_time)

  # Calculate t_days from first centroid
  centroids <- centroids |>
    dplyr::mutate(
      timestamp = as.POSIXct(agg_time),
      t_days = as.numeric(difftime(agg_time, min(agg_time), units = "days"))
    ) |>
    dplyr::select(timestamp, x, y, t_days, n_positions)

  centroids
}
