#' Summarise GPS fix rate
#'
#' @description
#' Summarises the time interval between consecutive GPS positions for each
#' animal. Useful for choosing the aggregation interval in [centroids()]
#' and for reporting the sampling schedule.
#'
#' @param data An mvmt object. Use raw data (before [centroids()]) to get the
#'   fix rate of the collars.
#' @param by Grouping of the summary:
#'   \itemize{
#'     \item "id" - one row per animal (default)
#'     \item "month" - one row per animal and calendar month, to detect
#'       changes in the fix schedule
#'     \item "all" - one row summarising the whole dataset
#'   }
#'
#' @return A tibble with columns `id` (and `month`), `n_fixes`, `median_h`,
#'   `mean_h`, `q90_h` and `max_gap_h` (intervals in hours). With
#'   `by = "all"`, a single row with `n_animals`, `n_fixes`, summaries of the
#'   per-animal medians (`median_of_medians_h`, `mean_of_medians_h`,
#'   `min_median_h`, `max_median_h`) and of all intervals pooled
#'   (`pooled_median_h`, `pooled_mean_h`, `max_gap_h`).
#'
#' @details
#' The median is the most robust description of the fix schedule. A mean
#' much larger than the median, or a large `max_gap_h`, indicates gaps in
#' the data. For profile data, segments of the same animal are pooled.
#'
#' @examples
#' \dontrun{
#' wolf <- mvmt(wolf_unknown, id = id, time = timestamp, x = x, y = y, crs = 3035)
#' fix_rate(wolf)
#' fix_rate(wolf, by = "month")
#' fix_rate(wolf, by = "all")
#' }
#'
#' @export
fix_rate <- function(data, by = "id") {

  if (!inherits(data, "mvmt")) {
    stop("Input must be mvmt object.", call. = FALSE)
  }

  by <- match.arg(by, c("id", "month", "all"))

  if (attr(data, "stage") != "raw") {
    warning("Data is at stage '", attr(data, "stage"),
            "'. Intervals describe the aggregated data, not the collar fix rate.",
            call. = FALSE)
  }

  intervals <- mvmt_data(data) |>
    dplyr::distinct(id, timestamp) |>
    dplyr::arrange(id, timestamp) |>
    dplyr::group_by(id) |>
    dplyr::mutate(
      dt_h = as.numeric(difftime(timestamp, dplyr::lag(timestamp), units = "hours")),
      month = format(timestamp, "%Y-%m")
    ) |>
    dplyr::ungroup()

  group_vars <- if (by == "month") c("id", "month") else "id"

  per_group <- intervals |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_vars))) |>
    dplyr::summarise(
      n_fixes = dplyr::n(),
      median_h = stats::median(dt_h, na.rm = TRUE),
      mean_h = mean(dt_h, na.rm = TRUE),
      q90_h = stats::quantile(dt_h, 0.9, na.rm = TRUE, names = FALSE),
      max_gap_h = max(dt_h, na.rm = TRUE),
      .groups = "drop"
    )

  if (by != "all") {
    return(per_group)
  }

  tibble::tibble(
    n_animals = nrow(per_group),
    n_fixes = sum(per_group$n_fixes),
    median_of_medians_h = stats::median(per_group$median_h),
    mean_of_medians_h = mean(per_group$median_h),
    min_median_h = min(per_group$median_h),
    max_median_h = max(per_group$median_h),
    pooled_median_h = stats::median(intervals$dt_h, na.rm = TRUE),
    pooled_mean_h = mean(intervals$dt_h, na.rm = TRUE),
    max_gap_h = max(intervals$dt_h, na.rm = TRUE)
  )
}
