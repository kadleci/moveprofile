#' Create mvmtclass trajectory object
#'
#' @description
#' Creates a standardized trajectory object from GPS tracking data.
#' Data is stored in a list structure with GPS data accessible via `$id` syntax.
#'
#' @param data A data.frame or tibble containing GPS tracking data
#' @param id Column containing animal/track identifiers (unquoted)
#' @param time Column containing timestamps (unquoted)
#' @param x Column containing x/longitude coordinates (unquoted)
#' @param y Column containing y/latitude coordinates (unquoted)
#' @param crs Coordinate reference system. EPSG code (default: 4326 for WGS84)
#' @param training Logical. Is this training data with known behavioral
#'   classifications? (default: FALSE)
#' @param behavior Column containing behavioral classifications (unquoted).
#'   Required when training = TRUE
#'
#' @return An object of class "mvmt" with GPS data accessible via `$id` syntax.
#'
#' @examples
#' # Test data
#' wolf <- mvmt(gps_data, id = animal_id, time = timestamp, x = lon, y = lat)
#' wolf$CZE01
#'
#' # Training data
#' wolf_train <- mvmt(labeled_data, training = TRUE, behavior = strategy)
#' wolf_train$AUT01_seg1
#'
#' @export
mvmt <- function(data,
                 id = id,
                 time = timestamp,
                 x = x,
                 y = y,
                 crs = 4326,
                 training = FALSE,
                 behavior = NULL) {


  # ═══════════════════════════════════════════════════════════════════════════
  # CAPTURE COLUMN NAMES (tidyverse style - no quotes needed)
  # ═══════════════════════════════════════════════════════════════════════════

  id_col <- rlang::as_name(rlang::enquo(id))
  time_col <- rlang::as_name(rlang::enquo(time))
  x_col <- rlang::as_name(rlang::enquo(x))
  y_col <- rlang::as_name(rlang::enquo(y))

  behavior_quo <- rlang::enquo(behavior)
  behavior_col <- if (!rlang::quo_is_null(behavior_quo)) {
    rlang::as_name(behavior_quo)
  } else {
    NULL
  }


  # ═══════════════════════════════════════════════════════════════════════════
  # INPUT VALIDATION
  # ═══════════════════════════════════════════════════════════════════════════

  if (!is.data.frame(data)) {
    stop("`data` must be a data.frame or tibble.", call. = FALSE)
  }

  if (nrow(data) == 0) {
    stop("`data` contains no rows.", call. = FALSE)
  }

  required <- c(id_col, time_col, x_col, y_col)
  missing <- setdiff(required, names(data))
  if (length(missing) > 0) {
    stop("Column(s) not found: ", paste(missing, collapse = ", "),
         "\nAvailable: ", paste(names(data), collapse = ", "), call. = FALSE)
  }

  if (training && is.null(behavior_col)) {
    stop("For training data, specify 'behavior' column.", call. = FALSE)
  }

  if (!is.null(behavior_col) && !behavior_col %in% names(data)) {
    stop("Behavior column '", behavior_col, "' not found.", call. = FALSE)
  }


  # ═══════════════════════════════════════════════════════════════════════════
  # STANDARDIZATION
  # ═══════════════════════════════════════════════════════════════════════════

  data <- tibble::as_tibble(data)

  if (training && !is.null(behavior_col)) {
    data <- data |>
      dplyr::select(
        id = dplyr::all_of(id_col),
        timestamp = dplyr::all_of(time_col),
        x = dplyr::all_of(x_col),
        y = dplyr::all_of(y_col),
        behavior = dplyr::all_of(behavior_col)
      )
  } else {
    data <- data |>
      dplyr::select(
        id = dplyr::all_of(id_col),
        timestamp = dplyr::all_of(time_col),
        x = dplyr::all_of(x_col),
        y = dplyr::all_of(y_col)
      )
  }


  # ═══════════════════════════════════════════════════════════════════════════
  # TYPE CONVERSION
  # ═══════════════════════════════════════════════════════════════════════════

  if (!inherits(data$timestamp, "POSIXct")) {
    data$timestamp <- tryCatch(
      as.POSIXct(data$timestamp),
      error = function(e) {
        stop("Cannot convert timestamp to POSIXct.", call. = FALSE)
      }
    )
  }

  data$x <- as.numeric(data$x)
  data$y <- as.numeric(data$y)
  data$id <- as.character(data$id)

  if (training) {
    data$behavior <- factor(data$behavior)
  }


  # ═══════════════════════════════════════════════════════════════════════════
  # CLEANING
  # ═══════════════════════════════════════════════════════════════════════════

  n_before <- nrow(data)

  data <- data |>
    dplyr::filter(!is.na(id), !is.na(timestamp), !is.na(x), !is.na(y)) |>
    dplyr::arrange(id, timestamp)

  n_removed <- n_before - nrow(data)
  if (n_removed > 0) {
    message("Removed ", n_removed, " rows with missing values.")
  }

  if (nrow(data) == 0) {
    stop("No valid data remaining after removing missing values.", call. = FALSE)
  }

  n_dupes <- sum(duplicated(data[, c("id", "timestamp")]))
  if (n_dupes > 0) {
    warning("Found ", n_dupes, " duplicate id-timestamp combinations.", call. = FALSE)
  }


  # ═══════════════════════════════════════════════════════════════════════════
  # CREATE NESTED STRUCTURE
  # ═══════════════════════════════════════════════════════════════════════════

  data <- data |>
    dplyr::group_by(id) |>
    dplyr::mutate(
      t_days = as.numeric(difftime(timestamp, min(timestamp), units = "days"))
    ) |>
    dplyr::ungroup()

  if (training) {
    data <- data |>
      dplyr::arrange(id, timestamp) |>
      dplyr::group_by(id) |>
      dplyr::mutate(
        behavior_change = c(FALSE, behavior[-1] != behavior[-dplyr::n()]),
        segment_num = cumsum(behavior_change) + 1
      ) |>
      dplyr::ungroup() |>
      dplyr::mutate(
        segment_id = paste0(id, "_seg", segment_num)
      )

    summary_tbl <- data |>
      dplyr::group_by(segment_id, id, behavior) |>
      dplyr::summarise(
        from = as.Date(min(timestamp)),
        to = as.Date(max(timestamp)),
        n = dplyr::n(),
        data = list(dplyr::pick(timestamp, x, y, t_days)),
        .groups = "drop"
      ) |>
      dplyr::select(segment_id, id, from, to, n, behavior, data)

    # Named list for $ access
    ids_list <- setNames(summary_tbl$data, summary_tbl$segment_id)

  } else {
    summary_tbl <- data |>
      dplyr::group_by(id) |>
      dplyr::summarise(
        from = as.Date(min(timestamp)),
        to = as.Date(max(timestamp)),
        n = dplyr::n(),
        data = list(dplyr::pick(timestamp, x, y, t_days)),
        .groups = "drop"
      ) |>
      dplyr::select(id, from, to, n, data)

    # Named list for $ access
    ids_list <- setNames(summary_tbl$data, summary_tbl$id)
  }


  # ═══════════════════════════════════════════════════════════════════════════
  # BUILD OUTPUT (list structure for working $ operator)
  # ═══════════════════════════════════════════════════════════════════════════

  result <- c(
    ids_list,
    list(.summary = summary_tbl)
  )

  structure(
    result,
    class = "mvmt",
    crs = crs,
    training = training,
    behaviors = if (training) levels(data$behavior) else NULL,
    stage = "raw",
    created = Sys.time()
  )
}


# ═══════════════════════════════════════════════════════════════════════════════
# PRINT METHOD
# ═══════════════════════════════════════════════════════════════════════════════

#' @export
print.mvmt <- function(x, n = 10, ...) {

  summary_tbl <- x$.summary
  type_label <- if (isTRUE(attr(x, "training"))) "TRAINING" else "test"

  cat("\n")
  cat("-- mvmtclass trajectory --", type_label, "\n")
  cat("Stage:", attr(x, "stage"), "| CRS:", attr(x, "crs"), "\n")

  if (isTRUE(attr(x, "training"))) {
    cat("Behaviors:", paste(attr(x, "behaviors"), collapse = ", "), "\n")
  }

  # Show interval if centroids stage
  if (!is.null(attr(x, "interval"))) {
    cat("Interval:", attr(x, "interval"), "\n")
  }

  if (isTRUE(attr(x, "training"))) {
    cat("Segments:", nrow(summary_tbl), "| Animals:", length(unique(summary_tbl$id)), "\n")
  } else {
    cat("Animals:", nrow(summary_tbl), "\n")
  }

  cat("\n")

  print_tbl <- summary_tbl |> dplyr::select(-data)
  print(tibble::as_tibble(print_tbl), n = n)

  invisible(x)
}


# ═══════════════════════════════════════════════════════════════════════════════
# SUMMARY METHOD
# ═══════════════════════════════════════════════════════════════════════════════

#' @export
summary.mvmt <- function(object, ...) {

  summary_tbl <- object$.summary

  cat("\n-- mvmtclass trajectory summary --\n\n")

  total_positions <- sum(summary_tbl$n)

  cat("Animals:", length(unique(summary_tbl$id)), "\n")
  cat("Rows:", nrow(summary_tbl), "\n")
  cat("Total positions:", format(total_positions, big.mark = ","), "\n")
  cat("Period:", format(min(summary_tbl$from)), "to", format(max(summary_tbl$to)), "\n")
  cat("Stage:", attr(object, "stage"), "\n")

  if (isTRUE(attr(object, "training"))) {
    cat("\nPer behavior:\n")

    behavior_summary <- summary_tbl |>
      dplyr::group_by(behavior) |>
      dplyr::summarise(
        n_segments = dplyr::n(),
        n_animals = dplyr::n_distinct(id),
        n_positions = sum(n),
        .groups = "drop"
      )

    print(behavior_summary)
  }

  invisible(object)
}


# ═══════════════════════════════════════════════════════════════════════════════
# HELPER FUNCTIONS
# ═══════════════════════════════════════════════════════════════════════════════

#' Get all GPS data from mvmt object
#'
#' @param x An mvmt object
#' @return Tibble with all GPS positions
#' @export
mvmt_data <- function(x) {
  if (!inherits(x, "mvmt")) {
    stop("Input must be mvmt object.", call. = FALSE)
  }

  summary_tbl <- x$.summary

  if (isTRUE(attr(x, "training"))) {
    summary_tbl |>
      dplyr::select(segment_id, id, behavior, data) |>
      tidyr::unnest(data)
  } else {
    summary_tbl |>
      dplyr::select(id, data) |>
      tidyr::unnest(data)
  }
}


#' List animal IDs
#'
#' @param x An mvmt object
#' @return Character vector of unique IDs
#' @export
mvmt_ids <- function(x) {
  setdiff(names(x), ".summary")
}


#' Check if object is mvmt
#'
#' @param x Object to test
#' @return Logical
#' @export
is_mvmt <- function(x) {
  inherits(x, "mvmt")
}


#' Get summary table
#'
#' @param x An mvmt object
#' @return Tibble with summary info per animal/segment
#' @export
mvmt_summary <- function(x) {
  if (!inherits(x, "mvmt")) {
    stop("Input must be mvmt object.", call. = FALSE)
  }
  x$.summary |> dplyr::select(-data)
}
