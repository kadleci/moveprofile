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
#' @param profile Logical. Is this profile data with known movement
#'   phases? (default: FALSE)
#' @param phase Column containing movement phases (unquoted).
#'   Required when profile = TRUE
#' @param strategy Deprecated, use `phase`. Kept for compatibility with
#'   version 0.1.0.
#' @param min_seg_points Integer. Minimum number of positions per profile
#'   segment. Segments shorter than this are dropped before analysis.
#'   Only applies when profile = TRUE. (default: NULL — no filtering)
#'
#' @return An object of class "mvmt" with GPS data accessible via `$id` syntax.
#'
#' @examples
#' \dontrun{
#' # Unknown data
#' wolf <- mvmt(wolf_unknown, id = id, time = timestamp, x = x, y = y, crs = 3035)
#' wolf[["36930"]]
#'
#' # Reference (profiles) data with phase labels
#' wolf_ref <- mvmt(wolf_profiles, id = id, time = timestamp, x = x, y = y,
#'                  crs = 3035, profile = TRUE, phase = phase)
#' wolf_ref[["29456_seg1"]]
#' }
#'
#' @export
mvmt <- function(data,
                 id = id,
                 time = timestamp,
                 x = x,
                 y = y,
                 crs = 4326,
                 profile = FALSE,
                 phase = NULL,
                 min_seg_points = NULL,
                 strategy = NULL) {


  # ═══════════════════════════════════════════════════════════════════════════
  # CAPTURE COLUMN NAMES
  # ═══════════════════════════════════════════════════════════════════════════

  id_col <- rlang::as_name(rlang::enquo(id))
  time_col <- rlang::as_name(rlang::enquo(time))
  x_col <- rlang::as_name(rlang::enquo(x))
  y_col <- rlang::as_name(rlang::enquo(y))

  phase_quo <- rlang::enquo(phase)

  # Deprecated argument name of version 0.1.0
  strategy_quo <- rlang::enquo(strategy)
  if (!rlang::quo_is_null(strategy_quo)) {
    warning("'strategy' is deprecated; use 'phase' instead.", call. = FALSE)
    if (rlang::quo_is_null(phase_quo)) phase_quo <- strategy_quo
  }
  phase_col <- if (!rlang::quo_is_null(phase_quo)) {
    rlang::as_name(phase_quo)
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

  if (profile && is.null(phase_col)) {
    stop("For profile data, specify 'phase' column.", call. = FALSE)
  }

  if (!is.null(phase_col) && !phase_col %in% names(data)) {
    stop("Phase column '", phase_col, "' not found.", call. = FALSE)
  }


  # ═══════════════════════════════════════════════════════════════════════════
  # STANDARDIZATION
  # ═══════════════════════════════════════════════════════════════════════════

  data <- tibble::as_tibble(data)

  if (profile && !is.null(phase_col)) {
    data <- data |>
      dplyr::select(
        id = dplyr::all_of(id_col),
        timestamp = dplyr::all_of(time_col),
        x = dplyr::all_of(x_col),
        y = dplyr::all_of(y_col),
        phase = dplyr::all_of(phase_col)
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

  if (profile) {
    data$phase <- factor(data$phase)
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

  if (profile) {
    data <- data |>
      dplyr::arrange(id, timestamp) |>
      dplyr::group_by(id) |>
      dplyr::mutate(
        phase_change = c(FALSE, phase[-1] != phase[-dplyr::n()]),
        segment_num = cumsum(phase_change) + 1
      ) |>
      dplyr::ungroup() |>
      dplyr::mutate(
        segment_id = paste0(id, "_seg", segment_num)
      )

    summary_tbl <- data |>
      dplyr::group_by(segment_id, id, phase) |>
      dplyr::summarise(
        from = as.Date(min(timestamp)),
        to = as.Date(max(timestamp)),
        n = dplyr::n(),
        data = list(dplyr::pick(timestamp, x, y, t_days)),
        .groups = "drop"
      ) |>
      dplyr::select(segment_id, id, from, to, n, phase, data)

    if (!is.null(min_seg_points) && profile) {
      n_before <- nrow(summary_tbl)
      summary_tbl <- summary_tbl |> dplyr::filter(n >= min_seg_points)
      n_removed <- n_before - nrow(summary_tbl)
      if (n_removed > 0) {
        message("Removed ", n_removed, " profile segment(s) with < ",
                min_seg_points, " points.")
      }
    }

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
  # BUILD OUTPUT
  # ═══════════════════════════════════════════════════════════════════════════

  result <- c(
    ids_list,
    list(.summary = summary_tbl)
  )

  structure(
    result,
    class = "mvmt",
    crs = crs,
    profile = profile,
    phases = if (profile) levels(data$phase) else NULL,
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
  type_label <- if (isTRUE(attr(x, "profile"))) "profile" else "test"

  cat("\n")
  cat("-- mvmtclass trajectory --", type_label, "\n")
  cat("Stage:", attr(x, "stage"), "| CRS:", attr(x, "crs"), "\n")

  if (isTRUE(attr(x, "profile"))) {
    phases <- attr(x, "phases")
    if (is.null(phases)) phases <- attr(x, "strategies")  # version 0.1.0
    cat("Phases:", paste(phases, collapse = ", "), "\n")
  }

  # Show interval if centroids stage
  if (!is.null(attr(x, "interval"))) {
    cat("Interval:", attr(x, "interval"), "\n")
  }

  if (isTRUE(attr(x, "profile"))) {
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

  # Objects created with version 0.1.0 store the phases as 'strategy'
  if ("strategy" %in% names(summary_tbl) && !"phase" %in% names(summary_tbl)) {
    summary_tbl <- dplyr::rename(summary_tbl, phase = "strategy")
  }

  cat("\n-- mvmtclass trajectory summary --\n\n")

  total_positions <- sum(summary_tbl$n)

  cat("Animals:", length(unique(summary_tbl$id)), "\n")
  cat("Rows:", nrow(summary_tbl), "\n")
  cat("Total positions:", format(total_positions, big.mark = ","), "\n")
  cat("Period:", format(min(summary_tbl$from)), "to", format(max(summary_tbl$to)), "\n")
  cat("Stage:", attr(object, "stage"), "\n")

  if (isTRUE(attr(object, "profile"))) {
    cat("\nPer phase:\n")

    phase_summary <- summary_tbl |>
      dplyr::group_by(phase) |>
      dplyr::summarise(
        n_segments = dplyr::n(),
        n_animals = dplyr::n_distinct(id),
        n_positions = sum(n),
        .groups = "drop"
      )

    print(phase_summary)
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

  # Objects created with version 0.1.0 store the phases as 'strategy'
  if ("strategy" %in% names(summary_tbl) && !"phase" %in% names(summary_tbl)) {
    summary_tbl <- dplyr::rename(summary_tbl, phase = "strategy")
  }

  if (isTRUE(attr(x, "profile"))) {
    summary_tbl |>
      dplyr::select(segment_id, id, phase, data) |>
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
