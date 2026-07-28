#' Detect breakpoints in NSD time series
#'
#' @description
#' Detects breakpoints in Net Squared Displacement using grid search
#' with piecewise linear regression. Only works on unknown data.
#'
#' @param data An mvmt object (after nsd(), must be unknown data)
#' @param id Character. Animal ID to process. Required.
#' @param bp_range List of numeric vectors specifying search ranges for each
#'   breakpoint. E.g., `list(c(50, 150), c(200, 300))` for 2 breakpoints.
#'   Use `NULL` or `list()` for no breakpoints (single segment).
#' @param step_size Step size for grid search (default: 2)
#' @param gap Minimum gap between consecutive breakpoints (default: 10)
#' @param min_points Minimum points per segment (default: 3)
#' @param plot Logical. Plot trajectory and NSD after segmentation? (default: TRUE)
#' @param verbose Print progress messages (default: TRUE)
#'
#' @return An mvmt object with stage = "segmented" and segment column added.
#'   Also includes breakpoints attribute.
#'
#' @details
#' The function uses AIC to select the best breakpoint positions.
#' For each candidate breakpoint combination, it fits piecewise linear
#' models and selects the combination with lowest AIC.
#'
#' This function only works on unknown data. Reference data already has
#' defined movement strategy segments.
#'
#' @examples
#' \dontrun{
#' # No breakpoints (single segment)
#' wolf |> centroids() |> nsd() |>
#'   breakpoints(id = "36930", bp_range = NULL)
#'
#' # Single breakpoint
#' wolf |> centroids() |> nsd() |>
#'   breakpoints(id = "36930", bp_range = list(c(50, 150)))
#'
#' # Two breakpoints
#' wolf |> centroids() |> nsd() |>
#'   breakpoints(id = "36930", bp_range = list(c(50, 150), c(200, 300)))
#' }
#'
#' @export
breakpoints <- function(data,
                        id,
                        bp_range = NULL,
                        step_size = 2,
                        gap = 10,
                        min_points = 3,
                        plot = TRUE,
                        verbose = TRUE) {

  # ═══════════════════════════════════════════════════════════════════════════
  # VALIDATION
  # ═══════════════════════════════════════════════════════════════════════════

  if (!inherits(data, "mvmt")) {
    stop("Input must be mvmt object.", call. = FALSE)
  }

  # Check stage
  if (!attr(data, "stage") %in% c("nsd", "segmented", "classified")) {
    stop("Run nsd() first. Current stage: ", attr(data, "stage"), call. = FALSE)
  }

  # Only unknown data
  if (isTRUE(attr(data, "profile"))) {
    stop("breakpoints() only works on unknown data. Reference data already has defined segments.",
         call. = FALSE)
  }

  # Check id
  if (missing(id) || is.null(id)) {
    stop("Specify 'id' - the animal to process.", call. = FALSE)
  }

  if (!id %in% names(data) || id == ".summary") {
    stop("ID '", id, "' not found.", call. = FALSE)
  }

  # Check bp_range
  if (is.null(bp_range) || (is.list(bp_range) && length(bp_range) == 0)) {
    # No breakpoints - entire trajectory is one segment
    if (verbose) {
      cat("Processing:", id, "\n")
      cat("No breakpoints requested - single segment\n")
    }

    animal_data <- data[[id]]
    animal_data$segment <- "segment1"

    # Update mvmt object
    summary_tbl <- data$.summary
    idx <- which(summary_tbl$id == id)
    summary_tbl$data[[idx]] <- animal_data

    ids_list <- setNames(summary_tbl$data, summary_tbl$id)
    result <- c(ids_list, list(.summary = summary_tbl))

    bp_attr <- if (!is.null(attr(data, "breakpoints"))) attr(data, "breakpoints") else list()
    bp_attr[[id]] <- numeric(0)

    result <- structure(
      result,
      class = "mvmt",
      crs = attr(data, "crs"),
      profile = attr(data, "profile"),
      strategies = attr(data, "strategies"),
      stage = "segmented",
      interval = attr(data, "interval"),
      nsd_type = attr(data, "nsd_type"),
      breakpoints = bp_attr,
      created = attr(data, "created")
    )

    # Plot if requested
    if (plot) {
      p <- plot.mvmt(result, id = id, type = "both")
      print(p)
    }

    return(invisible(result))
  }

  if (!is.list(bp_range)) {
    bp_range <- list(bp_range)
  }

  n_bp <- length(bp_range)

  # ═══════════════════════════════════════════════════════════════════════════
  # GET DATA FOR THIS ANIMAL
  # ═══════════════════════════════════════════════════════════════════════════

  animal_data <- data[[id]]

  if (!"nsd" %in% names(animal_data)) {
    stop("NSD column not found. Run nsd() first.", call. = FALSE)
  }

  if (verbose) {
    cat("Processing:", id, "\n")
    cat("Points:", nrow(animal_data), "\n")
    cat("Searching for", n_bp, "breakpoint(s)\n")
  }

  # ═══════════════════════════════════════════════════════════════════════════
  # GENERATE VALID COMBINATIONS
  # ═══════════════════════════════════════════════════════════════════════════

  sequences <- lapply(bp_range, function(r) {
    seq(r[1], r[2], by = step_size)
  })

  if (n_bp == 1) {
    all_combinations <- data.frame(bp1 = sequences[[1]])
  } else {
    all_combinations <- expand.grid(sequences)
    names(all_combinations) <- paste0("bp", 1:n_bp)
  }

  # Filter valid combinations (ordered with gap)
  valid_combinations <- list()
  for (row in 1:nrow(all_combinations)) {
    combination <- as.numeric(all_combinations[row, ])

    is_valid <- TRUE
    if (n_bp > 1) {
      for (j in 2:n_bp) {
        if (combination[j] <= combination[j-1] + gap) {
          is_valid <- FALSE
          break
        }
      }
    }

    if (is_valid) {
      valid_combinations[[length(valid_combinations) + 1]] <- combination
    }
  }

  if (verbose) {
    cat("Testing", length(valid_combinations), "combinations\n")
  }

  # ═══════════════════════════════════════════════════════════════════════════
  # GRID SEARCH
  # ═══════════════════════════════════════════════════════════════════════════

  best_aic <- Inf
  best_breakpoints <- NULL
  successful_fits <- 0

  for (i in seq_along(valid_combinations)) {
    current_bp <- valid_combinations[[i]]

    model_result <- fit_segmented_model(
      animal_data,
      breakpoints = current_bp,
      min_points = min_points
    )

    if (!is.null(model_result)) {
      successful_fits <- successful_fits + 1

      if (model_result$aic < best_aic) {
        best_aic <- model_result$aic
        best_breakpoints <- current_bp
      }
    }
  }

  if (verbose) {
    cat("Successful fits:", successful_fits, "/", length(valid_combinations), "\n")
  }

  # ═══════════════════════════════════════════════════════════════════════════
  # FALLBACK IF NO MODEL SUCCEEDED
  # ═══════════════════════════════════════════════════════════════════════════

  if (is.null(best_breakpoints)) {
    if (verbose) cat("WARNING: No valid breakpoints found, using fallback\n")

    max_time <- max(animal_data$t_days, na.rm = TRUE)
    min_time <- min(animal_data$t_days, na.rm = TRUE)
    time_range <- max_time - min_time

    proportions <- seq(1/(n_bp+1), n_bp/(n_bp+1), length.out = n_bp)
    best_breakpoints <- min_time + time_range * proportions
  }

  if (verbose) {
    cat("Best breakpoints:", paste(round(best_breakpoints, 1), collapse = ", "), "\n")
  }

  # ═══════════════════════════════════════════════════════════════════════════
  # CREATE SEGMENTS
  # ═══════════════════════════════════════════════════════════════════════════

  segment_labels <- assign_segments(animal_data$t_days, best_breakpoints)
  animal_data$segment <- segment_labels

  if (verbose) {
    cat("Segment distribution:\n")
    seg_table <- table(segment_labels)
    for (seg in names(seg_table)) {
      cat("  ", seg, ":", seg_table[seg], "points\n")
    }
  }

  # ═══════════════════════════════════════════════════════════════════════════
  # UPDATE MVMT OBJECT
  # ═══════════════════════════════════════════════════════════════════════════

  # Update data for this animal
  summary_tbl <- data$.summary
  idx <- which(summary_tbl$id == id)
  summary_tbl$data[[idx]] <- animal_data

  # Rebuild ids list
  ids_list <- setNames(summary_tbl$data, summary_tbl$id)

  result <- c(ids_list, list(.summary = summary_tbl))

  # Store breakpoints as attribute, merging with those from previous calls
  bp_attr <- if (!is.null(attr(data, "breakpoints"))) attr(data, "breakpoints") else list()
  bp_attr[[id]] <- best_breakpoints

  result <- structure(
    result,
    class = "mvmt",
    crs = attr(data, "crs"),
    profile = attr(data, "profile"),
    strategies = attr(data, "strategies"),
    stage = "segmented",
    interval = attr(data, "interval"),
    nsd_type = attr(data, "nsd_type"),
    breakpoints = bp_attr,
    created = attr(data, "created")
  )

  # Plot if requested
  if (plot) {
    p <- plot.mvmt(result, id = id, type = "both")
    print(p)
  }

  invisible(result)
}


# ═══════════════════════════════════════════════════════════════════════════════
# INTERNAL FUNCTIONS
# ═══════════════════════════════════════════════════════════════════════════════

#' Fit segmented linear model
#' @noRd
fit_segmented_model <- function(data, breakpoints, min_points = 3) {

  n_segments <- length(breakpoints) + 1
  total_loglik <- 0
  total_df <- 0

  for (i in 1:n_segments) {
    # Define segment boundaries
    if (i == 1) {
      segment_data <- data[data$t_days <= breakpoints[1], ]
    } else if (i == n_segments) {
      segment_data <- data[data$t_days > breakpoints[i-1], ]
    } else {
      segment_data <- data[data$t_days > breakpoints[i-1] &
                             data$t_days <= breakpoints[i], ]
    }

    # Check minimum points
    if (nrow(segment_data) < min_points) {
      return(NULL)
    }

    # Fit linear model
    tryCatch({
      seg_lm <- lm(nsd ~ t_days, data = segment_data)
      total_loglik <- total_loglik + logLik(seg_lm)[1]
      total_df <- total_df + length(coef(seg_lm))
    }, error = function(e) {
      return(NULL)
    })
  }

  # Calculate AIC
  aic_value <- -2 * total_loglik + 2 * total_df

  list(aic = aic_value, loglik = total_loglik, df = total_df)
}


#' Assign segment labels based on breakpoints
#' @noRd
assign_segments <- function(time_values, breakpoints) {

  segment_labels <- character(length(time_values))

  for (i in seq_along(time_values)) {
    time_val <- time_values[i]
    segment_num <- 1

    for (bp_idx in seq_along(breakpoints)) {
      if (time_val > breakpoints[bp_idx]) {
        segment_num <- bp_idx + 1
      } else {
        break
      }
    }

    segment_labels[i] <- paste0("segment", segment_num)
  }

  segment_labels
}
