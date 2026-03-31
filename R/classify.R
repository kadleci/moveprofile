#' Classify movement segments
#'
#' @description
#' Classifies movement segments using profile-based distance approach.
#' Supports bootstrap confidence intervals.
#'
#' @param test_data An mvmt object (test data, after breakpoints())
#' @param training_data An mvmt object (training data, after nsd())
#' @param id Character vector. Animal ID(s) to classify.
#'   If NULL (default), classifies all animals in test_data.
#' @param metrics Character vector of metrics to use. Default: all available.
#' @param bootstrap Bootstrap method:
#'   \itemize{
#'     \item NULL - no bootstrap (fast, no CI)
#'     \item "single" - bootstrap training data only
#'     \item "double" - nested bootstrap (n_boot × n_boot iterations)
#'   }
#' @param n_boot Number of bootstrap iterations (default: 100).
#'   For "double" bootstrap, used for both outer and inner loops.
#' @param verbose Print progress? (default: TRUE)
#'
#' @return A tibble with classification results per segment, including 'id' column.
#'
#' @details
#' Available metrics (NSD-based):
#' \itemize{
#'   \item slope - linear trend of NSD
#'   \item r_squared - R² of linear model
#'   \item nsd_cv - coefficient of variation
#'   \item nsd_range - max - min NSD
#'   \item rolling_var - mean rolling variance
#'   \item volatility - mean absolute change
#'   \item reversal_rate - direction change frequency
#'   \item autocorrelation - lag-1 autocorrelation
#' }
#'
#' @examples
#' # Classify ALL animals without bootstrap
#' classify(test_data, training_data, bootstrap = NULL)
#'
#' # Classify specific animal with bootstrap
#' classify(test_data, training_data, id = "CZE01", bootstrap = "single", n_boot = 1000)
#'
#' @export
classify <- function(test_data,
                     training_data,
                     id = NULL,
                     metrics = NULL,
                     bootstrap = "single",
                     n_boot = 100,
                     verbose = TRUE) {

  # ═══════════════════════════════════════════════════════════════════════════
  # VALIDATION
  # ═══════════════════════════════════════════════════════════════════════════

  if (!inherits(test_data, "mvmt")) {
    stop("test_data must be mvmt object.", call. = FALSE)
  }

  if (!inherits(training_data, "mvmt")) {
    stop("training_data must be mvmt object.", call. = FALSE)
  }

  if (!isTRUE(attr(training_data, "training"))) {
    stop("training_data must be training data (training = TRUE).", call. = FALSE)
  }

  # Check that both have nsd calculated
  if (!attr(test_data, "stage") %in% c("nsd", "segmented", "classified")) {
    stop("test_data: run nsd() first. Current stage: ", attr(test_data, "stage"), call. = FALSE)
  }

  if (!attr(training_data, "stage") %in% c("nsd", "segmented", "classified")) {
    stop("training_data: run nsd() first. Current stage: ", attr(training_data, "stage"), call. = FALSE)
  }

  # Handle IDs to process
  available_ids <- setdiff(names(test_data), ".summary")

  if (is.null(id)) {
    ids_to_process <- available_ids
  } else {
    # Validate provided IDs
    missing_ids <- setdiff(id, available_ids)
    if (length(missing_ids) > 0) {
      stop("ID(s) not found in test_data: ", paste(missing_ids, collapse = ", "), call. = FALSE)
    }
    ids_to_process <- unique(id)
  }

  if (length(ids_to_process) == 0) {
    stop("No valid IDs found to process.", call. = FALSE)
  }

  # Check segments exist for at least the first animal (fast check)
  first_animal <- test_data[[ids_to_process[1]]]
  if (!"segment" %in% names(first_animal)) {
    stop("No segments found. Run breakpoints() first.", call. = FALSE)
  }

  # Validate bootstrap argument
  if (!is.null(bootstrap)) {
    bootstrap <- match.arg(bootstrap, c("single", "double"))
  }

  # Default metrics
  all_metrics <- c("slope", "r_squared", "nsd_cv", "nsd_range",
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

  # ═══════════════════════════════════════════════════════════════════════════
  # GET DATA & PREPARE TRAINING (Done ONCE for all animals)
  # ═══════════════════════════════════════════════════════════════════════════

  # Get training data with behavior
  training_full <- mvmt_data(training_data)

  # Get unique behaviors (as character, not factor)
  behaviors <- as.character(unique(training_full$behavior))

  if (verbose) {
    cat("Processing", length(ids_to_process), "animal(s)\n")
    cat("Behaviors:", paste(behaviors, collapse = ", "), "\n")
    cat("Metrics:", paste(metrics, collapse = ", "), "\n")
    if (is.null(bootstrap)) {
      cat("Bootstrap: none\n")
    } else if (bootstrap == "single") {
      cat("Bootstrap: single (", n_boot, " iterations)\n", sep = "")
    } else {
      cat("Bootstrap: double (", n_boot, "x", n_boot, "=", n_boot * n_boot, " iterations)\n", sep = "")
    }
    cat("------------------------------------------------\n")
  }

  # PREPARE TRAINING METRICS
  segment_ids <- unique(training_full$segment_id)

  training_metrics_list <- lapply(segment_ids, function(sid) {
    seg <- training_full[training_full$segment_id == sid, ]
    seg_metrics <- calculate_metrics_internal(seg, metrics)
    seg_metrics$segment_id <- sid
    seg_metrics$behavior <- as.character(seg$behavior[1])
    seg_metrics
  })
  training_metrics_df <- dplyr::bind_rows(training_metrics_list)

  # Calculate ORIGINAL profiles (for SD fallback)
  original_profiles <- lapply(behaviors, function(beh) {
    beh_data <- training_metrics_df[training_metrics_df$behavior == beh, metrics, drop = FALSE]
    list(
      mean = colMeans(beh_data, na.rm = TRUE),
      sd = apply(beh_data, 2, sd, na.rm = TRUE)
    )
  })
  names(original_profiles) <- behaviors

  # HELPER FUNCTION: calculate distances for one bootstrap sample
  calc_boot_distances <- function(test_vector) {
    sapply(behaviors, function(beh) {
      beh_metrics <- training_metrics_df[training_metrics_df$behavior == beh, ]
      n_segs <- nrow(beh_metrics)
      boot_idx <- sample(1:n_segs, n_segs, replace = TRUE)
      boot_sample <- beh_metrics[boot_idx, metrics, drop = FALSE]

      boot_mean <- colMeans(boot_sample, na.rm = TRUE)
      boot_sd <- apply(boot_sample, 2, sd, na.rm = TRUE)

      # Handle zero SD - use ORIGINAL profile SD as fallback
      zero_sd <- boot_sd == 0 | is.na(boot_sd)
      if (any(zero_sd)) {
        boot_sd[zero_sd] <- original_profiles[[beh]]$sd[zero_sd]
      }
      boot_sd[boot_sd == 0 | is.na(boot_sd)] <- 1e-9

      z_scores <- abs((test_vector - boot_mean) / boot_sd)
      z_scores[!is.finite(z_scores)] <- 100
      mean(z_scores, na.rm = TRUE)
    })
  }

  # ═══════════════════════════════════════════════════════════════════════════
  # LOOP OVER ANIMALS
  # ═══════════════════════════════════════════════════════════════════════════

  all_animals_results <- lapply(ids_to_process, function(current_id) {

    animal_data <- test_data[[current_id]]
    segments <- unique(animal_data$segment)

    if (verbose) {
      cat("\nClassifying:", current_id, "(Segments:", length(segments), ")\n")
    }

    # ═════════════════════════════════════════════════════════════════════════
    # CLASSIFY EACH SEGMENT
    # ═════════════════════════════════════════════════════════════════════════

    results <- lapply(segments, function(seg) {

      if (verbose) cat("  Processing:", seg, "\n")

      seg_data <- animal_data[animal_data$segment == seg, ]

      # Check minimum points
      if (nrow(seg_data) < 5) {
        if (verbose) cat("  -> too few points\n")

        # Get time range for segment (date only)
        t_start <- as.Date(min(seg_data$timestamp, na.rm = TRUE))
        t_end <- as.Date(max(seg_data$timestamp, na.rm = TRUE))

        result_row <- tibble::tibble(
          segment = seg,
          t_start = t_start,
          t_end = t_end
        )
        for (beh in behaviors) {
          result_row[[beh]] <- NA_character_
        }
        return(result_row)
      }

      # ═══════════════════════════════════════════════════════════════════════
      # NO BOOTSTRAP
      # ═══════════════════════════════════════════════════════════════════════

      if (is.null(bootstrap)) {

        # Calculate profiles from training data
        profiles <- profiles_internal(training_full, metrics)

        # Calculate metrics for test segment
        seg_metrics <- calculate_metrics_internal(seg_data, metrics)

        # Classify using Z-score distance
        result <- classify_zscore(seg_metrics, profiles, behaviors)

        if (verbose) cat("  ->", result$classification, "\n")

        # Get time range for segment (date only)
        t_start <- as.Date(min(seg_data$timestamp, na.rm = TRUE))
        t_end <- as.Date(max(seg_data$timestamp, na.rm = TRUE))

        # Build result tibble
        result_row <- tibble::tibble(
          segment = seg,
          t_start = t_start,
          t_end = t_end
        )
        for (beh in behaviors) {
          result_row[[beh]] <- sprintf("%.1f%%", result$probabilities[beh] * 100)
        }
        return(result_row)
      }

      # ═══════════════════════════════════════════════════════════════════════
      # SINGLE BOOTSTRAP: only resample training data
      # ═══════════════════════════════════════════════════════════════════════

      if (bootstrap == "single") {

        # Calculate metrics for test segment ONCE (fixed)
        test_metrics <- calculate_metrics_internal(seg_data, metrics)
        test_vector <- as.numeric(test_metrics[1, ])
        names(test_vector) <- names(test_metrics)

        # Progress bar
        if (verbose) {
          pb <- txtProgressBar(min = 0, max = n_boot, style = 3)
        }

        boot_results <- lapply(1:n_boot, function(i) {
          if (verbose) setTxtProgressBar(pb, i)

          distances <- calc_boot_distances(test_vector)
          names(distances) <- behaviors

          # Softmax transformation (temperature = 1.0)
          exp_neg_dist <- exp(-distances)
          softmax_probs <- exp_neg_dist / sum(exp_neg_dist)
          softmax_probs
        })

        if (verbose) {
          close(pb)
          cat("\r")  # Clear progress bar line
        }

        # ═══════════════════════════════════════════════════════════════════════
        # DOUBLE BOOTSTRAP: nested loops (test × training)
        # ═══════════════════════════════════════════════════════════════════════

      } else {

        # Progress bar
        if (verbose) {
          pb <- txtProgressBar(min = 0, max = n_boot, style = 3)
        }

        boot_results <- lapply(1:n_boot, function(outer_i) {
          if (verbose) setTxtProgressBar(pb, outer_i)

          # Resample test segment
          test_resampled <- seg_data[sample(nrow(seg_data), replace = TRUE), ]
          test_metrics_boot <- calculate_metrics_internal(test_resampled, metrics)
          test_vector_boot <- as.numeric(test_metrics_boot[1, ])
          names(test_vector_boot) <- names(test_metrics_boot)

          # Inner loop: resample training n_boot times
          inner_distances <- lapply(1:n_boot, function(inner_i) {
            calc_boot_distances(test_vector_boot)
          })

          # Average distances across inner loop
          inner_matrix <- do.call(rbind, inner_distances)
          mean_distances <- colMeans(inner_matrix)
          names(mean_distances) <- behaviors

          # Softmax on MEAN distances
          exp_neg_dist <- exp(-mean_distances)
          softmax_probs <- exp_neg_dist / sum(exp_neg_dist)
          softmax_probs
        })

        if (verbose) {
          close(pb)
          cat("\r")  # Clear progress bar line
        }
      }

      # ═══════════════════════════════════════════════════════════════════════
      # SUMMARIZE BOOTSTRAP RESULTS
      # ═══════════════════════════════════════════════════════════════════════

      # Convert to matrix: rows = iterations, cols = behaviors
      prob_matrix <- do.call(rbind, boot_results)
      colnames(prob_matrix) <- behaviors

      # Calculate mean and 95% CI for each behavior
      prob_means <- colMeans(prob_matrix, na.rm = TRUE) * 100
      prob_lower <- apply(prob_matrix, 2, quantile, probs = 0.025, na.rm = TRUE) * 100
      prob_upper <- apply(prob_matrix, 2, quantile, probs = 0.975, na.rm = TRUE) * 100

      # Classification = highest mean probability
      final_class <- names(which.max(prob_means))

      if (verbose) {
        cat("  ->", final_class, "(", round(prob_means[final_class], 1), "%)\n")
      }

      # Get time range for segment (date only)
      t_start <- as.Date(min(seg_data$timestamp, na.rm = TRUE))
      t_end <- as.Date(max(seg_data$timestamp, na.rm = TRUE))

      # Build result tibble
      result_row <- tibble::tibble(
        segment = seg,
        t_start = t_start,
        t_end = t_end
      )
      for (beh in behaviors) {
        result_row[[beh]] <- sprintf("%.1f%% [%.1f%%, %.1f%%]",
                                     prob_means[beh],
                                     prob_lower[beh],
                                     prob_upper[beh]
        )
      }
      result_row
    })

    # Combine segments for ONE animal
    animal_results <- dplyr::bind_rows(results)

    # Add ID column
    if (nrow(animal_results) > 0) {
      animal_results <- tibble::add_column(animal_results, id = current_id, .before = 1)
    }

    animal_results
  })

  # Combine results from ALL animals
  final_results_tbl <- dplyr::bind_rows(all_animals_results)

  if (verbose) {
    cat("\nDone!\n")
  }

  final_results_tbl
}


# ═══════════════════════════════════════════════════════════════════════════════
# INTERNAL FUNCTIONS
# ═══════════════════════════════════════════════════════════════════════════════

#' Calculate metrics for a segment
#' @noRd
calculate_metrics_internal <- function(data, metrics) {

  # Ensure sorted by time
  data <- data[order(data$t_days), ]

  n <- nrow(data)
  nsd <- data$nsd
  t_days <- data$t_days

  result <- list()

  # SLOPE - linear trend
  if ("slope" %in% metrics) {
    model <- lm(nsd ~ t_days, data = data)
    result$slope <- coef(model)[2]
  }

  # R_SQUARED - coefficient of determination
  if ("r_squared" %in% metrics) {
    model <- lm(nsd ~ t_days, data = data)
    result$r_squared <- summary(model)$r.squared
  }

  # NSD_CV - coefficient of variation
  if ("nsd_cv" %in% metrics) {
    nsd_mean <- mean(nsd, na.rm = TRUE)
    nsd_sd <- sd(nsd, na.rm = TRUE)
    if (!is.na(nsd_mean) && nsd_mean > 0 && !is.na(nsd_sd)) {
      result$nsd_cv <- nsd_sd / nsd_mean
    } else {
      result$nsd_cv <- NA_real_
    }
  }

  # NSD_RANGE - max minus min
  if ("nsd_range" %in% metrics) {
    result$nsd_range <- max(nsd, na.rm = TRUE) - min(nsd, na.rm = TRUE)
  }

  # ROLLING_VAR - mean rolling variance
  if ("rolling_var" %in% metrics) {
    window_size <- min(10, floor(n / 3))
    if (window_size >= 3) {
      rolling_var_vec <- zoo::rollapply(
        nsd,
        width = window_size,
        FUN = var,
        fill = NA,
        align = "center"
      )
      result$rolling_var <- mean(rolling_var_vec, na.rm = TRUE)
    } else {
      result$rolling_var <- NA_real_
    }
  }

  # VOLATILITY - mean absolute change
  if ("volatility" %in% metrics) {
    differences <- diff(nsd)
    result$volatility <- mean(abs(differences), na.rm = TRUE)
  }

  # REVERSAL_RATE - direction change frequency
  if ("reversal_rate" %in% metrics) {
    differences <- diff(nsd)
    if (length(differences) > 1) {
      signs <- sign(differences)
      sign_changes <- diff(signs)
      n_changes <- sum(sign_changes != 0, na.rm = TRUE)
      result$reversal_rate <- n_changes / length(sign_changes)
    } else {
      result$reversal_rate <- NA_real_
    }
  }

  # AUTOCORRELATION - lag-1
  if ("autocorrelation" %in% metrics) {
    if (n > 3 && length(unique(nsd)) > 1) {
      acf_result <- tryCatch({
        acf(nsd, lag.max = 1, plot = FALSE, na.action = na.pass)
      }, error = function(e) NULL)

      if (!is.null(acf_result) && length(acf_result$acf) > 1) {
        result$autocorrelation <- acf_result$acf[2]
      } else {
        result$autocorrelation <- NA_real_
      }
    } else {
      result$autocorrelation <- NA_real_
    }
  }

  as.data.frame(result)
}


#' Classify using Z-score distance
#' @noRd
classify_zscore <- function(segment_metrics, profiles, behaviors) {

  metric_vector <- as.numeric(segment_metrics[1, ])
  names(metric_vector) <- names(segment_metrics)

  # Calculate Z-score distance for each behavior
  distances <- sapply(behaviors, function(beh) {
    profile <- profiles[[beh]]

    z_scores <- abs((metric_vector - profile$mean) / profile$sd)
    z_scores[!is.finite(z_scores)] <- 1000  # Handle division by zero

    mean(z_scores, na.rm = TRUE)
  })

  names(distances) <- behaviors

  # Classification = minimum distance
  classification <- names(which.min(distances))

  # Convert to probabilities (softmax)
  similarities <- exp(-distances)
  probabilities <- similarities / sum(similarities)

  list(
    classification = classification,
    distances = distances,
    probabilities = probabilities
  )
}
