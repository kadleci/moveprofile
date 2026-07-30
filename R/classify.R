#' Classify movement segments
#'
#' @description
#' Classifies movement segments using profile-based distance approach.
#' Supports bootstrap confidence intervals.
#'
#' @param unknown_data An mvmt object (unknown data, after breakpoints())
#' @param profiles An mvmt object (reference profiles, after nsd())
#' @param id Character vector. Animal ID(s) to classify.
#'   If NULL (default), classifies all animals in unknown_data.
#' @param metrics Character vector of metrics to use. Default: all available.
#' @param bootstrap Bootstrap method:
#'   \itemize{
#'     \item NULL - no bootstrap (fast, no CI)
#'     \item "single" - bootstrap reference profiles only
#'     \item "double" - nested bootstrap (n_boot × n_boot iterations)
#'   }
#' @param n_boot Number of bootstrap iterations (default: 100).
#'   For "double" bootstrap, used for both outer and inner loops.
#' @param automatic Logical. If TRUE (default), automatically assigns the most probable class and calculates credibility.
#' @param verbose Print progress? (default: TRUE)
#'
#' @return A tibble with classification results per segment, including 'id' column.
#'
#' @details
#' Available metrics (NSD-based):
#' \itemize{
#'   \item slope - linear trend of NSD (signed)
#'   \item slope_abs - absolute value of linear trend of NSD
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
#' # Classify ALL animals without bootstrap
#' classify(unknown_data, profiles, bootstrap = NULL)
#'
#' # Classify specific animal with bootstrap
#' classify(unknown_data, profiles, id = "36930", bootstrap = "single", n_boot = 1000)
#' }
#'
#' @export
classify <- function(unknown_data,
                     profiles,
                     id = NULL,
                     metrics = NULL,
                     bootstrap = "single",
                     n_boot = 100,
                     automatic = TRUE,
                     verbose = TRUE) {

  # ═══════════════════════════════════════════════════════════════════════════
  # VALIDATION
  # ═══════════════════════════════════════════════════════════════════════════

  if (!inherits(unknown_data, "mvmt")) {
    stop("unknown_data must be mvmt object.", call. = FALSE)
  }

  if (!inherits(profiles, "mvmt")) {
    stop("profiles must be mvmt object.", call. = FALSE)
  }

  if (!isTRUE(attr(profiles, "profile"))) {
    stop("profiles must be profile data (profile = TRUE).", call. = FALSE)
  }

  # Check that both have nsd calculated
  if (!attr(unknown_data, "stage") %in% c("nsd", "segmented", "classified")) {
    stop("unknown_data: run nsd() first. Current stage: ", attr(unknown_data, "stage"), call. = FALSE)
  }

  if (!attr(profiles, "stage") %in% c("nsd", "segmented", "classified")) {
    stop("profiles: run nsd() first. Current stage: ", attr(profiles, "stage"), call. = FALSE)
  }

  # Handle IDs to process
  available_ids <- setdiff(names(unknown_data), ".summary")

  if (is.null(id)) {
    ids_to_process <- available_ids
  } else {
    # Validate provided IDs
    missing_ids <- setdiff(id, available_ids)
    if (length(missing_ids) > 0) {
      stop("ID(s) not found in unknown_data: ", paste(missing_ids, collapse = ", "), call. = FALSE)
    }
    ids_to_process <- unique(id)
  }

  if (length(ids_to_process) == 0) {
    stop("No valid IDs found to process.", call. = FALSE)
  }

  # Check segments exist for at least the first animal (fast check)
  first_animal <- unknown_data[[ids_to_process[1]]]
  if (!"segment" %in% names(first_animal)) {
    stop("No segments found. Run breakpoints() first.", call. = FALSE)
  }

  # Validate bootstrap argument
  if (!is.null(bootstrap)) {
    bootstrap <- match.arg(bootstrap, c("single", "double"))
  }

  # Default metrics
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

  # ═══════════════════════════════════════════════════════════════════════════
  # GET DATA & PREPARE PROFILES (Done ONCE for all animals)
  # ═══════════════════════════════════════════════════════════════════════════

  # Get profile data with strategy
  profiles_full <- mvmt_data(profiles)

  # Get unique strategies (as character, not factor)
  strategies <- as.character(unique(profiles_full$strategy))

  if (verbose) {
    cat("Processing", length(ids_to_process), "animal(s)\n")
    cat("Strategies:", paste(strategies, collapse = ", "), "\n")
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

  # PREPARE PROFILE METRICS
  segment_ids <- unique(profiles_full$segment_id)

  profile_metrics_list <- lapply(segment_ids, function(sid) {
    seg <- profiles_full[profiles_full$segment_id == sid, ]
    seg_metrics <- calculate_metrics_internal(seg, metrics)
    seg_metrics$segment_id <- sid
    seg_metrics$strategy <- as.character(seg$strategy[1])
    seg_metrics
  })
  profile_metrics_df <- dplyr::bind_rows(profile_metrics_list)

  # Calculate ORIGINAL profiles (for SD fallback)
  original_profiles <- lapply(strategies, function(strat) {
    strat_data <- profile_metrics_df[profile_metrics_df$strategy == strat, metrics, drop = FALSE]
    list(
      mean = colMeans(strat_data, na.rm = TRUE),
      sd = apply(strat_data, 2, sd, na.rm = TRUE)
    )
  })
  names(original_profiles) <- strategies

  # HELPER FUNCTION: calculate distances for one bootstrap sample
  calc_boot_distances <- function(unknown_vector) {
    sapply(strategies, function(strat) {
      strat_metrics <- profile_metrics_df[profile_metrics_df$strategy == strat, ]
      n_segs <- nrow(strat_metrics)
      boot_idx <- sample(1:n_segs, n_segs, replace = TRUE)
      boot_sample <- strat_metrics[boot_idx, metrics, drop = FALSE]

      boot_mean <- colMeans(boot_sample, na.rm = TRUE)
      boot_sd <- apply(boot_sample, 2, sd, na.rm = TRUE)

      # Handle zero SD - use ORIGINAL profile SD as fallback
      zero_sd <- boot_sd == 0 | is.na(boot_sd)
      if (any(zero_sd)) {
        boot_sd[zero_sd] <- original_profiles[[strat]]$sd[zero_sd]
      }
      boot_sd[boot_sd == 0 | is.na(boot_sd)] <- 1e-9

      z_scores <- abs((unknown_vector - boot_mean) / boot_sd)
      z_scores[!is.finite(z_scores)] <- 100
      mean(z_scores, na.rm = TRUE)
    })
  }

  # ═══════════════════════════════════════════════════════════════════════════
  # LOOP OVER ANIMALS
  # ═══════════════════════════════════════════════════════════════════════════

  all_animals_results <- lapply(ids_to_process, function(current_id) {

    animal_data <- unknown_data[[current_id]]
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
          t_end = t_end,
          class = NA_character_,
          credibility = NA_character_
        )
        for (strat in strategies) {
          result_row[[strat]] <- NA_character_
        }
        return(result_row)
      }

      # ═══════════════════════════════════════════════════════════════════════
      # NO BOOTSTRAP
      # ═══════════════════════════════════════════════════════════════════════

      if (is.null(bootstrap)) {

        # Calculate profiles from reference data
        profiles_computed <- profiles_internal(profiles_full, metrics)

        # Calculate metrics for unknown segment
        seg_metrics <- calculate_metrics_internal(seg_data, metrics)

        # Classify using Z-score distance
        result <- classify_zscore(seg_metrics, profiles_computed, strategies)

        if (verbose) cat("  ->", result$classification, "\n")

        # Get time range for segment (date only)
        t_start <- as.Date(min(seg_data$timestamp, na.rm = TRUE))
        t_end <- as.Date(max(seg_data$timestamp, na.rm = TRUE))

        # Build result tibble
        result_row <- tibble::tibble(
          segment = seg,
          t_start = t_start,
          t_end = t_end,
          class = if (automatic) result$classification else NA_character_,
          credibility = NA_character_
        )
        for (strat in strategies) {
          result_row[[strat]] <- sprintf("%.1f%%", result$probabilities[strat] * 100)
        }
        return(result_row)
      }

      # ═══════════════════════════════════════════════════════════════════════
      # SINGLE BOOTSTRAP: only resample reference data
      # ═══════════════════════════════════════════════════════════════════════

      if (bootstrap == "single") {

        # Calculate metrics for unknown segment ONCE (fixed)
        unknown_metrics <- calculate_metrics_internal(seg_data, metrics)
        unknown_vector <- as.numeric(unknown_metrics[1, ])
        names(unknown_vector) <- names(unknown_metrics)

        # Progress bar
        if (verbose) {
          pb <- txtProgressBar(min = 0, max = n_boot, style = 3)
        }

        boot_results <- lapply(1:n_boot, function(i) {
          if (verbose) setTxtProgressBar(pb, i)

          distances <- calc_boot_distances(unknown_vector)
          names(distances) <- strategies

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
        # DOUBLE BOOTSTRAP: nested loops (unknown × reference)
        # ═══════════════════════════════════════════════════════════════════════

      } else {

        # Progress bar
        if (verbose) {
          pb <- txtProgressBar(min = 0, max = n_boot, style = 3)
        }

        boot_results <- lapply(1:n_boot, function(outer_i) {
          if (verbose) setTxtProgressBar(pb, outer_i)

          # Resample unknown segment
          unknown_resampled <- seg_data[sample(nrow(seg_data), replace = TRUE), ]
          unknown_metrics_boot <- calculate_metrics_internal(unknown_resampled, metrics)
          unknown_vector_boot <- as.numeric(unknown_metrics_boot[1, ])
          names(unknown_vector_boot) <- names(unknown_metrics_boot)

          # Inner loop: resample reference n_boot times
          inner_distances <- lapply(1:n_boot, function(inner_i) {
            calc_boot_distances(unknown_vector_boot)
          })

          # Average distances across inner loop
          inner_matrix <- do.call(rbind, inner_distances)
          mean_distances <- colMeans(inner_matrix)
          names(mean_distances) <- strategies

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

      # Convert to matrix: rows = iterations, cols = strategies
      prob_matrix <- do.call(rbind, boot_results)
      colnames(prob_matrix) <- strategies

      # Calculate mean and 95% CI for each strategy
      prob_means <- colMeans(prob_matrix, na.rm = TRUE) * 100
      prob_lower <- apply(prob_matrix, 2, quantile, probs = 0.025, na.rm = TRUE) * 100
      prob_upper <- apply(prob_matrix, 2, quantile, probs = 0.975, na.rm = TRUE) * 100

      # Classification = highest mean probability
      final_class <- names(which.max(prob_means))

      if (verbose) {
        cat("  ->", final_class, "(", round(prob_means[final_class], 1), "%)\n")
      }

      # Evaluate credibility
      if (automatic) {
        c_mean <- prob_means[final_class]
        c_lower <- prob_lower[final_class]
        c_upper <- prob_upper[final_class]

        other_classes <- setdiff(strategies, final_class)

        n_mean_threats <- 0
        has_overlap <- FALSE

        for (strat in other_classes) {
          x_mean <- prob_means[strat]
          x_lower <- prob_lower[strat]
          x_upper <- prob_upper[strat]

          # Check overlap
          if (c_lower <= x_upper && c_upper >= x_lower) {
            has_overlap <- TRUE

            # Check mean threat
            if (c_mean <= x_upper || x_mean >= c_lower) {
              n_mean_threats <- n_mean_threats + 1
            }
          }
        }

        if (!has_overlap) {
          credibility <- "High"
        } else if (n_mean_threats == 0) {
          credibility <- "Medium"
        } else if (n_mean_threats == 1) {
          credibility <- "Low"
        } else {
          credibility <- "Unclear"
        }

        final_class_out <- final_class
      } else {
        final_class_out <- NA_character_
        credibility <- NA_character_
      }

      # Get time range for segment (date only)
      t_start <- as.Date(min(seg_data$timestamp, na.rm = TRUE))
      t_end <- as.Date(max(seg_data$timestamp, na.rm = TRUE))

      # Build result tibble
      result_row <- tibble::tibble(
        segment = seg,
        t_start = t_start,
        t_end = t_end,
        class = final_class_out,
        credibility = credibility
      )
      for (strat in strategies) {
        result_row[[strat]] <- sprintf("%.1f%% [%.1f%%, %.1f%%]",
                                     prob_means[strat],
                                     prob_lower[strat],
                                     prob_upper[strat]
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

  result <- list()

  # SLOPE - linear trend
  if ("slope" %in% metrics || "slope_abs" %in% metrics) {
    model <- lm(nsd ~ t_days, data = data)
    if ("slope" %in% metrics) result$slope <- coef(model)[2]
    if ("slope_abs" %in% metrics) result$slope_abs <- abs(coef(model)[2])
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
classify_zscore <- function(segment_metrics, profiles, strategies) {

  metric_vector <- as.numeric(segment_metrics[1, ])
  names(metric_vector) <- names(segment_metrics)

  # Calculate Z-score distance for each strategy
  distances <- sapply(strategies, function(strat) {
    profile <- profiles[[strat]]

    z_scores <- abs((metric_vector - profile$mean) / profile$sd)
    z_scores[!is.finite(z_scores)] <- 1000  # Handle division by zero

    mean(z_scores, na.rm = TRUE)
  })

  names(distances) <- strategies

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
