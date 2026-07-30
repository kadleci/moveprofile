#' Interactive review of classification results
#'
#' @description
#' Interactively review and confirm/modify classification results.
#' Displays each segment with probabilities and allows manual assignment.
#'
#' @param results A tibble from classify()
#' @param strategies Character vector of available strategies.
#'   If NULL, extracted from column names.
#'
#' @return A tibble with added 'final_class' column
#'
#' @examples
#' \dontrun{
#' results <- classify(unknown_data, profiles, id = "36930")
#' final <- review(results)
#' }
#'
#' @export
review <- function(results, strategies = NULL) {

  if (!inherits(results, "data.frame")) {
    stop("results must be a data.frame/tibble from classify()", call. = FALSE)
  }

  # Extract strategies from column names if not provided
  if (is.null(strategies)) {
    # Columns that are NOT id, segment, t_start, t_end, final_class, class, credibility
    skip_cols <- c("id", "segment", "t_start", "t_end", "final_class", "class", "credibility")
    strategies <- setdiff(names(results), skip_cols)
  }

  if (length(strategies) == 0) {
    stop("No strategy columns found in results.", call. = FALSE)
  }

  # Add final_class column if not present
  if (!"final_class" %in% names(results)) {
    results$final_class <- NA_character_
  }

  n_strategies <- length(strategies)

  cat("\n")
  cat("---------------------------------------------------------------\n")
  cat("  INTERACTIVE CLASSIFICATION REVIEW\n")
  cat("---------------------------------------------------------------\n\n")

  cat("Available strategies:\n")
  for (i in seq_along(strategies)) {
    cat(sprintf("  %d = %s\n", i, strategies[i]))
  }
  cat("  0 = unassigned (skip)\n")
  cat("  q = quit review\n\n")

  cat("Starting review of", nrow(results), "segment(s)...\n")
  cat("Press Enter to accept suggested classification.\n\n")

  # Loop through each segment
  for (i in seq_len(nrow(results))) {

    # Get row info
    row <- results[i, ]

    cat("\n\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\n")

    # Print ID and segment
    if ("id" %in% names(row)) {
      cat("Animal:", row$id, " | ")
    }
    cat("Segment:", row$segment, "\n")

    # Print time range if available
    if ("t_start" %in% names(row) && "t_end" %in% names(row)) {
      cat("Period:", format(row$t_start, "%Y-%m-%d"), "to",
          format(row$t_end, "%Y-%m-%d"), "\n")
    }

    cat("\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\n\n")

    # Display probabilities
    cat("PROBABILITIES:\n")

    # Parse probabilities and find suggested class
    probs <- numeric(length(strategies))
    names(probs) <- strategies

    for (j in seq_along(strategies)) {
      strat <- strategies[j]
      val <- row[[strat]]

      if (is.na(val)) {
        cat(sprintf("  %d. %-12s  NA\n", j, strat))
        probs[j] <- 0
      } else {
        cat(sprintf("  %d. %-12s  %s\n", j, strat, val))
        # Extract mean probability from string like "81.2% [63.1%, 99.4%]"
        prob_match <- regmatches(val, regexpr("^[0-9.]+", val))
        probs[j] <- as.numeric(prob_match)
      }
    }

    # Suggested classification (highest probability)
    if (all(probs == 0)) {
      suggested <- "unassigned"
      suggested_idx <- 0
    } else {
      suggested_idx <- which.max(probs)
      suggested <- strategies[suggested_idx]
    }

    cat("\nSuggested:", suggested, "\n")

    # Get user input
    valid_input <- FALSE
    valid_choices <- c("", "q", "0", as.character(1:n_strategies))

    while (!valid_input) {
      user_input <- readline(prompt = sprintf("Your choice [Enter=%d, 0-%d, q]: ",
                                              suggested_idx, n_strategies))
      user_input <- trimws(tolower(user_input))

      if (user_input %in% valid_choices) {
        valid_input <- TRUE

        if (user_input == "q") {
          cat("\nReview stopped. Returning partial results.\n")
          return(results)
        }

        # Assign strategy
        if (user_input == "" || user_input == as.character(suggested_idx)) {
          # Accept suggestion
          if (suggested == "unassigned") {
            results$final_class[i] <- NA_character_
          } else {
            results$final_class[i] <- suggested
          }
        } else if (user_input == "0") {
          results$final_class[i] <- NA_character_
        } else {
          results$final_class[i] <- strategies[as.integer(user_input)]
        }

        assigned <- results$final_class[i]
        if (is.na(assigned)) assigned <- "unassigned"
        cat("\u2713 Assigned:", assigned, "\n")

      } else {
        cat(sprintf("Invalid input. Enter 0-%d or 'q' to quit.\n", n_strategies))
      }
    }
  }

  cat("\n---------------------------------------------------------------\n")
  cat("  REVIEW COMPLETE\n")
  cat("---------------------------------------------------------------\n\n")

  # Summary
  cat("Summary:\n")
  class_table <- table(results$final_class, useNA = "ifany")
  for (cls in names(class_table)) {
    if (is.na(cls)) cls_name <- "unassigned" else cls_name <- cls
    cat(sprintf("  %-12s: %d\n", cls_name, class_table[cls]))
  }
  cat("\n")

  results
}


#' Export classification results to CSV
#'
#' @param results A tibble from classify() or review()
#' @param file Path to output CSV file
#' @param append If TRUE, append to existing file (default: FALSE)
#'
#' @return Invisibly returns the results
#'
#' @export
export_results <- function(results, file, append = FALSE) {

  if (!inherits(results, "data.frame")) {
    stop("results must be a data.frame/tibble", call. = FALSE)
  }

  if (append && file.exists(file)) {
    existing <- utils::read.csv(file, stringsAsFactors = FALSE)

    # Remove duplicates (same id + segment)
    if (all(c("id", "segment") %in% names(results))) {
      key_new <- paste(results$id, results$segment, sep = "_")
      key_existing <- paste(existing$id, existing$segment, sep = "_")
      existing <- existing[!key_existing %in% key_new, ]
    }

    combined <- dplyr::bind_rows(existing, results)
    utils::write.csv(combined, file, row.names = FALSE)
    cat("Appended to:", file, "\n")
    cat("Total rows:", nrow(combined), "\n")
  } else {
    utils::write.csv(results, file, row.names = FALSE)
    cat("Saved to:", file, "\n")
    cat("Rows:", nrow(results), "\n")
  }

  invisible(results)
}
