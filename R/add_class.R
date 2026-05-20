#' Add classification to GPS data
#'
#' @description
#' Joins classification results back to the original GPS/NSD data,
#' adding a 'classification' column to each point.
#'
#' @param data An mvmt object (segmented, after breakpoints())
#' @param results A tibble from classify() or review()
#' @param class_column Which column to use as classification:
#'   - "auto" (default): uses 'final_class' if present, otherwise highest probability
#'   - "final_class": uses the final_class column from review()
#'
#' @return An mvmt object with added 'classification' column
#'
#' @examples
#' \dontrun{
#' results <- classify(segmented, profiles_data, id = "CZE01")
#' classified <- add_class(segmented, results)
#'
#' # Still mvmt object - can use plot, convert to amt, etc.
#' plot(classified, id = "CZE01")
#' }
#'
#' @export
add_class <- function(data, results, class_column = "auto") {

  if (!inherits(data, "mvmt"))
    stop("data must be an mvmt object.", call. = FALSE)

  if (!inherits(results, "data.frame"))
    stop("results must be a data.frame/tibble from classify().", call. = FALSE)

  # Determine classification column
  skip_cols <- c("id", "segment", "t_start", "t_end", "final_class")
  strategy_cols <- setdiff(names(results), skip_cols)

  if (class_column == "auto") {
    if ("final_class" %in% names(results) && any(!is.na(results$final_class))) {
      class_column <- "final_class"
    } else {
      class_column <- "max_prob"
    }
  }

  # Build classification lookup
  if (class_column == "final_class") {
    class_lookup <- results[, c("id", "segment", "final_class")]
    names(class_lookup)[3] <- "classification"

  } else if (class_column == "max_prob") {
    parse_prob <- function(val) {
      if (is.na(val)) return(0)
      prob_match <- regmatches(val, regexpr("^[0-9.]+", val))
      if (length(prob_match) == 0) return(0)
      as.numeric(prob_match)
    }

    classifications <- apply(results, 1, function(row) {
      probs <- sapply(strategy_cols, function(b) parse_prob(row[[b]]))
      if (all(probs == 0)) return(NA_character_)
      strategy_cols[which.max(probs)]
    })

    class_lookup <- data.frame(
      id = results$id,
      segment = results$segment,
      classification = classifications,
      stringsAsFactors = FALSE
    )
  } else {
    stop("Unknown class_column: ", class_column, call. = FALSE)
  }

  classification_levels <- unique(as.character(class_lookup$classification))
  classification_levels <- classification_levels[!is.na(classification_levels)]
  classification_levels <- c(classification_levels, "unassigned")

  # Create lookup key
  class_lookup$key <- paste(class_lookup$id, class_lookup$segment, sep = "_")

  # Get IDs in data
  all_ids <- setdiff(names(data), ".summary")
  summary_tbl <- data$.summary

  # Add classification to each animal's data
  for (id in all_ids) {
    animal_data <- data[[id]]

    if (!"segment" %in% names(animal_data)) next

    # Create key for matching
    animal_data$key <- paste(id, animal_data$segment, sep = "_")

    # Join classification
    animal_data$classification <- class_lookup$classification[
      match(animal_data$key, class_lookup$key)
    ]

    # Set unassigned for points without classification
    animal_data$classification[is.na(animal_data$classification)] <- "unassigned"

    # Convert to factor
    animal_data$classification <- factor(
      animal_data$classification,
      levels = classification_levels
    )

    # Remove temp key
    animal_data$key <- NULL

    # Update in data object
    data[[id]] <- animal_data

    # Keep the nested summary data in sync for mvmt_data()/plot()
    summary_idx <- if ("segment_id" %in% names(summary_tbl)) {
      match(id, summary_tbl$segment_id)
    } else {
      match(id, summary_tbl$id)
    }
    if (!is.na(summary_idx)) {
      summary_tbl$data[[summary_idx]] <- animal_data
    }
  }

  data$.summary <- summary_tbl

  # Update stage
  attr(data, "stage") <- "classified"

  data
}
