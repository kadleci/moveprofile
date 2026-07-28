#' Calculate Net Squared Displacement (NSD)
#'
#' @description
#' Calculates NSD from the first position for each animal.
#' For reference data, NSD is calculated from the first position of
#' the entire animal trajectory (not per segment).
#' Supports both 2D (x, y) and 3D (x, y, z) calculations.
#'
#' @param data An mvmt object (ideally after centroids())
#' @param z Column name for elevation/z coordinate (only for 3D).
#' @param type Type of NSD calculation:
#'   \itemize{
#'     \item "2D" - standard NSD using x, y (default)
#'     \item "3D" - includes elevation: x, y, z
#'   }
#'
#' @return An mvmt object with stage = "nsd" and nsd column added
#'
#' @details
#' NSD is calculated as squared Euclidean distance from the first position:
#' \itemize{
#'   \item 2D: NSD = (x - x₀)² + (y - y₀)²
#'   \item 3D: NSD = (x - x₀)² + (y - y₀)² + (z - z₀)²
#' }
#'
#' For reference data with multiple segments per animal, NSD and t_days
#' are calculated from the first position of the first segment (continuous).
#'
#' Units depend on input CRS:
#' \itemize{
#'   \item Projected CRS (e.g., EPSG:3035): NSD in m², converted to km²
#'   \item Geographic CRS (e.g., EPSG:4326): NSD in degrees² (less meaningful)
#' }
#'
#' @examples
#' \dontrun{
#' wolf |> centroids() |> nsd()
#' wolf |> centroids() |> nsd(z = elevation, type = "3D")
#' }
#'
#' @export
nsd <- function(data, z = NULL, type = "2D") {

  if (!inherits(data, "mvmt")) {
    stop("Input must be mvmt object.", call. = FALSE)
  }

  # Check stage
  current_stage <- attr(data, "stage")
  if (!current_stage %in% c("raw", "centroids")) {
    warning("NSD typically calculated after centroids(). Current stage: '",
            current_stage, "'.", call. = FALSE)
  }

  # Validate type argument
  if (!type %in% c("2D", "3D")) {
    stop("type must be '2D' or '3D'.", call. = FALSE)
  }

  # Capture z column name if provided
  z_col <- NULL
  if (type == "3D") {
    z_quo <- rlang::enquo(z)
    if (rlang::quo_is_null(z_quo)) {
      stop("For 3D NSD, specify 'z' column (e.g., z = elevation).", call. = FALSE)
    }
    z_col <- rlang::as_name(z_quo)
  }

  # Get summary table
  summary_tbl <- data$.summary

  # For reference data, calculate reference points per animal (not segment)
  if (isTRUE(attr(data, "profile"))) {
    # Get unique animal IDs
    animal_ids <- unique(summary_tbl$id)

    # Calculate reference point for each animal (first position of first segment)
    ref_points <- lapply(animal_ids, function(aid) {
      # Get all segments for this animal, sorted by date
      animal_segments <- summary_tbl[summary_tbl$id == aid, ]
      animal_segments <- animal_segments[order(animal_segments$from), ]

      # Get first segment's data
      first_seg_id <- animal_segments$segment_id[1]
      first_data <- data[[first_seg_id]]

      list(
        x0 = first_data$x[1],
        y0 = first_data$y[1],
        z0 = if (!is.null(z_col) && z_col %in% names(first_data)) first_data[[z_col]][1] else NULL,
        t0 = first_data$timestamp[1]
      )
    })
    names(ref_points) <- animal_ids

    # Process each segment using animal's reference point
    new_data_list <- lapply(seq_len(nrow(summary_tbl)), function(i) {
      row_id <- summary_tbl$segment_id[i]
      animal_id <- summary_tbl$id[i]
      gps_data <- data[[row_id]]

      ref <- ref_points[[animal_id]]

      # Calculate NSD from animal's first position
      if (type == "2D") {
        nsd_m2 <- (gps_data$x - ref$x0)^2 + (gps_data$y - ref$y0)^2
      } else {
        if (is.null(z_col) || !z_col %in% names(gps_data)) {
          stop("Z column '", z_col, "' not found in data.", call. = FALSE)
        }
        nsd_m2 <- (gps_data$x - ref$x0)^2 + (gps_data$y - ref$y0)^2 + (gps_data[[z_col]] - ref$z0)^2
      }

      gps_data$nsd <- nsd_m2 / 1e6

      # Recalculate t_days from animal's first timestamp
      gps_data$t_days <- as.numeric(difftime(gps_data$timestamp, ref$t0, units = "days"))

      gps_data
    })
  } else {
    # Unknown data - process each animal independently
    new_data_list <- lapply(seq_len(nrow(summary_tbl)), function(i) {
      row_id <- summary_tbl$id[i]
      gps_data <- data[[row_id]]

      # Calculate NSD
      nsd_data <- calculate_nsd_internal(gps_data, type = type, z_col = z_col)
      nsd_data
    })
  }

  # Update summary table
  new_summary <- summary_tbl
  new_summary$data <- new_data_list

  # Rebuild mvmt object
  if (isTRUE(attr(data, "profile"))) {
    ids_list <- setNames(new_data_list, new_summary$segment_id)
  } else {
    ids_list <- setNames(new_data_list, new_summary$id)
  }

  result <- c(ids_list, list(.summary = new_summary))

  structure(
    result,
    class = "mvmt",
    crs = attr(data, "crs"),
    profile = attr(data, "profile"),
    strategies = attr(data, "strategies"),
    stage = "nsd",
    interval = attr(data, "interval"),
    nsd_type = type,
    created = attr(data, "created")
  )
}


#' Internal function to calculate NSD
#' @noRd
calculate_nsd_internal <- function(data, type = "2D", z_col = NULL) {

  # Get starting position
  x0 <- data$x[1]
  y0 <- data$y[1]

  if (type == "2D") {
    # 2D NSD
    nsd_m2 <- (data$x - x0)^2 + (data$y - y0)^2
  } else {
    # 3D NSD
    if (is.null(z_col) || !z_col %in% names(data)) {
      stop("Z column '", z_col, "' not found in data.", call. = FALSE)
    }
    z0 <- data[[z_col]][1]
    nsd_m2 <- (data$x - x0)^2 + (data$y - y0)^2 + (data[[z_col]] - z0)^2
  }

  # Convert to km² (assuming projected CRS in meters)
  data$nsd <- nsd_m2 / 1e6

  data
}
