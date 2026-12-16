#' Calculate Net Squared Displacement (NSD)
#'
#' @description
#' Calculates NSD for each animal from a reference position, by default the
#' first position of the track. For reference data, NSD is calculated from the
#' start of the entire animal trajectory (not per segment).
#' Supports both 2D (x, y) and 3D (x, y, z) calculations.
#'
#' @param data An mvmt object (ideally after centroids())
#' @param z Column name for elevation/z coordinate (only for 3D).
#' @param type Type of NSD calculation:
#'   \itemize{
#'     \item "2D" - standard NSD using x, y (default)
#'     \item "3D" - includes elevation: x, y, z
#'   }
#' @param skip_days Number of days removed from the start of each animal's
#'   track before NSD is calculated (default: 0). Use it to exclude
#'   positions affected by capture and collaring. Time (`t_days`) then
#'   starts at the first retained position, so `bp_range` in
#'   [breakpoints()] refers to days after the skipped period.
#' @param ref_period Reference position of NSD (default: `NULL`, the first
#'   retained position). Alternatively, the centroid (mean position) of a
#'   chosen period is used:
#'   \itemize{
#'     \item a single number: the first `ref_period` days of the retained
#'       track (e.g. `7` for the first week);
#'     \item two dates (`Date` or `POSIXct`): the same calendar period for
#'       all animals; animals without positions in the period use the
#'       first retained position (with a warning);
#'     \item a data frame with columns `id`, `from` and `to`: a period for
#'       each animal (e.g. its first winter). Animals not listed use the
#'       first retained position.
#'   }
#'   The period only defines the reference position; time (`t_days`) still
#'   starts at the first retained position.
#'
#' @return An mvmt object with stage = "nsd" and nsd column added
#'
#' @details
#' NSD is calculated as squared Euclidean distance from the reference position
#' (x₀, y₀, z₀):
#' \itemize{
#'   \item 2D: NSD = (x - x₀)² + (y - y₀)²
#'   \item 3D: NSD = (x - x₀)² + (y - y₀)² + (z - z₀)²
#' }
#'
#' With a reference period, NSD at the start of the track is usually not zero.
#' The reference position only affects segmentation; movement metrics in
#' [profiles()] and [classify()] are calculated from NSD relative to the first
#' position of each segment.
#'
#' For reference data with multiple segments per animal, NSD and t_days
#' are calculated from the start of the first segment (continuous), and
#' `skip_days` and `ref_period` are applied to the animal's trajectory.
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
#' wolf |> centroids() |> nsd(skip_days = 7)
#' wolf |> centroids() |> nsd(ref_period = 7)
#' wolf |> centroids() |> nsd(ref_period = as.Date(c("2024-01-01", "2024-02-28")))
#' wolf |> centroids() |> nsd(z = elevation, type = "3D")
#' }
#'
#' @export
nsd <- function(data, z = NULL, type = "2D", skip_days = 0, ref_period = NULL) {

  if (!inherits(data, "mvmt")) {
    stop("Input must be mvmt object.", call. = FALSE)
  }

  # Check stage
  current_stage <- attr(data, "stage")
  if (!current_stage %in% c("raw", "centroids")) {
    warning("NSD typically calculated after centroids(). Current stage: '",
            current_stage, "'.", call. = FALSE)
  }

  # Validate arguments
  if (!type %in% c("2D", "3D")) {
    stop("type must be '2D' or '3D'.", call. = FALSE)
  }

  if (!is.numeric(skip_days) || length(skip_days) != 1 || skip_days < 0) {
    stop("skip_days must be a single non-negative number.", call. = FALSE)
  }

  nsd_check_ref_period(ref_period)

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

    animal_ids <- unique(summary_tbl$id)

    # Start of each animal's trajectory and its reference position
    ref_points <- lapply(animal_ids, function(aid) {
      seg_ids <- summary_tbl$segment_id[summary_tbl$id == aid]
      animal_data <- dplyr::bind_rows(lapply(seg_ids, function(s) data[[s]]))
      animal_data <- animal_data[order(animal_data$timestamp), ]

      t_skip <- animal_data$timestamp[1] + skip_days * 86400
      retained <- animal_data[animal_data$timestamp >= t_skip, ]

      if (nrow(retained) == 0) {
        stop("No positions left for animal '", aid, "' after skip_days = ",
             skip_days, ".", call. = FALSE)
      }

      nsd_reference_internal(retained, aid, ref_period, z_col = z_col)
    })
    names(ref_points) <- animal_ids

    # Process each segment using animal's reference point
    new_data_list <- lapply(seq_len(nrow(summary_tbl)), function(i) {
      gps_data <- data[[summary_tbl$segment_id[i]]]
      rp <- ref_points[[summary_tbl$id[i]]]

      gps_data <- gps_data[gps_data$timestamp >= rp$t0, ]
      gps_data$nsd <- nsd_distance_internal(gps_data, rp, type = type, z_col = z_col)

      # t_days from the start of the animal's (retained) trajectory
      gps_data$t_days <- as.numeric(difftime(gps_data$timestamp, rp$t0, units = "days"))

      gps_data
    })

  } else {

    # Unknown data - process each animal independently
    new_data_list <- lapply(seq_len(nrow(summary_tbl)), function(i) {
      gps_data <- data[[summary_tbl$id[i]]]
      gps_data <- gps_data[order(gps_data$timestamp), ]

      if (skip_days > 0) {
        t_skip <- gps_data$timestamp[1] + skip_days * 86400
        gps_data <- gps_data[gps_data$timestamp >= t_skip, ]

        if (nrow(gps_data) == 0) {
          stop("No positions left for animal '", summary_tbl$id[i],
               "' after skip_days = ", skip_days, ".", call. = FALSE)
        }
      }

      rp <- nsd_reference_internal(gps_data, summary_tbl$id[i], ref_period,
                                   z_col = z_col)
      gps_data$nsd <- nsd_distance_internal(gps_data, rp, type = type, z_col = z_col)

      # t_days from the first retained position
      if (skip_days > 0) {
        gps_data$t_days <- as.numeric(difftime(gps_data$timestamp, rp$t0, units = "days"))
      }

      gps_data
    })
  }

  # Update summary table
  new_summary <- summary_tbl
  new_summary$data <- new_data_list
  new_summary$n <- vapply(new_data_list, nrow, integer(1))
  new_summary$from <- as.Date(vapply(new_data_list, function(d) {
    if (nrow(d) == 0) NA_real_ else as.numeric(as.Date(min(d$timestamp)))
  }, numeric(1)), origin = "1970-01-01")

  # Drop profile segments that fall completely within the skipped period
  empty <- new_summary$n == 0
  if (any(empty)) {
    warning("Removed ", sum(empty), " profile segment(s) within the first ",
            skip_days, " days.", call. = FALSE)
    new_summary <- new_summary[!empty, ]
    new_data_list <- new_data_list[!empty]
  }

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
    nsd_skip_days = skip_days,
    nsd_ref_period = ref_period,
    created = attr(data, "created")
  )
}


#' Validate ref_period
#' @noRd
nsd_check_ref_period <- function(ref_period) {

  if (is.null(ref_period)) return(invisible(NULL))

  if (is.data.frame(ref_period)) {
    if (!all(c("id", "from", "to") %in% names(ref_period))) {
      stop("ref_period as a data frame needs columns 'id', 'from' and 'to'.",
           call. = FALSE)
    }
    if (anyDuplicated(ref_period$id)) {
      stop("ref_period must have one row per animal id.", call. = FALSE)
    }
    return(invisible(NULL))
  }

  if (is.numeric(ref_period)) {
    if (length(ref_period) != 1 || ref_period <= 0) {
      stop("ref_period as a number must be a single positive number of days.",
           call. = FALSE)
    }
    return(invisible(NULL))
  }

  if (inherits(ref_period, c("Date", "POSIXct"))) {
    if (length(ref_period) != 2 || ref_period[1] > ref_period[2]) {
      stop("ref_period as dates must be two dates (start, end).", call. = FALSE)
    }
    return(invisible(NULL))
  }

  stop("ref_period must be NULL, a number of days, two dates or a data frame ",
       "with columns 'id', 'from' and 'to'.", call. = FALSE)
}


#' Reference position of NSD for one animal
#'
#' First position, or the centroid of positions within the reference period.
#' The time origin (t0) is always the first position.
#' @noRd
nsd_reference_internal <- function(data, id, ref_period = NULL, z_col = NULL) {

  data <- data[order(data$timestamp), ]
  t0 <- data$timestamp[1]

  # Period as start and end timestamps
  period <- NULL
  if (is.numeric(ref_period)) {
    period <- c(t0, t0 + ref_period * 86400)
  } else if (inherits(ref_period, c("Date", "POSIXct"))) {
    period <- ref_period
  } else if (is.data.frame(ref_period) && id %in% ref_period$id) {
    row <- ref_period[ref_period$id == id, ]
    period <- c(row$from, row$to)
  }

  if (is.null(period)) {
    ref <- data[1, ]
  } else {
    # Dates cover whole days, up to the end of the last day
    from <- as.POSIXct(period[1], tz = attr(t0, "tzone"))
    to <- as.POSIXct(period[2], tz = attr(t0, "tzone"))
    if (inherits(period, "Date")) to <- to + 86400

    in_period <- data$timestamp >= from & data$timestamp <= to
    if (any(in_period)) {
      ref <- data[in_period, ]
    } else {
      warning("No positions of animal '", id, "' within ref_period; ",
              "the first position is used as the reference.", call. = FALSE)
      ref <- data[1, ]
    }
  }

  list(
    x0 = mean(ref$x),
    y0 = mean(ref$y),
    z0 = if (!is.null(z_col) && z_col %in% names(ref)) mean(ref[[z_col]]) else NULL,
    t0 = t0
  )
}


#' Squared distance from the reference position (km² for projected CRS)
#' @noRd
nsd_distance_internal <- function(data, rp, type = "2D", z_col = NULL) {

  nsd_m2 <- (data$x - rp$x0)^2 + (data$y - rp$y0)^2

  if (type == "3D") {
    if (is.null(z_col) || !z_col %in% names(data)) {
      stop("Z column '", z_col, "' not found in data.", call. = FALSE)
    }
    nsd_m2 <- nsd_m2 + (data[[z_col]] - rp$z0)^2
  }

  nsd_m2 / 1e6
}
