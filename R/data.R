#' Wolf GPS tracking data - reference dataset
#'
#' GPS tracking data from wolves with expert-annotated movement strategies.
#' Used as reference data (profiles) for profile-based classification.
#'
#' Coordinates have been shifted to protect sensitive species locations.
#' Relative movement patterns are fully preserved.
#'
#' @format A data frame with the following columns:
#' \describe{
#'   \item{id}{Character. Animal identifier.}
#'   \item{timestamp}{POSIXct. Date and time of GPS fix.}
#'   \item{x}{Numeric. Easting coordinate (meters, shifted to origin). Original CRS: EPSG 3035.}
#'   \item{y}{Numeric. Northing coordinate (meters, shifted to origin). Original CRS: EPSG 3035.}
#'   \item{strategy}{Character. Expert-assigned movement strategy: \code{"residential"},
#'     \code{"dispersal"}, or \code{"floating"}.}
#' }
#'
#' @source Kadlec et al. (2025). Segmentation and profile-based classification
#'   of animal tracking data. \emph{Methods in Ecology and Evolution}.
#'
#' @examples
#' data(wolf_profiles)
#' head(wolf_profiles)
#' table(wolf_profiles$strategy)
"wolf_profiles"


#' Wolf GPS tracking data - unknown dataset
#'
#' GPS tracking data from wolves with unknown movement strategies,
#' to be classified using the \code{\link{classify}} function.
#'
#' Coordinates have been shifted to protect sensitive species locations.
#' Relative movement patterns are fully preserved.
#'
#' @format A data frame with the following columns:
#' \describe{
#'   \item{id}{Character. Animal identifier.}
#'   \item{timestamp}{POSIXct. Date and time of GPS fix.}
#'   \item{x}{Numeric. Easting coordinate (meters, shifted to origin). Original CRS: EPSG 3035.}
#'   \item{y}{Numeric. Northing coordinate (meters, shifted to origin). Original CRS: EPSG 3035.}
#' }
#'
#' @source Kadlec et al. (2025). Segmentation and profile-based classification
#'   of animal tracking data. \emph{Methods in Ecology and Evolution}.
#'
#' @examples
#' data(wolf_unknown)
#' head(wolf_unknown)
#' table(wolf_unknown$id)
"wolf_unknown"
