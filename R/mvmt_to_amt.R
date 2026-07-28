#' Convert mvmt object to amt track
#'
#' @description
#' Converts an mvmt object to an amt track_xyt object for use with
#' the amt package (animal movement tools).
#'
#' @param data An mvmt object
#' @param id Character. Animal ID to convert. If NULL and only one animal, uses that.
#'
#' @return An amt track_xyt object
#'
#' @details
#' The resulting track will have columns:
#' \itemize{
#'   \item x_, y_ - coordinates
#'   \item t_ - timestamp
#'   \item Additional columns from mvmt (segment, nsd, classification, etc.)
#' }
#'
#' @examples
#' \dontrun{
#' track <- mvmt_to_amt(segmented, id = "36930")
#'
#' # Now use amt functions
#' track |> amt::hr_kde()
#' track |> amt::steps()
#' }
#'
#' @export
mvmt_to_amt <- function(data, id = NULL) {

  if (!inherits(data, "mvmt")) {
    stop("data must be an mvmt object.", call. = FALSE)
  }

  # Get available IDs
  available_ids <- setdiff(names(data), ".summary")

  # Handle id argument
  if (is.null(id)) {
    if (length(available_ids) == 1) {
      id <- available_ids[1]
    } else {
      stop("Multiple animals in data. Specify 'id' argument.\n",
           "Available: ", paste(available_ids, collapse = ", "),
           call. = FALSE)
    }
  }

  if (!id %in% available_ids) {
    stop("ID '", id, "' not found in data.", call. = FALSE)
  }

  # Get animal data
  animal_data <- data[[id]]

  # Get CRS
  crs <- attr(data, "crs")
  if (is.null(crs)) crs <- 4326

  # Create amt track
  # amt expects x_, y_, t_ columns
  track <- amt::make_track(
    tbl = animal_data,
    .x = x,
    .y = y,
    .t = timestamp,
    crs = sf::st_crs(crs),
    all_cols = TRUE  # keep all other columns
  )

  track
}
