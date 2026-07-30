data("wolf_unknown", package = "moveprofile")

id1 <- unique(wolf_unknown$id)[1]
subset_test <- wolf_unknown[wolf_unknown$id == id1, ]

obj <- moveprofile::mvmt(
  data = subset_test,
  id = id,
  time = timestamp,
  x = x,
  y = y,
  crs = 3035
)

segmented <- obj |>
  moveprofile::centroids(interval = "daily", method = "mean") |>
  moveprofile::nsd() |>
  moveprofile::breakpoints(
    id = id1,
    bp_range = NULL,
    plot = FALSE,
    verbose = FALSE
  )

results <- data.frame(
  id = id1,
  segment = "segment1",
  final_class = "residential",
  stringsAsFactors = FALSE
)

classified <- moveprofile::add_class(
  data = segmented,
  results = results,
  class_column = "final_class"
)

all_data <- moveprofile::mvmt_data(classified)

expect_equal(attr(classified, "stage"), "classified")
expect_true("classification" %in% names(all_data))
expect_true(all(as.character(all_data$classification) == "residential"))
