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

expect_equal(attr(segmented, "stage"), "segmented")
expect_true("segment" %in% names(segmented[[id1]]))
