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

expect_true(inherits(obj, "mvmt"))
expect_equal(attr(obj, "stage"), "raw")
expect_true(id1 %in% names(obj))
