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

fr <- moveprofile::fix_rate(obj)

expect_true(inherits(fr, "data.frame"))
expect_equal(nrow(fr), 1L)
expect_true(all(c("id", "n_fixes", "median_h", "mean_h", "q90_h", "max_gap_h") %in% names(fr)))
expect_true(fr$median_h > 0)
expect_true(fr$max_gap_h >= fr$median_h)

fr_month <- moveprofile::fix_rate(obj, by = "month")
expect_true("month" %in% names(fr_month))
expect_equal(sum(fr_month$n_fixes), fr$n_fixes)

fr_all <- moveprofile::fix_rate(obj, by = "all")
expect_equal(nrow(fr_all), 1L)
expect_equal(fr_all$n_animals, 1L)
expect_equal(fr_all$median_of_medians_h, fr$median_h)

expect_warning(moveprofile::fix_rate(moveprofile::centroids(obj)))
expect_error(moveprofile::fix_rate(subset_test))
