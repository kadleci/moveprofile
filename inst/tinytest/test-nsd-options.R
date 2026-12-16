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
) |>
  moveprofile::centroids()

# Default: NSD starts at 0 and nothing is skipped
base <- moveprofile::nsd(obj)
expect_equal(base[[id1]]$nsd[1], 0)
expect_equal(attr(base, "nsd_skip_days"), 0)

# skip_days removes the first days and restarts time
skip7 <- moveprofile::nsd(obj, skip_days = 7)
expect_true(nrow(skip7[[id1]]) < nrow(base[[id1]]))
expect_true(min(skip7[[id1]]$timestamp) >= min(base[[id1]]$timestamp) + 7 * 86400)
expect_equal(skip7[[id1]]$t_days[1], 0)
expect_equal(skip7[[id1]]$nsd[1], 0)
expect_equal(skip7$.summary$n, nrow(skip7[[id1]]))

# Invalid arguments
expect_error(moveprofile::nsd(obj, skip_days = -1))
expect_error(moveprofile::nsd(obj, skip_days = 1e5))

# ref_period as days: reference = centroid of the first 7 days
ref7 <- moveprofile::nsd(obj, ref_period = 7)
d <- base[[id1]]
first7 <- d$timestamp <= d$timestamp[1] + 7 * 86400
expect_equal(ref7[[id1]]$nsd,
             ((d$x - mean(d$x[first7]))^2 + (d$y - mean(d$y[first7]))^2) / 1e6)
expect_equal(ref7[[id1]]$t_days, base[[id1]]$t_days)

# ref_period as dates and as a data frame per animal give the same reference
period <- as.Date(d$timestamp[c(10, 20)])
ref_dates <- moveprofile::nsd(obj, ref_period = period)
ref_df <- moveprofile::nsd(obj, ref_period = data.frame(id = id1,
                                                        from = period[1],
                                                        to = period[2]))
expect_equal(ref_dates[[id1]]$nsd, ref_df[[id1]]$nsd)

# Period without positions: first position is used, with a warning
expect_warning(no_pos <- moveprofile::nsd(obj, ref_period = as.Date(c("1990-01-01", "1990-02-01"))))
expect_equal(no_pos[[id1]]$nsd, base[[id1]]$nsd)

# Invalid ref_period
expect_error(moveprofile::nsd(obj, ref_period = -1))
expect_error(moveprofile::nsd(obj, ref_period = "first week"))
expect_error(moveprofile::nsd(obj, ref_period = data.frame(id = id1)))
