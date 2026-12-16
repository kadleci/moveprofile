data("wolf_profiles", package = "moveprofile")

prof <- moveprofile::mvmt(
  data = wolf_profiles,
  id = id,
  time = timestamp,
  x = x,
  y = y,
  crs = 3035,
  profile = TRUE,
  strategy = strategy
) |>
  moveprofile::centroids() |>
  moveprofile::nsd()

rog <- list(
  rog = function(seg) {
    sqrt(mean((seg$x - mean(seg$x))^2 + (seg$y - mean(seg$y))^2)) / 1000
  }
)

# Custom metric is added to the profiles
p <- moveprofile::profiles(prof, metrics = c("slope", "rog"), custom_metrics = rog)
expect_true(all(c("slope", "rog") %in% p$metric))
expect_true(all(p$mean[p$metric == "rog"] > 0))

# All built-in and custom metrics with metrics = NULL
p_all <- moveprofile::profiles(prof, custom_metrics = rog)
expect_true("rog" %in% p_all$metric)

# Unknown metric without a function, invalid custom metrics
expect_error(moveprofile::profiles(prof, metrics = "rog"))
expect_error(moveprofile::profiles(prof, custom_metrics = list(slope = function(s) 1)))
expect_error(moveprofile::profiles(prof, custom_metrics = list(bad = function(s) c(1, 2))))
expect_error(moveprofile::profiles(prof, custom_metrics = list(function(s) 1)))
