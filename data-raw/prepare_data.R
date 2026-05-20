# ══════════════════════════════════════════════════════════════════════════════
# Prepare wolf_profiles and wolf_unknown datasets for CRAN
#
# Anonymizes coordinates by shifting to origin (sensitive species protection).
# Original absolute locations are removed; relative movement patterns preserved.
# ══════════════════════════════════════════════════════════════════════════════

# Load original data
# (adjust paths if your raw source files are elsewhere)
load("data/wolf_train.rda")
load("data/wolf_test.rda")

wolf_profiles <- wolf_train
wolf_unknown <- wolf_test

# ── Anonymize coordinates ────────────────────────────────────────────────────
# Subtract global minimum from x and y across BOTH datasets combined.
# This preserves relative distances between all points (within and across
# animals) while removing any information about the actual geographic location.

all_x <- c(wolf_profiles$x, wolf_unknown$x)
all_y <- c(wolf_profiles$y, wolf_unknown$y)

x_min <- min(all_x, na.rm = TRUE)
y_min <- min(all_y, na.rm = TRUE)

wolf_profiles$x <- wolf_profiles$x - x_min
wolf_profiles$y <- wolf_profiles$y - y_min

wolf_unknown$x <- wolf_unknown$x - x_min
wolf_unknown$y <- wolf_unknown$y - y_min

# ── Save anonymized data ─────────────────────────────────────────────────────
usethis::use_data(wolf_profiles, overwrite = TRUE)
usethis::use_data(wolf_unknown, overwrite = TRUE)

cat("Done! Coordinates shifted by:\n")
cat("  x_min =", x_min, "\n")
cat("  y_min =", y_min, "\n")
