## Tests for .split_peak_group: splitting a dense profile peak group into
## individual peaks by finding the deepest qualifying valley.
##
## The function walks consecutive pairs of local maxima and picks the valley with
## the smallest ratio of valley intensity to the weaker of the two flanking
## maxima, but only among valleys whose ratio is at or below `valley_ratio`.
## These tests pin down that selection rule.

library(tinytest)

## Shared test helpers and logger reset; see helper-logging.R.
source(
  if (file.exists("helper-logging.R")) {
    "helper-logging.R"
  } else {
    "inst/tinytest/helper-logging.R"
  }
)

.split_peak_group <- getFromNamespace(".split_peak_group", "CentroidR")

peak_centroid <- function(int_raw, idx, exponent = 3) {
  stats::weighted.mean(idx, int_raw[idx]^exponent)
}

## Guards on degenerate input

## Fewer than three points cannot contain two maxima, so nothing is split.
expect_equal(.split_peak_group(1:2, c(10, 20)), list(1:2))
expect_equal(.split_peak_group(1L, 5), list(1L))
expect_equal(.split_peak_group(integer(0), numeric(0)), list(integer(0)))

## A single-peaked group has only one maximum and stays whole.
expect_equal(
  .split_peak_group(1:9, c(1, 3, 10, 30, 100, 30, 10, 3, 1)),
  list(1:9)
)

## A flat trace has no local maxima at all.
expect_equal(.split_peak_group(1:5, rep(7, 5)), list(1:5))

## A strictly decreasing trace has a single local maximum at the first point,
## so the "fewer than two maxima" path is taken and the group is returned whole.
expect_equal(
  MsCoreUtils::localMaxima(c(5, 4, 3, 2, 1), hws = 2L),
  c(TRUE, FALSE, FALSE, FALSE, FALSE)
)
expect_equal(.split_peak_group(1:5, c(5, 4, 3, 2, 1)), list(1:5))

## The same holds when the intensities run through zero and back up, so the
## "no local maxima" path is reached even though intensities change sign.
through_zero <- c(0, -20, -10, -10, -1)
expect_equal(MsCoreUtils::localMaxima(through_zero, hws = 2L), rep(FALSE, 5))
expect_equal(
  .split_peak_group(seq_along(through_zero), through_zero),
  list(1:5)
)

## A clear valley splits a group in two

two_peaks <- c(1, 5, 20, 60, 100, 60, 20, 5, 1, 5, 20, 60, 100, 60, 20, 5, 1)
segs <- .split_peak_group(seq_along(two_peaks), two_peaks)
expect_equal(length(segs), 2L)
expect_equal(segs[[1]], 1:9)
expect_equal(segs[[2]], 9:17)

## Symmetric valley sharing gives exact reflection symmetry around index 9:
## both halves peak at their exact symmetric centers (indices 5 and 13).
expect_equal(peak_centroid(two_peaks, segs[[1]]), 5, tolerance = 1e-12)
expect_equal(peak_centroid(two_peaks, segs[[2]]), 13, tolerance = 1e-12)
expect_equal(length(segs[[1]]), length(segs[[2]]))

## Two symmetric peaks separated by a valley at half the apex height.
## Apexes are at indices 3 and 7 with intensity 100, so the valley ratio is 50/100.
shallow <- c(0, 50, 100, 50, 50, 50, 100, 50, 0)
expect_equal(
  MsCoreUtils::localMaxima(shallow, hws = 2L),
  c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE)
)
expect_equal(.split_peak_group(seq_along(shallow), shallow), list(1:9))
expect_equal(
  .split_peak_group(seq_along(shallow), shallow, valley_ratio = 0.19),
  list(1:9)
)

## Raising valley_ratio to exactly the valley ratio of 0.5 makes it split.
expect_equal(
  length(.split_peak_group(seq_along(shallow), shallow, valley_ratio = 0.5)),
  2L
)

## Valley selection: only qualifying valleys are considered, and the deepest
## qualifying one wins

## Local maxima sit at positions 2, 6 and 9.
##   pair 2-6 : valley at 5, floor 2, ratio 0.00 -> qualifies (<= 0.2)
##   pair 6-9 : valley at 8, floor 2, ratio 0.50 -> does NOT qualify
## The second gap is well above the ratio but the split must happen at the
## first (and only qualifying) valley, leaving exactly two segments.
mixed <- c(2, 10, 1, 1, 0, 2, 2, 1, 50, 1)
mixed_segs <- .split_peak_group(seq_along(mixed), mixed)
expect_equal(length(mixed_segs), 2L)
expect_equal(mixed_segs[[1]], 1:5)
expect_equal(mixed_segs[[2]], 5:10)

## At valley_ratio 0.5 the second, shallower valley also qualifies. The function
## picks the single deepest qualifying valley (index 5) and recurses, sharing
## each qualifying valley symmetrically between adjacent segments.
mixed_wide <- .split_peak_group(seq_along(mixed), mixed, valley_ratio = 0.5)
expect_equal(length(mixed_wide), 3L)
expect_equal(mixed_wide[[1]], 1:5)
expect_equal(mixed_wide[[2]], 5:8)
expect_equal(mixed_wide[[3]], 8:10)

## Just below the shallow valley's ratio only the deep valley qualifies, so the
## group stays in two pieces and the extra valley is left untouched.
mixed_tight <- .split_peak_group(seq_along(mixed), mixed, valley_ratio = 0.2)
expect_equal(length(mixed_tight), 2L)
expect_equal(mixed_tight[[1]], 1:5)
expect_equal(mixed_tight[[2]], 5:10)

## valley_ratio boundary

## Two symmetric peaks of 100 separated by a valley of exactly 20, i.e. a valley
## ratio of exactly 0.2 which equals the default valley_ratio.
boundary <- c(0, 50, 100, 50, 20, 50, 100, 50, 0)
expect_equal(
  MsCoreUtils::localMaxima(boundary, hws = 2L),
  c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE)
)

## The comparison is inclusive, so a ratio exactly at valley_ratio splits.
boundary_segs <- .split_peak_group(
  seq_along(boundary),
  boundary,
  valley_ratio = 0.2
)
expect_equal(length(boundary_segs), 2L)
expect_equal(boundary_segs[[1]], 1:5)
expect_equal(boundary_segs[[2]], 5:9)

## One hundredth below the ratio does not split.
expect_equal(
  .split_peak_group(seq_along(boundary), boundary, valley_ratio = 0.19),
  list(1:9)
)

## A valley well below the ratio splits under every ratio at or above it.
deep <- c(0, 50, 100, 50, 5, 50, 100, 50, 0)
expect_equal(
  length(.split_peak_group(seq_along(deep), deep, valley_ratio = 0.05)),
  2L
)
expect_equal(
  length(.split_peak_group(seq_along(deep), deep, valley_ratio = 0.2)),
  2L
)
expect_equal(
  length(.split_peak_group(seq_along(deep), deep, valley_ratio = 0.9)),
  2L
)

## The two halves peak symmetrically around the shared valley index 5.
expect_equal(
  3 - peak_centroid(deep, 1:5),
  peak_centroid(deep, 5:9) - 7,
  tolerance = 1e-12
)

## 3-point, 5-point, and twin-notch groups with maxima separated by <= hws
## must not split even on bit-exact tied intensities.
expect_equal(
  .split_peak_group(1:3, c(10, 0, 10), valley_ratio = 0.2, hws = 2L),
  list(1:3)
)
expect_equal(
  .split_peak_group(1:5, c(1, 10, 0, 10, 1), valley_ratio = 1, hws = 2L),
  list(1:5)
)
expect_equal(
  .split_peak_group(
    1:5,
    c(1, 10, 0, 10 + 1e-12, 1),
    valley_ratio = 1,
    hws = 2L
  ),
  list(1:5)
)
expect_equal(
  .split_peak_group(1:6, c(1, 10, 0, 0, 10, 1), valley_ratio = 0.2, hws = 2L),
  list(1:3, 4:6)
)
expect_equal(
  .split_peak_group(
    1:11,
    c(1, 3, 0, 3, 1, 0, 1, 3, 0, 3, 1),
    valley_ratio = 0.2,
    hws = 2L
  ),
  list(1:6, 6:11)
)

## hws controls how wide a local maximum must be

expect_equal(
  .split_peak_group(seq_along(two_peaks), two_peaks, hws = 1L),
  .split_peak_group(seq_along(two_peaks), two_peaks, hws = 2L)
)
expect_equal(
  length(.split_peak_group(seq_along(two_peaks), two_peaks, hws = 1L)),
  2L
)

## A valley floor of zero must not be divided by

## Local maxima at indices 4 and 7 (value 1 and 0) with a valley of -20 between
## them, so the weaker of the two flanking maxima is exactly zero. The peak
## floor is used as a divisor, so this pair is skipped rather than producing a
## non-finite valley ratio.
zero_floor <- c(-10, -20, -1, 1, -20, -10, 0, -10)
expect_equal(
  MsCoreUtils::localMaxima(zero_floor, hws = 2L),
  c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, TRUE, FALSE)
)
zero_segs <- .split_peak_group(seq_along(zero_floor), zero_floor)
expect_equal(length(zero_segs), 1L)
expect_equal(zero_segs[[1]], 1:8)

## Returned segments cover every index in order, sharing only the single
## valley index between adjacent segments.

check_shared_cover <- function(segs, n) {
  expect_equal(sort(unique(unlist(segs))), seq_len(n))
  if (length(segs) > 1L) {
    for (k in seq_len(length(segs) - 1L)) {
      expect_equal(
        segs[[k]][[length(segs[[k]])]],
        segs[[k + 1L]][[1L]]
      )
    }
  }
  expect_equal(length(unlist(segs)), n + length(segs) - 1L)
}

all_segs <- .split_peak_group(seq_along(two_peaks), two_peaks)
check_shared_cover(all_segs, length(two_peaks))

deep_segs <- .split_peak_group(seq_along(deep), deep, valley_ratio = 0.9)
check_shared_cover(deep_segs, length(deep))

## Reflection symmetry and exact 100% trapezoid area conservation (0% loss)
## plus exact discrete sum conservation on hard splits (deconvolve = FALSE).
.peaks_combine <- getFromNamespace(".peaks_combine", "CentroidR")
.trapezoid_area <- getFromNamespace(".trapezoid_area", "CentroidR")

sym_mz <- seq(200.000, 200.008, by = 0.001)
sym_int <- c(0, 50, 100, 50, 20, 50, 100, 50, 0)
sym_total_area <- .trapezoid_area(sym_mz, sym_int)

sym_trap <- .peaks_combine(
  cbind(mz = sym_mz, intensity = sym_int),
  tolerance = 0.02,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  intensity_method = "trapezoid",
  deconvolve = FALSE,
  valley_ratio = 0.25,
  valley_hws = 1L
)
expect_equal(nrow(sym_trap), 2L)
expect_equal(
  as.numeric(sym_trap[1L, "intensity"]),
  as.numeric(sym_trap[2L, "intensity"]),
  tolerance = 1e-10
)
expect_equal(
  sum(sym_trap[, "intensity"]),
  sym_total_area,
  tolerance = 1e-12
)
center_mz <- 200.004
expect_equal(
  center_mz - as.numeric(sym_trap[1L, "mz"]),
  as.numeric(sym_trap[2L, "mz"]) - center_mz,
  tolerance = 1e-12
)

## On a binary-exact grid symmetry and area conservation hold to machine epsilon.
sym_exact_mz <- 200 + (0:8) / 1024
sym_exact_trap <- .peaks_combine(
  cbind(mz = sym_exact_mz, intensity = sym_int),
  tolerance = 0.02,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  intensity_method = "trapezoid",
  deconvolve = FALSE,
  valley_ratio = 0.25,
  valley_hws = 1L
)
expect_identical(
  as.numeric(sym_exact_trap[1L, "intensity"]),
  as.numeric(sym_exact_trap[2L, "intensity"])
)
expect_identical(
  sum(sym_exact_trap[, "intensity"]),
  .trapezoid_area(sym_exact_mz, sym_int)
)

## Non-uniform asymmetric grid with 3 peaks still conserves 100% trapezoid area.
nu_mz <- c(300.000, 300.001, 300.004, 300.006, 300.007, 300.011, 300.013)
nu_int <- c(10, 120, 15, 90, 10, 150, 5)
nu_trap <- .peaks_combine(
  cbind(mz = nu_mz, intensity = nu_int),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  intensity_method = "trapezoid",
  deconvolve = FALSE,
  valley_ratio = 0.25,
  valley_hws = 1L
)
expect_equal(nrow(nu_trap), 3L)
expect_equal(
  sum(nu_trap[, "intensity"]),
  .trapezoid_area(nu_mz, nu_int),
  tolerance = 1e-12
)

## Discrete base::sum also conserves 100% total intensity and symmetry on hard
## splits via half-valley attribution.
sym_sum <- .peaks_combine(
  cbind(mz = sym_mz, intensity = sym_int),
  tolerance = 0.02,
  ppm = 0,
  intensityFun = base::sum,
  spectrumMsLevel = 1L,
  intensity_method = "func",
  deconvolve = FALSE,
  valley_ratio = 0.25,
  valley_hws = 1L
)
expect_equal(nrow(sym_sum), 2L)
expect_equal(
  as.numeric(sym_sum[1L, "intensity"]),
  as.numeric(sym_sum[2L, "intensity"]),
  tolerance = 1e-12
)
expect_equal(sum(sym_sum[, "intensity"]), sum(sym_int), tolerance = 1e-12)

## Splitting uses the same edge-baseline rule as centroid and area estimation
## (.subtract_baseline): a floor that is not below the group maximum is not
## subtracted, so a doublet whose edges are its apices is not erased.
spl_edges <- c(10, 1, 10)
expect_equal(
  .split_peak_group(
    1:3,
    spl_edges,
    valley_ratio = 0.2,
    hws = 1L,
    baseline_subtract = TRUE
  ),
  .split_peak_group(1:3, spl_edges, valley_ratio = 0.2, hws = 1L)
)
expect_equal(
  .split_peak_group(1:3, spl_edges, valley_ratio = 0.2, hws = 1L),
  list(1:2, 2:3)
)

## A continuously sampled group whose peaks are separated by zero intensities
## splits at every zero valley without one recursion level per peak.
zero_run <- rep(c(0, 0, 10, 100, 10, 0), 400L)
old_expr <- options(expressions = 100L)
zero_segs <- .split_peak_group(seq_along(zero_run), zero_run)
options(old_expr)
expect_equal(length(zero_segs), 400L)
expect_true(all(vapply(zero_segs, function(i) max(zero_run[i]), 1) == 100))

## Tied valley minima are split at the center of their span, so a mirrored
## group is split into mirrored segments.
tie_ints <- c(0, 0, 1.5, 1.6, 0, 4.6, 0, 0.4, 0, 4.7, 0)
expect_identical(
  .split_peak_group(seq_along(tie_ints), tie_ints),
  list(1:8, 8:11)
)
## The same holds with plateau maxima.
mirrored_split <- function(x, ...) {
  rev(lapply(
    .split_peak_group(seq_along(x), rev(x), ...),
    function(i) rev(length(x) + 1L - i)
  ))
}
for (tied in list(
  tie_ints,
  c(1, 0, 2, 5, 0, 2, 2, 0, 0, 3, 1, 6, 7, 3, 0, 4, 2, 1, 5, 0, 1, 2, 6)
)) {
  expect_identical(
    mirrored_split(tied, baseline_subtract = TRUE),
    .split_peak_group(seq_along(tied), tied, baseline_subtract = TRUE)
  )
}

## Non-zero decaying baseline with >1,100 peaks must not overflow the stack
## and must run in well under a second.
cont_n <- 50000L
cont_mz <- numeric(cont_n)
cont_mz[1L] <- 100
for (i in 2:cont_n) {
  cont_mz[i] <- cont_mz[i - 1L] + 0.0016 * sqrt(cont_mz[i - 1L] / 100)
}
cont_int <- 5 + 45 * exp(-(cont_mz - 100) / 40)
for (p in seq(30L, cont_n - 30L, by = 40L)) {
  cont_int[(p - 8L):(p + 8L)] <- cont_int[(p - 8L):(p + 8L)] +
    1000 * exp(-0.5 * ((-8:8) / 2.5)^2)
}
old_expr2 <- options(expressions = 200L)
t0 <- proc.time()[["elapsed"]]
cont_segs <- .split_peak_group(seq_along(cont_int), cont_int)
t_cont <- proc.time()[["elapsed"]] - t0
options(old_expr2)
expect_equal(length(cont_segs), 1249L)
expect_true(t_cont < 2)

## Mixed continuous spectrum (resolved peaks + an unresolved doublet) takes the
## fallback .valley_scores() path and still splits cleanly without overflowing.
mix_n <- 200L * 40L
mix_mz <- 100 + seq_len(mix_n) * 0.0016
mix_int <- 5 + 45 * exp(-(mix_mz - 100) / 40)
for (p in seq(30L, mix_n - 30L, by = 40L)) {
  mix_int[(p - 8L):(p + 8L)] <- mix_int[(p - 8L):(p + 8L)] +
    1000 * exp(-0.5 * ((-8:8) / 2.5)^2)
}
mix_int[108:116] <- mix_int[108:116] + 1000 * exp(-0.5 * ((-4:4) / 2.5)^2)
mix_int[112] <- mix_int[112] + 500
mix_segs <- .split_peak_group(seq_along(mix_int), mix_int)
expect_equal(length(mix_segs), 199L)

## Even-span non-contiguous tied valley conserves exact trapezoid area and
## stays mirror-symmetric when the m/z axis is reversed.
even_tie_mz <- 200 + (0:11) * 0.001
even_tie_int <- c(0, 50, 100, 30, 0, 1, 29, 0, 30, 100, 50, 0)
even_fwd <- .peaks_combine(
  cbind(mz = even_tie_mz, intensity = even_tie_int),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  intensity_method = "trapezoid",
  deconvolve = FALSE,
  valley_ratio = 0.2,
  valley_hws = 2L
)
even_rev <- .peaks_combine(
  cbind(mz = even_tie_mz, intensity = rev(even_tie_int)),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  intensity_method = "trapezoid",
  deconvolve = FALSE,
  valley_ratio = 0.2,
  valley_hws = 2L
)
expect_equal(
  sum(even_fwd[, "intensity"]),
  .trapezoid_area(even_tie_mz, even_tie_int),
  tolerance = 1e-12
)
expect_equal(
  sum(even_rev[, "intensity"]),
  .trapezoid_area(even_tie_mz, even_tie_int),
  tolerance = 1e-12
)
expect_equal(
  rev(as.numeric(even_rev[, "intensity"])),
  as.numeric(even_fwd[, "intensity"]),
  tolerance = 1e-12
)
