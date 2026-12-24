## Tests for the mathematical algorithms in CentroidR:
## 1. Valley splitting scored against the maxima up to the next deeper valley
##    and local baseline subtraction (.split_peak_group)
## 2. Apex-centered weighted log-quadratic (Guo-Caruana) Gaussian centroiding
##    and interpolated apex / area estimation (.fit_gaussian_peak)
## 3. Numerical trapezoidal integration (.trapezoid_area)
## 4. Gauss-Seidel Gaussian mixture tail deconvolution (.deconvolve_subpeaks)
## 5. Exact mass-analyzer local Jacobian domain grouping (.group_mz_domain)
## 6. Chronological MS1/MS2 scan order preservation (.process_spectra)

library(tinytest)

source(
  if (file.exists("helper-logging.R")) {
    "helper-logging.R"
  } else {
    "inst/tinytest/helper-logging.R"
  }
)

.split_peak_group <- getFromNamespace(".split_peak_group", "CentroidR")
.fit_gaussian_peak <- getFromNamespace(".fit_gaussian_peak", "CentroidR")
.trapezoid_area <- getFromNamespace(".trapezoid_area", "CentroidR")
.deconvolve_subpeaks <- getFromNamespace(".deconvolve_subpeaks", "CentroidR")
.group_mz_domain <- getFromNamespace(".group_mz_domain", "CentroidR")
.peak_group_mzs <- getFromNamespace(".peak_group_mzs", "CentroidR")
.peak_group_intensities <- getFromNamespace(
  ".peak_group_intensities",
  "CentroidR"
)
.peaks_combine <- getFromNamespace(".peaks_combine", "CentroidR")

combine_1 <- function(
  mz_v,
  int_v,
  tolerance = 0.05,
  intensity_fun = base::max,
  mz_fun = base::mean,
  weighted = TRUE,
  centroid_method = "weighted",
  intensity_method = "func",
  deconvolve = FALSE,
  valley_ratio = 0.50,
  valley_hws = 1L
) {
  .peaks_combine(
    cbind(mz = mz_v, intensity = int_v),
    tolerance = tolerance,
    ppm = 0,
    intensityFun = intensity_fun,
    mzFun = mz_fun,
    weighted = weighted,
    spectrumMsLevel = 1L,
    msLevel = 1L,
    timeDomain = FALSE,
    domain_scaling = "linear",
    centroid_method = centroid_method,
    intensity_method = intensity_method,
    deconvolve = deconvolve,
    valley_ratio = valley_ratio,
    valley_hws = valley_hws
  )
}

## 1. Valley scoring and baseline subtraction

## Two major peaks (intensity 1000 at indices 3 and 13) separated by a deep
## valley (intensity 10 at indices 6 and 10) with a small noise ripple
## (intensity 15 at index 8) inside the valley.
## Adjacent-maxima logic compares (1000, 15) with valley 10 -> 10/15 = 0.67 > 0.2
## and fails to split. Basin scoring pairs the valley with the
## major peaks (10/1000 = 0.01 <= 0.2) and splits cleanly into two peaks.
ripple_doublet <- c(
  10,
  500,
  1000,
  500,
  50,
  10,
  12,
  15,
  12,
  10,
  50,
  500,
  1000,
  500,
  10
)
ripple_segs <- .split_peak_group(
  seq_along(ripple_doublet),
  ripple_doublet,
  valley_ratio = 0.2,
  hws = 2L
)
expect_equal(length(ripple_segs), 2L)
expect_true(3L %in% ripple_segs[[1]])
expect_true(13L %in% ripple_segs[[2]])

## A shallow noise bump on the flank of Peak 1 (m1=1000, v1=150, m2=160)
## followed by a deep valley (v2=10) before Peak 2 (m3=1000):
## v1 is bounded on the right by the deeper valley v2=10, so its right basin
## maximum is 160 (score 150/160 = 0.9375 > 0.2) and the flank bump is NOT
## falsely split, while the true deep valley v2 splits (10/1000 = 0.01 <= 0.2).
flank_bump <- c(100, 1000, 400, 150, 155, 160, 155, 80, 10, 80, 500, 1000, 100)
flank_segs <- .split_peak_group(
  seq_along(flank_bump),
  flank_bump,
  valley_ratio = 0.2,
  hws = 1L
)
expect_equal(length(flank_segs), 2L)
expect_equal(flank_segs[[1]], 1:9)
expect_equal(flank_segs[[2]], 9:13)

## Baseline subtraction enables splitting a doublet sitting on an elevated
## constant background floor (e.g. background = 200, peaks = 1200, valley = 300:
## unsubtracted ratio is 300/1200 = 0.25 > 0.2; baseline-subtracted ratio is
## (300-200)/(1200-200) = 0.10 <= 0.2).
elevated <- c(200, 700, 1200, 700, 300, 700, 1200, 700, 200)
expect_equal(
  length(.split_peak_group(
    seq_along(elevated),
    elevated,
    valley_ratio = 0.2,
    hws = 2L,
    baseline_subtract = FALSE
  )),
  1L
)
expect_equal(
  length(.split_peak_group(
    seq_along(elevated),
    elevated,
    valley_ratio = 0.2,
    hws = 2L,
    baseline_subtract = TRUE
  )),
  2L
)

## 2. Weighted Log-Quadratic (Guo-Caruana) Gaussian Centroid & Apex Estimator

## Exact recovery of continuous Gaussian center and apex across shifted sampling
## phases and asymmetric window truncation (eliminating pixel-locking and
## picket-fence attenuation).
true_mz <- 500.000000
true_amp <- 10000
sigma <- 0.00425
offsets <- (-1:3) + 0.37 # Asymmetric truncation + off-center phase shift
mz_pts <- true_mz + offsets * 0.0042
int_pts <- true_amp * exp(-0.5 * ((mz_pts - true_mz) / sigma)^2)

fit_g <- .fit_gaussian_peak(mz_pts, int_pts, exponent = 3)
expect_true(fit_g$valid)
expect_true(abs(fit_g$mz - true_mz) / true_mz * 1e6 < 1e-6)
expect_true(abs(fit_g$apex - true_amp) / true_amp < 1e-6)
expect_true(abs(fit_g$sigma - sigma) / sigma < 1e-6)

## The area extends past the last points, here cut 1.4 sigma left of the apex,
## but not from points that hold less than 80% of it.
area_of <- function(offsets) {
  mz <- true_mz + offsets * 0.0042
  .fit_gaussian_peak(
    mz,
    true_amp * exp(-0.5 * ((mz - true_mz) / sigma)^2)
  )$area
}
expect_equal(
  area_of((-2:3) + 0.6),
  true_amp * sigma * sqrt(2 * pi),
  tolerance = 1e-6
)
expect_equal(fit_g$area, .trapezoid_area(mz_pts, int_pts))

## Compare against power-weighted mean and discrete max(), which suffer from
## asymmetric truncation bias and picket-fence underestimation on the same data.
mz_weighted_mean <- sum(mz_pts * int_pts^3) / sum(int_pts^3)
expect_true(abs(fit_g$mz - true_mz) < abs(mz_weighted_mean - true_mz) * 1e-4)
expect_true(max(int_pts) < 0.95 * true_amp)
expect_true(abs(fit_g$apex - true_amp) < 1e-4)

## Fallback on < 3 points or non-concave profiles
fit_2pt <- .fit_gaussian_peak(c(100, 100.002), c(10, 50), exponent = 3)
expect_false(fit_2pt$valid)
expect_equal(fit_2pt$mz, stats::weighted.mean(c(100, 100.002), c(10, 50)^3))
expect_equal(fit_2pt$apex, 50)

fit_convex <- .fit_gaussian_peak(
  c(100, 100.001, 100.002),
  c(50, 10, 50),
  exponent = 3
)
expect_false(fit_convex$valid)
expect_equal(fit_convex$mz, 100.001)

## 3. Trapezoidal Area Integration

mz_trap <- c(100.000, 100.002, 100.004)
int_trap <- c(10, 50, 20)
expected_area <- 0.5 * (10 + 50) * 0.002 + 0.5 * (50 + 20) * 0.002
expect_equal(.trapezoid_area(mz_trap, int_trap), expected_area)

## Baseline-subtracted trapezoidal area subtracts min(edge) = 10 -> c(0, 40, 10)
expected_area_bg <- 0.5 * (0 + 40) * 0.002 + 0.5 * (40 + 10) * 0.002
expect_equal(
  .trapezoid_area(mz_trap, int_trap, baseline_subtract = TRUE),
  expected_area_bg
)

## 4. Overlapping Multiplet Gaussian Tail Deconvolution

m1 <- 500.000000
m2 <- 500.017500
a1 <- 10000
a2 <- 2500
mz_dbl <- m1 + (seq(-4, 13) + 0.25) * 0.0022
int_dbl <- a1 *
  exp(-0.5 * ((mz_dbl - m1) / sigma)^2) +
  a2 * exp(-0.5 * ((mz_dbl - m2) / sigma)^2)

pk_hard <- combine_1(mz_dbl, int_dbl, deconvolve = FALSE)
pk_deconv <- combine_1(
  mz_dbl,
  int_dbl,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = TRUE
)

expect_equal(nrow(pk_hard), 2L)
expect_equal(nrow(pk_deconv), 2L)
## Deconvolved minor peak is much closer to true m2 and true apex a2 than hard split
err_hard_m2 <- abs(pk_hard[2, "mz"] - m2)
err_deconv_m2 <- abs(pk_deconv[2, "mz"] - m2)
expect_true(err_deconv_m2 < err_hard_m2 * 0.1)
expect_true(abs(pk_deconv[2, "intensity"] - a2) / a2 < 0.005)

## 5. Exact Mass-Analyzer Local Jacobian Domain Grouping

## A 7.5 ppm doublet at m/z 800 (0.006 Da apart) under ppm = 5, tolerance = 0:
## Legacy timeDomain = TRUE falsely merges it (due to 2x ppm distortion in sqrt space),
## whereas domain_scaling = "tof" or "linear" keeps the two peaks separate.
mz_800 <- c(800.000, 800.006)
expect_equal(
  length(unique(.group_mz_domain(
    mz_800,
    tolerance = 0,
    ppm = 5,
    timeDomain = TRUE,
    domain_scaling = "legacy"
  ))),
  1L
)
expect_equal(
  length(unique(.group_mz_domain(
    mz_800,
    tolerance = 0,
    ppm = 5,
    domain_scaling = "tof"
  ))),
  2L
)

## Local Jacobian TOF scaling is invariant to adding a low-m/z noise point at m/z 25,
## whereas legacy timeDomain = TRUE changes the high-mass window when min(mz) changes.
mz_high_pair <- c(400.000, 400.006) # 0.006 Da apart
## At m/z = 400 with mz_ref = 100 and tolerance = 0.0035 Da:
## TOF local threshold = 0.0035 * (400 / 100)^0.5 = 0.007 Da >= 0.006 Da -> merges (1 group)
grp_tof_alone <- .group_mz_domain(
  mz_high_pair,
  tolerance = 0.0035,
  ppm = 0,
  domain_scaling = "tof",
  mz_ref = 100
)
grp_tof_with_low <- .group_mz_domain(
  c(25.0, mz_high_pair),
  tolerance = 0.0035,
  ppm = 0,
  domain_scaling = "tof",
  mz_ref = 100
)
expect_equal(length(unique(grp_tof_alone)), 1L)
expect_equal(grp_tof_with_low[2], grp_tof_with_low[3])

## Analyzer scaling exponent hierarchy at m/z = 400 (m / mz_ref = 4) with tolerance = 0.001 Da:
## linear (4^0 = 1 -> 0.001 Da) < tof (4^0.5 = 2 -> 0.002 Da) <
## orbitrap (4^1.5 = 8 -> 0.008 Da) < fticr (4^2 = 16 -> 0.016 Da)
mz_step_005 <- c(400.000, 400.005) # 0.005 Da gap
for (spec in list(
  list(scaling = "linear", expected = 2L),
  list(scaling = "tof", expected = 2L),
  list(scaling = "orbitrap", expected = 1L),
  list(scaling = "fticr", expected = 1L)
)) {
  expect_equal(
    length(unique(.group_mz_domain(
      mz_step_005,
      tolerance = 0.001,
      ppm = 0,
      domain_scaling = spec$scaling,
      mz_ref = 100
    ))),
    spec$expected
  )
}

## 6. Chronological Scan Order Preservation in .process_spectra

interleaved_sp <- make_test_spectra(
  c(1L, 2L, 1L, 2L, 1L),
  list(
    c(100, 100.0005),
    c(500, 500.0005),
    c(200, 200.0005),
    c(600, 600.0005),
    c(300, 300.0005)
  ),
  list(
    c(10, 50),
    c(40, 400),
    c(20, 200),
    c(60, 600),
    c(30, 300)
  ),
  rtime = c(1.0, 1.2, 2.0, 2.4, 3.0)
)

proc_sp <- run_process_spectra(
  interleaved_sp,
  mz_tol_ppm_ms1 = 0,
  mz_tol_ppm_ms2 = 0
)

expect_equal(Spectra::rtime(proc_sp), c(1.0, 1.2, 2.0, 2.4, 3.0))
expect_equal(Spectra::msLevel(proc_sp), c(1L, 2L, 1L, 2L, 1L))

## 7. End-to-end centroid_one_file() with estimator options

e2e_run <- centroid_temp_spectra(
  make_test_spectra(1L, list(mz_pts), list(int_pts)),
  min_datapoints_ms1 = 3L,
  mz_tol_da_ms1 = 0.05,
  mz_tol_ppm_ms1 = 10,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = TRUE,
  valley_ratio = 0.25,
  valley_hws = 2L,
  baseline_subtract = FALSE,
  domain_scaling = "tof",
  mz_ref = 100,
  tag = "math_e2e_"
)
expect_true(e2e_run$ok)

e2e_peaks <- Spectra::peaksData(
  Spectra::Spectra(e2e_run$outfile, backend = Spectra::MsBackendMzR())
)[[1]]
expect_equal(nrow(e2e_peaks), 1L)
expect_true(abs(e2e_peaks[1, "mz"] - true_mz) / true_mz * 1e6 < 1e-4)
expect_true(abs(e2e_peaks[1, "intensity"] - true_amp) / true_amp < 1e-4)

unlink(e2e_run$dir, recursive = TRUE)

## 8. Edge Cases, Branch Coverage, and Mutation-Killing Boundary Tests

## 8a. .split_peak_group boundary & mutation tests
## 3-point group with 2 endpoint maxima and an interior valley splits when length(idx) == 3L
expect_equal(
  .split_peak_group(1:3, c(100, 5, 100), valley_ratio = 0.2, hws = 1L),
  list(1:2, 2:3)
)

## Asymmetric ripple valleys inside a deep basin to test both k_left and
## k_right basin boundary loops strictly
ripple_asym_left <- c(10, 1000, 50, 10, 15, 12, 50, 1000, 10) # left valley 10 below right valley 12
expect_equal(
  length(.split_peak_group(
    seq_along(ripple_asym_left),
    ripple_asym_left,
    valley_ratio = 0.2,
    hws = 1L
  )),
  2L
)
ripple_asym_right <- c(10, 1000, 50, 12, 15, 10, 50, 1000, 10) # left valley 12 above right valley 10
expect_equal(
  length(.split_peak_group(
    seq_along(ripple_asym_right),
    ripple_asym_right,
    valley_ratio = 0.2,
    hws = 1L
  )),
  2L
)

## Exact boundary: valley / peak_floor == valley_ratio splits (<=), > does not
boundary_doublet <- c(10, 100, 20, 100, 10)
expect_equal(
  length(.split_peak_group(
    seq_along(boundary_doublet),
    boundary_doublet,
    valley_ratio = 0.2,
    hws = 1L
  )),
  2L
)
expect_equal(
  length(.split_peak_group(
    seq_along(boundary_doublet),
    boundary_doublet,
    valley_ratio = 0.1999,
    hws = 1L
  )),
  1L
)

## All-zero / non-positive maxima (peak_floor <= 0) do not split
zero_with_neg_valley <- c(-5, 0, -10, 0, -5)
expect_equal(
  .split_peak_group(
    seq_along(zero_with_neg_valley),
    zero_with_neg_valley,
    valley_ratio = 0.5,
    hws = 1L
  ),
  list(seq_along(zero_with_neg_valley))
)

## 8b. .fit_gaussian_peak edge cases & mutation tests
## Empty input (n == 0L)
fit_empty <- .fit_gaussian_peak(numeric(0), numeric(0))
expect_false(fit_empty$valid)
expect_true(is.na(fit_empty$mz))
expect_equal(fit_empty$apex, 0)
expect_equal(fit_empty$sigma, 0)
expect_equal(fit_empty$area, 0)

## Single point (n == 1L -> sigma == 0)
fit_1pt <- .fit_gaussian_peak(100.5, 42)
expect_false(fit_1pt$valid)
expect_equal(fit_1pt$mz, 100.5)
expect_equal(fit_1pt$apex, 42)
expect_equal(fit_1pt$sigma, 0)
expect_equal(fit_1pt$area, 0)

## Sharp peak where flanks are < 5% of apex (1 / 1000 = 0.001 < 0.05),
## forcing the length(core) < 3L neighborhood expansion (left_i:right_i)
mz_sharp <- c(200.000, 200.002, 200.004)
int_sharp <- c(1, 1000, 1)
fit_sharp <- .fit_gaussian_peak(mz_sharp, int_sharp, exponent = 2)
expect_true(fit_sharp$valid)
expect_equal(fit_sharp$mz, 200.002)
expect_equal(fit_sharp$apex, 1000)

## Baseline subtraction inside .fit_gaussian_peak restores baseline floor to apex
bg_level <- 150
int_pts_bg <- int_pts + bg_level
fit_g_bg <- .fit_gaussian_peak(
  mz_pts,
  int_pts_bg,
  exponent = 3,
  baseline_subtract = TRUE
)
expect_true(fit_g_bg$valid)
expect_true(abs(fit_g_bg$mz - fit_g$mz) < 1e-4)
expect_true(abs(fit_g_bg$apex - (true_amp + bg_level)) < 50)

## All-zero intensities in .fit_gaussian_peak (w_sum == 0 fallback to mzFun)
fit_zeros <- .fit_gaussian_peak(
  c(100, 101, 102),
  c(0, 0, 0),
  mzFun = stats::median
)
expect_false(fit_zeros$valid)
expect_equal(fit_zeros$mz, 101)
expect_equal(fit_zeros$apex, 0)

## Monotonic 3-point profile where concave vertex falls outside [min(m_c), max(m_c)]
fit_mono <- .fit_gaussian_peak(
  c(100.000, 100.002, 100.004),
  c(100, 72, 50),
  exponent = 1
)
expect_false(fit_mono$valid)

## 8c. .trapezoid_area edge cases & mutation tests
expect_equal(.trapezoid_area(numeric(0), numeric(0)), 0)
expect_equal(.trapezoid_area(100, 35), 0)

## Unsorted m/z input produces identical area to sorted input
expect_equal(
  .trapezoid_area(c(100.004, 100.000, 100.002), c(20, 10, 50)),
  expected_area
)

## Identical m/z values span no width
expect_equal(.trapezoid_area(c(100, 100, 100), c(10, 40, 20)), 0)

## 8d. .deconvolve_subpeaks edge cases
## Single segment (k_n < 2L) returns initial fit directly
single_dec <- .deconvolve_subpeaks(
  list(seq_along(mz_pts)),
  mz_pts,
  int_pts,
  exponent = 3
)
expect_equal(length(single_dec), 1L)
expect_equal(single_dec[[1]]$mz, fit_g$mz)

## Two-segment split where segment 1 has only 2 points (!fits[[1]]$valid)
mz_short_seg <- c(100.000, 100.002, 100.004, 100.006, 100.008, 100.010)
int_short_seg <- c(20, 100, 80, 70, 200, 50)
dec_short <- .deconvolve_subpeaks(
  list(1:2, 3:6),
  mz_short_seg,
  int_short_seg,
  exponent = 2
)
expect_equal(length(dec_short), 2L)
raw_fit_seg2 <- .fit_gaussian_peak(
  mz_short_seg[3:6],
  int_short_seg[3:6],
  exponent = 2
)
expect_true(dec_short[[2]]$mz > raw_fit_seg2$mz)

## Two-segment split where segment 1 has a single point (no valid fit, so no
## tail) and its 3-point neighborhood contains a zero intensity
mz_deg_seg <- c(100.000, 100.002, 100.004, 100.006, 100.008)
int_deg_seg <- c(100, 0, 50, 200, 50)
dec_deg <- .deconvolve_subpeaks(
  list(1L, 2:5),
  mz_deg_seg,
  int_deg_seg,
  exponent = 2
)
expect_equal(length(dec_deg), 2L)
expect_true(all(vapply(dec_deg, function(f) is.finite(f$mz), logical(1))))

## 8e. .group_mz_domain edge cases (n == 0L and n == 1L) and tight exponent brackets
expect_equal(.group_mz_domain(numeric(0)), integer(0))
expect_equal(.group_mz_domain(250.0), 1L)

## At m/z = 400, mz_ref = 100 (ratio = 4), tolerance = 0.001, ppm = 0:
## tof (4^0.5 = 2 -> tol = 0.002): 0.0019 merges (1L), 0.0021 splits (2L)
## orbitrap (4^1.5 = 8 -> tol = 0.008): 0.0079 merges (1L), 0.0081 splits (2L)
## fticr (4^2.0 = 16 -> tol = 0.016): 0.0159 merges (1L), 0.0161 splits (2L)
bracket_specs <- list(
  list(scaling = "tof", mz2 = 400.0019, expected = 1L),
  list(scaling = "tof", mz2 = 400.0021, expected = 2L),
  list(scaling = "orbitrap", mz2 = 400.0079, expected = 1L),
  list(scaling = "orbitrap", mz2 = 400.0081, expected = 2L),
  list(scaling = "fticr", mz2 = 400.0159, expected = 1L),
  list(scaling = "fticr", mz2 = 400.0161, expected = 2L)
)
for (spec in bracket_specs) {
  expect_equal(
    length(unique(.group_mz_domain(
      c(400, spec$mz2),
      tolerance = 0.001,
      ppm = 0,
      domain_scaling = spec$scaling,
      mz_ref = 100
    ))),
    spec$expected
  )
}

## 8f. .peak_group_mzs & .peak_group_intensities all branches
grp_list <- list(1:3, 4:5)
mz_vec <- c(100.000, 100.002, 100.004, 200.000, 200.002)

## weighted = TRUE, centroid_method = "weighted", baseline_subtract = TRUE
## Group 1 has baseline 10 -> c(0, 40, 0) -> centroid exactly 100.002
## Group 2 has 2 points; if we also test a 3-point flat group c(20, 20, 20),
## baseline_subtract leaves weights > 0, whereas c(20, 0, 20) gives w == 0
mzs_bs <- .peak_group_mzs(
  list(1:3, 4:6),
  c(100.000, 100.002, 100.004, 200.000, 200.002, 200.004),
  c(10, 50, 10, 0, 0, 0),
  weighted = TRUE,
  intensity_exponent = 2,
  mzFun = base::mean,
  centroid_method = "weighted",
  baseline_subtract = TRUE
)
expect_equal(mzs_bs, c(100.002, 200.002))

## centroid_method = "func" uses mzFun even when weighted = TRUE
mzs_func <- .peak_group_mzs(
  list(1:3),
  c(100.000, 100.002, 100.010),
  c(1, 1000, 1),
  weighted = TRUE,
  intensity_exponent = 3,
  mzFun = base::mean,
  centroid_method = "func"
)
expect_equal(mzs_func, mean(c(100.000, 100.002, 100.010)))

## .peak_group_intensities with trapezoid, gaussian_area, gaussian_apex, and gate <= 0
gate_zero_fun <- function(x) if (length(x) < 3L) 0 else max(x)
ints_trap <- .peak_group_intensities(
  grp_list,
  c(10, 50, 20, 10, 30),
  intensityFun = gate_zero_fun,
  mz_raw = mz_vec,
  intensity_method = "trapezoid"
)
expect_equal(ints_trap[1], expected_area)
expect_equal(ints_trap[2], 0)

ints_garea <- .peak_group_intensities(
  list(seq_along(mz_pts), 1:2),
  c(int_pts, 10, 20),
  intensityFun = gate_zero_fun,
  mz_raw = c(mz_pts, 600.000, 600.002),
  intensity_method = "gaussian_area",
  intensity_exponent = 3
)
expect_equal(ints_garea[1], fit_g$area)
expect_equal(ints_garea[2], 0)

ints_gapex <- .peak_group_intensities(
  list(seq_along(mz_pts)),
  int_pts,
  intensityFun = base::max,
  mz_raw = mz_pts,
  intensity_method = "gaussian_apex",
  intensity_exponent = 3
)
expect_equal(ints_gapex[1], fit_g$apex)

## 8g. .peaks_combine with deconvolve = TRUE across centroid_method and intensity_method
pk_deconv_area <- combine_1(
  mz_dbl,
  int_dbl,
  weighted = FALSE,
  centroid_method = "func",
  intensity_method = "gaussian_area",
  deconvolve = TRUE
)
expect_equal(nrow(pk_deconv_area), 2L)
expect_true(all(pk_deconv_area[, "intensity"] > 0))

## Deconvolve with intensity_method = "trapezoid" and a sub-peak gated to 0
## (second peak has < 8 points so min_datapoints = 8 gates it to 0)
pk_deconv_trap_gated <- combine_1(
  mz_dbl,
  int_dbl,
  intensity_fun = function(x) if (length(x) < 10L) 0 else max(x),
  centroid_method = "gaussian",
  intensity_method = "trapezoid",
  deconvolve = TRUE
)
expect_equal(nrow(pk_deconv_trap_gated), 2L)
expect_true(pk_deconv_trap_gated[1, "intensity"] > 0)
expect_equal(pk_deconv_trap_gated[2, "intensity"], 0)

## 8h. Parameter validation in centroid_one_file() for new arguments
bad_param_cases <- list(
  list(args = list(centroid_method = "bad"), pattern = "should be one of"),
  list(args = list(intensity_method = "bad"), pattern = "should be one of"),
  list(args = list(domain_scaling = "bad"), pattern = "should be one of"),
  list(args = list(deconvolve = NA), pattern = "deconvolve"),
  list(args = list(baseline_subtract = NA), pattern = "baseline_subtract"),
  list(args = list(valley_ratio = -0.1), pattern = "valley_ratio"),
  list(args = list(valley_ratio = 1.1), pattern = "valley_ratio"),
  list(args = list(valley_hws = 0L), pattern = "valley_hws"),
  list(args = list(valley_hws = 1.5), pattern = "valley_hws"),
  list(args = list(mz_ref = 0), pattern = "mz_ref"),
  list(args = list(mz_ref = -100), pattern = "mz_ref")
)
for (tc in bad_param_cases) {
  expect_error(
    do.call(
      CentroidR::centroid_one_file,
      c(list("x.mzML", pattern = "x", replacement = "y"), tc$args)
    ),
    pattern = tc$pattern
  )
}

## 9. Baseline area, intensity weights, deconvolution routing

## Baseline-subtracted Gaussian area excludes constant baseline offset
fit_nobg_bs <- .fit_gaussian_peak(
  mz_pts,
  int_pts,
  exponent = 3,
  baseline_subtract = TRUE
)
fit_bg500 <- .fit_gaussian_peak(
  mz_pts,
  int_pts + 500,
  exponent = 3,
  baseline_subtract = TRUE
)
expect_equal(fit_bg500$area, fit_nobg_bs$area, tolerance = 1e-10)

mz_wide <- 500 + (-8:8) * 0.0042
int_wide <- 10000 * exp(-0.5 * ((mz_wide - 500) / sigma)^2)
fit_wide_bg <- .fit_gaussian_peak(
  mz_wide,
  int_wide + 500,
  exponent = 3,
  baseline_subtract = TRUE
)
expect_equal(
  fit_wide_bg$area,
  10000 * sigma * sqrt(2 * pi),
  tolerance = 1e-3
)

## Deconvolving overlapping peaks with baseline_subtract uses net amplitude
segs_dbl <- .split_peak_group(
  seq_along(int_dbl),
  int_dbl,
  valley_ratio = 0.50,
  hws = 1L
)
dec_nobg <- .deconvolve_subpeaks(
  segs_dbl,
  mz_dbl,
  int_dbl,
  exponent = 3,
  baseline_subtract = FALSE
)
dec_withbg <- .deconvolve_subpeaks(
  segs_dbl,
  mz_dbl,
  int_dbl + 500,
  exponent = 3,
  baseline_subtract = TRUE
)
expect_equal(
  vapply(dec_withbg, `[[`, numeric(1), "area"),
  vapply(dec_nobg, `[[`, numeric(1), "area"),
  tolerance = 0.05
)

## Negative intensity_exponent rejected; negative intensities & 0 exponent safe
expect_error(
  CentroidR::centroid_one_file(
    "x.mzML",
    pattern = "x",
    replacement = "y",
    intensity_exponent = -1
  ),
  pattern = "intensity_exponent"
)
fit_neg <- .fit_gaussian_peak(
  c(100, 100.001, 100.002),
  c(-5, 0, -2),
  exponent = 1.5
)
expect_equal(fit_neg$mz, 100.001)
expect_false(fit_neg$valid)
expect_equal(
  .peak_group_mzs(
    list(1:3),
    c(100, 100.001, 100.002),
    c(-5, 0, -2),
    weighted = TRUE,
    intensity_exponent = 1.5,
    mzFun = base::mean
  ),
  100.001
)
expect_equal(
  .peak_group_mzs(
    list(1:3),
    c(100, 100.001, 100.002),
    c(10, 100, 10),
    weighted = TRUE,
    intensity_exponent = 0,
    mzFun = base::mean
  ),
  100.001
)

## deconvolve = TRUE must not alter unsplit singlets or ignore methods
mz_mix <- c(mz_dbl, 600.000, 600.001, 600.002)
int_mix <- c(int_dbl, 20, 100, 20)
res_nodec <- combine_1(
  mz_mix,
  int_mix,
  tolerance = 0.005,
  intensity_fun = base::sum,
  deconvolve = FALSE
)
res_dec <- combine_1(
  mz_mix,
  int_mix,
  tolerance = 0.005,
  intensity_fun = base::sum,
  deconvolve = TRUE
)
expect_equal(as.numeric(res_dec[3, "intensity"]), 140)
expect_equal(
  as.numeric(res_dec[3, "mz"]),
  as.numeric(res_nodec[3, "mz"]),
  tolerance = 1e-12
)
expect_true(any(
  abs(as.numeric(res_dec[1:2, "mz"]) - as.numeric(pk_deconv[, "mz"])) > 1e-6
))

res_dec_gapex <- combine_1(
  mz_mix,
  int_mix,
  tolerance = 0.005,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = TRUE
)
expect_equal(nrow(res_dec_gapex), 3L)
expect_true(abs(as.numeric(res_dec_gapex[2, "intensity"]) - a2) / a2 < 0.005)

## Split doublet trapezoid area with deconvolve = TRUE moves the tails between
## the sub-peaks and keeps the area of the multiplet
trap_raw <- combine_1(
  mz_dbl,
  int_dbl,
  intensity_method = "trapezoid",
  deconvolve = FALSE
)
trap_dec <- combine_1(
  mz_dbl,
  int_dbl,
  intensity_method = "trapezoid",
  deconvolve = TRUE
)
expect_true(trap_dec[2L, "intensity"] > trap_raw[2L, "intensity"])
expect_equal(sum(trap_dec[, "intensity"]), sum(trap_raw[, "intensity"]))

## Low-intensity scale invariance (no 1e-6 clamp distortion)
pk_scale1 <- combine_1(
  mz_dbl,
  int_dbl,
  centroid_method = "gaussian",
  intensity_method = "gaussian_area",
  deconvolve = TRUE
)
pk_scale9 <- combine_1(
  mz_dbl,
  int_dbl * 1e-9,
  centroid_method = "gaussian",
  intensity_method = "gaussian_area",
  deconvolve = TRUE
)
expect_equal(
  pk_scale9[, "intensity"],
  pk_scale1[, "intensity"] * 1e-9,
  tolerance = 1e-4
)

## Gaussian fallback heights do not depend on the user intensity aggregator.
## The second sub-peak has two non-zero points, so its log-quadratic fit is
## invalid; its tail amplitude and reported apex must be its observed maximum
## (3000), not intensityFun() of its points (sum = 5000).
fb_mz <- seq(99.990, 100.020, by = 0.001)
fb_int <- round(1e4 * exp(-0.5 * ((fb_mz - 100.000) / 0.002)^2), 3)
fb_int[fb_mz > 100.0075] <- 0
fb_int[c(24L, 25L)] <- c(3000, 2000)
fb_max <- combine_1(
  fb_mz,
  fb_int,
  tolerance = 0.01,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = TRUE,
  valley_ratio = 0.2,
  valley_hws = 2L
)
fb_sum <- combine_1(
  fb_mz,
  fb_int,
  tolerance = 0.01,
  intensity_fun = base::sum,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = TRUE,
  valley_ratio = 0.2,
  valley_hws = 2L
)
expect_equal(nrow(fb_max), 2L)
expect_identical(fb_sum, fb_max)
expect_equal(unname(fb_max[2L, "intensity"]), 3000)
## The spike has no valid fit and therefore no tail model: the main Gaussian
## (mu = 100, A = 1e4) is recovered exactly, as without the spike.
expect_equal(unname(fb_max[1L, "mz"]), 100, tolerance = 1e-9)
expect_equal(unname(fb_max[1L, "intensity"]), 1e4, tolerance = 1e-6)
expect_equal(
  unname(.peak_group_intensities(
    list(1:2),
    c(10, 10),
    intensityFun = base::sum,
    mz_raw = c(100, 100.001),
    intensity_method = "gaussian_apex"
  )),
  10
)

## Differential test: domain_scaling = "linear" (alpha = 0) is the same rule as
## MsCoreUtils::group() on raw m/z (legacy, timeDomain = FALSE): a new group
## starts when diff(mz) >= tolerance + ppm * mz_left / 1e6 (+ sqrt(eps)).
lin_edge <- c(100, 100 + 0.0025 + sqrt(.Machine$double.eps) + 100 * 5 / 1e6)
expect_identical(
  as.integer(.group_mz_domain(lin_edge, 0.0025, 5, FALSE, "linear")),
  as.integer(MsCoreUtils::group(lin_edge, tolerance = 0.0025, ppm = 5))
)
set.seed(20261126L)
lin_parity <- vapply(
  seq_len(500L),
  function(i) {
    mz <- runif(1L, 50, 2000) + cumsum(runif(60L, 0, 0.008))
    identical(
      as.integer(.group_mz_domain(mz, 0.0025, 5, FALSE, "linear")),
      as.integer(.group_mz_domain(mz, 0.0025, 5, FALSE, "legacy"))
    )
  },
  logical(1)
)
expect_true(all(lin_parity))

## The log-quadratic fit uses Guo's (2011) weights y^2, independent of
## intensity_exponent. Oracle: stats::lm() of ln(y) on x, x^2 with weights y^2
## over the same core points (>= 5% of apex), vertex -b / 2c, sigma
## sqrt(-1 / 2c), amplitude exp(a - b^2 / 4c).
guo_mz <- seq(300.000, 300.020, by = 0.002)
guo_int <- 5e4 *
  exp(-0.5 * ((guo_mz - 300.0093) / 0.0035)^2) *
  c(1.04, 0.97, 1.02, 0.99, 1.03, 0.96, 1.01, 0.98, 1.05, 0.97, 1.02)
guo_core <- guo_int >= 0.05 * max(guo_int)
guo_x <- guo_mz[guo_core] - 300.010
guo_lm <- stats::lm(
  log(guo_int[guo_core]) ~ guo_x + I(guo_x^2),
  weights = guo_int[guo_core]^2
)
guo_c <- unname(stats::coef(guo_lm))
for (p in c(0, 1, 3, 6)) {
  guo_fit <- .fit_gaussian_peak(guo_mz, guo_int, exponent = p)
  expect_true(guo_fit$valid)
  expect_equal(
    guo_fit$mz,
    300.010 - guo_c[2L] / (2 * guo_c[3L]),
    tolerance = 1e-12
  )
  expect_equal(guo_fit$sigma, sqrt(-1 / (2 * guo_c[3L])), tolerance = 1e-8)
  expect_equal(
    guo_fit$amp,
    exp(guo_c[1L] - guo_c[2L]^2 / (4 * guo_c[3L])),
    tolerance = 1e-8
  )
}

## Coincident m/z values make the normal matrix singular: the fit falls back
## to the weighted mean instead of returning a vertex.
fit_coincident <- .fit_gaussian_peak(
  c(100, 100, 100.002, 100.002),
  c(50, 100, 90, 40)
)
expect_false(fit_coincident$valid)

## Exact grouping epsilon and split boundaries in .group_mz_domain():
## 100.0025 - 100 > 0.0025 in float64, so + sqrt(.Machine$double.eps) keeps
## the pair merged, while exact diff == tolerance + sqrt(eps) splits (>=).
expect_identical(
  .group_mz_domain(
    c(100, 100.0025),
    tolerance = 0.0025,
    ppm = 0,
    domain_scaling = "linear"
  ),
  c(1L, 1L)
)
expect_identical(
  .group_mz_domain(
    c(100, 100 + 0.0625 + sqrt(.Machine$double.eps)),
    tolerance = 0.0625,
    ppm = 0,
    domain_scaling = "linear"
  ),
  c(1L, 2L)
)

## Upper boundary valley_ratio = 1 is valid in .validate_centroid_args().
cfg_vr1 <- getFromNamespace(".validate_centroid_args", "CentroidR")(
  file = "in.mzML",
  pattern = "\\.mzML$",
  replacement = "_out.mzML",
  min_datapoints_ms1 = 5L,
  min_datapoints_ms2 = 1L,
  mz_tol_da_ms1 = 0.0025,
  mz_tol_da_ms2 = 0.0025,
  mz_tol_ppm_ms1 = 5,
  mz_tol_ppm_ms2 = 5,
  mz_fun_ms1 = base::mean,
  mz_fun_ms2 = base::mean,
  int_fun_ms1 = base::max,
  int_fun_ms2 = base::max,
  mz_weighted = TRUE,
  time_domain = TRUE,
  intensity_exponent = 3,
  centroid_method = "weighted",
  intensity_method = "func",
  deconvolve = FALSE,
  valley_ratio = 1,
  valley_hws = 2L,
  baseline_subtract = FALSE,
  domain_scaling = "tof",
  mz_ref = 100,
  batch_size = 4096L
)
expect_identical(cfg_vr1$valley_ratio, 1)

## 10. Non-finite Gaussian fit overflow falls back instead of leaking Inf/NaN
fit_ovf <- .fit_gaussian_peak(
  c(100.0000, 100.000005, 100.0100),
  c(100, 1000, 100)
)
expect_false(fit_ovf$valid)
expect_true(all(is.finite(c(
  fit_ovf$mz,
  fit_ovf$amp,
  fit_ovf$apex,
  fit_ovf$area
))))

dec_ovf <- .deconvolve_subpeaks(
  list(1:3, 4:6),
  c(100.0000, 100.000005, 100.0100, 100.020, 100.022, 100.024),
  c(100, 1000, 100, 10, 500, 10)
)
expect_false(dec_ovf[[1L]]$valid)
expect_true(all(is.finite(c(dec_ovf[[2L]]$mz, dec_ovf[[2L]]$apex))))
expect_true(all(is.finite(dec_ovf[[2L]]$ints_corr)))

## 11. Additional boundary and regression tests

## 11a. Flat plateau with valley_ratio = 1 must not split
flat_plat <- c(100, 100, 100, 100, 100, 100, 100)
expect_equal(
  length(.split_peak_group(
    seq_along(flat_plat),
    flat_plat,
    valley_ratio = 1,
    hws = 1L
  )),
  1L
)

## 11b. 4-peak baseline invariance (baseline subtracted once at outer group)
mz_4 <- seq(500.000, 500.060, by = 0.001)
int_4 <- 1000 *
  exp(-0.5 * ((mz_4 - 500.010) / 0.002)^2) +
  600 * exp(-0.5 * ((mz_4 - 500.022) / 0.002)^2) +
  1200 * exp(-0.5 * ((mz_4 - 500.036) / 0.002)^2) +
  800 * exp(-0.5 * ((mz_4 - 500.050) / 0.002)^2)
segs_4_nobg <- .split_peak_group(
  seq_along(int_4),
  int_4,
  valley_ratio = 0.25,
  hws = 1L,
  baseline_subtract = FALSE
)
segs_4_bg <- .split_peak_group(
  seq_along(int_4),
  int_4 + 400,
  valley_ratio = 0.25,
  hws = 1L,
  baseline_subtract = TRUE
)
expect_equal(length(segs_4_nobg), 4L)
expect_identical(segs_4_bg, segs_4_nobg)

## 11c. Intensity scaling (1e+-110, 1e102, 1e+-200) and non-finite fallback
.intensity_weights <- getFromNamespace(".intensity_weights", "CentroidR")
.weighted_centroid <- getFromNamespace(".weighted_centroid", "CentroidR")
expect_equal(.intensity_weights(numeric(0), 3), numeric(0))
expect_equal(.intensity_weights(c(10, 20), 0), c(1, 1))
expect_equal(
  .weighted_centroid(c(1e308, 1e308), c(2, 2), 3, FALSE, stats::median),
  1e308
)
for (sc in c(1e-200, 1e-110, 1e102, 1e110, 1e200)) {
  w_ref <- .peak_group_mzs(
    list(seq_along(mz_pts)),
    mz_pts,
    int_pts,
    weighted = TRUE,
    intensity_exponent = 3,
    mzFun = base::mean
  )
  w_sc <- .peak_group_mzs(
    list(seq_along(mz_pts)),
    mz_pts,
    int_pts * sc,
    weighted = TRUE,
    intensity_exponent = 3,
    mzFun = base::mean
  )
  expect_equal(w_sc, w_ref, tolerance = 1e-12)
  fit_sc <- .fit_gaussian_peak(mz_pts, int_pts * sc, exponent = 3)
  expect_true(fit_sc$valid)
  expect_equal(fit_sc$mz, fit_g$mz, tolerance = 1e-10)
  expect_equal(fit_sc$apex / sc, fit_g$apex, tolerance = 1e-8)
  expect_equal(fit_sc$sigma, fit_g$sigma, tolerance = 1e-10)
  expect_equal(fit_sc$area / sc, fit_g$area, tolerance = 1e-8)
}
expect_equal(
  .peak_group_mzs(
    list(1:2),
    c(1e308, 1e308),
    c(1, 1),
    weighted = TRUE,
    intensity_exponent = 3,
    mzFun = stats::median
  ),
  1e308
)

## 11d. m/z shift invariance in .fit_gaussian_peak()
fit_shift <- .fit_gaussian_peak(mz_pts + 1e5, int_pts, exponent = 3)
expect_true(fit_shift$valid)
expect_equal(fit_shift$mz - 1e5, fit_g$mz, tolerance = 1e-6)
expect_equal(fit_shift$apex, fit_g$apex, tolerance = 1e-6)
expect_equal(fit_shift$sigma, fit_g$sigma, tolerance = 1e-6)
expect_equal(fit_shift$area, fit_g$area, tolerance = 1e-6)

## 11e. Sharp 3-point Gaussian (flank = 0.5 and 0.01)
for (flank in c(0.5, 0.01)) {
  fit_3 <- .fit_gaussian_peak(
    c(300.000, 300.002, 300.004),
    c(flank, 1, flank) * 1000
  )
  expect_true(fit_3$valid)
  expect_equal(fit_3$mz, 300.002, tolerance = 1e-12)
  expect_equal(fit_3$apex, 1000, tolerance = 1e-9)
}

## 11f. Spike-neighbor deconvolution (left & right): invalid spike must not
## extend into or corrupt the valid Gaussian neighbor.
sp_mz <- seq(99.990, 100.020, by = 0.001)
sp_g <- 1e4 * exp(-0.5 * ((sp_mz - 100.005) / 0.002)^2)
sp_g[sp_mz < 99.997 | sp_mz > 100.013] <- 0
sp_left_int <- sp_g
sp_left_int[5:6] <- c(3000, 2000)
dec_left_sp <- .deconvolve_subpeaks(
  list(5:6, 7:length(sp_mz)),
  sp_mz,
  sp_left_int,
  exponent = 3
)
expect_false(dec_left_sp[[1L]]$valid)
expect_true(dec_left_sp[[2L]]$valid)
expect_equal(dec_left_sp[[2L]]$mz, 100.005, tolerance = 1e-5)
expect_equal(dec_left_sp[[2L]]$apex, 1e4, tolerance = 10)
expect_equal(
  dec_left_sp[[1L]]$apex,
  3000 - 1e4 * exp(-0.5 * ((sp_mz[5L] - 100.005) / 0.002)^2),
  tolerance = 1e-3
)

sp_right_int <- sp_g
sp_right_int[25:26] <- c(2000, 3000)
dec_right_sp <- .deconvolve_subpeaks(
  list(1:24, 25:26),
  sp_mz,
  sp_right_int,
  exponent = 3
)
expect_true(dec_right_sp[[1L]]$valid)
expect_false(dec_right_sp[[2L]]$valid)
expect_equal(dec_right_sp[[1L]]$mz, 100.005, tolerance = 1e-5)
expect_equal(dec_right_sp[[1L]]$apex, 1e4, tolerance = 10)
expect_equal(
  dec_right_sp[[2L]]$apex,
  3000 - 1e4 * exp(-0.5 * ((sp_mz[26L] - 100.005) / 0.002)^2),
  tolerance = 1e-3
)

## 11g. Noisy-valley deconvolve baseline: baseline subtracted ONCE on outer span
nv_mz <- seq(500.000, 500.030, by = 0.001)
nv_g1 <- 5000 * exp(-0.5 * ((nv_mz - 500.008) / 0.0022)^2)
nv_g2 <- 3000 * exp(-0.5 * ((nv_mz - 500.021) / 0.0022)^2)
nv_clean <- nv_g1 + nv_g2
nv_bg <- nv_clean + 400
nv_segs <- .split_peak_group(
  seq_along(nv_bg),
  nv_bg,
  valley_ratio = 0.3,
  hws = 1L,
  baseline_subtract = TRUE
)
expect_equal(length(nv_segs), 2L)
nv_dec_clean <- .deconvolve_subpeaks(
  nv_segs,
  nv_mz,
  nv_clean,
  baseline_subtract = FALSE
)
nv_dec_bg <- .deconvolve_subpeaks(
  nv_segs,
  nv_mz,
  nv_bg,
  baseline_subtract = TRUE
)
expect_equal(
  vapply(nv_dec_bg, `[[`, numeric(1), "apex") - 400,
  vapply(nv_dec_clean, `[[`, numeric(1), "apex"),
  tolerance = 5
)
expect_equal(
  vapply(nv_dec_bg, `[[`, numeric(1), "area"),
  vapply(nv_dec_clean, `[[`, numeric(1), "area"),
  tolerance = 0.5
)

## 11h. Fallback on extended segment uses original segs[[k]] strictly
fb_ext_mz <- c(100.000, 100.002, 100.004, 100.006, 100.008)
fb_ext_int <- c(100, 1000, 100, 5, 200)
fb_ext_dec <- .deconvolve_subpeaks(
  list(1:3, 4:5),
  fb_ext_mz,
  fb_ext_int,
  exponent = 2
)
expect_true(fb_ext_dec[[1L]]$valid)
expect_false(fb_ext_dec[[2L]]$valid)
expect_equal(
  fb_ext_dec[[2L]]$mz,
  .weighted_centroid(fb_ext_mz[4:5], fb_ext_int[4:5], 2, FALSE, base::mean),
  tolerance = 1e-6
)

## 11i. Cross-mode min_datapoints parity under deconvolve = TRUE
gated_sum <- function(x) {
  if (sum(x > 0, na.rm = TRUE) >= 5L) sum(x) else 0
}
attr(gated_sum, "centroidr_base_fun") <- base::sum
attr(gated_sum, "centroidr_min_datapoints") <- 5L
pm_res <- combine_1(
  mz_dbl,
  int_dbl,
  intensity_fun = gated_sum,
  centroid_method = "weighted",
  intensity_method = "func",
  deconvolve = TRUE
)
pm_apex <- combine_1(
  mz_dbl,
  int_dbl,
  intensity_fun = gated_sum,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = TRUE
)
expect_equal(nrow(pm_res), 2L)
expect_equal(pm_res[, "intensity"] > 0, pm_apex[, "intensity"] > 0)

## 11j. Un-deconvolved split multiplet subtracts outer baseline once
ub_mz <- seq(200.000, 200.008, by = 0.001)
ub_clean <- c(0, 50, 100, 50, 20, 50, 100, 50, 0)
ub_floor <- 400
ub_bg <- ub_clean + ub_floor
ub_trap_clean <- .peaks_combine(
  cbind(mz = ub_mz, intensity = ub_clean),
  tolerance = 0.02,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  intensity_method = "trapezoid",
  deconvolve = FALSE,
  valley_ratio = 0.25,
  valley_hws = 1L,
  baseline_subtract = FALSE
)
ub_trap_bg <- .peaks_combine(
  cbind(mz = ub_mz, intensity = ub_bg),
  tolerance = 0.02,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  intensity_method = "trapezoid",
  deconvolve = FALSE,
  valley_ratio = 0.25,
  valley_hws = 1L,
  baseline_subtract = TRUE
)
expect_equal(nrow(ub_trap_bg), 2L)
expect_equal(
  as.numeric(ub_trap_bg[, "intensity"]),
  as.numeric(ub_trap_clean[, "intensity"]),
  tolerance = 1e-12
)
expect_equal(
  sum(ub_trap_bg[, "intensity"]),
  .trapezoid_area(ub_mz, ub_bg, baseline_subtract = TRUE),
  tolerance = 1e-12
)

## Split + unsplit mix with gaussian_apex restores grp_base on split peaks only
ub_mix_mz <- c(ub_mz, 300.000, 300.001, 300.002)
ub_mix_int <- c(ub_bg, 20, 120, 20)
ub_apex_bg <- .peaks_combine(
  cbind(mz = ub_mix_mz, intensity = ub_mix_int),
  tolerance = 0.02,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = FALSE,
  valley_ratio = 0.25,
  valley_hws = 1L,
  baseline_subtract = TRUE
)
ub_apex_clean <- .peaks_combine(
  cbind(mz = ub_mz, intensity = ub_clean),
  tolerance = 0.02,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = FALSE,
  valley_ratio = 0.25,
  valley_hws = 1L,
  baseline_subtract = FALSE
)
expect_equal(nrow(ub_apex_bg), 3L)
expect_equal(
  as.numeric(ub_apex_bg[1:2, "intensity"]) - ub_floor,
  as.numeric(ub_apex_clean[, "intensity"]),
  tolerance = 1e-8
)
expect_equal(as.numeric(ub_apex_bg[3L, "intensity"]), 120, tolerance = 1e-6)

## Un-deconvolved split with intensity_method = "func" stays on raw scale
ub_func_bg <- .peaks_combine(
  cbind(mz = ub_mz, intensity = ub_bg),
  tolerance = 0.02,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  intensity_method = "func",
  deconvolve = FALSE,
  valley_ratio = 0.25,
  valley_hws = 1L,
  baseline_subtract = TRUE
)
expect_equal(as.numeric(ub_func_bg[, "intensity"]), c(500, 500))

## Deconvolved split with baseline_subtract = TRUE and intensity_method = "func"
## restores parent grp_base to stay on raw scale (matching gaussian_apex/unsplit)
dec_func_bg <- .peaks_combine(
  cbind(mz = nv_mz, intensity = nv_bg),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "func",
  deconvolve = TRUE,
  valley_ratio = 0.3,
  valley_hws = 1L,
  baseline_subtract = TRUE
)
dec_func_clean <- .peaks_combine(
  cbind(mz = nv_mz, intensity = nv_clean),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "func",
  deconvolve = TRUE,
  valley_ratio = 0.3,
  valley_hws = 1L,
  baseline_subtract = FALSE
)
expect_equal(
  as.numeric(dec_func_bg[, "intensity"]) - 400,
  as.numeric(dec_func_clean[, "intensity"]),
  tolerance = 5
)
expect_equal(
  dec_withbg[[1L]]$grp_base,
  min(int_dbl[c(1L, length(int_dbl))]) + 500
)
expect_equal(single_dec[[1L]]$grp_base, 0)

## 11k. Default hot-path with dp_gate and negative intensities, non-func
## singleton fast path, and column-wise metadata aggregation
gated_max <- function(x) {
  if (sum(x > 0, na.rm = TRUE) >= 2L) max(x) else 0
}
attr(gated_max, "centroidr_base_fun") <- base::max
attr(gated_max, "centroidr_min_datapoints") <- 2L
hot_neg <- .peaks_combine(
  cbind(
    mz = c(100, 100.001, 200, 200.001, 300, 300.001),
    intensity = c(-5, -2, 0, 10, 10, 50)
  ),
  tolerance = 0.01,
  ppm = 0,
  intensityFun = gated_max,
  spectrumMsLevel = 1L
)
expect_equal(as.numeric(hot_neg[, "intensity"]), c(0, 0, 50))

sg_apex_pos <- .peaks_combine(
  cbind(mz = c(100, 200), intensity = c(10, 20)),
  tolerance = 0.001,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  intensity_method = "gaussian_apex"
)
expect_equal(as.numeric(sg_apex_pos[, "intensity"]), c(10, 20))

meta_df_pc <- data.frame(
  mz = c(100, 100.001, 200, 200.001),
  intensity = c(10, 50, 20, 60),
  charge = c(1L, 1L, 2L, 3L),
  adduct = factor(c("H+", "H+", "Na+", "K+")),
  stringsAsFactors = FALSE
)
meta_pc_res <- .peaks_combine(
  meta_df_pc,
  tolerance = 0.01,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L
)
expect_equal(meta_pc_res$charge, c(1L, NA_integer_))
expect_true(is.factor(meta_pc_res$adduct))
expect_equal(as.character(meta_pc_res$adduct), c("H+", NA_character_))

## 11l. Un-deconvolved split baseline gates out sub-peak with raw int_raw
ub_gated_sum <- function(x) {
  if (sum(x > 0, na.rm = TRUE) >= 6L) max(x) else 0
}
attr(ub_gated_sum, "centroidr_base_fun") <- base::max
attr(ub_gated_sum, "centroidr_min_datapoints") <- 6L
ub_gated_res <- .peaks_combine(
  cbind(mz = c(ub_mz, 200.009, 200.010), intensity = c(ub_bg, 400, 400)),
  tolerance = 0.02,
  ppm = 0,
  intensityFun = ub_gated_sum,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = FALSE,
  valley_ratio = 0.25,
  valley_hws = 1L,
  baseline_subtract = TRUE
)
expect_equal(nrow(ub_gated_res), 2L)
expect_equal(as.numeric(ub_gated_res[1L, "intensity"]), 0)
expect_true(ub_gated_res[2L, "intensity"] > 0)

## 11m. Non-concave / degenerate .solve_log_quadratic() edge cases
.solve_log_quadratic <- getFromNamespace(".solve_log_quadratic", "CentroidR")
expect_null(.solve_log_quadratic(c(100, 100, 100), c(10, 100, 10), 100, 100))

## Equal valleys do not bound each other: the ripple between two major peaks
## is scored against both of them and the group splits once, not at all three
## maxima.
expect_identical(
  .split_peak_group(1:7, c(0, 100, 4, 10, 4, 100, 0), 0.2, hws = 1L),
  list(1:3, 3:7)
)

## Weights are normalized before the exponent, so large intensities do not
## overflow into the unweighted fallback.
expect_equal(
  .weighted_centroid(c(1, 2, 3), c(1, 2, 4) * 1e150, 3, FALSE, base::mean),
  .weighted_centroid(c(1, 2, 3), c(1, 2, 4), 3, FALSE, base::mean)
)

## Without a valid fit and without baseline subtraction, the fallback m/z and
## area use the intensities as given.
rising <- .fit_gaussian_peak(
  c(1, 2, 3, 4),
  c(10, 12, 30, 40),
  baseline_subtract = FALSE
)
expect_false(rising$valid)
expect_equal(
  rising$mz,
  sum(1:4 * c(10, 12, 30, 40)^3) / sum(c(10, 12, 30, 40)^3)
)
expect_equal(rising$area, 11 + 21 + 35)

## Two points are enough for an area.
expect_equal(.trapezoid_area(c(1, 3), c(2, 4)), 6)
