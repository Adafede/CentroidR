## Independent analytical ground-truth and differential oracle tests for
## CentroidR peak math:
## 1. Analytical multi-component Gaussian mixtures (1-, 2-, and 3-peak)
## 2. Exact closed-form trapezoidal integrals
## 3. Direct differential parity against stats::lm()
## 4. Direct differential parity against MsCoreUtils::group()

library(tinytest)

source(
  if (file.exists("helper-logging.R")) {
    "helper-logging.R"
  } else {
    "inst/tinytest/helper-logging.R"
  }
)

.fit_gaussian_peak <- getFromNamespace(".fit_gaussian_peak", "CentroidR")
.trapezoid_area <- getFromNamespace(".trapezoid_area", "CentroidR")
.peaks_combine <- getFromNamespace(".peaks_combine", "CentroidR")
.group_mz_domain <- getFromNamespace(".group_mz_domain", "CentroidR")

## 1. Analytical multi-component Gaussian mixtures

## 1a. Single Gaussian on asymmetric grid with constant baseline B > 0
mu1 <- 312.456789
sig1 <- 0.0038
amp1 <- 25000
base1 <- 120
mz1 <- mu1 + (-8:9 + 0.29) * 0.0021
int1 <- amp1 * exp(-0.5 * ((mz1 - mu1) / sig1)^2) + base1

fit_b <- .fit_gaussian_peak(mz1, int1, baseline_subtract = TRUE)
expect_true(fit_b$valid)
expect_equal(fit_b$mz, mu1, tolerance = 1e-4)
expect_true(abs(fit_b$amp - amp1) / amp1 < 1e-3)
expect_true(abs(fit_b$apex - (amp1 + base1)) / (amp1 + base1) < 1e-3)
expect_true(
  abs(fit_b$area - fit_b$amp * fit_b$sigma * sqrt(2 * pi)) / fit_b$area < 1e-12
)

## 1b. Pure (B = 0) 2-component doublet and 3-component triplet with known
## exact parameters (mu_k, sigma_k, A_k)
mu_d <- c(500.000, 500.0155)
sig_d <- c(0.0036, 0.0036)
amp_d <- c(18000, 4500)
mz_d <- seq(499.985, 500.030, by = 0.0017)
int_d <- amp_d[1L] *
  exp(-0.5 * ((mz_d - mu_d[1L]) / sig_d[1L])^2) +
  amp_d[2L] * exp(-0.5 * ((mz_d - mu_d[2L]) / sig_d[2L])^2)

res_d_hard <- .peaks_combine(
  cbind(mz = mz_d, intensity = int_d),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = FALSE,
  valley_ratio = 0.5,
  valley_hws = 1L
)
res_d_dec <- .peaks_combine(
  cbind(mz = mz_d, intensity = int_d),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = TRUE,
  valley_ratio = 0.5,
  valley_hws = 1L
)
res_d_area <- .peaks_combine(
  cbind(mz = mz_d, intensity = int_d),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_area",
  deconvolve = TRUE,
  valley_ratio = 0.5,
  valley_hws = 1L
)

expect_equal(nrow(res_d_dec), 2L)
expect_true(
  abs(res_d_dec[2L, "mz"] - mu_d[2L]) < abs(res_d_hard[2L, "mz"] - mu_d[2L])
)
expect_true(abs(res_d_dec[1L, "mz"] - mu_d[1L]) < 1e-4)
expect_true(abs(res_d_dec[2L, "mz"] - mu_d[2L]) < 2e-4)
expect_true(abs(res_d_dec[1L, "intensity"] - amp_d[1L]) / amp_d[1L] < 0.01)
expect_true(abs(res_d_dec[2L, "intensity"] - amp_d[2L]) / amp_d[2L] < 0.02)
true_area_d <- amp_d * sig_d * sqrt(2 * pi)
expect_true(
  all(abs(res_d_area[, "intensity"] - true_area_d) / true_area_d < 0.03)
)

## 1c. 3-component overlapping triplet
mu_t <- c(650.000, 650.015, 650.032)
sig_t <- c(0.0034, 0.0034, 0.0036)
amp_t <- c(12000, 8000, 15000)
mz_t <- seq(649.986, 650.046, by = 0.0016)
int_t <- amp_t[1L] *
  exp(-0.5 * ((mz_t - mu_t[1L]) / sig_t[1L])^2) +
  amp_t[2L] * exp(-0.5 * ((mz_t - mu_t[2L]) / sig_t[2L])^2) +
  amp_t[3L] * exp(-0.5 * ((mz_t - mu_t[3L]) / sig_t[3L])^2)

res_t_hard <- .peaks_combine(
  cbind(mz = mz_t, intensity = int_t),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = FALSE,
  valley_ratio = 0.6,
  valley_hws = 1L
)
res_t_dec <- .peaks_combine(
  cbind(mz = mz_t, intensity = int_t),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = TRUE,
  valley_ratio = 0.6,
  valley_hws = 1L
)
expect_equal(nrow(res_t_dec), 3L)
expect_true(all(abs(res_t_dec[, "mz"] - mu_t) < 3e-4))
expect_true(all(abs(res_t_dec[, "intensity"] - amp_t) / amp_t < 0.05))
expect_true(
  max(abs(res_t_dec[, "mz"] - mu_t)) < max(abs(res_t_hard[, "mz"] - mu_t))
)

## 2. Exact closed-form trapezoidal integrals

## 2a. Non-uniform linear ramp f(m) = 2.5 * (m - 100) + 10 over [100, 100.017]
mz_lin <- 100 + c(0, 0.002, 0.0055, 0.009, 0.017)
f_lin <- function(m) 2.5 * (m - 100) + 10
exact_lin <- (f_lin(100) + f_lin(100.017)) * 0.017 / 2
expect_equal(
  .trapezoid_area(mz_lin, f_lin(mz_lin)),
  exact_lin,
  tolerance = 1e-12
)

## 2b. Piecewise-linear asymmetric triangular tent on non-uniform grid
mz_tent <- c(200.000, 200.003, 200.008, 200.011, 200.018)
int_tent <- c(0, 300, 800, 500, 0)
exact_tent <- 0.5 *
  300 *
  0.003 +
  0.5 * (300 + 800) * 0.005 +
  0.5 * (800 + 500) * 0.003 +
  0.5 * 500 * 0.007
expect_equal(.trapezoid_area(mz_tent, int_tent), exact_tent, tolerance = 1e-12)

## 2c. Baseline-subtracted trapezoid on lifted tent (+50 floor)
expect_equal(
  .trapezoid_area(mz_tent, int_tent + 50, baseline_subtract = TRUE),
  exact_tent,
  tolerance = 1e-12
)

## 3. Direct differential oracle vs stats::lm() across 50 randomized profiles

set.seed(20261203L)
for (k in seq_len(50L)) {
  mu_k <- runif(1L, 80, 1200)
  sig_k <- runif(1L, 0.0015, 0.015)
  amp_k <- exp(runif(1L, log(100), log(1e6)))
  step_k <- sig_k * runif(1L, 0.25, 0.75)
  phase_k <- runif(1L, -0.45, 0.45)
  n_left <- sample(2:5, 1L)
  n_right <- sample(2:5, 1L)
  mz_k <- mu_k + (seq(-n_left, n_right) + phase_k) * step_k
  int_k <- amp_k *
    exp(-0.5 * ((mz_k - mu_k) / sig_k)^2) *
    rnorm(length(mz_k), mean = 1, sd = 0.03)
  int_k <- pmax(1e-3, int_k)

  fit_k <- .fit_gaussian_peak(mz_k, int_k)

  apex_i <- which.max(int_k)
  core <- which(int_k >= 0.05 * int_k[apex_i] & int_k > 0)
  if (length(core) < 3L) {
    core <- seq.int(max(1L, apex_i - 1L), min(length(mz_k), apex_i + 1L))
  }
  m_c <- mz_k[core]
  i_c <- int_k[core]
  x_c <- m_c - mz_k[apex_i]
  lm_k <- stats::lm(log(i_c) ~ x_c + I(x_c^2), weights = i_c^2)
  b <- unname(stats::coef(lm_k))
  lm_vertex <- if (length(b) == 3L && all(is.finite(b)) && b[3L] < 0) {
    mz_k[apex_i] - b[2L] / (2 * b[3L])
  } else {
    NA_real_
  }
  lm_valid <- is.finite(lm_vertex) &&
    lm_vertex >= min(m_c) &&
    lm_vertex <= max(m_c)
  expect_identical(fit_k$valid, lm_valid)
  if (lm_valid) {
    lm_mz <- mz_k[apex_i] - b[2L] / (2 * b[3L])
    lm_sig <- sqrt(-1 / (2 * b[3L]))
    lm_amp <- exp(b[1L] - b[2L]^2 / (4 * b[3L]))
    lm_area <- lm_amp * lm_sig * sqrt(2 * pi)
    obs_area <- .trapezoid_area(mz_k, int_k)
    if (lm_area > 1.25 * obs_area) {
      lm_area <- obs_area
    }
    expect_equal(fit_k$mz, lm_mz, tolerance = 1e-10)
    expect_equal(fit_k$sigma, lm_sig, tolerance = 1e-10)
    expect_equal(fit_k$amp, lm_amp, tolerance = 1e-10)
    expect_equal(fit_k$area, lm_area, tolerance = 1e-10)
  }
}

## 4. Direct differential oracle vs MsCoreUtils::group() across 200 spectra

set.seed(20261204L)
for (k in seq_len(200L)) {
  n_pts <- sample(1:120, 1L)
  mz_s <- runif(1L, 40, 1500) + cumsum(runif(n_pts, 0, 0.01))
  if (k %% 3L == 0L && n_pts > 1L) {
    mz_s <- mz_s[sample.int(n_pts)]
  }
  tol_k <- runif(1L, 0, 0.01)
  ppm_k <- runif(1L, 0, 30)

  expect_identical(
    as.integer(.group_mz_domain(
      mz_s,
      tolerance = tol_k,
      ppm = ppm_k,
      domain_scaling = "linear"
    )),
    as.integer(MsCoreUtils::group(mz_s, tolerance = tol_k, ppm = ppm_k))
  )

  sq_s <- sqrt(mz_s)
  expect_identical(
    as.integer(.group_mz_domain(
      mz_s,
      tolerance = tol_k,
      ppm = ppm_k,
      timeDomain = TRUE,
      domain_scaling = "legacy"
    )),
    as.integer(MsCoreUtils::group(
      sq_s,
      tolerance = tol_k / min(sq_s),
      ppm = ppm_k
    ))
  )
}

## 1c. Tail subtraction is iterated to convergence: an equal doublet 2.5 sigma
## apart is recovered symmetrically, with exact amplitudes and areas.
mu_c <- c(300, 300.01)
mz_c <- seq(299.98, 300.03, by = 0.001)
int_c <- 1000 *
  (exp(-0.5 * ((mz_c - mu_c[1L]) / 0.004)^2) +
    exp(-0.5 * ((mz_c - mu_c[2L]) / 0.004)^2))
res_c <- .peaks_combine(
  cbind(mz = mz_c, intensity = int_c),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_area",
  deconvolve = TRUE,
  valley_ratio = 0.95,
  domain_scaling = "linear"
)
expect_equal(as.numeric(res_c[, "mz"]), mu_c, tolerance = 1e-9)
expect_equal(
  as.numeric(res_c[, "intensity"]),
  rep(1000 * 0.004 * sqrt(2 * pi), 2L),
  tolerance = 1e-4
)

## 1d. Deconvolved trapezoid areas integrate each sub-peak's tail-subtracted
## profile over the whole multiplet, not only its own segment.
res_c_trap <- .peaks_combine(
  cbind(mz = mz_c, intensity = int_c),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  intensity_method = "trapezoid",
  deconvolve = TRUE,
  valley_ratio = 0.95,
  domain_scaling = "linear"
)
expect_equal(
  as.numeric(res_c_trap[, "intensity"]),
  rep(1000 * 0.004 * sqrt(2 * pi), 2L),
  tolerance = 1e-3
)

## 2b. A single point spans no m/z width: its area is zero in both area modes,
## never its height, whether it stands alone or next to a multi-point peak.
expect_identical(.trapezoid_area(100, 50), 0)
for (area_method in c("trapezoid", "gaussian_area")) {
  expect_true(all(
    .peaks_combine(
      cbind(mz = c(100, 200, 300), intensity = c(50, 80, 20)),
      tolerance = 0.01,
      ppm = 0,
      intensityFun = base::max,
      spectrumMsLevel = 1L,
      intensity_method = area_method
    )[, "intensity"] ==
      0
  ))
  one_and_group <- .peaks_combine(
    cbind(mz = c(100, 200, 200.001, 200.002), intensity = c(5000, 10, 40, 10)),
    tolerance = 0.01,
    ppm = 0,
    intensityFun = base::max,
    spectrumMsLevel = 1L,
    intensity_method = area_method
  )
  expect_identical(as.numeric(one_and_group[1L, "intensity"]), 0)
  expect_true(one_and_group[2L, "intensity"] > 0)
}

## 1e. A sub-peak without a valid fit has no tail to subtract, so its segment
## is left out of its neighbor's deconvolved trapezoid area.
mz_e <- 400 + 0:14 * 0.001
int_e <- c(1000 * exp(-0.5 * ((mz_e[1:11] - 400.005) / 0.0015)^2), 0, 0, 300, 0)
res_e <- .peaks_combine(
  cbind(mz = mz_e, intensity = int_e),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  intensity_method = "trapezoid",
  deconvolve = TRUE,
  valley_hws = 1L,
  domain_scaling = "linear"
)
expect_equal(
  as.numeric(res_e[, "intensity"]),
  c(.trapezoid_area(mz_e[1:12], int_e[1:12]), 0.3),
  tolerance = 1e-5
)

## 1f. "gaussian_area" always subtracts the tails of split groups: a Gaussian
## fitted to a segment that still holds its neighbor's tail overestimates.
area_run <- centroid_temp_spectra(
  make_test_spectra(1L, list(mz_c), list(int_c)),
  min_datapoints_ms1 = 1L,
  mz_tol_da_ms1 = 0.05,
  intensity_method = "gaussian_area",
  valley_ratio = 0.95,
  domain_scaling = "linear",
  tag = "area_dec_"
)
expect_equal(
  Spectra::intensity(Spectra::Spectra(area_run$outfile))[[1L]],
  rep(1000 * 0.004 * sqrt(2 * pi), 2L),
  tolerance = 1e-4
)
unlink(area_run$dir, recursive = TRUE)

## 1g. Two peaks that are not split are one group: its area is that of both, not
## that of the single wide Gaussian fitted to them (1.9 times too large).
mz_u <- seq(499.98, 500.04, by = 0.002)
int_u <- 1000 *
  (exp(-0.5 * ((mz_u - 500) / 0.004)^2) +
    exp(-0.5 * ((mz_u - 500.016) / 0.004)^2))
area_u <- function(mz, int) {
  .peaks_combine(
    cbind(mz = mz, intensity = int),
    tolerance = 0.05,
    ppm = 0,
    intensityFun = base::max,
    spectrumMsLevel = 1L,
    intensity_method = "gaussian_area",
    deconvolve = TRUE
  )[, "intensity"]
}
expect_equal(
  unname(area_u(mz_u, int_u)),
  2 * 1000 * 0.004 * sqrt(2 * pi),
  tolerance = 1e-3
)

## 1h. Nor does flat noise get the area of a peak much wider than its points.
noise <- c(20, 22, 21, 22, 20)
expect_equal(
  unname(area_u(500 + 0:4 * 0.002, noise)),
  .trapezoid_area(500 + 0:4 * 0.002, noise)
)

## 2c. Trapezoidal areas are conserved when a valley has two tied minima.
mz_v <- 100 + 0:9 * 0.001
int_v <- c(5, 50, 100, 50, 10, 10, 50, 100, 50, 5)
for (base in c(FALSE, TRUE)) {
  for (dec in c(FALSE, TRUE)) {
    tied <- .peaks_combine(
      cbind(mz = mz_v, intensity = int_v),
      tolerance = 0.01,
      ppm = 0,
      intensityFun = base::max,
      spectrumMsLevel = 1L,
      intensity_method = "trapezoid",
      baseline_subtract = base,
      deconvolve = dec
    )[, "intensity"]
    expect_equal(length(tied), 2L)
    expect_equal(tied[[1L]], tied[[2L]])
    if (!dec) {
      expect_equal(
        sum(tied),
        .trapezoid_area(mz_v, int_v, baseline_subtract = base)
      )
    }
  }
}

## Neither two-point peak defines a Gaussian. The strip joining the minima
## contributes once to the total, even when tail subtraction was requested.
for (method in c("gaussian_area", "trapezoid")) {
  fallback <- .peaks_combine(
    cbind(mz = 100 + 0:3 * 0.001, intensity = c(100, 10, 10, 100)),
    tolerance = 0.01,
    ppm = 0,
    intensityFun = base::max,
    spectrumMsLevel = 1L,
    intensity_method = method,
    deconvolve = TRUE,
    valley_hws = 1L
  )
  expect_equal(unname(fallback[, "intensity"]), c(0.06, 0.06))

  ## A valid fit elsewhere in the group cannot reclaim the shared strip.
  mixed <- .peaks_combine(
    cbind(
      mz = 100 + 0:8 * 0.001,
      intensity = c(100, 10, 10, 100, 0, 1, 100, 1, 0)
    ),
    tolerance = 0.01,
    ppm = 0,
    intensityFun = base::max,
    spectrumMsLevel = 1L,
    intensity_method = method,
    deconvolve = TRUE,
    valley_hws = 1L
  )[, "intensity"]
  expect_equal(unname(mixed[1:2]), c(0.06, 0.11))
  if (method == "trapezoid") {
    expect_equal(sum(mixed), 0.272)
  }
}
