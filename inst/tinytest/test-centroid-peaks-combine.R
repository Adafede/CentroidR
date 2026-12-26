## Tests for .peaks_combine: the m/z grouping, tolerance and metadata logic that
## turns raw profile peak lists into centroided peaks.
##
## These assert on concrete expected peak counts, m/z values and intensities so
## that a change in the tolerance arithmetic (Da vs ppm, time-domain conversion)
## or in the metadata passthrough is detected.

library(tinytest)

## Shared test helpers and logger reset; see helper-logging.R.
source(
  if (file.exists("helper-logging.R")) {
    "helper-logging.R"
  } else {
    "inst/tinytest/helper-logging.R"
  }
)

.peaks_combine <- getFromNamespace(".peaks_combine", "CentroidR")

pk <- function(mz, intensity) cbind(mz = mz, intensity = intensity)

combine <- function(x, ...) {
  args <- list(
    x,
    intensityFun = base::max,
    mzFun = base::mean,
    weighted = FALSE,
    spectrumMsLevel = 1L,
    msLevel = 1L,
    timeDomain = FALSE,
    domain_scaling = "legacy"
  )
  do.call(.peaks_combine, utils::modifyList(args, list(...)))
}

## Da tolerance: points closer together than `tolerance` merge into one peak

## 0.0005 Da apart, tolerance 0.0025 -> single peak
one_peak <- combine(
  pk(c(100, 100.0005, 100.001), c(1, 10, 1)),
  tolerance = 0.0025,
  ppm = 0
)
expect_equal(nrow(one_peak), 1L)
expect_equal(as.numeric(one_peak[1, "mz"]), 100.0005)
expect_equal(one_peak[1, "intensity"], 10)

## 0.01 Da apart, same tolerance -> stays two peaks
two_peaks <- combine(pk(c(100, 100.01), c(1, 10)), tolerance = 0.0025, ppm = 0)
expect_equal(nrow(two_peaks), 2L)
expect_equal(as.numeric(two_peaks[, "mz"]), c(100, 100.01))
expect_equal(as.numeric(two_peaks[, "intensity"]), c(1, 10))

## Tolerance exactly on the edge: 0.0025 Da span merges (inclusive upper bound)
edge <- combine(pk(c(100, 100.0025), c(1, 10)), tolerance = 0.0025, ppm = 0)
expect_equal(nrow(edge), 1L)
expect_equal(as.numeric(edge[1, "mz"]), 100.00125)
expect_equal(edge[1, "intensity"], 10)

## Just beyond the edge: 0.0026 Da span must NOT merge
just_beyond <- combine(
  pk(c(100, 100.0026), c(1, 10)),
  tolerance = 0.0025,
  ppm = 0
)
expect_equal(nrow(just_beyond), 2L)

## ppm tolerance is independent of the Da tolerance

## 0.0005 Da = 5 ppm at m/z 100 -> merges under 20 ppm
ppm_merge <- combine(
  pk(c(100, 100.0005, 100.001), c(1, 10, 1)),
  tolerance = 0,
  ppm = 20
)
expect_equal(nrow(ppm_merge), 1L)
expect_equal(as.numeric(ppm_merge[1, "mz"]), 100.0005)
expect_equal(ppm_merge[1, "intensity"], 10)

## 0.01 Da = 100 ppm at m/z 100 -> stays split under 20 ppm
ppm_split <- combine(pk(c(100, 100.01), c(1, 10)), tolerance = 0, ppm = 20)
expect_equal(nrow(ppm_split), 2L)

## The same absolute 0.01 Da gap is 100 ppm at m/z 100 but only 50 ppm at m/z 200,
## so a ppm-only tolerance separates the low-mass pair but merges the high one.
ppm_low <- combine(pk(c(100, 100.01), c(1, 10)), tolerance = 0, ppm = 60)
expect_equal(nrow(ppm_low), 2L)
ppm_high <- combine(pk(c(200, 200.01), c(1, 10)), tolerance = 0, ppm = 60)
expect_equal(nrow(ppm_high), 1L)
expect_equal(ppm_high[1, "mz"], 200.005)
expect_equal(ppm_high[1, "intensity"], 10)

## Time domain: Da tolerance is converted through sqrt(m/z) space
## With timeDomain = TRUE the grouping happens on sqrt(mz) and the Da
## tolerance is divided by the smallest sqrt(mz) in the spectrum. At m/z 100
## that base is exactly 10, so tolerance 0.005 Da becomes 5e-04 in sqrt space,
## i.e. a very tight window that does NOT merge points 0.02 Da apart.
sq <- pk(c(100, 100.02, 100.04, 100.06), c(1, 10, 1, 1))

td_tight <- combine(sq, tolerance = 0.005, ppm = 0, timeDomain = TRUE)
expect_equal(nrow(td_tight), 4L)
expect_equal(as.numeric(td_tight[, "mz"]), c(100, 100.02, 100.04, 100.06))
expect_equal(as.numeric(td_tight[, "intensity"]), c(1, 10, 1, 1))

## The merge boundary confirms the conversion. Points are 0.02 Da apart and
## mz_base is sqrt(100) == 10, so the effective window in sqrt space is
## tolerance / 10; with sqrt(100.02) - sqrt(100) ~ 0.001, merging starts at
## tolerance >= 0.01 Da.
td_wide <- combine(sq, tolerance = 0.01, ppm = 0, timeDomain = TRUE)
expect_equal(nrow(td_wide), 1L)
expect_equal(as.numeric(td_wide[1, "mz"]), mean(c(100, 100.02, 100.04, 100.06)))
expect_equal(td_wide[1, "intensity"], 10)

## In the linear domain the same data needs the full 0.02 Da, so the time-domain
## window is genuinely narrower by the factor mz_base == 10.
td_vs_linear <- combine(sq, tolerance = 0.01, ppm = 0, timeDomain = FALSE)
expect_equal(nrow(td_vs_linear), 4L)
expect_equal(nrow(td_vs_linear), nrow(td_tight))

## A tolerance that is enough in the linear domain merges there but not in the
## time domain, isolating the / mz_base conversion itself.
lin_only <- combine(sq, tolerance = 0.02, ppm = 0, timeDomain = FALSE)
expect_equal(nrow(lin_only), 1L)
expect_equal(nrow(lin_only), nrow(td_wide))
expect_true(nrow(td_tight) > nrow(lin_only))

## Spectra of a non-requested MS level are passed through untouched

## msLevel = 1 was requested but this spectrum is MS2: no grouping at all.
ms_skipped <- combine(
  pk(c(100, 100.001, 200, 200.001), c(1, 10, 5, 20)),
  tolerance = 0.05,
  ppm = 0,
  spectrumMsLevel = 2L,
  msLevel = 1L
)
expect_equal(nrow(ms_skipped), 4L)
expect_equal(as.numeric(ms_skipped[, "mz"]), c(100, 100.001, 200, 200.001))
expect_equal(as.numeric(ms_skipped[, "intensity"]), c(1, 10, 5, 20))

## Same data with a matching MS level does group.
ms_processed <- combine(
  pk(c(100, 100.001, 200, 200.001), c(1, 10, 5, 20)),
  tolerance = 0.05,
  ppm = 0,
  spectrumMsLevel = 1L,
  msLevel = 1L
)
expect_equal(nrow(ms_processed), 2L)
expect_equal(as.numeric(ms_processed[, "mz"]), c(100.0005, 200.0005))
expect_equal(as.numeric(ms_processed[, "intensity"]), c(10, 20))

## An empty peak list is returned as-is.
empty_out <- combine(pk(numeric(0), numeric(0)), tolerance = 0.0025, ppm = 0)
expect_equal(nrow(empty_out), 0L)
expect_equal(colnames(empty_out), c("mz", "intensity"))

## Peak lists whose m/z values are all distinct are returned unchanged

no_dups <- combine(
  pk(c(100, 200, 300), c(1, 10, 100)),
  tolerance = 0.0025,
  ppm = 0
)
expect_equal(nrow(no_dups), 3L)
expect_equal(as.numeric(no_dups[, "mz"]), c(100, 200, 300))
expect_equal(as.numeric(no_dups[, "intensity"]), c(1, 10, 100))
expect_equal(colnames(no_dups), c("mz", "intensity"))

## The no-duplicate case short-circuits before the grouping machinery runs, so
## the input object is returned verbatim. Its row names are therefore whatever
## the caller's peak matrix carried (NULL for a bare cbind), not the "1","2",...
## labels that the grouping path would attach.
expect_null(rownames(no_dups))

## Once any m/z values do collide, the grouping path runs and the result does
## carry positional row names.
with_dups <- combine(
  pk(c(100, 100.0005, 200), c(1, 10, 100)),
  tolerance = 0.0025,
  ppm = 0
)
expect_equal(nrow(with_dups), 2L)
expect_equal(rownames(with_dups), c("1", "2"))

## Even when no m/z values collide, a gating intensityFun (e.g. min_datapoints
## > 1) and non-"func" intensity_method / custom mzFun are honored.
gated_singletons <- combine(
  pk(c(100, 200, 300), c(1, 10, 100)),
  tolerance = 0.0025,
  ppm = 0,
  intensityFun = function(v) if (length(v) >= 2L) max(v) else 0
)
expect_equal(as.numeric(gated_singletons[, "intensity"]), c(0, 0, 0))

clamped_singletons <- combine(
  pk(c(100, 200), c(-5, 10)),
  tolerance = 0.0025,
  ppm = 0,
  intensityFun = function(v) max(v),
  intensity_method = "gaussian_apex"
)
expect_equal(as.numeric(clamped_singletons[, "intensity"]), c(0, 10))
expect_equal(
  as.numeric(combine(
    pk(c(100, 200), c(-5, 10)),
    tolerance = 0.0025,
    ppm = 0,
    intensity_method = "gaussian_apex"
  )[, "intensity"]),
  c(0, 10)
)

## Additional peak columns are carried through and aggregated

x_meta <- data.frame(
  mz = c(100, 100.001, 200, 200.001),
  intensity = c(1, 10, 5, 20),
  charge = c(1L, 1L, 2L, 2L)
)
meta_out <- combine(x_meta, tolerance = 0.05, ppm = 0)
expect_equal(nrow(meta_out), 2L)
expect_equal(colnames(meta_out), c("mz", "intensity", "charge"))
expect_equal(as.numeric(meta_out[, "mz"]), c(100.0005, 200.0005))
expect_equal(as.numeric(meta_out[, "intensity"]), c(10, 20))
## charge is constant within each group, so it survives unchanged.
expect_equal(meta_out[, "charge"], c(1L, 2L))

## A column that is NOT constant within a group becomes NA for that group.
x_meta2 <- data.frame(
  mz = c(100, 100.001, 200, 200.001),
  intensity = c(1, 10, 5, 20),
  charge = c(1L, 2L, 2L, 3L)
)
meta_out2 <- combine(x_meta2, tolerance = 0.05, ppm = 0)
expect_equal(nrow(meta_out2), 2L)
expect_equal(as.numeric(meta_out2[, "mz"]), c(100.0005, 200.0005))
expect_true(all(is.na(meta_out2[, "charge"])))

## Several metadata columns are handled independently.
x_meta3 <- data.frame(
  mz = c(100, 100.001, 200, 200.001),
  intensity = c(1, 10, 5, 20),
  charge = c(1L, 1L, 2L, 2L),
  adduct = c("H+", "H+", "K+", "K+")
)
meta_out3 <- combine(x_meta3, tolerance = 0.05, ppm = 0)
expect_equal(colnames(meta_out3), c("mz", "intensity", "charge", "adduct"))
expect_equal(meta_out3[, "charge"], c(1L, 2L))
expect_equal(meta_out3[, "adduct"], c("H+", "K+"))

## With metadata present, m/z and intensity keep their canonical names and
## order, i.e. the metadata block is appended rather than merged into them.
expect_equal(colnames(meta_out3)[1:2], c("mz", "intensity"))

## Intensity aggregation and m/z aggregation functions

## Default intensityFun = max keeps the apex intensity.
int_max <- combine(pk(c(100, 100.001), c(3, 10)), tolerance = 0.05, ppm = 0)
expect_equal(int_max[1, "intensity"], 10)

## intensityFun = mean averages the group intensities instead.
int_mean <- combine(
  pk(c(100, 100.001), c(3, 10)),
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::mean
)
expect_equal(int_mean[1, "intensity"], 6.5)

## weighted = FALSE with mzFun = median differs from the default mean.
mz_median <- combine(
  pk(c(100, 100.001, 100.002), c(1, 10, 20)),
  tolerance = 0.05,
  ppm = 0,
  mzFun = stats::median
)
expect_equal(nrow(mz_median), 1L)
expect_equal(mz_median[1, "mz"], 100.001)

## Intensity weighting shifts the centroid m/z toward the dominant point

w1 <- combine(
  pk(c(100, 110), c(10, 1)),
  tolerance = 15,
  ppm = 0,
  weighted = TRUE,
  intensity_exponent = 1
)
w7 <- combine(
  pk(c(100, 110), c(10, 1)),
  tolerance = 15,
  ppm = 0,
  weighted = TRUE,
  intensity_exponent = 7
)
expect_equal(nrow(w1), 1L)
expect_equal(nrow(w7), 1L)
expect_equal(w1[1, "intensity"], 10)
expect_equal(w7[1, "intensity"], 10)

## exponent 1 weights by intensity: weighted.mean(c(100,110), c(10,1))
expect_equal(w1[1, "mz"], stats::weighted.mean(c(100, 110), c(10, 1)))
## exponent 7 weights by intensity^7, pulling the centroid much closer to 100.
expect_equal(w7[1, "mz"], stats::weighted.mean(c(100, 110), c(10, 1)^7))
expect_true(w7[1, "mz"] < w1[1, "mz"])
expect_true(w1[1, "mz"] > 100)
expect_true(w7[1, "mz"] < 100.001)

## Vectorized .eval_intensity_gate() matches closure-based gating across sum/max
.eval_intensity_gate <- getFromNamespace(".eval_intensity_gate", "CentroidR")
mk_gated <- function(base_fn, dp) {
  fn <- function(intensities) {
    if (sum(intensities > 0, na.rm = TRUE) >= dp) base_fn(intensities) else 0
  }
  attr(fn, "centroidr_base_fun") <- base_fn
  attr(fn, "centroidr_min_datapoints") <- as.integer(dp)
  fn
}
expect_equal(.eval_intensity_gate(list(), numeric(0), base::max), numeric(0))
expect_equal(.eval_intensity_gate(list(1:3), c(1, 2, 3), mk_gated(max, 3L)), 3)
g_test <- list(1L, 2:3, 4:7)
i_test <- c(15, 0, 20, 1, 2, 3, 4)
expect_equal(.eval_intensity_gate(g_test, i_test, base::sum), c(15, 20, 10))
expect_equal(.eval_intensity_gate(g_test, i_test, base::max), c(15, 20, 4))
expect_equal(
  .eval_intensity_gate(g_test, i_test, mk_gated(base::sum, 2L)),
  c(0, 0, 10)
)
expect_equal(
  .eval_intensity_gate(g_test, i_test, mk_gated(base::max, 1L)),
  c(15, 20, 4)
)
expect_equal(
  .eval_intensity_gate(g_test, i_test, mk_gated(base::max, 2L)),
  c(0, 0, 4)
)
expect_equal(
  .eval_intensity_gate(g_test, i_test, mk_gated(base::max, 10L)),
  c(0, 0, 0)
)
expect_equal(
  .eval_intensity_gate(
    list(1:3, 4:6),
    c(0, 10, 0, 0, 0, 5),
    mk_gated(base::max, 2L)
  ),
  c(0, 0)
)

## Singleton fast-path with min_dp == 1L clamps non-positive intensities to 0
## and custom non-identity mzFun transforms singleton m/z values.
singleton_nonpos <- combine(
  pk(c(100, 200, 300), c(-5, 0, 10)),
  tolerance = 0.0025,
  ppm = 0,
  intensityFun = mk_gated(base::max, 1L)
)
expect_equal(as.numeric(singleton_nonpos[, "intensity"]), c(0, 0, 10))

singleton_mzfun <- combine(
  pk(c(100, 200), c(10, 20)),
  tolerance = 0.0025,
  ppm = 0,
  weighted = FALSE,
  mzFun = function(m) m + 0.001
)
expect_equal(as.numeric(singleton_mzfun[, "mz"]), c(100.001, 200.001))

## Weighted singletons bypass custom mzFun when intensity_exponent == 0 or
## when all intensities are strictly positive.
singleton_w_pos <- combine(
  pk(c(100, 200), c(10, 20)),
  tolerance = 0.0025,
  ppm = 0,
  weighted = TRUE,
  intensity_exponent = 3,
  mzFun = function(m) m + 1
)
expect_equal(as.numeric(singleton_w_pos[, "mz"]), c(100, 200))

singleton_w_exp0 <- combine(
  pk(c(100, 200), c(0, 20)),
  tolerance = 0.0025,
  ppm = 0,
  weighted = TRUE,
  intensity_exponent = 0,
  mzFun = function(m) m + 1
)
expect_equal(as.numeric(singleton_w_exp0[, "mz"]), c(100, 200))

## Non-finite gate outputs (NA/Inf) clamp singleton intensity to 0.
singleton_na_gate <- combine(
  pk(c(100, 200), c(10, 20)),
  tolerance = 0.0025,
  ppm = 0,
  intensity_method = "trapezoid",
  intensityFun = function(v) NA_real_
)
expect_identical(as.numeric(singleton_na_gate[, "intensity"]), c(0, 0))

singleton_inf_gate <- combine(
  pk(c(100, 200), c(10, 20)),
  tolerance = 0.0025,
  ppm = 0,
  intensity_method = "trapezoid",
  intensityFun = function(v) Inf
)
expect_identical(as.numeric(singleton_inf_gate[, "intensity"]), c(0, 0))

## Weighted singletons with mixed zero/positive intensities apply custom mzFun
## only to zero-weight points, matching the multi-point centroid path.
singleton_w_mixed <- combine(
  pk(c(100, 200), c(0, 50)),
  tolerance = 0.0025,
  ppm = 0,
  weighted = TRUE,
  intensity_exponent = 3,
  mzFun = function(m) m + 1
)
expect_equal(as.numeric(singleton_w_mixed[, "mz"]), c(101, 200))

## Multiplying every intensity by a constant multiplies the reported
## intensities by it and changes nothing else, also for intensities below 1:
## two overlapping peaks on a baseline, for every estimator.
scale_mz <- 500 + seq(0, 21) * 0.002
scale_int <- 1e4 *
  exp(-0.5 * ((scale_mz - 500.012) / 0.004)^2) +
  4e3 * exp(-0.5 * ((scale_mz - 500.03) / 0.004)^2) +
  50
scale_run <- function(k, ...) {
  .peaks_combine(
    pk(scale_mz, k * scale_int),
    ppm = 0,
    tolerance = 0.05,
    intensityFun = mk_gated(base::max, 3L),
    weighted = TRUE,
    spectrumMsLevel = 1L,
    valley_ratio = 0.8,
    valley_hws = 1L,
    domain_scaling = "linear",
    ...
  )
}
for (im in c("func", "gaussian_apex", "gaussian_area", "trapezoid")) {
  for (dc in c(FALSE, TRUE)) {
    for (bs in c(FALSE, TRUE)) {
      for (cm in c("weighted", "gaussian")) {
        cfg <- list(
          centroid_method = cm,
          intensity_method = im,
          deconvolve = dc,
          baseline_subtract = bs
        )
        big <- do.call(scale_run, c(1, cfg))
        small <- do.call(scale_run, c(1e-6, cfg))
        info <- paste(im, dc, bs, cm)
        expect_equal(nrow(big), 2L, info = info)
        expect_equal(small[, "mz"], big[, "mz"], info = info)
        expect_equal(
          small[, "intensity"] * 1e6,
          big[, "intensity"],
          info = info
        )
      }
    }
  }
}

## With tail and baseline subtraction, heights are back on the raw scale: the
## peaks sit on grid points, so fitted apex and corrected maximum are the
## simulated amplitude plus the baseline.
for (im in c("gaussian_apex", "func")) {
  restored <- scale_run(
    1,
    centroid_method = "gaussian",
    intensity_method = im,
    deconvolve = TRUE,
    baseline_subtract = TRUE
  )
  expect_equal(
    unname(restored[, "intensity"]),
    c(1e4, 4e3) + 50,
    tolerance = 0.01,
    info = im
  )
}

## Without deconvolution the sub-peaks of a split group share its baseline and
## its valley point, so their trapezoid areas add up to the group's net area.
split_areas <- scale_run(
  1,
  intensity_method = "trapezoid",
  baseline_subtract = TRUE
)
expect_equal(nrow(split_areas), 2L)
expect_equal(
  sum(split_areas[, "intensity"]),
  sum(
    0.5 *
      (head(scale_int, -1L) +
        tail(scale_int, -1L) -
        2 * min(scale_int[c(1, 22)])) *
      diff(scale_mz)
  )
)

## min_datapoints is inclusive: a group of exactly that many points is kept.
## A group below it gets intensity 0, which the intensity filter removes.
three_pts <- pk(c(100, 100.001, 100.002), c(0.2, 0.5, 0.2))
dp_run <- function(x, dp, ...) {
  .peaks_combine(
    x,
    ppm = 0,
    tolerance = 0.005,
    intensityFun = mk_gated(base::max, dp),
    spectrumMsLevel = 1L,
    domain_scaling = "linear",
    ...
  )
}
expect_equal(unname(dp_run(three_pts, 3L)[, "intensity"]), 0.5)
expect_equal(unname(dp_run(three_pts, 4L)[, "intensity"]), 0)

## It also applies when every point is its own group.
apart <- pk(c(100, 200, 300), c(0.2, 0.5, 0.2))
expect_equal(unname(dp_run(apart, 1L)[, "intensity"]), c(0.2, 0.5, 0.2))
expect_equal(unname(dp_run(apart, 2L)[, "intensity"]), c(0, 0, 0))

## The shortest group that can hold two peaks is split.
expect_equal(
  unname(dp_run(pk(c(100, 100.001, 100.002), c(5, 0, 6)), 1L, valley_hws = 1L)[,
    "intensity"
  ]),
  c(5, 6)
)

## Peaks stay sorted by m/z when tail subtraction swaps two noisy sub-peaks,
## and each keeps its own intensity.
swapped <- .peaks_combine(
  cbind(
    mz = 500 + 1:11 * 0.002,
    intensity = c(7, 10, 18, 2, 18, 5, 6, 4, 16, 6, 7)
  ),
  tolerance = 0.0025,
  ppm = 5,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = TRUE,
  valley_ratio = 0.5,
  valley_hws = 1L
)
expect_false(is.unsorted(swapped[, "mz"]))
expect_equal(
  unname(swapped[, "intensity"]),
  c(9.687875, 10.562948, 14.447216),
  tolerance = 1e-6
)
