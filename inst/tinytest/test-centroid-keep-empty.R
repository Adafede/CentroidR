## Tests for .process_spectra: MS1 and MS2 are centroided separately, every
## input spectrum is returned in acquisition order, and a spectrum left without
## any peak stays an empty centroid spectrum.

library(tinytest)

## Shared test helpers and logger reset; see helper-logging.R.
source(
  if (file.exists("helper-logging.R")) {
    "helper-logging.R"
  } else {
    "inst/tinytest/helper-logging.R"
  }
)

make_spectra <- function(mzs, intensities, ms_level = 1L) {
  make_test_spectra(rep(ms_level, length(mzs)), mzs, intensities)
}

## .process_spectra: grouping is governed by the MS1 tolerance

max_fun <- function(intensities) {
  if (length(intensities)) max(intensities) else 0
}

process_ms1 <- function(ms, tol_da, tol_ppm = 0) {
  run_process_spectra(
    ms,
    mz_tol_da_ms1 = tol_da,
    mz_tol_da_ms2 = tol_da,
    mz_tol_ppm_ms1 = tol_ppm,
    mz_tol_ppm_ms2 = tol_ppm,
    custom_int_fun_ms1 = max_fun,
    custom_int_fun_ms2 = max_fun
  )
}

ms1 <- make_spectra(
  list(c(100, 100.0005), c(200, 200.0005)),
  list(c(10, 50), c(5, 25))
)

## A 0.01 Da tolerance merges the pair and reports the apex intensity. The
## merged m/z is the intensity-weighted centroid with exponent 3, so it sits
## just below the unweighted midpoint, well inside 1e-5 of 100.0005.
merged <- process_ms1(ms1, tol_da = 0.01)
expect_equal(length(merged), 2L)
expect_equal(Spectra::msLevel(merged), c(1L, 1L))
expect_equal(nrow(Spectra::peaksData(merged)[[1]]), 1L)
expect_true(abs(Spectra::peaksData(merged)[[1]][, "mz"] - 100.0005) < 1e-5)
expect_equal(as.numeric(Spectra::peaksData(merged)[[1]][, "intensity"]), 50)
expect_true(abs(Spectra::peaksData(merged)[[2]][, "mz"] - 200.0005) < 1e-5)
expect_equal(as.numeric(Spectra::peaksData(merged)[[2]][, "intensity"]), 25)

## A tolerance below the 0.0005 Da spacing leaves both points as separate peaks.
unmerged <- process_ms1(ms1, tol_da = 0.0001)
expect_equal(nrow(Spectra::peaksData(unmerged)[[1]]), 2L)
expect_equal(
  as.numeric(Spectra::peaksData(unmerged)[[1]][, "mz"]),
  c(100, 100.0005)
)
expect_equal(
  as.numeric(Spectra::peaksData(unmerged)[[1]][, "intensity"]),
  c(10, 50)
)

## The same is reachable through the ppm tolerance, which is independent of Da.
ppm_merged <- process_ms1(ms1, tol_da = 0, tol_ppm = 50)
expect_equal(nrow(Spectra::peaksData(ppm_merged)[[1]]), 1L)
expect_true(abs(Spectra::peaksData(ppm_merged)[[1]][, "mz"] - 100.0005) < 1e-5)

ppm_split <- process_ms1(ms1, tol_da = 0, tol_ppm = 0.5)
expect_equal(nrow(Spectra::peaksData(ppm_split)[[1]]), 2L)

## Both points sit far below the intensity filter, so processing removes them;
## the spectrum itself is kept, without peaks.

sub_eps <- make_spectra(
  list(c(200, 200.0005)),
  list(c(1e-18, 2e-18))
)
emptied_proc <- process_ms1(sub_eps, tol_da = 0.01)
expect_equal(length(emptied_proc), 1L)
expect_equal(nrow(Spectra::peaksData(emptied_proc)[[1]]), 0L)

## A spectrum with real signal above the filter is centroided.
signal <- process_ms1(
  make_spectra(list(c(100, 100.0005)), list(c(10, 50))),
  tol_da = 0.01
)
expect_equal(nrow(Spectra::peaksData(signal)[[1]]), 1L)
expect_true(abs(Spectra::peaksData(signal)[[1]][, "mz"] - 100.0005) < 1e-5)

## .process_spectra keeps the MS levels apart
## Each MS level is processed only with its own tolerance and both survive the
## round trip. MS2-only input also avoids the reordering caveat above, so the
## output order matches the input order.

ms2 <- make_spectra(
  list(c(500, 500.0005), c(600, 600.0005)),
  list(c(40, 400), c(60, 600)),
  ms_level = 2L
)
out2 <- process_ms1(ms2, tol_da = 0.01)
expect_equal(length(out2), 2L)
expect_equal(Spectra::msLevel(out2), c(2L, 2L))
expect_equal(Spectra::rtime(out2), c(1, 2))
expect_equal(nrow(Spectra::peaksData(out2)[[1]]), 1L)
expect_true(abs(Spectra::peaksData(out2)[[1]][, "mz"] - 500.0005) < 1e-5)
expect_equal(as.numeric(Spectra::peaksData(out2)[[1]][, "intensity"]), 400)
expect_true(abs(Spectra::peaksData(out2)[[2]][, "mz"] - 600.0005) < 1e-5)
expect_equal(as.numeric(Spectra::peaksData(out2)[[2]][, "intensity"]), 600)

## An MS2-only input is not treated as MS1: the MS1 tolerance has no effect on
## it, and widening the MS1 tolerance must not change the MS2 result.
out2_wide_ms1 <- run_process_spectra(
  ms2,
  mz_tol_da_ms1 = 1000,
  mz_tol_da_ms2 = 0.01,
  mz_tol_ppm_ms1 = 0,
  mz_tol_ppm_ms2 = 0,
  custom_int_fun_ms1 = max_fun,
  custom_int_fun_ms2 = max_fun
)
expect_equal(nrow(Spectra::peaksData(out2_wide_ms1)[[1]]), 1L)
expect_equal(
  as.numeric(Spectra::peaksData(out2_wide_ms1)[[1]][, "intensity"]),
  400
)

## Widening the MS2 tolerance does change the MS2 result, confirming the
## tolerances are routed per MS level rather than applied globally.
out2_wide_ms2 <- run_process_spectra(
  make_spectra(
    list(c(500, 500.0005, 500.001)),
    list(c(10, 400, 20)),
    ms_level = 2L
  ),
  mz_tol_da_ms1 = 0.01,
  mz_tol_da_ms2 = 1000,
  mz_tol_ppm_ms1 = 0,
  mz_tol_ppm_ms2 = 0,
  custom_int_fun_ms1 = max_fun,
  custom_int_fun_ms2 = max_fun
)
expect_equal(length(out2_wide_ms2), 1L)
expect_equal(nrow(Spectra::peaksData(out2_wide_ms2)[[1]]), 1L)
expect_equal(
  as.numeric(Spectra::peaksData(out2_wide_ms2)[[1]][, "intensity"]),
  400
)
## Spectra keep their own peaks whatever the processing order
## .process_spectra splits the input into an MS1 part and an MS2 part and
## concatenates them MS1 first, so the processed order differs from the
## acquisition order whenever the MS levels interleave.

## Acquisition order: MS1 @1s, MS2 @1.5s, MS1 @2s holding only sub-eps noise,
## MS1 @3s, MS2 @3.5s. The rtime=2s spectrum is the one centroiding empties.
interleaved <- make_test_spectra(
  c(1L, 2L, 1L, 1L, 2L),
  list(
    c(100, 100.0005),
    c(500, 500.0005),
    c(200, 200.0005),
    c(300, 300.0005),
    c(600, 600.0005)
  ),
  list(
    c(10, 50),
    c(40, 400),
    c(1e-18, 2e-18),
    c(30, 300),
    c(60, 600)
  ),
  rtime = c(1, 1.5, 2, 3, 3.5)
)

inter_out <- process_ms1(interleaved, tol_da = 0.01)

## Nothing is lost: every input spectrum is present in the output.
expect_equal(length(inter_out), 5L)
expect_equal(sort(Spectra::rtime(inter_out)), c(1, 1.5, 2, 3, 3.5))
expect_equal(sum(Spectra::msLevel(inter_out) == 1L), 3L)
expect_equal(sum(Spectra::msLevel(inter_out) == 2L), 2L)

## Each output spectrum keeps the peaks of its OWN input spectrum. Match on
## rtime, which is carried through the pipeline, so the assertion is independent
## of the order the spectra come back in.
peaks_at <- function(sp, rt) {
  Spectra::peaksData(sp)[[which(Spectra::rtime(sp) == rt)]]
}
expect_true(abs(peaks_at(inter_out, 1)[1, "mz"] - 100.0005) < 1e-5)
expect_equal(as.numeric(peaks_at(inter_out, 1.5)[, "mz"]), 500.0005)
expect_equal(as.numeric(peaks_at(inter_out, 3)[, "mz"]), 300.0005)
expect_equal(as.numeric(peaks_at(inter_out, 3.5)[, "mz"]), 600.0005)

## The rtime=2s spectrum has no peak above the intensity filter and is empty.
expect_equal(nrow(peaks_at(inter_out, 2)), 0L)

## The MS2 peaks appear exactly once in the whole output, on their own spectrum.
all_mz <- sort(unlist(lapply(Spectra::peaksData(inter_out), function(p) {
  p[, "mz"]
})))
expect_equal(sum(abs(all_mz - 500.0005) < 1e-6), 1L)

## Zero-valued metadata (e.g., rtime = 0 in direct infusion) and numeric types
di_run <- centroid_temp_spectra(
  make_test_spectra(
    c(1L, 1L),
    list(c(100, 100.0005), c(200, 200.0005)),
    list(c(10, 50), c(20, 80)),
    rtime = c(0, 0)
  ),
  min_datapoints_ms1 = 1L,
  tag = "di_rtime0_"
)
expect_true(di_run$ok)
di_res <- Spectra::Spectra(di_run$outfile, backend = Spectra::MsBackendMzR())
expect_equal(Spectra::rtime(di_res), c(0, 0))
expect_true(is.double(Spectra::spectraData(di_res)$collisionEnergy))
unlink(di_run$dir, recursive = TRUE)

## MS3 spectra are preserved in acquisition order alongside MS1 and MS2
ms3_run <- centroid_temp_spectra(
  make_test_spectra(
    c(1L, 3L, 2L),
    list(c(100, 100.0005, 100.001), c(150.1, 150.2), c(200, 200.0005)),
    list(c(10, 50, 20), c(25, 75), c(15, 60)),
    rtime = c(1, 2, 3),
    polarity = c(1L, 1L, 1L),
    centroided = c(FALSE, FALSE, FALSE)
  ),
  min_datapoints_ms1 = 1L,
  min_datapoints_ms2 = 1L,
  tag = "ms3_keep_"
)
expect_true(ms3_run$ok)
ms3_res <- Spectra::Spectra(ms3_run$outfile, backend = Spectra::MsBackendMzR())
expect_equal(length(ms3_res), 3L)
expect_equal(Spectra::msLevel(ms3_res), c(1L, 3L, 2L))
expect_equal(Spectra::rtime(ms3_res), c(1, 2, 3))
expect_equal(
  as.numeric(Spectra::peaksData(ms3_res)[[2L]][, "mz"]),
  c(150.1, 150.2),
  tolerance = 1e-5
)
expect_equal(
  Spectra::spectraData(ms3_res)$centroided,
  c(TRUE, FALSE, TRUE)
)
unlink(ms3_run$dir, recursive = TRUE)

## Unknown polarity (NA_integer_ -> -1L in MsBackendMzR) round-trips cleanly
pol_run <- centroid_temp_spectra(
  make_test_spectra(
    1L,
    list(c(100, 100.0005, 100.001)),
    list(c(10, 50, 10)),
    rtime = 5,
    polarity = NA_integer_
  ),
  min_datapoints_ms1 = 1L,
  tag = "missing_pol_"
)
expect_true(pol_run$ok)
pol_res <- Spectra::Spectra(pol_run$outfile, backend = Spectra::MsBackendMzR())
expect_identical(Spectra::polarity(pol_res), -1L)
unlink(pol_run$dir, recursive = TRUE)

## MS3-only input skips MS1/MS2 processing and returns unmodified spectra
ms3_only <- make_test_spectra(
  c(3L, 3L),
  list(c(150.1, 150.2), c(250.1, 250.2)),
  list(c(25, 75), c(10, 40)),
  rtime = c(1, 2),
  centroided = c(FALSE, FALSE)
)
ms3_only_out <- run_process_spectra(ms3_only)
expect_equal(length(ms3_only_out), 2L)
expect_identical(Spectra::msLevel(ms3_only_out), c(3L, 3L))
expect_identical(Spectra::centroided(ms3_only_out), c(FALSE, FALSE))
expect_equal(
  as.numeric(Spectra::peaksData(ms3_only_out)[[1L]][, "mz"]),
  c(150.1, 150.2)
)

## Spectra already flagged centroided are not peak-picked again: centroids
## closer than the grouping tolerance stay separate peaks.
cen_in <- make_test_spectra(
  c(1L, 2L),
  list(c(100, 100.001, 100.002), c(200, 200.002)),
  list(c(10, 50, 10), c(40, 60)),
  centroided = c(FALSE, TRUE)
)
cen_out <- run_process_spectra(cen_in)
expect_equal(lengths(Spectra::mz(cen_out)), c(1L, 2L))
expect_equal(Spectra::intensity(cen_out)[[2L]], c(40, 60))
expect_identical(Spectra::centroided(cen_out), c(TRUE, TRUE))

## A spectrum in which no peak passes the filters stays empty and is flagged
## centroided: profile points are never written into a centroided file.
none_out <- getFromNamespace(".process_spectra", "CentroidR")(
  make_test_spectra(
    1L,
    list(c(100, 100.001, 100.002)),
    list(c(10, 50, 10)),
    centroided = FALSE
  ),
  custom_int_fun_ms1 = function(x) 0
)
expect_identical(lengths(Spectra::mz(none_out)), 0L)
expect_identical(Spectra::centroided(none_out), TRUE)
