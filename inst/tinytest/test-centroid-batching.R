## Tests for .process_spectra_batches: the batching loop that splits a large
## Spectra object into chunks, centroides each chunk separately, and joins the
## exported chunks back together.
##
## The public batch_size argument defaults to 4096, which is far too large to
## exercise the chunk boundaries in a test, so these tests call the internal
## function directly with a small batch size. Every chunk boundary is then a real
## boundary, which is where an off-by-one in the chunk index would show up as a
## duplicated or dropped spectrum.

library(tinytest)

## Shared test helpers and logger reset; see helper-logging.R.
source(
  if (file.exists("helper-logging.R")) {
    "helper-logging.R"
  } else {
    "inst/tinytest/helper-logging.R"
  }
)

make_spectra <- function(n) {
  make_test_spectra(
    rep(1L, n),
    lapply(seq_len(n), function(i) c(100 * i, 100 * i + 0.0005)),
    lapply(seq_len(n), function(i) c(10, 50))
  )
}

run_batches <- function(spectra, batch_size, tag) {
  outd <- tempfile(paste0("batch_", tag, "_"))
  dir.create(outd)
  outf <- file.path(outd, "centroided.mzML")
  ## Read the result inside the helper: the temporary directory is removed on
  ## exit, so it must not still be needed once this function returns.
  on.exit(unlink(outd, recursive = TRUE), add = TRUE)
  expect_true(
    run_process_spectra_batches(
      spectra = spectra,
      outf = outf,
      outd = outd,
      batch_size = batch_size
    ),
    info = "batched processing should succeed"
  )
  expect_true(file.exists(outf))
  ## Force the peak data now: MsBackendMzR reads lazily, so anything not
  ## materialised here would fail once the temporary directory is removed.
  centroidr_reset_logging()
  out <- Spectra::Spectra(outf, backend = Spectra::MsBackendMzR())
  peaks <- Spectra::peaksData(out)
  list(
    rtime = Spectra::rtime(out),
    msLevel = Spectra::msLevel(out),
    centroided = Spectra::spectraData(out)$centroided,
    peaks = peaks
  )
}

## Every spectrum survives the batching, exactly once

## 5 spectra with batch_size 2 gives chunk boundaries after spectra 2 and 4,
## with a final short chunk holding spectrum 5.
n <- 5
res <- run_batches(make_spectra(n), batch_size = 2L, tag = "b2")
sp <- res$peaks

expect_equal(length(sp), n)
expect_equal(res$rtime, as.numeric(seq_len(n)))
expect_equal(res$msLevel, rep(1L, n))

## Each spectrum's two 0.0005 Da apart points are centroided into one peak at
## the expected apex intensity, so no spectrum was processed twice (which would
## show as a duplicate) or skipped.
for (i in seq_len(n)) {
  pk <- sp[[i]]
  expect_equal(nrow(pk), 1L, info = paste("spectrum", i, "should be one peak"))
  expect_true(abs(pk[1, "mz"] - (100 * i + 0.0005)) < 1e-5)
  expect_equal(as.numeric(pk[1, "intensity"]), 50)
}

## A batch size larger than the input still processes everything.
single <- run_batches(
  make_spectra(3),
  batch_size = .Machine$integer.max,
  tag = "big"
)
expect_equal(length(single$peaks), 3L)
expect_equal(single$rtime, c(1, 2, 3))

## A batch size of 1 puts a boundary between every pair of spectra.
ones <- run_batches(make_spectra(4), batch_size = 1L, tag = "b1")
expect_equal(length(ones$peaks), 4L)
expect_equal(ones$rtime, c(1, 2, 3, 4))
for (i in 1:4) {
  expect_equal(nrow(ones$peaks[[i]]), 1L)
}

## A batch size that divides the input exactly has no ragged final chunk.
exact <- run_batches(make_spectra(4), batch_size = 2L, tag = "exact")
expect_equal(length(exact$peaks), 4L)
expect_equal(exact$rtime, c(1, 2, 3, 4))

## The result does not depend on how the input was chunked.
for (i in seq_len(3)) {
  expect_equal(
    as.numeric(exact$peaks[[i]][, "mz"]),
    as.numeric(ones$peaks[[i]][, "mz"])
  )
}

## The whole file is the same however it was chunked. Precursor references cross
## chunk boundaries here, and scan numbers differ from spectrum positions.
linked_ms <- c(1L, 2L, 2L, 1L, 2L, 2L)
linked_file <- function(batch_size) {
  run <- centroid_temp_spectra(
    make_test_spectra(
      linked_ms,
      rep(list(c(100, 100.001, 100.002)), 6L),
      rep(list(c(10, 50, 10)), 6L),
      acquisitionNum = 101:106,
      spectrumId = paste0(
        "controllerType=0 controllerNumber=1 scan=",
        101:106
      ),
      precScanNum = c(NA, 101L, 101L, NA, 104L, 104L),
      precursorMz = ifelse(linked_ms == 2L, 100.001, NA)
    ),
    min_datapoints_ms1 = 1L,
    batch_size = batch_size,
    tag = "linked_"
  )
  on.exit(unlink(run$dir, recursive = TRUE))
  readLines(run$outfile)
}
linked <- linked_file(4096L)
expect_identical(
  sub(".*scan=([0-9]+).*", "\\1", grepv("<precursor ", linked)),
  c("101", "101", "104", "104")
)
expect_identical(linked_file(2L), linked)

## Bookkeeping around the temporary chunk directory

## Processed spectra are flagged as centroided so downstream consumers can tell.
expect_true(all(res$centroided))

## The per-chunk temporary directory is isolated (never clobbers outd/tmp) and
## direct calls to .process_spectra_batches() restore the logger on exit.
outd <- tempfile("batch_clean_")
dir.create(outd)
user_tmp <- file.path(outd, "tmp")
dir.create(user_tmp)
user_sentinel <- file.path(user_tmp, "keep.txt")
writeLines("user data", user_sentinel)
centroidr_reset_logging()
invisible(run_process_spectra_batches(
  spectra = make_spectra(3),
  outf = file.path(outd, "out.mzML"),
  outd = outd,
  batch_size = 2L
))
.log_trace <- getFromNamespace(".log_trace", "CentroidR")
expect_equal(
  length(capture.output(.log_trace("should be suppressed"))),
  0L,
  info = "direct call should restore logger threshold on exit"
)
expect_true(file.exists(file.path(outd, "out.mzML")))
expect_true(file.exists(user_sentinel))
expect_equal(length(list.files(outd, pattern = "^tmp_")), 0L)
unlink(outd, recursive = TRUE)

## MS levels are kept apart across chunk boundaries

## Interleaved MS1/MS2 input, chunked so the boundaries fall between different
## MS levels. Both levels must be centroided and none lost.
mixed <- make_test_spectra(
  c(2L, 1L, 2L, 1L, 1L, 2L),
  list(
    c(500, 500.0005),
    c(100, 100.0005),
    c(600, 600.0005),
    c(200, 200.0005),
    c(300, 300.0005),
    c(700, 700.0005)
  ),
  list(
    c(40, 400),
    c(10, 50),
    c(60, 600),
    c(20, 200),
    c(30, 300),
    c(70, 700)
  ),
  rtime = c(1, 1.5, 2, 3, 3.5, 4)
)
mixres <- run_batches(mixed, batch_size = 2L, tag = "mix")

expect_equal(length(mixres$peaks), 6L)
expect_equal(sum(mixres$msLevel == 1L), 3L)
expect_equal(sum(mixres$msLevel == 2L), 3L)
expect_equal(sort(mixres$rtime), c(1, 1.5, 2, 3, 3.5, 4))

## Each spectrum keeps its own peaks: match on rtime rather than index.
peaks_at <- function(s, rt) {
  s$peaks[[which(s$rtime == rt)]]
}
expect_true(abs(peaks_at(mixres, 1)[1, "mz"] - 500.0005) < 1e-5)
expect_true(abs(peaks_at(mixres, 1.5)[1, "mz"] - 100.0005) < 1e-5)
expect_true(abs(peaks_at(mixres, 2)[1, "mz"] - 600.0005) < 1e-5)
expect_true(abs(peaks_at(mixres, 3)[1, "mz"] - 200.0005) < 1e-5)
expect_true(abs(peaks_at(mixres, 3.5)[1, "mz"] - 300.0005) < 1e-5)
expect_true(abs(peaks_at(mixres, 4)[1, "mz"] - 700.0005) < 1e-5)

## An input with no spectra is refused with a readable reason
## There is nothing to batch, and seq(1L, 0L, by = ...) would fail with an
## unrelated "wrong sign in 'by' argument"; the message is asserted.

empty_outd <- tempfile("batch_empty_")
dir.create(empty_outd)
empty_in <- make_test_spectra(integer(0), list(), list())
expect_error(
  run_process_spectra_batches(
    spectra = empty_in,
    outf = file.path(empty_outd, "out.mzML"),
    outd = empty_outd,
    batch_size = 2L
  ),
  pattern = "no spectra"
)
unlink(empty_outd, recursive = TRUE)

## A failed atomic rename of the exported file is reported as an error

rename_outd <- tempfile("batch_rename_")
dir.create(rename_outd)
blocked_outf <- file.path(rename_outd, "blocked.mzML")
dir.create(blocked_outf)
expect_error(
  run_process_spectra_batches(
    spectra = make_spectra(1),
    outf = blocked_outf,
    outd = rename_outd,
    batch_size = 2L
  ),
  pattern = "Failed to move exported file"
)
centroidr_reset_logging()
unlink(rename_outd, recursive = TRUE)

## Custom non-max/non-sum int_fun_ms1 exercises the make_int_fun() closure gate
## in .process_spectra_batches() (both passing and failing min_datapoints).
med_outd <- tempfile("batch_med_")
dir.create(med_outd)
med_sp <- make_test_spectra(
  1L,
  list(c(100, 100.0005, 100.001, 200, 200.0005)),
  list(c(10, 50, 20, 30, 80))
)
med_outf <- file.path(med_outd, "med.mzML")
expect_true(
  run_process_spectra_batches(
    spectra = med_sp,
    outf = med_outf,
    outd = med_outd,
    batch_size = 2L,
    min_datapoints_ms1 = 3L,
    int_fun_ms1 = stats::median
  )
)
centroidr_reset_logging()
med_peaks <- Spectra::peaksData(
  Spectra::Spectra(med_outf, backend = Spectra::MsBackendMzR())
)[[1L]]
expect_equal(nrow(med_peaks), 1L)
expect_equal(as.numeric(med_peaks[1L, "intensity"]), 20)
unlink(med_outd, recursive = TRUE)

## The exported file records peak picking (MS:1000035) as a processing step,
## for a single batch and for concatenated batches, but not when every
## spectrum was passed through: already centroided, or MS3.
prov_sp <- function(centroided, ms_level = 1L) {
  make_test_spectra(
    rep(ms_level, 3L),
    rep(list(c(100, 100.001, 100.002)), 3L),
    rep(list(c(10, 50, 10)), 3L),
    centroided = rep(centroided, 3L)
  )
}
records_picking <- function(centroided, batch_size, ...) {
  run <- centroid_temp_spectra(
    prov_sp(centroided, ...),
    min_datapoints_ms1 = 1L,
    batch_size = batch_size,
    tag = "prov_"
  )
  on.exit(unlink(run$dir, recursive = TRUE))
  any(grepl(
    'accession="MS:1000035" name="peak picking"',
    readLines(run$outfile),
    fixed = TRUE
  ))
}
expect_true(records_picking(FALSE, batch_size = 4096L))
expect_true(records_picking(FALSE, batch_size = 2L))
expect_false(records_picking(TRUE, batch_size = 4096L))
expect_false(records_picking(FALSE, batch_size = 4096L, ms_level = 3L))
