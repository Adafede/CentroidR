## Tests for setup_logger() and the log output of centroid_one_file().
##
## Centroiding writes a provenance log next to its output file. The log is the
## only record of which tolerances, weighting and aggregation functions were in
## effect for a given output file, so the entries that document the run must
## actually be emitted and must record the real parameter values.
##
## Two design notes:
##
## - Messages are asserted by substring, on the log file, which is what
##   centroid_one_file() actually produces.
## - setup_logger() installs a logger appender for the output directory, so the
##   logger is reset before each run. Otherwise a stale appender pointing at a
##   directory a previous test deleted would remain active across direct calls.

library(tinytest)

source(
  if (file.exists("helper-logging.R")) {
    "helper-logging.R"
  } else {
    "inst/tinytest/helper-logging.R"
  }
)

## TRUE if any captured line contains `needle`.
logged <- function(log, needle) {
  any(grepl(needle, log, fixed = TRUE))
}

## Read a log file, tolerating that it does not exist.
read_log <- function(dir, filename = "centroiding.log") {
  f <- file.path(dir, filename)
  if (!file.exists(f)) {
    return(character())
  }
  readLines(f, warn = FALSE)
}

setup_logger <- getFromNamespace("setup_logger", "CentroidR")
restore_logger <- getFromNamespace("restore_logger", "CentroidR")
.log_info <- getFromNamespace(".log_info", "CentroidR")
.log_success <- getFromNamespace(".log_success", "CentroidR")
.log_trace <- getFromNamespace(".log_trace", "CentroidR")
.centroidr_log <- getFromNamespace(".centroidr_log", "CentroidR")

## setup_logger writes to the requested directory and file name

log_dir <- tempfile("logdir_")
dir.create(log_dir)
setup_logger(dir = log_dir)
.log_info("marker after setup_logger")
setup_log <- read_log(log_dir)
centroidr_reset_logging()

## The default log file name is centroiding.log and it receives the message.
expect_true(file.exists(file.path(log_dir, "centroiding.log")))
expect_true(logged(setup_log, "marker after setup_logger"))

## setup_logger raises the threshold to TRACE, so TRACE level entries reach the
## log. Without that, the per-batch and per-step entries would be dropped.
trace_dir <- tempfile("logdir_trace_")
dir.create(trace_dir)
setup_logger(dir = trace_dir)
.log_info("marker at info level")
.log_trace("marker at trace level")
trace_log <- read_log(trace_dir)
centroidr_reset_logging()

expect_true(logged(trace_log, "marker at info level"))
expect_true(
  logged(trace_log, "marker at trace level"),
  info = "setup_logger should raise the threshold to TRACE"
)

## A custom file name is honoured and the default name is not used.
alt_dir <- tempfile("logdir2_")
dir.create(alt_dir)
setup_logger(dir = alt_dir, filename = "custom.log")
.log_info("marker in custom log")
alt_log <- read_log(alt_dir, "custom.log")
centroidr_reset_logging()
expect_true(file.exists(file.path(alt_dir, "custom.log")))
expect_false(file.exists(file.path(alt_dir, "centroiding.log")))
expect_true(logged(alt_log, "marker in custom log"))

## centroidr.log_file option redirects setup_logger() for isolated worker logs.
worker_dir <- tempfile("logdir_worker_")
dir.create(worker_dir)
worker_log_path <- file.path(worker_dir, "worker_000001.log")
old_log_opt <- options(centroidr.log_file = worker_log_path)
setup_logger(dir = alt_dir)
.log_info("marker in worker log")
options(old_log_opt)
centroidr_reset_logging()
expect_true(file.exists(worker_log_path))
expect_false(file.exists(file.path(alt_dir, "centroiding.log")))
expect_true(logged(
  readLines(worker_log_path, warn = FALSE),
  "marker in worker log"
))

unlink(c(log_dir, trace_dir, alt_dir, worker_dir), recursive = TRUE)

## A full run records the parameters it actually used

## Each run gets its own directory. setup_logger() installs an appending file
## appender, so runs sharing one directory would append to the same
## centroiding.log and each run would see the previous run's messages.
write_profile <- function(tag, dir = tempfile(paste0("logrun_", tag, "_"))) {
  if (!dir.exists(dir)) {
    dir.create(dir)
  }
  write_test_mzml(
    make_test_spectra(1L, list(c(100, 100.0005)), list(c(10, 50))),
    file.path(dir, paste0("profile_", tag, ".mzML"))
  )
}

run_and_read_log <- function(tag, ...) {
  ## Clear any appender left pointing at a directory a previous test removed.
  centroidr_reset_logging()
  infile <- write_profile(tag)
  outfile <- sub("profile_", "centroided_", infile, fixed = TRUE)
  value <- CentroidR::centroid_one_file(
    file = infile,
    pattern = "profile_",
    replacement = "centroided_",
    ...
  )
  log <- read_log(dirname(infile))
  centroidr_reset_logging()
  list(
    value = value,
    log = log,
    outfile = outfile,
    infile = infile,
    dir = dirname(infile)
  )
}

cleanup <- function(run) {
  unlink(run$dir, recursive = TRUE)
}

run <- run_and_read_log("logdefaults")

## The run succeeded and wrote a log file next to its output.
expect_equal(run$value, TRUE)
expect_true(
  file.exists(file.path(run$dir, "centroiding.log")),
  info = "a log file should be written"
)
expect_true(logged(run$log, "Processing mzML file"))

## The input file being processed is named.
expect_true(logged(run$log, basename(run$infile)))

## Every documented parameter is logged with its value. These are the values
## that make the log a usable provenance record, so a silent omission matters.
expect_true(logged(run$log, "min datapoints MS1 : 5"))
expect_true(logged(run$log, "min datapoints MS2 : 1"))
expect_true(logged(run$log, "m/z tolerance (Da, MS1) : 0.0025"))
expect_true(logged(run$log, "m/z tolerance (Da, MS2) : 0.0025"))
expect_true(logged(run$log, "m/z tolerance (ppm, MS1) : 5"))
expect_true(logged(run$log, "m/z tolerance (ppm, MS2) : 5"))
expect_true(logged(run$log, "m/z weighted : TRUE"))
expect_true(logged(run$log, "Time domain : TRUE"))
expect_true(logged(run$log, "Intensity exponent : 3"))
expect_true(logged(run$log, "Domain scaling : tof"))
expect_true(logged(run$log, "Batch size : 4096"))
expect_false(any(grepl("^WARN ", run$log)))

## The aggregation functions are recorded too.
expect_true(logged(run$log, "m/z function (MS1)"))
expect_true(logged(run$log, "m/z function (MS2)"))
expect_true(logged(run$log, "Intensity function (MS1)"))
expect_true(logged(run$log, "Intensity function (MS2)"))

## The log reflects non-default parameters

custom <- run_and_read_log(
  "logcustom",
  min_datapoints_ms1 = 7L,
  mz_tol_da_ms1 = 0.125,
  mz_tol_ppm_ms1 = 42,
  mz_weighted = FALSE,
  time_domain = FALSE,
  intensity_exponent = 5,
  batch_size = 256L
)
expect_equal(custom$value, TRUE)
expect_true(logged(custom$log, "min datapoints MS1 : 7"))
expect_true(logged(custom$log, "m/z tolerance (Da, MS1) : 0.125"))
expect_true(logged(custom$log, "m/z tolerance (ppm, MS1) : 42"))
expect_true(logged(custom$log, "m/z weighted : FALSE"))
expect_true(logged(custom$log, "Time domain : FALSE"))
expect_true(logged(custom$log, "Intensity exponent : 5"))
expect_true(logged(custom$log, "Batch size : 256"))

## The parameter block reflects this run rather than the defaults.
expect_false(logged(custom$log, "min datapoints MS1 : 5"))

## The run narrates its stages and its completion
## These are logged at TRACE, so their presence also shows the threshold is high
## enough for the whole run to be recorded.

expect_true(logged(run$log, "Processing batch 1 / 1"))
expect_false(logged(run$log, "Concatenating all processed batches"))
expect_true(logged(run$log, "Exporting: "))
expect_true(logged(run$log, "Exported: "))
expect_true(logged(run$log, "Making a few fixes inside mzML: "))
expect_true(logged(run$log, "Made fixes inside mzML: "))
expect_true(logged(run$log, "Successfully centroided: "))

cleanup(run)
cleanup(custom)

## Area intensity modes emit a WARN diagnostic when min_datapoints == 1L
warn_ms2 <- run_and_read_log(
  "warn_ms2",
  intensity_method = "gaussian_area"
)
expect_true(warn_ms2$value)
warn_ms2_lines <- warn_ms2$log[grepl("^WARN ", warn_ms2$log)]
expect_equal(length(warn_ms2_lines), 1L)
expect_true(grepl("gaussian_area", warn_ms2_lines, fixed = TRUE))
expect_true(grepl("(MS2)", warn_ms2_lines, fixed = TRUE))
cleanup(warn_ms2)

warn_both <- run_and_read_log(
  "warn_both",
  intensity_method = "trapezoid",
  min_datapoints_ms1 = 1L,
  min_datapoints_ms2 = 1L
)
expect_true(warn_both$value)
warn_both_lines <- warn_both$log[grepl("^WARN ", warn_both$log)]
expect_equal(length(warn_both_lines), 1L)
expect_true(grepl("trapezoid", warn_both_lines, fixed = TRUE))
expect_true(grepl("(MS1, MS2)", warn_both_lines, fixed = TRUE))
cleanup(warn_both)

nowarn_area <- run_and_read_log(
  "nowarn_area",
  intensity_method = "gaussian_area",
  min_datapoints_ms1 = 3L,
  min_datapoints_ms2 = 3L
)
expect_true(nowarn_area$value)
expect_false(any(grepl("^WARN ", nowarn_area$log)))
cleanup(nowarn_area)

## Multi-batch runs log "Concatenating all processed batches"
two_dir <- tempfile("logtwobatch_")
dir.create(two_dir)
two_sp <- make_test_spectra(
  c(1L, 1L),
  list(c(100, 100.0005), c(200, 200.0005)),
  list(c(10, 50), c(20, 60))
)
invisible(run_process_spectra_batches(
  spectra = two_sp,
  outf = file.path(two_dir, "centroided.mzML"),
  outd = two_dir,
  batch_size = 1L
))
expect_true(logged(read_log(two_dir), "Concatenating all processed batches"))
unlink(two_dir, recursive = TRUE)

## The two branches that return before an output directory exists
## These abort before setup_logger() can create a log file, so the messages are
## checked through a capturing appender instead.

capture_log <- function(expr) {
  sink <- new.env(parent = emptyenv())
  sink$lines <- character()
  .centroidr_log$appender <- function(lines) {
    sink$lines <- c(sink$lines, lines)
  }
  .centroidr_log$threshold <- 600L
  on.exit(centroidr_reset_logging(), add = TRUE)
  value <- force(expr)
  list(value = value, log = sink$lines)
}

## An existing output file is reported and skipped, without redoing the work

centroidr_reset_logging()
skip_dir <- tempfile("logskip_")
dir.create(skip_dir)
skip_infile <- write_profile("logskip", dir = skip_dir)
skip_outfile <- sub("profile_", "centroided_", skip_infile, fixed = TRUE)
## No top level on.exit() here: in tinytest's evaluation context it can fire
## before the assertions below run.
file.create(skip_outfile)

skip <- capture_log(CentroidR::centroid_one_file(
  file = skip_infile,
  pattern = "profile_",
  replacement = "centroided_"
))

expect_equal(skip$value, TRUE)
expect_true(logged(skip$log, "Skipping. Output file already exists"))
expect_false(logged(skip$log, "Successfully centroided"))

unlink(skip_dir, recursive = TRUE)
skip_dir2 <- tempfile("logmissing_")
dir.create(skip_dir2)

## A missing input file is reported and returns FALSE

centroidr_reset_logging()
missing <- capture_log(CentroidR::centroid_one_file(
  file = file.path(skip_dir2, "does_not_exist.mzML"),
  pattern = "profile_",
  replacement = "centroided_"
))

expect_equal(missing$value, FALSE)
expect_true(logged(missing$log, "Input file does not exist"))
expect_true(logged(missing$log, "does_not_exist.mzML"))
unlink(skip_dir2, recursive = TRUE)

## The logger does not outlive the run
## setup_logger() installs a process-wide appender. centroid_one_file() has to
## hand the logger back when it returns, otherwise a finished run keeps
## capturing messages that unrelated code logs afterwards, and keeps pointing at
## an output directory that may since be deleted.

vanish_dir <- tempfile("logvanish_")
dir.create(vanish_dir)
vanish_in <- write_profile("logvanish", dir = vanish_dir)
centroidr_reset_logging()
expect_equal(
  CentroidR::centroid_one_file(
    file = vanish_in,
    pattern = "profile_",
    replacement = "centroided_"
  ),
  TRUE
)
vanish_log <- read_log(vanish_dir)

## The run itself is still fully recorded.
expect_true(logged(vanish_log, "Processing mzML file"))
expect_true(logged(vanish_log, "Successfully centroided: "))

## A message logged after the run must not be appended to the run's log, which
## is what proves the appender was handed back, and TRACE messages must be
## suppressed again, proving the threshold returned to INFO.
after_info <- capture.output(.log_info("marker after the run"))
after_trace <- capture.output(.log_trace("trace after the run"))
expect_true(logged(after_info, "marker after the run"))
expect_equal(
  length(after_trace),
  0L,
  info = "restore_logger should reset the threshold back to INFO"
)
expect_false(
  logged(read_log(vanish_dir), "marker after the run"),
  info = "the run's appender should not outlive the run"
)

## And once the log's directory is gone, logging must degrade to the console
## with a single warning instead of failing. setup_logger() is called directly here: going through
## centroid_one_file() would hand the logger back at the end, so the file
## appender would never see the deleted directory.
gone_dir <- tempfile("loggone_")
dir.create(gone_dir)
setup_logger(dir = gone_dir)
unlink(gone_dir, recursive = TRUE)
expect_warning(
  first_out <- capture.output(.log_info("marker after delete")),
  pattern = "CentroidR cannot write its log file",
  info = "first failed write should warn once"
)
expect_true(logged(first_out, "marker after delete"))
warn_state <- new.env(parent = emptyenv())
warn_state$warned <- FALSE
second_out <- withCallingHandlers(
  capture.output(.log_info("second marker after delete")),
  warning = function(w) {
    warn_state$warned <- TRUE
    invokeRestart("muffleWarning")
  }
)
expect_false(
  warn_state$warned,
  info = "subsequent failed writes should not re-warn"
)
expect_true(logged(second_out, "second marker after delete"))
centroidr_reset_logging()
unlink(gone_dir, recursive = TRUE)

## setup_logger() / restore_logger(prev) saves and restores a prior appender
custom_sink <- new.env(parent = emptyenv())
custom_sink$lines <- character()
.centroidr_log$appender <- function(lines) {
  custom_sink$lines <- c(custom_sink$lines, lines)
}
.centroidr_log$threshold <- 350L
save_dir <- tempfile("logsave_")
dir.create(save_dir)
prev_state <- setup_logger(dir = save_dir)
.log_info("inside inner logger")
restore_logger(prev_state)
.log_success("back on custom appender")
.log_info("filtered by restored threshold")
expect_true(logged(custom_sink$lines, "back on custom appender"))
expect_false(logged(custom_sink$lines, "filtered by restored threshold"))
expect_true(logged(read_log(save_dir), "inside inner logger"))
centroidr_reset_logging()
unlink(save_dir, recursive = TRUE)
