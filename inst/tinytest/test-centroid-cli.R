## Tests for inst/scripts/centroiding.R CLI parsing, error handling, and exit codes.

library(tinytest)

source(
  if (file.exists("helper-logging.R")) {
    "helper-logging.R"
  } else {
    "inst/tinytest/helper-logging.R"
  }
)

cli_path <- if (file.exists("inst/scripts/centroiding.R")) {
  normalizePath("inst/scripts/centroiding.R")
} else if (file.exists("../scripts/centroiding.R")) {
  normalizePath("../scripts/centroiding.R")
} else {
  system.file("scripts", "centroiding.R", package = "CentroidR")
}

cli_env <- new.env(parent = globalenv())
source(cli_path, local = cli_env)

## Strict option parser rejects fractional integers, bad numbers, bad logicals,
## missing values, and unknown options instead of coercing silently to NA.
bad_cli_cases <- list(
  list("--valley-hws=1.5", "Invalid integer"),
  list("--batch-size=1.5", "Invalid integer"),
  list("--workers=1.5", "Invalid integer"),
  list("--min-datapoints-ms1=abc", "Invalid integer"),
  list("--min-datapoints-ms1=999999999999999", "Invalid integer"),
  list("--mz-tol-ppm-ms1=notnum", "Invalid numeric"),
  list("--mz-tol-da-ms1=1e500", "Invalid numeric"),
  list("--mz-tol-da-ms1=NA", "Invalid numeric"),
  list("--mz-tol-da-ms1=NaN", "Invalid numeric"),
  list("--mz-tol-da-ms1=Inf", "Invalid numeric"),
  list("--mz-tol-da-ms1=", "Invalid numeric"),
  list("--deconvolve=maybe", "Invalid logical"),
  list("--unknown-flag=1", "Unknown option"),
  list("positional.mzML", "Unrecognized argument"),
  list("-f", "Missing value")
)
for (tc in bad_cli_cases) {
  expect_error(cli_env$parse_cli_args(tc[[1L]]), pattern = tc[[2L]])
}

parsed_sci <- cli_env$parse_cli_args("--mz-tol-da-ms1=2.5e-3")
expect_equal(parsed_sci$`mz-tol-da-ms1`, 0.0025)

parsed <- cli_env$parse_cli_args(c(
  "-f",
  "in.mzML",
  "-p",
  "in",
  "-r",
  "out",
  "--deconvolve=true",
  "--baseline-subtract",
  "FALSE",
  "--valley-hws=3",
  "--valley-ratio=0.15",
  "--domain-scaling=tof"
))
expect_equal(parsed$file, "in.mzML")
expect_equal(parsed$pattern, "in")
expect_equal(parsed$replacement, "out")
expect_identical(parsed$deconvolve, TRUE)
expect_identical(parsed$`baseline-subtract`, FALSE)
expect_identical(parsed$`valley-hws`, 3L)
expect_equal(parsed$`valley-ratio`, 0.15)
expect_equal(parsed$`domain-scaling`, "tof")

## run_cli() usage / validation exit codes
status_help <- NULL
help_out <- capture.output({
  status_help <- cli_env$run_cli("--help")
})
expect_identical(status_help, 0L)
expect_true(any(grepl("--centroid-method", help_out, fixed = TRUE)))

capture_cli <- function(args) {
  state <- new.env(parent = emptyenv())
  state$messages <- character()
  status <- withCallingHandlers(
    cli_env$run_cli(args),
    message = function(m) {
      state$messages <- c(state$messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  list(status = status, messages = state$messages)
}

run_cli_cases <- list(
  list(c("--file=a.mzML", "--directory=d", "-p", "a", "-r", "b"), 2L),
  list("--file=a.mzML", 2L),
  list("--bad-flag=1", 2L),
  list(c("-d", "d", "-p", "a", "-r", "b", "--workers=0"), 2L)
)
for (tc in run_cli_cases) {
  res <- capture_cli(tc[[1L]])
  expect_identical(res$status, tc[[2L]])
  expect_true(any(grepl("Error:", res$messages, fixed = TRUE)))
}

## run_cli() returns exit code 1L on missing file, missing directory, or empty dir
cli_dir <- tempfile("cli_test_")
dir.create(cli_dir)
empty_dir <- file.path(cli_dir, "empty")
dir.create(empty_dir)

missing_cases <- list(
  c(
    "-f",
    file.path(cli_dir, "missing.mzML"),
    "-p",
    "profile_",
    "-r",
    "centroided_"
  ),
  c(
    "-d",
    file.path(cli_dir, "missing_dir"),
    "-p",
    "profile_",
    "-r",
    "centroided_"
  ),
  c("-d", empty_dir, "-p", "profile_", "-r", "centroided_")
)
for (args in missing_cases) {
  res <- capture_cli(args)
  expect_identical(res$status, 1L)
  centroidr_reset_logging()
}

## Happy-path single-file and directory runs return 0L and produce outputs
in1 <- write_test_mzml(
  make_test_spectra(1L, list(c(100, 100.0005, 100.001)), list(c(10, 50, 20))),
  file.path(cli_dir, "profile_one.mzML")
)
expect_identical(
  cli_env$run_cli(c(
    "-f",
    in1,
    "-p",
    "profile_",
    "-r",
    "centroided_",
    "--min-datapoints-ms1=1"
  )),
  0L
)
centroidr_reset_logging()
expect_true(file.exists(file.path(cli_dir, "centroided_one.mzML")))

batch_dir <- file.path(cli_dir, "batch")
dir.create(batch_dir)
file.copy(in1, file.path(batch_dir, "profile_two.mzML"))
expect_identical(
  cli_env$run_cli(c(
    "-d",
    batch_dir,
    "-p",
    "profile_",
    "-r",
    "centroided_",
    "--min-datapoints-ms1=1",
    "--batch-size=1"
  )),
  0L
)
centroidr_reset_logging()
expect_true(file.exists(file.path(batch_dir, "centroided_two.mzML")))

## Parallel --workers=2 across multiple files in --directory
par_dir <- file.path(cli_dir, "parallel")
dir.create(par_dir)
file.copy(in1, file.path(par_dir, "profile_a.mzML"))
file.copy(in1, file.path(par_dir, "profile_b.mzML"))
for (workers in 1:2) {
  collision <- capture_cli(c(
    "-d",
    par_dir,
    "-p",
    "profile_[ab]",
    "-r",
    "combined",
    paste0("--workers=", workers)
  ))
  expect_identical(collision$status, 1L)
  expect_true(any(grepl("same output", collision$messages)))
  expect_false(file.exists(file.path(par_dir, "combined.mzML")))
}

expect_identical(
  cli_env$run_cli(c(
    "-d",
    par_dir,
    "-p",
    "profile_",
    "-r",
    "centroided_",
    "--min-datapoints-ms1=1",
    "--workers=2"
  )),
  0L
)
centroidr_reset_logging()
expect_true(file.exists(file.path(par_dir, "centroided_a.mzML")))
expect_true(file.exists(file.path(par_dir, "centroided_b.mzML")))
par_log_path <- file.path(par_dir, "centroiding.log")
expect_true(file.exists(par_log_path))
par_log <- readLines(par_log_path, warn = FALSE)
starts_a <- grep("Processing mzML file:.*profile_a\\.mzML", par_log)
starts_b <- grep("Processing mzML file:.*profile_b\\.mzML", par_log)
expect_equal(length(starts_a), 1L)
expect_equal(length(starts_b), 1L)
expect_true(starts_a < starts_b)
block_a <- par_log[seq.int(starts_a, starts_b - 1L)]
block_b <- par_log[seq.int(starts_b, length(par_log))]
expect_false(any(grepl("profile_b\\.mzML", block_a)))
expect_false(any(grepl("profile_a\\.mzML", block_b)))

## Invalid --batch-size=0 fails validation in centroid_one_file() (exit 1L)
expect_identical(
  capture_cli(c(
    "-f",
    in1,
    "-p",
    "profile_",
    "-r",
    "centroided_",
    "--batch-size=0"
  ))$status,
  1L
)
centroidr_reset_logging()

## Subprocess exit code verification via Rscript
rscript <- file.path(R.home("bin"), "Rscript")
run_sub <- function(args) {
  out_file <- tempfile("cli_sub_")
  on.exit(unlink(out_file), add = TRUE)
  system2(
    rscript,
    c(cli_path, args),
    stdout = out_file,
    stderr = out_file
  )
}
expect_equal(run_sub("--help"), 0L)
expect_equal(
  run_sub(c("-f", file.path(cli_dir, "nope.mzML"), "-p", "a", "-r", "b")),
  1L
)
expect_equal(
  run_sub(c(
    "-f",
    in1,
    "-p",
    "profile_",
    "-r",
    "centroided_",
    "--valley-hws=1.5"
  )),
  2L
)

unlink(cli_dir, recursive = TRUE)

## Defaults come from centroid_one_file() only: unset options are not passed,
## and every "(default: x)" in the help text matches the function formals.
call_args <- cli_env$cli_call_args(
  "in.mzML",
  list(
    file = "in.mzML",
    pattern = "a",
    replacement = "b",
    `valley-hws` = 3L,
    `int-fun-ms1` = "sum",
    `batch-size` = 1024L,
    workers = 2L
  )
)
expect_identical(
  sort(names(call_args)),
  sort(c(
    "file",
    "pattern",
    "replacement",
    "valley_hws",
    "int_fun_ms1",
    "batch_size"
  ))
)
expect_identical(call_args$int_fun_ms1, base::sum)
expect_true(all(
  names(call_args) %in% names(formals(CentroidR::centroid_one_file))
))

help_lines <- capture.output(cli_env$print_cli_help())
help_text <- paste(help_lines, collapse = " ")
help_defaults <- regmatches(
  help_text,
  gregexpr(
    "--[a-z0-9-]+=[A-Z]+ (?:(?!--).)*?\\(default: [^)]+\\)",
    help_text,
    perl = TRUE
  )
)[[1L]]
help_keys <- gsub(
  "-",
  "_",
  sub("^--([a-z0-9-]+)=.*$", "\\1", help_defaults),
  fixed = TRUE
)
help_vals <- sub("^.*\\(default: ([^)]+)\\)$", "\\1", help_defaults)
formal_default <- function(key) {
  v <- eval(formals(CentroidR::centroid_one_file)[[key]])
  if (is.function(v)) {
    deparse(formals(CentroidR::centroid_one_file)[[key]])
  } else {
    as.character(v[[1L]])
  }
}
api_idx <- which(help_keys != "workers")
expect_equal(length(api_idx), 22L)
expect_identical(
  help_vals[api_idx],
  vapply(
    help_keys[api_idx],
    function(k) sub("^base::", "", formal_default(k)),
    character(1),
    USE.NAMES = FALSE
  )
)

## .resolve_cli_fun() resolves pkg::fun via getExportedValue() and rejects
## unexported (:::) or malformed specifications and non-function exports.
expect_identical(cli_env$.resolve_cli_fun("stats::median"), stats::median)
expect_identical(cli_env$.resolve_cli_fun("base::sum"), base::sum)
expect_identical(cli_env$.resolve_cli_fun("mean"), base::mean)
expect_error(cli_env$.resolve_cli_fun("base:::mean"), pattern = "Unexported")
expect_error(cli_env$.resolve_cli_fun("base::"), pattern = "Invalid function")
expect_error(cli_env$.resolve_cli_fun("base::pi"), pattern = "not a function")
