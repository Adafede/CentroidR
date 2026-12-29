# CentroidR CLI: Batch or single-file centroiding for mzML files
#
# Usage:
#   Rscript centroiding.R --file <input.mzML> --pattern <pattern> \
#                         --replacement <replacement>
#   Rscript centroiding.R --directory <dir> --pattern <pattern> \
#                         --replacement <replacement>
#
# Wraps CentroidR::centroid_one_file() without external option-parsing packages.

.cli_option_specs <- function() {
  list(
    list(
      key = "file",
      short = "-f",
      type = "CHARACTER",
      desc = "Path to the input file [exclusive with --directory]"
    ),
    list(
      key = "directory",
      short = "-d",
      type = "CHARACTER",
      desc = "Path to a directory of mzML files [exclusive with --file]"
    ),
    list(
      key = "pattern",
      short = "-p",
      type = "CHARACTER",
      desc = "Pattern to replace in file path [required]"
    ),
    list(
      key = "replacement",
      short = "-r",
      type = "CHARACTER",
      desc = "Replacement string [required]"
    ),
    list(
      key = "min-datapoints-ms1",
      type = "INTEGER",
      desc = "Minimum datapoints (MS1). (default: 5)"
    ),
    list(
      key = "min-datapoints-ms2",
      type = "INTEGER",
      desc = "Minimum datapoints (MS2). (default: 1)"
    ),
    list(
      key = "mz-tol-da-ms1",
      type = "NUMERIC",
      desc = "m/z tolerance in Dalton (MS1). (default: 0.0025)"
    ),
    list(
      key = "mz-tol-da-ms2",
      type = "NUMERIC",
      desc = "m/z tolerance in Dalton (MS2). (default: 0.0025)"
    ),
    list(
      key = "mz-tol-ppm-ms1",
      type = "NUMERIC",
      desc = "m/z tolerance in ppm (MS1). (default: 5)"
    ),
    list(
      key = "mz-tol-ppm-ms2",
      type = "NUMERIC",
      desc = "m/z tolerance in ppm (MS2). (default: 5)"
    ),
    list(
      key = "mz-fun-ms1",
      type = "CHARACTER",
      desc = "Function to aggregate m/z values (MS1). (default: mean)"
    ),
    list(
      key = "mz-fun-ms2",
      type = "CHARACTER",
      desc = "Function to aggregate m/z values (MS2). (default: mean)"
    ),
    list(
      key = "int-fun-ms1",
      type = "CHARACTER",
      desc = "Function to aggregate intensity values (MS1). (default: max)"
    ),
    list(
      key = "int-fun-ms2",
      type = "CHARACTER",
      desc = "Function to aggregate intensity values (MS2). (default: max)"
    ),
    list(
      key = "mz-weighted",
      type = "LOGICAL",
      desc = "Weight m/z aggregation by intensity. (default: TRUE)"
    ),
    list(
      key = "time-domain",
      type = "LOGICAL",
      desc = "Group in sqrt(mz) domain (legacy scaling only). (default: TRUE)"
    ),
    list(
      key = "intensity-exponent",
      type = "NUMERIC",
      desc = "Exponent applied to intensities when weighting m/z. (default: 3)"
    ),
    list(
      key = "centroid-method",
      type = "CHARACTER",
      desc = paste(
        "Centroid m/z estimator: weighted, gaussian, func.",
        "(default: weighted)"
      )
    ),
    list(
      key = "intensity-method",
      type = "CHARACTER",
      desc = paste(
        "Intensity estimator: func, gaussian_apex, gaussian_area,",
        "trapezoid. (default: func)"
      )
    ),
    list(
      key = "deconvolve",
      type = "LOGICAL",
      desc = paste(
        "Apply Gaussian tail deconvolution on split peaks.",
        "(default: FALSE)"
      )
    ),
    list(
      key = "valley-ratio",
      type = "NUMERIC",
      desc = "Max valley-to-peak prominence ratio for splitting. (default: 0.2)"
    ),
    list(
      key = "valley-hws",
      type = "INTEGER",
      desc = "Half-window size for local maxima detection. (default: 2)"
    ),
    list(
      key = "baseline-subtract",
      type = "LOGICAL",
      desc = paste(
        "Subtract group edge baseline before centroiding.",
        "(default: FALSE)"
      )
    ),
    list(
      key = "domain-scaling",
      type = "CHARACTER",
      desc = paste(
        "Analyzer scaling: tof, orbitrap, fticr, linear, legacy.",
        "(default: tof)"
      )
    ),
    list(
      key = "mz-ref",
      type = "NUMERIC",
      desc = "Reference m/z for analyzer scaling. (default: 100)"
    ),
    list(
      key = "batch-size",
      type = "INTEGER",
      desc = "Maximum spectra processed per memory batch. (default: 4096)"
    ),
    list(
      key = "workers",
      type = "INTEGER",
      desc = "Worker processes for --directory runs. (default: 1)"
    )
  )
}

print_cli_help <- function() {
  specs <- .cli_option_specs()
  lines <- c("Usage: centroiding.R [options]", "", "Options:")
  for (sp in specs) {
    flag <- if (!is.null(sp$short)) {
      sprintf("  %s %s, --%s=%s", sp$short, sp$type, sp$key, sp$type)
    } else {
      sprintf("  --%s=%s", sp$key, sp$type)
    }
    lines <- c(lines, flag, paste0("      ", sp$desc))
  }
  lines <- c(lines, "  -h, --help", "      Show this help message and exit")
  cat(paste0(lines, collapse = "\n"), "\n", sep = "")
}

.resolve_cli_fun <- function(name) {
  if (grepl(":::", name, fixed = TRUE)) {
    stop("Unexported functions (':::') are not allowed: ", name, call. = FALSE)
  }
  if (grepl("::", name, fixed = TRUE)) {
    parts <- strsplit(name, "::", fixed = TRUE)[[1L]]
    if (length(parts) != 2L || !all(nzchar(parts))) {
      stop("Invalid function specification: ", name, call. = FALSE)
    }
    fn <- getExportedValue(parts[[1L]], parts[[2L]])
    if (!is.function(fn)) {
      stop("Object is not a function: ", name, call. = FALSE)
    }
    return(fn)
  }
  match.fun(name)
}

.parse_cli_int <- function(key, val) {
  if (!grepl("^[+-]?[0-9]+$", val)) {
    stop("Invalid integer value for --", key, ": ", val, call. = FALSE)
  }
  num <- as.numeric(val)
  if (!is.finite(num) || abs(num) > .Machine$integer.max) {
    stop("Invalid integer value for --", key, ": ", val, call. = FALSE)
  }
  as.integer(num)
}

.parse_cli_num <- function(key, val) {
  trimmed <- trimws(val)
  if (
    !grepl(
      "^[+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?$",
      trimmed,
      perl = TRUE
    )
  ) {
    stop("Invalid numeric value for --", key, ": ", val, call. = FALSE)
  }
  out <- as.numeric(trimmed)
  if (!is.finite(out)) {
    stop("Invalid numeric value for --", key, ": ", val, call. = FALSE)
  }
  out
}

.parse_cli_lgl <- function(key, val) {
  norm <- tolower(trimws(val))
  if (norm %in% c("true", "t")) {
    return(TRUE)
  }
  if (norm %in% c("false", "f")) {
    return(FALSE)
  }
  stop("Invalid logical value for --", key, ": ", val, call. = FALSE)
}

parse_cli_args <- function(args = commandArgs(trailingOnly = TRUE)) {
  specs <- .cli_option_specs()
  type_map <- stats::setNames(
    vapply(specs, `[[`, character(1), "type"),
    vapply(specs, `[[`, character(1), "key")
  )
  short_specs <- Filter(function(sp) !is.null(sp$short), specs)
  short_map <- stats::setNames(
    vapply(short_specs, `[[`, character(1), "key"),
    vapply(short_specs, `[[`, character(1), "short")
  )

  opt <- list()
  i <- 1L
  n <- length(args)
  while (i <= n) {
    arg <- args[[i]]
    if (arg %in% c("-h", "--help")) {
      return(list(help = TRUE))
    }
    if (grepl("^--[^=]+=", arg)) {
      key <- sub("^--([^=]+)=.*$", "\\1", arg)
      val <- sub("^--[^=]+=", "", arg)
    } else if (arg %in% names(short_map) || startsWith(arg, "--")) {
      key <- if (startsWith(arg, "--")) {
        substring(arg, 3L)
      } else {
        short_map[[arg]]
      }
      i <- i + 1L
      if (i > n) {
        stop("Missing value for ", arg, call. = FALSE)
      }
      val <- args[[i]]
    } else {
      stop("Unrecognized argument: ", arg, call. = FALSE)
    }
    if (!key %in% names(type_map)) {
      stop("Unknown option --", key, call. = FALSE)
    }
    opt[[key]] <- switch(
      type_map[[key]],
      INTEGER = .parse_cli_int(key, val),
      NUMERIC = .parse_cli_num(key, val),
      LOGICAL = .parse_cli_lgl(key, val),
      val
    )
    i <- i + 1L
  }
  opt
}

## Arguments for CentroidR::centroid_one_file(): only the options given on the
## command line, so every default is taken from the function itself.
cli_call_args <- function(file, opt) {
  fun_keys <- c("mz-fun-ms1", "mz-fun-ms2", "int-fun-ms1", "int-fun-ms2")
  opt <- opt[setdiff(names(opt), c("file", "directory", "help", "workers"))]
  opt[intersect(names(opt), fun_keys)] <- lapply(
    opt[intersect(names(opt), fun_keys)],
    .resolve_cli_fun
  )
  names(opt) <- gsub("-", "_", names(opt), fixed = TRUE)
  c(list(file = file), opt)
}

centroid_one_file_cli <- function(file, opt) {
  do.call(CentroidR::centroid_one_file, cli_call_args(file, opt))
}

run_directory_cli <- function(files, opt) {
  outputs <- sub(opt$pattern, opt$replacement, files)
  if (anyDuplicated(outputs) > 0L) {
    stop("Multiple inputs map to the same output file.", call. = FALSE)
  }
  workers <- opt$workers %||% 1L
  if (workers > 1L && length(files) > 1L) {
    log_dir <- tempfile("centroidr_logs_")
    dir.create(log_dir, recursive = TRUE)
    on.exit(unlink(log_dir, recursive = TRUE), add = TRUE)
    tasks <- lapply(seq_along(files), function(idx) {
      f <- files[[idx]]
      list(
        args = cli_call_args(f, opt),
        out_log = file.path(dirname(outputs[[idx]]), "centroiding.log"),
        worker_log = file.path(log_dir, sprintf("worker_%06d.log", idx))
      )
    })
    bp <- BiocParallel::SnowParam(
      workers = min(workers, length(files)),
      progressbar = FALSE
    )
    on.exit(BiocParallel::bpstop(bp), add = TRUE)
    res <- BiocParallel::bplapply(
      tasks,
      function(task) {
        old_opt <- options(centroidr.log_file = task$worker_log)
        on.exit(options(old_opt), add = TRUE)
        do.call(CentroidR::centroid_one_file, task$args)
      },
      BPPARAM = bp
    )
    for (task in tasks) {
      if (file.exists(task$worker_log) && dir.exists(dirname(task$out_log))) {
        lines <- readLines(task$worker_log, warn = FALSE)
        if (length(lines) > 0L) {
          cat(
            paste0(lines, "\n"),
            file = task$out_log,
            sep = "",
            append = TRUE
          )
        }
      }
    }
    all(vapply(res, isTRUE, logical(1)))
  } else {
    all(vapply(files, centroid_one_file_cli, logical(1), opt = opt))
  }
}

run_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  parsed <- tryCatch(
    list(ok = TRUE, opt = parse_cli_args(args)),
    error = function(e) {
      message("Error: ", conditionMessage(e))
      list(ok = FALSE, opt = list())
    }
  )
  if (!parsed$ok) {
    return(2L)
  }
  opt <- parsed$opt
  if (isTRUE(opt$help)) {
    print_cli_help()
    return(0L)
  }
  if (!is.null(opt$workers) && opt$workers < 1L) {
    message("Error: --workers must be at least 1.")
    return(2L)
  }
  if (!xor(is.null(opt$file), is.null(opt$directory))) {
    print_cli_help()
    message("Error: Provide either --file or --directory, but not both.")
    return(2L)
  }
  if (is.null(opt$pattern) || is.null(opt$replacement)) {
    print_cli_help()
    message("Error: Missing required arguments --pattern or --replacement.")
    return(2L)
  }

  ok <- tryCatch(
    {
      if (!is.null(opt$file)) {
        isTRUE(centroid_one_file_cli(opt$file, opt))
      } else if (dir.exists(opt$directory)) {
        files <- list.files(
          opt$directory,
          pattern = "\\.mzML$",
          full.names = TRUE
        )
        if (length(files) == 0L) {
          message("Error: No mzML files found in directory: ", opt$directory)
          FALSE
        } else {
          run_directory_cli(files, opt)
        }
      } else {
        message("Error: Directory does not exist: ", opt$directory)
        FALSE
      }
    },
    error = function(e) {
      message("Error: ", conditionMessage(e))
      FALSE
    }
  )
  if (ok) 0L else 1L
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = run_cli())
}
