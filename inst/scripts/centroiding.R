# CentroidR CLI: Batch or single-file centroiding for mzML files
#
# Usage:
#   Rscript centroiding.R --file <input.mzML> --pattern <pattern> \
#                         --replacement <replacement>
#   Rscript centroiding.R --directory <dir> --pattern <pattern> \
#                         --replacement <replacement>
#
# Wraps CentroidR::centroid_one_file() without external option-parsing packages.

print_cli_help <- function() {
  cat(
    "Usage: centroiding.R [options]\n\n",
    "Options:\n",
    "  -f CHARACTER, --file=CHARACTER\n",
    "      Path to the input file [exclusive with --directory]\n",
    "  -d CHARACTER, --directory=CHARACTER\n",
    "      Path to a directory of mzML files [exclusive with --file]\n",
    "  -p CHARACTER, --pattern=CHARACTER\n",
    "      Pattern to replace in file path [required]\n",
    "  -r CHARACTER, --replacement=CHARACTER\n",
    "      Replacement string [required]\n",
    "  --min-datapoints-ms1=INTEGER\n",
    "      Minimum datapoints (MS1). (default: 5)\n",
    "  --min-datapoints-ms2=INTEGER\n",
    "      Minimum datapoints (MS2). (default: 1)\n",
    "  --mz-tol-da-ms1=NUMERIC\n",
    "      m/z tolerance in Dalton (MS1). (default: 0.0025)\n",
    "  --mz-tol-da-ms2=NUMERIC\n",
    "      m/z tolerance in Dalton (MS2). (default: 0.0025)\n",
    "  --mz-tol-ppm-ms1=NUMERIC\n",
    "      m/z tolerance in ppm (MS1). (default: 5)\n",
    "  --mz-tol-ppm-ms2=NUMERIC\n",
    "      m/z tolerance in ppm (MS2). (default: 5)\n",
    "  --mz-fun-ms1=CHARACTER\n",
    "      Function to aggregate m/z values (MS1). (default: mean)\n",
    "  --mz-fun-ms2=CHARACTER\n",
    "      Function to aggregate m/z values (MS2). (default: mean)\n",
    "  --int-fun-ms1=CHARACTER\n",
    "      Function to aggregate intensity values (MS1). (default: max)\n",
    "  --int-fun-ms2=CHARACTER\n",
    "      Function to aggregate intensity values (MS2). (default: max)\n",
    "  --mz-weighted=LOGICAL\n",
    "      Weight m/z aggregation by intensity. (default: TRUE)\n",
    "  --time-domain=LOGICAL\n",
    "      Group in sqrt(mz) domain (legacy scaling only). (default: TRUE)\n",
    "  --intensity-exponent=NUMERIC\n",
    "      Exponent applied to intensities when weighting m/z. (default: 3)\n",
    "  --centroid-method=CHARACTER\n",
    "      Centroid m/z estimator: weighted, gaussian, func.\n",
    "      (default: weighted)\n",
    "  --intensity-method=CHARACTER\n",
    "      Intensity estimator: func, gaussian_apex, gaussian_area,\n",
    "      trapezoid. (default: func)\n",
    "  --deconvolve=LOGICAL\n",
    "      Apply Gaussian tail deconvolution on split peaks.\n",
    "      (default: FALSE)\n",
    "  --valley-ratio=NUMERIC\n",
    "      Max valley-to-peak prominence ratio for splitting. (default: 0.2)\n",
    "  --valley-hws=INTEGER\n",
    "      Half-window size for local maxima detection. (default: 2)\n",
    "  --baseline-subtract=LOGICAL\n",
    "      Subtract group edge baseline before centroiding.\n",
    "      (default: FALSE)\n",
    "  --domain-scaling=CHARACTER\n",
    "      Analyzer scaling: tof, orbitrap, fticr, linear, legacy.\n",
    "      (default: tof)\n",
    "  --mz-ref=NUMERIC\n",
    "      Reference m/z for analyzer scaling. (default: 100)\n",
    "  --batch-size=INTEGER\n",
    "      Maximum spectra processed per memory batch. (default: 4096)\n",
    "  --workers=INTEGER\n",
    "      Worker processes for --directory runs. (default: 1)\n",
    "  -h, --help\n",
    "      Show this help message and exit\n",
    sep = ""
  )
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
  short_map <- c(
    "-f" = "file",
    "-d" = "directory",
    "-p" = "pattern",
    "-r" = "replacement"
  )
  int_keys <- c(
    "min-datapoints-ms1",
    "min-datapoints-ms2",
    "valley-hws",
    "batch-size",
    "workers"
  )
  num_keys <- c(
    "mz-tol-da-ms1",
    "mz-tol-da-ms2",
    "mz-tol-ppm-ms1",
    "mz-tol-ppm-ms2",
    "intensity-exponent",
    "valley-ratio",
    "mz-ref"
  )
  lgl_keys <- c(
    "mz-weighted",
    "time-domain",
    "deconvolve",
    "baseline-subtract"
  )
  chr_keys <- c(
    "file",
    "directory",
    "pattern",
    "replacement",
    "mz-fun-ms1",
    "mz-fun-ms2",
    "int-fun-ms1",
    "int-fun-ms2",
    "centroid-method",
    "intensity-method",
    "domain-scaling"
  )
  valid_keys <- c(int_keys, num_keys, lgl_keys, chr_keys)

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
    if (!key %in% valid_keys) {
      stop("Unknown option --", key, call. = FALSE)
    }
    opt[[key]] <- if (key %in% int_keys) {
      .parse_cli_int(key, val)
    } else if (key %in% num_keys) {
      .parse_cli_num(key, val)
    } else if (key %in% lgl_keys) {
      .parse_cli_lgl(key, val)
    } else {
      val
    }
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
    match.fun
  )
  names(opt) <- gsub("-", "_", names(opt), fixed = TRUE)
  c(list(file = file), opt)
}

centroid_one_file_cli <- function(file, opt) {
  do.call(CentroidR::centroid_one_file, cli_call_args(file, opt))
}

run_directory_cli <- function(files, opt) {
  workers <- opt$workers %||% 1L
  if (workers > 1L && length(files) > 1L) {
    log_dir <- tempfile("centroidr_logs_")
    dir.create(log_dir, recursive = TRUE)
    on.exit(unlink(log_dir, recursive = TRUE), add = TRUE)
    tasks <- lapply(seq_along(files), function(idx) {
      f <- files[[idx]]
      outf <- sub(opt$pattern, opt$replacement, f)
      list(
        args = cli_call_args(f, opt),
        out_log = file.path(dirname(outf), "centroiding.log"),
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
