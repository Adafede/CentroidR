#' Centroid an mzML file with configurable parameters
#'
#' Processes an mzML file containing profile-mode mass spectra and writes
#' centroided MS1 and MS2 spectra to a new mzML file.
#'
#' @param file character(1). Path to a profile-mode mzML file
#'   (`EDAM:format_3244`).
#' @param pattern character(1). Regular expression replaced in `file` to form
#'   the output path.
#' @param replacement character(1). Replacement for `pattern`, as in `sub()`.
#' @param min_datapoints_ms1 integer(1). Minimum number of points with
#'   intensity > 0 a peak group needs to be reported (MS1). Must be at least 1.
#'   Default: 5L.
#' @param min_datapoints_ms2 integer(1). As `min_datapoints_ms1`, for MS2.
#'   Default: 1L.
#' @param mz_tol_da_ms1 numeric(1). Absolute m/z tolerance (m/z units, "Da")
#'   between adjacent profile points of one peak group (MS1). See
#'   `domain_scaling` for how it is applied. Default: 0.0025.
#' @param mz_tol_da_ms2 numeric(1). As `mz_tol_da_ms1`, for MS2. Default:
#'   0.0025.
#' @param mz_tol_ppm_ms1 numeric(1). Relative m/z tolerance in parts per million
#'   added to `mz_tol_da_ms1` (MS1). Default: 5.
#' @param mz_tol_ppm_ms2 numeric(1). As `mz_tol_ppm_ms1`, for MS2. Default: 5.
#' @param mz_fun_ms1 function. m/z of a peak group from its m/z values (MS1).
#'   Used when `mz_weighted = FALSE` or `centroid_method = "func"`, and when all
#'   intensity weights of a group are zero. Default: base::mean.
#' @param mz_fun_ms2 function. As `mz_fun_ms1`, for MS2. Default: base::mean.
#' @param int_fun_ms1 function. Intensity of a peak group from its intensities
#'   (MS1), reported when `intensity_method = "func"`. For every method a group
#'   is dropped when this value is not positive. Default: base::max.
#' @param int_fun_ms2 function. As `int_fun_ms1`, for MS2. Default: base::max.
#' @param mz_weighted logical(1). If `TRUE`, the m/z of a group is estimated
#'   with `centroid_method`; if `FALSE`, with `mz_fun_ms*`. Default: TRUE.
#' @param time_domain logical(1). Only for `domain_scaling = "legacy"`: if
#'   `TRUE`, adjacent points are grouped on \eqn{\sqrt{m/z}} instead of m/z
#'   (see Details). Ignored for the other `domain_scaling` values. Default:
#'   TRUE.
#' @param intensity_exponent numeric(1), \eqn{\ge 0}. Exponent \eqn{p} of the
#'   intensity weights \eqn{w_i = I_i^p} of the power-weighted mean
#'   (`centroid_method = "weighted"`, and its fallback in `"gaussian"`).
#'   Default: 3.
#' @param centroid_method character(1). m/z estimator when `mz_weighted =
#'   TRUE`: `"weighted"` (power-weighted mean \eqn{\sum w_i m_i / \sum w_i}),
#'   `"gaussian"` (least-squares fit of \eqn{\ln I = c_0 + c_1 x + c_2 x^2}
#'   with weights \eqn{I^2} to the points with at least 5% of the
#'   apex intensity, Caruana et al. 1986, Guo 2011; falls back to `"weighted"`
#'   when fewer than 3 such points exist, \eqn{c_2 \ge 0}, or the vertex lies
#'   outside the fitted points), or `"func"` (`mz_fun_ms*`). Default:
#'   `"weighted"`.
#' @param intensity_method character(1). Peak abundance estimator: `"func"`
#'   (`int_fun_ms*`, default), `"gaussian_apex"` (fitted apex height
#'   \eqn{A = \exp(c_0 - c_1^2 / 4 c_2)} plus subtracted baseline; observed
#'   maximum without a valid fit), `"gaussian_area"` (\eqn{A \sigma
#'   \sqrt{2\pi}}, intensity times m/z; trapezoidal area without a valid fit),
#'   or `"trapezoid"` (trapezoidal integral over m/z, intensity times m/z).
#'   Groups of a single point, and spectra in which no two points are grouped,
#'   report heights for every method.
#' @param deconvolve logical(1). If `TRUE`, sub-peaks of a split group are
#'   refitted after subtracting the Gaussian tails
#'   \eqn{A_j \exp(-(m - \mu_j)^2 / 2\sigma_j^2)} of the other sub-peaks
#'   that have a valid fit (two Gauss-Seidel passes). Default: FALSE.
#' @param valley_ratio numeric(1) in `[0, 1]`. A group is split at the valley
#'   minimizing \eqn{v / \min(h_l, h_r)} if that ratio is at most
#'   `valley_ratio`, where \eqn{v} is the valley intensity and \eqn{h_l},
#'   \eqn{h_r} are the highest maxima on each side up to the next deeper valley
#'   (topological persistence of the 1D Morse-Smale complex). Default: 0.2.
#' @param valley_hws integer(1). Half-window size of the local maxima search
#'   (`MsCoreUtils::localMaxima()`) used for valley splitting. Must be at least
#'   1. Default: 2L.
#' @param baseline_subtract logical(1). If `TRUE`, the smaller of the two edge
#'   intensities of a group (if positive and below the group maximum) is
#'   subtracted before valley splitting and estimation. Default: FALSE.
#' @param domain_scaling character(1). Grouping tolerance model. A new group
#'   starts where adjacent profile points at \eqn{m < m'} satisfy
#'   \eqn{m' - m \ge \delta(m)}:
#'   `"linear"`: \eqn{\delta = t + 10^{-6} p\,m} (identical to
#'   `MsCoreUtils::group()` on m/z);
#'   `"tof"`, `"orbitrap"`, `"fticr"`: \eqn{\delta = t (m / m_{ref})^\alpha +
#'   10^{-6} p\,m} with \eqn{\alpha = 1/2, 3/2, 2} (constant sampling interval
#'   in flight time, \eqn{m \propto t^2}; in Orbitrap frequency,
#'   \eqn{m \propto f^{-2}}; in cyclotron frequency, \eqn{m \propto f^{-1}});
#'   `"legacy"` (default): `MsCoreUtils::group()` on \eqn{\sqrt{m}} with
#'   absolute tolerance \eqn{t / \sqrt{m_{min}}} if `time_domain = TRUE`, else
#'   `"linear"`. \eqn{t} is `mz_tol_da_ms*`, \eqn{p} is `mz_tol_ppm_ms*`,
#'   \eqn{m_{ref}} is `mz_ref`, \eqn{m_{min}} is the lowest m/z of the
#'   spectrum.
#' @param mz_ref numeric(1), > 0. Reference m/z at which `mz_tol_da_*` applies
#'   unscaled for `domain_scaling` `"tof"`, `"orbitrap"`, or `"fticr"`.
#'   Default: 100.
#'
#' @return logical(1). `TRUE` if the file was centroided, or `TRUE` if it was
#'   skipped because the output file already existed; `FALSE` if the input was
#'   missing, if `pattern`/`replacement` resolved to the input file itself
#'   (preventing in-place overwrite), or if centroiding failed. Invalid argument
#'   types raise an error instead of returning `FALSE`.
#'
#' @details
#' MS1 and MS2 spectra are processed separately with their own tolerances so
#' the two levels can be tuned independently. Spectra of any other `msLevel`
#' (such as MS3+) are preserved unmodified with their original `centroided`
#' flag, and all spectra retain their original chronological scan acquisition
#' order in the exported `mzML`.
#'
#' Within a spectrum, adjacent profile points are grouped by the tolerance
#' model of `domain_scaling`. Each group is then split recursively at valleys
#' (`valley_ratio`, `valley_hws`, `baseline_subtract`), and each resulting peak
#' is reduced to one m/z (`mz_weighted`, `centroid_method`) and one intensity
#' (`intensity_method`), optionally after tail subtraction (`deconvolve`).
#'
#' With the default `domain_scaling = "legacy"` and `time_domain = TRUE`, the
#' tolerance is applied to \eqn{\sqrt{m}}. Since
#' \eqn{d\sqrt{m} = dm / (2\sqrt{m})}, the effective m/z tolerance is
#' \eqn{\delta(m) \approx 2 t \sqrt{m / m_{min}} + 2 \cdot 10^{-6} p\,m}:
#' twice the nominal values at \eqn{m_{min}}, and dependent on the lowest m/z
#' of each spectrum. With the defaults (\eqn{t = 0.0025}, \eqn{p = 5}) this is
#' 0.006 at m/z 100 in a spectrum starting at m/z 100, and 0.024 at m/z 900 in
#' the same spectrum.
#'
#' A group is reduced only when it holds at least `min_datapoints_ms*` points
#' of intensity > 0; otherwise it is dropped. Spectra left without any peak are
#' restored from the input (points with intensity > 0), so no spectrum is lost,
#' and keep their input `centroided` flag; all other MS1 and MS2 spectra are
#' flagged `centroided = TRUE`.
#'
#' The output path is `sub(pattern, replacement, file)`.
#'
#' The exported file is an indexedmzML whose `<run id>` is the output file name
#' (characters not allowed in an XML NCName replaced by `_`),
#' with byte offsets and SHA-1 `<fileChecksum>` recomputed after the rename.
#'
#' @references
#' Caruana R. A., Searle R. B., Heller T., Shupack S. I. (1986). Fast algorithm
#' for the resolution of spectra. *Analytical Chemistry* 58(6), 1162-1167.
#' \doi{10.1021/ac00297a041}
#'
#' Guo H. (2011). A simple algorithm for fitting a Gaussian function. *IEEE
#' Signal Processing Magazine* 28(5), 134-137. \doi{10.1109/MSP.2011.941846}
#'
#' @section EDAM Ontology:
#' - **Topics**: `http://edamontology.org/topic_3172` (Metabolomics),
#'   `http://edamontology.org/topic_0153` (Lipidomics),
#'   `http://edamontology.org/topic_0154` (Small molecules),
#'   `http://edamontology.org/topic_3370` (Analytical chemistry)
#' - **Operations**: `http://edamontology.org/operation_3215` (Peak detection),
#'   `http://edamontology.org/operation_3214` (Spectral analysis),
#'   `http://edamontology.org/operation_3695` (Data filtering)
#' - **Input/Output Data**: `http://edamontology.org/data_0943` (Mass spectrum),
#'   `http://edamontology.org/data_2536` (Mass spectrometry data)
#' - **Input/Output Format**: `http://edamontology.org/format_3244` (mzML)
#'
#' @concept EDAM:topic_3172
#' @concept EDAM:topic_0153
#' @concept EDAM:topic_0154
#' @concept EDAM:topic_3370
#' @concept EDAM:operation_3215
#' @concept EDAM:operation_3214
#' @concept EDAM:operation_3695
#' @concept EDAM:data_0943
#' @concept EDAM:data_2536
#' @concept EDAM:format_3244
#' @export
#' @author Johannes Rainer, Adriano Rutz
#' @examples
#' \dontrun{
#' centroid_one_file(
#'   file = "raw_data.mzML",
#'   pattern = "\\.mzML$",
#'   replacement = "_centroided.mzML"
#' )
#' }
centroid_one_file <- function(
  file,
  pattern,
  replacement,
  min_datapoints_ms1 = 5L,
  min_datapoints_ms2 = 1L,
  mz_tol_da_ms1 = 0.0025,
  mz_tol_da_ms2 = 0.0025,
  mz_tol_ppm_ms1 = 5.0,
  mz_tol_ppm_ms2 = 5.0,
  mz_fun_ms1 = base::mean,
  mz_fun_ms2 = base::mean,
  int_fun_ms1 = base::max,
  int_fun_ms2 = base::max,
  mz_weighted = TRUE,
  time_domain = TRUE,
  intensity_exponent = 3,
  centroid_method = c("weighted", "gaussian", "func"),
  intensity_method = c("func", "gaussian_apex", "gaussian_area", "trapezoid"),
  deconvolve = FALSE,
  valley_ratio = 0.2,
  valley_hws = 2L,
  baseline_subtract = FALSE,
  domain_scaling = c("legacy", "linear", "tof", "orbitrap", "fticr"),
  mz_ref = 100
) {
  stopifnot(
    .is_scalar_chr(file),
    nzchar(file),
    .is_scalar_chr(pattern),
    .is_scalar_chr(replacement),
    .is_pos_int(min_datapoints_ms1),
    .is_pos_int(min_datapoints_ms2),
    .is_nonneg_num(mz_tol_da_ms1),
    .is_nonneg_num(mz_tol_da_ms2),
    .is_nonneg_num(mz_tol_ppm_ms1),
    .is_nonneg_num(mz_tol_ppm_ms2),
    is.function(mz_fun_ms1),
    is.function(mz_fun_ms2),
    is.function(int_fun_ms1),
    is.function(int_fun_ms2),
    .is_flag(mz_weighted),
    .is_flag(time_domain),
    .is_nonneg_num(intensity_exponent),
    is.character(centroid_method),
    !anyNA(centroid_method),
    is.character(intensity_method),
    !anyNA(intensity_method),
    .is_flag(deconvolve),
    .is_nonneg_num(valley_ratio),
    valley_ratio <= 1,
    .is_pos_int(valley_hws),
    .is_flag(baseline_subtract),
    is.character(domain_scaling),
    !anyNA(domain_scaling),
    .is_nonneg_num(mz_ref),
    mz_ref > 0
  )
  centroid_method <- match.arg(centroid_method)
  intensity_method <- match.arg(intensity_method)
  domain_scaling <- match.arg(domain_scaling)
  valley_hws <- as.integer(valley_hws)

  outf <- sub(
    pattern = pattern,
    replacement = replacement,
    x = file
  )
  outd <- dirname(outf)

  if (!file.exists(file)) {
    .log_error(paste0("Input file does not exist: ", file))
    return(FALSE)
  }
  if (
    identical(
      normalizePath(outf, mustWork = FALSE),
      normalizePath(file, mustWork = FALSE)
    )
  ) {
    .log_error(paste0(
      "Output path resolves to input file (pattern did not change path): ",
      file
    ))
    return(FALSE)
  }
  if (file.exists(outf)) {
    .log_info(paste0("Skipping. Output file already exists: ", outf))
    return(TRUE)
  }
  if (!dir.exists(outd)) {
    dir.create(path = outd, recursive = TRUE)
  }
  # Start the provenance log before anything is logged, so that the entries
  # below reach the log file and not only the console.
  setup_logger(dir = outd)
  ## Hand the logger back when the run is over. The log file is complete by
  ## then and stays on disk; what must not survive is a process-wide appender
  ## pointing at this run's output directory.
  on.exit(restore_logger(), add = TRUE)
  .log_info(paste0("Processing mzML file: ", file))

  # deparse() returns one element per source line, so a function argument can
  # come back as a multi element character vector. The log entry has to be a
  # single line, so collapse it here rather than let the logger deal with a
  # length > 1 value.
  fun_label <- function(f) {
    paste(deparse(f), collapse = " ")
  }
  params <- list(
    "min datapoints MS1" = min_datapoints_ms1,
    "min datapoints MS2" = min_datapoints_ms2,
    "m/z tolerance (Da, MS1)" = mz_tol_da_ms1,
    "m/z tolerance (Da, MS2)" = mz_tol_da_ms2,
    "m/z tolerance (ppm, MS1)" = mz_tol_ppm_ms1,
    "m/z tolerance (ppm, MS2)" = mz_tol_ppm_ms2,
    "m/z function (MS1)" = fun_label(mz_fun_ms1),
    "m/z function (MS2)" = fun_label(mz_fun_ms2),
    "Intensity function (MS1)" = fun_label(int_fun_ms1),
    "Intensity function (MS2)" = fun_label(int_fun_ms2),
    "m/z weighted" = mz_weighted,
    "Time domain" = time_domain,
    "Intensity exponent" = intensity_exponent,
    "Centroid method" = centroid_method,
    "Intensity method" = intensity_method,
    "Deconvolve" = deconvolve,
    "Valley ratio" = valley_ratio,
    "Valley hws" = valley_hws,
    "Baseline subtract" = baseline_subtract,
    "Domain scaling" = domain_scaling,
    "Reference m/z" = mz_ref
  )
  for (param_name in names(params)) {
    .log_info(paste0(param_name, " : ", params[[param_name]]))
  }

  tryCatch(
    {
      .log_trace(paste0(
        "Starting centroiding process for: ",
        basename(file)
      ))
      sp <- file |>
        Spectra::Spectra(
          backend = Spectra::MsBackendMzR(),
          BPPARAM = BiocParallel::SerialParam()
        ) |>
        Spectra::dropNaSpectraVariables()
      ## MsBackendMzR export requires these spectra variables.
      req_cols <- list(
        polarity = 0L,
        basePeakIntensity = NA_real_,
        collisionEnergy = NA_real_,
        electronBeamEnergy = NA_real_,
        isolationWindowLowerOffset = NA_real_,
        isolationWindowUpperOffset = NA_real_
      )
      existing_cols <- colnames(sp@backend@spectraData)
      for (col_name in names(req_cols)) {
        if (!col_name %in% existing_cols) {
          sp@backend@spectraData[[col_name]] <- req_cols[[col_name]]
        }
      }
      .process_spectra_batches(
        spectra = sp,
        outf = outf,
        outd = outd,
        min_datapoints_ms1 = min_datapoints_ms1,
        min_datapoints_ms2 = min_datapoints_ms2,
        mz_tol_da_ms1 = mz_tol_da_ms1,
        mz_tol_da_ms2 = mz_tol_da_ms2,
        mz_tol_ppm_ms1 = mz_tol_ppm_ms1,
        mz_tol_ppm_ms2 = mz_tol_ppm_ms2,
        mz_fun_ms1 = mz_fun_ms1,
        mz_fun_ms2 = mz_fun_ms2,
        int_fun_ms1 = int_fun_ms1,
        int_fun_ms2 = int_fun_ms2,
        mz_weighted = mz_weighted,
        time_domain = time_domain,
        intensity_exponent = intensity_exponent,
        centroid_method = centroid_method,
        intensity_method = intensity_method,
        deconvolve = deconvolve,
        valley_ratio = valley_ratio,
        valley_hws = valley_hws,
        baseline_subtract = baseline_subtract,
        domain_scaling = domain_scaling,
        mz_ref = mz_ref
      )
    },
    error = function(e) {
      .log_error(
        paste0(
          "Error processing ",
          basename(file),
          ": ",
          conditionMessage(e)
        )
      )
      FALSE
    }
  )
}

#' @noRd
.is_scalar_chr <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x)
}

#' @noRd
.is_pos_int <- function(x) {
  ## A count of data points: whole and >= 1. NA and Inf fail (Inf %% 1 is NaN).
  is.numeric(x) && length(x) == 1L && isTRUE(x >= 1 && x %% 1 == 0)
}

#' @noRd
.is_nonneg_num <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0
}

#' @noRd
.is_flag <- function(x) {
  is.logical(x) && length(x) == 1L && !is.na(x)
}

#' Default console appender for CentroidR logging
#' @noRd
.appender_stdout <- function(lines) {
  cat(paste0(lines, "\n"), file = stdout(), sep = "")
}

#' State tracking for the internal logger
#' @noRd
.centroidr_log <- local({
  env <- new.env(parent = emptyenv())
  env$threshold <- 400L
  env$appender <- .appender_stdout
  env
})

#' Emit a formatted log line when within the active threshold
#' @noRd
.log_emit <- function(level_name, level_num, msg) {
  if (level_num <= .centroidr_log$threshold) {
    ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    .centroidr_log$appender(sprintf("%s [%s] %s", level_name, ts, msg))
  }
  invisible(NULL)
}

#' @noRd
.log_error <- function(msg) .log_emit("ERROR", 200L, msg)

#' @noRd
.log_success <- function(msg) .log_emit("SUCCESS", 350L, msg)

#' @noRd
.log_info <- function(msg) .log_emit("INFO", 400L, msg)

#' @noRd
.log_trace <- function(msg) .log_emit("TRACE", 600L, msg)

#' Configure the logger for a centroiding run
#'
#' Raises the log threshold to TRACE and installs an appender that writes to
#' `filename` in `dir` while still echoing to the console, so the log records
#' the whole run.
#'
#' The appender is global, so `restore_logger()` puts the console appender back
#' once the run is over and the log file has been fully written.
#'
#' @param dir character(1). Directory for saving the log file.
#' @param filename character(1). Log file name. Default: "centroiding.log".
#' @return NULL
#' @noRd
setup_logger <- function(dir, filename = "centroiding.log") {
  .centroidr_log$threshold <- 600L
  .centroidr_log$appender <- .log_appender(file.path(dir, filename))
  invisible(NULL)
}

#' Return the logger to the console appender
#'
#' `setup_logger()` installs a process-wide appender that outlives the run, so
#' the logger is restored once the run is over. That keeps a finished run from
#' capturing messages that other code logs later on, and keeps the appender
#' from pointing at a directory that may since have been removed.
#'
#' @return NULL, invisibly.
#' @noRd
restore_logger <- function() {
  .centroidr_log$appender <- .appender_stdout
  .centroidr_log$threshold <- 400L
  invisible(NULL)
}

#' Build an appender that mirrors to the console and to a log file
#'
#' Writes to `stdout()` and appends to `file`, except that a log file which has
#' become unwritable is not allowed to break the caller. The failure is
#' reported once via `warning()` so it is not silently hidden.
#'
#' @param file character(1). Path of the log file.
#' @return function(lines). Appender callable with the lines to write.
#' @noRd
.log_appender <- function(file) {
  state <- new.env(parent = emptyenv())
  state$warned <- FALSE
  function(lines) {
    ## Console first, so the message is shown even if the file write fails.
    .appender_stdout(lines)
    tryCatch(
      suppressWarnings(cat(
        paste0(lines, "\n"),
        file = file,
        sep = "",
        append = TRUE
      )),
      error = function(e) {
        if (!state$warned) {
          state$warned <- TRUE
          warning(
            "CentroidR cannot write its log file '",
            file,
            "': ",
            conditionMessage(e),
            call. = FALSE
          )
        }
        NULL
      }
    )
  }
}

#' @noRd
.split_peak_group <- function(
  idx,
  int_raw,
  valley_ratio = 0.2,
  hws = 2L,
  baseline_subtract = FALSE
) {
  if (length(idx) < 3L) {
    return(list(idx))
  }
  ints <- .subtract_baseline(int_raw[idx], baseline_subtract)$ints
  maxima <- which(MsCoreUtils::localMaxima(ints, hws = hws))
  if (length(maxima) < 2L) {
    return(list(idx))
  }
  n_valleys <- length(maxima) - 1L
  v_locs <- vapply(
    seq_len(n_valleys),
    function(j) {
      left <- maxima[[j]]
      left + which.min(ints[left:maxima[[j + 1L]]]) - 1L
    },
    integer(1L)
  )
  v_vals <- ints[v_locs]
  split_at <- NA_integer_
  split_score <- Inf
  for (j in seq_len(n_valleys)) {
    v_val <- v_vals[[j]]
    ## 1D Morse-Smale topological basin barrier: pair saddle v_j with the
    ## highest maxima in its left and right basins bounded by any strictly
    ## deeper valley, so small noise ripples inside a valley do not mask two
    ## well-separated major peaks.
    k_left <- j - 1L
    while (k_left >= 1L && v_vals[[k_left]] >= v_val) {
      k_left <- k_left - 1L
    }
    left_max <- max(ints[maxima[(k_left + 1L):j]])

    k_right <- j + 1L
    while (k_right <= n_valleys && v_vals[[k_right]] >= v_val) {
      k_right <- k_right + 1L
    }
    right_max <- max(ints[maxima[(j + 1L):k_right]])

    peak_floor <- min(left_max, right_max)
    if (peak_floor <= 0) {
      next
    }
    score <- v_val / peak_floor
    if (score <= valley_ratio && score < split_score) {
      split_at <- v_locs[[j]]
      split_score <- score
    }
  }
  if (is.na(split_at)) {
    return(list(idx))
  }
  c(
    .split_peak_group(
      idx[seq_len(split_at)],
      int_raw,
      valley_ratio,
      hws,
      baseline_subtract
    ),
    .split_peak_group(
      idx[(split_at + 1L):length(idx)],
      int_raw,
      valley_ratio,
      hws,
      baseline_subtract
    )
  )
}

#' @noRd
.subtract_baseline <- function(ints, baseline_subtract = FALSE) {
  n <- length(ints)
  base_applied <- 0
  if (baseline_subtract && n >= 3L) {
    base_floor <- min(ints[1L], ints[n])
    if (is.finite(base_floor) && base_floor > 0 && base_floor < max(ints)) {
      ints <- pmax(0, ints - base_floor)
      base_applied <- base_floor
    }
  }
  list(ints = ints, base_applied = base_applied)
}

#' @noRd
.intensity_weights <- function(ints, exponent) {
  pmax(0, ints)^exponent
}

#' @noRd
.weighted_centroid <- function(
  mz,
  ints,
  exponent,
  baseline_subtract,
  mzFun
) {
  ints_adj <- .subtract_baseline(ints, baseline_subtract)$ints
  w <- .intensity_weights(ints_adj, exponent)
  w_sum <- sum(w)
  if (w_sum == 0) mzFun(mz) else sum(mz * w) / w_sum
}

#' @noRd
.fit_gaussian_peak <- function(
  mz,
  ints,
  exponent = 3,
  baseline_subtract = FALSE,
  mzFun = base::mean
) {
  n <- length(mz)
  if (n == 0L) {
    return(list(
      mz = NA_real_,
      amp = 0,
      apex = 0,
      sigma = 0,
      area = 0,
      valid = FALSE
    ))
  }
  bs <- .subtract_baseline(ints, baseline_subtract)
  ints_adj <- bs$ints
  base_applied <- bs$base_applied
  fallback_mz <- .weighted_centroid(mz, ints_adj, exponent, FALSE, mzFun)
  ## Without a valid fit the observed maximum is the peak height estimate.
  fallback_amp <- max(0, ints_adj)

  apex_i <- which.max(ints_adj)
  if (n >= 3L && length(apex_i) == 1L && ints_adj[apex_i] > 0) {
    core <- which(ints_adj >= 0.05 * ints_adj[apex_i] & ints_adj > 0)
    if (length(core) < 3L) {
      left_i <- max(1L, apex_i - 1L)
      right_i <- min(n, apex_i + 1L)
      core <- seq.int(left_i, right_i)
      core <- core[ints_adj[core] > 0]
    }
    if (length(core) >= 3L) {
      m_c <- mz[core]
      i_c <- ints_adj[core]
      m0 <- mz[apex_i]
      raw_x <- m_c - m0
      h <- max(abs(raw_x))
      if (is.finite(h) && h > 0) {
        x <- raw_x / h
        y <- log(i_c)
        ## Guo (2011): weights y^2 compensate the noise amplification of log(y).
        w <- (i_c / max(i_c))^2
        s0 <- sum(w)
        s1 <- sum(w * x)
        s2 <- sum(w * x^2)
        s3 <- sum(w * x^3)
        s4 <- sum(w * x^4)
        t0 <- sum(w * y)
        t1 <- sum(w * x * y)
        t2 <- sum(w * x^2 * y)

        m00 <- s2 * s4 - s3^2
        m01 <- s1 * s4 - s2 * s3
        m02 <- s1 * s3 - s2^2
        det_a <- s0 * m00 - s1 * m01 + s2 * m02
        ## x is scaled to [-1, 1] and w to (0, 1] with w >= 0.05^2 on the core,
        ## so det(A) of the 3x3 normal matrix is far above 1e-12 for distinct
        ## m/z; the threshold only rejects coincident m/z values.
        if (is.finite(det_a) && abs(det_a) > 1e-12) {
          k1 <- t1 * s4 - t2 * s3
          k2 <- s1 * t2 - s2 * t1
          c0 <- (t0 * m00 - s1 * k1 + s2 * (t1 * s3 - t2 * s2)) / det_a
          c1 <- (s0 * k1 - t0 * m01 + s2 * k2) / det_a
          c2 <- (s0 * (s2 * t2 - s3 * t1) - s1 * k2 + t0 * m02) / det_a
          if (is.finite(c2) && c2 < 0) {
            delta <- -c1 / (2 * c2) * h
            mz_est <- m0 + delta
            if (is.finite(mz_est) && mz_est >= min(m_c) && mz_est <= max(m_c)) {
              amp_est <- exp(c0 - c1^2 / (4 * c2))
              apex_est <- amp_est + base_applied
              sigma_est <- sqrt(-1 / (2 * c2)) * h
              area_est <- amp_est * sigma_est * sqrt(2 * pi)
              return(list(
                mz = mz_est,
                amp = amp_est,
                apex = apex_est,
                sigma = sigma_est,
                area = area_est,
                valid = TRUE
              ))
            }
          }
        }
      }
    }
  }
  list(
    mz = fallback_mz,
    amp = fallback_amp,
    apex = fallback_amp + base_applied,
    sigma = 0,
    area = .trapezoid_area(mz, ints_adj, baseline_subtract = FALSE),
    valid = FALSE
  )
}

#' @noRd
.trapezoid_area <- function(mz, ints, baseline_subtract = FALSE) {
  n <- length(mz)
  if (n == 0L) {
    return(0)
  }
  if (n == 1L) {
    return(max(0, ints[1L]))
  }
  ints_adj <- .subtract_baseline(ints, baseline_subtract)$ints
  ord <- order(mz)
  m_s <- mz[ord]
  i_s <- pmax(0, ints_adj[ord])
  area <- sum(0.5 * (i_s[-n] + i_s[-1L]) * diff(m_s))
  if (area <= 0 && any(i_s > 0)) max(i_s) else area
}

#' @noRd
.deconvolve_subpeaks <- function(
  segs,
  mz_raw,
  int_raw,
  exponent = 3,
  baseline_subtract = FALSE,
  mzFun = base::mean
) {
  k_n <- length(segs)
  fits <- lapply(segs, function(idx) {
    .fit_gaussian_peak(
      mz_raw[idx],
      int_raw[idx],
      exponent = exponent,
      baseline_subtract = baseline_subtract,
      mzFun = mzFun
    )
  })
  if (k_n < 2L) {
    for (k in seq_len(k_n)) {
      fits[[k]]$ints_corr <- int_raw[segs[[k]]]
    }
    return(fits)
  }
  all_grp <- unlist(segs, use.names = FALSE)
  mu0 <- vapply(fits, `[[`, numeric(1), "mz")
  amp0 <- vapply(fits, `[[`, numeric(1), "amp")
  sigmas <- vapply(fits, `[[`, numeric(1), "sigma")
  ## Only a valid log-quadratic fit defines a Gaussian tail; a sub-peak without
  ## one has no width estimate and subtracts nothing from its neighbors.
  has_tail <- vapply(fits, `[[`, logical(1), "valid")
  for (iter in 1:2) {
    for (k in seq_len(k_n)) {
      idx <- segs[[k]]
      ext_idx <- sort(unique(c(
        max(min(all_grp), min(idx) - 1L),
        idx,
        min(max(all_grp), max(idx) + 1L)
      )))
      m_sub <- mz_raw[ext_idx]
      i_corr <- int_raw[ext_idx]
      for (j in setdiff(which(has_tail), k)) {
        tail_j <- amp0[j] * exp(-0.5 * ((m_sub - mu0[j]) / sigmas[j])^2)
        i_corr <- pmax(0, i_corr - tail_j)
      }
      fit_k <- .fit_gaussian_peak(
        m_sub,
        i_corr,
        exponent = exponent,
        baseline_subtract = baseline_subtract,
        mzFun = mzFun
      )
      fit_k$ints_corr <- i_corr[match(idx, ext_idx)]
      mu0[k] <- fit_k$mz
      amp0[k] <- fit_k$amp
      sigmas[k] <- fit_k$sigma
      has_tail[k] <- fit_k$valid
      fits[[k]] <- fit_k
    }
  }
  fits
}

#' @noRd
.group_mz_domain <- function(
  mz_raw,
  tolerance = 0,
  ppm = 20,
  timeDomain = FALSE,
  domain_scaling = "legacy",
  mz_ref = 100
) {
  n <- length(mz_raw)
  if (n == 0L) {
    return(integer(0))
  }
  if (n == 1L) {
    return(1L)
  }
  domain_scaling <- match.arg(
    domain_scaling,
    c("legacy", "linear", "tof", "orbitrap", "fticr")
  )
  if (domain_scaling == "legacy") {
    mz_vals <- if (timeDomain) sqrt(mz_raw) else mz_raw
    mz_base <- if (timeDomain) min(mz_vals) else 1
    return(MsCoreUtils::group(
      x = mz_vals,
      tolerance = tolerance / mz_base,
      ppm = ppm
    ))
  }
  alpha <- switch(
    domain_scaling,
    linear = 0,
    tof = 0.5,
    orbitrap = 1.5,
    fticr = 2.0
  )
  ## Same rule as MsCoreUtils::group(), evaluated at the left point m of each
  ## gap: a new group starts when
  ## diff(mz) >= tolerance * (m / mz_ref)^alpha + sqrt(eps) + ppm * m / 1e6.
  ## For alpha = 0 this reproduces MsCoreUtils::group() bit for bit.
  m_left <- mz_raw[-n]
  tol_local <- tolerance *
    (m_left / mz_ref)^alpha +
    sqrt(.Machine$double.eps) +
    m_left * ppm / 1e6
  cumsum(c(1L, diff(mz_raw) >= tol_local))
}

#' @noRd
.peak_group_mzs <- function(
  peak_groups,
  mz_raw,
  int_raw,
  weighted,
  intensity_exponent,
  mzFun,
  centroid_method = "weighted",
  baseline_subtract = FALSE
) {
  if (!weighted || identical(centroid_method, "func")) {
    return(vapply(peak_groups, function(i) mzFun(mz_raw[i]), numeric(1)))
  }
  if (identical(centroid_method, "gaussian")) {
    return(vapply(
      peak_groups,
      function(i) {
        .fit_gaussian_peak(
          mz = mz_raw[i],
          ints = int_raw[i],
          exponent = intensity_exponent,
          baseline_subtract = baseline_subtract,
          mzFun = mzFun
        )$mz
      },
      numeric(1)
    ))
  }
  vapply(
    peak_groups,
    function(i) {
      .weighted_centroid(
        mz = mz_raw[i],
        ints = int_raw[i],
        exponent = intensity_exponent,
        baseline_subtract = baseline_subtract,
        mzFun = mzFun
      )
    },
    numeric(1)
  )
}

#' @noRd
.peak_group_intensities <- function(
  peak_groups,
  int_raw,
  intensityFun,
  mz_raw,
  intensity_method = "func",
  intensity_exponent = 3,
  baseline_subtract = FALSE
) {
  if (identical(intensity_method, "func")) {
    return(vapply(
      peak_groups,
      function(i) intensityFun(int_raw[i]),
      numeric(1)
    ))
  }
  vapply(
    peak_groups,
    function(i) {
      gate <- intensityFun(int_raw[i])
      if (gate <= 0) {
        return(0)
      }
      if (identical(intensity_method, "trapezoid")) {
        return(.trapezoid_area(
          mz_raw[i],
          int_raw[i],
          baseline_subtract = baseline_subtract
        ))
      }
      fit <- .fit_gaussian_peak(
        mz = mz_raw[i],
        ints = int_raw[i],
        exponent = intensity_exponent,
        baseline_subtract = baseline_subtract
      )
      if (identical(intensity_method, "gaussian_area")) {
        fit$area
      } else {
        fit$apex
      }
    },
    numeric(1)
  )
}

#' @noRd
.peak_group_metadata <- function(peak_groups, meta) {
  cols <- as.list(as.data.frame(meta, stringsAsFactors = FALSE))
  lapply(peak_groups, function(i) {
    list2DF(lapply(cols, function(col) {
      u <- unique(col[i])
      if (length(u) == 1L) u else NA
    }))
  })
}

#' @noRd
.peaks_combine <- function(
  x,
  ppm = 20,
  tolerance = 0,
  intensityFun = base::mean,
  mzFun = base::mean,
  weighted = TRUE,
  spectrumMsLevel,
  msLevel = spectrumMsLevel,
  timeDomain = FALSE,
  intensity_exponent = 3,
  centroid_method = "weighted",
  intensity_method = "func",
  deconvolve = FALSE,
  valley_ratio = 0.2,
  valley_hws = 2L,
  baseline_subtract = FALSE,
  domain_scaling = "legacy",
  mz_ref = 100,
  ...
) {
  if (!spectrumMsLevel %in% msLevel || !length(x)) {
    return(x)
  }
  mz_raw <- x[, "mz"]
  int_raw <- x[, "intensity"]
  grps <- .group_mz_domain(
    mz_raw = mz_raw,
    tolerance = tolerance,
    ppm = ppm,
    timeDomain = timeDomain,
    domain_scaling = domain_scaling,
    mz_ref = mz_ref
  )
  ## Nothing to combine when every m/z value landed in its own group.
  if (anyDuplicated(grps) == 0L) {
    return(x)
  }
  grp_idx <- split(seq_along(grps), grps)
  split_by_grp <- lapply(
    grp_idx,
    .split_peak_group,
    int_raw = int_raw,
    valley_ratio = valley_ratio,
    hws = valley_hws,
    baseline_subtract = baseline_subtract
  )
  peak_groups <- unlist(split_by_grp, recursive = FALSE, use.names = FALSE)
  peak_names <- as.character(seq_along(peak_groups))

  is_split <- if (deconvolve) {
    rep(lengths(split_by_grp) > 1L, lengths(split_by_grp))
  } else {
    logical(length(peak_groups))
  }
  unsplit_idx <- !is_split
  mzs <- numeric(length(peak_groups))
  ints <- numeric(length(peak_groups))
  if (any(unsplit_idx)) {
    mzs[unsplit_idx] <- .peak_group_mzs(
      peak_groups = peak_groups[unsplit_idx],
      mz_raw = mz_raw,
      int_raw = int_raw,
      weighted = weighted,
      intensity_exponent = intensity_exponent,
      mzFun = mzFun,
      centroid_method = centroid_method,
      baseline_subtract = baseline_subtract
    )
    ints[unsplit_idx] <- .peak_group_intensities(
      peak_groups = peak_groups[unsplit_idx],
      int_raw = int_raw,
      intensityFun = intensityFun,
      mz_raw = mz_raw,
      intensity_method = intensity_method,
      intensity_exponent = intensity_exponent,
      baseline_subtract = baseline_subtract
    )
  }
  if (any(is_split)) {
    dec_fits <- unlist(
      lapply(
        split_by_grp[lengths(split_by_grp) > 1L],
        .deconvolve_subpeaks,
        mz_raw = mz_raw,
        int_raw = int_raw,
        exponent = intensity_exponent,
        baseline_subtract = baseline_subtract,
        mzFun = mzFun
      ),
      recursive = FALSE
    )
    split_pos <- which(is_split)
    mzs[split_pos] <- vapply(
      seq_along(split_pos),
      function(j) {
        idx <- peak_groups[[split_pos[j]]]
        if (!weighted || identical(centroid_method, "func")) {
          mzFun(mz_raw[idx])
        } else if (identical(centroid_method, "gaussian")) {
          dec_fits[[j]]$mz
        } else {
          .weighted_centroid(
            mz = mz_raw[idx],
            ints = dec_fits[[j]]$ints_corr,
            exponent = intensity_exponent,
            baseline_subtract = baseline_subtract,
            mzFun = mzFun
          )
        }
      },
      numeric(1)
    )
    ints[split_pos] <- vapply(
      seq_along(split_pos),
      function(j) {
        idx <- peak_groups[[split_pos[j]]]
        if (intensityFun(int_raw[idx]) <= 0) {
          return(0)
        }
        ints_j <- dec_fits[[j]]$ints_corr
        if (identical(intensity_method, "gaussian_area")) {
          dec_fits[[j]]$area
        } else if (identical(intensity_method, "gaussian_apex")) {
          dec_fits[[j]]$apex
        } else if (identical(intensity_method, "trapezoid")) {
          .trapezoid_area(mz_raw[idx], ints_j, baseline_subtract)
        } else {
          intensityFun(ints_j)
        }
      },
      numeric(1)
    )
  }
  names(mzs) <- peak_names
  names(ints) <- peak_names

  if (ncol(x) > 2L) {
    meta <- x[, !colnames(x) %in% c("mz", "intensity"), drop = FALSE]
    meta_final <- do.call(rbind, .peak_group_metadata(peak_groups, meta))
    rownames(meta_final) <- peak_names
    cbind(mz = mzs, intensity = ints, meta_final)
  } else {
    cbind(mz = mzs, intensity = ints)
  }
}

#' mzML `run/@id` from a file name
#'
#' `run/@id` is `xs:ID`, i.e. an XML NCName. Characters outside
#' `[A-Za-z0-9._-]` become `_`, and `_` is prepended unless the name starts
#' with a letter or `_`. The result needs no XML escaping.
#'
#' @param x character(1). File name.
#' @return character(1). NCName.
#' @noRd
.run_id <- function(x) {
  x <- gsub("[^A-Za-z0-9._-]", "_", x, perl = TRUE)
  if (grepl("^[A-Za-z_]", x)) x else paste0("_", x)
}

#' @noRd
.replace_file <- function(from, to) {
  if (!file.rename(from, to)) {
    stop("Failed to move exported file from ", from, " to ", to)
  }
}

#' Add a byte shift to indexedmzML `<offset>` and `<indexListOffset>` values
#'
#' @param lines character. Lines of an indexedmzML file.
#' @param shift numeric(1). Bytes to add to every offset.
#' @return character. `lines` with shifted offsets.
#' @noRd
.shift_index_offsets <- function(lines, shift) {
  for (re in c(
    "^(\\s*<offset [^>]*>)([0-9]+)(</offset>.*)$",
    "^(\\s*<indexListOffset>)([0-9]+)(</indexListOffset>.*)$"
  )) {
    i <- grep(re, lines, perl = TRUE, useBytes = TRUE)
    lines[i] <- paste0(
      sub(re, "\\1", lines[i], perl = TRUE, useBytes = TRUE),
      sprintf(
        "%.0f",
        as.numeric(sub(re, "\\2", lines[i], perl = TRUE)) + shift
      ),
      sub(re, "\\3", lines[i], perl = TRUE, useBytes = TRUE)
    )
  }
  lines
}

#' Detect the line ending of a text file (`"\r\n"` or `"\n"`)
#' @noRd
.detect_eol <- function(path) {
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  buf <- readBin(con, what = "raw", n = 4096L)
  lf <- which(buf == as.raw(0x0a))
  if (
    length(lf) > 0L && lf[[1L]] > 1L && buf[[lf[[1L]] - 1L]] == as.raw(0x0d)
  ) {
    "\r\n"
  } else {
    "\n"
  }
}

#' Stream-rewrite an mzML file written by mzR
#'
#' Replaces `value="nan"` with the `xs:double` literal `value="NaN"` (same byte
#' length) and the `<run id="Experiment_1"` placeholder with `run_attr`. The
#' run element precedes every indexed element, so every indexedmzML byte offset
#' moves by the byte length difference of the run id; `.shift_index_offsets()`
#' applies it. Streams in binary mode preserving the input line endings so byte
#' offsets and `<fileChecksum>` remain exact on both LF and CRLF files.
#'
#' @return numeric(1), invisibly. Byte length of the output up to the end of
#'   the `<fileChecksum>` open tag, or `NA` if the file has none.
#' @noRd
.rewrite_xml_stream <- function(in_path, out_path, run_attr) {
  run_placeholder <- '<run id="Experiment_1"'
  run_shift <- nchar(run_attr, type = "bytes") -
    nchar(run_placeholder, type = "bytes")
  eol <- .detect_eol(in_path)
  eol_bytes <- nchar(eol, type = "bytes")
  shift <- 0
  bytes_out <- 0
  checksum_end <- NA_real_
  checksum_tag <- "<fileChecksum>"
  con_in <- file(in_path, open = "rb")
  on.exit(close(con_in), add = TRUE)
  con_out <- file(out_path, open = "wb")
  on.exit(close(con_out), add = TRUE)
  repeat {
    chunk <- readLines(con_in, n = 65536L, warn = FALSE)
    if (length(chunk) == 0L) {
      break
    }
    chunk <- gsub(
      pattern = 'value="nan"',
      replacement = 'value="NaN"',
      x = chunk,
      fixed = TRUE,
      useBytes = TRUE
    )
    run_line <- grepl(run_placeholder, chunk, fixed = TRUE, useBytes = TRUE)
    if (any(run_line)) {
      chunk <- gsub(
        pattern = run_placeholder,
        replacement = run_attr,
        x = chunk,
        fixed = TRUE,
        useBytes = TRUE
      )
      shift <- shift + sum(run_line) * run_shift
    }
    if (shift != 0) {
      chunk <- .shift_index_offsets(chunk, shift)
    }
    tag_line <- grep(checksum_tag, chunk, fixed = TRUE, useBytes = TRUE)
    line_bytes <- nchar(chunk, type = "bytes") + eol_bytes
    if (length(tag_line) > 0L) {
      i <- tag_line[[1L]]
      checksum_end <- bytes_out +
        sum(line_bytes[seq_len(i - 1L)]) +
        as.numeric(regexpr(
          checksum_tag,
          chunk[[i]],
          fixed = TRUE,
          useBytes = TRUE
        )) +
        nchar(checksum_tag, type = "bytes") -
        1
    }
    bytes_out <- bytes_out + sum(line_bytes)
    writeLines(chunk, con_out, sep = eol, useBytes = TRUE)
  }
  invisible(checksum_end)
}

#' Write the indexedmzML SHA-1 file checksum
#'
#' indexedmzML 1.1.2: `<fileChecksum>` holds the SHA-1 of the file from its
#' first byte to the end of the `<fileChecksum>` open tag. The 40 hex digits
#' that follow the tag are overwritten in place.
#'
#' @param path character(1). indexedmzML file.
#' @param checksum_end numeric(1). Byte length up to the end of the open tag.
#' @return NULL, invisibly.
#' @noRd
.write_file_checksum <- function(path, checksum_end) {
  sha1 <- digest::digest(
    path,
    algo = "sha1",
    file = TRUE,
    length = checksum_end
  )
  con <- file(path, open = "r+b")
  on.exit(close(con), add = TRUE)
  seek(con, where = checksum_end, rw = "write")
  writeBin(charToRaw(sha1), con)
  invisible(NULL)
}

#' @noRd
.fix_xml <- function(file_path) {
  temp_file <- tempfile(tmpdir = dirname(file_path))
  on.exit(unlink(temp_file), add = TRUE)
  run_attr <- sprintf('<run id="%s"', .run_id(basename(file_path)))
  checksum_end <- .rewrite_xml_stream(file_path, temp_file, run_attr)
  if (!is.na(checksum_end)) {
    .write_file_checksum(temp_file, checksum_end)
  }
  .replace_file(temp_file, file_path)
}

#' Restore spectra emptied by centroiding and set the centroided flag
#'
#' Spectra without any peak after centroiding get their input points with
#' intensity > 0 back and keep their input `centroided` flag (they are still
#' profile data); all other spectra are flagged `centroided = TRUE`.
#'
#' @param original Spectra. Input spectra.
#' @param processed Spectra. Centroided spectra.
#' @param order_map integer. Index in `original` of each `processed` spectrum.
#' @return Spectra. `processed` with restored peaks and flags.
#' @noRd
.keep_empty <- function(original, processed, order_map = seq_along(processed)) {
  processed_peaks <- Spectra::peaksData(processed)
  if (length(order_map) != length(processed_peaks)) {
    stop(
      "order_map must have one entry per processed spectrum, got ",
      length(order_map),
      " and ",
      length(processed_peaks),
      "."
    )
  }
  is_empty <- lengths(processed_peaks) == 0L
  centroided <- rep(TRUE, length(processed_peaks))
  if (any(is_empty)) {
    .log_trace(
      paste0("Restoring ", sum(is_empty), " empty spectra to original")
    )
    empty_indices <- which(is_empty)
    orig_subset <- original[order_map[empty_indices]]
    processed@backend@peaksData[empty_indices] <- lapply(
      Spectra::peaksData(orig_subset),
      function(pk) pk[which(pk[, "intensity"] > 0), , drop = FALSE]
    )
    centroided[empty_indices] <- Spectra::centroided(orig_subset)
  }
  processed@backend@spectraData$centroided <- centroided
  processed
}

#' @noRd
.process_spectra <- function(
  spectra,
  mz_tol_da_ms1,
  mz_tol_da_ms2,
  mz_tol_ppm_ms1,
  mz_tol_ppm_ms2,
  custom_int_fun_ms1,
  custom_int_fun_ms2,
  mz_fun_ms1,
  mz_fun_ms2,
  mz_weighted,
  time_domain,
  intensity_exponent = 3,
  centroid_method = "weighted",
  intensity_method = "func",
  deconvolve = FALSE,
  valley_ratio = 0.2,
  valley_hws = 2L,
  baseline_subtract = FALSE,
  domain_scaling = "legacy",
  mz_ref = 100
) {
  ## Record input indices per level so empty MS1/MS2 restoration maps back to
  ## the right scan and non-MS1/MS2 levels (e.g. MS3) keep original order.
  ms_levels <- Spectra::msLevel(spectra)
  idx_1 <- which(!is.na(ms_levels) & ms_levels == 1L)
  idx_2 <- which(!is.na(ms_levels) & ms_levels == 2L)
  other_idx <- which(is.na(ms_levels) | !(ms_levels %in% c(1L, 2L)))
  order_map <- c(idx_1, idx_2)
  serial_param <- BiocParallel::SerialParam()

  process_level <- function(lvl, tol_da, tol_ppm, int_fun, mz_fun) {
    spectra |>
      Spectra::filterMsLevel(lvl) |>
      Spectra::addProcessing(
        .peaks_combine,
        tolerance = tol_da,
        ppm = tol_ppm,
        intensityFun = int_fun,
        mzFun = mz_fun,
        weighted = mz_weighted,
        timeDomain = time_domain,
        intensity_exponent = intensity_exponent,
        centroid_method = centroid_method,
        intensity_method = intensity_method,
        deconvolve = deconvolve,
        valley_ratio = valley_ratio,
        valley_hws = valley_hws,
        baseline_subtract = baseline_subtract,
        domain_scaling = domain_scaling,
        mz_ref = mz_ref,
        msLevel. = lvl
      ) |>
      Spectra::filterIntensity(intensity = c(.Machine$double.eps, Inf)) |>
      Spectra::applyProcessing(BPPARAM = serial_param)
  }

  centroided_1 <- process_level(
    1L,
    mz_tol_da_ms1,
    mz_tol_ppm_ms1,
    custom_int_fun_ms1,
    mz_fun_ms1
  )
  centroided_2 <- process_level(
    2L,
    mz_tol_da_ms2,
    mz_tol_ppm_ms2,
    custom_int_fun_ms2,
    mz_fun_ms2
  )
  centroided <- Spectra::concatenateSpectra(centroided_1, centroided_2)
  res <- .keep_empty(spectra, centroided, order_map)
  full_order <- c(order_map, other_idx)
  if (length(other_idx) > 0L) {
    res <- Spectra::concatenateSpectra(res, spectra[other_idx])
  }
  if (is.unsorted(full_order)) {
    res <- res[order(full_order)]
  }
  res
}

#' @noRd
.process_spectra_batches <- function(
  spectra,
  outf,
  outd,
  min_datapoints_ms1,
  min_datapoints_ms2,
  mz_tol_da_ms1,
  mz_tol_da_ms2,
  mz_tol_ppm_ms1,
  mz_tol_ppm_ms2,
  mz_fun_ms1,
  mz_fun_ms2,
  int_fun_ms1,
  int_fun_ms2,
  mz_weighted,
  time_domain,
  intensity_exponent,
  centroid_method = "weighted",
  intensity_method = "func",
  deconvolve = FALSE,
  valley_ratio = 0.2,
  valley_hws = 2L,
  baseline_subtract = FALSE,
  domain_scaling = "legacy",
  mz_ref = 100,
  batch_size = 4096L
) {
  if (identical(.centroidr_log$appender, .appender_stdout)) {
    setup_logger(dir = outd)
    on.exit(restore_logger(), add = TRUE)
  }
  make_int_fun <- function(int_fun, min_datapoints) {
    function(intensities) {
      if (sum(intensities > 0, na.rm = TRUE) >= min_datapoints) {
        int_fun(intensities)
      } else {
        0
      }
    }
  }
  custom_int_fun_ms1 <- make_int_fun(int_fun_ms1, min_datapoints_ms1)
  custom_int_fun_ms2 <- make_int_fun(int_fun_ms2, min_datapoints_ms2)
  ## seq() below is only well defined for a non-empty input, and there is no
  ## work to do for an empty file anyway. Fail with a readable reason rather
  ## than letting seq() report an unrelated "wrong sign in 'by' argument".
  if (length(spectra) == 0L) {
    stop("Input contains no spectra to centroid.")
  }
  batch_starts <- seq(1L, length(spectra), by = batch_size)
  tmp_batch_dir <- tempfile(pattern = "tmp_", tmpdir = outd)
  dir.create(tmp_batch_dir, recursive = TRUE)
  on.exit(unlink(tmp_batch_dir, recursive = TRUE), add = TRUE)
  serial_param <- BiocParallel::SerialParam()
  temp_files <- vapply(
    seq_along(batch_starts),
    function(i) {
      start_idx <- batch_starts[[i]]
      idx <- start_idx:min(start_idx + batch_size - 1L, length(spectra))
      sp_batch <- spectra[idx] |>
        Spectra::setBackend(Spectra::MsBackendMemory(), BPPARAM = serial_param)
      .log_trace(
        paste0("Processing batch ", i, " / ", length(batch_starts))
      )
      result <- .process_spectra(
        spectra = sp_batch,
        mz_tol_da_ms1 = mz_tol_da_ms1,
        mz_tol_da_ms2 = mz_tol_da_ms2,
        mz_tol_ppm_ms1 = mz_tol_ppm_ms1,
        mz_tol_ppm_ms2 = mz_tol_ppm_ms2,
        custom_int_fun_ms1 = custom_int_fun_ms1,
        custom_int_fun_ms2 = custom_int_fun_ms2,
        mz_fun_ms1 = mz_fun_ms1,
        mz_fun_ms2 = mz_fun_ms2,
        mz_weighted = mz_weighted,
        time_domain = time_domain,
        intensity_exponent = intensity_exponent,
        centroid_method = centroid_method,
        intensity_method = intensity_method,
        deconvolve = deconvolve,
        valley_ratio = valley_ratio,
        valley_hws = valley_hws,
        baseline_subtract = baseline_subtract,
        domain_scaling = domain_scaling,
        mz_ref = mz_ref
      )
      temp_file <- tempfile(
        pattern = "centroid_",
        fileext = ".mzML",
        tmpdir = tmp_batch_dir
      )
      Spectra::export(
        result,
        file = temp_file,
        backend = Spectra::MsBackendMzR(),
        BPPARAM = serial_param
      )
      temp_file
    },
    character(1)
  )
  ## Export/rename within `outd` keeps publish atomic; 1-batch runs move the
  ## already-exported batch file directly without re-reading and re-exporting.
  if (length(temp_files) > 1L) {
    .log_trace("Concatenating all processed batches")
    sp_cen <- Spectra::Spectra(
      temp_files,
      backend = Spectra::MsBackendMzR(),
      BPPARAM = serial_param
    )
    tmp_outf <- tempfile(
      pattern = "centroid_",
      tmpdir = tmp_batch_dir,
      fileext = ".mzML"
    )
    .log_trace(paste0("Exporting: ", basename(outf)))
    Spectra::export(
      sp_cen,
      file = tmp_outf,
      backend = Spectra::MsBackendMzR(),
      BPPARAM = serial_param
    )
    rm(sp_cen)
  } else {
    .log_trace(paste0("Exporting: ", basename(outf)))
    tmp_outf <- temp_files[[1L]]
  }
  .replace_file(tmp_outf, outf)
  .log_trace(paste0("Exported: ", basename(outf)))
  .log_trace(paste0("Making a few fixes inside mzML: ", basename(outf)))
  .fix_xml(outf)
  .log_trace(paste0("Made fixes inside mzML: ", basename(outf)))
  .log_success(paste0("Successfully centroided: ", basename(outf)))
  TRUE
}
