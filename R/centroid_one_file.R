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
#'   between adjacent profile points of one peak group (MS1): about 1.5 times
#'   the profile point spacing at `mz_ref`. See `domain_scaling` for how it is
#'   applied. Default: 0.0025.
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
#'   (see Details). Ignored for all other `domain_scaling` values, including
#'   the default `"tof"`. Default: TRUE.
#' @param intensity_exponent numeric(1), \eqn{\ge 0}. Exponent \eqn{p} of the
#'   intensity weights \eqn{w_i = I_i^p} of the power-weighted mean
#'   (`centroid_method = "weighted"`, and its fallback in `"gaussian"`).
#'   Default: 3.
#' @param centroid_method character(1). m/z estimator when `mz_weighted =
#'   TRUE`: `"weighted"` (power-weighted mean \eqn{\sum w_i m_i / \sum w_i}),
#'   `"gaussian"` (least-squares fit of \eqn{\ln I = c_0 + c_1 x + c_2 x^2}
#'   with weights \eqn{I^2} to the points with at least 5% of the
#'   apex intensity, Caruana et al. 1986, Guo 2011). With fewer than three
#'   such points, the fit uses the apex and its two immediate neighbors if
#'   all three are positive. It falls back to `"weighted"` when fewer than
#'   three points remain, \eqn{c_2 \ge 0}, or the vertex lies
#'   outside the fitted points. The third option, `"func"`, uses `mz_fun_ms*`. Default:
#'   `"weighted"`.
#' @param intensity_method character(1). Peak abundance estimator: `"func"`
#'   (`int_fun_ms*`, default), `"gaussian_apex"` (fitted apex height
#'   \eqn{A = \exp(c_0 - c_1^2 / 4 c_2)} plus subtracted baseline; observed
#'   maximum without a valid fit), `"gaussian_area"` (\eqn{A \sigma
#'   \sqrt{2\pi}}, intensity times m/z; trapezoidal area without a valid fit, or if the points hold
#'   less than 80% of the fitted area, as for overlapping peaks fitted as one
#'   and for flat noise),
#'   or `"trapezoid"` (trapezoidal integral over m/z, intensity times m/z).
#'   `"gaussian_area"` implies `deconvolve = TRUE`, because the area of a
#'   Gaussian fitted to a sub-peak that still holds its neighbors' tails is
#'   too large.
#'   A group of a single point spans no m/z width: its area is zero and it is
#'   dropped by `"gaussian_area"` and `"trapezoid"`.
#' @param deconvolve logical(1). If `TRUE`, sub-peaks of a split group are
#'   refitted after subtracting the Gaussian tails
#'   \eqn{A_j \exp(-(m - \mu_j)^2 / 2\sigma_j^2)} of the other sub-peaks
#'   that have a valid fit (Gauss-Seidel sweeps repeated until m/z and
#'   amplitudes are stable). `"trapezoid"` then integrates what remains of the
#'   whole split group, except inside sub-peaks without a valid fit.
#'   Default: FALSE.
#' @param valley_ratio numeric(1) in `[0, 1]`. A group is split at the valley
#'   minimizing \eqn{v / \min(h_l, h_r)} if that ratio is at most
#'   `valley_ratio`, where \eqn{v} is the valley intensity and \eqn{h_l},
#'   \eqn{h_r} are the highest maxima on each side up to the next deeper
#'   valley. Default: 0.2.
#' @param valley_hws integer(1). Half-window size of the local maxima search
#'   (`MsCoreUtils::localMaxima()`) used for valley splitting. Must be
#'   at least 1. Maxima separated by at most `valley_hws` profile points are
#'   never split, even when tied in intensity. Default: 2L.
#' @param baseline_subtract logical(1). If `TRUE`, the smaller of the two edge
#'   intensities of a parent group (if positive and below the group maximum)
#'   is subtracted once before valley splitting and estimation. Reported
#'   heights include it again: `"gaussian_apex"` is the fitted amplitude plus
#'   the baseline, and `"func"` applies `int_fun_ms*` to the raw intensities
#'   (to the tail-corrected intensities plus the baseline when a split group
#'   is deconvolved). `"gaussian_area"` and `"trapezoid"` report the area
#'   above the baseline. `min_datapoints_ms*` always counts positive raw
#'   intensities. Default: FALSE.
#' @param domain_scaling character(1). Grouping tolerance model. A new group
#'   starts where adjacent profile points at \eqn{m < m'} satisfy
#'   \eqn{m' - m \ge \delta(m)}:
#'   `"tof"` (default), `"orbitrap"`, `"fticr"`:
#'   \eqn{\delta = t (m / m_{ref})^\alpha + 10^{-6} p\,m} with
#'   \eqn{\alpha = 1/2, 3/2, 2} (constant sampling interval in flight time,
#'   \eqn{m \propto t^2}; in Orbitrap frequency, \eqn{m \propto f^{-2}}; in
#'   cyclotron frequency, \eqn{m \propto f^{-1}});
#'   `"linear"`: \eqn{\delta = t + 10^{-6} p\,m} (identical to
#'   `MsCoreUtils::group()` on m/z);
#'   `"legacy"`: `MsCoreUtils::group()` on \eqn{\sqrt{m}} with absolute
#'   tolerance \eqn{t / \sqrt{m_{min}}} if `time_domain = TRUE`, else
#'   `"linear"`. \eqn{t} is `mz_tol_da_ms*`, \eqn{p} is `mz_tol_ppm_ms*`,
#'   \eqn{m_{ref}} is `mz_ref`, \eqn{m_{min}} is the lowest m/z of the
#'   spectrum.
#' @param mz_ref numeric(1), > 0. Reference m/z at which `mz_tol_da_*` applies
#'   unscaled for `domain_scaling` `"tof"`, `"orbitrap"`, or `"fticr"`.
#'   Default: 100.
#' @param batch_size integer(1). Maximum number of spectra processed per memory
#'   batch. Must be at least 1. Default: 4096L.
#'
#' @return logical(1). `TRUE` if the file was centroided or its output already
#'   existed; `FALSE` if the input is missing, the output path equals the input
#'   path, or centroiding failed. Invalid arguments raise an error.
#'
#' @details
#' MS1 and MS2 spectra are processed separately with their own tolerances so
#' the two levels can be tuned independently. Spectra of any other `msLevel`
#' (such as MS3+) and spectra already flagged `centroided = TRUE` in the input
#' keep their peaks unchanged. The order of spectra is kept.
#'
#' Within a spectrum, adjacent profile points are grouped by the tolerance
#' model of `domain_scaling`. Each group is then split recursively at valleys
#' (`valley_ratio`, `valley_hws`, `baseline_subtract`), and each resulting peak
#' is reduced to one m/z (`mz_weighted`, `centroid_method`) and one intensity
#' (`intensity_method`), optionally after tail subtraction (`deconvolve`).
#'
#' Adjacent points are grouped while their distance stays below the tolerance.
#' The comparison includes a rounding allowance of `sqrt(.Machine$double.eps)`.
#' To separate peaks across one missing point, aim for a total tolerance
#' (absolute plus ppm) of about 1.5 times the point spacing at `mz_ref`.
#' Recommended analyzer presets for `domain_scaling` and `mz_ref`:
#' - **TOF** (default): `domain_scaling = "tof"`, `mz_ref = 100`
#' - **Orbitrap**: `domain_scaling = "orbitrap"`, `mz_ref = 200`
#' - **FT-ICR**: `domain_scaling = "fticr"`, `mz_ref = 400`
#' - **Constant m/z spacing**: `domain_scaling = "linear"`
#' - **Backward compatibility (0.0.0.9004)**: `domain_scaling = "legacy"`
#'
#' With `domain_scaling = "legacy"` and `time_domain = TRUE`, the tolerance is
#' applied to \eqn{\sqrt{m}}. Since \eqn{d\sqrt{m} = dm / (2\sqrt{m})}, the
#' effective m/z tolerance is
#' \eqn{\delta(m) \approx 2 t \sqrt{m / m_{min}} + 2 \cdot 10^{-6} p\,m}:
#' twice the nominal values at \eqn{m_{min}}, and dependent on the lowest m/z
#' of each spectrum. With `t = 0.0025` and `p = 5` this is 0.006 at m/z 100 in
#' a spectrum starting at m/z 100, and 0.024 at m/z 900 in the same spectrum.
#'
#' A group is reduced only when it holds at least `min_datapoints_ms*` points
#' of intensity > 0; otherwise it is dropped. Spectra left without any peak
#' stay in the output as empty spectra, so no spectrum is lost. Every processed
#' MS1 and MS2 spectrum is flagged `centroided = TRUE`.
#'
#' The output path is `sub(pattern, replacement, file)`.
#'
#' The exported file is an indexedmzML whose `<run id>` is the output file name
#' (characters not allowed in an XML NCName replaced by `_`),
#' with byte offsets and SHA-1 `<fileChecksum>` recomputed after the rename.
#' When at least one spectrum was centroided, its `<dataProcessingList>` records
#' peak picking (`MS:1000035`) as a processing method of the `Spectra` software.
#' Source files, instrument, software, and earlier data processing are copied
#' from the input, except from a file written by mzR. Activation parameters
#' (such as the dissociation method) and total ion current are those of the
#' input spectrum; if it has no total ion current, the sum of the reported
#' intensities is written. Base peak values describe the reported peaks. Areas
#' are written without an intensity unit, as the PSI-MS vocabulary has none for
#' them. Chromatograms are not carried over.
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
#' @seealso [Spectra::Spectra()]
#' @export
#' @author Johannes Rainer, Adriano Rutz
#' @examples
#' tmp_dir <- tempfile("centroidr_ex_")
#' dir.create(tmp_dir)
#' in_file <- file.path(tmp_dir, "profile.mzML")
#' sp <- Spectra::Spectra(data.frame(
#'   msLevel = 1L,
#'   polarity = 1L,
#'   rtime = 1,
#'   mz = I(list(c(100.000, 100.001, 100.002, 100.003, 100.004))),
#'   intensity = I(list(c(10, 40, 100, 40, 10)))
#' ))
#' Spectra::export(sp, backend = Spectra::MsBackendMzR(), file = in_file)
#' centroid_one_file(
#'   file = in_file,
#'   pattern = "\\.mzML$",
#'   replacement = "_centroided.mzML"
#' )
#' unlink(tmp_dir, recursive = TRUE)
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
  domain_scaling = c("tof", "orbitrap", "fticr", "linear", "legacy"),
  mz_ref = 100,
  batch_size = 4096L
) {
  cfg <- .validate_centroid_args(
    file = file,
    pattern = pattern,
    replacement = replacement,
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
    mz_ref = mz_ref,
    batch_size = batch_size
  )

  outf <- sub(
    pattern = cfg$pattern,
    replacement = cfg$replacement,
    x = cfg$file
  )
  outd <- dirname(outf)

  # Start the provenance log before .check_io_paths() when using the default
  # logger and an existing output directory, so path errors/skips reach the
  # log file without clobbering a caller-installed logger.
  old_log <- NULL
  log_ready <- FALSE
  if (
    .is_default_logger() &&
      nzchar(outf) &&
      !dir.exists(outf) &&
      dir.exists(outd)
  ) {
    old_log <- setup_logger(dir = outd)
    ## Restore the prior logger on exit (after any error handler logs).
    on.exit(restore_logger(old_log), add = TRUE)
    log_ready <- TRUE
  }
  path_status <- .check_io_paths(cfg$file, outf)
  if (!path_status$ok || path_status$skip) {
    return(path_status$ok)
  }
  .ensure_dir(outd)
  if (!log_ready) {
    old_log <- setup_logger(dir = outd)
    on.exit(restore_logger(old_log), add = TRUE)
  }
  .log_run_config(cfg)

  tryCatch(
    {
      .log_trace(paste0(
        "Starting centroiding process for: ",
        basename(cfg$file)
      ))
      sp <- cfg$file |>
        Spectra::Spectra(
          backend = Spectra::MsBackendMzR(),
          BPPARAM = BiocParallel::SerialParam()
        ) |>
        Spectra::dropNaSpectraVariables() |>
        .ensure_required_spectra_vars()
      .process_spectra_batches(
        spectra = sp,
        outf = outf,
        outd = outd,
        cfg = cfg
      )
    },
    error = function(e) {
      .log_error(
        paste0(
          "Error processing ",
          basename(cfg$file),
          ": ",
          conditionMessage(e)
        )
      )
      FALSE
    }
  )
}

#' Create a directory recursively if it does not already exist
#' @noRd
.ensure_dir <- function(path) {
  if (!dir.exists(path)) {
    dir.create(path = path, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(path)) {
      stop("Failed to create directory: ", path, call. = FALSE)
    }
  }
  invisible(path)
}

#' Validate input/output paths before starting centroiding
#' @noRd
.check_io_paths <- function(in_file, out_file) {
  if (!file.exists(in_file) || dir.exists(in_file)) {
    .log_error(paste0(
      "Input file does not exist or is a directory: ",
      in_file
    ))
    return(list(ok = FALSE, skip = FALSE))
  }
  if (!nzchar(out_file) || dir.exists(out_file)) {
    .log_error(paste0("Output path is empty or a directory: ", out_file))
    return(list(ok = FALSE, skip = FALSE))
  }
  if (
    identical(
      normalizePath(out_file, mustWork = FALSE),
      normalizePath(in_file, mustWork = FALSE)
    )
  ) {
    .log_error(paste0(
      "Output path resolves to input file (pattern did not change path): ",
      in_file
    ))
    return(list(ok = FALSE, skip = FALSE))
  }
  if (file.exists(out_file)) {
    .log_info(paste0("Skipping. Output file already exists: ", out_file))
    return(list(ok = TRUE, skip = TRUE))
  }
  list(ok = TRUE, skip = FALSE)
}

#' @noRd
.log_run_config <- function(cfg) {
  .log_info(paste0("Processing mzML file: ", cfg$file))
  params <- .format_run_params(cfg)
  for (param_name in names(params)) {
    .log_info(paste0(param_name, " : ", params[[param_name]]))
  }
  invisible(NULL)
}

#' @noRd
.ensure_required_spectra_vars <- function(sp) {
  ## MsBackendMzR export requires these spectra variables.
  req_cols <- list(
    polarity = -1L,
    basePeakIntensity = NA_real_,
    collisionEnergy = NA_real_,
    electronBeamEnergy = NA_real_,
    isolationWindowLowerOffset = NA_real_,
    isolationWindowUpperOffset = NA_real_
  )
  existing_cols <- colnames(sp@backend@spectraData)
  n_rows <- nrow(sp@backend@spectraData)
  for (col_name in names(req_cols)) {
    if (!col_name %in% existing_cols) {
      sp@backend@spectraData[[col_name]] <- rep(req_cols[[col_name]], n_rows)
    }
  }
  sp
}
