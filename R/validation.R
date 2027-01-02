#' Check whether `x` is a non-missing scalar character string
#' @noRd
.is_scalar_chr <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x)
}

#' Check whether `x` is a finite whole number in `[1, .Machine$integer.max]`
#' @noRd
.is_pos_int <- function(x) {
  ## A count of data points: whole and >= 1. NA and Inf fail (Inf %% 1 is NaN).
  is.numeric(x) &&
    length(x) == 1L &&
    isTRUE(x >= 1 && x <= .Machine$integer.max && x %% 1 == 0)
}

#' Check whether `x` is a finite non-negative numeric scalar
#' @noRd
.is_nonneg_num <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0
}

#' Check whether `x` is a non-missing scalar logical flag
#' @noRd
.is_flag <- function(x) {
  is.logical(x) && length(x) == 1L && !is.na(x)
}

#' Check whether `f` is one of the standard identity-on-singleton m/z functions
#' @noRd
.is_std_mz_fun <- function(f) {
  identical(f, base::mean) ||
    identical(f, stats::median) ||
    identical(f, base::max) ||
    identical(f, base::min)
}

#' Construct a precomputed S3 kernel configuration from a validated config list
#'
#' Separates validation-time metadata from the hot per-spectrum centroiding
#' loop by precomputing the domain-scaling exponent \eqn{\alpha}, estimator
#' dispatch flags, and per-MS-level structs (`ms1`, `ms2`). Keeps
#' `.default_centroid_cfg()` itself as a plain unclassed list.
#'
#' @param cfg list. Validated or default configuration list.
#' @param custom_int_fun_ms1 function or NULL. Optional wrapped MS1 intensity
#'   gate function overriding `cfg$int_fun_ms1`.
#' @param custom_int_fun_ms2 function or NULL. Optional wrapped MS2 intensity
#'   gate function overriding `cfg$int_fun_ms2`.
#' @return S3 object of class `"centroidr_kernel_cfg"`.
#' @noRd
new_centroidr_kernel_cfg <- function(
  cfg,
  custom_int_fun_ms1 = NULL,
  custom_int_fun_ms2 = NULL
) {
  alpha <- switch(
    cfg$domain_scaling,
    linear = 0,
    tof = 0.5,
    orbitrap = 1.5,
    fticr = 2.0,
    legacy = NA_real_
  )
  int_ms1 <- custom_int_fun_ms1 %||% cfg$int_fun_ms1
  int_ms2 <- custom_int_fun_ms2 %||% cfg$int_fun_ms2
  base_ms1 <- attr(int_ms1, "centroidr_base_fun") %||% int_ms1
  base_ms2 <- attr(int_ms2, "centroidr_base_fun") %||% int_ms2
  is_weighted <- isTRUE(cfg$mz_weighted)
  structure(
    list(
      domain_scaling = cfg$domain_scaling,
      alpha = alpha,
      mz_ref = cfg$mz_ref,
      time_domain = cfg$time_domain,
      mz_weighted = is_weighted,
      intensity_exponent = cfg$intensity_exponent,
      centroid_method = cfg$centroid_method,
      intensity_method = cfg$intensity_method,
      deconvolve = isTRUE(cfg$deconvolve),
      valley_ratio = cfg$valley_ratio,
      valley_hws = as.integer(cfg$valley_hws),
      baseline_subtract = isTRUE(cfg$baseline_subtract),
      batch_size = as.integer(cfg$batch_size),
      is_gaussian_mz = is_weighted &&
        identical(cfg$centroid_method, "gaussian"),
      is_weighted_mz = is_weighted &&
        identical(cfg$centroid_method, "weighted"),
      need_area = identical(cfg$intensity_method, "gaussian_area"),
      need_trapezoid = identical(cfg$intensity_method, "trapezoid"),
      is_func_int = identical(cfg$intensity_method, "func"),
      is_area_method = cfg$intensity_method %in%
        c("gaussian_area", "trapezoid"),
      ms1 = list(
        lvl = 1L,
        min_datapoints = as.integer(cfg$min_datapoints_ms1),
        tol_da = cfg$mz_tol_da_ms1,
        tol_ppm = cfg$mz_tol_ppm_ms1,
        mz_fun = cfg$mz_fun_ms1,
        int_fun = int_ms1,
        is_std_max = identical(base_ms1, base::max),
        is_std_sum = identical(base_ms1, base::sum),
        is_std_mz = .is_std_mz_fun(cfg$mz_fun_ms1)
      ),
      ms2 = list(
        lvl = 2L,
        min_datapoints = as.integer(cfg$min_datapoints_ms2),
        tol_da = cfg$mz_tol_da_ms2,
        tol_ppm = cfg$mz_tol_ppm_ms2,
        mz_fun = cfg$mz_fun_ms2,
        int_fun = int_ms2,
        is_std_max = identical(base_ms2, base::max),
        is_std_sum = identical(base_ms2, base::sum),
        is_std_mz = .is_std_mz_fun(cfg$mz_fun_ms2)
      )
    ),
    class = "centroidr_kernel_cfg"
  )
}

#' Construct a default internal configuration list for centroiding
#' @noRd
.default_centroid_cfg <- function(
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
  centroid_method = "weighted",
  intensity_method = "func",
  deconvolve = FALSE,
  valley_ratio = 0.2,
  valley_hws = 2L,
  baseline_subtract = FALSE,
  domain_scaling = "tof",
  mz_ref = 100,
  batch_size = 4096L
) {
  list(
    min_datapoints_ms1 = as.integer(min_datapoints_ms1),
    min_datapoints_ms2 = as.integer(min_datapoints_ms2),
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
    valley_hws = as.integer(valley_hws),
    baseline_subtract = baseline_subtract,
    domain_scaling = domain_scaling,
    mz_ref = mz_ref,
    batch_size = as.integer(batch_size)
  )
}

#' Validate and normalize arguments for `centroid_one_file()`
#' @noRd
.validate_centroid_args <- function(
  file,
  pattern,
  replacement,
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
  centroid_method,
  intensity_method,
  deconvolve,
  valley_ratio,
  valley_hws,
  baseline_subtract,
  domain_scaling,
  mz_ref,
  batch_size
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
    mz_ref > 0,
    .is_pos_int(batch_size)
  )
  cfg <- .default_centroid_cfg(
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
    centroid_method = match.arg(
      centroid_method,
      c("weighted", "gaussian", "func")
    ),
    intensity_method = match.arg(
      intensity_method,
      c("func", "gaussian_apex", "gaussian_area", "trapezoid")
    ),
    deconvolve = deconvolve,
    valley_ratio = valley_ratio,
    valley_hws = valley_hws,
    baseline_subtract = baseline_subtract,
    domain_scaling = match.arg(
      domain_scaling,
      c("tof", "orbitrap", "fticr", "linear", "legacy")
    ),
    mz_ref = mz_ref,
    batch_size = batch_size
  )
  ## A Gaussian fitted to a split segment still holds its neighbors' tails,
  ## which inflates its area, so areas of split groups are always deconvolved.
  cfg$deconvolve <- cfg$deconvolve || cfg$intensity_method == "gaussian_area"
  cfg$file <- file
  cfg$pattern <- pattern
  cfg$replacement <- replacement
  cfg
}

#' Format run parameters as a named list for provenance logging
#' @noRd
.format_run_params <- function(cfg) {
  ## Collapse multi-line deparse() output so every log entry is a single line.
  fun_label <- function(f) {
    paste(deparse(f), collapse = " ")
  }
  list(
    "min datapoints MS1" = cfg$min_datapoints_ms1,
    "min datapoints MS2" = cfg$min_datapoints_ms2,
    "m/z tolerance (Da, MS1)" = cfg$mz_tol_da_ms1,
    "m/z tolerance (Da, MS2)" = cfg$mz_tol_da_ms2,
    "m/z tolerance (ppm, MS1)" = cfg$mz_tol_ppm_ms1,
    "m/z tolerance (ppm, MS2)" = cfg$mz_tol_ppm_ms2,
    "m/z function (MS1)" = fun_label(cfg$mz_fun_ms1),
    "m/z function (MS2)" = fun_label(cfg$mz_fun_ms2),
    "Intensity function (MS1)" = fun_label(cfg$int_fun_ms1),
    "Intensity function (MS2)" = fun_label(cfg$int_fun_ms2),
    "m/z weighted" = cfg$mz_weighted,
    "Time domain" = cfg$time_domain,
    "Intensity exponent" = cfg$intensity_exponent,
    "Centroid method" = cfg$centroid_method,
    "Intensity method" = cfg$intensity_method,
    "Deconvolve" = cfg$deconvolve,
    "Valley ratio" = cfg$valley_ratio,
    "Valley hws" = cfg$valley_hws,
    "Baseline subtract" = cfg$baseline_subtract,
    "Domain scaling" = cfg$domain_scaling,
    "Reference m/z" = cfg$mz_ref,
    "Batch size" = cfg$batch_size
  )
}
