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
  mz_ref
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
  list(
    centroid_method = match.arg(
      centroid_method,
      c("weighted", "gaussian", "func")
    ),
    intensity_method = match.arg(
      intensity_method,
      c("func", "gaussian_apex", "gaussian_area", "trapezoid")
    ),
    domain_scaling = match.arg(
      domain_scaling,
      c("legacy", "linear", "tof", "orbitrap", "fticr")
    ),
    valley_hws = as.integer(valley_hws)
  )
}

#' Format run parameters as a named list for provenance logging
#' @noRd
.format_run_params <- function(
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
  mz_ref
) {
  ## Collapse multi-line deparse() output so every log entry is a single line.
  fun_label <- function(f) {
    paste(deparse(f), collapse = " ")
  }
  list(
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
}
