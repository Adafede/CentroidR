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
      function(pk) {
        pk[
          which(is.finite(pk[, "intensity"]) & pk[, "intensity"] > 0),
          ,
          drop = FALSE
        ]
      }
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
    fn <- function(intensities) {
      if (sum(intensities > 0, na.rm = TRUE) >= min_datapoints) {
        int_fun(intensities)
      } else {
        0
      }
    }
    attr(fn, "centroidr_base_fun") <- int_fun
    attr(fn, "centroidr_min_datapoints") <- as.integer(min_datapoints)
    fn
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
  .log_trace(paste0("Making a few fixes inside mzML: ", basename(outf)))
  .fix_xml(tmp_outf, run_id_name = basename(outf))
  .log_trace(paste0("Made fixes inside mzML: ", basename(outf)))
  .replace_file(tmp_outf, outf)
  .log_trace(paste0("Exported: ", basename(outf)))
  .log_success(paste0("Successfully centroided: ", basename(outf)))
  TRUE
}
