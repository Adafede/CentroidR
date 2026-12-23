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
          which(
            is.finite(pk[, "mz"]) &
              is.finite(pk[, "intensity"]) &
              pk[, "intensity"] > 0
          ),
          ,
          drop = FALSE
        ]
      }
    )
    centroided[empty_indices] <- Spectra::centroided(orig_subset)
  }
  Spectra::centroided(processed) <- centroided
  processed
}

#' @noRd
.process_spectra <- function(
  spectra,
  cfg = .default_centroid_cfg(),
  custom_int_fun_ms1 = base::max,
  custom_int_fun_ms2 = base::max
) {
  ## Record input indices per level so empty MS1/MS2 restoration maps back to
  ## the right scan and untouched spectra (e.g. MS3) keep original order.
  ## Spectra already flagged centroided hold peaks, not profile points:
  ## grouping them would merge peaks closer than the tolerance.
  ms_levels <- Spectra::msLevel(spectra)
  ms_levels[Spectra::centroided(spectra) %in% TRUE] <- NA_integer_
  level_specs <- list(
    list(
      idx = which(!is.na(ms_levels) & ms_levels == 1L),
      lvl = 1L,
      tol_da = cfg$mz_tol_da_ms1,
      tol_ppm = cfg$mz_tol_ppm_ms1,
      int_fun = custom_int_fun_ms1,
      mz_fun = cfg$mz_fun_ms1
    ),
    list(
      idx = which(!is.na(ms_levels) & ms_levels == 2L),
      lvl = 2L,
      tol_da = cfg$mz_tol_da_ms2,
      tol_ppm = cfg$mz_tol_ppm_ms2,
      int_fun = custom_int_fun_ms2,
      mz_fun = cfg$mz_fun_ms2
    )
  )
  active_specs <- Filter(function(s) length(s$idx) > 0L, level_specs)
  other_idx <- which(is.na(ms_levels) | !(ms_levels %in% c(1L, 2L)))
  if (length(active_specs) == 0L) {
    return(spectra[other_idx])
  }
  order_map <- unlist(lapply(active_specs, `[[`, "idx"), use.names = FALSE)
  serial_param <- BiocParallel::SerialParam()
  processed_levels <- lapply(active_specs, function(s) {
    spectra[s$idx] |>
      Spectra::addProcessing(
        .peaks_combine,
        tolerance = s$tol_da,
        ppm = s$tol_ppm,
        intensityFun = s$int_fun,
        mzFun = s$mz_fun,
        weighted = cfg$mz_weighted,
        timeDomain = cfg$time_domain,
        intensity_exponent = cfg$intensity_exponent,
        centroid_method = cfg$centroid_method,
        intensity_method = cfg$intensity_method,
        deconvolve = cfg$deconvolve,
        valley_ratio = cfg$valley_ratio,
        valley_hws = cfg$valley_hws,
        baseline_subtract = cfg$baseline_subtract,
        domain_scaling = cfg$domain_scaling,
        mz_ref = cfg$mz_ref,
        msLevel. = s$lvl
      ) |>
      Spectra::filterIntensity(intensity = c(.Machine$double.eps, Inf)) |>
      Spectra::applyProcessing(BPPARAM = serial_param)
  })
  centroided <- if (length(processed_levels) == 1L) {
    processed_levels[[1L]]
  } else {
    do.call(Spectra::concatenateSpectra, processed_levels)
  }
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

#' Process and export spectrum batches to temporary mzML files
#' @noRd
.run_batch_exports <- function(
  spectra,
  cfg,
  tmp_batch_dir,
  custom_int_fun_ms1,
  custom_int_fun_ms2,
  serial_param
) {
  batch_starts <- seq(1L, length(spectra), by = cfg$batch_size)
  vapply(
    seq_along(batch_starts),
    function(i) {
      start_idx <- batch_starts[[i]]
      idx <- start_idx:min(
        start_idx + cfg$batch_size - 1L,
        length(spectra)
      )
      sp_batch <- spectra[idx] |>
        Spectra::setBackend(Spectra::MsBackendMemory(), BPPARAM = serial_param)
      .log_trace(
        paste0("Processing batch ", i, " / ", length(batch_starts))
      )
      result <- .process_spectra(
        spectra = sp_batch,
        cfg = cfg,
        custom_int_fun_ms1 = custom_int_fun_ms1,
        custom_int_fun_ms2 = custom_int_fun_ms2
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
}

#' Concatenate temporary batch files, fix XML metadata, and publish atomically
#' @noRd
.finalize_mzml_export <- function(
  temp_files,
  outf,
  tmp_batch_dir,
  serial_param
) {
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

#' @noRd
.process_spectra_batches <- function(
  spectra,
  outf,
  outd,
  cfg = .default_centroid_cfg()
) {
  if (.is_default_logger()) {
    old_log <- setup_logger(dir = outd)
    on.exit(restore_logger(old_log), add = TRUE)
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
  custom_int_fun_ms1 <- make_int_fun(
    cfg$int_fun_ms1,
    cfg$min_datapoints_ms1
  )
  custom_int_fun_ms2 <- make_int_fun(
    cfg$int_fun_ms2,
    cfg$min_datapoints_ms2
  )
  ## seq() below is only well defined for a non-empty input, and there is no
  ## work to do for an empty file anyway. Fail with a readable reason rather
  ## than letting seq() report an unrelated "wrong sign in 'by' argument".
  if (length(spectra) == 0L) {
    stop("Input contains no spectra to centroid.")
  }
  tmp_batch_dir <- tempfile(pattern = "tmp_", tmpdir = outd)
  .ensure_dir(tmp_batch_dir)
  on.exit(unlink(tmp_batch_dir, recursive = TRUE), add = TRUE)
  serial_param <- BiocParallel::SerialParam()
  temp_files <- .run_batch_exports(
    spectra = spectra,
    cfg = cfg,
    tmp_batch_dir = tmp_batch_dir,
    custom_int_fun_ms1 = custom_int_fun_ms1,
    custom_int_fun_ms2 = custom_int_fun_ms2,
    serial_param = serial_param
  )
  .finalize_mzml_export(
    temp_files = temp_files,
    outf = outf,
    tmp_batch_dir = tmp_batch_dir,
    serial_param = serial_param
  )
}
