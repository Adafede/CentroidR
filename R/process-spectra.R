#' MS level of each spectrum, `NA` for spectra already flagged centroided
#'
#' Centroided spectra hold peaks, not profile points: grouping them would merge
#' peaks closer than the tolerance, so they are passed through like MS3+.
#' @noRd
.profile_levels <- function(spectra) {
  ms_levels <- Spectra::msLevel(spectra)
  ms_levels[Spectra::centroided(spectra) %in% TRUE] <- NA_integer_
  ms_levels
}

#' Export spectra to mzML, recording peak picking when `picked`
#'
#' Spectra writes a processing step that names "centroid" as the mzML
#' `processingMethod` MS:1000035 (peak picking).
#'
#' @param copy logical(1). Copy the source files, instrument, software, and
#'   earlier processing from the input mzML.
#' @noRd
.export_mzml <- function(sp, file, picked, serial_param, copy = FALSE) {
  if (picked) {
    sp@processing <- c(
      sp@processing,
      paste(
        "Centroid profile spectra: CentroidR",
        getNamespaceVersion("CentroidR")
      )
    )
  }
  Spectra::export(
    sp,
    file = file,
    backend = Spectra::MsBackendMzR(),
    copy = copy,
    BPPARAM = serial_param
  )
}

#' Whether the file-level metadata of the input can be copied
#'
#' Not from a file written by mzR: the export adds the software `mzR` and
#' `Spectra` itself, and a second one would duplicate their XML ids.
#' @noRd
.can_copy_metadata <- function(input) {
  if (length(input) != 1L || !file.exists(input)) {
    return(FALSE)
  }
  con <- gzfile(input, open = "rb")
  on.exit(close(con), add = TRUE)
  head_lines <- readLines(con, n = 4096L, warn = FALSE)
  any(grepl("<mzML", head_lines, fixed = TRUE, useBytes = TRUE)) &&
    !any(grepl('<software id="mzR"', head_lines, fixed = TRUE, useBytes = TRUE))
}

#' Per-spectrum metadata to restore in the exported mzML
#'
#' Activation parameters and total ion current are those of the input:
#' Spectra recomputes the latter from the reported peaks. Skips reading
#' activations completely when no spectrum has `msLevel > 1L` (MS1-only files).
#' @noRd
.spectrum_edits <- function(spectra, input, area_method) {
  n <- length(spectra)
  ms_levels_all <- Spectra::msLevel(spectra)
  has_ms2_plus <- any(!is.na(ms_levels_all) & ms_levels_all > 1L)
  profile <- .profile_levels(spectra) %in% 1:2
  final_cen <- profile | Spectra::centroided(spectra) %in% TRUE
  list(
    activation = if (
      has_ms2_plus && length(input) == 1L && file.exists(input)
    ) {
      .read_activations(input, n)
    } else {
      vector("list", n)
    },
    tic = if ("totIonCurrent" %in% Spectra::spectraVariables(spectra)) {
      spectra$totIonCurrent
    } else {
      rep(NA_real_, n)
    },
    is_area = profile & area_method,
    all_centroided = all(final_cen),
    any_centroided = any(final_cen)
  )
}

#' Apply centroiding per MS level while preserving spectrum order
#'
#' Processes MS1 and MS2 profile spectra separately using their precomputed
#' kernel configuration structs, passes centroided and MS3+ spectra through
#' unchanged, and passes `name_peaks = FALSE` to skip redundant peak name
#' allocations inside `.peaks_combine()`.
#' @noRd
.process_spectra <- function(
  spectra,
  cfg = .default_centroid_cfg(),
  custom_int_fun_ms1 = base::max,
  custom_int_fun_ms2 = base::max,
  kernel_cfg = NULL
) {
  if (is.null(kernel_cfg)) {
    kernel_cfg <- new_centroidr_kernel_cfg(
      cfg,
      custom_int_fun_ms1 = custom_int_fun_ms1,
      custom_int_fun_ms2 = custom_int_fun_ms2
    )
  }
  ms_levels <- .profile_levels(spectra)
  level_specs <- list(
    c(
      list(idx = which(!is.na(ms_levels) & ms_levels == 1L)),
      kernel_cfg$ms1
    ),
    c(
      list(idx = which(!is.na(ms_levels) & ms_levels == 2L)),
      kernel_cfg$ms2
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
        weighted = kernel_cfg$mz_weighted,
        timeDomain = kernel_cfg$time_domain,
        intensity_exponent = kernel_cfg$intensity_exponent,
        centroid_method = kernel_cfg$centroid_method,
        intensity_method = kernel_cfg$intensity_method,
        deconvolve = kernel_cfg$deconvolve,
        valley_ratio = kernel_cfg$valley_ratio,
        valley_hws = kernel_cfg$valley_hws,
        baseline_subtract = kernel_cfg$baseline_subtract,
        domain_scaling = kernel_cfg$domain_scaling,
        mz_ref = kernel_cfg$mz_ref,
        name_peaks = FALSE,
        msLevel. = s$lvl
      ) |>
      Spectra::filterIntensity(intensity = c(.Machine$double.eps, Inf)) |>
      Spectra::applyProcessing(BPPARAM = serial_param)
  })
  res <- if (length(processed_levels) == 1L) {
    processed_levels[[1L]]
  } else {
    do.call(Spectra::concatenateSpectra, processed_levels)
  }
  ## Also when no peak is left: such a spectrum is an empty centroid spectrum.
  Spectra::centroided(res) <- TRUE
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
  kernel_cfg,
  tmp_batch_dir,
  picked,
  serial_param,
  copy
) {
  batch_starts <- seq(1L, length(spectra), by = kernel_cfg$batch_size)
  vapply(
    seq_along(batch_starts),
    function(i) {
      start_idx <- batch_starts[[i]]
      idx <- start_idx:min(
        start_idx + (kernel_cfg$batch_size - 1L),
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
        kernel_cfg = kernel_cfg
      )
      temp_file <- tempfile(
        pattern = "centroid_",
        fileext = ".mzML",
        tmpdir = tmp_batch_dir
      )
      .export_mzml(
        result,
        temp_file,
        picked,
        serial_param,
        copy = copy && length(batch_starts) == 1L
      )
      temp_file
    },
    character(1)
  )
}

#' Concatenate temporary batch files, fix XML metadata, and publish atomically
#' @noRd
.finalize_mzml_export <- function(
  spectra,
  temp_files,
  outf,
  tmp_batch_dir,
  picked,
  serial_param,
  copy,
  edits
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
    ## mzR derives both numbers from the ids found in one file, so a batch loses
    ## the precursor scans of other batches and restarts the numbering. The
    ## export resolves each `<precursor spectrumRef>` from them.
    sp_cen$acquisitionNum <- Spectra::acquisitionNum(spectra)
    sp_cen$precScanNum <- Spectra::precScanNum(spectra)
    sp_cen$dataOrigin <- Spectra::dataOrigin(spectra)
    tmp_outf <- tempfile(
      pattern = "centroid_",
      tmpdir = tmp_batch_dir,
      fileext = ".mzML"
    )
    .log_trace(paste0("Exporting: ", basename(outf)))
    .export_mzml(sp_cen, tmp_outf, picked, serial_param, copy)
    rm(sp_cen)
  } else {
    .log_trace(paste0("Exporting: ", basename(outf)))
    tmp_outf <- temp_files[[1L]]
  }
  .log_trace(paste0("Making a few fixes inside mzML: ", basename(outf)))
  .fix_xml(tmp_outf, run_id_name = basename(outf), edits = edits)
  .log_trace(paste0("Made fixes inside mzML: ", basename(outf)))
  .replace_file(tmp_outf, outf)
  .log_trace(paste0("Exported: ", basename(outf)))
  .log_success(paste0("Successfully centroided: ", basename(outf)))
  TRUE
}

#' Orchestrate batched centroiding, temp export, XML repair, and atomic rename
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
  kernel_cfg <- new_centroidr_kernel_cfg(
    cfg,
    custom_int_fun_ms1 = custom_int_fun_ms1,
    custom_int_fun_ms2 = custom_int_fun_ms2
  )
  if (length(spectra) == 0L) {
    stop("Input contains no spectra to centroid.")
  }
  tmp_batch_dir <- tempfile(pattern = "tmp_", tmpdir = outd)
  .ensure_dir(tmp_batch_dir)
  on.exit(unlink(tmp_batch_dir, recursive = TRUE), add = TRUE)
  serial_param <- BiocParallel::SerialParam()
  picked <- any(.profile_levels(spectra) %in% 1:2)
  input <- unique(Spectra::dataOrigin(spectra))
  copy <- .can_copy_metadata(input)
  edits <- .spectrum_edits(
    spectra,
    input,
    area_method = kernel_cfg$is_area_method
  )
  temp_files <- .run_batch_exports(
    spectra = spectra,
    cfg = cfg,
    kernel_cfg = kernel_cfg,
    tmp_batch_dir = tmp_batch_dir,
    picked = picked,
    serial_param = serial_param,
    copy = copy
  )
  .finalize_mzml_export(
    spectra = spectra,
    temp_files = temp_files,
    outf = outf,
    tmp_batch_dir = tmp_batch_dir,
    picked = picked,
    serial_param = serial_param,
    copy = copy,
    edits = edits
  )
}
