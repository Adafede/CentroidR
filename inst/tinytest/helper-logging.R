## Shared test helper, not a test file: tinytest only sources files matching
## "^test.*\\.[rR]$", so this is not collected as a test.
##
## `centroid_one_file()` and standalone `.process_spectra_batches()` restore the
## logger on exit, while tests calling `setup_logger()` directly or inspecting
## failure states call `centroidr_reset_logging()` to reset the logger to the
## console appender at INFO independent of test order.

centroidr_reset_logging <- function() {
  getFromNamespace("restore_logger", "CentroidR")()
}

make_test_spectra <- function(
  ms_level,
  mz_list,
  int_list,
  rtime = as.numeric(seq_along(ms_level)),
  polarity = 0L,
  ...
) {
  n <- length(ms_level)
  Spectra::Spectra(data.frame(
    msLevel = as.integer(ms_level),
    polarity = rep_len(as.integer(polarity), n),
    rtime = rtime,
    ...,
    mz = I(mz_list),
    intensity = I(int_list)
  ))
}

write_test_mzml <- function(sp, path) {
  Spectra::export(sp, file = path, backend = Spectra::MsBackendMzR())
  path
}

run_process_spectra <- function(
  spectra,
  mz_tol_da_ms1 = 0.01,
  mz_tol_da_ms2 = 0.01,
  mz_tol_ppm_ms1 = 5,
  mz_tol_ppm_ms2 = 5,
  custom_int_fun_ms1 = base::max,
  custom_int_fun_ms2 = base::max,
  mz_fun_ms1 = base::mean,
  mz_fun_ms2 = base::mean,
  mz_weighted = TRUE,
  domain_scaling = "tof"
) {
  cfg <- getFromNamespace(".default_centroid_cfg", "CentroidR")(
    mz_tol_da_ms1 = mz_tol_da_ms1,
    mz_tol_da_ms2 = mz_tol_da_ms2,
    mz_tol_ppm_ms1 = mz_tol_ppm_ms1,
    mz_tol_ppm_ms2 = mz_tol_ppm_ms2,
    mz_fun_ms1 = mz_fun_ms1,
    mz_fun_ms2 = mz_fun_ms2,
    mz_weighted = mz_weighted,
    domain_scaling = domain_scaling
  )
  getFromNamespace(".process_spectra", "CentroidR")(
    spectra = spectra,
    cfg = cfg,
    custom_int_fun_ms1 = custom_int_fun_ms1,
    custom_int_fun_ms2 = custom_int_fun_ms2
  )
}

run_process_spectra_batches <- function(
  spectra,
  outf,
  outd = dirname(outf),
  batch_size = 2L,
  min_datapoints_ms1 = 1L,
  min_datapoints_ms2 = 1L,
  mz_tol_da_ms1 = 0.01,
  mz_tol_da_ms2 = 0.01,
  mz_tol_ppm_ms1 = 0,
  mz_tol_ppm_ms2 = 0,
  mz_fun_ms1 = base::mean,
  mz_fun_ms2 = base::mean,
  int_fun_ms1 = base::max,
  int_fun_ms2 = base::max,
  mz_weighted = TRUE,
  domain_scaling = "tof",
  intensity_exponent = 3
) {
  cfg <- getFromNamespace(".default_centroid_cfg", "CentroidR")(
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
    domain_scaling = domain_scaling,
    intensity_exponent = intensity_exponent,
    batch_size = batch_size
  )
  getFromNamespace(".process_spectra_batches", "CentroidR")(
    spectra = spectra,
    outf = outf,
    outd = outd,
    cfg = cfg
  )
}

check_mzml_index <- function(path) {
  bytes <- readBin(path, "raw", file.size(path))
  at <- function(pos, tag) {
    n <- nchar(tag, type = "bytes")
    rawToChar(bytes[pos + seq_len(n)]) == tag
  }
  lines <- readLines(path, warn = FALSE)
  offs <- as.numeric(sub(
    ".*>([0-9]+)</offset>.*",
    "\\1",
    grepv("<offset ", lines, fixed = TRUE)
  ))
  list_off <- as.numeric(sub(
    ".*<indexListOffset>([0-9]+)</indexListOffset>.*",
    "\\1",
    grepv("<indexListOffset>", lines, fixed = TRUE)
  ))
  tag <- charToRaw("<fileChecksum>")
  end <- grepRaw(tag, bytes, fixed = TRUE) + length(tag) - 1L
  c(
    n_offsets = length(offs) > 0L,
    offsets = all(vapply(
      offs,
      function(o) at(o, "<spectrum ") || at(o, "<chromatogram "),
      logical(1)
    )),
    index_list = length(list_off) == 1L && at(list_off, "<indexList "),
    checksum = identical(
      rawToChar(bytes[end + seq_len(40L)]),
      digest::digest(path, algo = "sha1", file = TRUE, length = end)
    )
  )
}

centroid_temp_spectra <- function(
  sp,
  ...,
  tag = "ct_",
  pattern = "profile_",
  replacement = "centroided_"
) {
  d <- tempfile(tag)
  dir.create(d)
  infile <- write_test_mzml(sp, file.path(d, "profile_in.mzML"))
  outfile <- sub(pattern, replacement, infile)
  ok <- CentroidR::centroid_one_file(
    file = infile,
    pattern = pattern,
    replacement = replacement,
    ...
  )
  centroidr_reset_logging()
  list(dir = d, infile = infile, outfile = outfile, ok = ok)
}

centroidr_reset_logging()
