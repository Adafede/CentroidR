library(tinytest)

source(
  if (file.exists("helper-logging.R")) {
    "helper-logging.R"
  } else {
    "inst/tinytest/helper-logging.R"
  }
)

.group_mz_domain <- getFromNamespace(".group_mz_domain", "CentroidR")
.peaks_combine <- getFromNamespace(".peaks_combine", "CentroidR")
.weighted_centroid <- getFromNamespace(".weighted_centroid", "CentroidR")
.fit_gaussian_peak <- getFromNamespace(".fit_gaussian_peak", "CentroidR")
.trapezoid_area <- getFromNamespace(".trapezoid_area", "CentroidR")
.split_peak_group <- getFromNamespace(".split_peak_group", "CentroidR")
.subtract_baseline <- getFromNamespace(".subtract_baseline", "CentroidR")
.peak_group_mzs <- getFromNamespace(".peak_group_mzs", "CentroidR")
.keep_empty <- getFromNamespace(".keep_empty", "CentroidR")
.fix_xml <- getFromNamespace(".fix_xml", "CentroidR")
.replace_file <- getFromNamespace(".replace_file", "CentroidR")

## 1. Empty scans end-to-end and internal handling

empty_sp <- make_test_spectra(
  c(1L, 2L, 1L),
  list(numeric(0), numeric(0), numeric(0)),
  list(numeric(0), numeric(0), numeric(0)),
  rtime = c(1, 2, 3),
  centroided = c(FALSE, FALSE, FALSE)
)
empty_run <- centroid_temp_spectra(empty_sp, tag = "all_empty_")
expect_true(empty_run$ok)
expect_true(all(check_mzml_index(empty_run$outfile)))
empty_res <- Spectra::Spectra(
  empty_run$outfile,
  backend = Spectra::MsBackendMzR()
)
expect_equal(length(empty_res), 3L)
expect_equal(Spectra::msLevel(empty_res), c(1L, 2L, 1L))
expect_true(all(lengths(Spectra::peaksData(empty_res)) == 0L))
unlink(empty_run$dir, recursive = TRUE)

empty_meta_mat <- data.frame(
  mz = numeric(0),
  intensity = numeric(0),
  charge = integer(0)
)
empty_comb_meta <- .peaks_combine(
  empty_meta_mat,
  tolerance = 0.01,
  ppm = 0,
  spectrumMsLevel = 1L
)
expect_equal(nrow(empty_comb_meta), 0L)
expect_equal(colnames(empty_comb_meta), c("mz", "intensity", "charge"))

mixed_empty <- make_test_spectra(
  c(1L, 2L, 3L, 1L, 2L),
  list(
    numeric(0),
    c(200, 200.0005, 200.001),
    numeric(0),
    c(100, 100.0005, 100.001),
    numeric(0)
  ),
  list(
    numeric(0),
    c(10, 50, 10),
    numeric(0),
    c(10, 60, 10),
    numeric(0)
  ),
  rtime = c(1, 2, 3, 4, 5)
)
mixed_proc <- run_process_spectra(
  mixed_empty,
  custom_int_fun_ms1 = base::max,
  custom_int_fun_ms2 = base::max
)
expect_equal(Spectra::msLevel(mixed_proc), c(1L, 2L, 3L, 1L, 2L))
expect_equal(Spectra::rtime(mixed_proc), c(1, 2, 3, 4, 5))
expect_equal(
  vapply(Spectra::peaksData(mixed_proc), nrow, integer(1)),
  c(0L, 1L, 0L, 1L, 0L)
)

## 2. Non-monotonic m/z values and non-finite m/z rejection

unsorted_mz <- c(100, 100.001, 99.5, 100.002)
expect_identical(
  as.integer(
    .group_mz_domain(
      unsorted_mz,
      tolerance = 0.01,
      ppm = 0,
      domain_scaling = "linear"
    )
  ),
  as.integer(MsCoreUtils::group(unsorted_mz, tolerance = 0.01, ppm = 0))
)
for (mode in c("legacy", "linear", "tof", "orbitrap", "fticr")) {
  grps <- .group_mz_domain(
    unsorted_mz,
    tolerance = 0.01,
    ppm = 0,
    timeDomain = TRUE,
    domain_scaling = mode
  )
  expect_equal(grps[[3L]], 1L)
  expect_equal(grps[[1L]], grps[[2L]])
  expect_equal(grps[[2L]], grps[[4L]])
}

for (bad_mz in list(c(100, NaN), c(100, NA_real_), c(100, Inf), NA_real_)) {
  expect_error(
    .group_mz_domain(bad_mz, tolerance = 0.01, ppm = 0),
    pattern = "finite"
  )
}

sigma <- 0.00425
m1 <- 500.000
m2 <- 500.0175
mz_dbl <- m1 + (seq(-4, 13) + 0.25) * 0.0022
int_dbl <- 10000 *
  exp(-0.5 * ((mz_dbl - m1) / sigma)^2) +
  2500 * exp(-0.5 * ((mz_dbl - m2) / sigma)^2) +
  100
perm <- c(
  10L,
  2L,
  18L,
  1L,
  15L,
  5L,
  12L,
  7L,
  3L,
  16L,
  8L,
  14L,
  4L,
  11L,
  6L,
  17L,
  9L,
  13L
)
sorted_df <- data.frame(
  mz = mz_dbl,
  intensity = int_dbl,
  charge = rep(1L, length(mz_dbl))
)
unsorted_df <- sorted_df[perm, ]
res_sorted <- .peaks_combine(
  sorted_df,
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = TRUE,
  valley_ratio = 0.5,
  valley_hws = 1L,
  baseline_subtract = TRUE
)
res_unsorted <- .peaks_combine(
  unsorted_df,
  tolerance = 0.05,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_apex",
  deconvolve = TRUE,
  valley_ratio = 0.5,
  valley_hws = 1L,
  baseline_subtract = TRUE
)
expect_equal(res_unsorted, res_sorted)

## 3. NaN, Inf, -Inf, and NA intensities and m/z handling

finite_ref <- .peaks_combine(
  cbind(mz = c(100, 100.001, 100.002), intensity = c(10, 50, 20)),
  tolerance = 0.01,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L
)
mixed_bad <- .peaks_combine(
  cbind(
    mz = c(100, NaN, 100.0005, 100.001, 100.0015, 100.0018, 100.002),
    intensity = c(10, 100, NaN, 50, Inf, -Inf, 20)
  ),
  tolerance = 0.01,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L
)
expect_true(all(is.finite(mixed_bad)))
expect_equal(mixed_bad, finite_ref)

all_bad <- .peaks_combine(
  cbind(mz = c(100, 100.001), intensity = c(NaN, Inf)),
  tolerance = 0.01,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L
)
expect_equal(nrow(all_bad), 0L)

expect_equal(
  .weighted_centroid(
    c(100, 100.001, 100.002),
    c(10, NaN, 20),
    3,
    FALSE,
    base::mean
  ),
  .weighted_centroid(c(100, 100.002), c(10, 20), 3, FALSE, base::mean)
)
expect_true(is.na(
  .weighted_centroid(c(100, 100.001), c(NaN, Inf), 3, FALSE, base::mean)
))

fit_nonfin <- .fit_gaussian_peak(
  c(100, 100.001, 100.002, 100.003, 100.004),
  c(10, NaN, 100, Inf, 10)
)
expect_true(is.finite(fit_nonfin$mz))
expect_true(is.finite(fit_nonfin$apex))
fit_all_nonfin <- .fit_gaussian_peak(c(100, 101), c(NaN, Inf))
expect_false(fit_all_nonfin$valid)
expect_true(is.na(fit_all_nonfin$mz))

expect_equal(
  .trapezoid_area(c(100, 100.001, 100.002), c(10, NaN, 20)),
  .trapezoid_area(c(100, 100.002), c(10, 20))
)
expect_equal(.trapezoid_area(c(100, 101), c(NaN, Inf)), 0)

expect_equal(
  .split_peak_group(
    1:5,
    c(10, 100, NaN, 100, 10),
    valley_ratio = 0.2,
    hws = 1L
  ),
  list(1:3, 3:5)
)
expect_equal(
  .subtract_baseline(c(10, Inf, 50, 10), baseline_subtract = TRUE)$ints,
  c(0, 0, 40, 0)
)

expect_equal(
  .peak_group_mzs(
    list(1:2),
    c(100, 100.002),
    c(10, NaN),
    weighted = TRUE,
    intensity_exponent = 3,
    mzFun = base::mean
  ),
  100
)
expect_equal(
  .peak_group_mzs(
    list(integer(0), 1:2),
    c(100, 100.002),
    c(10, 20),
    weighted = TRUE,
    intensity_exponent = 3,
    mzFun = base::mean
  )[2L],
  stats::weighted.mean(c(100, 100.002), c(10, 20)^3)
)

sp_nonfin <- make_test_spectra(
  1L,
  list(c(100, 100.001, 100.002, 100.003, 100.004)),
  list(c(Inf, NaN, 10, 0, -5))
)
sp_empty_one <- make_test_spectra(1L, list(numeric(0)), list(numeric(0)))
restored_pk <- Spectra::peaksData(.keep_empty(sp_nonfin, sp_empty_one))[[1L]]
expect_equal(nrow(restored_pk), 1L)
expect_equal(as.numeric(restored_pk[, "mz"]), 100.002)
expect_equal(as.numeric(restored_pk[, "intensity"]), 10)

## Single-pass Gaussian unsplit path in .peaks_combine() + intensityFun gating
g_mz <- 300 + (-3:3) * 0.002
g_int <- 1e4 * exp(-0.5 * ((g_mz - 300) / 0.003)^2)
g_res <- .peaks_combine(
  cbind(
    mz = c(g_mz, g_mz + 50),
    intensity = c(g_int, c(5, 10, 5, 0, 0, 0, 0))
  ),
  tolerance = 0.01,
  ppm = 0,
  intensityFun = function(x) if (sum(x > 0) >= 5L) max(x) else 0,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "gaussian_area",
  deconvolve = FALSE
)
expect_equal(nrow(g_res), 2L)
expect_equal(as.numeric(g_res[1L, "mz"]), 300, tolerance = 1e-6)
expect_true(g_res[1L, "intensity"] > 0)
expect_equal(as.numeric(g_res[2L, "intensity"]), 0)

g_func <- .peaks_combine(
  cbind(mz = g_mz, intensity = g_int),
  tolerance = 0.01,
  ppm = 0,
  intensityFun = base::max,
  spectrumMsLevel = 1L,
  centroid_method = "gaussian",
  intensity_method = "func",
  deconvolve = FALSE
)
expect_equal(as.numeric(g_func[1L, "mz"]), 300, tolerance = 1e-6)
expect_equal(as.numeric(g_func[1L, "intensity"]), max(g_int))

## 4. Malformed XML / indexedmzML validation and SHA-1 checksum checks

xml_dir <- tempfile("xml_val_")
dir.create(xml_dir)

base_idx_xml <- function(
  path,
  checksum_body = strrep("0", 40L),
  offset_val = "120",
  index_list_offset = "240"
) {
  lines <- c(
    '<?xml version="1.0" encoding="utf-8"?>',
    "<indexedmzML>",
    '  <run id="Experiment_1"/>',
    '  <indexList count="1">',
    '    <index name="spectrum">',
    sprintf('      <offset idRef="scan=1">%s</offset>', offset_val),
    "    </index>",
    "  </indexList>",
    sprintf("  <indexListOffset>%s</indexListOffset>", index_list_offset),
    sprintf("  <fileChecksum>%s</fileChecksum>", checksum_body),
    "</indexedmzML>"
  )
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(lines, con, sep = "\n", useBytes = TRUE)
  path
}

bad_checksums <- c(
  "",
  "deadbeef",
  strrep("z", 40L),
  paste0(strrep("0", 40L), "<wrongTag/>")
)
for (k in seq_along(bad_checksums)) {
  bad_xml <- file.path(xml_dir, paste0("bad_chk_", k, ".mzML"))
  base_idx_xml(bad_xml, checksum_body = bad_checksums[[k]])
  expect_error(
    .fix_xml(bad_xml),
    pattern = "Malformed indexedmzML <fileChecksum>"
  )
}

nul_xml <- file.path(xml_dir, "bad_nul.mzML")
base_idx_xml(nul_xml, checksum_body = strrep("0", 40L))
raw_bytes <- readBin(nul_xml, "raw", file.size(nul_xml))
tag <- charToRaw("<fileChecksum>")
pos <- grepRaw(tag, raw_bytes, fixed = TRUE) + length(tag)
raw_bytes[pos] <- as.raw(0L)
con_nul <- file(nul_xml, open = "wb")
writeBin(raw_bytes, con_nul)
close(con_nul)
expect_error(
  .fix_xml(nul_xml),
  pattern = "Malformed indexedmzML <fileChecksum>"
)

bad_off_xml <- file.path(xml_dir, "bad_offset_val.mzML")
base_idx_xml(bad_off_xml, offset_val = "abc")
expect_error(.fix_xml(bad_off_xml), pattern = "Malformed indexedmzML offset")

bad_ilo_xml <- file.path(xml_dir, "bad_ilo_val.mzML")
base_idx_xml(bad_ilo_xml, index_list_offset = "xyz")
expect_error(.fix_xml(bad_ilo_xml), pattern = "Malformed indexedmzML offset")

neg_shift_xml <- file.path(xml_dir, "b.mzML")
base_idx_xml(neg_shift_xml, offset_val = "2")
expect_error(.fix_xml(neg_shift_xml), pattern = "negative indexedmzML offset")
unlink(neg_shift_xml)

## No temp files left behind after failed .fix_xml() calls
expect_false(any(grepl("^file", list.files(xml_dir))))

## Missing source file in .replace_file() fails explicitly
expect_error(
  .replace_file(
    file.path(xml_dir, "missing_src.mzML"),
    file.path(xml_dir, "dst.mzML")
  ),
  pattern = "Failed to move exported file"
)

## SHA-1 and byte offsets stay valid for shorter, equal-length, and longer
## run ids and across multi-batch exports.
sp_3 <- make_test_spectra(
  c(1L, 2L, 1L),
  list(
    c(100, 100.001, 100.002),
    c(200, 200.001, 200.002),
    c(300, 300.001, 300.002)
  ),
  list(c(10, 50, 10), c(5, 25, 5), c(8, 40, 8))
)
in_3 <- write_test_mzml(sp_3, file.path(xml_dir, "src_multi.mzML"))
## "Experiment_1" is 12 bytes -> "a.mzML" (6B), "run_123.mzML" (12B), "very_long_sample_name.mzML" (26B)
for (out_name in c("a.mzML", "run_123.mzML", "very_long_sample_name.mzML")) {
  out_path <- file.path(xml_dir, out_name)
  expect_true(
    CentroidR::centroid_one_file(
      file = in_3,
      pattern = "src_multi\\.mzML$",
      replacement = out_name,
      min_datapoints_ms1 = 1L,
      min_datapoints_ms2 = 1L
    )
  )
  centroidr_reset_logging()
  expect_true(all(check_mzml_index(out_path)))
}

multi_batch_out <- file.path(xml_dir, "multi_batch_centroided.mzML")
expect_true(
  run_process_spectra_batches(
    spectra = sp_3,
    outf = multi_batch_out,
    outd = xml_dir,
    batch_size = 1L
  )
)
centroidr_reset_logging()
expect_true(all(check_mzml_index(multi_batch_out)))

unlink(xml_dir, recursive = TRUE)

## 5. Atomic publish on .fix_xml() failure, run_id_name, inf/-inf/-nan, and
##    10^k offset digit-boundary growth

## 5a. If .fix_xml() errors during centroid_one_file(), outf must NOT exist on
## disk and zero tmp_* dirs/files remain in outd.
atom_dir <- tempfile("atomic_fail_")
dir.create(atom_dir)
atom_in <- write_test_mzml(sp_3, file.path(atom_dir, "profile_atom.mzML"))
atom_out <- file.path(atom_dir, "centroided_atom.mzML")
suppressMessages(base::trace(
  ".fix_xml",
  where = asNamespace("CentroidR"),
  tracer = quote(stop("Simulated XML failure")),
  print = FALSE
))
atom_ok <- CentroidR::centroid_one_file(
  file = atom_in,
  pattern = "profile_",
  replacement = "centroided_"
)
suppressMessages(base::untrace(".fix_xml", where = asNamespace("CentroidR")))
centroidr_reset_logging()
expect_false(atom_ok)
expect_false(file.exists(atom_out))
expect_equal(length(list.files(atom_dir, pattern = "^tmp_")), 0L)
unlink(atom_dir, recursive = TRUE)

## 5b. .fix_xml(..., run_id_name = ...) rewrites run/@id to target name while
## preserving exact byte offsets and SHA-1 checksum.
rid_dir <- tempfile("runid_arg_")
dir.create(rid_dir)
rid_tmp <- write_test_mzml(sp_3, file.path(rid_dir, "tmp_export_12345.mzML"))
.fix_xml(rid_tmp, run_id_name = "final_sample_name.mzML")
rid_lines <- readLines(rid_tmp, warn = FALSE)
expect_true(any(grepl(
  '<run id="final_sample_name.mzML"',
  rid_lines,
  fixed = TRUE
)))
expect_true(all(check_mzml_index(rid_tmp)))
unlink(rid_dir, recursive = TRUE)

## 5c. Non-xs:double literals inf, -inf, nan, and length-changing -nan are
## normalized to INF, -INF, and NaN with byte-exact offsets and SHA-1 checksum.
lit_dir <- tempfile("xml_literals_")
dir.create(lit_dir)
lit_raw <- file.path(lit_dir, "profile_lit.mzML")
write_test_mzml(sp_3, lit_raw)
lit_lines <- readLines(lit_raw, warn = FALSE)
spec1_idx <- grep("<spectrum ", lit_lines, fixed = TRUE)[[1L]]
lit_lines <- append(
  lit_lines,
  c(
    '          <cvParam cvRef="MS" accession="MS:1000045" name="test1" value="inf"/>',
    '          <cvParam cvRef="MS" accession="MS:1000045" name="test2" value="-inf"/>',
    '          <cvParam cvRef="MS" accession="MS:1000045" name="test3" value="nan"/>',
    '          <cvParam cvRef="MS" accession="MS:1000045" name="test4" value="-nan"/>'
  ),
  after = spec1_idx
)
lit_file <- file.path(lit_dir, "longer_target_sample.mzML")
con_lit <- file(lit_file, open = "wb")
writeLines(lit_lines, con_lit, sep = "\n", useBytes = TRUE)
close(con_lit)
.fix_xml(lit_file)
lit_fixed <- readLines(lit_file, warn = FALSE)
expect_true(any(grepl('value="INF"', lit_fixed, fixed = TRUE)))
expect_true(any(grepl('value="-INF"', lit_fixed, fixed = TRUE)))
expect_equal(sum(grepl('value="NaN"', lit_fixed, fixed = TRUE)), 2L)
expect_false(any(grepl('value="-nan"', lit_fixed, fixed = TRUE)))
expect_true(all(check_mzml_index(lit_file)))
unlink(lit_dir, recursive = TRUE)

## 5d. Digit-count growth across a 10^k boundary (999x -> 1000x) in both
## <offset> and <indexListOffset> keeps byte offsets and SHA-1 checksum exact.
digit_dir <- tempfile("xml_digit_10k_")
dir.create(digit_dir)
for (eol_sep in c("\n", "\r\n")) {
  mk_lines <- function(pad_n) {
    c(
      '<?xml version="1.0" encoding="utf-8"?>',
      "<indexedmzML>",
      '  <run id="Experiment_1">',
      sprintf("    <!-- %s -->", strrep("x", pad_n)),
      '    <spectrum id="scan=1" index="0" defaultArrayLength="0"></spectrum>',
      "  </run>",
      '  <indexList count="1">',
      '    <index name="spectrum">',
      '      <offset idRef="scan=1">0</offset>',
      "    </index>",
      "  </indexList>",
      "  <indexListOffset>0</indexListOffset>",
      sprintf("  <fileChecksum>%s</fileChecksum>", strrep("0", 40L)),
      "</indexedmzML>"
    )
  }
  eb <- nchar(eol_sep, type = "bytes")
  base_lines <- mk_lines(1L)
  base_pos <- c(0, cumsum(nchar(base_lines, type = "bytes") + eb))
  base_il <- base_pos[[grep("<indexList ", base_lines, fixed = TRUE)[[1L]]]] +
    as.numeric(regexpr(
      "<indexList ",
      base_lines[[grep("<indexList ", base_lines, fixed = TRUE)[[1L]]]],
      fixed = TRUE
    )) -
    1
  pre_lines <- mk_lines(1L + (9980L - as.integer(base_il)))
  ls_pos <- c(0, cumsum(nchar(pre_lines, type = "bytes") + eb))
  sp_line <- grep("<spectrum ", pre_lines, fixed = TRUE)[[1L]]
  sp_off <- ls_pos[[sp_line]] +
    as.numeric(regexpr("<spectrum ", pre_lines[[sp_line]], fixed = TRUE)) -
    1
  il_line <- grep("<indexList ", pre_lines, fixed = TRUE)[[1L]]
  il_off <- ls_pos[[il_line]] +
    as.numeric(regexpr("<indexList ", pre_lines[[il_line]], fixed = TRUE)) -
    1
  expect_true(sp_off >= 9850 && sp_off < 10000)
  expect_true(il_off >= 9950 && il_off < 10000)
  pre_lines <- sub(
    ">0</offset>",
    sprintf(">%.0f</offset>", sp_off),
    pre_lines,
    fixed = TRUE
  )
  pre_lines <- sub(
    "<indexListOffset>0</indexListOffset>",
    sprintf("<indexListOffset>%.0f</indexListOffset>", il_off),
    pre_lines,
    fixed = TRUE
  )
  d_path <- file.path(
    digit_dir,
    paste0(
      strrep("a", 150L),
      if (eol_sep == "\r\n") "_crlf.mzML" else "_lf.mzML"
    )
  )
  con_d <- file(d_path, open = "wb")
  writeLines(pre_lines, con_d, sep = eol_sep, useBytes = TRUE)
  close(con_d)
  .fix_xml(d_path)
  d_fixed <- readLines(d_path, warn = FALSE)
  new_sp_off <- as.numeric(sub(
    ".*>([0-9]+)</offset>.*",
    "\\1",
    grepv("<offset ", d_fixed, fixed = TRUE)
  ))
  new_il_off <- as.numeric(sub(
    ".*<indexListOffset>([0-9]+)</indexListOffset>.*",
    "\\1",
    grepv("<indexListOffset>", d_fixed, fixed = TRUE)
  ))
  expect_true(new_sp_off >= 10000)
  expect_true(new_il_off >= 10000)
  expect_true(all(check_mzml_index(d_path)))
}
unlink(digit_dir, recursive = TRUE)

## 6. Boundary guards for 0-row metadata, non-finite restored m/z, and domain m/z
.ensure_required_spectra_vars <- getFromNamespace(
  ".ensure_required_spectra_vars",
  "CentroidR"
)
sp_zero <- .ensure_required_spectra_vars(Spectra::Spectra())
expect_equal(length(sp_zero), 0L)
expect_true("basePeakIntensity" %in% Spectra::spectraVariables(sp_zero))
sp_no_pol <- make_test_spectra(
  1L,
  list(c(100, 100.001)),
  list(c(10, 50))
)
sp_no_pol@backend@spectraData$polarity <- NULL
sp_pol_fixed <- .ensure_required_spectra_vars(sp_no_pol)
expect_identical(Spectra::polarity(sp_pol_fixed), -1L)

## 7. spotid=, spectrum/chromatogram ID collision, -nan, and negative run_shift
col_dir <- tempfile("xml_collision_")
dir.create(col_dir)
col_lines <- c(
  '<?xml version="1.0" encoding="utf-8"?>',
  "<indexedmzML>",
  '  <run id="Experiment_1">',
  '    <spectrum spotid="wrong_id" id="dup=1" index="0" defaultArrayLength="0">',
  '      <cvParam cvRef="MS" accession="MS:1000045" name="t" value="-nan"/>',
  "    </spectrum>",
  '    <chromatogram id="dup=1" index="0" defaultArrayLength="0"></chromatogram>',
  "  </run>",
  '  <indexList count="3">',
  '    <index name="spectrum">',
  '      <offset idRef="dup=1">0</offset>',
  "    </index>",
  '    <index name="chromatogram">',
  '      <offset idRef="dup=1">0</offset>',
  "    </index>",
  '    <index name="other">',
  '      <offset idRef="dup=1">0</offset>',
  "    </index>",
  "  </indexList>",
  "  <indexListOffset>0</indexListOffset>",
  sprintf("  <fileChecksum>%s</fileChecksum>", strrep("0", 40L)),
  "</indexedmzML>"
)
col_path <- file.path(col_dir, "a.mzML")
con_col <- file(col_path, open = "wb")
writeLines(col_lines, con_col, sep = "\n", useBytes = TRUE)
close(con_col)
.fix_xml(col_path)
col_fixed <- readLines(col_path, warn = FALSE)
expect_false(any(grepl('value="-nan"', col_fixed, fixed = TRUE)))
expect_true(any(grepl('value="NaN"', col_fixed, fixed = TRUE)))
col_offs <- as.numeric(sub(
  ".*>([0-9]+)</offset>.*",
  "\\1",
  grepv("<offset ", col_fixed, fixed = TRUE)
))
col_bytes <- readBin(col_path, "raw", file.size(col_path))
at_tag <- function(pos, tag) {
  rawToChar(col_bytes[pos + seq_len(nchar(tag, type = "bytes"))]) == tag
}
expect_true(at_tag(col_offs[[1L]], "<spectrum "))
expect_true(at_tag(col_offs[[2L]], "<chromatogram "))
expect_equal(col_offs[[3L]], 0)
expect_true(col_offs[[1L]] != col_offs[[2L]])
unlink(col_dir, recursive = TRUE)

sp_nonfin_orig <- make_test_spectra(
  1L,
  list(c(NaN, Inf, 150.0)),
  list(c(100, 50, 25))
)
sp_nonfin_proc <- make_test_spectra(1L, list(numeric(0)), list(numeric(0)))
sp_restored <- .keep_empty(sp_nonfin_orig, sp_nonfin_proc, order_map = 1L)
pk_restored <- Spectra::peaksData(sp_restored)[[1L]]
expect_true(all(is.finite(pk_restored[, "mz"])))
expect_equal(as.numeric(pk_restored[, "mz"]), 150.0)

expect_error(
  .group_mz_domain(
    c(0, 100),
    tolerance = 0.01,
    ppm = 0,
    timeDomain = TRUE,
    domain_scaling = "legacy"
  ),
  pattern = "strictly positive"
)
expect_error(
  .group_mz_domain(
    c(-1, 100),
    tolerance = 0.01,
    ppm = 0,
    domain_scaling = "tof"
  ),
  pattern = "non-negative"
)

## 8. .rewrite_index_offsets() rejects malformed offset/indexListOffset lines
##    and missing <indexList> in the variable-shift (-nan) path.
rw_dir <- tempfile("xml_rw_malformed_")
dir.create(rw_dir)
mk_rw_xml <- function(name, lines) {
  p <- file.path(rw_dir, name)
  con <- file(p, open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(lines, con, sep = "\n", useBytes = TRUE)
  p
}
rw_bad_off <- mk_rw_xml(
  "bad_off.mzML",
  c(
    "<indexedmzML>",
    '  <run id="Experiment_1">',
    '    <spectrum id="scan=1"><cvParam value="-nan"/></spectrum>',
    "  </run>",
    '  <indexList count="1">',
    '    <index name="spectrum">',
    '      <offset idRef="scan=1">abc</offset>',
    "    </index>",
    "  </indexList>",
    "  <indexListOffset>0</indexListOffset>",
    sprintf("  <fileChecksum>%s</fileChecksum>", strrep("0", 40L)),
    "</indexedmzML>"
  )
)
expect_error(.fix_xml(rw_bad_off), pattern = "Malformed indexedmzML offset")

rw_no_idref_space <- mk_rw_xml(
  "no_idref_space.mzML",
  c(
    "<indexedmzML>",
    '  <run id="Experiment_1">',
    '    <spectrum id="scan=1"><cvParam value="-nan"/></spectrum>',
    "  </run>",
    '  <indexList count="1">',
    '    <index name="spectrum">',
    '      <offset foo="bar">0</offset>',
    "    </index>",
    "  </indexList>",
    "  <indexListOffset>0</indexListOffset>",
    sprintf("  <fileChecksum>%s</fileChecksum>", strrep("0", 40L)),
    "</indexedmzML>"
  )
)
expect_error(
  .fix_xml(rw_no_idref_space),
  pattern = "Malformed indexedmzML offset"
)

rw_bad_ilo <- mk_rw_xml(
  "bad_ilo.mzML",
  c(
    "<indexedmzML>",
    '  <run id="Experiment_1">',
    '    <spectrum id="scan=1"><cvParam value="-nan"/></spectrum>',
    "  </run>",
    '  <indexList count="1">',
    '    <index name="spectrum">',
    '      <offset idRef="scan=1">0</offset>',
    "    </index>",
    "  </indexList>",
    "  <indexListOffset>xyz</indexListOffset>",
    sprintf("  <fileChecksum>%s</fileChecksum>", strrep("0", 40L)),
    "</indexedmzML>"
  )
)
expect_error(.fix_xml(rw_bad_ilo), pattern = "Malformed indexedmzML offset")

rw_no_il <- mk_rw_xml(
  "no_il.mzML",
  c(
    "<indexedmzML>",
    '  <run id="Experiment_1">',
    '    <spectrum id="scan=1"><cvParam value="-nan"/></spectrum>',
    "  </run>",
    "  <indexListOffset>0</indexListOffset>",
    sprintf("  <fileChecksum>%s</fileChecksum>", strrep("0", 40L)),
    "</indexedmzML>"
  )
)
expect_error(.fix_xml(rw_no_il), pattern = "missing <indexList>")
unlink(rw_dir, recursive = TRUE)
