# Architectural Invariants

Do not violate these invariants when modifying `CentroidR`.

## Numerical and Algorithmic (`R/peak-math.R`, `R/peaks-combine.R`, `R/validation.R`)

- **Gaussian amplitude vs apex above baseline**: `.fit_gaussian_peak()`
  separates net Gaussian amplitude `amp` from continuous baseline-shifted peak
  height `apex = amp + base_applied` (where
  `base_applied = min(edge_left, edge_right)` when `baseline_subtract = TRUE`,
  else `0`). Analytical `area = amp * sigma * sqrt(2 * pi)` uses net `amp`, and
  `.deconvolve_subpeaks()` subtracts net `amp * exp(...)` tails. Never
  substitute `apex` for `amp`.
- **Deconvolution routing**: `.validate_centroid_args()` forces
  `cfg$deconvolve = TRUE` for `intensity_method = "gaussian_area"` (logged as
  such). In `.peaks_combine()`, `deconvolve = TRUE` applies
  Gauss-Seidel tail subtraction (swept until `mu0` and `amp0` change by at most
  `1e-9` relative, at most 100 sweeps) only when a grouped peak splits into
  `length(segments) > 1L` segments. Unsplit singletons route through
  `.combine_unsplit_groups()` (delegating to `.peak_group_mzs()` and
  `.peak_group_intensities()`, with a shared flattened group-max fast path when
  `baseline_subtract = FALSE`, `weighted = TRUE`,
  `centroid_method = "weighted"`, `intensity_method = "func"`, and base function
  `base::max`, and pre-fit intensity gating on the single-pass Gaussian path),
  honoring all `centroid_method` (`"weighted"`, `"gaussian"`, `"func"`) and
  `intensity_method` (`"func"`, `"gaussian_apex"`, `"gaussian_area"`,
  `"trapezoid"`) combinations.
- **Tail-subtracted trapezoid integral and clamping**: Under `deconvolve = TRUE`
  and `intensity_method = "trapezoid"`, `.deconvolve_subpeaks()` integrates
  sub-peak `k` as the multiplet minus the converged tails of the other valid
  sub-peaks, clamped below at `0`, over `segs_local[has_tail | k]` (own segment
  plus every segment whose tail was subtracted), returned as `fit$trapezoid`.
- **Non-negative intensity weights**: `centroid_one_file()` requires
  `is.numeric(intensity_exponent)`, length 1, `!is.na()`, and `>= 0`.
  `.intensity_weights()` and `.peak_group_mzs()` normalize positive intensities
  by the group maximum before raising to `exponent` (preserving `exponent == 0`
  as all `1`s) so negative intensities never produce `NaN` and extreme scales do
  not overflow or underflow; non-finite weighted means fall back to `mzFun`.
- **Apex-centered log-quadratic Gaussian fit**: `.fit_gaussian_peak()` centers
  `y = log(i_c / apex_val)`, computes `amp = apex_val * exp(c0 - c1^2 / 4 c2)`,
  and checks `det_a > 1e-12 * s0 * s2 * s4` (scale-free PSD check) so sharp
  3-point peaks are retained while coincident m/z values fall back cleanly.
- **1D Morse-Smale prominence splitting**: `.split_peak_group()` subtracts the
  outer group baseline once and recurses via `.split_peak_group_rec()`, finding
  local maxima with half-window `hws` and splitting at the valley minimizing
  `valley / min(left_barrier, right_barrier)` when `peak_floor > 0`,
  `v_val < peak_floor` (preventing flat-plateau splits at `valley_ratio = 1`),
  and that ratio is `<= valley_ratio`. When `min(ints) >= 0`, all valleys with
  `v_val == 0` are cut in one pass before scoring (without one recursion level
  per peak); otherwise the first valley of lowest ratio is cut. A mirrored group
  gives mirrored segments unless two valleys have the same non-zero ratio:
  plateau maxima are flagged at both ends
  (`localMaxima()` forward and reversed) and a valley with tied minima is cut
  at the center of their span (`v_left`/`v_right`, one shared point for an odd
  span, two adjacent points for an even one). Splitting shares the valley
  index
  symmetrically (`seq_len(split_at)` and `split_at:length(idx)`), yielding exact
  reflection symmetry and 100% trapezoidal area conservation (full valley value
  at the shared boundary for continuous integration); on un-deconvolved hard
  splits with `intensity_method = "func"` and `base::sum`,
  `.adjust_shared_valley_sums()` subtracts half the shared valley intensity from
  each adjacent kept segment so discrete sums are also conserved. When
  `baseline_subtract = TRUE && did_split && !deconvolve`,
  `.combine_split_undec_baseline()` subtracts the parent group's outer edge
  baseline once on `grp_min:grp_max`, runs estimators on local sub-segments with
  `baseline_subtract = FALSE` (gating with raw `int_raw`), restores `grp_base`
  for `"gaussian_apex"`, and keeps `"func"` on raw intensities. The
  `min_datapoints` gate (points with `ints > 0`) lives in the gated
  `intensityFun` built by `.process_spectra_batches()`, unwrapped via
  `.unwrap_intensity_fun()`, evaluated vectorized for `base::max`/`base::sum` in
  `.eval_intensity_gate()`, and enforced uniformly on all-singleton spectra by
  `.combine_singletons()` (including non-`"func"` intensity methods when
  `min_dp == 1L || is.null(min_dp)`).
- **Outer-group baseline and neighbor extension in deconvolution**:
  `.deconvolve_subpeaks()` slices the local span `grp_min:grp_max` (avoiding a
  full-spectrum copy), subtracts the outer multiplet baseline once on that span
  (attaching `grp_base` and adding it back to `fit_k$apex`), extends segment `k`
  into neighbor `k +/- 1` only when `has_tail[k +/- 1]` is `TRUE`, recomputes
  invalid-fit fallbacks strictly on the original `segs_local[[k]]` points, and
  subtracts Gaussian tails only while a sub-peak has `valid = TRUE`. Invalid
  fits report `sigma = 0`, `amp = max(0, ints_adj)`. In
  `.combine_deconvolved_groups()`, `.weighted_centroid()` and
  `.trapezoid_area()` receive `baseline_subtract = FALSE` (no double
  subtraction) and the `"func"` branch calls the unwrapped `centroidr_base_fun`
  on `ints_corr + fit_j$grp_base` so heights stay on the raw intensity scale
  while gating uses raw counts.
- **Grouping parity and default scaling**: `domain_scaling` defaults to `"tof"`
  (`mz_ref = 100`) in `centroid_one_file()`, `.default_centroid_cfg()`,
  `.group_mz_domain()`, `.peaks_combine()`, and `inst/scripts/centroiding.R`.
  `.group_mz_domain(domain_scaling = "linear")` must equal
  `MsCoreUtils::group()` on raw m/z (left point, `>=`, same summation order).
- **Valid `min_datapoints_*`, `valley_hws`, and `batch_size`**: All must be
  integerish scalars `>= 1L` (fractions such as `1.5` must raise an error, never
  truncate silently).
- **Single points have no area**: `.trapezoid_area()` returns `0` for fewer
  than two points and for coincident m/z, `"gaussian_area"` falls back to it
  without a valid fit, and `.combine_singletons()` zeroes all-singleton spectra
  in both area modes. Never substitute a height for an area.

## Spectra, I/O, and XML (`R/centroid_one_file.R`, `R/process-spectra.R`, `R/xml-mzml.R`)

- **No self-overwrite or directory/empty paths**: `centroid_one_file()` rejects
  missing or directory inputs (`!file.exists(file) || dir.exists(file)`), empty
  or directory output paths (`!nzchar(outf) || dir.exists(outf)`), and
  self-overwrite (`normalizePath(outf) == normalizePath(file)`) by logging an
  error and returning `FALSE` before the existing-output skip check.
- **Existing output skip**: If `file.exists(outf)` (and `outf != file`), skip
  processing cleanly and return `TRUE`.
- **Metadata preservation**: Never drop spectrum metadata columns whose values
  equal `0` (for example `rtime = 0` or `polarity = 0`). When ensuring required
  downstream export columns (`basePeakIntensity`, `collisionEnergy`,
  `electronBeamEnergy`, `isolationWindowLowerOffset`,
  `isolationWindowUpperOffset`, plus `polarity = -1L` unknown-polarity
  fallback), initialize missing numeric columns with `NA_real_`.
- **MS3+ and non-MS1/MS2 scan preservation**: `.process_spectra()` centroids MS1
  (`msLevel == 1L`) and MS2 (`msLevel == 2L`) separately with their own
  tolerances while preserving spectra of any other `msLevel` (MS3+ or `NA`)
  and spectra with `centroided == TRUE` unmodified, retaining every scan's
  original chronological order (`order_map` / `full_order` in
  `.process_spectra()`). Every processed MS1/MS2 scan receives
  `centroided = TRUE`, also when no peak is left: it stays an empty centroid
  spectrum and its profile points are never written back.
- **Positive integer and Gaussian finiteness guards**: `.is_pos_int()` enforces
  `x <= .Machine$integer.max` alongside `x >= 1 && x %% 1 == 0` so integer
  coercion never yields `NA_integer_`; `.fit_gaussian_peak()` rejects any fit
  whose `amp`, `apex`, `sigma`, or `area` is non-finite (falling back to
  weighted/observed values).
- **Peak picking provenance**: every export goes through `.export_mzml()`,
  which appends a processing step naming "centroid" when
  `any(.profile_levels(spectra) %in% 1:2)`, so Spectra writes `MS:1000035`
  (peak picking) into `<dataProcessingList>`; a file whose spectra were all
  passed through must not claim it.
- **Batch temp isolation & single-batch fast path**:
  `.process_spectra_batches()` slices scans using `cfg$batch_size` (default
  `4096L`), writes per-batch temp files inside `tempfile("tmp_", tmpdir = outd)`
  with `on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)`. Single-batch
  (`n_batches == 1L`) exports avoid re-reading and re-exporting.
- **Atomic XML rewrite order, index recomputation, and streaming**:
  `.process_spectra_batches()` runs
  `.fix_xml(tmp_outf, run_id_name = basename(outf))` on the sibling temporary
  file *before* `.replace_file(tmp_outf, outf)` moves it to the final target
  path, so an XML error never leaves an unfixed output file. `.fix_xml()`
  converts `basename(outf)` to an NCName with `.run_id()` for `<run id="...">`,
  normalizes `nan`/`-nan`/`inf`/`-inf` to valid `xs:double` literals, shifts
  every indexedmzML `<offset>` and `<indexListOffset>` by the run id byte delta
  (skipping pass-1 offset shifting and calling `.recompute_index_offsets()` if
  length-changing `-nan` literals occurred, matching anchored `\sid="..."`
  separately under `offsets$spectrum` vs `offsets$chromatogram` keyed by
  `<index name="...">`), hashes `<fileChecksum>` inline via
  `.emit_chunk_with_checksum()` (flushing right after `<fileChecksum>` and
  calling `digest::digest(out_path, algo = "sha1", file = TRUE)` with
  `length = Inf` so files exceeding 2 GiB hash cleanly in streaming chunks),
  streams in `65536`-line chunks in binary mode (`"rb"`/`"wb"`) preserving the
  input file's EOL (`"\n"` vs `"\r\n"`), and swaps atomically via
  `.replace_file()`.

## Logging and Package Hooks

- **No startup side effects**: `R/CentroidR-package.R` defines `.onLoad()` only;
  do not re-add `.onAttach()`.
- **Logger restoration**: `.centroidr_log` lives in an internal `local()`
  environment with stdout default `.appender_stdout` and helper
  `.is_default_logger()`. `setup_logger()` returns the prior state invisibly and
  `restore_logger(state = NULL)` restores it (resetting to stdout at `INFO` when
  called with no arguments). `centroid_one_file()` restores the logger on exit
  (`on.exit()`), *after* the `tryCatch()` error handler logs failures to
  `centroiding.log`. `.process_spectra_batches()` restores the logger
  conditionally only when called standalone with `.is_default_logger()` `TRUE`.
  Tests calling `centroid_one_file()` must call `centroidr_reset_logging()` from
  `helper-logging.R` in case of assertions inspecting logs or cleaning temp
  directories.

## CLI (`inst/scripts/centroiding.R`)

- **XML offset validation**: `.shift_index_offsets()` and
  `.rewrite_index_offsets()` share `.INDEX_OFFSET_TAG`, `.INDEX_OFFSET_RE`,
  `.INDEX_LIST_OFFSET_TAG`, and `.INDEX_LIST_OFFSET_RE`. Both raise
  `"Malformed indexedmzML offset element: ..."` on invalid `<offset>` or
  `<indexListOffset>` syntax/numeric values (and `.rewrite_index_offsets()` also
  rejects `<offset>` missing `idRef` or `<indexListOffset>` when `<indexList>`
  is absent).
- **Testability guard**: Top-level execution is guarded by
  `if (sys.nframe() == 0L)` so `tinytest` can `source()` and unit-test
  `parse_cli_args()` and `run_cli()`.
- **Exit statuses and strict parsing**:
  - `0L`: `--help` or successful processing (with `--workers` parallelizing
    `--directory` runs via `BiocParallel::SnowParam()`, giving each worker an
    isolated temp log via `options(centroidr.log_file = ...)` appended
    sequentially in file order to `centroiding.log`, and `--batch-size`
    forwarded to `centroid_one_file()`).
  - `1L`: missing file, missing/empty directory, or `centroid_one_file()`
    returning `FALSE`/erroring.
  - `2L`: invalid flags, missing flag value, mutually exclusive
    `--file`/`--directory` error, missing `--pattern`/`--replacement`, or
    malformed integer/numeric/boolean values.
- Reject non-integer strings for integer flags, `NA`/`Inf`/blank for numeric
  flags, and anything outside `TRUE`/`T`/`FALSE`/`F` (case-insensitive) for
  boolean flags.

## Tests and CI

- **Dual working-directory support**: All `inst/tinytest/test-*.R` files load
  `helper-logging.R` with `if (file.exists("helper-logging.R"))` else
  `"inst/tinytest/helper-logging.R"`, and `test-centroid-cli.R` resolves
  `inst/scripts/centroiding.R` across both working tree and `R CMD check`
  (`../scripts/centroiding.R` / `system.file(...)`).
- **No external dev/test packages**: Tests run under `R CMD check` with only
  `DESCRIPTION` packages installed (`tinytest` in `Suggests`).
- **Windows-valid fixture filenames**: On-disk test fixture filenames must be
  valid on Windows NTFS (never use `< > : " / \ | ? *` in filenames on disk;
  test XML/string escaping helpers with those characters in memory).
- **CI gates**: `R-CMD-check.yaml` fails on `"warning"`; `test-coverage.yaml`
  fails on any `lintr` issue or `covr` coverage `< 99%`; `codecov.yml` sets
  `informational: false`.
