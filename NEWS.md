# CentroidR

## CentroidR 0.0.0.9005

- The exported `mzML` records peak picking (`MS:1000035`) in its
  `<dataProcessingList>` when at least one spectrum was centroided. Centroided
  files carried no trace of the processing that produced them.
- Documentation: `mz_tol_da_*` should be about 1.5 times the profile point
  spacing at `mz_ref`, not equal to it. With a tolerance equal to the spacing
  and `mz_tol_ppm_* = 0`, nearly every point of a TOF spectrum forms its own
  group.
- Valley splitting no longer depends on the direction of the m/z axis. Tied
  valley minima (common once `baseline_subtract = TRUE` clamps intensities to
  zero) were split at the first one and plateau maxima counted at their first
  point only; ties are now split at their center and plateaus flagged at both
  ends.
- A spectrum in which no peak passes the filters is written as an empty
  centroid spectrum. Its profile points with intensity > 0 used to be restored
  and the spectrum kept flagged as profile, so one output file mixed centroid
  and profile spectra.
- `intensity_method = "gaussian_area"` implies `deconvolve = TRUE`. Without tail
  subtraction the Gaussian fitted to each sub-peak of a split group included
  its neighbors' tails and overestimated the area (+19% for an equal doublet
  3 sigma apart).
- `intensity_method = "gaussian_area"` and `"trapezoid"` report zero area for a
  peak of a single point (and for points of identical m/z), which drops it. They
  reported its height, a value in other units and orders of magnitude above the
  areas in the same spectrum.
- `deconvolve = TRUE` with `intensity_method = "trapezoid"` integrates each
  sub-peak over the whole split group after subtracting the other tails. It
  integrated the sub-peak's own segment only, which cut off its own tails (-11%
  for an equal doublet 3 sigma apart).
- Spectra already flagged `centroided = TRUE` in the input are passed through
  unmodified. They were grouped like profile points, which merged centroids
  closer than the tolerance into one peak.
- `deconvolve = TRUE` repeats the Gauss-Seidel tail subtraction until m/z and
  amplitudes are stable instead of stopping after two passes. Two passes left
  an equal doublet 2.5 sigma apart with amplitudes off by -11% and +4% and
  Gaussian areas off by -21% and +19%.
- Valley splitting cuts a group at all zero-intensity valleys in one pass. A
  continuously sampled spectrum with zeros between its peaks needed one
  recursion level per peak and failed with a stack overflow beyond a few
  thousand peaks.
- Harden peak math, deconvolution, path guards, and streaming mzML indexing:
  stream SHA-1 `<fileChecksum>` for files exceeding 2 GiB, share split-valley
  points symmetrically with sum conservation, isolate per-worker CLI logs,
  remove duplicate metadata aggregation, and default unknown spectrum polarity
  to `-1L`.
- Reduce memory allocation and runtime in `.peaks_combine()`,
  `.eval_intensity_gate()`, and `.fit_gaussian_peak()` via direct factor
  splitting, radix-sorted group maxima, and skipping unused trapezoidal fallback
  area integration when `intensity_method != "gaussian_area"`.
- Raise CI coverage floor to 99%, add executable examples in
  `centroid_one_file()`, and fix roxygen formatting for `valley_hws`.
- Switch default `domain_scaling` from `"legacy"` to `"tof"` (`mz_ref = 100`)
  and document analyzer presets for TOF, Orbitrap (`mz_ref = 200`), and FT-ICR
  (`mz_ref = 400`) in `centroid_one_file()`, `README.qmd`, and the user guide
  article (`vignettes/articles/centroiding-guide.qmd`).
- Add `digest` to `inst/Dockerfile` and `CONTRIBUTING.md`.
- Make output publishing atomic across XML rewriting: `.fix_xml()` now runs on
  the sibling temporary file before `.replace_file()` moves it to the target
  path, so an XML error or interruption never leaves an unfixed output file.
- Enforce `min_datapoints_ms*` and custom `intensity_method` / `int_fun_ms*`
  gating uniformly on isolated single-point groups as well as multi-point
  groups, while keeping the zero-copy fast path for `min_datapoints_ms* = 1L`
  with `intensity_method = "func"`.
- Normalize ProteoWizard/mzR non-`xs:double` literals (`inf`, `-inf`, `-nan`)
  alongside `nan` in `.fix_xml()`, recomputing indexedmzML byte offsets when
  `-nan` shortens byte lengths.
- Speed up pure-R processing by slicing MS levels directly, skipping empty MS
  levels, avoiding split-list wrapping when no group splits, adding vectorized
  `base::max`/`base::sum` intensity gating, guarding XML literal regex scans,
  and deferring Gaussian fallback centroid calculation until needed.
- Expose `batch_size = 4096L` in `centroid_one_file()` and `--batch-size` and
  `--workers` (via `BiocParallel::SnowParam()`) in `inst/scripts/centroiding.R`.
- Harden edge-case handling: sort non-monotonic `m/z` values uniformly across
  all `domain_scaling` modes, reject non-finite `m/z` in `.group_mz_domain()`,
  filter non-finite (`NaN`/`Inf`) peaks consistently in `.peaks_combine()`, and
  validate indexedmzML `<offset>`, `<indexListOffset>`, and
  `<fileChecksum>` elements in `.fix_xml()`.
- The indexedmzML SHA-1 `<fileChecksum>` is recomputed after the `<run id>`
  rewrite. Adds `digest` to Imports.
- `<run id>` is written as a valid XML NCName: characters outside
  `[A-Za-z0-9._-]` become `_`, and `_` is prepended when the file name does not
  start with a letter or `_`.
- The log-quadratic Gaussian fit (`centroid_method = "gaussian"`) is weighted by
  $y^2$ as in Guo (2011) instead of $y^p$ with `intensity_exponent`;
  `intensity_exponent` only affects the power-weighted mean.
- Fix indexedmzML byte offsets after the `<run id>` rewrite; every index entry
  pointed as many bytes away from its element as the output file name differs in
  length from `Experiment_1`.
- `deconvolve = TRUE` subtracts Gaussian tails only from sub-peaks with a valid
  log-quadratic fit. Sub-peaks without one used `int_fun_ms*` (for example
  `sum`) as amplitude and half their m/z range as width, which shifted the m/z
  and apex of neighboring peaks. Without a valid fit, `"gaussian_apex"` now
  reports the observed maximum instead of `int_fun_ms*`.
- `domain_scaling` `"linear"`, `"tof"`, `"orbitrap"`, and `"fticr"` use the
  boundary rule of `MsCoreUtils::group()` (left point, `>=`); `"linear"` now
  equals `"legacy"` with `time_domain = FALSE`.
- Valley splitting uses the same edge-baseline rule as the estimators under
  `baseline_subtract = TRUE`.
- Document the effective tolerance of `domain_scaling = "legacy"` with
  `time_domain = TRUE`, which is about twice the nominal Da and ppm values and
  depends on the lowest m/z of each spectrum.
- Replace immediate-neighbor valley scoring in `.split_peak_group()` with a 1D
  Morse-Smale topological prominence (watershed basin) saddle ratio so small
  noise ripples inside a valley no longer prevent splitting two well-separated
  major peaks.
- Add `centroid_method = c("weighted", "gaussian", "func")` implementing an
  apex-centered weighted log-quadratic (Guo-Caruana) Gaussian estimator that
  eliminates sampling-phase (pixel-locking) and asymmetric truncation $m/z$
  bias, with automatic fallback on $< 3$ points or non-concave profiles.
- Add
  `intensity_method = c("func", "gaussian_apex", "gaussian_area", "trapezoid")`
  to support continuous log-quadratic apex interpolation (eliminating
  picket-fence intensity attenuation), analytical Gaussian peak area
  ($A\sigma\sqrt{2\pi}$), and numerical trapezoidal integration.
- Add `deconvolve = TRUE` to perform 2-pass Gauss-Seidel Gaussian tail
  subtraction across split multiplet sub-peaks before estimating centroids and
  abundances.
- Add `domain_scaling = c("tof", "orbitrap", "fticr", "linear", "legacy")` and
  `mz_ref` for exact local Jacobian mass-analyzer spacing laws
  ($\Delta m \propto m^\alpha$ with $\alpha \in \{0, 0.5, 1.5, 2.0\}$) directly
  in $m/z$ space without $2 \times$ ppm distortion or sensitivity to `min(mz)`.
- Add `valley_ratio`, `valley_hws`, and `baseline_subtract` parameters to
  `centroid_one_file()` and the CLI (`inst/scripts/centroiding.R`) for local
  edge-baseline subtraction and fine-grained valley splitting control.
- Fix `.fit_gaussian_peak()` and `.deconvolve_subpeaks()` so net Gaussian
  amplitude and continuous apex above baseline remain distinct, preventing
  baseline-inflated Gaussian areas and deconvolved tail subtraction.
- Route unsplit peak groups cleanly and support all
  `centroid_method`/`intensity_method` combinations under `deconvolve = TRUE`;
  enforce `intensity_exponent >= 0` and clamp negative intensities in weight and
  trapezoidal calculations.
- Refuse in-place self-overwrite when `pattern`/`replacement` resolves `outf` to
  the input `file` (returning `FALSE`), preserve valid zero-valued spectrum
  metadata (such as `rtime = 0`), preserve MS3+ and missing-level scans
  unmodified in original acquisition order, isolate batch temporary files per
  run, and skip redundant single-batch re-export.
- Remove package startup banner (`.onAttach()`).
- Enforce non-zero CLI exit codes (`1` on runtime/input failure, `2` on invalid
  options or usage) and strict option parsing in `inst/scripts/centroiding.R`.

## CentroidR 0.0.0.9004

- Drop external `logger` and `optparse` dependencies in favour of
  zero-dependency base R logging and CLI argument parsing.
- Vectorize peak-group local-maxima screening, intensity weighting, and metadata
  aggregation (`list2DF()`), skip empty MS levels in `.process_spectra()`, pass
  `BiocParallel::SerialParam()` consistently, and avoid redundant re-export on
  single-batch files.
- Add EDAM ontology annotations (`topic_3172`, `topic_0153`, `topic_0154`,
  `topic_3370`, `operation_3215`, `operation_3214`, `operation_3695`,
  `data_0943`, `data_2536`, `format_3244`) across `DESCRIPTION`,
  `codemeta.json`, `CITATION.cff`, documentation, and container metadata.
- Fix centroid m/z/intensity alignment bug.
- Add regression tests for the reported m/z 164.0528 case.
- Reduce centroid allocation overhead for faster, leaner processing.
- Split dense profile peaks at local valleys so close peaks centroid separately.
  (#52)
- `pattern` in `centroid_one_file()` is now honoured as the regular expression
  the documentation describes, instead of being matched literally.
- Fix the command line script, which recursed infinitely on every run because
  its null-coalescing operator called itself.
- The output file is now published with an atomic rename, so a run that fails
  part way through no longer leaves a truncated file that later runs would
  mistake for finished work.
- `min_datapoints_ms1` and `min_datapoints_ms2` must now be whole numbers of at
  least 1. Zero and negative thresholds used to be accepted and centroided peak
  groups that held no data at all, and a fractional threshold such as 1.5 can
  never be reached.
- `centroid_one_file()` now returns the logger to the console when it finishes.
  A finished run no longer keeps capturing messages that other code logs later,
  and a log file whose directory has since been deleted no longer turns every
  subsequent logging call in the session into an error.

## CentroidR 0.0.0.9003

- Update package metadata for version 0.0.0.9003 and dependencies.

## CentroidR 0.0.0.9002

- Fix NaN values in mzML files originating from .wiff2 (#6).

--------------------------------------------------------------------------------

## CentroidR 0.0.0.9001

- Fixed NaN in mzMLs originating from .wiff2 (#6), see
  <https://github.com/sneumann/mzR/issues/307>

## CentroidR 0.0.0.9000

- Initial version.
