# Invariants

Constraints that are easy to break and not obvious from one function. Each has
a test; if a change needs to violate one, it changes results and belongs in
`NEWS.md`.

## Peak math (`R/peak-math.R`, `R/peaks-combine.R`)

- **Grouping**: a new group starts where `m' - m >= delta(m)`, evaluated at the
  left point. `domain_scaling = "linear"` must equal `MsCoreUtils::group()` on
  raw m/z. `"tof"` (`mz_ref = 100`) is the default in `centroid_one_file()`,
  `.default_centroid_cfg()`, `.group_mz_domain()`, `.peaks_combine()`, and the
  CLI.
- **Splitting**: a valley is cut when `valley / min(left_max, right_max)` is at
  most `valley_ratio`, with the maxima taken up to the next strictly deeper
  valley. Zero valleys are all cut in one pass (no recursion level per peak).
  Adjacent segments share the valley point. A mirrored group gives mirrored
  segments: plateau maxima are flagged at both ends and tied minima are cut at
  the center of their span. The one exception is two valleys with the same
  non-zero ratio (first wins).
- **Shared valley point**: with `int_fun = sum`, no deconvolution, and a hard
  split, `.adjust_shared_valley_sums()` removes half the valley intensity from
  each side so sums are conserved.
- **`amp` is not `apex`**: `.fit_gaussian_peak()` returns the net amplitude
  `amp` and `apex = amp + base_applied`. Areas and subtracted tails use `amp`;
  only `"gaussian_apex"` reports `apex`.
- **Gaussian fit**: log-quadratic, centered on the apex, weights `I^2`, points
  with at least 5% of the apex. No valid fit (fewer than 3 points, not concave,
  vertex outside the points, non-finite result) falls back to the weighted mean
  and the observed maximum.
- **Deconvolution**: runs only on groups that split. Only sub-peaks with a
  valid fit have their tail subtracted from the others; sweeps repeat until
  `mu` and `amp` change by at most `1e-9` relative (100 sweeps at most).
  `intensity_method = "gaussian_area"` forces `deconvolve = TRUE` in
  `.validate_centroid_args()`.
- **Baseline**: the parent group's edge baseline is subtracted once, before
  splitting; estimators on sub-peaks then run with `baseline_subtract = FALSE`.
  `"gaussian_apex"` adds it back, areas stay net, `"func"` uses raw
  intensities.
- **Gaussian area** falls back to the trapezoidal area above
  `.MAX_AREA_EXTRAPOLATION` (1.25) times it; m/z, apex, and tails keep the fit.
- **Tied valley minima**: each side gets half of the strip between them, so
  trapezoidal areas are conserved.
- **Areas**: a single point, or points of identical m/z, have area `0`. Never
  report a height where an area is expected. Deconvolved `"trapezoid"`
  integrates the whole split group minus the other tails, clamped at `0`.
- **Gating**: a peak needs `min_datapoints` points with raw intensity `> 0`
  and a positive `int_fun` value, whatever the estimators, including
  single-point groups.
- **Weights**: intensities are divided by the group maximum before the
  exponent, negative ones never produce `NaN`, and a non-finite weighted mean
  falls back to `mz_fun`.
- **Integer arguments** (`min_datapoints_*`, `valley_hws`, `batch_size`) must
  be whole numbers `>= 1`; `1.5` is an error, never truncated.

## Spectra and mzML (`R/centroid_one_file.R`, `R/process-spectra.R`, `R/xml-mzml.R`)

- **Paths**: a missing or directory input, an empty or directory output, and an
  output equal to the input return `FALSE`. An existing output is skipped and
  returns `TRUE`.
- **What is centroided**: MS1 and MS2 spectra not flagged `centroided = TRUE`.
  Everything else is copied unchanged. Order of spectra is preserved. Every
  processed spectrum is flagged centroided, also when it ends up empty; profile
  points are never written back.
- **Metadata**: values equal to `0` (`rtime = 0`, `polarity = 0`) are data, not
  missing. Missing export columns are filled with `NA_real_`, unknown polarity
  with `-1L`.
- **Provenance**: every export goes through `.export_mzml()`, which records
  peak picking (`MS:1000035`) only when something was centroided.
- **Restored metadata**: `.spectrum_edits()` is indexed by spectrum position.
  Activation and total ion current come from the input, areas lose their unit.
  File-level metadata is copied unless mzR wrote the input (duplicate XML ids).
- **Batches**: output must not depend on `batch_size`; mzR renumbers scans per
  file, so `acquisitionNum` and `precScanNum` are taken from the input.
- **Atomic output**: batches are written to a temp directory next to the
  output, removed on exit. `.fix_xml()` runs on the temp file before
  `.replace_file()` moves it, so a failure never leaves a half-fixed output.
- **`.fix_xml()`** streams in binary mode, keeps the input EOL, writes
  `<run id>` as an NCName (`.run_id()`), turns `nan`/`inf` literals into valid
  `xs:double`, keeps every `<offset>` and `<indexListOffset>` pointing at its
  element, and recomputes the SHA-1 `<fileChecksum>`. Malformed offset elements
  are an error.

## Logging and CLI

- `.onLoad()` only; no `.onAttach()`.
- `centroid_one_file()` restores the previous logger on exit, after the error
  handler has logged. Tests that call it must call `centroidr_reset_logging()`
  (`helper-logging.R`) before inspecting logs or deleting temp directories.
- `inst/scripts/centroiding.R` has no dependencies beyond the package, runs its
  top level only under `sys.nframe() == 0L` (so tests can `source()` it), and
  exits `0` on success or `--help`, `1` on input or processing failure, `2` on
  usage errors. Option values are parsed strictly: no partial integers, no
  `NA`/`Inf` numbers, booleans only `TRUE`/`T`/`FALSE`/`F`.
- With `--workers`, each worker logs to its own file; logs are appended to
  `centroiding.log` in file order.

## Tests and CI

- Tests must run from the source tree and under `R CMD check`: load
  `helper-logging.R` and locate `centroiding.R` relative to either.
- Fixture file names must be valid on Windows (none of `< > : " / \ | ? *`).
- CI fails on any `R CMD check` warning, any `lintr` issue, or coverage below
  99%.
