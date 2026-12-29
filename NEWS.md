# CentroidR

## CentroidR 0.0.0.9005

Results differ from 0.0.0.9004 with default arguments. `domain_scaling =
"legacy"` reproduces the earlier grouping.

- Directory runs reject duplicate output paths before processing any files.
- Truncated activation or file content blocks now stop export instead of
  hanging. Large valid `batch_size` and `valley_hws` values no longer overflow.

### Grouping

- New `domain_scaling` (`"tof"`, `"orbitrap"`, `"fticr"`, `"linear"`,
  `"legacy"`) and `mz_ref`: the tolerance follows the analyzer's sampling law,
  $\delta(m) = t (m / m_{ref})^\alpha + 10^{-6} p\,m$. The default changes
  from the `sqrt(m)` grouping of 0.0.0.9004 (now `"legacy"`) to `"tof"` with
  `mz_ref = 100`. The effective tolerance of `"legacy"` is about twice the
  nominal one and depends on the lowest m/z of each spectrum.
- `mz_tol_da_*` should be about 1.5 times the profile point spacing at
  `mz_ref`. At one spacing or less, nearly every point forms its own group.
- Unsorted m/z values are sorted, and non-finite m/z or intensity values are
  dropped, before grouping.

### Splitting

- New `valley_ratio`, `valley_hws`, and `baseline_subtract`.
- A valley is scored against the highest maxima on each side up to the next
  deeper valley, instead of its immediate neighbors, so a noise ripple inside
  a valley no longer prevents a split.
- A group is cut at all its zero-intensity valleys in one pass, and splitting
  uses an explicit iterative stack with linear valley scoring so continuous
  non-zero-floor profile spectra with thousands of peaks no longer overflow the
  stack.
- The split does not depend on the direction of the m/z axis: tied valley
  minima are cut at their center and plateau maxima are found from both ends.
  Maxima separated by at most `valley_hws` profile points are never split,
  even when tied in intensity, matching `.split_spectrum_groups()`.

### Estimation

- When two neighboring sub-peaks lack valid Gaussian fits, both area
  estimators now share the strip between tied minima equally even with
  deconvolution enabled.
- New `centroid_method` (`"weighted"`, `"gaussian"`, `"func"`): `"gaussian"`
  is a log-quadratic fit weighted by $I^2$ (Caruana 1986, Guo 2011) that falls
  back to the weighted mean without a valid fit.
- New `intensity_method` (`"func"`, `"gaussian_apex"`, `"gaussian_area"`,
  `"trapezoid"`).
- New `deconvolve`: sub-peaks of a split group are refitted after subtracting
  the Gaussian tails of the others, until m/z and amplitudes are stable. Only
  sub-peaks with a valid fit are subtracted.
- `"gaussian_area"` implies `deconvolve = TRUE`; without tail subtraction the
  area of an equal doublet 3 sigma apart is 19% too high.
- `"trapezoid"` with `deconvolve = TRUE` integrates each sub-peak over the
  whole split group.
- `"gaussian_area"` reports the trapezoidal area when the points hold less than
  80% of the fitted area. An unsplit doublet 4 sigma apart used to get 1.9 times
  its area, and flat noise typically more than twice.
- `"trapezoid"` no longer loses or double-counts area across tied valley
  minima, including non-contiguous even-span tied valleys.
- `"gaussian_area"` and `"trapezoid"` report zero area for a peak of a single
  point, which drops it.
- `intensity_exponent` must be at least 0.
- `min_datapoints_ms*` and the positive-intensity filter apply to single-point
  groups as to any other, for every estimator.

### Spectra and files

- Files with more spectra than `batch_size` (4096 by default) no longer lose the
  precursor scan of MS2 spectra or refer to a wrong one. Peaks were not
  affected; files that rely on `<precursor spectrumRef>` should be processed
  again.
- Peaks are always sorted by m/z. `centroid_method = "gaussian"` with
  `deconvolve = TRUE` could swap two noisy neighbors.
- The dissociation method and all other activation parameters are those of the
  input. Every spectrum with a collision energy used to be written as
  collision-induced dissociation, HCD included.
- Source files, instrument, software, start time, and earlier data processing
  are copied from the input, unless mzR wrote it.
- `<fileContent>` edits are restricted strictly to `<fileContent>` (leaving
  `<referenceableParamGroup>` entries intact), and `MS:1000127` (`centroid
  spectrum`) is added when MS1/MS2 are centroided alongside MS3+ profile
  spectra.
- Total ion current is that of the input spectrum, instead of the sum of the
  reported intensities.
- Areas are no longer labeled as detector counts.
- Spectra already flagged `centroided = TRUE` are copied unchanged instead of
  being grouped again, as are MS3+ spectra and spectra without an MS level.
  The order of spectra is kept.
- A spectrum in which no peak passes the filters is written as an empty
  centroid spectrum. Its profile points used to be written back.
- Metadata equal to zero (such as `rtime = 0`) is kept; unknown polarity is
  written as `-1`.
- The output records peak picking (`MS:1000035`) in `<dataProcessingList>`.
- `<run id>` is a valid XML NCName, the indexedmzML byte offsets point at their
  elements again after the `<run id>` rewrite, and the SHA-1 `<fileChecksum>`
  is recomputed (also for files above 2 GiB). Adds `digest` to Imports.
- `inf`, `-inf`, and `-nan` literals written by mzR are replaced by valid
  `xs:double` values, as `nan` already was.
- The output is fixed before it is moved into place, so a failure never leaves
  an unfinished file at the output path.
- An output path equal to the input path is refused (`FALSE`).
- New `batch_size` (default `4096L`).

### Command line

- New `--batch-size` and `--workers` (files of a directory in parallel).
- Exit status `1` on input or processing failure and `2` on usage errors;
  option values are parsed strictly.

### Other

- No startup message.
- Faster and leaner processing of large spectra.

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
