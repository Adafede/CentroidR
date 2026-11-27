# CentroidR audit

Branch `audit/scientific-consistency`, base `7fbdd87`. Baseline: `air`, `jarl`,
`lintr` clean; tinytest 675/675 passing. Final: see section 8.

## 1. Coverage ledger

  | File                                                                                                                           | Reviewed                            | Findings                                                         |
  | ---                                                                                                                            | ---                                 | ---                                                              |
  | `R/centroid_one_file.R`                                                                                                        | y                                   | F1-F11, F15, F17, F19, F21, F22                                  |
  | `R/CentroidR-package.R`                                                                                                        | y                                   | F20                                                              |
  | `inst/scripts/centroiding.R`                                                                                                   | y                                   | F12                                                              |
  | `inst/tinytest/helper-logging.R`                                                                                               | y                                   | F18                                                              |
  | `inst/tinytest/test-centroid-batching.R`                                                                                       | y                                   | F18                                                              |
  | `inst/tinytest/test-centroid-cli.R`                                                                                            | y                                   | F12                                                              |
  | `inst/tinytest/test-centroid-file-handling.R`                                                                                  | y                                   | F18                                                              |
  | `inst/tinytest/test-centroid-keep-empty.R`                                                                                     | y                                   | F3, F18                                                          |
  | `inst/tinytest/test-centroid-logging.R`                                                                                        | y                                   | F18                                                              |
  | `inst/tinytest/test-centroid-math-algorithms.R`                                                                                | y                                   | F2, F4, F18                                                      |
  | `inst/tinytest/test-centroid-min-datapoints.R`                                                                                 | y                                   | F18                                                              |
  | `inst/tinytest/test-centroid-parameter-regressions.R`                                                                          | y                                   | 0                                                                |
  | `inst/tinytest/test-centroid-peak-alignment.R` (was `test-centroid-indexing-bug.R`)                                            | y                                   | F18                                                              |
  | `inst/tinytest/test-centroid-peak-group-estimators.R` (was `test_CentroidR.R`)                                                 | y                                   | F10, F18                                                         |
  | `inst/tinytest/test-centroid-peak-group-metadata.R`                                                                            | y                                   | F18                                                              |
  | `inst/tinytest/test-centroid-peaks-combine.R`                                                                                  | y                                   | F18                                                              |
  | `inst/tinytest/test-centroid-pipeline.R`                                                                                       | y                                   | F1, F18                                                          |
  | `inst/tinytest/test-centroid-split-peak-group.R`                                                                               | y                                   | F5, F18                                                          |
  | `tests/tinytest.R`                                                                                                             | y                                   | 0                                                                |
  | `man/centroid_one_file.Rd`                                                                                                     | y (generated)                       | F6, F7                                                           |
  | `man/CentroidR-package.Rd`                                                                                                     | y (generated)                       | 0                                                                |
  | `man/figures/logo.svg`                                                                                                         | N/A (image)                         | 0                                                                |
  | `README.qmd`, `README.md`                                                                                                      | y                                   | F9                                                               |
  | `NEWS.md`                                                                                                                      | y                                   | entries added for F1-F5, F15, F17, F19, F21                      |
  | `DESCRIPTION`                                                                                                                  | y                                   | `digest` added to Imports (F17)                                  |
  | `NAMESPACE`                                                                                                                    | y (generated)                       | 0                                                                |
  | `CITATION.cff`, `inst/CITATION`, `codemeta.json`                                                                               | y                                   | regenerated (digest); codemetar license mapping overridden       |
  | `grateful-refs.bib`                                                                                                            | y (generated by `grateful`)         | 0                                                                |
  | `CONTRIBUTING.md`                                                                                                              | y                                   | 0                                                                |
  | `LICENSE.md`                                                                                                                   | N/A (license text)                  | 0                                                                |
  | `AGENTS.md`, `.agents/invariants.md`, `.agents/playbooks.md`                                                                   | y (kept; referenced and maintained) | F5, F2, F1 (invariants updated)                                  |
  | `inst/WORDLIST`                                                                                                                | y                                   | new terms added                                                  |
  | `inst/Dockerfile`, `.dockerignore`                                                                                             | y                                   | 0                                                                |
  | `.github/workflows/docker.yml`                                                                                                 | y                                   | F16                                                              |
  | other `.github/workflows/*`, `.github/*.yml`                                                                                   | y                                   | 0                                                                |
  | `.Rbuildignore`, `.gitignore`, `.lintr`, `.air.toml`, `prek.toml`, `codecov.yml`, `renovate.json`, `altdoc/quarto_website.yml` | y                                   | 0                                                                |

## 2. Findings

Severity: CRITICAL wrong results; MAJOR wrong in edge cases or misleading; MINOR
naming/docs.

  | ID  | Sev      | Cat      | Location                                         | Description                                                                                                                                                                                                                                            | Evidence                                                                                                        | Fix                                                                                                                         | Commit               |
  | --- | ---      | ---      | ---                                              | ---                                                                                                                                                                                                                                                    | ---                                                                                                             | ---                                                                                                                         | ---                  |
  | F1  | MAJOR    | impl     | `.rewrite_xml_stream()`                          | Run-id rewrite changes header byte length; indexedmzML `<offset>`/`<indexListOffset>` not updated. For `a.mzML` every offset pointed at `rum index=` instead of `<spectrum index=`.                                                                    | `check_mzml_index()` in `test-centroid-pipeline.R` (input passes, output failed)                                | Shift offsets by the run-id byte-length difference                                                                          | `3d8b8f8`            |
  | F2  | CRITICAL | math     | `.fit_gaussian_peak()`, `.deconvolve_subpeaks()` | Sub-peaks without a valid fit used `intensityFun()` (e.g. `sum`) as amplitude/apex and `range/2` as sigma; their "tail" was subtracted from neighbors, biasing m/z and apex. Under the `min_datapoints` gate the same tail was silently zero.          | Gaussian (mu 100, A 1e4) + 2-point spike: mu 99.99994827 / 99.99991766, apex 9854 / 9750 depending on `int_fun` | Tails only from valid fits; fallback height = observed max; drop unused `intensityFun` arg                                  | `665a24b`            |
  | F3  | MAJOR    | impl     | `.keep_empty()`                                  | `pk[pk[, "intensity"] > 0, ]` turns NaN intensity into an all-NA row.                                                                                                                                                                                  | test in `test-centroid-keep-empty.R` (2 rows, NA present)                                                       | `which()`                                                                                                                   | `ddda0fc`            |
  | F4  | MINOR    | impl     | `.group_mz_domain()`                             | Jacobian modes used midpoint and `>`; `MsCoreUtils::group()` uses left point and `>=`. `"linear"` != `"legacy"`/`time_domain = FALSE` at the boundary.                                                                                                 | `c(100, 100.0030000149)`: legacy `1 2`, linear `1 1`                                                            | Same rule and summation order; 500-spectrum differential test                                                               | `77f75cc`            |
  | F5  | MAJOR    | impl     | `.split_peak_group()`                            | Private copy of edge-baseline rule without `base < max(ints)`; erased doublets whose edges are apices.                                                                                                                                                 | `c(10, 1, 10)` split only without `baseline_subtract`                                                           | Call `.subtract_baseline()`                                                                                                 | `0613824`            |
  | F6  | MAJOR    | semantic | default `domain_scaling = "legacy"`              | Tolerance applied on sqrt(m) with `t / sqrt(m_min)`: effective delta ~ `2 t sqrt(m/m_min) + 2e-6 p m`, i.e. 2x nominal and dependent on each spectrum's lowest m/z. Docs said "m/z tolerance in Daltons".                                              | Bisection: 0.00600 at m/z 100 (min 100); 0.02401 at m/z 900 (min 100); 0.01400 at m/z 900 (min 899)             | Documented; behavior unchanged (Q1)                                                                                         | `b453d65`            |
  | F7  | MAJOR    | semantic | roxygen `@param`                                 | `mz_fun_ms*` "ignored if mz_weighted = TRUE" (false: used by `"func"` and zero-weight fallback); `time_domain` "for m/z weighting" (it is grouping, legacy only); `intensity_exponent` silent on Gaussian-fit weights; `int_fun_ms*` silent on gating. | code paths in `.peak_group_mzs()`, `.group_mz_domain()`, `.fit_gaussian_peak()`                                 | Rewritten with equations                                                                                                    | `b453d65`            |
  | F8  | MAJOR    | semantic | `intensity_method` area modes                    | `"trapezoid"`/`"gaussian_area"` return intensity x m/z, but single-point groups and spectra without any grouped points return heights. Mixed units in one spectrum.                                                                                    | `.trapezoid_area(100, 35) == 35`; `.peaks_combine()` early return                                               | Documented (Q2)                                                                                                             | `b453d65`            |
  | F9  | MINOR    | docs     | README Limitations                               | "batches of up to 5000"; code uses `batch_size = 4096L`.                                                                                                                                                                                               | `.process_spectra_batches()` signature                                                                          | 4096                                                                                                                        | `b453d65`            |
  | F10 | MINOR    | slop     | internals                                        | `mz_raw = NULL` silently forced `"func"`; always-true length guard before reordering; unused `dir = $HOME` default; single-use one-line wrappers.                                                                                                      | grep: no non-test callers                                                                                       | Removed                                                                                                                     | `8214c71`            |
  | F11 | MINOR    | math     | `.fit_gaussian_peak()`                           | Magic constants: core threshold 0.05 x apex, `abs(det) > 1e-12`.                                                                                                                                                                                       | coincident-m/z test                                                                                             | 0.05 documented in `@param centroid_method`; 1e-12 justified (x in `[-1, 1]`, w in `(0, 1]`) and covered by a singular case | `b453d65`, `6e9d4dd` |
  | F12 | MINOR    | impl     | CLI                                              | All 21 defaults duplicated with `%\|\|%`.                                                                                                                                                                                                              | -                                                                                                               | `cli_call_args()` passes only given options; test asserts help defaults == formals                                          | `bcd1124`            |
  | F15 | MAJOR    | math     | `.fit_gaussian_peak()`                           | Fit cited as Guo (2011) weighted by `(y/max y)^p`, `p = intensity_exponent` (default 3); Guo uses `y^2` (var(ln y) ~ var(y)/y^2).                                                                                                                      | `stats::lm(log y ~ x + x^2, weights = y^2)` oracle failed for p = 0, 1, 3, 6                                    | Weights `y^2`; `intensity_exponent` only for the power-weighted mean                                                        | `5a1f2ad`            |
  | F16 | MINOR    | impl     | `.github/workflows/docker.yml`                   | Actions pinned by major tag (`@v7`, `@v4`); all other workflows pin by SHA.                                                                                                                                                                            | file                                                                                                            | 16 references pinned to SHAs resolved via GitHub API, tag kept as comment                                                   | `7b9075a`            |
  | F17 | MAJOR    | impl     | `.rewrite_xml_stream()`                          | SHA-1 `<fileChecksum>` stale after the rewrite (required by indexedmzML 1.1.2: SHA-1 from file start to end of the open tag).                                                                                                                          | definition confirmed on an unmodified mzR export; `check_mzml_index()$checksum` failed on output                | Record byte position while streaming, write SHA-1 via `digest` (new Import)                                                 | `ec20f67`            |
  | F18 | MINOR    | slop     | tests                                            | 120 banner lines, untracked IDs F-01..F-08, history comments, stale note claiming interleaved MS1/MS2 restore unsupported.                                                                                                                             | grep                                                                                                            | Removed/rewritten                                                                                                           | `c26e76f`            |
  | F19 | MINOR    | semantic | `<run id>`                                       | `run/@id` is `xs:ID` (NCName); escaped basenames with spaces, `&`, quotes, or a leading digit were schema-invalid.                                                                                                                                     | `.run_id()` tests                                                                                               | `.run_id()`: `[^A-Za-z0-9._-]` -> `_`, `_` prefix unless starting with letter/`_`; `.xml_escape_attr()` removed             | `d5c053d`            |
  | F20 | MINOR    | docs     | `.onLoad()`                                      | "Ensures required external dependencies are registered" did not say why.                                                                                                                                                                               | -                                                                                                               | Rewritten                                                                                                                   | `c26e76f`            |
  | F21 | MAJOR    | semantic | `.keep_empty()`, `.process_spectra_batches()`    | Spectra restored as profile data after no peak passed `min_datapoints_*` were exported with `centroided = TRUE`.                                                                                                                                       | test in `test-centroid-keep-empty.R`                                                                            | `.keep_empty()` sets TRUE for reduced spectra, input flag for restored ones                                                 | `463431e`            |
  | F22 | MINOR    | docs     | `R/`, `man/` EDAM sections                       | topic_0153 labelled "Lipids", operation_3215 "Peak detection / Peak picking / Centroiding"; EDAM labels are "Lipidomics", "Peak detection".                                                                                                            | EBI OLS4 lookup of all 10 IDs (none obsolete)                                                                   | Labels corrected                                                                                                            | `af3bd0b`            |

## 3. Behavior changes

  | Change | Input                                                                                                                                       | Before                                                       | After                                                                                      |
  | ---    | ---                                                                                                                                         | ---                                                          | ---                                                                                        |
  | F1     | 3-spectrum export to `a.mzML`                                                                                                               | offsets 2283, 4693, 7103 (`rum index=`)                      | 2277, 4687, 7097 (`<spectrum `)                                                            |
  | F2     | `fb_mz`/`fb_int` fixture in `test-centroid-math-algorithms.R`, gaussian + gaussian_apex + deconvolve, `int_fun = max`, `min_datapoints = 1` | mz 99.99994827, apex 9854.095                                | mz 100.00000000, apex 10000.000                                                            |
  | F2     | same, `int_fun = sum`, `min_datapoints = 1`                                                                                                 | mz 99.99991766, apex 9750.115; spike 5000                    | 100.00000000, 10000.000; spike 3000                                                        |
  | F2     | same, `min_datapoints = 5` (any `int_fun`)                                                                                                  | 100.00000000, 10000.000                                      | unchanged                                                                                  |
  | F3     | restored spectrum `c(NaN, 10, 0)`                                                                                                           | 2 peaks, one `NA`/`NA`                                       | 1 peak at m/z 100.001                                                                      |
  | F4     | `c(100, 100.0030000149)`, t 0.0025, p 5, linear                                                                                             | 1 group                                                      | 2 groups (as `MsCoreUtils::group()`); tof/orbitrap/fticr move by < 1e-5 relative tolerance |
  | F5     | `c(10, 1, 10)`, `baseline_subtract = TRUE`, ratio 0.2                                                                                       | 1 group                                                      | `{1, 2}`, `{3}`                                                                            |
  | F15    | noisy Gaussian (true mu 300.0093, sigma 0.0035, A 5e4; fixture in `guo.R` below), `exponent = 3`                                            | mu 300.00924427, sigma 0.00353046, A 49718.41, area 439.9855 | mu 300.00926926, sigma 0.00352006, A 49736.40, area 438.8488                               |
  | F17    | any output with a run id other than `Experiment_1`                                                                                          | `<fileChecksum>` = SHA-1 of the mzR file before rewrite      | SHA-1 of the written file                                                                  |
  | F19    | output `a & b's.mzML`                                                                                                                       | `<run id="a &amp; b&apos;s.mzML"`                            | `<run id="a___b_s.mzML"`                                                                   |
  | F21    | spectrum emptied by `min_datapoints`, input `centroided = FALSE`                                                                            | exported `centroided = TRUE`                                 | `FALSE`                                                                                    |

With default parameters, peak values change only through F3; the exported
`centroided` flag (F21), run id (F19), and checksum (F17) change for affected
files. `centroid_method = "gaussian"` values change through F15. F15 fixture:
`seq(300, 300.02, by = 0.002)`, intensities
`5e4 * exp(-0.5 * ((mz - 300.0093) / 0.0035)^2)` times
`c(1.04, 0.97, 1.02, 0.99, 1.03, 0.96, 1.01, 0.98, 1.05, 0.97, 1.02)`.

## 4. Renames

  | Old                                                                      | New                                                   | Scope      |
  | ---                                                                      | ---                                                   | ---        |
  | `inst/tinytest/test_CentroidR.R`                                         | `inst/tinytest/test-centroid-peak-group-estimators.R` | tests      |
  | `inst/tinytest/test-centroid-indexing-bug.R`                             | `inst/tinytest/test-centroid-peak-alignment.R`        | tests      |
  | `.fit_gaussian_peak(intensityFun)`, `.deconvolve_subpeaks(intensityFun)` | removed                                               | internal   |
  | `.peak_group_indices()`, `.peak_group_names()`                           | inlined                                               | internal   |
  | `centroid_one_file_cli()` defaults                                       | `cli_call_args()`                                     | CLI script |
  | `.xml_escape_attr()`                                                     | `.run_id()`                                           | internal   |

No exported API or parameter changed. New Import: `digest` (SHA-1).

## 5. Open questions

Resolved in this branch: Q3 (F17, recomputed with `digest`), Q4 (F15, Guo
weights `y^2` without a new parameter), Q5 (F11), Q6 (F16), Q7 (F19), Q8 (F21).

- **Q1 (F6).** Default `domain_scaling = "legacy"` has an effective tolerance of
  about twice the nominal values that depends on each spectrum's lowest m/z.
  Switching the default to `"tof"` makes the tolerance scan-range independent
  but roughly halves it at low m/z, so the default `mz_tol_*` values (tuned
  under `"legacy"`) would need re-tuning on real data. Needs a maintainer
  decision and benchmark data; not changed.
- **Q2 (F8).** Area methods report heights for single-point groups and for
  spectra in which no points are grouped. Options: (a) keep heights
  (documented); (b) height x a sampling interval, which is undefined for an
  isolated point and for already centroided input; (c) drop such peaks. No
  option is clearly correct without a reference; not changed.

## 6. Residual risk

- Test assertions were reviewed for spec vs. snapshot only where touched; many
  `.peaks_combine()` expectations are values produced by the code, not
  independent oracles.
- GitHub workflows were read, not executed. `prek` R hooks
  (`lorenzwalthert/precommit`) could not run locally: their renv environment
  lacks `R.cache`. The other prek hooks pass.
- `codemetar::write_codemeta()` drops curated fields and maps `AGPL (>= 3)` to
  `AGPL-3.0`; the curated fields and `AGPL-3.0-or-later` were restored by hand.
- `.rewrite_xml_stream()` assumes the only byte-length change is the run id
  line, which holds for mzR output; other writers are not supported input.

## 7. Slop removal

- Deleted files: none. No scratch, backup, or generated stray files are tracked
  (`git ls-files`).
- Removed code: `.xml_escape_attr()` (no caller after F19);
  `.peak_group_indices()`, `.peak_group_names()` (one caller each, `git grep`);
  `intensityFun` parameter of `.fit_gaussian_peak()` and
  `.deconvolve_subpeaks()` (unused after F2); `mz_raw = NULL` default and branch
  (no non-test caller passes `NULL`); `setup_logger(dir = $HOME)` default (all
  callers pass `dir`); `length(full_order) == length(res)` guard (true by
  construction); CLI default copies.
- Comments: narrating comments in `centroid_one_file()`; changelog comments in
  `.is_pos_int()`, `helper-logging.R`, and four test files; 120 banner lines;
  finding IDs F-01..F-08.
- Prose: "Advanced Mathematical Options", "Crucially" removed. Remaining
  banned-term hits: "Comprehensive" and "Utilizing" in reference titles
  (`README.md`, `codemeta.json`, generated from `grateful`/CRAN).
- EDAM IDs verified via EBI OLS4 (all present, none obsolete).
- References verified via Crossref/doi.org: Caruana et al. 1986
  (10.1021/ac00297a041), Guo 2011 (10.1109/MSP.2011.941846), Zenodo
  10.5281/zenodo.17250307, `batch_centroid` and `mzR#307` URLs.

## 8. Final verification

At `6e9d4dd` plus NEWS/WORDLIST/AUDIT updates: `air format . --check`,
`jarl check .`, `lintr::lint_package()`, and `spelling::spell_check_package()`
report 0 issues; tinytest 715/715; `covr::package_coverage()` 100% (no uncovered
lines); `R CMD check --no-manual` Status: OK (0 errors, 0 warnings, 0 notes);
`prek` formatting, whitespace, TOML, YAML, and `jarl` hooks pass.
