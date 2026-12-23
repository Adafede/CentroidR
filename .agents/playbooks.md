# Playbooks

Commands are in `AGENTS.md`. For any behavior change: write the failing test
first, then fix, then add a `NEWS.md` bullet saying what changes in outputs.

## Parameters, math, estimators

1. Change `R/validation.R`, `R/peak-math.R`, `R/peaks-combine.R`; keep the
   roxygen in `R/centroid_one_file.R` true.
2. A new or changed argument also needs `.cli_option_specs()` and
   `cli_call_args()` in `inst/scripts/centroiding.R`, `README.qmd`, and the
   guide.
3. Test against a known answer (`test-centroid-oracles.R`: simulated Gaussians
   with true m/z, height, area), not against the current output.
4. `R CMD INSTALL --no-multiarch .` before running CLI tests.

## mzML I/O, batching, `.fix_xml()`

1. Read the "Spectra and mzML" invariants first.
2. Test through `centroid_one_file()` and read the output back
   (`test-centroid-pipeline.R`, `test-centroid-batching.R`); call
   `centroidr_reset_logging()` afterwards.
3. `lintr` requires double-quoted strings, also for XML snippets.

## Documentation

1. Edit sources only: roxygen in `R/` (then `roxygenise()`), `README.qmd` (then
   `quarto render README.qmd --to gfm`; delete `README.html`/`README_files`),
   `vignettes/articles/centroiding-guide.qmd`.
2. Run the guide's code after editing it; its numbers must match its prose.
3. Spell check; add only real terms to `inst/WORDLIST` (`LC_ALL=C sort -u`).
4. No human-facing file may mention `AGENTS.md` or `.agents/`.
