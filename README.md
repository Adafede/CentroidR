<!-- README.md is generated from README.qmd. Please edit that file -->

# CentroidR <img src='https://raw.githubusercontent.com/adafede/CentroidR/main/man/figures/logo.svg' align="right" height="139" />

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/adafede/CentroidR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/adafede/CentroidR/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/adafede/CentroidR/graph/badge.svg)](https://app.codecov.io/gh/adafede/CentroidR)
[![r-universe
badge](https://adafede.r-universe.dev/CentroidR/badges/version?&color=blue&style=classic)](https://adafede.r-universe.dev/CentroidR)
[![Docker](https://badgen.net/badge/docker/centroidr?icon&label)](https://hub.docker.com/r/adafede/centroidr/)
[![DOI](https://zenodo.org/badge/921724027.svg)](https://doi.org/10.5281/zenodo.17250307)
<!-- badges: end -->

Experimental R package and command-line script that turn profile-mode `mzML`
mass spectra into centroided `mzML`.

Based on the workflow at
<https://github.com/EuracBiomedicalResearch/batch_centroid>. In each MS1 and MS2
spectrum, `CentroidR`:

1. groups adjacent profile points with an m/z tolerance that follows the
   analyzer's sampling law (TOF, Orbitrap, FT-ICR, or constant),
2. splits a group at the valleys between its local maxima,
3. reports one m/z and one intensity per peak: intensity-weighted mean or
   Gaussian fit for m/z; maximum, fitted apex, or area for intensity.

Overlapping peaks can be refitted after subtracting each other's Gaussian tails
(`deconvolve`), and a local baseline can be removed (`baseline_subtract`).

## Requirements

- Profile-mode `mzML` files.
- R >= 4.5.0, or Docker.

Vendor raw files (including Sciex `.wiff` and `.wiff2`) can be converted to
profile `mzML` with ProteoWizard `msconvert`:

```bash
docker run -it --rm -e WINEDEBUG=-all -v .:/data \
  proteowizard/pwiz-skyline-i-agree-to-the-vendor-licenses \
  wine msconvert "/data/raw/spectra.wiff" --ignoreUnknownInstrumentError
```

## Installation

`CentroidR` is not on CRAN; install it from R-universe:

```r
install.packages(
  "CentroidR",
  repos = c(
    "https://adafede.r-universe.dev",
    "https://bioc-release.r-universe.dev",
    "https://cloud.r-project.org"
  )
)
```

## Use

The output path is the input path with `pattern` replaced by `replacement`.

### Single file

```r
CentroidR::centroid_one_file(
  file = "path_to_your/profile/spectra.mzML",
  pattern = "/profile/",
  replacement = "/profile_centroided/"
)
```

The same from the command line:

```bash
Rscript inst/scripts/centroiding.R \
  --file "path_to_your/profile/spectra.mzML" \
  --pattern "/profile/" \
  --replacement "/profile_centroided/"
```

### Multiple files

```r
"path_to_your/profiles/" |>
  list.files(pattern = "\\.mzML$", full.names = TRUE) |>
  lapply(
    CentroidR::centroid_one_file,
    pattern = "/profiles/",
    replacement = "/profiles_centroided/"
  )
```

The same from the command line (add `--workers 4` to process files in
parallel):

```bash
Rscript inst/scripts/centroiding.R \
  --directory "path_to_your/profiles/" \
  --pattern "/profiles/" \
  --replacement "/profiles_centroided/"
```

Every argument of `centroid_one_file()` has a command-line option:

```bash
Rscript inst/scripts/centroiding.R --help
```

### Docker

```bash
docker pull adafede/centroidr
# Build from source:
# docker build -f inst/Dockerfile -t adafede/centroidr .
```

The script is in the container's working directory; mount your data to `/data`:

```bash
docker run --rm \
  -v /path/to/your:/data \
  adafede/centroidr \
  Rscript centroiding.R \
    --directory "/data/profiles/" \
    --pattern "/profiles/" \
    --replacement "/profiles_centroided/"
```

## Choosing parameters

The defaults (TOF scaling, a tolerance of 0.0025 m/z at m/z 100 plus 5 ppm) do
not suit every instrument. Three choices matter most; the guide on the
[package website](https://adafede.github.io/CentroidR/) shows their effect.

- **Analyzer**: `domain_scaling` and `mz_ref` describe how the profile point
  spacing grows with m/z.

  | Analyzer             | `domain_scaling` | `mz_ref` |
  | ---                  | ---              | ---      |
  | TOF (default)        | `"tof"`          | `100`    |
  | Orbitrap             | `"orbitrap"`     | `200`    |
  | FT-ICR               | `"fticr"`        | `400`    |
  | Constant m/z spacing | `"linear"`       | unused   |

  `"legacy"` reproduces the grouping of version 0.0.0.9004.
- **Tolerance**: set `mz_tol_da_ms1` and `mz_tol_da_ms2` to about 1.5 times the
  profile point spacing at `mz_ref`. At one spacing or less every point forms
  its own group; at two or more a missing point no longer separates two peaks.
- **Estimators**: the defaults report the intensity-weighted mean m/z and the
  maximum intensity. For overlapping peaks, Gaussian estimates with tail and
  baseline subtraction are more accurate:

  ```r
  CentroidR::centroid_one_file(
    file = "path_to_your/profile/spectra.mzML",
    pattern = "/profile/",
    replacement = "/profile_centroided/",
    centroid_method = "gaussian",
    intensity_method = "gaussian_apex",
    deconvolve = TRUE,
    baseline_subtract = TRUE
  )
  ```

## Limitations

- **Format**: input and output are `mzML` only, read and written with
  `Spectra::MsBackendMzR()`.
- **MS levels**: only MS1 and MS2 spectra are centroided. Other levels, and
  spectra already flagged as centroided, keep their peaks unchanged. The
  order of spectra is kept.
- **Empty spectra**: a spectrum in which no peak passes the filters stays in the
  output without peaks.
- **Areas**: `intensity_method = "gaussian_area"` and `"trapezoid"` report
  intensity times m/z, and drop peaks made of a single point.
- **Chromatograms** are not carried over to the output.
- **Parallelism**: one file is processed serially in batches of `batch_size`
  spectra; only the command-line script parallelizes, across files.
- **Existing output**: a file whose output already exists is skipped, and an
  output path equal to the input path is refused.

## Citation

Rutz, Adriano, and Johannes Rainer. 2026. *CentroidR: Centroid Profile Mass
Spectrometry Data*. R package version 0.0.0.9005.
<https://doi.org/10.5281/zenodo.17250307>.

## Additional software credits

  | Package      | Version    | Citation                                                                                                           |
  | :---         | :---       | :---                                                                                                               |
  | base         | 4.6.2      | R Core Team (2026)                                                                                                 |
  | BiocManager  | 1.30.27    | Morgan and Ramos (2025)                                                                                            |
  | BiocParallel | 1.46.0     | Wang et al. (2026)                                                                                                 |
  | BiocVersion  | 3.23.1     | Morgan (2025)                                                                                                      |
  | CentroidR    | 0.0.0.9005 | Rutz and Rainer (2026)                                                                                             |
  | digest       | 0.6.39     | Eddelbuettel (2025)                                                                                                |
  | knitr        | 1.52       | Xie (2014); Xie (2015); Xie (2026)                                                                                 |
  | MsCoreUtils  | 1.24.0     | Rainer et al. (2022a)                                                                                              |
  | mzR          | 2.45.3     | Pedrioli et al. (2004); Keller et al. (2005); Kessner et al. (2008); Martens et al. (2010); Chambers et al. (2012) |
  | rmarkdown    | 2.32       | Xie et al. (2018); Xie et al. (2020); Allaire et al. (2026)                                                        |
  | Spectra      | 1.22.2     | Rainer et al. (2022b)                                                                                              |
  | tinytest     | 1.4.3      | <span class="nocase">van der Loo</span> (2020)                                                                     |

<div id="refs" class="references csl-bib-body hanging-indent">

<div id="ref-rmarkdown2026" class="csl-entry">

Allaire, JJ, Yihui Xie, Christophe Dervieux, et al. 2026.
*<span class="nocase">rmarkdown</span>: Dynamic Documents for r*.
<https://github.com/rstudio/rmarkdown>.

</div>

<div id="ref-mzR2012" class="csl-entry">

Chambers, Matthew C., Maclean, et al. 2012. “<span class="nocase">A
cross-platform toolkit for mass spectrometry and proteomics</span>.”
*Nat Biotech* 30 (10): 918–20. <https://doi.org/10.1038/nbt.2377>.

</div>

<div id="ref-digest" class="csl-entry">

Eddelbuettel, Dirk. 2025. *<span class="nocase">digest</span>: Create
Compact Hash Digests of r Objects*.
<https://doi.org/10.32614/CRAN.package.digest>.

</div>

<div id="ref-mzR2005" class="csl-entry">

Keller, Andrew, Jimmy Eng, Ning Zhang, Xiao-jun Li, and Ruedi Aebersold.
2005. “A Uniform Proteomics MS/MS Analysis Platform Utilizing Open XML
File Formats.” *Mol Syst Biol*.

</div>

<div id="ref-mzR2008" class="csl-entry">

Kessner, Darren, Matt Chambers, Robert Burke, David Agus, and Parag
Mallick. 2008. “ProteoWizard: Open Source Software for Rapid Proteomics
Tools Development.” *Bioinformatics* 24 (21): 2534–36.
<https://doi.org/10.1093/bioinformatics/btn323>.

</div>

<div id="ref-mzR2010" class="csl-entry">

Martens, Lennart, Matthew Chambers, Marc Sturm, et al. 2010. “MzML - a
Community Standard for Mass Spectrometry Data.” *Mol Cell Proteomics*,
ahead of print. <https://doi.org/10.1074/mcp.R110.000133>.

</div>

<div id="ref-BiocVersion" class="csl-entry">

Morgan, Martin. 2025. *BiocVersion: Set the Appropriate Version of
Bioconductor Packages*.

</div>

<div id="ref-BiocManager" class="csl-entry">

Morgan, Martin, and Marcel Ramos. 2025. *BiocManager: Access the
Bioconductor Project Package Repository*.
<https://doi.org/10.32614/CRAN.package.BiocManager>.

</div>

<div id="ref-mzR2004" class="csl-entry">

Pedrioli, Patrick G A, Jimmy K Eng, Robert Hubley, et al. 2004. “A
Common Open Representation of Mass Spectrometry Data and Its Application
to Proteomics Research.” *Nat Biotechnol* 22 (11): 1459–66.
<https://doi.org/10.1038/nbt1031>.

</div>

<div id="ref-base" class="csl-entry">

R Core Team. 2026. *R: A Language and Environment for Statistical
Computing*. R Foundation for Statistical Computing.
<https://doi.org/10.32614/R.manuals>.

</div>

<div id="ref-MsCoreUtils" class="csl-entry">

Rainer, Johannes, Andrea Vicini, Liesa Salzer, et al. 2022a. “A Modular
and Expandable Ecosystem for Metabolomics Data Annotation in r.”
*Metabolites* 12: 173. <https://doi.org/10.3390/metabo12020173>.

</div>

<div id="ref-Spectra" class="csl-entry">

Rainer, Johannes, Andrea Vicini, Liesa Salzer, et al. 2022b. “A Modular
and Expandable Ecosystem for Metabolomics Data Annotation in r.”
*Metabolites* 12: 173. <https://doi.org/10.3390/metabo12020173>.

</div>

<div id="ref-CentroidR" class="csl-entry">

Rutz, Adriano, and Johannes Rainer. 2026. *CentroidR: Centroid Profile
Mass Spectrometry Data*. <https://doi.org/10.5281/zenodo.17250307>.

</div>

<div id="ref-tinytest" class="csl-entry">

<span class="nocase">van der Loo, MPJ</span>. 2020. “A Method for
Deriving Information from Running r Code.” *The R Journal* 13: 42–52.
<https://journal.r-project.org/articles/RJ-2021-056/>.

</div>

<div id="ref-BiocParallel" class="csl-entry">

Wang, Jiefei, Martin Morgan, Valerie Obenchain, Michel Lang, Ryan
Thompson, and Nitesh Turaga. 2026. *BiocParallel: Bioconductor
Facilities for Parallel Evaluation*.
<https://doi.org/10.18129/B9.bioc.BiocParallel>.

</div>

<div id="ref-knitr2014" class="csl-entry">

Xie, Yihui. 2014. “<span class="nocase">knitr</span>: A Comprehensive
Tool for Reproducible Research in R.” In *Implementing Reproducible
Computational Research*, edited by Victoria Stodden, Friedrich Leisch,
and Roger D. Peng. Chapman; Hall/CRC.

</div>

<div id="ref-knitr2015" class="csl-entry">

Xie, Yihui. 2015. *Dynamic Documents with R and Knitr*. 2nd ed. Chapman;
Hall/CRC. <https://yihui.org/knitr/>.

</div>

<div id="ref-knitr2026" class="csl-entry">

Xie, Yihui. 2026. *<span class="nocase">knitr</span>: A General-Purpose
Package for Dynamic Report Generation in R*. <https://yihui.org/knitr/>.

</div>

<div id="ref-rmarkdown2018" class="csl-entry">

Xie, Yihui, J. J. Allaire, and Garrett Grolemund. 2018. *R Markdown: The
Definitive Guide*. Chapman; Hall/CRC.
<https://pkg.yihui.org/rmarkdown-book/>.

</div>

<div id="ref-rmarkdown2020" class="csl-entry">

Xie, Yihui, Christophe Dervieux, and Emily Riederer. 2020. *R Markdown
Cookbook*. Chapman; Hall/CRC.
<https://pkg.yihui.org/rmarkdown-cookbook/>.

</div>

</div>
