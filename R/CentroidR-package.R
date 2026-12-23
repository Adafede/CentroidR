#' CentroidR: Centroid Profile Mass Spectrometry Data
#'
#' Centroids profile-mode mass spectra in `mzML` files. Adjacent profile points
#' are grouped with an m/z tolerance that follows the analyzer's sampling law,
#' groups are split at valleys, and each peak is reduced to one m/z and one
#' intensity. See [centroid_one_file()].
#'
#' @section EDAM Ontology Annotations:
#' - **Topics**:
#'   - `EDAM:topic_3172` — Metabolomics (`http://edamontology.org/topic_3172`)
#'   - `EDAM:topic_0153` — Lipidomics (`http://edamontology.org/topic_0153`)
#'   - `EDAM:topic_0154` — Small molecules (`http://edamontology.org/topic_0154`)
#'   - `EDAM:topic_3370` — Analytical chemistry (`http://edamontology.org/topic_3370`)
#' - **Operations**:
#'   - `EDAM:operation_3215` — Peak detection (`http://edamontology.org/operation_3215`)
#'   - `EDAM:operation_3214` — Spectral analysis (`http://edamontology.org/operation_3214`)
#'   - `EDAM:operation_3695` — Data filtering (`http://edamontology.org/operation_3695`)
#' - **Data**:
#'   - `EDAM:data_0943` — Mass spectrum (`http://edamontology.org/data_0943`)
#'   - `EDAM:data_2536` — Mass spectrometry data (`http://edamontology.org/data_2536`)
#' - **Formats**:
#'   - `EDAM:format_3244` — mzML (`http://edamontology.org/format_3244`)
#'
#' @concept EDAM:topic_3172
#' @concept EDAM:topic_0153
#' @concept EDAM:topic_0154
#' @concept EDAM:topic_3370
#' @concept EDAM:operation_3215
#' @concept EDAM:operation_3214
#' @concept EDAM:operation_3695
#' @concept EDAM:data_0943
#' @concept EDAM:data_2536
#' @concept EDAM:format_3244
#' @docType package
#' @keywords internal
"_PACKAGE"

#' Load mzR with CentroidR
#'
#' `Spectra::MsBackendMzR()` reads and writes mzML through mzR, which CentroidR
#' imports but does not call otherwise.
#' @noRd
.onLoad <- function(libname, pkgname) {
  mzR::pwiz.version()
  invisible()
}
