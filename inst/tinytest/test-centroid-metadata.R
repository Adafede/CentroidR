## Metadata of the exported mzML: what mzR reads and writes itself is covered by
## the other files; this one covers what CentroidR copies or restores.

library(tinytest)

## Shared test helpers and logger reset; see helper-logging.R.
source(
  if (file.exists("helper-logging.R")) {
    "helper-logging.R"
  } else {
    "inst/tinytest/helper-logging.R"
  }
)

.read_activations <- getFromNamespace(".read_activations", "CentroidR")

cv <- function(accession, name, value = "") {
  sprintf(
    '<cvParam cvRef="MS" accession="MS:%s" name="%s" value="%s"/>',
    accession,
    name,
    value
  )
}
hcd <- cv("1000422", "beam-type collision-induced dissociation")

## Turn an mzR export into a file as msconvert writes it: vendor software and
## instrument, "profile spectrum" content, HCD, and a total ion current that is
## not the sum of the peaks.
as_vendor_file <- function(path, content) {
  x <- readLines(path)
  replace_block <- function(x, first, last, new) {
    i <- grep(first, x, fixed = TRUE)
    j <- grep(last, x, fixed = TRUE)
    c(x[seq_len(i - 1L)], new, x[(j + 1L):length(x)])
  }
  x <- replace_block(
    x,
    "<softwareList",
    "</dataProcessingList>",
    c(
      '<softwareList count="1"><software id="Xcalibur" version="2.8">',
      cv("1000532", "Xcalibur"),
      "</software></softwareList>",
      '<instrumentConfigurationList count="1">',
      '<instrumentConfiguration id="IC">',
      cv("1001911", "Q Exactive"),
      "</instrumentConfiguration></instrumentConfigurationList>",
      '<dataProcessingList count="1"><dataProcessing id="mzR_processing">',
      '<processingMethod order="0" softwareRef="Xcalibur">',
      cv("1000544", "Conversion to mzML"),
      "</processingMethod></dataProcessing></dataProcessingList>"
    )
  )
  x <- sub("mzR_processing", "vendor_processing", x, fixed = TRUE)
  x <- sub(
    "</fileContent>",
    paste0(paste(content, collapse = ""), "</fileContent>"),
    x,
    fixed = TRUE
  )
  x <- sub(".*MS:1000133.*", hcd, x)
  x <- sub(
    ".*MS:1000285.*",
    cv("1000285", "total ion current", "98765.4"),
    x
  )
  ## The index no longer matches; mzML without one is valid.
  index <- grep("<indexList ", x, fixed = TRUE)
  x <- x[seq_len(index - 1L)]
  writeLines(x[!grepl("indexedmzML", x, fixed = TRUE)], path)
}

## The output names its input folder, so byte offsets depend on the length of the
## folder name, which tempfile() does not keep constant.
run_vendor <- function(
  centroided = FALSE,
  ms_level = c(1L, 2L, 2L),
  content = cv("1000128", "profile spectrum"),
  ...
) {
  d <- tempfile("vendor_")
  d <- paste0(d, strrep("_", 40L - nchar(basename(d))))
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  infile <- write_test_mzml(
    make_test_spectra(
      ms_level,
      rep(list(100 + 0:4 * 0.001), 3L),
      rep(list(c(10, 50, 100, 50, 10)), 3L),
      spectrumId = paste0("scan=", 1:3),
      precursorMz = ifelse(ms_level > 1L, 100.002, NA),
      collisionEnergy = ifelse(ms_level > 1L, 30, NA),
      centroided = centroided
    ),
    file.path(d, "profile.mzML")
  )
  as_vendor_file(infile, content)
  outfile <- file.path(d, "out.mzML")
  expect_true(CentroidR::centroid_one_file(
    infile,
    "profile[.]mzML$",
    "out.mzML",
    ...
  ))
  centroidr_reset_logging()
  expect_true(all(check_mzml_index(outfile)))
  ## The input folder is a new one in each run.
  grepv("<sourceFile |<fileChecksum>", readLines(outfile), invert = TRUE)
}
count <- function(x, tag) {
  sum(lengths(regmatches(x, gregexpr(tag, x, fixed = TRUE))))
}

out <- run_vendor()

## The dissociation method is the one of the input.
expect_equal(count(out, hcd), 2L)
expect_equal(count(out, "MS:1000133"), 0L)
expect_equal(count(out, 'name="collision energy" value="30'), 2L)

## Instrument, software, and earlier processing are copied, once each.
for (tag in c("Q Exactive", '<software id="Xcalibur"', "vendor_processing")) {
  expect_equal(count(out, tag), 1L, info = tag)
}
expect_equal(count(out, "peak picking"), 1L)

## Total ion current is measured, not a sum of the reported peak heights.
expect_equal(count(out, 'name="total ion current" value="98765.4"'), 3L)

## Nothing in the file is a profile spectrum any more.
expect_equal(count(out, "MS:1000128"), 0L)
expect_equal(count(out, "MS:1000127"), 4L)

## All of it holds when the file is written in several batches.
expect_identical(run_vendor(batch_size = 1L), out)

## Heights are detector counts; areas are not, except in spectra that were
## passed through. The precursor intensities of two spectra always are.
unit <- 'unitName="number of detector counts"'
expect_equal(count(out, unit), 8L)
expect_equal(count(run_vendor(intensity_method = "trapezoid"), unit), 2L)
expect_equal(
  count(
    run_vendor(ms_level = c(1L, 2L, 3L), intensity_method = "trapezoid"),
    unit
  ),
  4L
)

## A file that already lists centroid spectra does not list them twice.
mixed <- run_vendor(
  centroided = c(FALSE, TRUE, TRUE),
  content = c(
    cv("1000128", "profile spectrum"),
    cv("1000127", "centroid spectrum")
  )
)
expect_equal(count(mixed, "MS:1000128"), 0L)
expect_equal(count(mixed, "MS:1000127"), 4L)

## MS1+MS2 centroided alongside MS3 profile adds MS:1000127 to <fileContent>
## while keeping MS:1000128.
ms3_mix <- run_vendor(
  ms_level = c(1L, 2L, 3L),
  content = cv("1000128", "profile spectrum")
)
fc_ms3 <- ms3_mix[
  grep("<fileContent>", ms3_mix):grep("</fileContent>", ms3_mix)
]
expect_equal(count(fc_ms3, "MS:1000128"), 1L)
expect_equal(count(fc_ms3, "MS:1000127"), 1L)

## MS:1000128 inside <referenceableParamGroup> is never deleted or replaced.
.apply_spectrum_edits <- getFromNamespace(".apply_spectrum_edits", "CentroidR")
rpg_chunk <- c(
  "<fileContent>",
  cv("1000128", "profile spectrum"),
  cv("1000127", "centroid spectrum"),
  "</fileContent>",
  '<referenceableParamGroup id="CommonMS1Params">',
  cv("1000128", "profile spectrum"),
  "</referenceableParamGroup>"
)
rpg_edits <- list(
  activation = list(),
  tic = numeric(0),
  is_area = logical(0),
  all_centroided = TRUE,
  any_centroided = TRUE
)
rpg_out <- .apply_spectrum_edits(rpg_chunk, 0L, rpg_edits)$chunk
expect_equal(count(rpg_out, "MS:1000128"), 1L)
expect_equal(
  count(
    rpg_out[
      grep("<referenceableParamGroup ", rpg_out):grep(
        "</referenceableParamGroup>",
        rpg_out
      )
    ],
    "MS:1000128"
  ),
  1L
)

## A split fileContent block must yield just one centroid declaration.
local({
  rewrite <- getFromNamespace(".rewrite_xml_stream", "CentroidR")
  src <- tempfile()
  dest <- tempfile()
  on.exit(unlink(c(src, dest)))
  profile <- cv("1000128", "profile spectrum")
  writeLines(
    c(rep("", 65534L), "<fileContent>", profile, profile, "</fileContent>"),
    src
  )
  rewrite(src, dest, '<run id="test"', rpg_edits)
  expect_identical(
    tail(readLines(dest), 3L),
    c("<fileContent>", cv("1000127", "centroid spectrum"), "</fileContent>")
  )
})

## MS:1000128 in a chunk after </fileContent> must not fail out of bounds.
late_chunk <- c(
  '<referenceableParamGroup id="LateParams">',
  cv("1000128", "profile spectrum"),
  "</referenceableParamGroup>"
)
late_out <- .apply_spectrum_edits(late_chunk, 0L, rpg_edits)$chunk
expect_identical(late_out, late_chunk)

## Single-line inline <fileContent> inserts MS:1000127 before </fileContent>.
inline_fc <- paste0(
  "<fileContent>",
  cv("1000128", "profile spectrum"),
  "</fileContent>"
)
inline_edits <- list(
  activation = list(),
  tic = numeric(0),
  is_area = logical(0),
  all_centroided = FALSE,
  any_centroided = TRUE
)
inline_out <- .apply_spectrum_edits(inline_fc, 0L, inline_edits)$chunk
expect_equal(length(inline_out), 1L)
expect_equal(
  inline_out,
  paste0(
    "<fileContent>",
    cv("1000128", "profile spectrum"),
    cv("1000127", "centroid spectrum"),
    "</fileContent>"
  )
)

## Software written by mzR is not copied: its ids would occur twice.
own <- centroid_temp_spectra(
  make_test_spectra(1L, list(100 + 0:4 * 0.001), list(c(1, 5, 9, 5, 1)))
)
expect_equal(count(readLines(own$outfile), '<software id="mzR"'), 1L)
unlink(own$dir, recursive = TRUE)

## .read_activations() skips what cannot be reused, and gives up when the
## number of spectra is not the one mzR read.
act_file <- tempfile(fileext = ".mzML")
writeLines(
  c(
    '<spectrum id="1">',
    "</spectrum>",
    '<spectrum id="2">',
    paste0("<activation>", hcd, "</activation>"),
    '<activation><cvParam cvRef="MS" accession="MS:1"/></activation>',
    '<spectrum id="3"><activation>',
    '<referenceableParamGroupRef ref="g"/>',
    hcd,
    "</activation>",
    '<spectrum id="4"><activation>',
    '<cvParam cvRef="OTHER" accession="X:1" name="x"/>',
    "</activation>"
  ),
  act_file
)
expect_identical(.read_activations(act_file, 4L), list(NULL, hcd, NULL, NULL))
expect_identical(.read_activations(act_file, 2L), list(NULL, NULL))
unlink(act_file)
