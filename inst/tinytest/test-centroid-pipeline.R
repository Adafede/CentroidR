library(tinytest)

.detect_eol <- getFromNamespace(".detect_eol", "CentroidR")
.fix_xml <- getFromNamespace(".fix_xml", "CentroidR")
.run_id <- getFromNamespace(".run_id", "CentroidR")

source(
  if (file.exists("helper-logging.R")) {
    "helper-logging.R"
  } else {
    "inst/tinytest/helper-logging.R"
  }
)

write_mock_xml <- function(
  path,
  body = '<run id="Experiment_1"><spectrum value="nan"/></run>'
) {
  writeLines(
    c('<?xml version="1.0" encoding="UTF-8"?>', "<mzML>", body, "</mzML>"),
    path
  )
  path
}

custom_int <- function(intensities) {
  if (length(intensities)) max(intensities) else 0
}

sp <- make_test_spectra(
  c(1L, 2L, 1L),
  list(c(100, 100.0004, 100.0008), c(200, 200.0004, 200.0008), numeric(0)),
  list(c(10, 50, 10), c(5, 25, 5), numeric(0))
)
processed <- run_process_spectra(
  spectra = sp,
  custom_int_fun_ms1 = custom_int,
  custom_int_fun_ms2 = custom_int,
  time_domain = FALSE
)

expect_equal(length(processed), 3L)

infile <- write_test_mzml(sp, tempfile(pattern = "profile_", fileext = ".mzML"))

expect_equal(
  CentroidR::centroid_one_file(
    file = infile,
    pattern = "profile_",
    replacement = "centroided_"
  ),
  TRUE
)
centroidr_reset_logging()

outf <- sub("profile_", "centroided_", infile, fixed = TRUE)
expect_true(file.exists(outf))

sp_out <- Spectra::Spectra(outf, backend = Spectra::MsBackendMzR())
expect_equal(length(sp_out), 3L)

xml <- write_mock_xml(tempfile(fileext = ".mzML"))
.fix_xml(xml)
fixed <- readLines(xml, warn = FALSE)
expect_true(any(grepl('value="NaN"', fixed, fixed = TRUE)))
expect_true(any(grepl(basename(xml), fixed, fixed = TRUE)))

## The fixtures above are created directly in tempdir(), so they are removed
## explicitly here rather than by an on.exit(), which tinytest may fire before
## the assertions above have run.
unlink(c(infile, outf, xml, file.path(dirname(outf), "centroiding.log")))

## centroid_one_file() passes its export through .fix_xml(): the run id is the
## output file name and the index still addresses its elements.

fix_infile <- write_test_mzml(
  sp,
  tempfile(pattern = "profile_", fileext = ".mzML")
)
fix_outfile <- sub("profile_", "centroided_", fix_infile, fixed = TRUE)
expect_equal(
  CentroidR::centroid_one_file(
    file = fix_infile,
    pattern = "profile_",
    replacement = "centroided_"
  ),
  TRUE
)
centroidr_reset_logging()
expect_true(file.exists(fix_outfile))
fixed_lines <- readLines(fix_outfile, warn = FALSE)

## The run id now carries the output file name rather than the placeholder.
expect_true(any(grepl(basename(fix_outfile), fixed_lines, fixed = TRUE)))
expect_false(any(grepl("<run id=\"Experiment_1\"", fixed_lines, fixed = TRUE)))

## The rewritten file is still readable by the mzML backend.
expect_equal(
  length(Spectra::Spectra(fix_outfile, backend = Spectra::MsBackendMzR())),
  3L
)

## indexedmzML 1.1.2: every <offset> is the byte position of the element it
## names, <indexListOffset> is the byte position of <indexList>, and
## <fileChecksum> is the SHA-1 of the bytes up to the end of its open tag. The run id
## rewrite changes the byte length of the header, so the index must follow.
check_mzml_index <- function(path) {
  bytes <- readBin(path, "raw", file.size(path))
  at <- function(pos, tag) {
    n <- nchar(tag, type = "bytes")
    rawToChar(bytes[pos + seq_len(n)]) == tag
  }
  lines <- readLines(path, warn = FALSE)
  offs <- as.numeric(sub(
    ".*>([0-9]+)</offset>.*",
    "\\1",
    grepv("<offset ", lines, fixed = TRUE)
  ))
  list_off <- as.numeric(sub(
    ".*<indexListOffset>([0-9]+)</indexListOffset>.*",
    "\\1",
    grepv("<indexListOffset>", lines, fixed = TRUE)
  ))
  c(
    n_offsets = length(offs) > 0L,
    offsets = all(vapply(
      offs,
      function(o) at(o, "<spectrum ") || at(o, "<chromatogram "),
      logical(1)
    )),
    index_list = length(list_off) == 1L && at(list_off, "<indexList "),
    checksum = {
      tag <- charToRaw("<fileChecksum>")
      end <- grepRaw(tag, bytes, fixed = TRUE) + length(tag) - 1L
      identical(
        rawToChar(bytes[end + seq_len(40L)]),
        digest::digest(path, algo = "sha1", file = TRUE, length = end)
      )
    }
  )
}
in_idx <- check_mzml_index(fix_infile)
expect_true(all(in_idx[c("n_offsets", "offsets", "index_list")]))
## On Windows, mzR writes CRLF in text mode while hashing the pre-translation
## LF stream, so only unmodified LF mzR exports carry a matching on-disk SHA-1.
if (.detect_eol(fix_infile) == "\n") {
  expect_true(in_idx[["checksum"]])
}
expect_true(all(check_mzml_index(fix_outfile)))
expect_identical(.detect_eol(fix_outfile), .detect_eol(fix_infile))

## .detect_eol() distinguishes LF, CRLF, and newline-free files in binary mode.
eol_lf <- tempfile(fileext = ".txt")
con_lf <- file(eol_lf, open = "wb")
writeBin(charToRaw("line1\nline2\n"), con_lf)
close(con_lf)
expect_identical(.detect_eol(eol_lf), "\n")

eol_crlf <- tempfile(fileext = ".txt")
con_crlf <- file(eol_crlf, open = "wb")
writeBin(charToRaw("line1\r\nline2\r\n"), con_crlf)
close(con_crlf)
expect_identical(.detect_eol(eol_crlf), "\r\n")

eol_none <- tempfile(fileext = ".txt")
con_none <- file(eol_none, open = "wb")
writeBin(charToRaw("single_line"), con_none)
close(con_none)
expect_identical(.detect_eol(eol_none), "\n")

## .fix_xml() preserves CRLF line endings and keeps byte offsets and SHA-1
## <fileChecksum> exact on CRLF indexedmzML files (e.g. Windows text exports).
crlf_mzml <- tempfile(pattern = "crlf_", fileext = ".mzML")
in_lines <- readLines(fix_infile, warn = FALSE)
crlf_eol <- "\r\n"
line_starts <- c(0, cumsum(nchar(in_lines, type = "bytes") + 2))
spec_lines <- grep("<spectrum ", in_lines, fixed = TRUE)
off_lines <- grep("<offset ", in_lines, fixed = TRUE)
for (k in seq_along(off_lines)) {
  col <- as.numeric(regexpr(
    "<spectrum ",
    in_lines[[spec_lines[[k]]]],
    fixed = TRUE,
    useBytes = TRUE
  )) -
    1
  in_lines[[off_lines[[k]]]] <- sub(
    ">[0-9]+</offset>",
    paste0(
      ">",
      sprintf("%.0f", line_starts[[spec_lines[[k]]]] + col),
      "</offset>"
    ),
    in_lines[[off_lines[[k]]]]
  )
}
il_line <- grep("<indexList ", in_lines, fixed = TRUE)[[1L]]
il_col <- as.numeric(regexpr(
  "<indexList ",
  in_lines[[il_line]],
  fixed = TRUE,
  useBytes = TRUE
)) -
  1
ilo_line <- grep("<indexListOffset>", in_lines, fixed = TRUE)[[1L]]
in_lines[[ilo_line]] <- sub(
  "<indexListOffset>[0-9]+</indexListOffset>",
  paste0(
    "<indexListOffset>",
    sprintf("%.0f", line_starts[[il_line]] + il_col),
    "</indexListOffset>"
  ),
  in_lines[[ilo_line]]
)
con_crlf_mzml <- file(crlf_mzml, open = "wb")
writeLines(in_lines, con_crlf_mzml, sep = crlf_eol, useBytes = TRUE)
close(con_crlf_mzml)

.fix_xml(crlf_mzml)
expect_identical(.detect_eol(crlf_mzml), "\r\n")
expect_true(all(check_mzml_index(crlf_mzml)))
expect_equal(
  length(Spectra::Spectra(crlf_mzml, backend = Spectra::MsBackendMzR())),
  3L
)

unlink(c(
  fix_infile,
  fix_outfile,
  eol_lf,
  eol_crlf,
  eol_none,
  crlf_mzml,
  file.path(dirname(fix_infile), "centroiding.log")
))

## .fix_xml leaves no temporary file behind

fix_dir <- tempfile("fixxml_")
dir.create(fix_dir)
tf <- write_mock_xml(
  file.path(fix_dir, "sample.mzML"),
  '<run id="Experiment_1"/>'
)
.fix_xml(tf)
expect_equal(
  list.files(fix_dir),
  "sample.mzML",
  info = ".fix_xml should remove its temporary file and preserve only the target file"
)
unlink(fix_dir, recursive = TRUE)

## run/@id is xs:ID, an NCName: letters, digits, ".", "-", "_", starting with
## a letter or "_". Other characters become "_"; a leading digit, ".", or "-"
## gets a "_" prefix. Valid names are unchanged.
expect_identical(.run_id("sample_01.mzML"), "sample_01.mzML")
expect_identical(.run_id('a & "b" <c>\'.mzML'), "a____b___c__.mzML")
expect_identical(.run_id("1 run.mzML"), "_1_run.mzML")
expect_identical(.run_id("-x.mzML"), "_-x.mzML")
expect_true(grepl(
  "^[A-Za-z_][A-Za-z0-9._-]*$",
  .run_id("\u00e9t\u00e9 1.mzML")
))
esc_dir <- tempfile("fixxml_esc_")
dir.create(esc_dir)
esc_tf <- write_mock_xml(file.path(esc_dir, "a & b's.mzML"))
.fix_xml(esc_tf)
esc_lines <- readLines(esc_tf, warn = FALSE)
expect_true(any(grepl('<run id="a___b_s.mzML"', esc_lines, fixed = TRUE)))
expect_true(any(grepl('value="NaN"', esc_lines, fixed = TRUE)))
unlink(esc_dir, recursive = TRUE)
