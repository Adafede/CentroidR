#' mzML `run/@id` from a file name
#'
#' `run/@id` is `xs:ID`, i.e. an XML NCName. Characters outside
#' `[A-Za-z0-9._-]` become `_`, and `_` is prepended unless the name starts
#' with a letter or `_`. The result needs no XML escaping.
#'
#' @param x character(1). File name.
#' @return character(1). NCName.
#' @noRd
.run_id <- function(x) {
  x <- gsub("[^A-Za-z0-9._-]", "_", x, perl = TRUE)
  if (grepl("^[A-Za-z_]", x)) x else paste0("_", x)
}

#' @noRd
.replace_file <- function(from, to) {
  if (dir.exists(to) || !file.exists(from) || !file.rename(from, to)) {
    stop("Failed to move exported file from ", from, " to ", to)
  }
}

#' Add a byte shift to indexedmzML `<offset>` and `<indexListOffset>` values
#'
#' @param lines character. Lines of an indexedmzML file.
#' @param shift numeric(1). Bytes to add to every offset.
#' @return character. `lines` with shifted offsets.
#' @noRd
.shift_index_offsets <- function(lines, shift) {
  specs <- list(
    list(
      tag = "<offset ",
      re = "^(\\s*<offset [^>]*>)([0-9]+)(</offset>.*)$"
    ),
    list(
      tag = "<indexListOffset>",
      re = "^(\\s*<indexListOffset>)([0-9]+)(</indexListOffset>.*)$"
    )
  )
  for (spec in specs) {
    i <- grep(spec$tag, lines, fixed = TRUE, useBytes = TRUE)
    if (length(i) == 0L) {
      next
    }
    sub_lines <- lines[i]
    ok <- grepl(spec$re, sub_lines, perl = TRUE, useBytes = TRUE)
    if (!all(ok)) {
      stop("Malformed indexedmzML offset element: ", sub_lines[!ok][[1L]])
    }
    shifted <- as.numeric(sub(spec$re, "\\2", sub_lines, perl = TRUE)) + shift
    if (any(!is.finite(shifted) | shifted < 0)) {
      stop("Invalid negative indexedmzML offset after shift")
    }
    lines[i] <- paste0(
      sub(spec$re, "\\1", sub_lines, perl = TRUE, useBytes = TRUE),
      sprintf("%.0f", shifted),
      sub(spec$re, "\\3", sub_lines, perl = TRUE, useBytes = TRUE)
    )
  }
  lines
}

#' Detect the line ending of a text file (`"\r\n"` or `"\n"`)
#' @noRd
.detect_eol <- function(path) {
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  buf <- readBin(con, what = "raw", n = 4096L)
  lf <- which(buf == as.raw(0x0a))
  if (
    length(lf) > 0L && lf[[1L]] > 1L && buf[[lf[[1L]] - 1L]] == as.raw(0x0d)
  ) {
    "\r\n"
  } else {
    "\n"
  }
}

#' Stream-rewrite an mzML file written by mzR
#'
#' Replaces `value="nan"` with the `xs:double` literal `value="NaN"` (same byte
#' length) and the `<run id="Experiment_1"` placeholder with `run_attr`. The
#' run element precedes every indexed element, so every indexedmzML byte offset
#' moves by the byte length difference of the run id; `.shift_index_offsets()`
#' applies it. Streams in binary mode preserving the input line endings so byte
#' offsets and `<fileChecksum>` remain exact on both LF and CRLF files.
#'
#' @return numeric(1), invisibly. Byte length of the output up to the end of
#'   the `<fileChecksum>` open tag, or `NA` if the file has none.
#' @noRd
.rewrite_xml_stream <- function(in_path, out_path, run_attr) {
  run_placeholder <- '<run id="Experiment_1"'
  run_shift <- nchar(run_attr, type = "bytes") -
    nchar(run_placeholder, type = "bytes")
  eol <- .detect_eol(in_path)
  eol_bytes <- nchar(eol, type = "bytes")
  shift <- 0
  bytes_out <- 0
  checksum_end <- NA_real_
  checksum_tag <- "<fileChecksum>"
  con_in <- file(in_path, open = "rb")
  on.exit(close(con_in), add = TRUE)
  con_out <- file(out_path, open = "wb")
  on.exit(close(con_out), add = TRUE)
  repeat {
    chunk <- readLines(con_in, n = 65536L, warn = FALSE)
    if (length(chunk) == 0L) {
      break
    }
    chunk <- gsub(
      pattern = 'value="nan"',
      replacement = 'value="NaN"',
      x = chunk,
      fixed = TRUE,
      useBytes = TRUE
    )
    run_line <- grepl(run_placeholder, chunk, fixed = TRUE, useBytes = TRUE)
    if (any(run_line)) {
      chunk <- gsub(
        pattern = run_placeholder,
        replacement = run_attr,
        x = chunk,
        fixed = TRUE,
        useBytes = TRUE
      )
      shift <- shift + sum(run_line) * run_shift
    }
    if (shift != 0) {
      chunk <- .shift_index_offsets(chunk, shift)
    }
    tag_line <- grep(checksum_tag, chunk, fixed = TRUE, useBytes = TRUE)
    line_bytes <- nchar(chunk, type = "bytes") + eol_bytes
    if (length(tag_line) > 0L) {
      i <- tag_line[[1L]]
      checksum_end <- bytes_out +
        sum(line_bytes[seq_len(i - 1L)]) +
        as.numeric(regexpr(
          checksum_tag,
          chunk[[i]],
          fixed = TRUE,
          useBytes = TRUE
        )) +
        nchar(checksum_tag, type = "bytes") -
        1
    }
    bytes_out <- bytes_out + sum(line_bytes)
    writeLines(chunk, con_out, sep = eol, useBytes = TRUE)
  }
  invisible(checksum_end)
}

#' Write the indexedmzML SHA-1 file checksum
#'
#' indexedmzML 1.1.2: `<fileChecksum>` holds the SHA-1 of the file from its
#' first byte to the end of the `<fileChecksum>` open tag. The 40 hex digits
#' that follow the tag are overwritten in place.
#'
#' @param path character(1). indexedmzML file.
#' @param checksum_end numeric(1). Byte length up to the end of the open tag.
#' @return NULL, invisibly.
#' @noRd
.write_file_checksum <- function(path, checksum_end) {
  if (
    !is.numeric(checksum_end) ||
      length(checksum_end) != 1L ||
      !is.finite(checksum_end) ||
      checksum_end < 0
  ) {
    stop("Invalid checksum byte offset for ", path)
  }
  con <- file(path, open = "r+b")
  on.exit(close(con), add = TRUE)
  seek(con, where = checksum_end, rw = "read")
  raw_tail <- readBin(con, what = "raw", n = 55L)
  if (
    length(raw_tail) < 55L ||
      any(raw_tail == as.raw(0L)) ||
      !grepl(
        "^[0-9a-fA-F]{40}</fileChecksum>$",
        rawToChar(raw_tail),
        perl = TRUE
      )
  ) {
    stop("Malformed indexedmzML <fileChecksum> element in ", path)
  }
  sha1 <- digest::digest(
    path,
    algo = "sha1",
    file = TRUE,
    length = checksum_end
  )
  seek(con, where = checksum_end, rw = "write")
  writeBin(charToRaw(sha1), con)
  invisible(NULL)
}

#' @noRd
.fix_xml <- function(file_path) {
  temp_file <- tempfile(tmpdir = dirname(file_path))
  on.exit(unlink(temp_file), add = TRUE)
  run_attr <- sprintf('<run id="%s"', .run_id(basename(file_path)))
  checksum_end <- .rewrite_xml_stream(file_path, temp_file, run_attr)
  if (!is.na(checksum_end)) {
    .write_file_checksum(temp_file, checksum_end)
  }
  .replace_file(temp_file, file_path)
}
