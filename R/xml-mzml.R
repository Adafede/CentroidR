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
    shifted <- as.numeric(sub(
      spec$re,
      "\\2",
      sub_lines,
      perl = TRUE,
      useBytes = TRUE
    )) +
      shift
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

#' Write a chunk of lines, hashing up to `<fileChecksum>` inline when present
#'
#' Flushes immediately after writing the `<fileChecksum>` open tag and calls
#' `digest::digest(out_path, algo = "sha1", file = TRUE)` with `length = Inf`
#' so files exceeding 2 GiB (`.Machine$integer.max`) are hashed accurately in
#' streaming C chunks without an extra seek/readback pass.
#'
#' @return logical(1). `TRUE` if `<fileChecksum>` was written inline.
#' @noRd
.emit_chunk_with_checksum <- function(chunk, con_out, out_path, eol) {
  chk_tag <- "<fileChecksum>"
  chk_hits <- grep(chk_tag, chunk, fixed = TRUE, useBytes = TRUE)
  if (length(chk_hits) == 0L) {
    writeLines(chunk, con_out, sep = eol, useBytes = TRUE)
    return(FALSE)
  }
  i <- chk_hits[[1L]]
  line <- chunk[[i]]
  chk_re <- "^(.*<fileChecksum>)([0-9a-fA-F]{40})(</fileChecksum>.*)$"
  if (!grepl(chk_re, line, perl = TRUE, useBytes = TRUE)) {
    stop("Malformed indexedmzML <fileChecksum> element in ", out_path)
  }
  prefix <- sub(chk_re, "\\1", line, perl = TRUE, useBytes = TRUE)
  suffix <- sub(chk_re, "\\3", line, perl = TRUE, useBytes = TRUE)
  if (i > 1L) {
    writeLines(chunk[seq_len(i - 1L)], con_out, sep = eol, useBytes = TRUE)
  }
  writeBin(charToRaw(prefix), con_out)
  flush(con_out)
  sha1 <- digest::digest(out_path, algo = "sha1", file = TRUE)
  writeBin(charToRaw(paste0(sha1, suffix, eol)), con_out)
  if (i < length(chunk)) {
    writeLines(
      chunk[(i + 1L):length(chunk)],
      con_out,
      sep = eol,
      useBytes = TRUE
    )
  }
  TRUE
}

#' Stream-rewrite an mzML file written by mzR
#'
#' Normalizes non-`xs:double` ProteoWizard/mzR literals (`value="nan"`,
#' `value="-nan"`, `value="inf"`, `value="-inf"`) to valid XML Schema literals
#' (`NaN`, `INF`, `-INF`) and replaces the `<run id="Experiment_1"` placeholder
#' with `run_attr`. The run element precedes every indexed element, so every
#' indexedmzML byte offset moves by the byte length difference of the run id;
#' `.shift_index_offsets()` applies it (with full index recomputation if
#' length-changing `-nan` literals occurred). Streams in binary mode preserving
#' input line endings so byte offsets and `<fileChecksum>` remain exact on both
#' LF and CRLF files.
#'
#' @return list with `has_var_shift` (logical(1)) and `eol` (character(1)),
#'   invisibly.
#' @noRd
.rewrite_xml_stream <- function(in_path, out_path, run_attr) {
  run_placeholder <- '<run id="Experiment_1"'
  run_shift <- nchar(run_attr, type = "bytes") -
    nchar(run_placeholder, type = "bytes")
  eol <- .detect_eol(in_path)
  shift <- 0
  has_var_shift <- FALSE
  eq_literals <- list(
    c('value="nan"', 'value="NaN"'),
    c('value="inf"', 'value="INF"'),
    c('value="-inf"', 'value="-INF"')
  )
  con_in <- file(in_path, open = "rb")
  on.exit(close(con_in), add = TRUE)
  con_out <- file(out_path, open = "wb")
  on.exit(close(con_out), add = TRUE)
  repeat {
    chunk <- readLines(con_in, n = 65536L, warn = FALSE)
    if (length(chunk) == 0L) {
      break
    }
    for (pair in eq_literals) {
      hit <- grep(pair[[1L]], chunk, fixed = TRUE, useBytes = TRUE)
      if (length(hit) > 0L) {
        chunk[hit] <- gsub(
          pattern = pair[[1L]],
          replacement = pair[[2L]],
          x = chunk[hit],
          fixed = TRUE,
          useBytes = TRUE
        )
      }
    }
    neg_nan_hit <- grep('value="-nan"', chunk, fixed = TRUE, useBytes = TRUE)
    if (length(neg_nan_hit) > 0L) {
      chunk[neg_nan_hit] <- gsub(
        pattern = 'value="-nan"',
        replacement = 'value="NaN"',
        x = chunk[neg_nan_hit],
        fixed = TRUE,
        useBytes = TRUE
      )
      has_var_shift <- TRUE
    }
    run_hit <- grep(run_placeholder, chunk, fixed = TRUE, useBytes = TRUE)
    if (length(run_hit) > 0L) {
      chunk[run_hit] <- gsub(
        pattern = run_placeholder,
        replacement = run_attr,
        x = chunk[run_hit],
        fixed = TRUE,
        useBytes = TRUE
      )
      shift <- shift + length(run_hit) * run_shift
    }
    if (shift != 0 && !has_var_shift) {
      chunk <- .shift_index_offsets(chunk, shift)
    }
    if (has_var_shift) {
      writeLines(chunk, con_out, sep = eol, useBytes = TRUE)
    } else {
      .emit_chunk_with_checksum(chunk, con_out, out_path, eol)
    }
  }
  invisible(list(
    has_var_shift = has_var_shift,
    eol = eol
  ))
}

#' Scan exact byte positions of `<spectrum>`, `<chromatogram>`, and `<indexList>`
#' @noRd
.scan_index_positions <- function(path, eol) {
  eol_bytes <- as.numeric(nchar(eol, type = "bytes"))
  offsets <- list(
    spectrum = new.env(parent = emptyenv()),
    chromatogram = new.env(parent = emptyenv())
  )
  tag_specs <- list(
    list(kind = "spectrum", tag = "<spectrum "),
    list(kind = "chromatogram", tag = "<chromatogram ")
  )
  index_list_pos <- NA_real_
  pos <- 0
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  repeat {
    chunk <- readLines(con, n = 65536L, warn = FALSE)
    if (length(chunk) == 0L) {
      break
    }
    line_bytes <- nchar(chunk, type = "bytes") + eol_bytes
    line_starts <- pos + c(0, cumsum(line_bytes[-length(line_bytes)]))
    for (spec in tag_specs) {
      hits <- grep(spec$tag, chunk, fixed = TRUE, useBytes = TRUE)
      for (i in hits) {
        line <- chunk[[i]]
        m <- regexpr('\\sid="([^"]+)"', line, perl = TRUE, useBytes = TRUE)
        if (m > 0L) {
          id_attr <- regmatches(line, m)
          id_val <- sub('^\\sid="([^"]+)"$', "\\1", id_attr)
          col <- as.numeric(
            regexpr(spec$tag, line, fixed = TRUE, useBytes = TRUE)
          ) -
            1
          offsets[[spec$kind]][[id_val]] <- line_starts[[i]] + col
        }
      }
    }
    il_hits <- grep("<indexList ", chunk, fixed = TRUE, useBytes = TRUE)
    if (length(il_hits) > 0L) {
      i <- il_hits[[1L]]
      col <- as.numeric(
        regexpr("<indexList ", chunk[[i]], fixed = TRUE, useBytes = TRUE)
      ) -
        1
      index_list_pos <- line_starts[[i]] + col
    }
    pos <- pos + sum(line_bytes)
  }
  list(offsets = offsets, index_list_pos = index_list_pos)
}

#' Stream-rewrite `<offset>` and `<indexListOffset>` with exact byte positions
#' @noRd
.rewrite_index_offsets <- function(path, tmp_out, pos_info, eol) {
  con_in <- file(path, open = "rb")
  on.exit(close(con_in), add = TRUE)
  con_out <- file(tmp_out, open = "wb")
  on.exit(close(con_out), add = TRUE)

  cur_index <- NULL
  idx_open_re <- '<index\\s+name="([^"]+)"'
  idx_close_tag <- "</index>"
  off_re <- '^(\\s*<offset [^>]*idRef="([^"]+)"[^>]*>)([0-9]+)(</offset>.*)$'
  ilo_re <- "^(\\s*<indexListOffset>)([0-9]+)(</indexListOffset>.*)$"

  repeat {
    chunk <- readLines(con_in, n = 65536L, warn = FALSE)
    if (length(chunk) == 0L) {
      break
    }
    idx_lines <- sort(unique(c(
      grep("<index ", chunk, fixed = TRUE, useBytes = TRUE),
      grep(idx_close_tag, chunk, fixed = TRUE, useBytes = TRUE),
      grep("<offset ", chunk, fixed = TRUE, useBytes = TRUE)
    )))
    for (i in idx_lines) {
      line <- chunk[[i]]
      if (grepl(idx_open_re, line, perl = TRUE, useBytes = TRUE)) {
        cur_index <- sub(
          paste0("^.*", idx_open_re, ".*$"),
          "\\1",
          line,
          perl = TRUE,
          useBytes = TRUE
        )
      }
      if (grepl(off_re, line, perl = TRUE, useBytes = TRUE)) {
        id_ref <- sub(off_re, "\\2", line, perl = TRUE, useBytes = TRUE)
        bucket <- if (
          !is.null(cur_index) && cur_index %in% names(pos_info$offsets)
        ) {
          pos_info$offsets[[cur_index]]
        } else {
          NULL
        }
        if (
          !is.null(bucket) && exists(id_ref, envir = bucket, inherits = FALSE)
        ) {
          chunk[[i]] <- paste0(
            sub(off_re, "\\1", line, perl = TRUE, useBytes = TRUE),
            sprintf("%.0f", bucket[[id_ref]]),
            sub(off_re, "\\4", line, perl = TRUE, useBytes = TRUE)
          )
        }
      }
      if (grepl(idx_close_tag, line, fixed = TRUE, useBytes = TRUE)) {
        cur_index <- NULL
      }
    }
    ilo_hits <- grep("<indexListOffset>", chunk, fixed = TRUE, useBytes = TRUE)
    if (length(ilo_hits) > 0L && is.finite(pos_info$index_list_pos)) {
      for (i in ilo_hits) {
        line <- chunk[[i]]
        if (grepl(ilo_re, line, perl = TRUE, useBytes = TRUE)) {
          chunk[[i]] <- paste0(
            sub(ilo_re, "\\1", line, perl = TRUE, useBytes = TRUE),
            sprintf("%.0f", pos_info$index_list_pos),
            sub(ilo_re, "\\3", line, perl = TRUE, useBytes = TRUE)
          )
        }
      }
    }
    .emit_chunk_with_checksum(chunk, con_out, tmp_out, eol)
  }
  invisible(NULL)
}

#' Recompute exact indexedmzML byte offsets after variable-length XML edits
#' @noRd
.recompute_index_offsets <- function(path, eol) {
  pos_info <- .scan_index_positions(path, eol)
  tmp2 <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(tmp2), add = TRUE)
  .rewrite_index_offsets(path, tmp2, pos_info, eol)
  .replace_file(tmp2, path)
  invisible(NULL)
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
      checksum_end < 0 ||
      checksum_end > .Machine$integer.max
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
.fix_xml <- function(file_path, run_id_name = basename(file_path)) {
  temp_file <- tempfile(tmpdir = dirname(file_path))
  on.exit(unlink(temp_file), add = TRUE)
  run_attr <- sprintf('<run id="%s"', .run_id(run_id_name))
  info <- .rewrite_xml_stream(file_path, temp_file, run_attr)
  if (info$has_var_shift) {
    .recompute_index_offsets(temp_file, info$eol)
  }
  .replace_file(temp_file, file_path)
}
