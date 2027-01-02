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

#' Atomically replace `to` with `from` on the same filesystem
#' @noRd
.replace_file <- function(from, to) {
  if (dir.exists(to) || !file.exists(from) || !file.rename(from, to)) {
    stop("Failed to move exported file from ", from, " to ", to)
  }
}

.INDEX_OFFSET_TAG <- "<offset "
.INDEX_OFFSET_RE <- "^(\\s*<offset [^>]*>)([0-9]+)(</offset>.*)$"
.INDEX_LIST_OFFSET_TAG <- "<indexListOffset>"
.INDEX_LIST_OFFSET_RE <-
  "^(\\s*<indexListOffset>)([0-9]+)(</indexListOffset>.*)$"
.INDEX_OPEN_RE <- '<index\\s+name="([^"]+)"'
.INDEX_CLOSE_TAG <- "</index>"
.OFFSET_IDREF_RE <- '\\bidRef="([^"]+)"'

#' Add a byte shift to indexedmzML `<offset>` and `<indexListOffset>` values
#'
#' @param lines character. Lines of an indexedmzML file.
#' @param shift numeric(1). Bytes to add to every offset.
#' @return character. `lines` with shifted offsets.
#' @noRd
.shift_index_offsets <- function(lines, shift) {
  specs <- list(
    list(tag = .INDEX_OFFSET_TAG, re = .INDEX_OFFSET_RE),
    list(tag = .INDEX_LIST_OFFSET_TAG, re = .INDEX_LIST_OFFSET_RE)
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
#' `digest::digest(out_path, algo = "sha1", file = TRUE)` so files exceeding
#' 2 GiB (`.Machine$integer.max`) are hashed in streaming C chunks without an
#' extra seek or readback pass.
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

#' Activation parameters of every spectrum of an mzML file
#'
#' mzR reads the collision energy but not the dissociation method, and writes
#' collision-induced dissociation for any spectrum with a collision energy.
#' Groups captured lines by integer run boundaries (`which(diff)`) instead of
#' `split()` factor/string conversion. Complexity: \eqn{O(L)} in file lines.
#'
#' @param path character(1). Input mzML file.
#' @param n integer(1). Number of spectra read from `path` by mzR.
#' @return list of length `n` with the `<cvParam>` and `<userParam>` elements of
#'   the first `<activation>` of each spectrum. `NULL` where there is none, or
#'   where it refers to parameter groups or vocabularies the output may lack.
#' @noRd
.read_activations <- function(path, n) {
  lines <- list()
  owner <- list()
  seen <- 0
  inside <- 0
  con <- gzfile(path, open = "rb")
  on.exit(close(con), add = TRUE)
  repeat {
    chunk <- readLines(con, n = 65536L, warn = FALSE)
    if (length(chunk) == 0L) {
      break
    }
    has <- function(tag) grepl(tag, chunk, fixed = TRUE, useBytes = TRUE)
    spectrum <- seen + cumsum(has("<spectrum "))
    opened <- inside + cumsum(has("<activation>"))
    closed <- cumsum(has("</activation>"))
    keep <- opened > closed | has("</activation>")
    if (any(keep)) {
      lines[[length(lines) + 1L]] <- chunk[keep]
      owner[[length(owner) + 1L]] <- spectrum[keep]
    }
    seen <- spectrum[[length(spectrum)]]
    inside <- opened[[length(opened)]] - closed[[length(closed)]]
  }
  res <- vector("list", n)
  if (seen != n || !length(lines)) {
    return(res)
  }
  all_lines <- unlist(lines, use.names = FALSE)
  all_owner <- unlist(owner, use.names = FALSE)
  n_all <- length(all_owner)
  chg <- which(all_owner[-1L] != all_owner[-n_all])
  starts <- c(1L, chg + 1L)
  ends <- c(chg, n_all)
  for (b in seq_along(starts)) {
    s_i <- all_owner[[starts[[b]]]]
    if (s_i <= 0L || s_i > n) {
      next
    }
    first <- paste(all_lines[starts[[b]]:ends[[b]]], collapse = " ")
    first <- sub("</activation>.*$", "", first, useBytes = TRUE)
    first <- sub("^.*<activation>", "", first, useBytes = TRUE)
    params <- regmatches(
      first,
      gregexpr("<(cvParam|userParam) [^>]*/>", first, useBytes = TRUE)
    )[[1L]]
    rest <- gsub("<(cvParam|userParam) [^>]*/>", "", first, useBytes = TRUE)
    known_cv <- !grepl("^<cvParam ", params) |
      grepl(' cvRef="(MS|UO)"', params, useBytes = TRUE)
    if (length(params) > 0L && !nzchar(trimws(rest)) && all(known_cv)) {
      res[[s_i]] <- params
    }
  }
  res
}

#' Restore what the mzR export loses or misstates about each spectrum
#'
#' @param chunk character. Lines written by mzR, holding only complete
#'   `<activation>` and `<fileContent>` elements.
#' @param seen numeric(1). Number of `<spectrum>` elements before `chunk`.
#' @param edits list with one element per spectrum in `activation`, `tic`, and
#'   `is_area`, and `all_centroided` (logical(1)). See `.spectrum_edits()`.
#' @return list with the edited `chunk` and the updated `seen`.
#' @noRd
.apply_spectrum_edits <- function(chunk, seen, edits) {
  has <- function(tag) grepl(tag, chunk, fixed = TRUE, useBytes = TRUE)
  spectrum <- seen + cumsum(has("<spectrum "))

  tic_lines <- which(has('accession="MS:1000285"') & spectrum > 0)
  tic <- edits$tic[spectrum[tic_lines]]
  known <- is.finite(tic) & tic > 0
  chunk[tic_lines[known]] <- paste0(
    sub('value=".*$', "", chunk[tic_lines[known]], useBytes = TRUE),
    sprintf('value="%.15g"/>', tic[known])
  )

  ## The PSI-MS vocabulary has no unit for intensity times m/z.
  int_lines <- which(
    (has('accession="MS:1000515"') | has('accession="MS:1000505"')) &
      spectrum > 0
  )
  int_lines <- int_lines[edits$is_area[spectrum[int_lines]]]
  chunk[int_lines] <- sub(
    ' unitCvRef="MS" unitAccession="MS:1000131" unitName="[^"]*"',
    "",
    chunk[int_lines],
    useBytes = TRUE
  )

  drop <- rep(FALSE, length(chunk))
  insert_after <- NULL
  fc_start <- which(has("<fileContent>"))
  fc_end <- which(has("</fileContent>"))
  if (length(fc_start) > 0L && length(fc_end) > 0L) {
    fc_range <- fc_start[[1L]]:fc_end[[1L]]
    profile_fc <- fc_range[grepl(
      'accession="MS:1000128"',
      chunk[fc_range],
      fixed = TRUE,
      useBytes = TRUE
    )]
    has_cen_fc <- any(grepl(
      'accession="MS:1000127"',
      chunk[fc_range],
      fixed = TRUE,
      useBytes = TRUE
    ))
    if (edits$all_centroided && length(profile_fc) > 0L) {
      if (has_cen_fc) {
        drop[profile_fc] <- TRUE
      } else {
        first_p <- profile_fc[[1L]]
        chunk[first_p] <- sub(
          'accession="MS:1000128" name="profile spectrum"',
          'accession="MS:1000127" name="centroid spectrum"',
          chunk[first_p],
          fixed = TRUE,
          useBytes = TRUE
        )
        if (length(profile_fc) > 1L) {
          drop[profile_fc[-1L]] <- TRUE
        }
      }
    } else if (
      isTRUE(edits$any_centroided) && length(profile_fc) > 0L && !has_cen_fc
    ) {
      insert_after <- profile_fc[[1L]]
    }
  }

  opened <- which(has("<activation>"))
  closed <- which(has("</activation>"))
  for (k in seq_along(opened)) {
    params <- edits$activation[[spectrum[[opened[[k]]]]]]
    if (!is.null(params)) {
      drop[opened[[k]]:closed[[k]]] <- TRUE
      drop[opened[[k]]] <- FALSE
      chunk[[opened[[k]]]] <- paste0(
        sub("<activation>.*$", "", chunk[[opened[[k]]]], useBytes = TRUE),
        "<activation>",
        paste(params, collapse = ""),
        "</activation>"
      )
    }
  }
  if (!is.null(insert_after)) {
    cen_param <- paste0(
      '<cvParam cvRef="MS" accession="MS:1000127" ',
      'name="centroid spectrum" value=""/>'
    )
    if (
      grepl(
        "</fileContent>",
        chunk[[insert_after]],
        fixed = TRUE,
        useBytes = TRUE
      )
    ) {
      chunk[[insert_after]] <- sub(
        "</fileContent>",
        paste0(cen_param, "</fileContent>"),
        chunk[[insert_after]],
        fixed = TRUE,
        useBytes = TRUE
      )
    } else {
      cen_line <- paste0(
        sub("<cvParam.*$", "", chunk[[insert_after]], useBytes = TRUE),
        cen_param
      )
      chunk <- append(chunk, cen_line, after = insert_after)
      drop <- append(drop, FALSE, after = insert_after)
    }
  }
  list(chunk = chunk[!drop], seen = spectrum[[length(spectrum)]])
}

#' Vectorized rewrite of `<offset>` and `<indexListOffset>` inside one chunk
#'
#' Partitions the chunk by `<index name="...">` / `</index>` boundaries and
#' replaces all `<offset>` entries per index block using vectorized regex/paste
#' calls rather than a 6-regex-per-line scalar loop.
#' @noRd
.rewrite_index_offsets_chunk <- function(
  chunk,
  offsets,
  index_list_pos,
  cur_index,
  n_used
) {
  off_hits <- grep(.INDEX_OFFSET_TAG, chunk, fixed = TRUE, useBytes = TRUE)
  open_hits <- grep("<index ", chunk, fixed = TRUE, useBytes = TRUE)
  close_hits <- grep(.INDEX_CLOSE_TAG, chunk, fixed = TRUE, useBytes = TRUE)

  if (
    length(off_hits) > 0L || length(open_hits) > 0L || length(close_hits) > 0L
  ) {
    ## Assign each offset line its enclosing index name across chunk spans.
    ev_pos <- c(open_hits, close_hits)
    if (length(ev_pos) == 0L) {
      off_idx_names <- rep.int(cur_index, length(off_hits))
    } else {
      ord <- order(ev_pos)
      ev_pos <- ev_pos[ord]
      ev_is_open <- c(
        rep.int(TRUE, length(open_hits)),
        rep.int(FALSE, length(close_hits))
      )[ord]
      ## Build boundary segments (line_start, line_end, name) across chunk.
      n_ev <- length(ev_pos)
      off_idx_names <- character(length(off_hits))
      seg_start <- 1L
      for (e in seq_len(n_ev)) {
        pos_e <- ev_pos[[e]]
        if (pos_e > seg_start) {
          in_seg <- which(off_hits >= seg_start & off_hits < pos_e)
          if (length(in_seg) > 0L) {
            off_idx_names[in_seg] <- cur_index
          }
        }
        line_e <- chunk[[pos_e]]
        if (ev_is_open[[e]]) {
          if (grepl(.INDEX_OPEN_RE, line_e, perl = TRUE, useBytes = TRUE)) {
            cur_index <- sub(
              paste0("^.*", .INDEX_OPEN_RE, ".*$"),
              "\\1",
              line_e,
              perl = TRUE,
              useBytes = TRUE
            )
          }
          if (grepl(.INDEX_CLOSE_TAG, line_e, fixed = TRUE, useBytes = TRUE)) {
            cur_index <- ""
          }
        } else {
          cur_index <- ""
        }
        seg_start <- pos_e + 1L
      }
      if (seg_start <= length(chunk)) {
        in_tail <- which(off_hits >= seg_start)
        if (length(in_tail) > 0L) {
          off_idx_names[in_tail] <- cur_index
        }
      }
    }

    if (length(off_hits) > 0L) {
      sub_lines <- chunk[off_hits]
      ok_re <- grepl(.INDEX_OFFSET_RE, sub_lines, perl = TRUE, useBytes = TRUE)
      ok_id <- grepl(.OFFSET_IDREF_RE, sub_lines, perl = TRUE, useBytes = TRUE)
      ok <- ok_re & ok_id
      if (!all(ok)) {
        stop("Malformed indexedmzML offset element: ", sub_lines[!ok][[1L]])
      }
      for (kind in unique(off_idx_names)) {
        pos_mask <- which(off_idx_names == kind)
        n_avail <- length(offsets[[kind]])
        used_k <- if (kind %in% names(n_used)) n_used[[kind]] else 0L
        if (n_avail == 0L || used_k >= n_avail) {
          next
        }
        n_take <- min(length(pos_mask), n_avail - used_k)
        take_idx <- pos_mask[seq_len(n_take)]
        target_lines <- sub_lines[take_idx]
        new_vals <- offsets[[kind]][(used_k + 1L):(used_k + n_take)]
        chunk[off_hits[take_idx]] <- paste0(
          sub(
            .INDEX_OFFSET_RE,
            "\\1",
            target_lines,
            perl = TRUE,
            useBytes = TRUE
          ),
          sprintf("%.0f", new_vals),
          sub(
            .INDEX_OFFSET_RE,
            "\\3",
            target_lines,
            perl = TRUE,
            useBytes = TRUE
          )
        )
        n_used[[kind]] <- used_k + n_take
      }
    }
  }

  ilo_hits <- grep(
    .INDEX_LIST_OFFSET_TAG,
    chunk,
    fixed = TRUE,
    useBytes = TRUE
  )
  if (length(ilo_hits) > 0L) {
    if (is.na(index_list_pos)) {
      stop(
        "Malformed indexedmzML offset element: missing <indexList> for ",
        "<indexListOffset>"
      )
    }
    ilo_lines <- chunk[ilo_hits]
    ok <- grepl(.INDEX_LIST_OFFSET_RE, ilo_lines, perl = TRUE, useBytes = TRUE)
    if (!all(ok)) {
      stop("Malformed indexedmzML offset element: ", ilo_lines[!ok][[1L]])
    }
    chunk[ilo_hits] <- paste0(
      sub(
        .INDEX_LIST_OFFSET_RE,
        "\\1",
        ilo_lines,
        perl = TRUE,
        useBytes = TRUE
      ),
      sprintf("%.0f", index_list_pos),
      sub(
        .INDEX_LIST_OFFSET_RE,
        "\\3",
        ilo_lines,
        perl = TRUE,
        useBytes = TRUE
      )
    )
  }

  list(chunk = chunk, cur_index = cur_index, n_used = n_used)
}

#' Extend a chunk until `<activation>` and `<fileContent>` tag balances close
#'
#' Maintains scalar running balances in \eqn{O(1)} per appended line and
#' buffers extra lines in a list concatenated once, avoiding \eqn{O(B^2)}
#' repeated vector copies across large multi-line XML elements.
#' @noRd
.close_split_xml_tags <- function(chunk, con_in) {
  open_act <- sum(grepl("<activation>", chunk, fixed = TRUE, useBytes = TRUE)) -
    sum(grepl("</activation>", chunk, fixed = TRUE, useBytes = TRUE))
  open_fc <- sum(grepl("<fileContent>", chunk, fixed = TRUE, useBytes = TRUE)) -
    sum(grepl("</fileContent>", chunk, fixed = TRUE, useBytes = TRUE))
  if (open_act <= 0L && open_fc <= 0L) {
    return(chunk)
  }
  buf <- list(chunk)
  n_buf <- 1L
  while (open_act > 0L || open_fc > 0L) {
    next_line <- readLines(con_in, n = 1L, warn = FALSE)
    if (!length(next_line)) {
      stop("Unexpected end of mzML inside activation or fileContent")
    }
    n_buf <- n_buf + 1L
    buf[[n_buf]] <- next_line
    if (grepl("<activation>", next_line, fixed = TRUE, useBytes = TRUE)) {
      open_act <- open_act + 1L
    }
    if (grepl("</activation>", next_line, fixed = TRUE, useBytes = TRUE)) {
      open_act <- open_act - 1L
    }
    if (grepl("<fileContent>", next_line, fixed = TRUE, useBytes = TRUE)) {
      open_fc <- open_fc + 1L
    }
    if (grepl("</fileContent>", next_line, fixed = TRUE, useBytes = TRUE)) {
      open_fc <- open_fc - 1L
    }
  }
  unlist(buf, use.names = FALSE)
}

#' Stream-rewrite an mzML file written by mzR in a single pass
#'
#' Normalizes non-`xs:double` ProteoWizard/mzR literals (`value="nan"`,
#' `value="-nan"`, `value="inf"`, `value="-inf"`), replaces `<run id="..."`,
#' applies `edits` (`.apply_spectrum_edits()`) when non-`NULL`, tracks exact
#' output byte positions inline when `recompute_offsets = TRUE`, rewrites
#' `<offset>` / `<indexListOffset>` vectorized, and emits the SHA-1
#' `<fileChecksum>` inline without a second pass over the file.
#'
#' @return list with `has_var_shift` (logical(1)) and `eol` (character(1)),
#'   invisibly.
#' @noRd
.rewrite_xml_stream <- function(
  in_path,
  out_path,
  run_attr,
  edits = NULL,
  recompute_offsets = FALSE
) {
  run_re <- '<run id="[^"]*"'
  eol <- .detect_eol(in_path)
  eol_bytes <- as.numeric(nchar(eol, type = "bytes"))
  shift <- 0
  has_var_shift <- !is.null(edits)
  seen <- 0
  eq_literals <- list(
    c('value="nan"', 'value="NaN"'),
    c('value="inf"', 'value="INF"'),
    c('value="-inf"', 'value="-INF"')
  )
  ## Inline byte-offset tracking state used when recompute_offsets = TRUE.
  out_pos <- 0
  spec_chunks <- list()
  chrom_chunks <- list()
  index_list_pos <- NA_real_
  offsets_ready <- FALSE
  offsets <- list(spectrum = numeric(), chromatogram = numeric())
  cur_index <- ""
  n_used <- c(spectrum = 0L, chromatogram = 0L)

  con_in <- file(in_path, open = "rb")
  on.exit(close(con_in), add = TRUE)
  con_out <- file(out_path, open = "wb")
  on.exit(close(con_out), add = TRUE)
  repeat {
    chunk <- readLines(con_in, n = 65536L, warn = FALSE)
    if (length(chunk) == 0L) {
      break
    }
    if (!is.null(edits)) {
      chunk <- .close_split_xml_tags(chunk, con_in)
      edited <- .apply_spectrum_edits(chunk, seen, edits)
      chunk <- edited$chunk
      seen <- edited$seen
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
    run_hit <- grep(run_re, chunk, useBytes = TRUE)
    if (length(run_hit) > 0L) {
      with_run_id <- sub(run_re, run_attr, chunk[run_hit], useBytes = TRUE)
      shift <- shift +
        sum(
          nchar(with_run_id, type = "bytes") -
            nchar(chunk[run_hit], type = "bytes")
        )
      chunk[run_hit] <- with_run_id
    }
    if (recompute_offsets) {
      line_bytes <- nchar(chunk, type = "bytes") + eol_bytes
      line_starts <- out_pos + c(0, cumsum(line_bytes[-length(line_bytes)]))
      sp_hits <- grep("<spectrum ", chunk, fixed = TRUE, useBytes = TRUE)
      if (length(sp_hits) > 0L) {
        col <- as.numeric(
          regexpr("<spectrum ", chunk[sp_hits], fixed = TRUE, useBytes = TRUE)
        ) -
          1
        spec_chunks[[length(spec_chunks) + 1L]] <- line_starts[sp_hits] + col
      }
      ch_hits <- grep("<chromatogram ", chunk, fixed = TRUE, useBytes = TRUE)
      if (length(ch_hits) > 0L) {
        col <- as.numeric(
          regexpr(
            "<chromatogram ",
            chunk[ch_hits],
            fixed = TRUE,
            useBytes = TRUE
          )
        ) -
          1
        chrom_chunks[[length(chrom_chunks) + 1L]] <- line_starts[ch_hits] + col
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
      has_idx_tag <- !offsets_ready &&
        (length(il_hits) > 0L ||
          any(grepl(.INDEX_OFFSET_TAG, chunk, fixed = TRUE, useBytes = TRUE)) ||
          any(grepl(
            .INDEX_LIST_OFFSET_TAG,
            chunk,
            fixed = TRUE,
            useBytes = TRUE
          )))
      if (has_idx_tag) {
        offsets <- list(
          spectrum = unlist(spec_chunks, use.names = FALSE) %||% numeric(),
          chromatogram = unlist(chrom_chunks, use.names = FALSE) %||% numeric()
        )
        offsets_ready <- TRUE
      }
      if (offsets_ready) {
        if (shift != 0 && !has_var_shift) {
          chunk <- .shift_index_offsets(chunk, shift)
        } else {
          rw <- .rewrite_index_offsets_chunk(
            chunk = chunk,
            offsets = offsets,
            index_list_pos = index_list_pos,
            cur_index = cur_index,
            n_used = n_used
          )
          chunk <- rw$chunk
          cur_index <- rw$cur_index
          n_used <- rw$n_used
        }
      }
      out_pos <- out_pos + sum(line_bytes)
      .emit_chunk_with_checksum(chunk, con_out, out_path, eol)
    } else {
      if (shift != 0 && !has_var_shift) {
        chunk <- .shift_index_offsets(chunk, shift)
      }
      if (has_var_shift) {
        writeLines(chunk, con_out, sep = eol, useBytes = TRUE)
      } else {
        .emit_chunk_with_checksum(chunk, con_out, out_path, eol)
      }
    }
  }
  invisible(list(
    has_var_shift = has_var_shift,
    eol = eol
  ))
}

#' Repair exported mzML in one streaming pass with exact offsets and SHA-1
#' @noRd
.fix_xml <- function(
  file_path,
  run_id_name = basename(file_path),
  edits = NULL
) {
  temp_file <- tempfile(tmpdir = dirname(file_path))
  on.exit(unlink(temp_file), add = TRUE)
  run_attr <- sprintf('<run id="%s"', .run_id(run_id_name))
  .rewrite_xml_stream(
    in_path = file_path,
    out_path = temp_file,
    run_attr = run_attr,
    edits = edits,
    recompute_offsets = TRUE
  )
  .replace_file(temp_file, file_path)
}
