#' @noRd
.peak_group_mzs <- function(
  peak_groups,
  mz_raw,
  int_raw,
  weighted,
  intensity_exponent,
  mzFun,
  centroid_method = "weighted",
  baseline_subtract = FALSE
) {
  if (!weighted || identical(centroid_method, "func")) {
    return(vapply(peak_groups, function(i) mzFun(mz_raw[i]), numeric(1)))
  }
  if (identical(centroid_method, "gaussian")) {
    return(vapply(
      peak_groups,
      function(i) {
        .fit_gaussian_peak(
          mz = mz_raw[i],
          ints = int_raw[i],
          exponent = intensity_exponent,
          baseline_subtract = baseline_subtract,
          mzFun = mzFun,
          need_area = FALSE
        )$mz
      },
      numeric(1)
    ))
  }
  if (!baseline_subtract && length(peak_groups) > 0L) {
    lens <- lengths(peak_groups)
    if (all(lens > 0L)) {
      idx_all <- unlist(peak_groups, use.names = FALSE)
      mz_sub <- mz_raw[idx_all]
      int_sub <- int_raw[idx_all]
      if (all(is.finite(mz_sub)) && all(is.finite(int_sub))) {
        grp_id <- rep.int(seq_along(peak_groups), lens)
        pos_sub <- .clamp_nonneg(int_sub)
        if (intensity_exponent == 0) {
          w_sub <- rep.int(1, length(pos_sub))
        } else {
          o <- order(grp_id, pos_sub, method = "radix")
          grp_max <- pos_sub[o[cumsum(lens)]]
          scale_sub <- grp_max[grp_id]
          w_sub <- numeric(length(pos_sub))
          nz <- which(pos_sub > 0)
          if (length(nz) > 0L) {
            w_sub[nz] <- (pos_sub[nz] / scale_sub[nz])^intensity_exponent
          }
        }
        sums <- rowsum(cbind(w_sub, mz_sub * w_sub), grp_id, reorder = FALSE)
        w_sum <- sums[, 1L]
        res <- sums[, 2L] / w_sum
        zero_w <- which(!is.finite(w_sum) | w_sum == 0 | !is.finite(res))
        if (length(zero_w) > 0L) {
          res[zero_w] <- vapply(
            peak_groups[zero_w],
            function(i) mzFun(mz_raw[i]),
            numeric(1)
          )
        }
        return(unname(res))
      }
    }
  }
  vapply(
    peak_groups,
    function(i) {
      .weighted_centroid(
        mz = mz_raw[i],
        ints = int_raw[i],
        exponent = intensity_exponent,
        baseline_subtract = baseline_subtract,
        mzFun = mzFun
      )
    },
    numeric(1)
  )
}

#' Vectorized intensity gate / aggregator for peak groups
#' @noRd
.eval_intensity_gate <- function(peak_groups, int_raw, intensityFun) {
  n_grp <- length(peak_groups)
  if (n_grp == 0L) {
    return(numeric(0))
  }
  base_fun <- attr(intensityFun, "centroidr_base_fun")
  min_dp <- attr(intensityFun, "centroidr_min_datapoints")
  agg_fun <- base_fun %||% intensityFun
  dp_gate <- if (!is.null(base_fun)) min_dp else 0L
  lens <- lengths(peak_groups)

  if (
    all(lens > 0L) &&
      (identical(agg_fun, base::max) || identical(agg_fun, base::sum))
  ) {
    out <- numeric(n_grp)
    if (dp_gate > 0L && all(lens < dp_gate)) {
      return(out)
    }
    is_sum <- identical(agg_fun, base::sum)
    idx_all <- unlist(peak_groups, use.names = FALSE)
    vals <- int_raw[idx_all]
    grp_id <- rep.int(seq_len(n_grp), lens)
    if (dp_gate > 0L) {
      pos_mask <- !is.na(vals) & vals > 0
      pos_counts <- tabulate(grp_id[pos_mask], nbins = n_grp)
      keep <- pos_counts >= dp_gate
      if (!any(keep)) {
        return(out)
      }
      if (is_sum) {
        sums <- rowsum(vals, grp_id, reorder = FALSE)
        out[keep] <- as.numeric(sums[keep, 1L])
        return(out)
      }
      o <- order(grp_id, vals, method = "radix")
      out[keep] <- vals[o[cumsum(lens)]][keep]
      return(out)
    }
    if (is_sum) {
      return(as.numeric(rowsum(vals, grp_id, reorder = FALSE)[, 1L]))
    }
    o <- order(grp_id, vals, method = "radix")
    return(vals[o[cumsum(lens)]])
  }
  vapply(peak_groups, function(i) intensityFun(int_raw[i]), numeric(1))
}

#' @noRd
.peak_group_intensities <- function(
  peak_groups,
  int_raw,
  intensityFun,
  mz_raw,
  intensity_method = "func",
  intensity_exponent = 3,
  baseline_subtract = FALSE
) {
  gates <- .eval_intensity_gate(peak_groups, int_raw, intensityFun)
  if (identical(intensity_method, "func")) {
    return(gates)
  }
  vapply(
    seq_along(peak_groups),
    function(k) {
      gate <- gates[[k]]
      if (!is.finite(gate) || gate <= 0) {
        return(0)
      }
      i <- peak_groups[[k]]
      if (identical(intensity_method, "trapezoid")) {
        return(.trapezoid_area(
          mz_raw[i],
          int_raw[i],
          baseline_subtract = baseline_subtract
        ))
      }
      fit <- .fit_gaussian_peak(
        mz = mz_raw[i],
        ints = int_raw[i],
        exponent = intensity_exponent,
        baseline_subtract = baseline_subtract,
        need_area = identical(intensity_method, "gaussian_area")
      )
      if (identical(intensity_method, "gaussian_area")) {
        fit$area
      } else {
        fit$apex
      }
    },
    numeric(1)
  )
}

#' @noRd
.peak_group_metadata <- function(peak_groups, meta) {
  cols <- as.list(as.data.frame(meta, stringsAsFactors = FALSE))
  lapply(peak_groups, function(i) {
    list2DF(lapply(cols, function(col) {
      u <- unique(col[i])
      if (length(u) == 1L) u else NA
    }))
  })
}

#' Estimate m/z and intensity for split peak groups via Gauss-Seidel deconvolution
#' @noRd
.combine_deconvolved_groups <- function(
  split_groups,
  peak_groups,
  mz_raw,
  int_raw,
  weighted,
  intensity_exponent,
  mzFun,
  intensityFun,
  centroid_method,
  intensity_method,
  baseline_subtract
) {
  dec_fits <- unlist(
    lapply(
      split_groups,
      .deconvolve_subpeaks,
      mz_raw = mz_raw,
      int_raw = int_raw,
      exponent = intensity_exponent,
      baseline_subtract = baseline_subtract,
      mzFun = mzFun,
      need_area = identical(intensity_method, "gaussian_area")
    ),
    recursive = FALSE
  )
  n <- length(peak_groups)
  mzs <- vapply(
    seq_len(n),
    function(j) {
      idx <- peak_groups[[j]]
      if (!weighted || identical(centroid_method, "func")) {
        mzFun(mz_raw[idx])
      } else if (identical(centroid_method, "gaussian")) {
        dec_fits[[j]]$mz
      } else {
        .weighted_centroid(
          mz = mz_raw[idx],
          ints = dec_fits[[j]]$ints_corr,
          exponent = intensity_exponent,
          baseline_subtract = FALSE,
          mzFun = mzFun
        )
      }
    },
    numeric(1)
  )
  gates <- .eval_intensity_gate(peak_groups, int_raw, intensityFun)
  base_int_fun <- attr(intensityFun, "centroidr_base_fun") %||% intensityFun
  ints <- vapply(
    seq_len(n),
    function(j) {
      gate <- gates[[j]]
      if (!is.finite(gate) || gate <= 0) {
        return(0)
      }
      ints_j <- dec_fits[[j]]$ints_corr
      if (identical(intensity_method, "gaussian_area")) {
        dec_fits[[j]]$area
      } else if (identical(intensity_method, "gaussian_apex")) {
        dec_fits[[j]]$apex
      } else if (identical(intensity_method, "trapezoid")) {
        .trapezoid_area(
          mz_raw[peak_groups[[j]]],
          ints_j,
          baseline_subtract = FALSE
        )
      } else {
        base_int_fun(ints_j)
      }
    },
    numeric(1)
  )
  list(mz = mzs, intensity = ints)
}

#' Handle spectra where every point is its own singleton group
#' @noRd
.combine_singletons <- function(
  x,
  mz_raw,
  int_raw,
  intensityFun,
  mzFun,
  weighted,
  intensity_exponent,
  centroid_method,
  intensity_method
) {
  std_mz_fun <- identical(mzFun, base::mean) ||
    identical(mzFun, stats::median) ||
    identical(mzFun, base::max) ||
    identical(mzFun, base::min)
  weighted_mode <- weighted && !identical(centroid_method, "func")
  mz_id_ok <- std_mz_fun ||
    (weighted_mode && (intensity_exponent == 0 || all(int_raw > 0)))
  base_fun <- attr(intensityFun, "centroidr_base_fun")
  min_dp <- attr(intensityFun, "centroidr_min_datapoints")
  std_int <- function(f) {
    identical(f, base::max) ||
      identical(f, base::sum) ||
      identical(f, base::mean)
  }
  if (identical(intensity_method, "func") && mz_id_ok) {
    if (is.null(min_dp) && std_int(intensityFun)) {
      return(x)
    }
    if (!is.null(min_dp) && min_dp == 1L && std_int(base_fun)) {
      if (all(int_raw > 0)) {
        return(x)
      }
      x[int_raw <= 0, "intensity"] <- 0
      return(x)
    }
  }
  if (!mz_id_ok) {
    if (weighted_mode) {
      zero_w <- which(int_raw <= 0)
      x[zero_w, "mz"] <- vapply(mz_raw[zero_w], mzFun, numeric(1))
    } else {
      x[, "mz"] <- vapply(mz_raw, mzFun, numeric(1))
    }
  }
  if (!is.null(min_dp) && min_dp > 1L) {
    x[, "intensity"] <- 0
    return(x)
  }
  gates <- vapply(int_raw, intensityFun, numeric(1))
  if (identical(intensity_method, "func")) {
    x[, "intensity"] <- gates
  } else {
    x[, "intensity"] <- ifelse(
      !is.finite(gates) | gates <= 0,
      0,
      pmax(0, int_raw)
    )
  }
  x
}

#' @noRd
.peaks_combine <- function(
  x,
  ppm = 20,
  tolerance = 0,
  intensityFun = base::mean,
  mzFun = base::mean,
  weighted = TRUE,
  spectrumMsLevel,
  msLevel = spectrumMsLevel,
  timeDomain = FALSE,
  intensity_exponent = 3,
  centroid_method = "weighted",
  intensity_method = "func",
  deconvolve = FALSE,
  valley_ratio = 0.2,
  valley_hws = 2L,
  baseline_subtract = FALSE,
  domain_scaling = "tof",
  mz_ref = 100,
  ...
) {
  if (!spectrumMsLevel %in% msLevel || !length(x)) {
    return(x)
  }
  mz_raw <- x[, "mz"]
  int_raw <- x[, "intensity"]
  if (!all(is.finite(mz_raw)) || !all(is.finite(int_raw))) {
    bad <- !is.finite(mz_raw) | !is.finite(int_raw)
    x <- x[!bad, , drop = FALSE]
    if (nrow(x) == 0L) {
      return(x)
    }
    mz_raw <- x[, "mz"]
    int_raw <- x[, "intensity"]
  }
  if (is.unsorted(mz_raw)) {
    ord <- order(mz_raw)
    x <- x[ord, , drop = FALSE]
    mz_raw <- x[, "mz"]
    int_raw <- x[, "intensity"]
  }
  grps <- .group_mz_domain(
    mz_raw = mz_raw,
    tolerance = tolerance,
    ppm = ppm,
    timeDomain = timeDomain,
    domain_scaling = domain_scaling,
    mz_ref = mz_ref
  )
  ## Every m/z value landed in its own singleton group: enforce min_datapoints
  ## and custom intensity/m/z rules consistently while keeping the zero-copy
  ## identity fast path when min_datapoints == 1L and intensity_method == "func".
  if (anyDuplicated(grps) == 0L) {
    return(.combine_singletons(
      x = x,
      mz_raw = mz_raw,
      int_raw = int_raw,
      intensityFun = intensityFun,
      mzFun = mzFun,
      weighted = weighted,
      intensity_exponent = intensity_exponent,
      centroid_method = centroid_method,
      intensity_method = intensity_method
    ))
  }
  n_g <- grps[[length(grps)]]
  grp_f <- grps
  attr(grp_f, "levels") <- as.character(seq_len(n_g))
  class(grp_f) <- "factor"
  grp_idx <- unname(split.default(seq_along(grps), grp_f))
  grp_lens <- lengths(grp_idx)
  min_split_len <- max(3L, as.integer(valley_hws) + 2L)
  big <- which(grp_lens >= min_split_len)
  did_split <- FALSE
  if (length(big) > 0L) {
    big_splits <- lapply(
      grp_idx[big],
      .split_peak_group,
      int_raw = int_raw,
      valley_ratio = valley_ratio,
      hws = valley_hws,
      baseline_subtract = baseline_subtract
    )
    if (any(lengths(big_splits) > 1L)) {
      did_split <- TRUE
      split_by_grp <- lapply(grp_idx, list)
      split_by_grp[big] <- big_splits
      peak_groups <- unlist(split_by_grp, recursive = FALSE, use.names = FALSE)
    }
  }
  if (!did_split) {
    peak_groups <- grp_idx
  }
  peak_names <- as.character(seq_along(peak_groups))

  is_split <- if (deconvolve && did_split) {
    rep(lengths(split_by_grp) > 1L, lengths(split_by_grp))
  } else {
    logical(length(peak_groups))
  }
  unsplit_idx <- !is_split
  mzs <- numeric(length(peak_groups))
  ints <- numeric(length(peak_groups))
  if (any(unsplit_idx)) {
    unsplit_groups <- peak_groups[unsplit_idx]
    if (
      weighted &&
        identical(centroid_method, "gaussian") &&
        intensity_method %in% c("gaussian_apex", "gaussian_area")
    ) {
      fits <- lapply(unsplit_groups, function(i) {
        .fit_gaussian_peak(
          mz = mz_raw[i],
          ints = int_raw[i],
          exponent = intensity_exponent,
          baseline_subtract = baseline_subtract,
          mzFun = mzFun,
          need_area = identical(intensity_method, "gaussian_area")
        )
      })
      mzs[unsplit_idx] <- vapply(fits, `[[`, numeric(1), "mz")
      field <- if (identical(intensity_method, "gaussian_area")) {
        "area"
      } else {
        "apex"
      }
      raw_vals <- vapply(fits, `[[`, numeric(1), field)
      gates <- .eval_intensity_gate(unsplit_groups, int_raw, intensityFun)
      ints[unsplit_idx] <- ifelse(!is.finite(gates) | gates <= 0, 0, raw_vals)
    } else {
      mzs[unsplit_idx] <- .peak_group_mzs(
        peak_groups = unsplit_groups,
        mz_raw = mz_raw,
        int_raw = int_raw,
        weighted = weighted,
        intensity_exponent = intensity_exponent,
        mzFun = mzFun,
        centroid_method = centroid_method,
        baseline_subtract = baseline_subtract
      )
      ints[unsplit_idx] <- .peak_group_intensities(
        peak_groups = unsplit_groups,
        int_raw = int_raw,
        intensityFun = intensityFun,
        mz_raw = mz_raw,
        intensity_method = intensity_method,
        intensity_exponent = intensity_exponent,
        baseline_subtract = baseline_subtract
      )
      if (
        did_split &&
          !deconvolve &&
          identical(intensity_method, "func") &&
          length(peak_groups) > 1L &&
          identical(
            attr(intensityFun, "centroidr_base_fun") %||% intensityFun,
            base::sum
          )
      ) {
        for (k in seq_len(length(peak_groups) - 1L)) {
          g_cur <- peak_groups[[k]]
          g_nxt <- peak_groups[[k + 1L]]
          shared <- g_cur[[length(g_cur)]]
          if (shared == g_nxt[[1L]]) {
            half_v <- 0.5 * int_raw[[shared]]
            if (ints[[k]] > 0) {
              ints[[k]] <- ints[[k]] - half_v
            }
            if (ints[[k + 1L]] > 0) {
              ints[[k + 1L]] <- ints[[k + 1L]] - half_v
            }
          }
        }
      }
    }
  }
  if (any(is_split)) {
    dec_res <- .combine_deconvolved_groups(
      split_groups = split_by_grp[lengths(split_by_grp) > 1L],
      peak_groups = peak_groups[is_split],
      mz_raw = mz_raw,
      int_raw = int_raw,
      weighted = weighted,
      intensity_exponent = intensity_exponent,
      mzFun = mzFun,
      intensityFun = intensityFun,
      centroid_method = centroid_method,
      intensity_method = intensity_method,
      baseline_subtract = baseline_subtract
    )
    mzs[is_split] <- dec_res$mz
    ints[is_split] <- dec_res$intensity
  }
  names(mzs) <- peak_names
  names(ints) <- peak_names

  if (ncol(x) > 2L) {
    meta <- x[, !colnames(x) %in% c("mz", "intensity"), drop = FALSE]
    meta_final <- do.call(rbind, .peak_group_metadata(peak_groups, meta))
    rownames(meta_final) <- peak_names
    cbind(mz = mzs, intensity = ints, meta_final)
  } else {
    cbind(mz = mzs, intensity = ints)
  }
}
