#' Unwrap a min_datapoints-gated intensity function into its base function
#' @noRd
.unwrap_intensity_fun <- function(intensityFun) {
  base_fun <- attr(intensityFun, "centroidr_base_fun")
  list(
    base_fun = base_fun %||% intensityFun,
    has_wrapper = !is.null(base_fun),
    min_dp = attr(intensityFun, "centroidr_min_datapoints")
  )
}

#' Compute per-group maxima from flattened values in group order
#' @noRd
.group_max_flat <- function(vals, grp_id, lens) {
  o <- order(grp_id, vals, method = "radix")
  vals[o[cumsum(lens)]]
}

#' Compute power-weighted m/z centroids from flattened group arrays
#' @noRd
.weighted_mzs_flat <- function(
  peak_groups,
  mz_raw,
  mz_sub,
  pos_sub,
  grp_id,
  lens,
  intensity_exponent,
  mzFun,
  grp_max = NULL
) {
  if (intensity_exponent == 0) {
    w_sub <- rep.int(1, length(pos_sub))
  } else {
    if (is.null(grp_max)) {
      grp_max <- .group_max_flat(pos_sub, grp_id, lens)
    }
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
  unname(res)
}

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
        return(.weighted_mzs_flat(
          peak_groups = peak_groups,
          mz_raw = mz_raw,
          mz_sub = mz_sub,
          pos_sub = pos_sub,
          grp_id = grp_id,
          lens = lens,
          intensity_exponent = intensity_exponent,
          mzFun = mzFun
        ))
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
  info <- .unwrap_intensity_fun(intensityFun)
  agg_fun <- info$base_fun
  dp_gate <- if (info$has_wrapper) info$min_dp else 0L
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
      out[keep] <- .group_max_flat(vals, grp_id, lens)[keep]
      return(out)
    }
    if (is_sum) {
      return(as.numeric(rowsum(vals, grp_id, reorder = FALSE)[, 1L]))
    }
    return(.group_max_flat(vals, grp_id, lens))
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
  baseline_subtract = FALSE,
  gates = NULL
) {
  if (is.null(gates)) {
    gates <- .eval_intensity_gate(peak_groups, int_raw, intensityFun)
  }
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
      need_area = identical(intensity_method, "gaussian_area"),
      need_trapezoid = identical(intensity_method, "trapezoid")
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
  base_int_fun <- .unwrap_intensity_fun(intensityFun)$base_fun
  ints <- vapply(
    seq_len(n),
    function(j) {
      gate <- gates[[j]]
      if (!is.finite(gate) || gate <= 0) {
        return(0)
      }
      fit_j <- dec_fits[[j]]
      ints_j <- fit_j$ints_corr
      if (identical(intensity_method, "gaussian_area")) {
        fit_j$area
      } else if (identical(intensity_method, "gaussian_apex")) {
        fit_j$apex
      } else if (identical(intensity_method, "trapezoid")) {
        fit_j$trapezoid
      } else {
        base_int_fun(ints_j + fit_j$grp_base)
      }
    },
    numeric(1)
  )
  list(mz = mzs, intensity = ints)
}

#' Estimate unsplit peak groups, sharing flattened group-max on the default path
#' @noRd
.combine_unsplit_groups <- function(
  unsplit_groups,
  mz_raw,
  int_raw,
  weighted,
  intensity_exponent,
  mzFun,
  intensityFun,
  centroid_method,
  intensity_method,
  baseline_subtract,
  gates = NULL
) {
  n_grp <- length(unsplit_groups)
  if (
    weighted &&
      identical(centroid_method, "gaussian") &&
      intensity_method %in% c("gaussian_apex", "gaussian_area")
  ) {
    if (is.null(gates)) {
      gates <- .eval_intensity_gate(unsplit_groups, int_raw, intensityFun)
    }
    need_area <- identical(intensity_method, "gaussian_area")
    field <- if (need_area) "area" else "apex"
    mzs <- numeric(n_grp)
    ints <- numeric(n_grp)
    for (k in seq_len(n_grp)) {
      i <- unsplit_groups[[k]]
      gate <- gates[[k]]
      if (!is.finite(gate) || gate <= 0) {
        mzs[[k]] <- mzFun(mz_raw[i])
        ints[[k]] <- 0
        next
      }
      fit <- .fit_gaussian_peak(
        mz = mz_raw[i],
        ints = int_raw[i],
        exponent = intensity_exponent,
        baseline_subtract = baseline_subtract,
        mzFun = mzFun,
        need_area = need_area
      )
      mzs[[k]] <- fit$mz
      ints[[k]] <- fit[[field]]
    }
    return(list(mz = mzs, intensity = ints))
  }
  info <- .unwrap_intensity_fun(intensityFun)
  dp_gate <- if (info$has_wrapper) info$min_dp else 0L
  if (
    is.null(gates) &&
      !baseline_subtract &&
      weighted &&
      identical(centroid_method, "weighted") &&
      identical(intensity_method, "func") &&
      identical(info$base_fun, base::max) &&
      n_grp > 0L
  ) {
    lens <- lengths(unsplit_groups)
    if (all(lens > 0L)) {
      idx_all <- unlist(unsplit_groups, use.names = FALSE)
      mz_sub <- mz_raw[idx_all]
      int_sub <- int_raw[idx_all]
      if (all(is.finite(mz_sub)) && all(is.finite(int_sub))) {
        grp_id <- rep.int(seq_len(n_grp), lens)
        pos_sub <- .clamp_nonneg(int_sub)
        grp_max_pos <- .group_max_flat(pos_sub, grp_id, lens)
        mzs <- .weighted_mzs_flat(
          peak_groups = unsplit_groups,
          mz_raw = mz_raw,
          mz_sub = mz_sub,
          pos_sub = pos_sub,
          grp_id = grp_id,
          lens = lens,
          intensity_exponent = intensity_exponent,
          mzFun = mzFun,
          grp_max = grp_max_pos
        )
        raw_max <- if (all(int_sub >= 0)) {
          grp_max_pos
        } else {
          .group_max_flat(int_sub, grp_id, lens)
        }
        if (dp_gate > 0L) {
          pos_counts <- tabulate(
            grp_id[!is.na(int_sub) & int_sub > 0],
            nbins = n_grp
          )
          ints <- numeric(n_grp)
          keep <- pos_counts >= dp_gate
          ints[keep] <- raw_max[keep]
        } else {
          ints <- raw_max
        }
        return(list(mz = mzs, intensity = ints))
      }
    }
  }
  mzs <- .peak_group_mzs(
    peak_groups = unsplit_groups,
    mz_raw = mz_raw,
    int_raw = int_raw,
    weighted = weighted,
    intensity_exponent = intensity_exponent,
    mzFun = mzFun,
    centroid_method = centroid_method,
    baseline_subtract = baseline_subtract
  )
  ints <- .peak_group_intensities(
    peak_groups = unsplit_groups,
    int_raw = int_raw,
    intensityFun = intensityFun,
    mz_raw = mz_raw,
    intensity_method = intensity_method,
    intensity_exponent = intensity_exponent,
    baseline_subtract = baseline_subtract,
    gates = gates
  )
  list(mz = mzs, intensity = ints)
}

#' Estimate un-deconvolved split multiplets with one outer baseline subtraction
#' @noRd
.combine_split_undec_baseline <- function(
  split_groups,
  mz_raw,
  int_raw,
  weighted,
  intensity_exponent,
  mzFun,
  intensityFun,
  centroid_method,
  intensity_method
) {
  res_list <- lapply(split_groups, function(segs) {
    all_grp <- unlist(segs, use.names = FALSE)
    grp_min <- min(all_grp)
    grp_max <- max(all_grp)
    grp_span <- grp_min:grp_max
    mz_grp <- mz_raw[grp_span]
    bs <- .subtract_baseline(int_raw[grp_span], baseline_subtract = TRUE)
    int_grp <- bs$ints
    grp_base <- bs$base_applied
    segs_local <- lapply(segs, function(idx) idx - grp_min + 1L)
    gates_sub <- .eval_intensity_gate(segs, int_raw, intensityFun)
    sub_res <- .combine_unsplit_groups(
      unsplit_groups = segs_local,
      mz_raw = mz_grp,
      int_raw = int_grp,
      weighted = weighted,
      intensity_exponent = intensity_exponent,
      mzFun = mzFun,
      intensityFun = intensityFun,
      centroid_method = centroid_method,
      intensity_method = intensity_method,
      baseline_subtract = FALSE,
      gates = gates_sub
    )
    if (identical(intensity_method, "gaussian_apex") && grp_base > 0) {
      keep <- is.finite(gates_sub) & gates_sub > 0
      sub_res$intensity[keep] <- sub_res$intensity[keep] + grp_base
    }
    sub_res
  })
  list(
    mz = unlist(lapply(res_list, `[[`, "mz"), use.names = FALSE),
    intensity = unlist(lapply(res_list, `[[`, "intensity"), use.names = FALSE)
  )
}

#' Split grouped profile indices at valleys meeting prominence criteria
#' @noRd
.split_spectrum_groups <- function(
  grps,
  int_raw,
  valley_ratio,
  valley_hws,
  baseline_subtract
) {
  n_g <- grps[[length(grps)]]
  grp_f <- grps
  attr(grp_f, "levels") <- as.character(seq_len(n_g))
  class(grp_f) <- "factor"
  grp_idx <- unname(split.default(seq_along(grps), grp_f))
  min_split_len <- max(3L, as.integer(valley_hws) + 2L)
  big <- which(lengths(grp_idx) >= min_split_len)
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
      split_by_grp <- lapply(grp_idx, list)
      split_by_grp[big] <- big_splits
      peak_groups <- unlist(split_by_grp, recursive = FALSE, use.names = FALSE)
      return(list(
        peak_groups = peak_groups,
        split_by_grp = split_by_grp,
        did_split = TRUE
      ))
    }
  }
  list(peak_groups = grp_idx, split_by_grp = NULL, did_split = FALSE)
}

#' Conserve discrete sums across shared valley indices on hard splits
#' @noRd
.adjust_shared_valley_sums <- function(
  peak_groups,
  ints,
  int_raw,
  intensityFun
) {
  if (
    length(peak_groups) <= 1L ||
      !identical(.unwrap_intensity_fun(intensityFun)$base_fun, base::sum)
  ) {
    return(ints)
  }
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
  ints
}

#' Conserve trapezoidal areas across valleys with two tied minima
#'
#' Such a valley is cut between its minima, so the strip between them belongs to
#' neither segment. Each side gets half of it.
#' @noRd
.adjust_tied_valley_areas <- function(
  split_by_grp,
  ints,
  mz_raw,
  int_raw,
  baseline_subtract
) {
  last <- cumsum(lengths(split_by_grp))
  for (g in which(lengths(split_by_grp) > 1L)) {
    segs <- split_by_grp[[g]]
    first_pt <- segs[[1L]][[1L]]
    span <- first_pt:max(segs[[length(segs)]])
    int_grp <- .subtract_baseline(int_raw[span], baseline_subtract)$ints
    for (j in seq_len(length(segs) - 1L)) {
      v_left <- max(segs[[j]])
      v_right <- min(segs[[j + 1L]])
      half <- 0.5 *
        int_grp[[v_left - first_pt + 1L]] *
        (mz_raw[[v_right]] - mz_raw[[v_left]])
      k <- last[[g]] - length(segs) + j + 0:1
      k <- k[ints[k] > 0]
      ints[k] <- ints[k] + half
    }
  }
  ints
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
  ## A single point spans no m/z width, so it has no area.
  if (intensity_method %in% c("gaussian_area", "trapezoid")) {
    x[, "intensity"] <- 0
    return(x)
  }
  std_mz_fun <- identical(mzFun, base::mean) ||
    identical(mzFun, stats::median) ||
    identical(mzFun, base::max) ||
    identical(mzFun, base::min)
  weighted_mode <- weighted && !identical(centroid_method, "func")
  mz_id_ok <- std_mz_fun ||
    (weighted_mode && (intensity_exponent == 0 || all(int_raw > 0)))
  info <- .unwrap_intensity_fun(intensityFun)
  min_dp <- info$min_dp
  std_int <- function(f) {
    identical(f, base::max) ||
      identical(f, base::sum) ||
      identical(f, base::mean)
  }
  is_func <- identical(intensity_method, "func")
  if (mz_id_ok) {
    if (is.null(min_dp) && std_int(intensityFun)) {
      if (is_func || all(int_raw > 0)) {
        return(x)
      }
      x[int_raw <= 0, "intensity"] <- 0
      return(x)
    }
    if (!is.null(min_dp) && min_dp == 1L && std_int(info$base_fun)) {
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
  if (is_func) {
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
  ## identity fast path when min_datapoints == 1L and std_int applies.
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
  split_state <- .split_spectrum_groups(
    grps = grps,
    int_raw = int_raw,
    valley_ratio = valley_ratio,
    valley_hws = valley_hws,
    baseline_subtract = baseline_subtract
  )
  peak_groups <- split_state$peak_groups
  split_by_grp <- split_state$split_by_grp
  did_split <- split_state$did_split
  n_peaks <- length(peak_groups)
  peak_names <- as.character(seq_len(n_peaks))

  is_split <- if (did_split && (deconvolve || baseline_subtract)) {
    rep(lengths(split_by_grp) > 1L, lengths(split_by_grp))
  } else {
    logical(n_peaks)
  }
  unsplit_idx <- !is_split
  mzs <- numeric(n_peaks)
  ints <- numeric(n_peaks)
  if (any(unsplit_idx)) {
    unsplit_res <- .combine_unsplit_groups(
      unsplit_groups = peak_groups[unsplit_idx],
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
    mzs[unsplit_idx] <- unsplit_res$mz
    ints[unsplit_idx] <- unsplit_res$intensity
  }
  if (any(is_split)) {
    multi_groups <- split_by_grp[lengths(split_by_grp) > 1L]
    split_res <- if (deconvolve) {
      .combine_deconvolved_groups(
        split_groups = multi_groups,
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
    } else {
      .combine_split_undec_baseline(
        split_groups = multi_groups,
        mz_raw = mz_raw,
        int_raw = int_raw,
        weighted = weighted,
        intensity_exponent = intensity_exponent,
        mzFun = mzFun,
        intensityFun = intensityFun,
        centroid_method = centroid_method,
        intensity_method = intensity_method
      )
    }
    mzs[is_split] <- split_res$mz
    ints[is_split] <- split_res$intensity
  }
  if (did_split && !deconvolve && identical(intensity_method, "func")) {
    ints <- .adjust_shared_valley_sums(peak_groups, ints, int_raw, intensityFun)
  }
  if (did_split && !deconvolve && identical(intensity_method, "trapezoid")) {
    ints <- .adjust_tied_valley_areas(
      split_by_grp,
      ints,
      mz_raw,
      int_raw,
      baseline_subtract
    )
  }
  ## Fits after tail subtraction can place neighboring sub-peaks in swapped
  ## order, while the peaks of a spectrum must be sorted by m/z.
  ord <- order(mzs)
  mzs <- mzs[ord]
  ints <- ints[ord]
  peak_groups <- peak_groups[ord]
  names(mzs) <- peak_names
  names(ints) <- peak_names

  if (ncol(x) > 2L) {
    meta <- x[, !colnames(x) %in% c("mz", "intensity"), drop = FALSE]
    cols <- as.list(as.data.frame(meta, stringsAsFactors = FALSE))
    meta_cols <- lapply(cols, function(col) {
      out <- col[rep.int(NA_integer_, n_peaks)]
      for (k in seq_len(n_peaks)) {
        u <- unique(col[peak_groups[[k]]])
        if (length(u) == 1L) {
          out[k] <- u
        }
      }
      out
    })
    meta_final <- list2DF(meta_cols)
    rownames(meta_final) <- peak_names
    cbind(mz = mzs, intensity = ints, meta_final)
  } else {
    cbind(mz = mzs, intensity = ints)
  }
}
