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

#' Materialize contiguous SoA `[start, end]` intervals as a list of index vectors
#' @noRd
.materialize_intervals <- function(start, end) {
  Map(seq.int, start, end)
}

#' Compute per-group maxima from flattened values in group order
#'
#' Uses radix ordering on `(grp_id, vals)` so the last entry of each group run
#' is its maximum. Complexity: \eqn{O(N)} on bounded integer `grp_id`.
#' @noRd
.group_max_flat <- function(vals, grp_id, lens) {
  o <- order(grp_id, vals, method = "radix")
  vals[o[cumsum(lens)]]
}

#' Compute power-weighted m/z centroids from flattened group arrays
#'
#' Evaluates \eqn{\sum w_i m_i / \sum w_i} per group via `rowsum()`, normalizing
#' each group by `grp_max` to prevent overflow/underflow. Falls back to `mzFun`
#' only for groups with zero or non-finite weight sums.
#' @noRd
.weighted_mzs_flat <- function(
  mz_raw,
  mz_sub,
  pos_sub,
  grp_id,
  lens,
  intensity_exponent,
  mzFun,
  grp_max = NULL,
  peak_groups = NULL,
  seg_start = NULL,
  seg_end = NULL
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
    if (!is.null(peak_groups)) {
      res[zero_w] <- vapply(
        peak_groups[zero_w],
        function(i) mzFun(mz_raw[i]),
        numeric(1)
      )
    } else {
      res[zero_w] <- vapply(
        zero_w,
        function(k) mzFun(mz_raw[seg_start[[k]]:seg_end[[k]]]),
        numeric(1)
      )
    }
  }
  unname(res)
}

#' Estimate m/z centroids for a list of peak-group index vectors
#' @noRd
.peak_group_mzs <- function(
  peak_groups,
  mz_raw,
  int_raw,
  weighted,
  intensity_exponent,
  mzFun,
  centroid_method = "weighted",
  baseline_subtract = FALSE,
  checked = FALSE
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
          need_area = FALSE,
          checked = checked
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
      if (checked || (all(is.finite(mz_sub)) && all(is.finite(int_sub)))) {
        grp_id <- rep.int(seq_along(peak_groups), lens)
        pos_sub <- .clamp_nonneg(int_sub)
        return(.weighted_mzs_flat(
          mz_raw = mz_raw,
          mz_sub = mz_sub,
          pos_sub = pos_sub,
          grp_id = grp_id,
          lens = lens,
          intensity_exponent = intensity_exponent,
          mzFun = mzFun,
          peak_groups = peak_groups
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
        mzFun = mzFun,
        checked = checked
      )
    },
    numeric(1)
  )
}

#' Vectorized intensity gate and aggregator for peak groups
#'
#' Fast-paths `base::max` and `base::sum` (with optional `min_datapoints`
#' gating via `tabulate()`), falling back to `vapply()` for custom closures.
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

#' Estimate intensities or areas for a list of peak groups
#' @noRd
.peak_group_intensities <- function(
  peak_groups,
  int_raw,
  intensityFun,
  mz_raw,
  intensity_method = "func",
  intensity_exponent = 3,
  baseline_subtract = FALSE,
  gates = NULL,
  checked = FALSE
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
          baseline_subtract = baseline_subtract,
          checked = checked
        ))
      }
      fit <- .fit_gaussian_peak(
        mz = mz_raw[i],
        ints = int_raw[i],
        exponent = intensity_exponent,
        baseline_subtract = baseline_subtract,
        need_area = identical(intensity_method, "gaussian_area"),
        checked = checked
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

#' Aggregate per-peak metadata columns across peak groups in \eqn{O(N)}
#'
#' Retains a column's value when every point in a group shares the same value
#' (including all-`NA`), otherwise emits a typed `NA` preserving class and
#' factor levels. Uses vectorized comparison against the first element per
#' group and `tabulate()` instead of per-group `unique()` loops.
#' @noRd
.peak_group_metadata <- function(peak_groups, meta) {
  n_peaks <- length(peak_groups)
  cols <- as.list(as.data.frame(meta, stringsAsFactors = FALSE))
  if (n_peaks == 0L) {
    return(list2DF(lapply(cols, function(col) col[integer(0L)])))
  }
  lens <- lengths(peak_groups)
  idx_all <- unlist(peak_groups, use.names = FALSE)
  grp_id <- rep.int(seq_len(n_peaks), lens)
  valid_grp <- lens > 0L
  first_pos <- cumsum(c(1L, lens[-n_peaks]))
  meta_cols <- lapply(cols, function(col) {
    out <- col[rep.int(NA_integer_, n_peaks)]
    if (!any(valid_grp)) {
      return(out)
    }
    col_sub <- col[idx_all]
    first_full <- col[rep.int(NA_integer_, n_peaks)]
    first_full[valid_grp] <- col_sub[first_pos[valid_grp]]
    fv <- first_full[grp_id]
    same <- (col_sub == fv) | (is.na(col_sub) & is.na(fv))
    same[is.na(same)] <- FALSE
    n_same <- tabulate(grp_id[same], nbins = n_peaks)
    const_grp <- valid_grp & (n_same == lens)
    out[const_grp] <- first_full[const_grp]
    out
  })
  list2DF(meta_cols)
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
  baseline_subtract,
  checked = FALSE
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
      need_trapezoid = identical(intensity_method, "trapezoid"),
      checked = checked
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
          mzFun = mzFun,
          checked = checked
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

#' Estimate default weighted-m/z / max-intensity peaks directly from SoA ranges
#'
#' Avoids allocating index-vector lists and avoids copying `mz_raw`/`int_raw`
#' when groups are contiguous and unsplit. Complexity: \eqn{O(N)}.
#' @noRd
.combine_unsplit_soa_default <- function(
  seg_start,
  seg_end,
  grps,
  did_split,
  mz_raw,
  int_raw,
  intensity_exponent,
  mzFun,
  dp_gate
) {
  n_grp <- length(seg_start)
  lens <- seg_end - seg_start + 1L
  if (!did_split) {
    mz_sub <- mz_raw
    int_sub <- int_raw
    grp_id <- grps
  } else {
    idx_all <- sequence(lens, from = seg_start)
    mz_sub <- mz_raw[idx_all]
    int_sub <- int_raw[idx_all]
    grp_id <- rep.int(seq_len(n_grp), lens)
  }
  pos_sub <- .clamp_nonneg(int_sub)
  grp_max_pos <- .group_max_flat(pos_sub, grp_id, lens)
  mzs <- .weighted_mzs_flat(
    mz_raw = mz_raw,
    mz_sub = mz_sub,
    pos_sub = pos_sub,
    grp_id = grp_id,
    lens = lens,
    intensity_exponent = intensity_exponent,
    mzFun = mzFun,
    grp_max = grp_max_pos,
    seg_start = seg_start,
    seg_end = seg_end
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
  gates = NULL,
  checked = FALSE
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
        need_area = need_area,
        checked = checked
      )
      mzs[[k]] <- fit$mz
      ints[[k]] <- fit[[field]]
    }
    return(list(mz = mzs, intensity = ints))
  }
  mzs <- .peak_group_mzs(
    peak_groups = unsplit_groups,
    mz_raw = mz_raw,
    int_raw = int_raw,
    weighted = weighted,
    intensity_exponent = intensity_exponent,
    mzFun = mzFun,
    centroid_method = centroid_method,
    baseline_subtract = baseline_subtract,
    checked = checked
  )
  ints <- .peak_group_intensities(
    peak_groups = unsplit_groups,
    int_raw = int_raw,
    intensityFun = intensityFun,
    mz_raw = mz_raw,
    intensity_method = intensity_method,
    intensity_exponent = intensity_exponent,
    baseline_subtract = baseline_subtract,
    gates = gates,
    checked = checked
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
  intensity_method,
  checked = FALSE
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
      gates = gates_sub,
      checked = checked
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

#' Split sorted m/z groups into flat SoA `(start, end, parent_grp)` intervals
#'
#' Computes contiguous group boundaries directly via `which(diff)` instead of
#' `split.default()` factor/character allocations. Complexity: \eqn{O(N)}
#' plus splitting cost on groups of length `>= valley_hws + 2`.
#' @noRd
.split_spectrum_groups <- function(
  grps,
  int_raw,
  valley_ratio,
  valley_hws,
  baseline_subtract
) {
  n_pt <- length(grps)
  n_g <- grps[[n_pt]]
  if (n_g == 1L) {
    g_start <- 1L
    g_end <- n_pt
  } else {
    chg <- which(grps[-1L] != grps[-n_pt])
    g_start <- c(1L, chg + 1L)
    g_end <- c(chg, n_pt)
  }
  lens <- g_end - g_start + 1L
  min_split_len <- valley_hws + 2
  big <- which(lens >= min_split_len)
  if (length(big) > 0L) {
    big_rngs <- lapply(
      big,
      function(g) {
        .split_peak_group_range(
          grp_start = g_start[[g]],
          grp_end = g_end[[g]],
          int_raw = int_raw,
          valley_ratio = valley_ratio,
          hws = valley_hws,
          baseline_subtract = baseline_subtract
        )
      }
    )
    big_counts <- vapply(big_rngs, function(r) length(r$start), integer(1))
    if (any(big_counts > 1L)) {
      parent_count <- rep.int(1L, n_g)
      parent_count[big] <- big_counts
      starts_list <- as.list(g_start)
      ends_list <- as.list(g_end)
      for (m in seq_along(big)) {
        g <- big[[m]]
        starts_list[[g]] <- big_rngs[[m]]$start
        ends_list[[g]] <- big_rngs[[m]]$end
      }
      seg_start <- unlist(starts_list, use.names = FALSE)
      seg_end <- unlist(ends_list, use.names = FALSE)
      parent_grp <- rep.int(seq_len(n_g), parent_count)
      return(list(
        start = seg_start,
        end = seg_end,
        parent_grp = parent_grp,
        parent_count = parent_count,
        did_split = TRUE
      ))
    }
  }
  list(
    start = g_start,
    end = g_end,
    parent_grp = seq_len(n_g),
    parent_count = rep.int(1L, n_g),
    did_split = FALSE
  )
}

#' Conserve discrete sums across shared valley vertices on SoA intervals
#' @noRd
.adjust_shared_valley_sums_soa <- function(
  seg_start,
  seg_end,
  parent_grp,
  ints,
  int_raw,
  intensityFun
) {
  n <- length(seg_start)
  if (
    n <= 1L ||
      !identical(.unwrap_intensity_fun(intensityFun)$base_fun, base::sum)
  ) {
    return(ints)
  }
  shared_k <- which(
    parent_grp[-n] == parent_grp[-1L] & seg_end[-n] == seg_start[-1L]
  )
  for (k in shared_k) {
    half_v <- 0.5 * int_raw[[seg_end[[k]]]]
    if (ints[[k]] > 0) {
      ints[[k]] <- ints[[k]] - half_v
    }
    if (ints[[k + 1L]] > 0) {
      ints[[k + 1L]] <- ints[[k + 1L]] - half_v
    }
  }
  ints
}

#' Conserve trapezoidal areas across tied-minimum spans on SoA intervals
#'
#' Short-circuits in \eqn{O(1)} after scanning adjacent pairs when no gap
#' satisfies `v_left < v_right`.
#' @noRd
.adjust_tied_valley_areas_soa <- function(
  seg_start,
  seg_end,
  parent_grp,
  ints,
  mz_raw,
  int_raw,
  baseline_subtract
) {
  n <- length(seg_start)
  if (n <= 1L) {
    return(ints)
  }
  gaps <- which(
    parent_grp[-n] == parent_grp[-1L] & seg_end[-n] < seg_start[-1L]
  )
  if (length(gaps) == 0L) {
    return(ints)
  }
  gap_parents <- unique(parent_grp[gaps])
  for (p in gap_parents) {
    g_idx <- gaps[parent_grp[gaps] == p]
    ## Find full parent span for consistent baseline subtraction.
    p_segs <- which(parent_grp == p)
    p_first <- seg_start[[p_segs[[1L]]]]
    p_last <- seg_end[[p_segs[[length(p_segs)]]]]
    int_grp <- .clamp_nonneg(
      .subtract_baseline(int_raw[p_first:p_last], baseline_subtract)$ints
    )
    for (k in g_idx) {
      v_left <- seg_end[[k]]
      v_right <- seg_start[[k + 1L]]
      half <- 0.25 *
        (int_grp[[v_left - p_first + 1L]] +
          int_grp[[v_right - p_first + 1L]]) *
        (mz_raw[[v_right]] - mz_raw[[v_left]])
      if (ints[[k]] > 0) {
        ints[[k]] <- ints[[k]] + half
      }
      if (ints[[k + 1L]] > 0) {
        ints[[k + 1L]] <- ints[[k + 1L]] + half
      }
    }
  }
  ints
}

#' Conserve trapezoidal areas across valleys with two tied minima
#'
#' List-based helper retained for `.deconvolved_areas()` when no sub-peak has
#' a fitted Gaussian tail. Short-circuits when no pair has `v_left < v_right`.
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
    n_s <- length(segs)
    v_lefts <- vapply(segs[-n_s], max, integer(1))
    v_rights <- vapply(segs[-1L], min, integer(1))
    gap_j <- which(v_lefts < v_rights)
    if (length(gap_j) == 0L) {
      next
    }
    first_pt <- segs[[1L]][[1L]]
    span <- first_pt:max(segs[[n_s]])
    int_grp <- .clamp_nonneg(
      .subtract_baseline(int_raw[span], baseline_subtract)$ints
    )
    for (j in gap_j) {
      v_left <- v_lefts[[j]]
      v_right <- v_rights[[j]]
      half <- 0.25 *
        (int_grp[[v_left - first_pt + 1L]] +
          int_grp[[v_right - first_pt + 1L]]) *
        (mz_raw[[v_right]] - mz_raw[[v_left]])
      k <- last[[g]] - n_s + j + 0:1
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
  if (intensity_method %in% c("gaussian_area", "trapezoid")) {
    x[, "intensity"] <- 0
    return(x)
  }
  std_mz_fun <- .is_std_mz_fun(mzFun)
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

#' Combine profile-mode spectrum points into centroided peaks
#'
#' Validates finiteness and sorts m/z once, groups points via
#' `.group_mz_domain(..., checked = TRUE)`, splits valleys using flat SoA
#' intervals, dispatches estimator kernels, enforces sum/area conservation
#' across split boundaries, and sorts output peaks by m/z. Setting
#' `name_peaks = FALSE` skips row/vector name allocations on the internal
#' `Spectra::addProcessing()` pipeline while preserving direct unit-test
#' defaults (`name_peaks = TRUE`).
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
  name_peaks = TRUE,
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
  domain_scaling <- match.arg(
    domain_scaling,
    c("tof", "orbitrap", "fticr", "linear", "legacy")
  )
  grps <- .group_mz_domain(
    mz_raw = mz_raw,
    tolerance = tolerance,
    ppm = ppm,
    timeDomain = timeDomain,
    domain_scaling = domain_scaling,
    mz_ref = mz_ref,
    checked = TRUE
  )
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
  seg_start <- split_state$start
  seg_end <- split_state$end
  parent_grp <- split_state$parent_grp
  parent_count <- split_state$parent_count
  did_split <- split_state$did_split
  n_peaks <- length(seg_start)

  info <- .unwrap_intensity_fun(intensityFun)
  dp_gate <- if (info$has_wrapper) info$min_dp else 0L
  use_split_special <- did_split && (deconvolve || baseline_subtract)
  if (
    !use_split_special &&
      !baseline_subtract &&
      weighted &&
      identical(centroid_method, "weighted") &&
      identical(intensity_method, "func") &&
      identical(info$base_fun, base::max)
  ) {
    est <- .combine_unsplit_soa_default(
      seg_start = seg_start,
      seg_end = seg_end,
      grps = grps,
      did_split = did_split,
      mz_raw = mz_raw,
      int_raw = int_raw,
      intensity_exponent = intensity_exponent,
      mzFun = mzFun,
      dp_gate = dp_gate
    )
    mzs <- est$mz
    ints <- est$intensity
    peak_groups <- if (ncol(x) > 2L) {
      .materialize_intervals(seg_start, seg_end)
    } else {
      NULL
    }
  } else {
    peak_groups <- .materialize_intervals(seg_start, seg_end)
    is_split <- if (use_split_special) {
      rep.int(parent_count > 1L, parent_count)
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
        baseline_subtract = baseline_subtract,
        checked = TRUE
      )
      mzs[unsplit_idx] <- unsplit_res$mz
      ints[unsplit_idx] <- unsplit_res$intensity
    }
    if (any(is_split)) {
      multi_parents <- which(parent_count > 1L)
      split_pg <- peak_groups[is_split]
      split_parent <- parent_grp[is_split]
      split_groups <- lapply(multi_parents, function(p) {
        split_pg[split_parent == p]
      })
      split_res <- if (deconvolve) {
        .combine_deconvolved_groups(
          split_groups = split_groups,
          peak_groups = split_pg,
          mz_raw = mz_raw,
          int_raw = int_raw,
          weighted = weighted,
          intensity_exponent = intensity_exponent,
          mzFun = mzFun,
          intensityFun = intensityFun,
          centroid_method = centroid_method,
          intensity_method = intensity_method,
          baseline_subtract = baseline_subtract,
          checked = TRUE
        )
      } else {
        .combine_split_undec_baseline(
          split_groups = split_groups,
          mz_raw = mz_raw,
          int_raw = int_raw,
          weighted = weighted,
          intensity_exponent = intensity_exponent,
          mzFun = mzFun,
          intensityFun = intensityFun,
          centroid_method = centroid_method,
          intensity_method = intensity_method,
          checked = TRUE
        )
      }
      mzs[is_split] <- split_res$mz
      ints[is_split] <- split_res$intensity
    }
  }
  if (did_split && !deconvolve && identical(intensity_method, "func")) {
    ints <- .adjust_shared_valley_sums_soa(
      seg_start,
      seg_end,
      parent_grp,
      ints,
      int_raw,
      intensityFun
    )
  }
  if (did_split && !deconvolve && identical(intensity_method, "trapezoid")) {
    ints <- .adjust_tied_valley_areas_soa(
      seg_start,
      seg_end,
      parent_grp,
      ints,
      mz_raw,
      int_raw,
      baseline_subtract
    )
  }
  ## Fits after tail subtraction can reorder neighboring sub-peaks.
  ord <- order(mzs)
  mzs <- mzs[ord]
  ints <- ints[ord]
  if (name_peaks) {
    peak_names <- as.character(seq_len(n_peaks))
    names(mzs) <- peak_names
    names(ints) <- peak_names
  }

  if (ncol(x) > 2L) {
    peak_groups <- peak_groups[ord]
    meta <- x[, !colnames(x) %in% c("mz", "intensity"), drop = FALSE]
    meta_final <- .peak_group_metadata(peak_groups, meta)
    if (name_peaks) {
      rownames(meta_final) <- peak_names
    }
    cbind(mz = mzs, intensity = ints, meta_final)
  } else {
    cbind(mz = mzs, intensity = ints)
  }
}
