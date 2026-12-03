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
          mzFun = mzFun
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
        w_sub <- .intensity_weights(int_sub, intensity_exponent)
        sums <- rowsum(cbind(w_sub, mz_sub * w_sub), grp_id, reorder = FALSE)
        w_sum <- sums[, 1L]
        res <- sums[, 2L] / w_sum
        zero_w <- which(!is.finite(w_sum) | w_sum == 0)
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
  if (identical(intensity_method, "func")) {
    return(vapply(
      peak_groups,
      function(i) intensityFun(int_raw[i]),
      numeric(1)
    ))
  }
  vapply(
    peak_groups,
    function(i) {
      gate <- intensityFun(int_raw[i])
      if (!is.finite(gate) || gate <= 0) {
        return(0)
      }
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
        baseline_subtract = baseline_subtract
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
      mzFun = mzFun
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
          baseline_subtract = baseline_subtract,
          mzFun = mzFun
        )
      }
    },
    numeric(1)
  )
  ints <- vapply(
    seq_len(n),
    function(j) {
      idx <- peak_groups[[j]]
      gate <- intensityFun(int_raw[idx])
      if (!is.finite(gate) || gate <= 0) {
        return(0)
      }
      ints_j <- dec_fits[[j]]$ints_corr
      if (identical(intensity_method, "gaussian_area")) {
        dec_fits[[j]]$area
      } else if (identical(intensity_method, "gaussian_apex")) {
        dec_fits[[j]]$apex
      } else if (identical(intensity_method, "trapezoid")) {
        .trapezoid_area(mz_raw[idx], ints_j, baseline_subtract)
      } else {
        intensityFun(ints_j)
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
  mz_id_ok <- std_mz_fun ||
    (weighted &&
      !identical(centroid_method, "func") &&
      (intensity_exponent == 0 || all(int_raw > 0)))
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
    x[, "mz"] <- vapply(mz_raw, mzFun, numeric(1))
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
  domain_scaling = "legacy",
  mz_ref = 100,
  ...
) {
  if (!spectrumMsLevel %in% msLevel || !length(x)) {
    return(x)
  }
  mz_raw <- x[, "mz"]
  int_raw <- x[, "intensity"]
  bad <- !is.finite(mz_raw) | !is.finite(int_raw)
  if (any(bad)) {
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
  grp_idx <- split(seq_along(grps), grps)
  split_by_grp <- lapply(grp_idx, list)
  big <- which(lengths(grp_idx) >= 3L)
  if (length(big) > 0L) {
    split_by_grp[big] <- lapply(
      grp_idx[big],
      .split_peak_group,
      int_raw = int_raw,
      valley_ratio = valley_ratio,
      hws = valley_hws,
      baseline_subtract = baseline_subtract
    )
  }
  peak_groups <- unlist(split_by_grp, recursive = FALSE, use.names = FALSE)
  peak_names <- as.character(seq_along(peak_groups))

  is_split <- if (deconvolve) {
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
          mzFun = mzFun
        )
      })
      mzs[unsplit_idx] <- vapply(fits, `[[`, numeric(1), "mz")
      field <- if (identical(intensity_method, "gaussian_area")) {
        "area"
      } else {
        "apex"
      }
      raw_vals <- vapply(fits, `[[`, numeric(1), field)
      gates <- vapply(
        unsplit_groups,
        function(i) intensityFun(int_raw[i]),
        numeric(1)
      )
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
    cols <- as.list(as.data.frame(meta, stringsAsFactors = FALSE))
    meta_final <- list2DF(lapply(cols, function(col) {
      vals <- lapply(peak_groups, function(i) {
        u <- unique(col[i])
        if (length(u) == 1L) u else NA
      })
      do.call(c, vals)
    }))
    rownames(meta_final) <- peak_names
    cbind(mz = mzs, intensity = ints, meta_final)
  } else {
    cbind(mz = mzs, intensity = ints)
  }
}
