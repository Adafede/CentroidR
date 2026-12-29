#' @noRd
.is_local_maximum <- function(ints, hws) {
  ## localMaxima() flags only the first point of a plateau; flagging the last
  ## one too keeps the maxima of a mirrored group mirrored.
  backward <- rev(seq_along(ints))
  MsCoreUtils::localMaxima(ints, hws = hws) |
    MsCoreUtils::localMaxima(ints[backward], hws = hws)[backward]
}

#' @noRd
.interval_maxima <- function(ints, a, b, hws, full_max) {
  n <- length(ints)
  if (a == 1L && b == n) {
    return(list(maxima = full_max, full_lo = 1L, full_hi = length(full_max)))
  }
  len <- b - a + 1L
  if (len <= 2L * hws) {
    return(list(
      maxima = a - 1L + which(.is_local_maximum(ints[a:b], hws)),
      full_lo = NA_integer_,
      full_hi = NA_integer_
    ))
  }
  mid_lo <- a + hws
  mid_hi <- b - hws
  i_lo <- findInterval(mid_lo - 1L, full_max) + 1L
  i_hi <- findInterval(mid_hi, full_max)
  mid_max <- if (i_hi >= i_lo) full_max[i_lo:i_hi] else integer(0L)
  lb <- min(b, a + 2L * hws - 1L)
  l_loc <- which(.is_local_maximum(ints[a:lb], hws))
  left_max <- a - 1L + l_loc[l_loc <= hws]
  ra <- max(a, b - 2L * hws + 1L)
  r_loc <- which(.is_local_maximum(ints[ra:b], hws))
  right_max <- ra - 1L + r_loc[r_loc > b - ra + 1L - hws]
  if (length(left_max) == 0L && length(right_max) == 0L && i_hi >= i_lo) {
    return(list(maxima = mid_max, full_lo = i_lo, full_hi = i_hi))
  }
  list(
    maxima = c(left_max, mid_max, right_max),
    full_lo = NA_integer_,
    full_hi = NA_integer_
  )
}

#' @noRd
.valley_spans <- function(ints, maxima, hws = 1L) {
  n_valleys <- length(maxima) - 1L
  v_left <- integer(n_valleys)
  v_right <- integer(n_valleys)
  v_vals <- numeric(n_valleys)
  for (j in seq_len(n_valleys)) {
    lo <- maxima[[j]]
    hi <- maxima[[j + 1L]]
    if (hi - lo <= hws) {
      v_left[[j]] <- (lo + hi) %/% 2L
      v_right[[j]] <- (lo + hi + 1L) %/% 2L
      v_vals[[j]] <- min(ints[[lo]], ints[[hi]])
      next
    }
    seg <- ints[lo:hi]
    pos <- which(seg == min(seg))
    s1 <- lo - 1L + pos[[1L]]
    s2 <- lo - 1L + pos[[length(pos)]]
    v_left[[j]] <- (s1 + s2) %/% 2L
    v_right[[j]] <- (s1 + s2 + 1L) %/% 2L
    v_vals[[j]] <- ints[[s1]]
  }
  list(left = v_left, right = v_right, vals = v_vals)
}

#' @noRd
.valley_scores <- function(v_vals, max_ints) {
  n_valleys <- length(v_vals)
  left_max <- numeric(n_valleys)
  right_max <- numeric(n_valleys)
  st_idx <- integer(n_valleys)
  st_max <- numeric(n_valleys)

  sp <- 0L
  for (j in seq_len(n_valleys)) {
    m_acc <- max_ints[[j]]
    v_val <- v_vals[[j]]
    while (sp > 0L && v_vals[[st_idx[[sp]]]] >= v_val) {
      if (st_max[[sp]] > m_acc) {
        m_acc <- st_max[[sp]]
      }
      sp <- sp - 1L
    }
    left_max[[j]] <- m_acc
    sp <- sp + 1L
    st_idx[[sp]] <- j
    st_max[[sp]] <- m_acc
  }

  sp <- 0L
  for (j in seq.int(n_valleys, 1L, by = -1L)) {
    m_acc <- max_ints[[j + 1L]]
    v_val <- v_vals[[j]]
    while (sp > 0L && v_vals[[st_idx[[sp]]]] >= v_val) {
      if (st_max[[sp]] > m_acc) {
        m_acc <- st_max[[sp]]
      }
      sp <- sp - 1L
    }
    right_max[[j]] <- m_acc
    sp <- sp + 1L
    st_idx[[sp]] <- j
    st_max[[sp]] <- m_acc
  }

  peak_floor <- pmin(left_max, right_max)
  scores <- rep(Inf, n_valleys)
  ok <- peak_floor > 0 & v_vals < peak_floor
  scores[ok] <- v_vals[ok] / peak_floor[ok]
  scores
}

#' @noRd
.valley_cuts <- function(
  ints,
  a,
  b,
  hws,
  full_max,
  full_v,
  nonneg_all,
  valley_ratio
) {
  im <- .interval_maxima(ints, a, b, hws, full_max)
  maxima <- im$maxima
  if (length(maxima) < 2L) {
    return(NULL)
  }
  n_valleys <- length(maxima) - 1L
  ## A valley with tied minima is split at the center of their span, so a
  ## mirrored group splits into mirrored segments: the left peak ends at
  ## `v_left`, the right peak starts at `v_right`, and the two are the same
  ## shared point unless the span has an even number of points.
  if (!is.na(im$full_lo)) {
    v_rng <- im$full_lo:(im$full_hi - 1L)
    v_left <- full_v$left[v_rng]
    v_right <- full_v$right[v_rng]
    v_vals <- full_v$vals[v_rng]
  } else {
    vs <- .valley_spans(ints, maxima, hws)
    v_left <- vs$left
    v_right <- vs$right
    v_vals <- vs$vals
  }
  max_ints <- ints[maxima]
  peak_adj <- pmin(max_ints[-length(max_ints)], max_ints[-1L])
  local_ok <- peak_adj > 0 &
    v_vals < peak_adj &
    v_vals / peak_adj <= valley_ratio

  ## A zero valley has the lowest possible ratio, and any valley already at
  ## or below `valley_ratio` against its adjacent maxima will stay eligible
  ## after any other cut. Cutting them together whenever no other valley
  ## passes `.valley_scores()` is identical to cutting one by one and keeps
  ## continuous multi-peak spectra linear in the number of peaks.
  valleys <- if (
    any(v_vals == 0 & peak_adj > 0) && (nonneg_all || min(ints[a:b]) >= 0)
  ) {
    which(v_vals == 0 & peak_adj > 0)
  } else if (all(local_ok)) {
    seq_len(n_valleys)
  } else {
    scores <- .valley_scores(v_vals, max_ints)
    if (min(scores) > valley_ratio) {
      return(NULL)
    }
    split_ok <- scores <= valley_ratio
    if (identical(split_ok, local_ok)) {
      which(local_ok)
    } else {
      which.min(scores)
    }
  }
  list(left = v_left[valleys], right = v_right[valleys])
}

#' @noRd
.split_peak_group <- function(
  idx,
  int_raw,
  valley_ratio = 0.2,
  hws = 2L,
  baseline_subtract = FALSE
) {
  min_len <- hws + 2
  if (length(idx) < min_len) {
    return(list(idx))
  }
  ints <- .subtract_baseline(int_raw[idx], baseline_subtract)$ints
  n <- length(idx)
  full_max <- which(.is_local_maximum(ints, hws))
  full_v <- if (length(full_max) >= 2L) .valley_spans(ints, full_max, hws)
  nonneg_all <- min(ints) >= 0

  st_cap <- 64L
  st_a <- integer(st_cap)
  st_b <- integer(st_cap)
  st_a[[1L]] <- 1L
  st_b[[1L]] <- n
  sp <- 1L

  out_cap <- 64L
  out <- vector("list", out_cap)
  n_out <- 0L

  while (sp > 0L) {
    a <- st_a[[sp]]
    b <- st_b[[sp]]
    sp <- sp - 1L
    len <- b - a + 1L
    cuts <- if (len >= min_len) {
      .valley_cuts(ints, a, b, hws, full_max, full_v, nonneg_all, valley_ratio)
    }
    if (is.null(cuts)) {
      n_out <- n_out + 1L
      if (n_out > out_cap) {
        out_cap <- out_cap * 2L
        length(out) <- out_cap
      }
      out[[n_out]] <- idx[a:b]
      next
    }
    starts <- c(a, cuts$right)
    ends <- c(cuts$left, b)
    n_push <- length(starts)
    if (sp + n_push > st_cap) {
      st_cap <- max(st_cap * 2L, sp + n_push)
      length(st_a) <- st_cap
      length(st_b) <- st_cap
    }
    for (k in seq.int(n_push, 1L, by = -1L)) {
      sp <- sp + 1L
      st_a[[sp]] <- starts[[k]]
      st_b[[sp]] <- ends[[k]]
    }
  }
  out[seq_len(n_out)]
}

#' @noRd
.clamp_nonneg <- function(x) {
  neg <- which(x < 0)
  if (length(neg) > 0L) {
    x[neg] <- 0
  }
  x
}

#' @noRd
.subtract_baseline <- function(ints, baseline_subtract = FALSE) {
  if (!all(is.finite(ints))) {
    ints[!is.finite(ints)] <- 0
  }
  n <- length(ints)
  base_applied <- 0
  if (baseline_subtract && n >= 3L) {
    base_floor <- min(ints[1L], ints[n])
    if (is.finite(base_floor) && base_floor > 0 && base_floor < max(ints)) {
      ints <- .clamp_nonneg(ints - base_floor)
      base_applied <- base_floor
    }
  }
  list(ints = ints, base_applied = base_applied)
}

#' @noRd
.intensity_weights <- function(ints, exponent) {
  pos <- .clamp_nonneg(ints)
  if (length(pos) == 0L) {
    return(numeric(0))
  }
  if (exponent == 0) {
    return(rep.int(1, length(pos)))
  }
  max_i <- max(pos)
  if (!is.finite(max_i) || max_i == 0) {
    return(numeric(length(pos)))
  }
  (pos / max_i)^exponent
}

#' @noRd
.weighted_centroid <- function(
  mz,
  ints,
  exponent,
  baseline_subtract,
  mzFun
) {
  if (!all(is.finite(mz)) || !all(is.finite(ints))) {
    ok <- is.finite(mz) & is.finite(ints)
    if (!any(ok)) {
      return(NA_real_)
    }
    mz <- mz[ok]
    ints <- ints[ok]
  }
  ints_adj <- .subtract_baseline(ints, baseline_subtract)$ints
  w <- .intensity_weights(ints_adj, exponent)
  w_sum <- sum(w)
  if (!is.finite(w_sum) || w_sum == 0) {
    return(mzFun(mz))
  }
  res <- sum(mz * w) / w_sum
  if (!is.finite(res)) mzFun(mz) else res
}

#' Solve weighted apex-centered log-quadratic regression (Guo 2011)
#' @noRd
.solve_log_quadratic <- function(m_c, i_c, m0, apex_val) {
  raw_x <- m_c - m0
  h <- max(abs(raw_x))
  if (!is.finite(h) || h <= 0) {
    return(NULL)
  }
  x <- raw_x / h
  y <- log(i_c / apex_val)
  ## Guo (2011): weights y^2 compensate the noise amplification of log(y).
  w <- (i_c / apex_val)^2
  wx <- w * x
  wx2 <- wx * x
  s0 <- sum(w)
  s1 <- sum(wx)
  s2 <- sum(wx2)
  s3 <- sum(wx2 * x)
  s4 <- sum(wx2 * x * x)
  t0 <- sum(w * y)
  t1 <- sum(wx * y)
  t2 <- sum(wx2 * y)

  m00 <- s2 * s4 - s3^2
  m01 <- s1 * s4 - s2 * s3
  m02 <- s1 * s3 - s2^2
  det_a <- s0 * m00 - s1 * m01 + s2 * m02
  ## Scale-free PSD check against s0 * s2 * s4 rejects coincident m/z
  ## values while keeping sharp 3-point peaks whose flanks are small.
  if (!is.finite(det_a) || det_a <= 1e-12 * s0 * s2 * s4) {
    return(NULL)
  }
  k1 <- t1 * s4 - t2 * s3
  k2 <- s1 * t2 - s2 * t1
  c0 <- (t0 * m00 - s1 * k1 + s2 * (t1 * s3 - t2 * s2)) / det_a
  c1 <- (s0 * k1 - t0 * m01 + s2 * k2) / det_a
  c2 <- (s0 * (s2 * t2 - s3 * t1) - s1 * k2 + t0 * m02) / det_a
  if (!is.finite(c2) || c2 >= 0) {
    return(NULL)
  }
  mz_est <- m0 - c1 / (2 * c2) * h
  if (!is.finite(mz_est) || mz_est < min(m_c) || mz_est > max(m_c)) {
    return(NULL)
  }
  list(mz = mz_est, c0 = c0, c1 = c1, c2 = c2, h = h)
}

#' Largest ratio of a Gaussian area to the trapezoidal area of its points
#'
#' Truncation, unresolved peaks and flat noise can all inflate this ratio.
#' @noRd
.MAX_AREA_EXTRAPOLATION <- 1.25

#' @noRd
.fit_gaussian_peak <- function(
  mz,
  ints,
  exponent = 3,
  baseline_subtract = FALSE,
  mzFun = base::mean,
  need_area = TRUE
) {
  if (!all(is.finite(mz)) || !all(is.finite(ints))) {
    ok <- is.finite(mz) & is.finite(ints)
    mz <- mz[ok]
    ints <- ints[ok]
  }
  n <- length(mz)
  if (n == 0L) {
    return(list(
      mz = NA_real_,
      amp = 0,
      apex = 0,
      sigma = 0,
      area = 0,
      valid = FALSE
    ))
  }
  bs <- .subtract_baseline(ints, baseline_subtract)
  ints_adj <- bs$ints
  base_applied <- bs$base_applied

  apex_i <- which.max(ints_adj)
  apex_val <- ints_adj[apex_i]
  if (n >= 3L && apex_val > 0) {
    core <- which(ints_adj >= 0.05 * apex_val & ints_adj > 0)
    if (length(core) < 3L) {
      left_i <- max(1L, apex_i - 1L)
      right_i <- min(n, apex_i + 1L)
      core <- seq.int(left_i, right_i)
      core <- core[ints_adj[core] > 0]
    }
    if (length(core) >= 3L) {
      quad <- .solve_log_quadratic(
        m_c = mz[core],
        i_c = ints_adj[core],
        m0 = mz[apex_i],
        apex_val = apex_val
      )
      if (!is.null(quad)) {
        amp_est <- apex_val * exp(quad$c0 - quad$c1^2 / (4 * quad$c2))
        apex_est <- amp_est + base_applied
        sigma_est <- sqrt(-1 / (2 * quad$c2)) * quad$h
        area_est <- 0
        if (need_area) {
          area_est <- amp_est * sigma_est * sqrt(2 * pi)
          area_obs <- .trapezoid_area(mz, ints_adj)
          if (area_est > .MAX_AREA_EXTRAPOLATION * area_obs) {
            area_est <- area_obs
          }
        }
        if (
          is.finite(amp_est) &&
            amp_est > 0 &&
            is.finite(apex_est) &&
            is.finite(sigma_est) &&
            sigma_est > 0 &&
            is.finite(area_est)
        ) {
          return(list(
            mz = quad$mz,
            amp = amp_est,
            apex = apex_est,
            sigma = sigma_est,
            area = area_est,
            valid = TRUE
          ))
        }
      }
    }
  }
  ## Without a valid fit the observed maximum is the peak height estimate.
  fallback_mz <- .weighted_centroid(mz, ints_adj, exponent, FALSE, mzFun)
  fallback_amp <- max(0, ints_adj)
  list(
    mz = fallback_mz,
    amp = fallback_amp,
    apex = fallback_amp + base_applied,
    sigma = 0,
    area = if (need_area) {
      .trapezoid_area(mz, ints_adj, baseline_subtract = FALSE)
    } else {
      0
    },
    valid = FALSE
  )
}

#' @noRd
.trapezoid_area <- function(mz, ints, baseline_subtract = FALSE) {
  if (!all(is.finite(mz)) || !all(is.finite(ints))) {
    ok <- is.finite(mz) & is.finite(ints)
    mz <- mz[ok]
    ints <- ints[ok]
  }
  n <- length(mz)
  if (n < 2L) {
    return(0)
  }
  ints_adj <- .subtract_baseline(ints, baseline_subtract)$ints
  if (is.unsorted(mz)) {
    ord <- order(mz)
    m_s <- mz[ord]
    i_s <- .clamp_nonneg(ints_adj[ord])
  } else {
    m_s <- mz
    i_s <- .clamp_nonneg(ints_adj)
  }
  sum(0.5 * (i_s[-n] + i_s[-1L]) * diff(m_s))
}

#' @noRd
.deconvolve_subpeaks <- function(
  segs,
  mz_raw,
  int_raw,
  exponent = 3,
  baseline_subtract = FALSE,
  mzFun = base::mean,
  need_area = TRUE,
  need_trapezoid = FALSE
) {
  k_n <- length(segs)
  grp_min <- segs[[1L]][[1L]]
  grp_max <- max(segs[[k_n]])
  grp_span <- grp_min:grp_max
  mz_grp <- mz_raw[grp_span]
  bs <- .subtract_baseline(int_raw[grp_span], baseline_subtract)
  int_grp <- bs$ints
  grp_base <- bs$base_applied
  segs_local <- lapply(segs, function(idx) idx - grp_min + 1L)
  n_grp <- length(grp_span)
  fits <- lapply(segs_local, function(idx) {
    .fit_gaussian_peak(
      mz_grp[idx],
      int_grp[idx],
      exponent = exponent,
      baseline_subtract = FALSE,
      mzFun = mzFun,
      need_area = FALSE
    )
  })

  mu0 <- vapply(fits, `[[`, numeric(1), "mz")
  amp0 <- vapply(fits, `[[`, numeric(1), "amp")
  sigmas <- vapply(fits, `[[`, numeric(1), "sigma")
  ## Only a valid log-quadratic fit defines a Gaussian tail; a sub-peak without
  ## one has no width estimate and subtracts nothing from its neighbors.
  has_tail <- vapply(fits, `[[`, logical(1), "valid")
  ## Gauss-Seidel sweeps until no sub-peak moves any more: the closer two
  ## peaks are, the more sweeps their tails need to separate.
  for (iter in seq_len(100L)) {
    prev <- c(mu0, amp0)
    for (k in seq_len(k_n)) {
      idx <- segs_local[[k]]
      left_ext <- if (k > 1L && has_tail[k - 1L]) {
        max(1L, min(idx) - 1L)
      } else {
        integer(0L)
      }
      right_ext <- if (k < k_n && has_tail[k + 1L]) {
        min(n_grp, max(idx) + 1L)
      } else {
        integer(0L)
      }
      eidx <- if (length(left_ext) > 0L || length(right_ext) > 0L) {
        c(left_ext, idx, right_ext)
      } else {
        idx
      }
      m_sub <- mz_grp[eidx]
      i_corr <- int_grp[eidx]
      for (j in setdiff(which(has_tail), k)) {
        tail_j <- amp0[j] * exp(-0.5 * ((m_sub - mu0[j]) / sigmas[j])^2)
        i_corr <- .clamp_nonneg(i_corr - tail_j)
      }
      fit_k <- .fit_gaussian_peak(
        m_sub,
        i_corr,
        exponent = exponent,
        baseline_subtract = FALSE,
        mzFun = mzFun,
        need_area = need_area
      )
      extended <- length(eidx) > length(idx)
      orig_pos <- if (extended) match(idx, eidx) else seq_along(idx)
      if (!fit_k$valid && extended) {
        orig_mz <- m_sub[orig_pos]
        orig_corr <- i_corr[orig_pos]
        fallback_amp <- max(0, orig_corr)
        fit_k <- list(
          mz = .weighted_centroid(orig_mz, orig_corr, exponent, FALSE, mzFun),
          amp = fallback_amp,
          apex = fallback_amp,
          sigma = 0,
          area = if (need_area) {
            .trapezoid_area(orig_mz, orig_corr, baseline_subtract = FALSE)
          } else {
            0
          },
          valid = FALSE
        )
      }
      fit_k$apex <- fit_k$apex + grp_base
      fit_k$grp_base <- grp_base
      fit_k$ints_corr <- i_corr[orig_pos]
      mu0[k] <- fit_k$mz
      amp0[k] <- fit_k$amp
      sigmas[k] <- fit_k$sigma
      has_tail[k] <- fit_k$valid
      fits[[k]] <- fit_k
    }
    if (all(abs(c(mu0, amp0) - prev) <= 1e-9 * abs(prev))) {
      break
    }
  }
  if (need_trapezoid || (need_area && !all(has_tail))) {
    areas <- .deconvolved_areas(
      fits,
      has_tail,
      segs_local,
      mz_grp,
      int_grp,
      need_trapezoid
    )
    field <- if (need_trapezoid) "trapezoid" else "area"
    for (k in seq_along(fits)) {
      fits[[k]][[field]] <- areas[[k]]
    }
  }
  fits
}

#' @noRd
.deconvolved_areas <- function(fits, has_tail, segs, mz, ints, need_trapezoid) {
  ## With no fitted tails, both area estimators reduce to a hard split.
  if (!any(has_tail)) {
    areas <- vapply(
      segs,
      function(i) .trapezoid_area(mz[i], ints[i]),
      numeric(1)
    )
    return(.adjust_tied_valley_areas(list(segs), areas, mz, ints, FALSE))
  }

  ## A strip between two unfitted neighbors belongs only to that pair.
  n <- length(segs)
  pairs <- which(!has_tail[-n] & !has_tail[-1L])
  left <- vapply(segs[pairs], max, numeric(1))
  right <- vapply(segs[pairs + 1L], min, numeric(1))
  pairs <- pairs[left < right]
  gap <- left[left < right]
  if (!need_trapezoid) {
    areas <- vapply(fits, `[[`, numeric(1), "area")
    if (!length(gap)) {
      return(areas)
    }
  }

  ## Each peak retains its own tail. Sum the fitted profiles once instead of
  ## building a matrix of all the other tails for every peak.
  tail_at <- function(k) {
    f <- fits[[k]]
    f$amp * exp(-0.5 * ((mz - f$mz) / f$sigma)^2)
  }
  total <- numeric(length(mz))
  for (k in which(has_tail)) {
    total <- total + tail_at(k)
  }
  widths <- diff(mz)
  if (need_trapezoid) {
    ## Segments without a fit still contain their own signal.
    owner <- integer(length(widths))
    for (k in which(!has_tail)) {
      idx <- segs[[k]]
      owner[idx[-length(idx)]] <- k
    }
    owner[gap] <- -1L
    areas <- vapply(
      seq_along(fits),
      function(k) {
        others <- if (has_tail[k]) total - tail_at(k) else total
        resid <- .clamp_nonneg(ints - others)
        strips <- 0.5 * (resid[-length(mz)] + resid[-1L]) * widths
        sum(strips[owner == 0L | owner == k])
      },
      numeric(1)
    )
  }
  if (length(gap)) {
    resid <- .clamp_nonneg(ints - total)
    half <- 0.25 * (resid[gap] + resid[gap + 1L]) * widths[gap]
    areas[pairs] <- areas[pairs] + half
    areas[pairs + 1L] <- areas[pairs + 1L] + half
  }
  areas
}

#' @noRd
.group_mz_domain <- function(
  mz_raw,
  tolerance = 0,
  ppm = 20,
  timeDomain = FALSE,
  domain_scaling = "tof",
  mz_ref = 100
) {
  n <- length(mz_raw)
  if (n == 0L) {
    return(integer(0))
  }
  if (!all(is.finite(mz_raw))) {
    stop("mz_raw must contain only finite values")
  }
  if (n == 1L) {
    return(1L)
  }
  domain_scaling <- match.arg(
    domain_scaling,
    c("tof", "orbitrap", "fticr", "linear", "legacy")
  )
  if (domain_scaling == "legacy") {
    if (timeDomain && any(mz_raw <= 0)) {
      stop(
        "`mz_raw` must be strictly positive when `timeDomain = TRUE`.",
        call. = FALSE
      )
    }
    mz_vals <- if (timeDomain) sqrt(mz_raw) else mz_raw
    mz_base <- if (timeDomain) min(mz_vals) else 1
    return(MsCoreUtils::group(
      x = mz_vals,
      tolerance = tolerance / mz_base,
      ppm = ppm
    ))
  }
  alpha <- switch(
    domain_scaling,
    linear = 0,
    tof = 0.5,
    orbitrap = 1.5,
    fticr = 2.0
  )
  if (alpha > 0 && any(mz_raw < 0)) {
    stop("`mz_raw` must be non-negative for non-linear scaling.", call. = FALSE)
  }
  ord <- integer()
  if (is.unsorted(mz_raw)) {
    ord <- order(mz_raw)
    mz_raw <- mz_raw[ord]
  }
  ## Same rule as MsCoreUtils::group(), evaluated at the left point m of each
  ## gap: a new group starts when
  ## diff(mz) >= tolerance * (m / mz_ref)^alpha + sqrt(eps) + ppm * m / 1e6.
  ## For alpha = 0 this reproduces MsCoreUtils::group() bit for bit.
  m_left <- mz_raw[-n]
  tol_local <- tolerance *
    (m_left / mz_ref)^alpha +
    sqrt(.Machine$double.eps) +
    m_left * ppm / 1e6
  res <- cumsum(c(1L, diff(mz_raw) >= tol_local))
  if (length(ord) > 0L) {
    res[ord] <- res
  }
  res
}
