#' Flag local maxima symmetrically across plateaus
#'
#' `MsCoreUtils::localMaxima()` marks only the first point of a flat plateau;
#' combining forward and reversed scans marks both endpoints so mirrored groups
#' yield mirrored maxima. Complexity: \eqn{O(N)}.
#' @noRd
.is_local_maximum <- function(ints, hws) {
  backward <- rev(seq_along(ints))
  MsCoreUtils::localMaxima(ints, hws = hws) |
    MsCoreUtils::localMaxima(ints[backward], hws = hws)[backward]
}

#' Extract local maxima on sub-interval `[a, b]` reusing precomputed `full_max`
#'
#' Partitions maxima into boundary candidates (`left`, `right`) within `hws`
#' points of `a`/`b` and interior indices `mid` sliced in \eqn{O(\log M)} from
#' `full_max`. Even when boundary maxima exist, `mid_lo`/`mid_hi` allow
#' `.valley_cuts()` to reuse precomputed interior `.valley_spans()`.
#' @noRd
.interval_maxima <- function(ints, a, b, hws, full_max) {
  n <- length(ints)
  if (a == 1L && b == n) {
    return(list(
      maxima = full_max,
      left = integer(0L),
      mid = full_max,
      right = integer(0L),
      mid_lo = 1L,
      mid_hi = length(full_max),
      is_short = FALSE
    ))
  }
  len <- b - a + 1L
  if (len <= 2L * hws) {
    return(list(
      maxima = a - 1L + which(.is_local_maximum(ints[a:b], hws)),
      is_short = TRUE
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
  list(
    maxima = c(left_max, mid_max, right_max),
    left = left_max,
    mid = mid_max,
    right = right_max,
    mid_lo = i_lo,
    mid_hi = i_hi,
    is_short = FALSE
  )
}

#' Locate valley minima and symmetric tied-minimum cut endpoints
#'
#' For each adjacent maxima pair `(lo, hi)`, finds the minimum value and splits
#' tied minima at their span midpoint `((s1 + s2) %/% 2, (s1 + s2 + 1) %/% 2)`.
#' Adjacent segments share one vertex for odd spans and split symmetrically
#' across the center strip for even spans. Complexity: \eqn{O(hi - lo)} per
#' pair.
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

#' Compute topological prominence ratios via two monotonic stack passes
#'
#' For each valley \eqn{j} with intensity \eqn{v_j}, finds the highest local
#' maxima \eqn{h_l(j)} and \eqn{h_r(j)} reachable on each side without crossing
#' a strictly deeper valley, and returns \eqn{v_j / \min(h_l(j), h_r(j))}.
#' Complexity: \eqn{O(M)} time and space in the number of maxima \eqn{M}.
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

#' Select cut points inside `[a, b]` reusing interior precomputed valleys
#'
#' Reuses `full_v` on all interior maxima pairs even when boundary maxima exist,
#' recomputing `.valley_spans()` on at most the two boundary spans. Cuts all
#' zero valleys simultaneously, or all `local_ok` valleys when their mask
#' matches `.valley_scores() <= valley_ratio`; otherwise cuts the single
#' lowest-ratio valley (first wins on exact ties).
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
  if (im$is_short) {
    vs <- .valley_spans(ints, maxima, hws)
    v_left <- vs$left
    v_right <- vs$right
    v_vals <- vs$vals
  } else {
    n_l <- length(im$left)
    n_m <- length(im$mid)
    n_r <- length(im$right)
    if (n_l == 0L && n_r == 0L) {
      v_rng <- im$mid_lo:(im$mid_hi - 1L)
      v_left <- full_v$left[v_rng]
      v_right <- full_v$right[v_rng]
      v_vals <- full_v$vals[v_rng]
    } else if (n_m == 0L) {
      vs <- .valley_spans(ints, maxima, hws)
      v_left <- vs$left
      v_right <- vs$right
      v_vals <- vs$vals
    } else {
      vs_l <- if (n_l > 0L) {
        .valley_spans(ints, c(im$left, im$mid[[1L]]), hws)
      }
      vs_r <- if (n_r > 0L) {
        .valley_spans(ints, c(im$mid[[n_m]], im$right), hws)
      }
      m_rng <- if (n_m >= 2L) im$mid_lo:(im$mid_hi - 1L) else integer(0L)
      v_left <- c(vs_l$left, full_v$left[m_rng], vs_r$left)
      v_right <- c(vs_l$right, full_v$right[m_rng], vs_r$right)
      v_vals <- c(vs_l$vals, full_v$vals[m_rng], vs_r$vals)
    }
  }
  max_ints <- ints[maxima]
  peak_adj <- pmin(max_ints[-length(max_ints)], max_ints[-1L])
  local_ok <- peak_adj > 0 &
    v_vals < peak_adj &
    v_vals / peak_adj <= valley_ratio

  ## Zero valleys attain the minimum possible ratio and are cut in one pass.
  valleys <- if (
    any(v_vals == 0) &&
      any(v_vals == 0 & peak_adj > 0) &&
      (nonneg_all || min(ints[a:b]) >= 0)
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

#' Split a contiguous intensity range `[grp_start, grp_end]` into SoA intervals
#'
#' Iterative explicit-stack valley splitting avoiding R call-stack overflow on
#' wide multi-peak groups. Returns flat `start`/`end` integer vectors in
#' left-to-right m/z order.
#' @noRd
.split_peak_group_range <- function(
  grp_start,
  grp_end,
  int_raw,
  valley_ratio = 0.2,
  hws = 2L,
  baseline_subtract = FALSE
) {
  n <- grp_end - grp_start + 1L
  min_len <- hws + 2
  if (n < min_len) {
    return(list(start = grp_start, end = grp_end))
  }
  ints <- .subtract_baseline(
    int_raw[grp_start:grp_end],
    baseline_subtract
  )$ints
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
  out_a <- integer(out_cap)
  out_b <- integer(out_cap)
  n_out <- 0L
  offset <- grp_start - 1L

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
        length(out_a) <- out_cap
        length(out_b) <- out_cap
      }
      out_a[[n_out]] <- offset + a
      out_b[[n_out]] <- offset + b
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
  idx_out <- seq_len(n_out)
  list(start = out_a[idx_out], end = out_b[idx_out])
}

#' Split an index vector `idx` at valleys meeting prominence criteria
#'
#' Thin wrapper preserving the list-of-indices contract for unit tests; uses
#' `.split_peak_group_range()` directly when `idx` is contiguous.
#' @noRd
.split_peak_group <- function(
  idx,
  int_raw,
  valley_ratio = 0.2,
  hws = 2L,
  baseline_subtract = FALSE
) {
  n <- length(idx)
  min_len <- hws + 2
  if (n < min_len) {
    return(list(idx))
  }
  if (n == idx[[n]] - idx[[1L]] + 1L && !is.unsorted(idx)) {
    rng <- .split_peak_group_range(
      grp_start = idx[[1L]],
      grp_end = idx[[n]],
      int_raw = int_raw,
      valley_ratio = valley_ratio,
      hws = hws,
      baseline_subtract = baseline_subtract
    )
    return(Map(seq.int, rng$start, rng$end))
  }
  rng <- .split_peak_group_range(
    grp_start = 1L,
    grp_end = n,
    int_raw = int_raw[idx],
    valley_ratio = valley_ratio,
    hws = hws,
    baseline_subtract = baseline_subtract
  )
  Map(function(a, b) idx[a:b], rng$start, rng$end)
}

#' Replace negative entries of `x` with zero in place when any exist
#' @noRd
.clamp_nonneg <- function(x) {
  neg <- which(x < 0)
  if (length(neg) > 0L) {
    x[neg] <- 0
  }
  x
}

#' Subtract the smaller positive edge intensity of a group once
#'
#' Non-finite values are mapped to zero before computing the edge floor
#' \eqn{b = \min(I_1, I_n)}. Applied only when \eqn{0 < b < \max(I)} and
#' `length(ints) >= 3`.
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

#' Compute normalized power weights \eqn{(I_+ / \max I_+)^p}
#'
#' Normalizing by `max(pos)` before exponentiation prevents overflow/underflow
#' across arbitrary detector scales. Complexity: \eqn{O(N)}.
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

#' Power-weighted m/z centroid with fallback to `mzFun`
#'
#' Evaluates \eqn{\sum w_i m_i / \sum w_i}. Setting `checked = TRUE` skips the
#' finite-value scan when caller guarantees finite inputs.
#' @noRd
.weighted_centroid <- function(
  mz,
  ints,
  exponent,
  baseline_subtract,
  mzFun,
  checked = FALSE
) {
  if (!checked && (!all(is.finite(mz)) || !all(is.finite(ints)))) {
    ok <- is.finite(mz) & is.finite(ints)
    if (!any(ok)) {
      return(NA_real_)
    }
    mz <- mz[ok]
    ints <- ints[ok]
  }
  ints_adj <- if (baseline_subtract) {
    .subtract_baseline(ints, TRUE)$ints
  } else {
    ints
  }
  w <- .intensity_weights(ints_adj, exponent)
  w_sum <- sum(w)
  if (!is.finite(w_sum) || w_sum == 0) {
    return(mzFun(mz))
  }
  res <- sum(mz * w) / w_sum
  if (!is.finite(res)) mzFun(mz) else res
}

#' Solve weighted apex-centered log-quadratic regression (Caruana 1986; Guo 2011)
#'
#' Centers and rescales \eqn{x_i = (m_i - m_0) / h \in [-1, 1]} where
#' \eqn{h = \max_j |m_j - m_0|}, keeping the weighted Vandermonde normal-matrix
#' condition number \eqn{\kappa(A) = O(1)} independent of the absolute m/z
#' magnitude (including high-mass ions above 50 kDa). Fits
#' \eqn{\ln(I_i / I_{\max}) = c_0 + c_1 x_i + c_2 x_i^2} with weights
#' \eqn{w_i = (I_i / I_{\max})^2} using a single relative-intensity vector.
#' Rejects degenerate designs via \eqn{\det(A) \le 10^{-12} s_0 s_2 s_4},
#' non-concave fits (\eqn{c_2 \ge 0}), and vertices outside `[min(m_c), max(m_c)]`.
#' Complexity: \eqn{O(L)} in core length \eqn{L}.
#' @noRd
.solve_log_quadratic <- function(m_c, i_c, m0, apex_val) {
  raw_x <- m_c - m0
  h <- max(abs(raw_x))
  if (!is.finite(h) || h <= 0) {
    return(NULL)
  }
  x <- raw_x / h
  rel_i <- i_c / apex_val
  y <- log(rel_i)
  ## Guo (2011): weights (I / I_max)^2 counter noise amplification of log(I).
  w <- rel_i * rel_i
  wx <- w * x
  wx2 <- wx * x
  wx3 <- wx2 * x
  s0 <- sum(w)
  s1 <- sum(wx)
  s2 <- sum(wx2)
  s3 <- sum(wx3)
  s4 <- sum(wx3 * x)
  t0 <- sum(w * y)
  t1 <- sum(wx * y)
  t2 <- sum(wx2 * y)

  m00 <- s2 * s4 - s3^2
  m01 <- s1 * s4 - s2 * s3
  m02 <- s1 * s3 - s2^2
  det_a <- s0 * m00 - s1 * m01 + s2 * m02
  ## Scale-free PSD check rejects coincident m/z values while retaining sharp
  ## 3-point peaks whose flanks are small.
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

#' Upper bound on analytic Gaussian area relative to observed trapezoidal area
#'
#' Truncation, unresolved peaks, and flat noise can all inflate this ratio.
#' @noRd
.MAX_AREA_EXTRAPOLATION <- 1.25

#' Fit a Gaussian peak via log-quadratic regression with weighted fallback
#'
#' Selects core points with \eqn{I_i \ge 0.05\,I_{\max}} (or the apex and its
#' two immediate positive neighbors when fewer than three core points exist).
#' Returns net amplitude `amp` (used for tails and areas) and `apex = amp +
#' base_applied` (reported only by `"gaussian_apex"`). Complexity: \eqn{O(N)}.
#' @noRd
.fit_gaussian_peak <- function(
  mz,
  ints,
  exponent = 3,
  baseline_subtract = FALSE,
  mzFun = base::mean,
  need_area = TRUE,
  checked = FALSE
) {
  if (!checked && (!all(is.finite(mz)) || !all(is.finite(ints)))) {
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
  if (baseline_subtract) {
    bs <- .subtract_baseline(ints, TRUE)
    ints_adj <- bs$ints
    base_applied <- bs$base_applied
  } else {
    ints_adj <- ints
    base_applied <- 0
  }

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
          area_obs <- .trapezoid_area(
            mz,
            ints_adj,
            baseline_subtract = FALSE,
            checked = checked
          )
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
  fallback_mz <- .weighted_centroid(
    mz,
    ints_adj,
    exponent,
    FALSE,
    mzFun,
    checked = checked
  )
  fallback_amp <- max(0, ints_adj)
  list(
    mz = fallback_mz,
    amp = fallback_amp,
    apex = fallback_amp + base_applied,
    sigma = 0,
    area = if (need_area) {
      .trapezoid_area(
        mz,
        ints_adj,
        baseline_subtract = FALSE,
        checked = checked
      )
    } else {
      0
    },
    valid = FALSE
  )
}

#' Second-order composite trapezoidal quadrature over m/z
#'
#' Integrates clamped non-negative intensities \eqn{\sum 0.5 (I_i + I_{i+1})
#' (m_{i+1} - m_i)}. Returns `0` for fewer than two points or coincident m/z.
#' Setting `checked = TRUE` skips finite and sortedness checks when caller
#' guarantees finite sorted `mz` and finite `ints`.
#' @noRd
.trapezoid_area <- function(
  mz,
  ints,
  baseline_subtract = FALSE,
  checked = FALSE
) {
  if (!checked && (!all(is.finite(mz)) || !all(is.finite(ints)))) {
    ok <- is.finite(mz) & is.finite(ints)
    mz <- mz[ok]
    ints <- ints[ok]
  }
  n <- length(mz)
  if (n < 2L) {
    return(0)
  }
  ints_adj <- if (baseline_subtract) {
    .subtract_baseline(ints, TRUE)$ints
  } else {
    ints
  }
  if (!checked && is.unsorted(mz)) {
    ord <- order(mz)
    m_s <- mz[ord]
    i_s <- .clamp_nonneg(ints_adj[ord])
  } else {
    m_s <- mz
    i_s <- .clamp_nonneg(ints_adj)
  }
  sum(0.5 * (i_s[-n] + i_s[-1L]) * diff(m_s))
}

#' Evaluate exact IEEE-754 non-zero support and values of one Gaussian tail
#'
#' Outside \eqn{\mu \pm \sigma \sqrt{2 \max(745, \ln(\max(1, A)) + 746)}},
#' \eqn{A \exp(-z^2 / 2)} underflows to exact `0.0` in binary64. Storing only
#' `[lo, hi]` keeps memory \eqn{O(K w)} instead of \eqn{O(K N)} on wide
#' continuous multiplets while remaining bit-exact against a dense matrix.
#' @noRd
.compute_tail_entry <- function(mz_grp, n_grp, mu, amp, sigma, is_sorted) {
  if (is_sorted) {
    rad <- sigma * sqrt(2 * max(745, log(max(1, amp)) + 746))
    lo <- findInterval(mu - rad, mz_grp)
    hi <- findInterval(mu + rad, mz_grp) + 1L
    if (lo < 1L) {
      lo <- 1L
    }
    if (hi > n_grp) {
      hi <- n_grp
    }
  } else {
    lo <- 1L
    hi <- n_grp
  }
  vals <- amp * exp(-0.5 * ((mz_grp[lo:hi] - mu) / sigma)^2)
  list(lo = lo, hi = hi, vals = vals)
}

#' Accumulate overlapping cached tails excluding sub-peak `skip_k`
#'
#' Sums neighbor tails directly over `[rng_lo, rng_hi]` instead of forming
#' `total - tail_k`, avoiding catastrophic cancellation on extreme
#' dynamic-range doublets (e.g. \eqn{10^6:1}).
#' @noRd
.sum_other_tails <- function(
  rng_lo,
  rng_hi,
  skip_k,
  has_tail,
  tail_lo,
  tail_hi,
  tail_vals
) {
  out <- numeric(rng_hi - rng_lo + 1L)
  ov <- which(has_tail & tail_hi >= rng_lo & tail_lo <= rng_hi)
  if (length(ov) == 0L) {
    return(out)
  }
  for (j in ov) {
    if (j == skip_k) {
      next
    }
    ol <- max(rng_lo, tail_lo[[j]])
    oh <- min(rng_hi, tail_hi[[j]])
    t_off <- tail_lo[[j]] - 1L
    o_off <- rng_lo - 1L
    dst <- (ol - o_off):(oh - o_off)
    src <- (ol - t_off):(oh - t_off)
    out[dst] <- out[dst] + tail_vals[[j]][src]
  }
  out
}

#' Deconvolve overlapping sub-peaks via Gauss-Seidel Gaussian tail subtraction
#'
#' Iteratively refits each sub-peak \eqn{k} after subtracting the cached tails
#' \eqn{T_j(m) = A_j \exp(-(m - \mu_j)^2 / (2\sigma_j^2))} of all other valid
#' sub-peaks \eqn{j \ne k}. Passes `need_area = FALSE` during intermediate
#' sweeps and computes Gaussian/trapezoidal areas once after convergence
#' (relative tolerance \eqn{10^{-9}}, at most 100 sweeps). Updating only
#' sub-peak `k`'s cached entry (and clearing it immediately if `fit_k$valid`
#' drops to `FALSE`) prevents stale tails mid-sweep.
#' @noRd
.deconvolve_subpeaks <- function(
  segs,
  mz_raw,
  int_raw,
  exponent = 3,
  baseline_subtract = FALSE,
  mzFun = base::mean,
  need_area = TRUE,
  need_trapezoid = FALSE,
  checked = FALSE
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
  is_sorted <- if (checked) TRUE else !is.unsorted(mz_grp)
  seg_contig <- vapply(
    segs_local,
    function(idx) length(idx) == idx[[length(idx)]] - idx[[1L]] + 1L,
    logical(1)
  )
  all_contig <- all(seg_contig)

  fits <- lapply(segs_local, function(idx) {
    .fit_gaussian_peak(
      mz_grp[idx],
      int_grp[idx],
      exponent = exponent,
      baseline_subtract = FALSE,
      mzFun = mzFun,
      need_area = FALSE,
      checked = checked
    )
  })

  mu0 <- vapply(fits, `[[`, numeric(1), "mz")
  amp0 <- vapply(fits, `[[`, numeric(1), "amp")
  sigmas <- vapply(fits, `[[`, numeric(1), "sigma")
  has_tail <- vapply(fits, `[[`, logical(1), "valid")

  tail_lo <- integer(k_n)
  tail_hi <- rep.int(-1L, k_n)
  tail_vals <- vector("list", k_n)
  for (k in which(has_tail)) {
    ent <- .compute_tail_entry(
      mz_grp,
      n_grp,
      mu0[[k]],
      amp0[[k]],
      sigmas[[k]],
      is_sorted
    )
    tail_lo[[k]] <- ent$lo
    tail_hi[[k]] <- ent$hi
    tail_vals[[k]] <- ent$vals
  }

  ext_idx_list <- vector("list", k_n)
  ext_corr_list <- vector("list", k_n)

  ## Gauss-Seidel sweeps until no sub-peak moves beyond 1e-9 relative.
  for (iter in seq_len(100L)) {
    prev_mu <- mu0
    prev_amp <- amp0
    for (k in seq_len(k_n)) {
      idx <- segs_local[[k]]
      left_ext <- if (k > 1L && has_tail[[k - 1L]]) {
        max(1L, min(idx) - 1L)
      } else {
        integer(0L)
      }
      right_ext <- if (k < k_n && has_tail[[k + 1L]]) {
        min(n_grp, max(idx) + 1L)
      } else {
        integer(0L)
      }
      has_left <- length(left_ext) > 0L
      has_right <- length(right_ext) > 0L
      extended <- has_left || has_right
      if (all_contig) {
        e_min <- if (has_left) left_ext else idx[[1L]]
        e_max <- if (has_right) right_ext else idx[[length(idx)]]
        eidx <- e_min:e_max
        sum_tail <- .sum_other_tails(
          e_min,
          e_max,
          k,
          has_tail,
          tail_lo,
          tail_hi,
          tail_vals
        )
        i_corr <- .clamp_nonneg(int_grp[eidx] - sum_tail)
        orig_pos <- if (extended) {
          (1L + as.integer(has_left)):(length(eidx) - as.integer(has_right))
        } else {
          seq_along(idx)
        }
      } else {
        eidx <- if (extended) c(left_ext, idx, right_ext) else idx
        e_lo <- min(eidx)
        e_hi <- max(eidx)
        sum_full <- .sum_other_tails(
          e_lo,
          e_hi,
          k,
          has_tail,
          tail_lo,
          tail_hi,
          tail_vals
        )
        i_corr <- .clamp_nonneg(int_grp[eidx] - sum_full[eidx - e_lo + 1L])
        orig_pos <- if (extended) match(idx, eidx) else seq_along(idx)
      }
      m_sub <- mz_grp[eidx]
      fit_k <- .fit_gaussian_peak(
        m_sub,
        i_corr,
        exponent = exponent,
        baseline_subtract = FALSE,
        mzFun = mzFun,
        need_area = FALSE,
        checked = checked
      )
      if (!fit_k$valid && extended) {
        orig_mz <- m_sub[orig_pos]
        orig_corr <- i_corr[orig_pos]
        fallback_amp <- max(0, orig_corr)
        fit_k <- list(
          mz = .weighted_centroid(
            orig_mz,
            orig_corr,
            exponent,
            FALSE,
            mzFun,
            checked = checked
          ),
          amp = fallback_amp,
          apex = fallback_amp,
          sigma = 0,
          area = 0,
          valid = FALSE
        )
      }
      fit_k$apex <- fit_k$apex + grp_base
      fit_k$grp_base <- grp_base
      fit_k$ints_corr <- i_corr[orig_pos]
      mu0[[k]] <- fit_k$mz
      amp0[[k]] <- fit_k$amp
      sigmas[[k]] <- fit_k$sigma
      has_tail[[k]] <- fit_k$valid
      if (fit_k$valid) {
        ent <- .compute_tail_entry(
          mz_grp,
          n_grp,
          fit_k$mz,
          fit_k$amp,
          fit_k$sigma,
          is_sorted
        )
        tail_lo[[k]] <- ent$lo
        tail_hi[[k]] <- ent$hi
        tail_vals[[k]] <- ent$vals
      } else {
        tail_lo[[k]] <- 0L
        tail_hi[[k]] <- -1L
        tail_vals[k] <- list(NULL)
      }
      ext_idx_list[[k]] <- eidx
      ext_corr_list[[k]] <- i_corr
      fits[[k]] <- fit_k
    }
    if (
      all(abs(mu0 - prev_mu) <= 1e-9 * abs(prev_mu)) &&
        all(abs(amp0 - prev_amp) <= 1e-9 * abs(prev_amp))
    ) {
      break
    }
  }

  if (need_area) {
    for (k in seq_len(k_n)) {
      eidx_k <- ext_idx_list[[k]]
      i_corr_k <- ext_corr_list[[k]]
      if (has_tail[[k]]) {
        area_est <- amp0[[k]] * sigmas[[k]] * sqrt(2 * pi)
        area_obs <- .trapezoid_area(
          mz_grp[eidx_k],
          i_corr_k,
          baseline_subtract = FALSE,
          checked = checked
        )
        if (
          !is.finite(area_est) || area_est > .MAX_AREA_EXTRAPOLATION * area_obs
        ) {
          area_est <- area_obs
        }
        fits[[k]]$area <- area_est
      } else {
        fits[[k]]$area <- .trapezoid_area(
          mz_grp[segs_local[[k]]],
          fits[[k]]$ints_corr,
          baseline_subtract = FALSE,
          checked = checked
        )
      }
    }
  }

  if (need_trapezoid || (need_area && !all(has_tail))) {
    areas <- .deconvolved_areas(
      fits = fits,
      has_tail = has_tail,
      segs = segs_local,
      mz = mz_grp,
      ints = int_grp,
      need_trapezoid = need_trapezoid,
      tail_lo = tail_lo,
      tail_hi = tail_hi,
      tail_vals = tail_vals
    )
    field <- if (need_trapezoid) "trapezoid" else "area"
    for (k in seq_along(fits)) {
      fits[[k]][[field]] <- areas[[k]]
    }
  }
  fits
}

#' Compute post-convergence deconvolved areas without `total - tail_k` cancellation
#'
#' Directly sums cached overlapping neighbor tails `j != k` over `[tail_lo[k],
#' tail_hi[k]]` (outside which `tail_k` is exact `0.0` in binary64). Preserves
#' half-strip allocation across tied-minimum gaps between unfitted neighbors.
#' @noRd
.deconvolved_areas <- function(
  fits,
  has_tail,
  segs,
  mz,
  ints,
  need_trapezoid,
  tail_lo = NULL,
  tail_hi = NULL,
  tail_vals = NULL
) {
  if (!any(has_tail)) {
    areas <- vapply(
      segs,
      function(i) .trapezoid_area(mz[i], ints[i]),
      numeric(1)
    )
    return(.adjust_tied_valley_areas(list(segs), areas, mz, ints, FALSE))
  }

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

  n_mz <- length(mz)
  if (is.null(tail_vals)) {
    tail_lo <- rep.int(1L, n)
    tail_hi <- rep.int(n_mz, n)
    tail_vals <- vector("list", n)
    for (k in which(has_tail)) {
      f <- fits[[k]]
      tail_vals[[k]] <- f$amp * exp(-0.5 * ((mz - f$mz) / f$sigma)^2)
    }
  }

  total <- numeric(n_mz)
  for (k in which(has_tail)) {
    rng <- tail_lo[[k]]:tail_hi[[k]]
    total[rng] <- total[rng] + tail_vals[[k]]
  }
  widths <- diff(mz)
  if (need_trapezoid) {
    owner <- integer(length(widths))
    for (k in which(!has_tail)) {
      idx <- segs[[k]]
      owner[idx[-length(idx)]] <- k
    }
    owner[gap] <- -1L
    areas <- vapply(
      seq_along(fits),
      function(k) {
        if (has_tail[[k]]) {
          others <- total
          lo_k <- tail_lo[[k]]
          hi_k <- tail_hi[[k]]
          others[lo_k:hi_k] <- .sum_other_tails(
            lo_k,
            hi_k,
            k,
            has_tail,
            tail_lo,
            tail_hi,
            tail_vals
          )
        } else {
          others <- total
        }
        resid <- .clamp_nonneg(ints - others)
        strips <- 0.5 * (resid[-n_mz] + resid[-1L]) * widths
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

#' Group m/z values using the analyzer local sampling law
#'
#' Starts a new group whenever adjacent sorted points satisfy
#' \deqn{m_{i+1} - m_i \ge t (m_i / m_{\mathrm{ref}})^\alpha +
#' \sqrt{\varepsilon} + 10^{-6} p\,m_i.}
#' Strength-reduces the power term to scalar `tolerance` (`linear`,
#' \eqn{\alpha = 0}), `sqrt(r)` (`tof`, \eqn{\alpha = 1/2}),
#' \code{r * sqrt(r)} (`orbitrap`, \eqn{\alpha = 3/2}), and \code{r * r}
#' (`fticr`, \eqn{\alpha = 2}).
#' Complexity: \eqn{O(N)} when sorted, \eqn{O(N \log N)} otherwise.
#' @noRd
.group_mz_domain <- function(
  mz_raw,
  tolerance = 0,
  ppm = 20,
  timeDomain = FALSE,
  domain_scaling = "tof",
  mz_ref = 100,
  checked = FALSE
) {
  n <- length(mz_raw)
  if (n == 0L) {
    return(integer(0))
  }
  if (!checked && !all(is.finite(mz_raw))) {
    stop("mz_raw must contain only finite values")
  }
  if (n == 1L) {
    return(1L)
  }
  if (!checked) {
    domain_scaling <- match.arg(
      domain_scaling,
      c("tof", "orbitrap", "fticr", "linear", "legacy")
    )
  }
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
  if (domain_scaling != "linear" && any(mz_raw < 0)) {
    stop("`mz_raw` must be non-negative for non-linear scaling.", call. = FALSE)
  }
  ord <- integer()
  if (!checked && is.unsorted(mz_raw)) {
    ord <- order(mz_raw)
    mz_raw <- mz_raw[ord]
  }
  m_left <- mz_raw[-n]
  eps_tol <- sqrt(.Machine$double.eps)
  ppm_term <- m_left * ppm / 1e6
  tol_local <- if (domain_scaling == "linear") {
    tolerance + eps_tol + ppm_term
  } else if (domain_scaling == "tof") {
    tolerance * sqrt(m_left / mz_ref) + eps_tol + ppm_term
  } else if (domain_scaling == "orbitrap") {
    r <- m_left / mz_ref
    tolerance * (r * sqrt(r)) + eps_tol + ppm_term
  } else {
    r <- m_left / mz_ref
    tolerance * (r * r) + eps_tol + ppm_term
  }
  res <- cumsum(c(1L, diff(mz_raw) >= tol_local))
  if (length(ord) > 0L) {
    res[ord] <- res
  }
  res
}
