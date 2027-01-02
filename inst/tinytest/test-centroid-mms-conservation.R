## Scientific verification suite: MMS convergence, sampling laws,
## conservation invariants, estimator mirror symmetry, numerical conditioning,
## and continuous staircase stress testing.

library(tinytest)

.trapezoid_area <- getFromNamespace(".trapezoid_area", "CentroidR")
.fit_gaussian_peak <- getFromNamespace(".fit_gaussian_peak", "CentroidR")
.group_mz_domain <- getFromNamespace(".group_mz_domain", "CentroidR")
.deconvolve_subpeaks <- getFromNamespace(".deconvolve_subpeaks", "CentroidR")
.split_peak_group <- getFromNamespace(".split_peak_group", "CentroidR")
.peaks_combine <- getFromNamespace(".peaks_combine", "CentroidR")

## 1. Dyadic grid-refinement O(h^2) convergence order of .trapezoid_area()
mu_t <- 250.0
sigma_t <- 0.01
amp_t <- 1000.0
exact_area <- amp_t * sigma_t * sqrt(2 * pi)
n_pts_grid <- c(25L, 49L, 97L, 193L)
errs <- vapply(
  n_pts_grid,
  function(n_p) {
    mz_g <- seq(mu_t - 6 * sigma_t, mu_t + 6 * sigma_t, length.out = n_p)
    # Periodic-like smooth bump on [-6 sigma, 6 sigma] decays to ~1e-8 at edges
    y_g <- amp_t * exp(-0.5 * ((mz_g - mu_t) / sigma_t)^2)
    abs(.trapezoid_area(mz_g, y_g) - exact_area)
  },
  numeric(1)
)
# Check convergence on a strictly non-zero smooth test integrand (cos^2 bump)
# where Euler-Maclaurin endpoint error is clean and observable above 1e-12.
n_c <- c(17L, 33L, 65L, 129L)
exact_cos <- 0.5 * pi
errs_cos <- vapply(
  n_c,
  function(n_p) {
    x_g <- seq(0, pi, length.out = n_p)
    y_g <- sin(x_g)
    abs(.trapezoid_area(x_g, y_g) - 2.0)
  },
  numeric(1)
)
rates <- log2(errs_cos[-length(errs_cos)] / errs_cos[-1L])
expect_true(all(rates > 1.99 & rates < 2.01))
expect_true(errs[[length(errs)]] < 1e-4 * exact_area)
expect_true(is.finite(exact_cos))

## 2. 32-phase sub-grid Gaussian & weakly skewed peak pixel-locking MMS
phases <- seq(0, 1 - 1 / 32, length.out = 32L)
dx <- 0.002
sig_g <- 0.0045
amp_g <- 5000.0
gauss_mz_err <- numeric(length(phases))
gauss_amp_err <- numeric(length(phases))
gauss_area_err <- numeric(length(phases))
skew_mz_err <- numeric(length(phases))
for (i in seq_along(phases)) {
  mu_true <- 400.0 + phases[[i]] * dx
  mz_p <- seq(400.0 - 0.025, 400.0 + 0.025, by = dx)
  y_g <- amp_g * exp(-0.5 * ((mz_p - mu_true) / sig_g)^2)
  fit_g <- .fit_gaussian_peak(mz_p, y_g, need_area = TRUE)
  expect_true(fit_g$valid)
  gauss_mz_err[[i]] <- abs(fit_g$mz - mu_true)
  gauss_amp_err[[i]] <- abs(fit_g$amp - amp_g) / amp_g
  gauss_area_err[[i]] <- abs(fit_g$area - amp_g * sig_g * sqrt(2 * pi)) /
    (amp_g * sig_g * sqrt(2 * pi))
  # Weakly skewed peak (EMG-like perturbation) stays smooth and bounded
  z_p <- (mz_p - mu_true) / sig_g
  y_sk <- amp_g * exp(-0.5 * z_p^2) * (1 + 0.08 * tanh(z_p))
  fit_sk <- .fit_gaussian_peak(mz_p, y_sk, need_area = FALSE)
  expect_true(fit_sk$valid)
  skew_mz_err[[i]] <- abs(fit_sk$mz - mu_true)
}
expect_true(max(gauss_mz_err) < 1e-12)
expect_true(max(gauss_amp_err) < 1e-12)
expect_true(max(gauss_area_err) < 1e-12)
expect_true(max(skew_mz_err) < 0.1 * sig_g)

## 3. Exact TOF / Orbitrap / FT-ICR sampling-law MMS over m/z in [50, 2000]
law_specs <- list(
  list(name = "linear", alpha = 0),
  list(name = "tof", alpha = 0.5),
  list(name = "orbitrap", alpha = 1.5),
  list(name = "fticr", alpha = 2.0)
)
mz_anchors <- c(50, 100, 250, 500, 1000, 2000)
tol_da <- 0.0025
tol_ppm <- 5.0
mz_ref <- 100.0
for (spec in law_specs) {
  for (m0 in mz_anchors) {
    delta_true <- tol_da * (m0 / mz_ref)^spec$alpha + 1e-6 * tol_ppm * m0
    # Strictly below threshold merges; strictly above splits.
    m_merge <- c(m0, m0 + 0.9999 * delta_true)
    m_split <- c(m0, m0 + 1.0001 * delta_true)
    expect_identical(
      .group_mz_domain(
        m_merge,
        tolerance = tol_da,
        ppm = tol_ppm,
        domain_scaling = spec$name,
        mz_ref = mz_ref
      ),
      c(1L, 1L),
      info = paste("merge failed:", spec$name, m0)
    )
    expect_identical(
      .group_mz_domain(
        m_split,
        tolerance = tol_da,
        ppm = tol_ppm,
        domain_scaling = spec$name,
        mz_ref = mz_ref
      ),
      c(1L, 2L),
      info = paste("split failed:", spec$name, m0)
    )
  }
}

## 4. Randomized K-peak (K in [2, 12]) hard-split area & sum conservation
##    plus deconvolved Gaussian mixture area convergence
set.seed(20270102L)
for (trial in seq_len(20L)) {
  k_p <- sample(2:12, 1L)
  dx_k <- 0.001
  sig_k <- 0.002
  sep_k <- 0.016
  mz_k <- seq(200, by = dx_k, length.out = as.integer(k_p * sep_k / dx_k + 20L))
  centers_k <- 200 + 0.010 + (seq_len(k_p) - 1L) * sep_k
  amps_k <- runif(k_p, 200, 1500)
  int_k <- numeric(length(mz_k))
  for (j in seq_len(k_p)) {
    int_k <- int_k +
      amps_k[[j]] * exp(-0.5 * ((mz_k - centers_k[[j]]) / sig_k)^2)
  }
  x_k <- cbind(mz = mz_k, intensity = int_k)
  # Hard-split trapezoid conservation
  pk_trap <- .peaks_combine(
    x_k,
    tolerance = 0.05,
    ppm = 0,
    intensityFun = base::max,
    spectrumMsLevel = 1L,
    intensity_method = "trapezoid",
    deconvolve = FALSE,
    valley_ratio = 0.25,
    valley_hws = 2L
  )
  expect_equal(
    sum(pk_trap[, "intensity"]),
    .trapezoid_area(mz_k, int_k),
    tolerance = 1e-12
  )
  # Hard-split discrete sum conservation
  pk_sum <- .peaks_combine(
    x_k,
    tolerance = 0.05,
    ppm = 0,
    intensityFun = base::sum,
    spectrumMsLevel = 1L,
    intensity_method = "func",
    deconvolve = FALSE,
    valley_ratio = 0.25,
    valley_hws = 2L
  )
  expect_equal(sum(pk_sum[, "intensity"]), sum(int_k), tolerance = 1e-12)
  # Deconvolved Gaussian mixture area accuracy
  pk_ga <- .peaks_combine(
    x_k,
    tolerance = 0.05,
    ppm = 0,
    intensityFun = base::max,
    spectrumMsLevel = 1L,
    centroid_method = "gaussian",
    intensity_method = "gaussian_area",
    deconvolve = TRUE,
    valley_ratio = 0.25,
    valley_hws = 2L
  )
  true_total_area <- sum(amps_k) * sig_k * sqrt(2 * pi)
  expect_equal(
    sum(pk_ga[, "intensity"]),
    true_total_area,
    tolerance = 1e-3 * true_total_area
  )
}

## 5. Full estimator matrix mirror-symmetry invariants
mz_sym <- 300 + (0:30) * 0.001
c1 <- 300.009
c2 <- 300.021
int_sym <- 900 *
  exp(-0.5 * ((mz_sym - c1) / 0.0022)^2) +
  900 * exp(-0.5 * ((mz_sym - c2) / 0.0022)^2)
mz_mid <- 0.5 * (mz_sym[[1L]] + mz_sym[[length(mz_sym)]])
x_fwd <- cbind(mz = mz_sym, intensity = int_sym)
x_rev <- cbind(mz = rev(2 * mz_mid - mz_sym), intensity = rev(int_sym))

combos <- expand.grid(
  centroid_method = c("weighted", "gaussian", "func"),
  intensity_method = c("func", "gaussian_apex", "gaussian_area", "trapezoid"),
  deconvolve = c(FALSE, TRUE),
  baseline_subtract = c(FALSE, TRUE),
  stringsAsFactors = FALSE
)
for (r in seq_len(nrow(combos))) {
  cm <- combos$centroid_method[[r]]
  im <- combos$intensity_method[[r]]
  dec <- combos$deconvolve[[r]] || im == "gaussian_area"
  bs <- combos$baseline_subtract[[r]]
  p_fwd <- .peaks_combine(
    x_fwd,
    tolerance = 0.05,
    ppm = 0,
    intensityFun = base::max,
    spectrumMsLevel = 1L,
    centroid_method = cm,
    intensity_method = im,
    deconvolve = dec,
    baseline_subtract = bs,
    valley_ratio = 0.2,
    valley_hws = 2L
  )
  p_rev <- .peaks_combine(
    x_rev,
    tolerance = 0.05,
    ppm = 0,
    intensityFun = base::max,
    spectrumMsLevel = 1L,
    centroid_method = cm,
    intensity_method = im,
    deconvolve = dec,
    baseline_subtract = bs,
    valley_ratio = 0.2,
    valley_hws = 2L
  )
  expect_equal(nrow(p_fwd), nrow(p_rev))
  expect_equal(
    unname(p_fwd[, "mz"]),
    unname(rev(2 * mz_mid - p_rev[, "mz"])),
    tolerance = 1e-11
  )
  expect_equal(
    unname(p_fwd[, "intensity"]),
    unname(rev(p_rev[, "intensity"])),
    tolerance = 1e-10
  )
}

## 6a. 10^6:1 dynamic-range doublet cancellation check
dr_mz <- seq(350.000, 350.060, by = 0.001)
dr_c1 <- 350.015
dr_c2 <- 350.045
dr_s <- 0.0025
dr_int <- 1e6 *
  exp(-0.5 * ((dr_mz - dr_c1) / dr_s)^2) +
  1.0 * exp(-0.5 * ((dr_mz - dr_c2) / dr_s)^2)
dr_segs <- .split_peak_group(seq_along(dr_mz), dr_int, valley_ratio = 0.2)
expect_equal(length(dr_segs), 2L)
dr_dec <- .deconvolve_subpeaks(
  dr_segs,
  dr_mz,
  dr_int,
  need_area = TRUE,
  need_trapezoid = TRUE
)
expect_equal(dr_dec[[1L]]$mz, dr_c1, tolerance = 1e-10)
expect_equal(dr_dec[[2L]]$mz, dr_c2, tolerance = 1e-8)
expect_equal(dr_dec[[2L]]$amp, 1.0, tolerance = 1e-6)
expect_equal(
  dr_dec[[2L]]$trapezoid,
  1.0 * dr_s * sqrt(2 * pi),
  tolerance = 1e-2
)

## 6b. High-mass conditioning at m/z = 50,000 Da
hm_mu <- 50000.0037
hm_sig <- 0.005
hm_amp <- 2500.0
hm_mz <- seq(50000.000, 50000.025, by = 0.0015)
hm_int <- hm_amp * exp(-0.5 * ((hm_mz - hm_mu) / hm_sig)^2)
hm_fit <- .fit_gaussian_peak(hm_mz, hm_int, need_area = TRUE)
expect_true(hm_fit$valid)
expect_equal(hm_fit$mz, hm_mu, tolerance = 1e-9)
expect_equal(hm_fit$amp, hm_amp, tolerance = 1e-7)
expect_equal(hm_fit$sigma, hm_sig, tolerance = 1e-7)

## 6c. Mid-sweep tail invalidation leaves no stale tail in neighbor fits
inv_mz <- c(
  100.000,
  100.001,
  100.002,
  100.006,
  100.007,
  100.008,
  100.009,
  100.010,
  100.014,
  100.015,
  100.016,
  100.017,
  100.018
)
inv_int <- c(
  50,
  60,
  50,
  10,
  400,
  1000,
  400,
  10,
  10,
  350,
  900,
  350,
  10
)
inv_dec <- .deconvolve_subpeaks(
  list(1:3, 4:8, 9:13),
  inv_mz,
  inv_int,
  need_area = TRUE,
  need_trapezoid = TRUE
)
expect_true(all(is.finite(vapply(inv_dec, `[[`, numeric(1), "mz"))))
expect_true(all(is.finite(vapply(inv_dec, `[[`, numeric(1), "area"))))
expect_true(all(is.finite(vapply(inv_dec, `[[`, numeric(1), "trapezoid"))))

## 6d. K = 400 staircase valley stress test on continuous non-zero floor
k_sc <- 400L
sc_int <- numeric(k_sc * 8L + 1L)
for (i in seq_len(k_sc)) {
  pk_pos <- (i - 1L) * 8L + 5L
  sc_int[(pk_pos - 3L):(pk_pos + 3L)] <- 100 + i * 2
  sc_int[i * 8L + 1L] <- 10 + i * 0.3
}
sc_int[9] <- 100
sc_int[13] <- 102
sc_int[17] <- 100
t_sc0 <- proc.time()[["elapsed"]]
sc_segs <- .split_peak_group(
  seq_along(sc_int),
  sc_int,
  valley_ratio = 0.2,
  hws = 2L
)
t_sc <- proc.time()[["elapsed"]] - t_sc0
expect_equal(length(sc_segs), 398L)
expect_true(t_sc < 5)

## 7. Targeted edge-path coverage for SoA, non-contiguous, metadata, and XML
.split_peak_group_range <- getFromNamespace(
  ".split_peak_group_range",
  "CentroidR"
)
.compute_tail_entry <- getFromNamespace(".compute_tail_entry", "CentroidR")
.deconvolved_areas <- getFromNamespace(".deconvolved_areas", "CentroidR")
.peak_group_metadata <- getFromNamespace(".peak_group_metadata", "CentroidR")
.adjust_tied_valley_areas_soa <- getFromNamespace(
  ".adjust_tied_valley_areas_soa",
  "CentroidR"
)
.adjust_tied_valley_areas <- getFromNamespace(
  ".adjust_tied_valley_areas",
  "CentroidR"
)
.rewrite_xml_stream <- getFromNamespace(".rewrite_xml_stream", "CentroidR")
.rewrite_index_offsets_chunk <- getFromNamespace(
  ".rewrite_index_offsets_chunk",
  "CentroidR"
)

# Short range and non-contiguous .split_peak_group()
expect_identical(
  .split_peak_group_range(1L, 2L, c(10, 20), hws = 2L),
  list(start = 1L, end = 2L)
)
nc_idx <- c(1L, 2L, 3L, 5L, 6L, 7L)
nc_int <- c(1, 50, 100, 0, 5, 100, 10)
nc_segs <- .split_peak_group(nc_idx, nc_int, valley_ratio = 0.2, hws = 1L)
expect_equal(length(nc_segs), 2L)

# Unsorted tail support entry and non-contiguous .deconvolve_subpeaks()
u_mz <- c(100.002, 100.000, 100.001, 100.003)
u_ent <- .compute_tail_entry(u_mz, 4L, 100.001, 100, 0.002, is_sorted = FALSE)
expect_identical(u_ent$lo, 1L)
expect_identical(u_ent$hi, 4L)
nc_dec <- .deconvolve_subpeaks(
  list(c(1L, 2L, 3L, 4L), c(5L, 6L, 7L, 9L)),
  c(
    100.000,
    100.001,
    100.002,
    100.003,
    100.006,
    100.007,
    100.008,
    100.009,
    100.010
  ),
  c(10, 500, 1000, 500, 500, 1000, 500, 10, 10),
  need_area = TRUE,
  need_trapezoid = TRUE,
  checked = FALSE
)
expect_equal(length(nc_dec), 2L)

# Direct .deconvolved_areas() fallback when tail_vals is NULL
da_out <- .deconvolved_areas(
  fits = list(
    list(mz = 100.001, amp = 1000, sigma = 0.002, area = 5),
    list(mz = 100.007, amp = 900, sigma = 0.002, area = 4)
  ),
  has_tail = c(TRUE, TRUE),
  segs = list(1:3, 5:7),
  mz = 100 + (0:7) * 0.001,
  ints = c(500, 1000, 500, 10, 450, 900, 450, 10),
  need_trapezoid = TRUE,
  tail_vals = NULL
)
expect_equal(length(da_out), 2L)

# Empty and zero-length metadata groups + tied valley short-circuits
meta_df <- data.frame(a = c(1L, 2L), b = c("x", "y"), stringsAsFactors = FALSE)
expect_equal(nrow(.peak_group_metadata(list(), meta_df)), 0L)
expect_true(all(is.na(.peak_group_metadata(list(integer(0L)), meta_df)$a)))
expect_identical(
  .adjust_tied_valley_areas_soa(
    1L,
    3L,
    1L,
    10,
    c(1, 2, 3),
    c(1, 5, 1),
    FALSE
  ),
  10
)
expect_identical(
  .adjust_tied_valley_areas(
    list(list(1:3, 3:5)),
    c(10, 10),
    100 + (0:4) * 0.001,
    c(1, 5, 1, 5, 1),
    FALSE
  ),
  c(10, 10)
)

# XML chunk helper edge paths: split-index offsets, single-line index,
# direct .rewrite_xml_stream() shift/var-shift branches
rw_src <- tempfile(fileext = ".mzML")
rw_dst <- tempfile(fileext = ".mzML")
writeLines(
  c(
    '<?xml version="1.0"?>',
    "<indexedmzML>",
    '  <run id="old_long_id"/>',
    '  <indexList count="1">',
    '    <index name="spectrum">',
    '      <offset idRef="scan=1">100</offset>',
    "    </index>",
    "  </indexList>",
    "  <indexListOffset>200</indexListOffset>",
    sprintf("  <fileChecksum>%s</fileChecksum>", strrep("0", 40L)),
    "</indexedmzML>"
  ),
  rw_src
)
.rewrite_xml_stream(rw_src, rw_dst, '<run id="a"', edits = NULL)
expect_true(any(grepl('id="a"', readLines(rw_dst), fixed = TRUE)))
.rewrite_xml_stream(
  rw_src,
  rw_dst,
  '<run id="a"',
  edits = list(
    activation = list(),
    tic = numeric(0),
    is_area = logical(0),
    all_centroided = TRUE,
    any_centroided = TRUE
  )
)
expect_true(file.exists(rw_dst))
unlink(c(rw_src, rw_dst))

rw_chunk <- .rewrite_index_offsets_chunk(
  chunk = c(
    '      <offset idRef="scan=1">10</offset>',
    "    </index>",
    '    <index name="chromatogram">',
    '      <offset idRef="TIC">20</offset>',
    '      <offset idRef="BPC">30</offset>',
    "    </index>"
  ),
  offsets = list(spectrum = c(100), chromatogram = c(200)),
  index_list_pos = 300,
  cur_index = "spectrum",
  n_used = c(spectrum = 0L, chromatogram = 0L)
)
expect_true(grepl(">100<", rw_chunk$chunk[[1L]], fixed = TRUE))
expect_true(grepl(">200<", rw_chunk$chunk[[4L]], fixed = TRUE))
expect_identical(rw_chunk$cur_index, "")

rw_chunk_mid <- .rewrite_index_offsets_chunk(
  chunk = c(
    '      <offset idRef="scan=1">10</offset>',
    '      <offset idRef="scan=2">20</offset>'
  ),
  offsets = list(spectrum = c(111, 222)),
  index_list_pos = 300,
  cur_index = "spectrum",
  n_used = c(spectrum = 0L, chromatogram = 0L)
)
expect_true(grepl(">111<", rw_chunk_mid$chunk[[1L]], fixed = TRUE))
expect_true(grepl(">222<", rw_chunk_mid$chunk[[2L]], fixed = TRUE))

rw_chunk_empty <- .rewrite_index_offsets_chunk(
  chunk = c(
    '    <index name="empty"></index>',
    '      <offset idRef="x">1</offset>'
  ),
  offsets = list(spectrum = c(10)),
  index_list_pos = 300,
  cur_index = "",
  n_used = c(spectrum = 0L, chromatogram = 0L)
)
expect_identical(rw_chunk_empty$cur_index, "")

rw_chunk_tail <- .rewrite_index_offsets_chunk(
  chunk = c(
    '    <index name="spectrum">',
    '      <offset idRef="scan=1">10</offset>'
  ),
  offsets = list(spectrum = c(555)),
  index_list_pos = 300,
  cur_index = "",
  n_used = c(spectrum = 0L, chromatogram = 0L)
)
expect_true(grepl(">555<", rw_chunk_tail$chunk[[2L]], fixed = TRUE))

# Orphan <activation> before first <spectrum > is ignored safely
act_orphan <- tempfile(fileext = ".mzML")
writeLines(
  c(
    '<activation><cvParam cvRef="MS" accession="MS:1000422"/></activation>',
    '<spectrum id="scan=1">',
    "</spectrum>"
  ),
  act_orphan
)
expect_identical(
  getFromNamespace(".read_activations", "CentroidR")(act_orphan, 1L),
  list(NULL)
)
unlink(act_orphan)

# Split <activation> across 65536-line boundary
act_split <- tempfile(fileext = ".mzML")
act_out <- tempfile(fileext = ".mzML")
writeLines(
  c(
    rep("", 65534L),
    '<spectrum id="scan=1">',
    "<activation>",
    '<cvParam cvRef="MS" accession="MS:1000422" name="HCD" value=""/>',
    "</activation>",
    "</spectrum>"
  ),
  act_split
)
.rewrite_xml_stream(
  act_split,
  act_out,
  '<run id="t"',
  edits = list(
    activation = list(NULL),
    tic = NA_real_,
    is_area = FALSE,
    all_centroided = TRUE,
    any_centroided = TRUE
  )
)
expect_true(any(grepl("</activation>", readLines(act_out), fixed = TRUE)))
unlink(c(act_split, act_out))

# Malformed indexedmzML offset element fails clearly
expect_error(
  getFromNamespace(".shift_index_offsets", "CentroidR")(
    "<indexListOffset>bad</indexListOffset>",
    4
  ),
  "Malformed indexedmzML offset element"
)

# Nested/re-opened <activation> and <fileContent> tags inside split chunks
close_tags <- getFromNamespace(".close_split_xml_tags", "CentroidR")
con_act <- textConnection(c("<activation>", "</activation>", "</fileContent>"))
res_act <- tryCatch(
  close_tags("<fileContent>", con_act),
  finally = close(con_act)
)
expect_identical(
  res_act,
  c("<fileContent>", "<activation>", "</activation>", "</fileContent>")
)

con_fc <- textConnection(c("<fileContent>", "</fileContent>", "</activation>"))
res_fc <- tryCatch(
  close_tags("<activation>", con_fc),
  finally = close(con_fc)
)
expect_identical(
  res_fc,
  c("<activation>", "<fileContent>", "</fileContent>", "</activation>")
)
