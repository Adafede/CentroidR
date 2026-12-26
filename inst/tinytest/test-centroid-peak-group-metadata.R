## Tests for .peak_group_metadata: aggregating the extra per-peak columns that
## travel alongside m/z and intensity when profile peaks are combined.
##
## A column that is constant within a peak group keeps its value; a column that
## varies within the group becomes a typed missing value so the metadata block
## preserves every column's original class and factor levels.

library(tinytest)

## Shared test helpers and logger reset; see helper-logging.R.
source(
  if (file.exists("helper-logging.R")) {
    "helper-logging.R"
  } else {
    "inst/tinytest/helper-logging.R"
  }
)

.peak_group_metadata <- getFromNamespace(".peak_group_metadata", "CentroidR")

## Constant columns keep their values and types
meta <- data.frame(
  charge = c(1L, 1L, 2L, 2L),
  adduct = c("H+", "H+", "K+", "K+"),
  stringsAsFactors = FALSE
)
out <- .peak_group_metadata(list(1:2, 3:4), meta)
expect_true(is.data.frame(out))
expect_equal(nrow(out), 2L)
expect_equal(colnames(out), c("charge", "adduct"))
expect_identical(out$charge, c(1L, 2L))
expect_identical(out$adduct, c("H+", "K+"))

## Varying columns become typed NA preserving original column classes
varying <- data.frame(
  charge = c(1L, 2L, 2L, 3L),
  adduct = c("H+", "Na+", "K+", "K+"),
  label = factor(c("a", "b", "b", "c")),
  stringsAsFactors = FALSE
)
vary_out <- .peak_group_metadata(list(1:2, 3:4), varying)
expect_equal(nrow(vary_out), 2L)
expect_identical(vary_out$charge, c(NA_integer_, NA_integer_))
expect_identical(vary_out$adduct, c(NA_character_, "K+"))
expect_true(is.factor(vary_out$label))
expect_identical(levels(vary_out$label), c("a", "b", "c"))
expect_true(is.na(vary_out$label[[1L]]))
expect_true(is.na(vary_out$label[[2L]]))

## Mixed groups keep constant columns independently per group
mixed <- data.frame(
  charge = c(1L, 1L, 2L, 3L),
  adduct = c("H+", "H+", "K+", "K+"),
  stringsAsFactors = FALSE
)
mixed_out <- .peak_group_metadata(list(1:2, 3:4), mixed)
expect_identical(mixed_out$charge, c(1L, NA_integer_))
expect_identical(mixed_out$adduct, c("H+", "K+"))

## Numeric and logical columns preserve types
num <- data.frame(rt = c(1.5, 1.5, 2.5, 2.5), score = c(10, 20, 30, 40))
num_out <- .peak_group_metadata(list(1:2, 3:4), num)
expect_identical(num_out$rt, c(1.5, 2.5))
expect_identical(num_out$score, c(NA_real_, NA_real_))

lgl <- data.frame(isolated = c(TRUE, TRUE, FALSE, FALSE))
expect_identical(
  .peak_group_metadata(list(1:2, 3:4), lgl)$isolated,
  c(TRUE, FALSE)
)
lgl_var <- data.frame(isolated = c(TRUE, FALSE, TRUE, FALSE))
expect_identical(
  .peak_group_metadata(list(1:2, 3:4), lgl_var)$isolated,
  c(NA, NA)
)

## Group count and ordering
many <- .peak_group_metadata(list(1:2, 3:4, 3:4), meta)
expect_equal(nrow(many), 3L)
expect_identical(many$charge, c(1L, 2L, 2L))
expect_identical(many$adduct, c("H+", "K+", "K+"))

single <- .peak_group_metadata(list(1:2), meta)
expect_equal(nrow(single), 1L)
expect_equal(colnames(single), c("charge", "adduct"))
