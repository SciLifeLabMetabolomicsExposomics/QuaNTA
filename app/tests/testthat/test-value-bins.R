# The histogram of all intensities (2.6): the linear scale ends at the 99th percentile when a few
# values are very high (projlib/show.R, `value_distribution_bins()`)
box::use(show = projlib/show)

test_that("the linear bins end at the 99th percentile, the rest counted above it", {
  set.seed(1)
  m <- matrix(c(rep(0, 500), 10^stats::rnorm(9399, 6, 1), 3e10), ncol = 99)   # Zeros, log-normal, one huge value
  d <- show$value_distribution_bins(m)
  q <- stats::quantile(m, 0.99, names = FALSE)
  expect_false(is.null(d$lin$cap))
  expect_gte(d$lin$cap, q)
  expect_lt(d$lin$cap, q * 1.02)   # The fine log bins: within about 1%
  expect_equal(sum(d$lin$counts) + d$lin$over, length(m))
  expect_lte(d$lin$over, 0.01 * length(m))
  expect_equal(sum(d$log$counts), sum(m > 0))
  expect_s3_class(show$plotly_value_distribution(d), "plotly")
})

test_that("without very high values the linear bins cover the full range", {
  d <- show$value_distribution_bins(matrix(1:100, 10))
  expect_null(d$lin$cap)
  expect_equal(sum(d$lin$counts), 100)
})
