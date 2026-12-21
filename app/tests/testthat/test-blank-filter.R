options(box.path = normalizePath(file.path(testthat::test_path(), "..", "..")))
box::use(SumExp, proc = projlib/proc)

test_that("the blank filter keeps features above factor x the blank mean, in the study samples only", {
  cd <- data.frame(.ctrl_cat = c("Blank", "Blank", "", "", "QC"), row.names = c("b1", "b2", "s1", "s2", "qc"))
  m <- rbind(
    keep     = c(10, 10, 100, 20, 0),      # Max 100 / blank 10 = 10
    removed  = c(10, 10, 30, 20, 1000),    # Max 3: the high QC does not count
    blank0   = c(0, 0, 5, 0, 0),           # Blank mean 0 with a signal: Inf, kept
    allzero  = c(0, 0, 0, 0, 0),           # No signal at all: NaN, removed
    max_only = c(10, 10, 90, 10, 0)        # Max 9 (kept), mean 5 (not above 5: removed)
  )
  colnames(m) <- rownames(cd)
  se <- SumExp::SumExp(x = m, col_df = cd, row_df = data.frame(feature_name = rownames(m), row.names = rownames(m)))

  capture.output(res <- proc$filter_by_blank(se, "x", factor = 5, stat = "max"))   # Quiet: its count line
  kept <- !is.na(res[["x"]][, "s1"])
  expect_equal(kept, c(keep = TRUE, removed = FALSE, blank0 = TRUE, allzero = FALSE, max_only = TRUE))
  expect_equal(SumExp::row_df(res)$blank_filtered, unname(kept))
  expect_true(all(is.na(res[["x"]]["removed", ])))   # A removed feature has no values left

  capture.output(res_mean <- proc$filter_by_blank(se, "x", factor = 5, stat = "mean"))
  expect_true(all(is.na(res_mean[["x"]]["max_only", ])))
  expect_false(is.na(res_mean[["x"]]["keep", "s1"]))   # Mean 60 / 10 = 6
})
