# The reported values below the LOD / LLOQ: never imputed in blanks and calibration standards, and
# n.d. / n.q. by the signal for a compound without a valid calibration curve in a batch.
#
# Run from the project root: Rscript -e "testthat::test_dir('app/tests/testthat')"

options(box.path = normalizePath(file.path(testthat::test_path(), "..", "..")))
box::use(SumExp, proc = projlib/proc)

# Chemicals in rows, three injections; `rd`: their row_df
batch_se <- function(conc, flag, sig, rd, conc0 = conc) {
  dn <- list(rownames(rd), paste0("s", 1:3))
  m <- function(x) matrix(x, nrow(rd), 3, byrow = TRUE, dimnames = dn)
  SumExp::SumExp(
    conc = m(conc), conc_flag = m(flag), conc_all = m(conc), conc_flag_all = m(flag),
    conc0 = m(conc0), sig = m(sig),
    row_df = rd, col_df = data.frame(row.names = dn[[2]])
  )
}
na_chr <- rep(NA_character_, 3)

test_that("without a valid curve: n.d. / n.q. by the LOD signal of the batch, the LLOQ of the batch or the global one", {
  # c1: no LLOQ in the batch (global 2); c2: LLOQ in the batch (4), no LOD signal (global 20)
  rd <- data.frame(lloq = c(NA, 4), lod_signal = c(10, NA), to_export = FALSE, row.names = c("c1", "c2"))
  se <- batch_se(conc = rep(NA_real_, 6), flag = rep(NA_character_, 6), sig = c(0, 15, 50, 0, 15, 50), rd)
  glob <- SumExp::SumExp(x = matrix(0, 2, 1, dimnames = list(c("c1", "c2"), "g")),
                         row_df = data.frame(lloq = c(2, 8), lod_signal = c(20, 20), row.names = c("c1", "c2")),
                         col_df = data.frame(row.names = "g"))
  out <- proc$fill_not_quantified(se, "sig", glob, exported = character())
  expect_equal(unname(out$se[["conc_flag_all"]][1, ]), c("n.d.", "n.q.", "n.q."))   # Batch LOD signal 10
  expect_equal(unname(out$se[["conc_all"]][1, ]), c(0.5, 1, 1))                       # Global LLOQ 2
  expect_equal(unname(out$se[["conc_flag_all"]][2, ]), c("n.d.", "n.d.", "n.q."))   # Global LOD signal 20
  expect_equal(unname(out$se[["conc_all"]][2, ]), c(1, 1, 2))                         # Batch LLOQ 4
  expect_true(all(is.na(out$se[["conc"]])))   # Not exported in the batch: only the "Full" values
  expect_length(out$no_lloq, 0)
})

test_that("without any LLOQ the values stay empty, with their flags, and the chemical is listed", {
  rd <- data.frame(lloq = NA_real_, lod_signal = 10, to_export = FALSE, row.names = "c1")
  se <- batch_se(conc = NA_real_, flag = NA_character_, sig = c(0, 15, 50), rd)
  out <- proc$fill_not_quantified(se, "sig", NULL, exported = character())
  expect_true(all(is.na(out$se[["conc_all"]])))
  expect_equal(unname(out$se[["conc_flag_all"]][1, ]), c("n.d.", "n.q.", "n.q."))
  expect_equal(out$no_lloq, "c1")
  # Imputation on: no value and no flag (an empty cell); off: n.d. / n.q.
  on <- proc$censor_llox(out$se, "concn", impute = TRUE)
  expect_true(all(is.na(on[["conc_flag_all"]])))
  off <- proc$censor_llox(out$se, "concn", impute = FALSE)
  expect_equal(unname(off[["conc_flag_all"]][1, ]), c("n.d.", "n.q.", "n.q."))
})

test_that("a valid curve: a value without a concentration gets the rule of its signal, also in `conc` when exported", {
  rd <- data.frame(lloq = 1, lod_signal = 10, to_export = TRUE, row.names = "c1")
  se <- batch_se(conc = c(0.25, NA, 3), flag = c("n.d.", NA, NA), sig = c(5, 200, 300), rd)
  out <- proc$fill_not_quantified(se, "sig", NULL, exported = "c1")
  expect_equal(unname(out$se[["conc"]][1, ]), c(0.25, 0.5, 3))
  expect_equal(unname(out$se[["conc_flag"]][1, ]), c("n.d.", "n.q.", NA))
})

test_that("study samples and QCs: replaced with imputation, n.d. / n.q. without", {
  rd <- data.frame(lloq = 1, lod_signal = 10, row.names = "c1")
  se <- batch_se(conc = c(0.25, 0.5, 3), flag = c("n.d.", "n.q.", NA), sig = c(5, 50, 300), rd)
  expect_equal(unname(proc$censor_llox(se, "concn", impute = TRUE)[["conc"]][1, ]), c(0.25, 0.5, 3))
  off <- proc$censor_llox(se, "concn", impute = FALSE)
  expect_equal(unname(off[["conc"]][1, ]), c(NA, NA, 3))
  expect_equal(unname(off[["conc_flag"]][1, ]), c("n.d.", "n.q.", NA))
})

test_that("blanks and calibration standards are never imputed: empty with imputation, n.d. / n.q. without", {
  # Not detected, detected below the LLOQ level, set to the LLOQ (calculated 0.6), measured
  rd <- data.frame(lloq = c(1, 1), lod_signal = c(10, 10), row.names = c("c1", "c2"))
  se <- batch_se(conc = c(0.25, 0.5, 1, 1, 3, 5), flag = c("n.d.", "n.q.", NA, NA, NA, NA),
                 sig = c(5, 50, 200, 200, 300, 500), rd, conc0 = c(0.1, 0.4, 0.6, 1, 3, 5))
  for (part in c("calcurve", "blank")) {
    on <- proc$censor_llox(se, part, impute = TRUE)
    expect_equal(unname(on[["conc_all"]][1, ]), c(NA_real_, NA, NA))
    expect_true(all(is.na(on[["conc_flag_all"]])))
    expect_equal(unname(on[["conc_all"]][2, ]), c(1, 3, 5))   # Measured (one exactly at the LLOQ)
    off <- proc$censor_llox(se, part, impute = FALSE)
    expect_equal(unname(off[["conc_flag"]][1, ]), c("n.d.", "n.q.", "n.q."))
    expect_true(all(is.na(off[["conc"]][1, ])))
    expect_equal(unname(off[["conc"]][2, ]), c(1, 3, 5))
  }
})
