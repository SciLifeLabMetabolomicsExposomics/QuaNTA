# The IS of a compound by name for Closest RT normalization (`proc$is_name_match()`), with names
# as in real data.
#
# Run from the project root: Rscript -e "testthat::test_dir('app/tests/testthat')"

options(box.path = normalizePath(file.path(testthat::test_path(), "..", "..")))
box::use(SumExp, proc = projlib/proc)

is_name <- c("Atrazine-d5_IS", "Atrazine-2-hydroxy-d5_IS_std", "Perfluoro-n-[13C4]butanoic acid _IS_std",
             "Perfluoro-[13C3]-nonanesulfonic Acid_IS_std", "Diphenyl Phosphate-d10_IS_std",
             "Cotinine-13C-d3_IS", "Bisphenol A-13C12_IS_std")
rt_is <- c(10.8, 8.8, 6.8, 12.4, 8.9, 6.2, 11.0)
m <- function(name, rt = 5, pool = rep(TRUE, length(is_name))) {
  i <- proc$is_name_match(name, is_name, rt_is, rt, pool)
  if (is.na(i)) NA_character_ else is_name[i]
}

test_that("a label in brackets or after a hyphen is left out; case does not matter", {
  expect_equal(m("Perfluoro-n-butanoic acid_std"), "Perfluoro-n-[13C4]butanoic acid _IS_std")
  expect_equal(m("Perfluoro-nonanesulfonic acid"), "Perfluoro-[13C3]-nonanesulfonic Acid_IS_std")
  expect_equal(m("Diphenyl phosphate"), "Diphenyl Phosphate-d10_IS_std")
  expect_equal(m("Cotinine"), "Cotinine-13C-d3_IS")
  expect_equal(m("Bisphenol A_std"), "Bisphenol A-13C12_IS_std")
})

test_that("an exact match wins over one that only contains the name", {
  # "Atrazine" is in both; "Atrazine-d5" is Atrazine itself
  expect_equal(m("Atrazine", rt = 8.8), "Atrazine-d5_IS")
  expect_equal(m("Atrazine-2-hydroxy_std"), "Atrazine-2-hydroxy-d5_IS_std")
})

test_that("a branched isomer without its own IS gets the IS of the compound without \"_branched\"", {
  expect_equal(m("Perfluoro-n-butanoic acid_branched"), "Perfluoro-n-[13C4]butanoic acid _IS_std")
  expect_equal(m("Perfluoro-n-butanoic acid_branch_std"), "Perfluoro-n-[13C4]butanoic acid _IS_std")
  expect_true(is.na(m("Caffeine_branched")))
})

test_that("several matches: the closest in RT; no match or not in the pool: none", {
  expect_equal(m("phosph", rt = 9), "Diphenyl Phosphate-d10_IS_std")
  expect_true(is.na(m("Caffeine")))
  expect_true(is.na(m("Atrazine", pool = !grepl("^Atrazine", is_name))))
  expect_true(is.na(m("")))
})

test_that("a name matches only within its compound group, or between ungrouped ones", {
  rd <- data.frame(
    feature_name = c("PFBA-13C4", "Atrazine-d5", "Cotinine-d3", "PFBA", "Atrazine", "Cotinine", "Atrazine"),
    .rt = c(6, 10, 3, 6.1, 9.9, 9, 3),
    .std_type = c("IS\\PFAS", "IS", "IS\\NIC", "Quant\\PFAS", "Quant\\PFAS", "Quant", "Quant"),
    row.names = paste0("f", 1:7)
  )
  se <- SumExp::SumExp(raw = matrix(1, 7, 2, dimnames = list(rownames(rd), c("s1", "s2"))), row_df = rd,
                       col_df = data.frame(batch_id = c("1", "1"), row.names = c("s1", "s2")))
  out <- suppressWarnings(proc$get_data_of_closest_istd(se, se[1:3, ], "raw", verbose = FALSE))
  expect_equal(out$feat_nm[4:7], c("PFBA-13C4", "PFBA-13C4", "Atrazine-d5", "Atrazine-d5"))
  expect_equal(out$how[4:7], c("Name match in group PFAS", "Closest RT in group PFAS", "Closest RT", "Name match"))
})
