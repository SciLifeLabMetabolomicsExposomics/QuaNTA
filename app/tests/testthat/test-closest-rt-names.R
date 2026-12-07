# The IS of a compound by name for Closest RT normalization (`proc$is_name_match()`), with names
# as in real data.
#
# Run from the project root: Rscript -e "testthat::test_dir('app/tests/testthat')"

options(box.path = normalizePath(file.path(testthat::test_path(), "..", "..")))
box::use(proc = projlib/proc)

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
