options(box.path = normalizePath(file.path(testthat::test_path(), "..", "..")))
box::use(input_file = projlib/input_file, msdial = projlib/msdial)

test_that("a semicolon file with decimal commas becomes tab-delimited text with decimal points", {
  dir <- tempfile("input_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  src <- file.path(dir, "upload.tmp")
  writeLines(c(
    ";;Class;A;B",
    ";;File type;Sample;Sample",
    ";;Injection order;1;2",
    ";;Batch ID;1;1",
    "Alignment ID;Metabolite name;Average Rt(min);A;B",
    "0;x;1,25;1234,5;10",
    "1;1,3-dioxane;2,5;0;7,75"
  ), src)
  out_dir <- file.path(dir, "out")
  dir.create(out_dir)

  res <- input_file$prepare(src, "my data.csv", out_dir)
  expect_equal(basename(res$path), "my_data.txt")
  expect_equal(res$label, "my data.csv")
  expect_match(paste(res$notes, collapse = " "), "semicolons.*decimal commas")
  # As the reader sees it (empty fields are written as "", which it reads as empty)
  x <- utils::read.delim(res$path, header = FALSE, colClasses = "character", na.strings = character(0))
  expect_equal(unname(unlist(x[2, ])), c("", "", "File type", "Sample", "Sample"))
  expect_equal(unname(unlist(x[6, ])), c("0", "x", "1.25", "1234.5", "10"))
  expect_equal(unname(unlist(x[7, ])), c("1", "1,3-dioxane", "2.5", "0", "7.75"))   # A name, not a number
  expect_equal(msdial$get_three_section_indices(res$path)[["1st"]], 1:3)
})
