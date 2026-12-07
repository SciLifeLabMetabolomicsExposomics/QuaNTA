# ------------------------------------------------------------------------------------------- #
# Functions to read and write MS-DIAL raw/processed data
# ------------------------------------------------------------------------------------------- #

box::use(
  io = ./check_io_exist,
  util = ./msdial_utils
)


# -----  PROJECT PARAMETERS  ---------------------------------------------------

#' Find the `userin` has the required inputs
#'
#' @param userin A list of user input 
#' @param ... The required parameters in a character vector
#'
#' @returns TRUE if all required inputs are provided
.stop_unless_has_required_inputs <- function(userin, ...) {
  for (p in c(...)) {
    if (is.null(userin[[p]])) stop(paste(p, "is required, but not provided."))
  } 
  invisible(TRUE)
}

#' Get the required input from the user
#'
#' @param ... The required parameters in a character vector
#' @returns A list of user input
#' @export
get_user_input <- function(..., params_file = Sys.getenv("QUANTA_PARAMS_FILE", unset = "params.yml")) {
  if (!file.exists(params_file)) stop("Parameter file not found: ", params_file)
  userin <- yaml::read_yaml(params_file)
  .stop_unless_has_required_inputs(userin, ...)
  userin
}

#' Get the file name of the parsed data
#' 
#' The file name has the same name as the `input_file` in the `user_inputs` with a `suffix`
#' and `.rds` added to it on the directory `intermediate_dir`.
#'
#' @param user_inputs A list of user inputs including `input_file` and `intermediate_dir`.
#' @param suffix A suffix to add to the file name to distinguish between data at different
#'   stages, such as raw and processed data.
#'
#' @returns A text string of the file name
#' @export
get_raw_data_file_name <- function(user_inputs, suffix = "") {
  .stop_unless_has_required_inputs(user_inputs, "input_file", "intermediate_dir")
  file <- user_inputs$input_file
  dir <- io$mkdir_if_not_exist(user_inputs$intermediate_dir)
  # Expected output file name from `read-msdial.R`
  path <- file.path(dir, basename(file)) |> 
    tools::file_path_sans_ext(compression = TRUE)
  paste0(path, suffix, ".rds")
}

#' Read the parsed MS-DIAL data
#'
#' @param user_inputs A list of user inputs including `input_file` and `intermediate_dir`.
#'
#' @returns A [`SumExp::SumExp`] object
#' @export
read_parsed_msdial_data <- function(user_inputs) {
  sumexp_file <- get_raw_data_file_name(user_inputs, suffix = "")
  stopifnot("Run `read-msdial.R first" = file.exists(sumexp_file))
  # Load the parsed data
  sumexp <- readRDS(sumexp_file)
  # Confirm the input file is the same as the one used in the parsing
  m5_f <- digest::digest(user_inputs$input_file, algo = "md5", file = TRUE)
  m5_se <- SumExp::metadata(sumexp)$file_md5    # Saved by `read-msdial.R`
  if (m5_f != m5_se) {
    stop("The input file is different from the one used in the parsing.",
         "Please re-run `read-msdial.R` first.")
  }
  sumexp
}

#' The read data without the peak areas: features, samples and metadata for the app and the reports
#'
#' The matrix is a placeholder (see `util$without_values()`); the peak areas of the volumetric IS
#' are in `metadata(se)$vis_raw`. Data read by older versions: the full data.
#'
#' @param user_inputs A list of user inputs including `input_file` and `intermediate_dir`.
#' @returns A [`SumExp::SumExp`] object
#' @export
read_parsed_data_info <- function(user_inputs) {
  f <- get_raw_data_file_name(user_inputs, suffix = "info")
  if (!file.exists(f)) return(read_parsed_msdial_data(user_inputs))
  readRDS(f)
}

#' File of a matrix of all features, one per data version (`process.R` writes them one at a time)
#'
#' @param user_inputs A list of user inputs including `input_file` and `intermediate_dir`.
#' @param kind "norm" (normalized, all features) or "blk" (blank-subtracted, without the IS)
#' @param mat_id The matrix ID, e.g. "loess_norm" or "loess_norm_blk"
#' @export
full_matrix_file <- function(user_inputs, kind, mat_id) {
  get_raw_data_file_name(user_inputs, suffix = paste0(kind, "_", mat_id))
}

#' The normalized values of all features of one data version
#'
#' @param user_inputs A list of user inputs including `input_file` and `intermediate_dir`.
#' @param tr The `to_report` list of `process.R`
#' @param mat_id The matrix ID, e.g. "loess_norm"
#' @param keep `NULL`, or a function of the `row_df` that gives the features to keep
#' @returns A [`SumExp::SumExp`] object with this one matrix
#' @export
read_full_normalized <- function(user_inputs, tr, mat_id, keep = NULL) {
  fd <- tr[["full data"]]
  .full_sumexp(readRDS(full_matrix_file(user_inputs, "norm", mat_id)), mat_id, fd$norm_rows, fd$norm_cols, fd$metadata, keep)
}

#' The blank-subtracted values of all features but the IS of one data version (blanks left out)
#'
#' @param user_inputs A list of user inputs including `input_file` and `intermediate_dir`.
#' @param tr The `to_report` list of `process.R`
#' @param blk_mat_id The matrix ID, e.g. "loess_norm_blk"
#' @param keep `NULL`, or a function of the `row_df` that gives the features to keep
#' @param with_blanks `TRUE`: the blanks are added, with their normalized values (not
#'   blank-subtracted; the features removed from the blank-subtracted table are `NA` for them too)
#' @returns A [`SumExp::SumExp`] object with this one matrix, the samples ordered by batch
#' @export
read_full_blank_subtracted <- function(user_inputs, tr, blk_mat_id, keep = NULL, with_blanks = FALSE) {
  fd <- tr[["full data"]]
  m <- readRDS(full_matrix_file(user_inputs, "blk", blk_mat_id))
  cols <- fd$blk_cols
  is_blank <- fd$norm_cols[[".ctrl_cat"]] %in% "Blank"
  if (with_blanks && any(is_blank)) {
    n <- readRDS(full_matrix_file(user_inputs, "norm", sub("_blk$", "", blk_mat_id)))
    b <- n[rownames(m), is_blank, drop = FALSE]
    rm(n)
    b[rowSums(!is.na(m)) == 0, ] <- NA   # Removed from the blank-subtracted table
    m <- cbind(m, b) |> labelled::copy_labels_from(m)
    # The columns of the blank-subtracted samples (some are added by the processing: `NA` for the
    # blanks)
    bc <- fd$norm_cols[is_blank, intersect(names(cols), names(fd$norm_cols)), drop = FALSE]
    for (nm in setdiff(names(cols), names(bc))) bc[[nm]] <- cols[[nm]][NA_integer_][seq_len(nrow(bc))]
    cols <- rbind(cols, bc[, names(cols), drop = FALSE])
    rm(b)
  }
  se <- .full_sumexp(m, blk_mat_id, fd$blk_rows, cols, fd$metadata, keep)
  rm(m)
  o <- unlist(split(seq_len(ncol(se)), as.factor(as.character(SumExp::col_df(se)$batch_id))), use.names = FALSE)
  if (is.unsorted(o)) se[, o] else se
}

#' Split the result of [read_full_blank_subtracted()] by batch
#' @param se A [`SumExp::SumExp`] object
#' @returns A list of [`SumExp::SumExp`] objects, by batch ID
#' @export
split_by_batch <- function(se) SumExp::split_columns(se, as.character(SumExp::col_df(se)$batch_id))

.full_sumexp <- function(m, mat_id, row_df, col_df, metadata, keep) {
  if (!is.null(keep)) {
    i <- keep(row_df)
    m <- m[i, , drop = FALSE] |> labelled::copy_labels_from(m)
    row_df <- row_df[i, , drop = FALSE]
  }
  do.call(SumExp::SumExp, c(stats::setNames(list(m), mat_id), list(col_df = col_df, row_df = row_df, metadata = metadata)))
}


# -----  READ MS-DIAL FILES  ---------------------------------------------------

#' Identify three column sections in a MS-DIAL output file
#' 
#' MS-DIAL output files have three sections in columns. Information about "features",
#' "samples", and "group-wise summary" are stored in these sections. The 2nd section is
#' identified by the columns that have no NA values in the second row.
#' 
#' @param msdial_file Path to the MS-DIAL output file
#' 
#' @returns A list of three column indices
#' @export
get_three_section_indices <- function(msdial_file) {
  # Read the second (`File type`) line to identify three sections
  file_type_line <- utils::read.delim(
    msdial_file, header = FALSE, nrow = 5L, na.strings = c("NA", "")
  )[2, ]
  i_2nd <- range(which(! is.na(file_type_line)))    # Not NA is the 2nd column sections
  stopifnot(file_type_line[i_2nd[1L]] == "File type")    # As expected
  list(
    "1st" = 1L:i_2nd[1L],
    "2nd" = (i_2nd[1L] + 1L):i_2nd[2L],         # "+ 1L" for the title column of the rows
    "3rd" = (i_2nd[2L] + 1L):length(file_type_line)
  )
}

#' Required feature columns of a MS-DIAL output file
#'
#' Exact, case-sensitive names. A character vector of alternatives means one of them.
#' @export
required_feature_columns <- list(
  "Alignment ID",
  "Metabolite name",
  c("Average Mz", "Quant mass"),
  "Average Rt(min)",
  "Comment"
)

#' Check the feature columns of a MS-DIAL output file
#'
#' Only columns whose names match exactly (including upper/lower case) are used; similar columns,
#' e.g. "Comment_NEW" or "comment", are ignored. Stops with an explanation when a required column
#' is missing or present more than once, so that no other column can be used by mistake. Similar
#' but ignored columns are reported as a message.
#'
#' @param msdial_file Path to the MS-DIAL output file
#' @param indices The indices of the feature columns (the 1st section, see
#'   [get_three_section_indices()])
#' @returns The names of the feature columns, invisibly
#' @export
check_feature_columns <- function(msdial_file, indices) {
  problems <- feature_column_problems(msdial_file, indices)
  if (length(problems) > 0) {
    stop("The feature columns of the MS-DIAL file are not as expected:\n  - ",
         paste(problems, collapse = "\n  - "),
         "\nColumn names must match exactly, including upper/lower case.", call. = FALSE)
  }
  header <- .feature_header(msdial_file, indices)
  ignored <- unique(unlist(lapply(unlist(required_feature_columns), function(r) .similar_to(header, r))))
  if (length(ignored) > 0) {
    message("Note: column(s) ", .quote_names(ignored), " are similar to required columns but not used ",
            "(only exact names are used: ", .quote_names(unlist(required_feature_columns)), ").")
  }
  invisible(header)
}

.feature_header <- function(msdial_file, indices) {
  header <- strsplit(readLines(msdial_file, n = 5L, warn = FALSE)[5L], "\t", fixed = TRUE)[[1L]]
  gsub('^"|"$', "", trimws(header[indices], whitespace = "[\r\n]"))
}
.similar_to <- function(header, name) {
  header[grepl(tolower(name), tolower(header), fixed = TRUE) & !header %in% unlist(required_feature_columns)]
}
.quote_names <- function(x) paste0('"', x, '"', collapse = ", ")

#' Problems with the required feature columns (see [check_feature_columns()])
#'
#' @inheritParams check_feature_columns
#' @returns A character vector of problems (missing, present more than once), empty if none
#' @export
feature_column_problems <- function(msdial_file, indices) {
  header <- .feature_header(msdial_file, indices)
  similar_to <- function(name) .similar_to(header, name)
  quote <- .quote_names
  problems <- character()
  for (req in required_feature_columns) {
    n_found <- vapply(req, function(r) sum(header == r), integer(1))
    alt <- if (length(req) > 1) paste0(" (or ", quote(req[-1]), ")") else ""
    if (sum(n_found) == 0) {
      similar <- unique(unlist(lapply(req, similar_to)))
      problems <- c(problems, paste0(
        "Missing column ", quote(req[1]), alt, ".",
        if (length(similar) > 0) paste0(" Similar column(s) found but not used: ", quote(similar), ".") else ""
      ))
    } else if (any(n_found > 1)) {
      problems <- c(problems, paste0("Column ", quote(req[n_found > 1]), " is present ", max(n_found),
                                     " times; it must be present exactly once."))
    } else if (sum(n_found > 0) > 1) {
      problems <- c(problems, paste0("Both ", quote(req[n_found > 0]), " are present; keep only one of them."))
    }
  }
  problems
}

#' Feature columns similar to a required column but not used (not the exact name), e.g.
#' "Comment2" or "comment" for "Comment", shown to the user before processing
#'
#' @inheritParams check_feature_columns
#' @returns A tibble of `column` (the name in the file) and `looks_like` (the required column it
#'   resembles: its name contains that name, ignoring upper/lower case)
#' @export
similar_feature_columns <- function(msdial_file, indices) {
  header <- strsplit(readLines(msdial_file, n = 5L, warn = FALSE)[5L], "\t", fixed = TRUE)[[1L]]
  header <- gsub('^"|"$', "", trimws(header[indices], whitespace = "[\r\n]"))
  req <- unlist(required_feature_columns)
  cand <- header[nzchar(header) & !header %in% req]
  looks <- vapply(cand, function(h) {
    hit <- req[vapply(req, function(r) grepl(tolower(r), tolower(h), fixed = TRUE), logical(1))]
    if (length(hit) == 0) NA_character_ else hit[1]
  }, character(1), USE.NAMES = FALSE)
  tibble::tibble(column = cand, looks_like = looks)[!is.na(looks), ]
}

#' Fetch sample information from the first 5 lines
#'
#' @param msdial_file Path to the MS-DIAL output file
#' @param indices The indices of the columns that contain sample information. If it not
#'   provided, the 2nd section identified by `get_three_section_indices` will be used.
#' 
#' @returns A data frame with sample information
#' @export
fetch_sample_info <- function(msdial_file, indices) {
  if (missing(indices)) indices <- get_three_section_indices(msdial_file)[["2nd"]]
  # Read sample information lines (first 5 lines)
  sample_lines <- utils::read.delim(
    msdial_file, 
    header = FALSE,
    nrow = 5L,
    na.strings = c("NA", "")
  )
  header <- sample_lines[, indices[1L] - 1L]
  
  # Extract sample information  
  sinfo <- sample_lines[, indices, drop = FALSE] |> 
    t() |>     # It is provided in rows
    as.data.frame()
  colnames(sinfo) <- header          # There was no header in `sinfo` before
  stopifnot(
    "Deviation from the expected names for samples" =
      identical(
        colnames(sinfo)[-5], 
        c("Class", "File type", "Injection order", "Batch ID")
      )
  )
  colnames(sinfo)[5] <- "sample_name"
  # Syntactically valid names in R of sample names as `sample_id`s in row names
  rownames(sinfo) <- make.names(sinfo$sample_name, unique = TRUE)
  sinfo <- sinfo |> 
    dplyr::select(   # Syntactically valid column names in R
      Class,
      sample_type = "File type",
      injection_order = "Injection order",
      batch_id = "Batch ID",
      sample_name,
    )
  # For plots and tables
  sinfo <- sinfo |> 
    labelled::set_variable_labels(  
      Class = "Class",
      sample_type = "Sample Type",
      injection_order = "Injection Order",
      batch_id = "Batch ID",
      sample_name = "Sample ID",
    )
  sinfo
}

#' Fetch data of the selected columns of a MS-DIAL output file
#' 
#' @param msdial_file Path to the MS-DIAL output file
#' @param indices The indices of the selected columns
#' @param skip The number of lines to skip before reading the data. The default is 4. The data
#'   in MS_DIAL files starts from the 5th line.
#' 
#' @returns A tibble. Comments after a ";" in the `Comment` column are in a new column after it
#'   (see [split_comment()]).
#' @seealso `get_three_section_indices` `fetch_sample_info`
#' @export
fetch_data_of_columns <- function(msdial_file, indices, skip = 4L) {
  stopifnot(!missing(indices))
  # As text first, then the types as `readr` guesses them: only the selected columns are parsed
  # (`readr::read_tsv()` indexes every cell of the file, also of the columns it skips)
  out <- .fread_columns(msdial_file, indices, skip, colClasses = "character", data.table = FALSE)
  names(out) <- .column_names(msdial_file, indices, skip)
  out <- split_comment(out)
  info <- attr(out, "comments2")
  out <- readr::type_convert(tibble::as_tibble(out), col_types = readr::cols(), guess_integer = FALSE, na = c("", "NA"))
  attr(out, "comments2") <- info
  out
}

#' Comments after a ";" in the `Comment` column, into a new column after it
#'
#' E.g. "Quant; checked by AB" becomes `Comment` "Quant" and `Comments2` "checked by AB" (all after
#' the first ";"). The new column is named "Comments2", or "Comments2_auto" when the file has a
#' column of that name. Only added when a Comment has a ";".
#'
#' @param df A data frame of the feature columns (as text)
#' @returns `df`, with attribute `comments2` = list(column, n) when comments were split
#' @export
split_comment <- function(df) {
  if (!"Comment" %in% names(df)) return(df)
  x <- as.character(df[["Comment"]])
  has <- !is.na(x) & grepl(";", x, fixed = TRUE)
  if (!any(has)) return(df)
  rest <- rep(NA_character_, length(x))
  rest[has] <- trimws(sub("^[^;]*;", "", x[has]))
  x[has] <- trimws(sub(";.*$", "", x[has]))
  x[has & !nzchar(x)] <- NA_character_
  rest[has & !nzchar(rest)] <- NA_character_
  nm <- "Comments2"
  while (nm %in% names(df)) nm <- paste0(nm, "_auto")
  df[["Comment"]] <- x
  i <- match("Comment", names(df))
  new <- stats::setNames(data.frame(rest, stringsAsFactors = FALSE), nm)
  df <- cbind(df[seq_len(i)], new, df[-seq_len(i)])
  attr(df, "comments2") <- list(column = nm, n = sum(has))
  df
}

#' The selected columns of an MS-DIAL file with `data.table::fread()`, without their header
.fread_columns <- function(msdial_file, indices, skip, ...) {
  data.table::fread(msdial_file, skip = skip + 1L, header = FALSE, sep = "\t", select = indices,
                    na.strings = c("", "NA"), showProgress = FALSE, ...)
}

#' The names of the selected columns (made unique, as when the file is read)
.column_names <- function(msdial_file, indices, skip) {
  header <- strsplit(readLines(msdial_file, n = skip + 1L, warn = FALSE)[skip + 1L], "\t", fixed = TRUE)[[1L]]
  header <- gsub("^\"|\"$", "", header)
  header <- c(header, rep("", max(0L, max(indices) - length(header))))
  vctrs::vec_as_names(header, repair = "unique_quiet")[indices]
}

#' Read columns of numbers of a MS-DIAL file into a matrix, without a copy as a table in between
#'
#' @param msdial_file Path to the MS-DIAL output file
#' @param indices Indices of the columns to read
#' @param skip The number of lines before the header
#' @returns A numeric matrix (no row names; the column names of the file). Values that are not
#'   numbers are `NA`.
#' @export
fetch_numeric_matrix <- function(msdial_file, indices, skip = 4L) {
  dt <- .fread_columns(msdial_file, indices, skip, integer64 = "double")
  out <- matrix(NA_real_, nrow = nrow(dt), ncol = length(indices),
                dimnames = list(NULL, .column_names(msdial_file, indices, skip)))
  for (j in seq_along(indices)) {
    out[, j] <- as.numeric(dt[[1L]])
    data.table::set(dt, j = 1L, value = NULL)   # Each column is released when it has been copied
    if (j %% 100L == 0L) invisible(gc(FALSE))
  }
  out
}


# -----  EXPORT DATA  ----------------------------------------------------------

#' Maximum number of decimals of concentrations and peak areas in the exported tables
.max_decimals <- 3L
#' Decimals of retention times and m/z values in the exported tables, by column name
.rt_columns <- c("Average Rt(min)", "Target IS (Rt)")
.rt_decimals <- 2L
.mz_columns <- "Average Mz"
.mz_decimals <- 5L

#' Round the retention times and m/z values of a table (columns named as in MS-DIAL files)
.round_rt_mz <- function(df) {
  for (cc in intersect(.rt_columns, names(df))) {
    if (is.numeric(df[[cc]])) df[[cc]] <- round(df[[cc]], .rt_decimals)
  }
  for (cc in intersect(.mz_columns, names(df))) {
    if (is.numeric(df[[cc]])) df[[cc]] <- round(df[[cc]], .mz_decimals)
  }
  df
}

#' Find the number of decimal places for rounding
#'
#' The number of decimal places is determined by the median of the log10 of the absolute
#' values (4 significant digits at the median), at most `.max_decimals`.
.find_rounding_decimal_places <- function(x) {
  x <- abs(x)
  x[x == 0] <- NA
  logx <- log10(x)
  m <- stats::median(logx, na.rm = TRUE)
  if (is.na(m)) return(.max_decimals)
  min(.max_decimals, max(0, -floor(m) + 4))
}

#' Columns of text that hold numbers as numbers
#'
#' MS-DIAL writes "null" for missing values, so that columns such as "Reference RT" are read as
#' text and would be stored as text in Excel. A text column is converted when all its values,
#' apart from missing ones ("", "null", "NA", "NaN", "N/A"), are numbers.
#'
#' @param df A data frame
#' @returns `df` with the converted columns
.numbers_as_numeric <- function(df) {
  df[] <- lapply(df, function(x) {
    if (!is.character(x)) return(x)
    y <- trimws(x)
    y[y %in% c("", "null", "NA", "NaN", "N/A")] <- NA_character_
    num <- suppressWarnings(as.numeric(y))
    if (any(!is.na(y)) && all(is.na(y) | !is.na(num))) num else x
  })
  df
}

#' Get sample information rows
.get_sample_info_rows <- function(sumexp) {
  s_rows <- SumExp::col_df(sumexp) |> 
    dplyr::select(
      "Class" = "Class",
      "Sample Type" = "sample_type",
      "Injection Order" = "injection_order",
      "Batch ID" = "batch_id",
    )
  if ("org_batch_id" %in% names(SumExp::col_df(sumexp))) {  # One batch mode for multiple batches
    s_rows <- s_rows |> 
      dplyr::mutate(
        "Given Batch ID" = SumExp::col_df(sumexp)[["org_batch_id"]],
      )
  }
  if ("blank_source" %in% names(SumExp::col_df(sumexp))) {  # Blank average subtracted
    s_rows <- s_rows |>
      dplyr::mutate("Blank subtracted" = SumExp::col_df(sumexp)[["blank_source"]])
  }
  if ("calibration" %in% names(SumExp::col_df(sumexp))) {  # Calibration used for the batch
    s_rows <- s_rows |>
      dplyr::mutate("Calibration" = SumExp::col_df(sumexp)[["calibration"]])
  }
  # Outlier injections kept (outlier removal off): "Yes (7 of 30 IS)", empty otherwise
  flag <- SumExp::col_df(sumexp)[["is_outlier_flag"]]
  if (!is.null(flag) && any(nzchar(flag))) {
    s_rows <- s_rows |> dplyr::mutate("IS outlier (not removed)" = flag)
  }
  return(t(s_rows))  # Horizontal table
}

#' The names of the injections flagged as outliers but not removed: red bold text
.outlier_style <- function() openxlsx::createStyle(fontColour = "#C00000", textDecoration = "bold")

#' Colour the names of the outlier injections kept (outlier removal off) in the header row
#' @param header_row The row of the sample names
#' @param first_col The column of the first sample
.mark_outlier_columns <- function(wb, sheet, sumexp, header_row, first_col) {
  flag <- SumExp::col_df(sumexp)[["is_outlier_flag"]]
  j <- which(!is.na(flag) & nzchar(flag))
  if (length(j) > 0) {
    openxlsx::addStyle(wb, sheet, .outlier_style(), rows = header_row, cols = first_col - 1L + j,
                       gridExpand = TRUE, stack = TRUE)
  }
  invisible(wb)
}

#' Append exporting table with feature table
#'
#' @param round_values Round the values (`.find_rounding_decimal_places()`); `FALSE` when they are
#'   rounded already (the "Full" sheet: each batch as in its own sheet)
.append_matrix_with_feature_table <- function(sumexp, mat_id, feat_tbl, round_values = TRUE) {
  mat_x <- sumexp[[mat_id]]
  if (round_values) mat_x <- round(mat_x, .find_rounding_decimal_places(mat_x))   # Fewer decimals
  df_x <- tibble::as_tibble(mat_x)
  # Original sample ID
  colnames(df_x) <- SumExp::col_df(sumexp)$sample_name
  df_x |> 
    dplyr::mutate("Alignment ID" = SumExp::row_df(sumexp)$alignment_id, .before = 1) |> 
    dplyr::right_join(feat_tbl, y = _, by = "Alignment ID")
}

#' Write numeric values, sample info and feature data to a worksheet
#'
#' The sample info rows are written first, followed by the feature and numeric data. The column
#' names of the feature data and the sample IDs of the numeric data are written in between the
#' sample info rows and the feature data like original input file.
#'
#' @param wb An openxlsx workbook object
#' @param sheetName The name of the sheet to write to. A new sheet name.
#' @param sumexp A [`SumExp::SumExp`] object
#' @param mat_id The name of the data in `sumexp` (or assay) to be exported
#' @param feat_tbl A data frame of the feature table to be exported. It should have a column
#'   `Alignment ID` that matches the one in `sumexp`.
#'
#' @param round_values As in `.append_matrix_with_feature_table()`
#'
#' @returns The workbook object with the data written to the specified sheet
.write_data_to_new_worksheet <- function(wb, sheetName, sumexp, mat_id, feat_tbl, round_values = TRUE) {
  openxlsx::addWorksheet(wb = wb, sheetName = sheetName)
  .write_data_wb_sheet <- function(..., rowNames = FALSE) {
    openxlsx::writeData(wb = wb, sheet = sheetName, ..., rowNames = rowNames)
  }
  # Write sample info rows
  sinfo <- .get_sample_info_rows(sumexp)
  .write_data_wb_sheet(
    x = sinfo,
    startCol = ncol(feat_tbl),
    colNames = FALSE,    # Column names are given in the middle of rows
    rowNames = TRUE
  )

  # Rows of numbers (e.g. injection order, batch ID) as numbers, not text
  for (ii in seq_len(nrow(sinfo))) {
    row_num <- .numbers_as_numeric(data.frame(x = sinfo[ii, ]))$x
    if (!is.numeric(row_num)) next
    .write_data_wb_sheet(
      x = as.data.frame(t(row_num)),
      startCol = ncol(feat_tbl) + 1L,
      startRow = ii,
      colNames = FALSE
    )
  }

  # Write feature data table; feature information with numbers as numbers
  df_x <- .append_matrix_with_feature_table(sumexp, mat_id, feat_tbl, round_values) |>
    .numbers_as_numeric() |>
    .round_rt_mz()
  .write_data_wb_sheet(
    x = df_x,
    startRow = nrow(sinfo) + 1,
    colNames = TRUE
  )
  .mark_outlier_columns(wb, sheetName, sumexp, header_row = nrow(sinfo) + 1L, first_col = ncol(feat_tbl) + 1L)
  # Concentrations without a value below the LOD / LLOQ: "n.d." / "n.q." (text) in their cells,
  # written per run of neighbouring cells of a chemical (the other cells stay numbers)
  if (mat_id == "conc") {
    flag <- .llox_flag_text(sumexp)
    i_row <- match(SumExp::row_df(sumexp)$alignment_id, df_x$`Alignment ID`) + nrow(sinfo) + 1L
    for (r in which(rowSums(!is.na(flag)) > 0)) {
      js <- which(!is.na(flag[r, ]))
      for (run in split(js, cumsum(c(1L, diff(js) != 1L)))) {
        .write_data_wb_sheet(
          x = as.data.frame(t(unname(flag[r, run]))),
          startCol = ncol(feat_tbl) + run[1L],
          startRow = i_row[r],
          colNames = FALSE
        )
      }
    }
  }
  # R2 always with 3 decimals (numbers formatted "0.000", e.g. 0.950)
  i_r2 <- which(names(df_x) %in% c("R2", "Average R2"))
  if (length(i_r2) > 0 && nrow(df_x) > 0) {
    openxlsx::addStyle(wb, sheetName, openxlsx::createStyle(numFmt = "0.000"),
                       rows = nrow(sinfo) + 1 + seq_len(nrow(df_x)), cols = i_r2,
                       gridExpand = TRUE, stack = TRUE)
  }
  return(wb)
}

#' Numbers of values of the normalized and the blank-subtracted export tables, known before exporting
#'
#' Counted as in [export_data_with_feature_table_xlsx()]: the features without the internal
#' standards, times the injections.
#'
#' @param tr The `to_report` list of `process.R`
#' @returns A named number: `norm_blk`, or `norm` for data processed without blank subtraction
#' @export
export_table_values <- function(tr) {
  fd <- tr[["full data"]]
  n_features <- function(rd) sum(!(util$is_internal_std(rd$.std_type) | rd$.std_type %in% "vIS"))
  out <- c(norm = n_features(fd$norm_rows) * as.numeric(nrow(fd$norm_cols)),
           # With the blanks, which can be exported in it too
           norm_blk = n_features(fd$blk_rows) * as.numeric(nrow(fd$norm_cols)))
  # Several batches: the "Full" sheet of all batches as well
  if (length(unique(as.character(fd$norm_cols$batch_id))) > 1) out <- out * 2
  # Only the table that is exported: blank-subtracted, or normalized without blank subtraction
  out[if (isFALSE(tr$params$blank_subtract)) "norm" else "norm_blk"]
}

#' Write a table as CSV, with the same layout as the worksheet of [.write_data_to_new_worksheet()],
#' a part of the rows at a time
#'
#' @param sumexp A [`SumExp::SumExp`] object (its samples and features; the values only without
#'   `values`)
#' @param mat_id The name of the matrix to write
#' @param feat_tbl The feature table (the same order of features as `sumexp`)
#' @param file The CSV file
#' @param values `NULL`, or a function of row numbers that gives the rounded values of those rows,
#'   in the columns of `sumexp` (the "Full" table: put together from the batches, a part at a time)
.write_large_csv <- function(sumexp, mat_id, feat_tbl, file, values = NULL) {
  feat_tbl <- feat_tbl |> .numbers_as_numeric() |> .round_rt_mz()
  sinfo <- .get_sample_info_rows(sumexp)
  n_feat <- ncol(feat_tbl)
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  csv_line <- function(x) {
    x[is.na(x)] <- ""
    needs <- grepl("[\",\r\n]", x)
    x[needs] <- paste0("\"", gsub("\"", "\"\"", x[needs], fixed = TRUE), "\"")
    writeLines(enc2utf8(paste(x, collapse = ",")), con, useBytes = TRUE)
  }
  # trimws: numbers of a matrix made from a data frame are padded to one width (" 17")
  for (r in seq_len(nrow(sinfo))) csv_line(c(rep("", n_feat - 1L), rownames(sinfo)[r], trimws(sinfo[r, ])))
  sample_names <- as.character(SumExp::col_df(sumexp)$sample_name)
  csv_line(c(names(feat_tbl), sample_names))
  close(con)
  on.exit()
  if (is.null(values)) {
    mat <- sumexp[[mat_id]]
    digits <- .find_rounding_decimal_places(mat)
    values <- function(rows) round(mat[rows, , drop = FALSE], digits)
  }
  n <- nrow(sumexp)
  for (rows in split(seq_len(n), ceiling(seq_len(n) / 2000))) {
    part <- as.data.frame(values(rows), optional = TRUE)
    data.table::fwrite(c(as.list(feat_tbl[rows, , drop = FALSE]), unname(as.list(part))), file, append = TRUE,
                       col.names = FALSE, na = "", scipen = 50L, showProgress = FALSE)
  }
  invisible(file)
}

#' How the injections of the exported tables are chosen and ordered
#'
#' The injection types are "QC", "Samples" (study samples), "Blank" and "CalCurve" (calibration
#' standards); a group of a type is "<type>:<Class>", e.g. "QC:QC1" or "Samples:Control".
#'
#' @param column_order "original": the columns in the order of the input file (`file_order`);
#'   "rearrange": in blocks, in the order of `order` (within a block by batch and injection order)
#' @param order The blocks in their order: injection types, and the groups of the `split` types.
#'   A type of `split` named in `order` stands for its groups not named. Blocks not in `order` come
#'   last. Older names: "grp:<Class>" is "Samples:<Class>".
#' @param keep Whether to keep the QCs, blanks, calibration standards and study samples (named
#'   `QC`, `Blank`, `CalCurve`, `Samples`; a missing one is kept)
#' @param split The injection types shown as a block per group (class) with "rearrange"
#' @param drop_groups Groups left out of the export ("<type>:<Class>")
#' @param file_order The injection names (`sample_name`) in the order of the input file
#' @returns A list for [export_data_with_feature_table_xlsx()] and [export_concentration_xlsx()]
#' @export
export_layout <- function(column_order = c("original", "rearrange"), order = c("QC", "Samples", "Blank", "CalCurve"),
                          keep = c(QC = TRUE, Blank = TRUE, CalCurve = TRUE, Samples = TRUE),
                          split = character(), drop_groups = character(), file_order = NULL) {
  column_order <- match.arg(column_order)
  types <- c("QC", "Blank", "CalCurve", "Samples")
  keep <- keep[types]
  keep[is.na(keep)] <- TRUE   # Not given: kept
  old <- function(x) sub("^grp:", "Samples:", as.character(x))
  list(column_order = column_order, order = old(order), keep = stats::setNames(keep %in% TRUE, types),
       split = intersect(as.character(split), types), drop_groups = old(drop_groups),
       file_order = as.character(file_order))
}

#' The injection type ("QC", "Samples", "Blank", "CalCurve") and the group ("<type>:<Class>") of
#' each injection of `sumexp`
.type_and_group <- function(sumexp) {
  cd <- SumExp::col_df(sumexp)
  cat <- as.character(cd$.ctrl_cat)
  type <- ifelse(is.na(cat) | cat == "", "Samples", cat)
  cls <- as.character(cd$Class)
  cls[is.na(cls)] <- ""
  list(type = type, group = paste0(type, ":", cls))
}

#' The calibration and blank subtraction of the injections as shown, for data of one batch only
#' (rows "Calibration" and "Blank subtracted" of the tables; see [util$calibration_label()])
.label_single_batch <- function(sumexp, n_batches) {
  cd <- SumExp::col_df(sumexp)
  if ("calibration" %in% names(cd)) cd[["calibration"]] <- util$calibration_label(cd[["calibration"]], n_batches)
  if ("blank_source" %in% names(cd)) cd[["blank_source"]] <- util$blank_source_label(cd[["blank_source"]], n_batches)
  SumExp::col_df(sumexp) <- cd
  sumexp
}

#' The injections of `sumexp` that `layout` keeps (from [export_layout()]): of the kept types,
#' without the groups left out
.keep_samples <- function(sumexp, layout) {
  drop <- names(layout$keep)[!layout$keep]
  tg <- .type_and_group(sumexp)
  sumexp[, !(tg$type %in% drop | tg$group %in% layout$drop_groups)]
}

#' The injections of `sumexp` in the order of `layout` (from [export_layout()])
#'
#' - "original": as in the input file (injections not found there after them, by batch and
#'   injection order)
#' - "rearrange": the blocks in the order of `layout$order`, within a block by batch and injection
#'   order
.order_samples <- function(sumexp, layout) {
  batch <- .batch_rank(sumexp)
  inj <- .injection_order(sumexp)
  if (identical(layout$column_order, "original")) {
    pos <- match(as.character(SumExp::col_df(sumexp)$sample_name), layout$file_order)
    return(sumexp[, order(pos, batch, inj)])
  }
  tg <- .type_and_group(sumexp)
  key <- ifelse(tg$type %in% layout$split, tg$group, tg$type)
  rank <- as.numeric(match(key, layout$order))
  # Groups not named: at the place of their type (when named), otherwise last; by name
  miss <- is.na(rank)
  if (any(miss)) {
    extra <- sort(unique(key[miss]))
    at_type <- match(tg$type, layout$order)
    base <- ifelse(is.na(at_type), length(layout$order) + 1, at_type)
    rank[miss] <- (base + match(key, extra) / (length(extra) + 1))[miss]
  }
  sumexp[, order(rank, batch, inj)]
}

#' Batch IDs as sortable numbers ("2" before "10"); the batches of the measurements, also when
#' all batches were processed together (batch `all`: the batch given in the data file)
.batch_rank <- function(sumexp) {
  cd <- SumExp::col_df(sumexp)
  b <- as.character(cd[["batch_id"]])
  if ("org_batch_id" %in% names(cd)) b <- dplyr::coalesce(as.character(cd[["org_batch_id"]]), b)
  match(b, stringr::str_sort(unique(b), numeric = TRUE))
}

#' Injection order as numbers
.injection_order <- function(sumexp) {
  suppressWarnings(as.numeric(as.character(SumExp::col_df(sumexp)[["injection_order"]])))
}

#' Export data with the feature table to a Excel `xlsx` file
#'
#' @param sumexp_lst A [ㅏSumExp::SumExp`] object or a list of such objects.
#'   Each object in the list corresponds to a different batch
#' @param mat_id The name of the data in `sumexp` (or assay) to be exported
#' @param org_feature_table The original feature table provided in the MS-DIAL output file.
#'   Information unsaved during processing will be copied from this table.
#' @param out_file Path to the output file
#' @param is_closest_norm A logical value indicating whether the data is closest internal standard normalized
#' @param max_xlsx_cells Tables with more values are written as CSV only (`Inf`: always Excel)
#' @param layout Which injections are kept and their order, from [export_layout()]
#' @export
export_data_with_feature_table_xlsx <- function(sumexp_lst,
                                                mat_id,
                                                org_feature_table,
                                                out_file,
                                                is_closest_norm = FALSE,
                                                max_xlsx_cells = Inf,
                                                layout = export_layout()) {
  stopifnot(inherits(sumexp_lst, "SumExp") || is.list(sumexp_lst))
  
  #' Prepare feature table for export
  prepare_feature_table <- function(sumexp) {
    rd <- SumExp::row_df(sumexp)
    se_df <- if (is_closest_norm) {
      rd |>
        dplyr::select(`Alignment ID` = alignment_id, `Metabolite name` = feature_name,
                      "Target IS" = closest_istd, "Target IS (Rt)" = closest_istd_rt)
    } else {
      rd |>
        dplyr::select(`Alignment ID` = alignment_id, `Metabolite name` = feature_name)
    }
    feat_tbl <- dplyr::inner_join(org_feature_table, se_df, by = c("Alignment ID", "Metabolite name"))
    stopifnot(identical(feat_tbl$`Alignment ID`, as.vector(se_df$`Alignment ID`))) # as.vector() for rm label
    # The class (quant group) of each quantified compound, after its name
    feat_tbl[["Compound class"]] <- compound_class(rd$.std_type)
    dplyr::relocate(feat_tbl, "Compound class", .after = "Metabolite name")
  }

  # The number of batches of the data (one SumExp with all batches, or one per batch)
  n_batches <- if (inherits(sumexp_lst, "SumExp")) {
    length(unique(as.character(SumExp::col_df(sumexp_lst)$batch_id)))
  } else {
    length(sumexp_lst)
  }
  #' Filter and reorder the samples
  filter_and_reorder_samples <- function(sumexp) {
    .label_single_batch(.order_samples(.keep_samples(sumexp, layout), layout), n_batches)
  }

  # Very large tables: as CSV only (one per worksheet, as the CSV copies of the other tables).
  # Building a workbook takes many times the memory of the values.
  lst <- if (inherits(sumexp_lst, "SumExp")) list(Data = sumexp_lst) else stats::setNames(sumexp_lst, paste("Batch", names(sumexp_lst)))
  # Several batches: also a "Full" sheet of all of them (first), as in the concentration tables
  with_full <- !inherits(sumexp_lst, "SumExp") && length(sumexp_lst) > 1
  n_cells <- sum(vapply(lst, \(se) prod(dim(se)), numeric(1))) * (if (with_full) 2 else 1)
  # The decimals of each batch, as in its own sheet (of the injections kept): the "Full" table has
  # each batch's values as in its sheet
  batch_digits <- function(se) .find_rounding_decimal_places(.keep_samples(se, layout)[[mat_id]])
  if (n_cells > max_xlsx_cells) {
    cat(sprintf("The table has %.1f million values, above the limit for Excel files here: written as CSV (%s).\n",
                n_cells / 1e6, basename(tools::file_path_sans_ext(out_file))))
    csv_of <- function(s) paste0(tools::file_path_sans_ext(out_file), ".", gsub("[^A-Za-z0-9_-]+", "_", s), ".csv")
    for (s in names(lst)) {
      se <- filter_and_reorder_samples(lst[[s]])
      lst[[s]] <- NA      # The copy above is the one to keep
      .write_large_csv(se, mat_id, prepare_feature_table(se), csv_of(s))
      rm(se)
      invisible(gc(FALSE))
    }
    # "Full": all batches, in the order of the layout, written a part of the rows at a time (the
    # batches side by side, never all values twice in memory)
    if (with_full) {
      info <- do.call(cbind, lapply(unname(sumexp_lst), util$without_values))
      info <- filter_and_reorder_samples(info)
      digits <- vapply(sumexp_lst, batch_digits, numeric(1))
      ids <- colnames(info)
      values <- function(rows) {
        part <- do.call(cbind, lapply(names(sumexp_lst), function(b) {
          round(sumexp_lst[[b]][[mat_id]][rows, , drop = FALSE], digits[[b]])
        }))
        part[, ids, drop = FALSE]
      }
      .write_large_csv(info, mat_id, prepare_feature_table(info), csv_of("Full"), values = values)
      invisible(gc(FALSE))
    }
    return(invisible(NULL))
  }

  # Prepare the data table
  if (inherits(sumexp_lst, "SumExp")) {
    se <- filter_and_reorder_samples(sumexp_lst)
    wb <- openxlsx::createWorkbook()
    wb <- .write_data_to_new_worksheet(
      wb = wb, 
      sheetName = "Data", 
      sumexp = se,
      mat_id = mat_id,
      feat_tbl = prepare_feature_table(se)
    )
    openxlsx::saveWorkbook(wb, file = out_file, overwrite = TRUE)
  } else {  # list of SumExp
    wb <- openxlsx::createWorkbook()
    if (with_full) {
      # Each batch's values rounded as in its own sheet (as the "Full" CSV of large tables)
      rounded <- lapply(unname(sumexp_lst), function(se) {
        se[[mat_id]] <- round(se[[mat_id]], batch_digits(se))
        se
      })
      se <- filter_and_reorder_samples(do.call(cbind, rounded))
      rm(rounded)
      wb <- .write_data_to_new_worksheet(wb = wb, sheetName = "Full", sumexp = se, mat_id = mat_id,
                                         feat_tbl = prepare_feature_table(se), round_values = FALSE)
      rm(se)
      invisible(gc(FALSE))
    }
    for (ii in names(sumexp_lst)) {
      se <- filter_and_reorder_samples(sumexp_lst[[ii]])
      wb <- .write_data_to_new_worksheet(
        wb = wb, 
        sheetName = paste("Batch", ii),
        sumexp = se,
        mat_id = mat_id,
        feat_tbl = prepare_feature_table(se)
      )
    }
    openxlsx::saveWorkbook(wb, file = out_file, overwrite = TRUE)
  }
}

#' The class of quantified compounds: their quant group (Comment `Quant\<group>`, e.g. "PFAS"),
#' empty for all other features
#'
#' @param std_type The `.std_type` of the features (the Comment column)
#' @returns A character vector
#' @export
compound_class <- function(std_type) {
  std_type <- as.character(std_type)
  ifelse(!is.na(std_type) & grepl("^Quant\\\\", std_type), sub("^Quant\\\\", "", std_type), "")
}

#' Create a summary table for the chemicals
#'
#' @param sumexp A [`SumExp::SumExp`] object. 
#'  `SumExp::row_df(sumexp)` should have the columns `feature_name`, `lod`, `lloq`, and
#'  `calcurve_model`.
#'
#' @returns A tibble with the summary of the chemical for non-control samples only. The columns
#'   include: `chem_id`, `chem_name`, `lod`, `lloq`, `n_det`, `median`, `mean`, `min`, `max`, 
#'            `best_model`, `model_r2`, `n_conc`
#'
#'
#' @export
tbl_chemical_summary <- function(sumexp) {
  # Study samples only (no QCs, blanks or calibration samples)
  sumexp <- util$extract_ctrl_smpl_cat(sumexp, "")
  # Information about the chemicals
  chemicals <- SumExp::row_df(sumexp) |>
    tibble::as_tibble(rownames = "chem_id") |>
    dplyr::rename(chem_name = "feature_name")
  # Measured values at or above the LLOQ, for the min/median/mean/max (the DF% and Q% counts:
  # `detection_counts()`)
  mat_ge_lloq <- measured_conc(sumexp)

  .skip_all_na <- function(x, fun) {
    if (all(is.na(x))) {
      return(NA_real_)
    } else {
      return(fun(x, na.rm = TRUE))
    }
  }
  # Summary about the concentration ranges
  conc_summary <- chemicals |>
    dplyr::left_join(detection_counts(sumexp), by = "chem_id") |>
    dplyr::mutate(
      median = apply(mat_ge_lloq, 1, .skip_all_na, fun = stats::median),
      mean = apply(mat_ge_lloq, 1, .skip_all_na, fun = mean),
      min = apply(mat_ge_lloq, 1, .skip_all_na, fun = min),
      max = apply(mat_ge_lloq, 1, .skip_all_na, fun = max),
    )
  
  # Write an equation for the calibration curve model
  get_equation <- function(cc_model) {
    num_f <- function(x) {
      format(x, scientific = TRUE, digits = 3)
    }
    e <- environment(cc_model$best_model)
    assign("num_f", num_f, envir = e)   # `e` is not a child of this environment
    if (grepl("^linear", cc_model$best_model_name)) {
      with(e, paste("y =", num_f(b1), "* x +", num_f(b0)))
    } else {
      with(e, paste("y =", num_f(a), "* x^2 +", num_f(b), "* x +", num_f(cc)))
    }
  }
  # Add summary about the calibration curve models
  m_sum <- lapply(conc_summary$calcurve_model, \(m) {
    out <- if (is.na(m)[1L]) {    # "best_model" if exists
      tibble::tibble(
        best_model = NA_character_,
        model_r2 = NA_real_,
        n_conc = NA_integer_,
        eqn = NA_character_,
        slope = NA_real_,
      )
    } else {
      tibble::tibble(
        best_model = m$best_model_name,
        model_r2 = m$R2s[[m$best_model_name]],
        n_conc = m$n_conc,
        eqn = get_equation(m),
        # A linear curve: its slope, unrounded (a quadratic one has none)
        slope = if (grepl("^linear", m$best_model_name)) environment(m$best_model)$b1 else NA_real_,
      )
    }
    stopifnot(nrow(out) == 1)
    out
  }) |>
    dplyr::bind_rows()

  cbind(conc_summary, m_sum) |>
    dplyr::select(-calcurve_model) |>
    dplyr::mutate(
      best_model = stringr::str_replace(best_model, "_div_", "/")
    )
}

#' The numbers of study samples in which each chemical is detected and quantified, for the DF% and
#' Q% (the summary sheet of the export, table 4.2 of the app and the internal report)
#'
#' Of the study samples that are not outliers (by the IS; removed outliers are not in the data),
#' all of them counted (`n_samples`).
#'
#' @param sumexp A [`SumExp::SumExp`] object with the `conc` (and `conc0`) matrices, the signal
#'   matrix of the concentrations and the `lod_signal` and `lloq` per chemical
#' @returns A tibble of `chem_id` (the row names), `n_det` (signal at or above the LOD signal),
#'   `n_quant` (a measured value at or above the LLOQ, not one replaced by the LOD/LLOQ rules) and
#'   `n_samples`
#' @export
detection_counts <- function(sumexp) {
  sumexp <- util$extract_ctrl_smpl_cat(sumexp, "")
  mat_signal <- sumexp[[util$src_mat_id_for_conc(sumexp)]]
  # The flag is a text (e.g. "3 of 12") for an outlier kept (outlier removal off), else empty / NA
  out_flag <- SumExp::col_df(sumexp)[["is_outlier_flag"]]
  counted <- if (is.null(out_flag)) rep(TRUE, ncol(mat_signal)) else is.na(out_flag) | !nzchar(as.character(out_flag))
  lod_signal <- SumExp::row_df(sumexp)$lod_signal
  tibble::tibble(
    chem_id = rownames(mat_signal),
    n_det = rowSums(util$is_detected(mat_signal[, counted, drop = FALSE], lod_signal), na.rm = TRUE),
    n_quant = rowSums(!is.na(measured_conc(sumexp)[, counted, drop = FALSE])),
    n_samples = sum(counted)
  )
}

#' The study samples in which each feature is detected, to find the features detected in none
#' (left out of the exports unless "Keep excluded features"; `process.R`)
#'
#' Of the study samples that are not kept outliers (as [detection_counts()]): a value above 0 and,
#' where the feature has an LOD signal, at or above it. Only the study samples count: a feature
#' with values in QCs or blanks only is detected in none.
#'
#' @param sumexp A [`SumExp::SumExp`] object
#' @param mat_id The matrix of the values (signals)
#' @param lod_signal `NULL` (non-targeted features: a value above 0), or the LOD signal of each
#'   feature (`NA`: a value above 0)
#' @returns A tibble of `id` (the row names), `n_det` and `n_samples`
#' @export
study_detection <- function(sumexp, mat_id, lod_signal = NULL) {
  sumexp <- util$extract_ctrl_smpl_cat(sumexp, "")
  sig <- sumexp[[mat_id]]
  out_flag <- SumExp::col_df(sumexp)[["is_outlier_flag"]]
  counted <- if (is.null(out_flag)) rep(TRUE, ncol(sig)) else is.na(out_flag) | !nzchar(as.character(out_flag))
  sig <- sig[, counted, drop = FALSE]
  det <- sig > 0
  # (A vector of the rows recycles down the columns: each row with its own LOD signal)
  if (!is.null(lod_signal)) det <- det & (is.na(lod_signal) | sig >= lod_signal)
  tibble::tibble(id = rownames(sig), n_det = unname(rowSums(det, na.rm = TRUE)), n_samples = ncol(sig))
}

#' Measured concentrations of the study samples, for the statistics (min, median, mean, max)
#'
#' Values at or above the LLOQ that were not replaced by the LOD/LLOQ rules (unchanged from
#' `conc0`; e.g. a value set to the LLOQ is left out); QCs, blanks and calibration samples are
#' left out.
#'
#' @param sumexp A [`SumExp::SumExp`] object with the `conc` (and `conc0`) matrices and the `lloq`
#'   per chemical
#' @returns A matrix of the study samples: the measured values, otherwise `NA`
#' @export
measured_conc <- function(sumexp) {
  sumexp <- util$extract_ctrl_smpl_cat(sumexp, "")
  mat <- sumexp[["conc"]]
  measured <- if ("conc0" %in% names(sumexp)) mat == sumexp[["conc0"]] else TRUE
  ifelse(mat >= SumExp::row_df(sumexp)$lloq & measured, mat, NA_real_)
}

#' One summary chemical table across batches
.summary_chemical_table <- function(sumexp_lst, is_closest_norm = FALSE) {
  stopifnot(inherits(sumexp_lst, "SumExp") || is.list(sumexp_lst))
  # Summary table for each batch
  chem_col_lst <- lapply(sumexp_lst, \(se) {
    tbl <- tbl_chemical_summary(se)
    dplyr::mutate(
      tbl,
      unit = SumExp::metadata(se)$concentration_unit,  # Add the unit
      # The notes of the batch, as in its sheet
      notes = util$calib_notes_text(util$calib_notes(tbl, batch_view = TRUE))
    )
  })
  # Summary table for all batches
  tbl <- dplyr::bind_rows(chem_col_lst, .id = "Batch")
  # Data processed by older versions have no `src_calcurve` with the concentrations
  if (!"src_calcurve" %in% names(tbl)) tbl$src_calcurve <- NA_character_
  tbl <- tbl |>
    dplyr::summarise(
      alignment_id = alignment_id[1L],
      chem_name = chem_name[1L],
      comp_class = compound_class(.std_type[1L]),
      mz = mz[1L],
      .rt = .rt[1L],
      closest_istd = closest_istd[1L],
      closest_istd_rt = closest_istd_rt[1L],
      unit = unit[1L],
      dplyr::across(c(n_det, n_quant, n_samples), ~ sum(.x, na.rm = TRUE)),
      model_r2 = mean(model_r2, na.rm = TRUE),
      # Calibration curve used per batch, e.g. "1: Batch; 2: Global"
      calib_per_batch = paste0(Batch, ": ", dplyr::coalesce(src_calcurve, "None"), collapse = "; "),
      notes = .notes_by_batch(Batch, notes),
      .by = alignment_id
    ) |>
    dplyr::mutate(
      perc_detf = round(100 * n_det / n_samples, 1),
      n_d_s = paste0("(", n_det, "/", n_samples, ")"),
      n_q_s = paste0("(", n_quant, "/", n_samples, ")"),
      model_r2 = round(model_r2, 3),
    )
  # Average and median over the measured values of all batches together (not of the batches'
  # averages); each batch's values are those of its own calibration
  measured_all <- do.call(cbind, lapply(sumexp_lst, \(se) {
    m <- measured_conc(se)
    rownames(m) <- SumExp::row_df(se)$alignment_id
    m[as.character(tbl$alignment_id), , drop = FALSE]
  }))
  stat <- function(fun) apply(measured_all, 1, \(x) if (all(is.na(x))) NA_real_ else fun(x, na.rm = TRUE))
  tbl$min_all <- round(stat(min), .max_decimals)
  tbl$max_all <- round(stat(max), .max_decimals)
  tbl$mean_all <- round(stat(mean), .max_decimals)
  tbl$median_all <- round(stat(stats::median), .max_decimals)
  # Tidy up the table
  out <- tbl |>
    dplyr::select(
      "Alignment ID" = alignment_id,
      "Chemical" = chem_name,
      "Compound class" = comp_class,
      "Average Mz" = mz,
      "Average Rt(min)" = .rt,
      "DF%" = perc_detf,
      "Samples (d/n)" = n_d_s,
      "Quantified (q/n)" = n_q_s,
      "Concentration" = unit,
      "Min Conc." = min_all,
      "Max Conc." = max_all,
      "Avg. Conc." = mean_all,
      "Median Conc." = median_all,
      "Average R2" = model_r2,
      "Calibration per batch" = calib_per_batch,
      "Notes" = notes,
    )
  if (is_closest_norm) {
    out <- dplyr::bind_cols(
      out,
      dplyr::select(tbl, "Target IS" = closest_istd, "Target IS (Rt)" = closest_istd_rt) 
    )
  }
  out
}

#' The notes of the batches of a chemical as one text: batches with the same note together, e.g.
#' "1, 2: <note> | 3: <other note>"; batches without a note left out
#'
#' @param batch,notes The batch and its notes (one per batch)
.notes_by_batch <- function(batch, notes) {
  ok <- !is.na(notes) & nzchar(notes)
  if (!any(ok)) return("")
  u <- unique(notes[ok])
  paste(vapply(u, \(n) paste0(paste(batch[ok][notes[ok] == n], collapse = ", "), ": ", n), ""),
        collapse = " | ")
}

#' Per-batch summary chemical table
.per_batch_summary_chemical_table <- function(sumexp, is_closest_norm = FALSE) {
  stopifnot(inherits(sumexp, "SumExp"))
  tbl <- tbl_chemical_summary(sumexp) |> 
    dplyr::mutate(
      unit = SumExp::metadata(sumexp)$concentration_unit,  # Add the unit
    ) |>
    dplyr::mutate(      # Tidy up the table
      comp_class = compound_class(.std_type),
      perc_detf = round(100 * n_det / n_samples, 1),
      n_d_s = paste0("(", n_det, "/", n_samples, ")"),
      n_q_s = paste0("(", n_quant, "/", n_samples, ")"),
      model_r2 = round(model_r2, 3),
      dplyr::across(c(lod, lloq, min, max, mean, median), ~ round(.x, .max_decimals)),
    )
  out <- tbl |> 
    dplyr::select(
      "Alignment ID" = alignment_id,
      "Chemical" = chem_name,
      "Compound class" = comp_class,
      "Average Mz" = mz,
      "Average Rt(min)" = .rt,
      "DF%" = perc_detf,
      "Samples (d/n)" = n_d_s,
      "Quantified (q/n)" = n_q_s,
      "Concentration" = unit,
      "LOD" = lod,
      "LLOQ" = lloq,
      "Min Conc." = min,
      "Max Conc." = max,
      "Avg. Conc." = mean,
      "Median Conc." = median,
      "R2" = model_r2,
      "Model" = best_model,
      "Equation" = eqn,
      "N of points" = n_conc,
      "Slope" = slope,   # A number here; made a text (and moved to the end) by `.append_slope()`
    )
  # ULOQ (empty for a quadratic curve without log calibration; none for older processed data)
  if ("uloq" %in% names(tbl)) out <- dplyr::mutate(out, ULOQ = round(tbl$uloq, .max_decimals), .after = "LLOQ")
  if ("src_calcurve" %in% names(tbl)) {   # Calibration curve used: "Batch", "Global" or none
    out[["Calibration"]] <- dplyr::coalesce(tbl$src_calcurve, "None")
  }
  # The notes on the calibration curve in full (icons in the app and the reports)
  out[["Notes"]] <- util$calib_notes_text(util$calib_notes(tbl, batch_view = TRUE))
  if (is_closest_norm) {
    out <- dplyr::bind_cols(
      out,
      dplyr::select(tbl, "Target IS" = closest_istd, "Target IS (Rt)" = closest_istd_rt)
    )
  }
  out
}

#' merge SumExp objects with identical features (rows)
.merge_sumexp_objs_with_identical_features <- function(sumexp_lst) {
  stopifnot(inherits(sumexp_lst, "SumExp") || is.list(sumexp_lst))
  for (ii in seq_along(sumexp_lst)[-1L]) {
    if (! identical(rownames(sumexp_lst[[1L]]), rownames(sumexp_lst[[ii]]))) {
      stop("All `SumExp` objects in `sumexp_lst` must have the same features (rows).",
           "Mismatch found in the ", ii, "-th element.")
    }
  }
  # Prepare
  sumexp_lst <- lapply(sumexp_lst, function(se) {
    # Required by `.append_matrix_with_feature_table`
    SumExp::row_df(se) <- SumExp::row_df(se)[, c("alignment_id"), drop = FALSE]
    methods::validObject(se)
    se
  })
  Reduce(cbind, sumexp_lst)
}

#' Make the column "Slope" a text for reading, as the last column: the slope of a linear curve; a
#' quadratic curve has no single slope, so instead "Capped upper conc: <the concentration of its
#' peak>" (see `proc$quadratic_cap()`), or "No cap" when it bends up
#'
#' @param chem_col The chemical table (`Slope`, numeric, and `Model`), one row per chemical
#' @param cap The `conc_cap` of the chemicals (`NULL`: not known, data processed by older versions)
.append_slope <- function(chem_col, cap = NULL) {
  if (is.null(cap)) cap <- rep(NA_real_, nrow(chem_col))
  slope <- chem_col$Slope
  chem_col$Slope <- NULL
  quad <- grepl("quadratic", chem_col$Model)
  chem_col$Slope <- dplyr::case_when(
    quad & is.finite(cap) ~ paste0("Capped upper conc: ", round(cap, .max_decimals)),
    quad ~ "No cap",
    TRUE ~ as.character(round(slope, .max_decimals))
  )
  chem_col
}

#' Values replaced after calibration by the LOD/LLOQ rules: colour (as in the reports) and meaning
#' per replacement, given as the fraction of the LLOQ. `flag` and `meaning_flag`: the same values
#' when they are not replaced but reported as "n.d." / "n.q." (`--impute_llox` FALSE)
.imputed_styles <- tibble::tribble(
  ~code, ~fill,     ~flag,  ~meaning,                                            ~meaning_flag,
  1/4,   "#FAAFAF", "n.d.", "Not detected (signal below the LOD signal): replaced by LLOQ/4", "n.d.: not detected (signal below the LOD signal), no value",
  1/2,   "#FCEACF", "n.q.", "Detected, not quantified (signal from the LOD signal to below the mean signal of the LLOQ level): replaced by LLOQ/2", "n.q.: not quantified (signal from the LOD signal to below the mean signal of the LLOQ level), no value",
  1,     "#D3EBF2", NA,     "Signal at or above the LLOQ level, concentration below the LLOQ: set to the LLOQ (study samples and QCs)",
                            "Signal at or above the LLOQ level, concentration below the LLOQ: set to the LLOQ (study samples and QCs)",
  # Not replacements: a value above the ULOQ, within a curve not cut at the ULOQ (code
  # `.above_linear`) or extrapolated beyond the curve (code `.extrapolated`)
  -1,    "#E0E0E0", NA,     "Above the ULOQ (the top of the linear range), within the curve (not replaced)",
                            "Above the ULOQ (the top of the linear range), within the curve (not replaced)",
  Inf,   "#9E9E9E", NA,     "Above the highest calibration level of the curve (and its ULOQ, if any): extrapolated (not replaced)",
                            "Above the highest calibration level of the curve (and its ULOQ, if any): extrapolated (not replaced)",
  # A quadratic curve that bends down: at or above its peak (code `.capped`)
  -3,    "#D9CFBF", NA,     "Capped: the signal is at or above the peak of the quadratic curve, so the concentration is that of the peak (\"Capped upper conc\" in the Slope column); the real concentration is higher",
                            "Capped: the signal is at or above the peak of the quadratic curve, so the concentration is that of the peak (\"Capped upper conc\" in the Slope column); the real concentration is higher",
)
.extrapolated <- Inf
.above_linear <- -1
.capped <- -3

#' Whether the values below the LOD / LLOQ were replaced (`TRUE`, also for data processed by older
#' versions) or reported as "n.d." / "n.q."
.llox_imputed <- function(sumexp) !isFALSE(SumExp::metadata(sumexp)$llox_imputed)

#' Matrix of the replaced values: the fraction of the LLOQ (see `.imputed_styles`), 0 if not
#' replaced. Values reported as "n.d." / "n.q." have the code of the replacement they replace.
#'
#' @param sumexp A [`SumExp::SumExp`] object with the `conc` matrix and the `lloq` per chemical
.imputed_codes <- function(sumexp) {
  conc <- sumexp[["conc"]]
  lloq <- SumExp::row_df(sumexp)$lloq
  code <- matrix(0, nrow(conc), ncol(conc), dimnames = dimnames(conc))
  for (f in setdiff(.imputed_styles$code, c(.extrapolated, .above_linear, .capped))) {
    code[!is.na(conc) & !is.na(lloq) & conc == lloq * f] <- f
  }
  as_mat <- function(v) matrix(v, nrow(conc), ncol(conc))
  has <- !is.na(conc)
  # Values above the ULOQ, within the curve up to its highest level (when it was not cut at the
  # ULOQ); values above the highest level of the curve and the ULOQ are extrapolated, also for
  # curves without a ULOQ (quadratic curves)
  rd <- SumExp::row_df(sumexp)
  uloq <- as_mat(if (is.null(rd$uloq)) NA_real_ else rd$uloq)
  top <- pmax(uloq, as_mat(if (is.null(rd$max_c_conc)) NA_real_ else rd$max_c_conc), na.rm = TRUE)
  code[has & !is.na(uloq) & conc > uloq] <- .above_linear
  code[has & !is.na(top) & conc > top] <- .extrapolated
  # At or above the peak of a quadratic curve that bends down: capped (`proc$quadratic_cap()`)
  if (!is.null(rd$conc_cap)) {
    cap <- as_mat(rd$conc_cap)
    code[has & is.finite(cap) & conc >= cap - abs(cap) * 1e-6] <- .capped
  }
  # "n.d." / "n.q.": also the replaced values (`llox_flag` of `.combine_samples()`), whose LLOQ can be
  # another than the chemical's (a batch without a valid curve: its own LLOQ, or the global one)
  flag <- if ("llox_flag" %in% names(sumexp)) sumexp[["llox_flag"]] else .llox_flag_text(sumexp)
  for (ii in which(!is.na(.imputed_styles$flag))) {
    code[flag %in% .imputed_styles$flag[ii]] <- .imputed_styles$code[ii]
  }
  labelled::set_label_attribute(code, "Replaced value (fraction of the LLOQ)")
}

#' "n.d." / "n.q." where a concentration has no value because it is below the LOD / LLOQ,
#' otherwise `NA` (a matrix as `conc`)
.llox_flag_text <- function(sumexp) {
  conc <- sumexp[["conc"]]
  out <- matrix(NA_character_, nrow(conc), ncol(conc), dimnames = dimnames(conc))
  if ("conc_flag" %in% names(sumexp)) {
    flag <- sumexp[["conc_flag"]]
    keep <- !is.na(flag) & is.na(conc)
    out[keep] <- as.character(flag[keep])
  }
  out
}

#' Colour the replaced values of a worksheet written by `.write_data_to_new_worksheet()`
#'
#' @param sumexp The data written, with the `imputed` matrix from `.imputed_codes()`
#' @param feat_tbl The feature table written with it
.add_imputed_styles <- function(wb, sheet, sumexp, feat_tbl) {
  code <- sumexp[["imputed"]]
  # Position of the chemicals and samples in the sheet
  df_x <- .append_matrix_with_feature_table(sumexp, "conc", feat_tbl)
  i_row <- match(SumExp::row_df(sumexp)$alignment_id, df_x$`Alignment ID`) +
    nrow(.get_sample_info_rows(sumexp)) + 1L     # "+ 1L" for the sample ID row
  col_offset <- ncol(feat_tbl)
  for (ii in seq_len(nrow(.imputed_styles))) {
    idx <- which(code == .imputed_styles$code[ii], arr.ind = TRUE)
    if (nrow(idx) == 0) next
    openxlsx::addStyle(
      wb = wb, sheet = sheet, style = openxlsx::createStyle(fgFill = .imputed_styles$fill[ii]),
      rows = i_row[idx[, 1]], cols = idx[, 2] + col_offset, gridExpand = FALSE, stack = TRUE
    )
  }
}

#' Add a worksheet that explains the colours and the order of the samples
.add_legend_worksheet <- function(wb, with_calibrants, imputed = TRUE) {
  openxlsx::addWorksheet(wb, "Legend")
  legend <- data.frame(Colour = "", Meaning = if (imputed) .imputed_styles$meaning else .imputed_styles$meaning_flag)
  openxlsx::writeData(wb, "Legend", legend)
  for (ii in seq_len(nrow(.imputed_styles))) {
    openxlsx::addStyle(wb, "Legend", openxlsx::createStyle(fgFill = .imputed_styles$fill[ii]),
                       rows = ii + 1L, cols = 1L)
  }
  notes <- c(
    if (imputed) {
      "Concentrations of the blank-subtracted, normalized data; values replaced by the LOD/LLOQ rules, values above the ULOQ (within the curve or extrapolated) and values capped at the peak of a quadratic curve are coloured."
    } else {
      paste("Concentrations of the blank-subtracted, normalized data. Values below the LOD / LLOQ are not replaced:",
            "they are reported as n.d. / n.q. (text, no value) and left out of the averages and medians. Values above the ULOQ (within the curve or extrapolated) and values capped at the peak of a quadratic curve are coloured.")
    },
    if (imputed) {
      "Blanks and calibration standards are never replaced: their values below the LOD / LLOQ (also those set to the LLOQ in the study samples and QCs) are left empty."
    } else {
      "Blanks and calibration standards: also a value with a signal at or above the LLOQ level but a concentration below the LLOQ is reported as n.q."
    },
    paste("A compound without a valid calibration curve in a batch (neither its own nor the global one), exported in another",
          "batch (\"Full\" sheet): n.d. where the signal is below the LOD signal (of the batch, otherwise the global one),",
          "otherwise n.q.;",
          if (imputed) "replaced by the LLOQ of the batch (otherwise the global one) / 4 or / 2, and left empty without any LLOQ (see the processing history)." else
            "no value."),
    "Blank samples: concentrations of their normalized data WITHOUT blank subtraction (\"Blank subtracted\" row: Not subtracted).",
    paste("ULOQ: the top of the linear range of a linear curve (back-calculated levels within the tolerance), or",
          "with log calibration by SCALiR; empty for a quadratic curve (no ULOQ). With 'Enforce linear range',",
          "the curves were cut at the ULOQ (with 'Optimize' and a minimum number of points, a cut curve can take",
          "calibration levels below the LLOQ instead)."),
    if (with_calibrants) {
      "All samples, including the calibration samples, by batch and injection order."
    } else {
      "QC samples first (left), then the study samples and the blanks last (right); by batch and injection order within each."
    },
    paste0("Concentrations and peak areas have at most ", .max_decimals, " decimals, retention times ",
           .rt_decimals, " and m/z values ", .mz_decimals, "."),
    paste("Injection names in red (when outlier removal was off): injections found to be outliers by the",
          "internal standards but not removed; the row \"IS outlier (not removed)\" gives the number of outlying IS.")
  )
  openxlsx::writeData(wb, "Legend", data.frame(Notes = notes), startRow = nrow(legend) + 3L)
  openxlsx::setColWidths(wb, "Legend", cols = 1:2, widths = c(10, 100))
}

#' The concentrations of the samples together with those of the calibration samples and blanks
#'
#' @param concn The quantified samples of one batch, with the `conc` matrix
#' @param calcurve,blank `NULL`, or the calibration samples / blank samples of the batch, with the
#'   `conc` matrix
#' @returns A [`SumExp::SumExp`] object with the `conc` matrix of all these samples and the chemical
#'   information (`row_df`) and metadata of `concn`; `conc_flag`: "n.d." / "n.q." in the cells without
#'   a value, `llox_flag`: the flags of all cells (also of the replaced values, for their colours)
.combine_samples <- function(concn, calcurve = NULL, blank = NULL) {
  # The same sample information in all batches (needed to merge them)
  cols <- intersect(c("sample_name", "Class", "sample_type", ".ctrl_cat", "injection_order",
                      "batch_id", "org_batch_id", "blank_source", "calibration", "is_outlier_flag"),
                    names(SumExp::col_df(concn)))
  lab <- labelled::get_label_attribute(concn[["conc"]])
  part <- function(se) {
    cd <- as.data.frame(SumExp::col_df(se))
    for (cc in setdiff(cols, names(cd))) cd[[cc]] <- NA
    cd <- cd[, cols, drop = FALSE]
    cd[] <- lapply(cd, \(x) if (is.factor(x)) as.character(x) else x)
    labelled::var_label(cd) <- NULL
    # All chemicals, also those not exported in this batch (`conc_all`; their values, n.d. / n.q.
    # without a valid curve, are shown in the "Full" sheet when they are exported in another batch;
    # the batch sheets leave them out)
    if (all(c("conc_all", "conc_flag_all") %in% names(se))) {
      se[["conc"]] <- se[["conc_all"]]
      se[["conc_flag"]] <- se[["conc_flag_all"]]
    }
    conc <- se[["conc"]][rownames(concn), , drop = FALSE]
    # "n.d." / "n.q." of the cells without a value (below the LOD / LLOQ without imputation; none for
    # older processed data). Cells with neither stay empty: blanks and calibration standards below
    # the LOD / LLOQ with imputation, and values without any LLOQ to impute with (see process.R)
    flag <- .llox_flag_text(se)[rownames(concn), , drop = FALSE]
    # The flags of all cells, also of the replaced values (their colours: `.imputed_codes()`)
    llox_flag <- matrix(NA_character_, nrow(conc), ncol(conc), dimnames = dimnames(conc))
    if ("conc_flag" %in% names(se)) {
      raw <- se[["conc_flag"]][rownames(concn), , drop = FALSE]
      llox_flag[] <- as.character(raw)
    }
    SumExp::SumExp(
      conc = labelled::set_label_attribute(conc, lab), conc_flag = flag, llox_flag = llox_flag,
      col_df = cd, row_df = SumExp::row_df(concn), metadata = SumExp::metadata(concn)
    )
  }
  parts <- list(part(concn))
  if (!is.null(calcurve) && "conc" %in% names(calcurve)) {
    # Only the calibration samples of the batch (a batch without its own holds all of them)
    batch_of <- function(se) as.character(SumExp::col_df(se)[["batch_id"]])
    calcurve <- calcurve[, batch_of(calcurve) %in% batch_of(concn)]
    if (ncol(calcurve) > 0) parts <- c(list(part(calcurve)), parts)
  }
  if (!is.null(blank) && "conc" %in% names(blank) && ncol(blank) > 0) {
    parts <- c(parts, list(part(blank)))
  }
  out <- do.call(cbind, parts)
  SumExp::metadata(out) <- SumExp::metadata(concn)
  out
}

#' Write one table for one SumExp object to a worksheet
#'
#' @param sumexp The quantified samples, for the summary of the chemicals
#' @param data_se The data to write (the same chemicals), with the `imputed` matrix
#' @param n_batches The number of batches of the data (one: the batch's curve is the global one)
.write_one_sumexp_to_new_worksheet <- function(wb, sheetName, sumexp, is_closest_norm, data_se, n_batches = 2L) {
  # Drop all features that are not to be exported per batch
  keep <- SumExp::row_df(sumexp)$to_export %in% TRUE
  se <- sumexp[keep, ]
  data_se <- data_se[keep, ]

  # Prepare the chemical summary table per batch
  chem_col <- .per_batch_summary_chemical_table(se, is_closest_norm) |>
    .append_slope(SumExp::row_df(se)$conc_cap)
  if ("Calibration" %in% names(chem_col)) {
    chem_col[["Calibration"]] <- util$calibration_label(chem_col[["Calibration"]], n_batches)
  }

  .write_data_to_new_worksheet(
    wb = wb,
    sheetName = sheetName,
    sumexp = data_se,
    mat_id = "conc",
    feat_tbl = chem_col
  )
  .add_imputed_styles(wb, sheetName, data_se, chem_col)
}

#' Export the concentration table
#'
#' @param sumexp_lst A list of [`SumExp::SumExp`] objects to be exported. The name of each element
#'   should be the batch ID.
#' @param file Path to the output file
#' @param is_closest_norm A logical value indicating whether to include the closest internal
#'   standard information in the exported table.
#' @param calcurve_lst `NULL` (no calibration standards in the table), or a list of the
#'   calibration samples of each batch (as `sumexp_lst`)
#' @param blank_lst `NULL`, or a list of the quantified blank samples of each batch (as
#'   `sumexp_lst`; `NULL` for a batch without blanks)
#' @param layout Which injections are kept and their order, from [export_layout()]
#' @export
export_concentration_xlsx <- function(sumexp_lst, file, is_closest_norm = FALSE, calcurve_lst = NULL,
                                      blank_lst = NULL, layout = export_layout()) {

  stopifnot(is.list(sumexp_lst))
  for (ii in seq_along(sumexp_lst)) {
    se <- sumexp_lst[[ii]]
    if (! inherits(se, "SumExp")) {
      stop("Each element of `sumexp_lst` must be a `SumExp` object.",
           "The ", ii, "-th element is a ", class(se), ".")
    }
  }
  if (!layout$keep[["CalCurve"]]) calcurve_lst <- NULL
  if (!layout$keep[["Blank"]]) blank_lst <- NULL
  with_calibrants <- !is.null(calcurve_lst)
  reorder <- function(se) .order_samples(.keep_samples(se, layout), layout)
  # Leave only the features to export in any batch
  in_any <- sapply(sumexp_lst, \(se) SumExp::row_df(se)$to_export)
  in_any <- rowSums(in_any) > 0L
  sumexp_lst <- lapply(sumexp_lst, \(se) se[in_any, ])
  # The data to write per batch, with the replaced values (`imputed`) for the colours
  data_lst <- lapply(stats::setNames(nm = names(sumexp_lst)), function(b) {
    se <- .combine_samples(sumexp_lst[[b]], calcurve_lst[[b]], blank_lst[[b]])
    se[["imputed"]] <- .imputed_codes(se)
    reorder(se)
  })

  wb <- openxlsx::createWorkbook()

  # If only 1 batch / all batches evaluated together
  if (length(sumexp_lst) == 1L) {
    .write_one_sumexp_to_new_worksheet(
      wb = wb,
      sheetName = paste("Batch", names(sumexp_lst)[1L]),
      sumexp = sumexp_lst[[1L]],
      is_closest_norm = is_closest_norm,
      data_se = .label_single_batch(data_lst[[1L]], 1L),
      n_batches = 1L
    )
  } else {  # Multiple batches
    # Summary table for all batches
    sum_all_batches <- .summary_chemical_table(sumexp_lst, is_closest_norm)
    # SumExp object with all batches
    merged_se <- .merge_sumexp_objs_with_identical_features(data_lst) |> reorder()
    .write_data_to_new_worksheet(
      wb = wb,
      sheetName = "Full",
      sumexp = merged_se,
      mat_id = "conc",
      feat_tbl = sum_all_batches
    )
    .add_imputed_styles(wb, "Full", merged_se, sum_all_batches)

    # Write per-batch tables
    for (ii in seq_along(sumexp_lst)) {
      .write_one_sumexp_to_new_worksheet(
        wb = wb,
        sheetName = paste("Batch", names(sumexp_lst)[ii]),
        sumexp = sumexp_lst[[ii]],
        is_closest_norm = is_closest_norm,
        data_se = data_lst[[ii]]
      )
    }
  }
  .add_legend_worksheet(wb, with_calibrants, imputed = .llox_imputed(sumexp_lst[[1L]]))
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
}
