# ------------------------------------------------------------------------------------------- #
# Parse a MS-Dial file and save the data to an `rds` file
# NOTE: This script is designed to work with the utility functions in `projlib/msdial_utils.R`.
#   Please check the functions in the chapter "Variables used in `read-msdial.R`" of the file
#   whenever this script is modified.
# This script stops if there is ... in the input file.
# - no blank
# - no Cal0
# - problem in calibration sample ID e.g. "Cal3-2-1"
# - no internal standard
# - no missing `Batch ID`
# ------------------------------------------------------------------------------------------- #

# Handle command line options     ---------------
# The options are used to control the processing steps
option_list <- rlang::list2(
  optparse::make_option(
    c("--per_batch"), type = "logical", default = TRUE,
    help = "Process data per batch? [default: %default]"
  ),
)
opt_parser <- optparse::OptionParser(
  option_list = option_list,
  usage = "Usage: %prog [options]",
  description = "Read MS-Dial output files and save the results."
)
params <- optparse::parse_args(opt_parser)
# The `processing:` section of the parameters file (e.g. saved in the app) for the options not
# given on the command line (projlib/settings.R)
options(box.path = Sys.getenv("R_BOX_PATH", "app/"))
box::use(settings = projlib/settings)
params <- settings$options_with_parameters_file(params, "read_msdial")
cat(
  "\nRead parameters:\n",
  "  - Per batch processing:", params$per_batch, "\n"
)

# Load packages and project local libraries
options(box.path = Sys.getenv("R_BOX_PATH", "app/"))          # Path to project local libraries
box::use(
  projlib/msdial,   # Handle MS-Dial files
  input_file = projlib/input_file,   # The format of the data file
  io = projlib/check_io_exist,       # Check input/output files
  util = projlib/msdial_utils,   
  show = projlib/show,   # Counts of the value distribution (app 2.6)
  generic = projlib/generic,   # The two tables of other tools than MS-DIAL
)

# Get the input file name provided by the user
user_inputs <- msdial$get_user_input("input_file", "intermediate_dir", "concentration_unit")

# Input errors the user must fix in the file: saved to `input_errors.txt` in the intermediate
# folder (the app shows them in a popup); the read data is then not saved, so the data cannot be
# processed
errors_file <- file.path(user_inputs$intermediate_dir, "input_errors.txt")
stop_with_input_errors <- function(errors) {
  writeLines(errors, errors_file)
  stop("The input file has ", length(errors), " error(s) that must be fixed:\n",
       paste("-", errors, collapse = "\n"), call. = FALSE)
}

# Data of other tools: the feature table and the injection table, checked and written as an
# MS-DIAL file to `input_file` (projlib/generic.R), which is then read like any other
tables <- c(user_inputs$feature_table, user_inputs$injection_table)
conv <- NULL
if (length(tables) == 2 && all(nzchar(tables))) {
  cat("Feature table:", user_inputs$feature_table_name %||% basename(tables[1]), "\n",
      "Injection table:", user_inputs$injection_table_name %||% basename(tables[2]), "\n")
  conv <- generic$to_msdial(tables[1], tables[2], user_inputs$input_file,
                            feature_name = user_inputs$feature_table_name %||% basename(tables[1]),
                            injection_name = user_inputs$injection_table_name %||% basename(tables[2]))
  if (length(conv$notes) > 0) cat(paste0("Note: ", conv$notes, "\n"), sep = "")
  if (length(conv$errors) > 0) stop_with_input_errors(conv$errors)
  cat("The tables were checked and converted to the MS-DIAL layout.\n")
}
# The concentrations of the calibration standards given in the injection table (`NULL` if none)
given_conc <- generic$read_concentrations(user_inputs$input_file)

# Input/Output files
FILE <- list(
  i = user_inputs$input_file,
  # Output file name, the base name of the input file with .rds extension
  o = msdial$get_raw_data_file_name(user_inputs)
)
# Check if input files and output directories exist
io$check_io_exist(FILE)
# A file that is not tab-delimited UTF-8 text with decimal points (the app converts uploads before
# reading; this is for files given to the script directly)
fmt_error <- tryCatch({
  fmt <- input_file$detect_text_format(FILE$i)
  if (fmt$needs_rewrite) sub("^The file was converted to tab-delimited text \\(it was (.*)\\)\\.$",
                             "The file is not tab-delimited text as exported by MS-DIAL: it is \\1.",
                             fmt$description)
}, error = function(e) conditionMessage(e))
if (length(fmt_error) > 0) stop_with_input_errors(fmt_error)

# "non-target mode": When there is missing information for calibration of targeted chemicals
is_non_target_mode <- FALSE

# Parse the Data into Elements of SumExp -------------------------------------------------

# The input file contains the data in a table format described as below. 
# 
# | Lines    |      1st     |       2nd        | 3rd column section |
# | :------- | :----------: | :--------------: | :----------------: |
# | 1st-4th  |    *empty*   |   Sample info    |      *empty*       |
# | From 5th | Feature info | Measurement data |    Extra stats     |

progress <- util$progress   # How far the reading has come, for the progress bar of the app
progress(5)
i_three_sections <- msdial$get_three_section_indices(FILE$i)
progress(15)
# Sample Info
sample_info <- msdial$fetch_sample_info(FILE$i, i_three_sections[["2nd"]])
progress(25)
names_txt <- function(x) {
  paste0(paste0("\"", utils::head(x, 10), "\"", collapse = ", "), if (length(x) > 10) ", ..." else "")
}
# The same sample name twice (the columns of the measured values would not match the samples)
dup_names <- unique(sample_info$sample_name[duplicated(sample_info$sample_name)])
if (length(dup_names) > 0) {
  stop_with_input_errors(paste0("Sample name(s) used for more than one injection: ", names_txt(dup_names), "."))
}

# Feature Data

# util$conv_tbl <- tibble::tribble(
#   ~given_id,         ~id,            ~label,
#   "Alignment ID",    "alignment_id", "Alignment ID",
#   "Average Rt(min)", ".rt",          "Average Retention Time (min)",
#   "Comment",         ".std_type",    "Standard Type",      # e.g. "Quant", "IS", "vIS", or NA
#   ...
# )
to_valid_id <- function(given_id, tbl = util$conv_tbl) {
  # `match` to allow unknown IDs
  m <- match(given_id, tbl$given_id)
  ifelse(is.na(m), given_id, tbl$id[m])
}
# Required columns must be present exactly once with exact names (an input error otherwise)
col_problems <- msdial$feature_column_problems(FILE$i, i_three_sections[["1st"]])
if (length(col_problems) > 0) {
  stop_with_input_errors(paste(col_problems, "Column names must match exactly, including upper/lower case."))
}
# Columns similar to a required one but not used (e.g. "comment"): shown before processing
column_notes <- msdial$similar_feature_columns(FILE$i, i_three_sections[["1st"]])
features <- msdial$fetch_data_of_columns(FILE$i, i_three_sections[["1st"]])
# Comments after a ";" are in a new column (only in the exported tables, with all columns of the file)
c2 <- attr(features, "comments2")
if (!is.null(c2)) {
  cat(c2$n, " Comment value(s) have a \";\": the text after it is in the column \"", c2$column,
      "\" of the exported tables; the Comment is the text before it.\n", sep = "")
}
# Identify features to be removed (Comment == "R")
i_to_keep <- which(is.na(features$Comment) | features$Comment != "R")
features <- features[i_to_keep, ]
# Duplicated "id"s for different type of data
conv_tbl <- util$conv_tbl[util$conv_tbl$given_id %in% colnames(features), ]
stopifnot(anyDuplicated(conv_tbl$id) == 0)
# Syntactically valid column names in R
features <- dplyr::rename_with(features, to_valid_id) |> 
  dplyr::select(        # Required, many other columns are not used
    alignment_id,
    feature_name,
    mz,
    .rt,
    .std_type,
  ) |> 
  as.data.frame()        # To have row names

# Syntactically valid ID
rownames(features) <- make.names(features$feature_name, unique = TRUE)
comment_given <- trimws(as.character(features$.std_type))   # The Comment as given
features <- features |>
  dplyr::mutate(
    dplyr::across(c(mz, .rt), as.numeric),
    # Only the exact naming conventions; anything else is a non-targeted feature
    .std_type = dplyr::case_when(
      comment_given %in% c("Quant", "IS", "vIS") ~ comment_given,
      grepl("^IS\\\\", comment_given) ~ comment_given,
      grepl("^Quant\\\\", comment_given) ~ comment_given,
      .default = ""
    )
  )
# Comment values that do not follow the naming conventions (shown before processing): they are
# non-targeted features. `looks_like`: the convention it resembles (a whole word, in any case but R;
# "vIS" before "IS"), e.g. "IS - bad" looks like IS but is not used as one; `NA` if none
exact <- comment_given %in% c("Quant", "IS", "vIS") | grepl("^(IS|Quant)\\\\", comment_given)
odd <- !is.na(comment_given) & nzchar(comment_given) & !exact
comment_notes <- tibble::tibble(
  comment = comment_given[odd],
  # Quant / IS / vIS also in other cases (e.g. "quant", "Is"), as likely typos; R only as given
  looks_like = dplyr::case_when(
    grepl("\\bvIS\\b", comment, ignore.case = TRUE) ~ "vIS",
    grepl("\\bQuant\\b", comment, ignore.case = TRUE) ~ "Quant",
    grepl("\\bIS\\b", comment, ignore.case = TRUE) ~ "IS",
    grepl("\\bR\\b", comment) ~ "R",
    .default = NA_character_
  )
) |>
  dplyr::count(comment, looks_like)
if (nrow(comment_notes) > 0) {
  cat("Comment values that do not follow the naming conventions (IS, IS\\<compound>, Quant,",
      "Quant\\<IS>, vIS, R); these features are non-targeted:\n",
      paste0("  - \"", comment_notes$comment, "\" (", comment_notes$n, ")",
             ifelse(is.na(comment_notes$looks_like), "", paste0(", looks like ", comment_notes$looks_like)), "\n"),
      sep = "")
}
# Apply labels for plots and tables
conv_tbl <- conv_tbl[match(colnames(features), conv_tbl$id), ]  # To make sure the order is right.
features <- labelled::set_variable_labels(features, .labels = conv_tbl$label)

# Input errors the user must fix in the file: collected here and below, and shown together (see
# `stop_with_input_errors()` above). The tables of other tools are checked the same way in
# projlib/generic.R before they get here.
input_errors <- character(0)
# Without internal standards the data is read and processed raw (no IS check, outlier check or
# normalization); the app warns about it
if (!any(util$is_internal_std(features$.std_type))) {
  cat("Warning: no internal standard (Comment \"IS\" or \"IS\\<group>\"): the data will be processed",
      "without IS check, outlier check and normalization (raw data only).\n")
}
txt_empty <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
aid <- trimws(as.character(features$alignment_id))
no_aid <- txt_empty(aid)
if (any(no_aid)) input_errors <- c(input_errors, paste0("\"Alignment ID\" is empty for ", sum(no_aid), " feature(s)."))
dup_aid <- unique(aid[duplicated(aid) & !no_aid])
if (length(dup_aid) > 0) input_errors <- c(input_errors, paste0(
  "\"Alignment ID\" must be unique; used more than once: ", names_txt(dup_aid), "."))
no_name <- txt_empty(features$feature_name) & nzchar(features$.std_type)
if (any(no_name)) input_errors <- c(input_errors, paste0(
  "\"Metabolite name\" is empty for internal standard(s) or targeted compound(s): Alignment ID ",
  names_txt(aid[no_name]), "."))
if (!any(util$is_targeted_feature(features$.std_type))) {
  warning("`Quant` features are missing.")
  is_non_target_mode <- TRUE
}

# Measured values of the features into a matrix
progress(35)
raw_mat <- msdial$fetch_numeric_matrix(FILE$i, i_three_sections[["2nd"]])
progress(65)
if (length(i_to_keep) < nrow(raw_mat)) raw_mat <- raw_mat[i_to_keep, , drop = FALSE]
stopifnot(identical(colnames(raw_mat), labelled::remove_labels(sample_info$sample_name)))
# The column of each injection in the user's file (Other tools: in the feature table), for the log
inj_col <- stats::setNames(i_three_sections[["2nd"]], colnames(raw_mat))
if (!is.null(conv$columns)) inj_col[] <- conv$columns[names(inj_col)]
dimnames(raw_mat) <- list(rownames(features), rownames(sample_info))     # Syntactically valid names
labelled::label_attribute(raw_mat) <- "Raw"
# Empty or non-numeric values (not in an export as such, e.g. a file edited by hand): read as 0 (not
# detected), and listed before processing (missing values would stop the processing)
has_na <- anyNA(raw_mat)
na_cells <- if (has_na) is.na(raw_mat)
# Per feature: the number of these cells and their columns in the file ("[Col: 12, 15]", at most 20)
idx <- if (has_na) which(na_cells, arr.ind = TRUE) else matrix(integer(), 0, 2)
col_txt <- function(x) {
  x <- sort(x)
  paste0("[Col: ", paste(utils::head(x, 20), collapse = ", "), if (length(x) > 20) ", ...", "]")
}
missing_values <- tibble::tibble(feature = features$feature_name[idx[, 1]], col = unname(inj_col[idx[, 2]])) |>
  dplyr::summarise(n = dplyr::n(), cols = col_txt(col), .by = feature) |>
  dplyr::arrange(feature)
if (has_na) {
  raw_mat[na_cells] <- 0
  cat(sum(na_cells), "empty or non-numeric value(s) were read as 0 (not detected), in",
      nrow(missing_values), "feature(s):", paste(utils::head(paste(missing_values$feature, missing_values$cols), 10), collapse = ", "),
      if (nrow(missing_values) > 10) "...", "\n")
}
neg <- rowSums(raw_mat < 0) > 0
if (any(neg)) input_errors <- c(input_errors, paste0(
  "Negative peak areas in ", sum(neg), " feature(s): Alignment ID ", names_txt(aid[neg]), "."))

# The four sample rows: the File types, and whole numbers of the injection order and the batch
bad_ft <- !sample_info$sample_type %in% generic$file_types
if (any(bad_ft)) {
  vals <- table(ifelse(txt_empty(sample_info$sample_type[bad_ft]), "(empty)", sample_info$sample_type[bad_ft]))
  input_errors <- c(input_errors, paste0(
    "\"File type\" must be Sample, QC, Blank or Standard (exactly so, including upper/lower case); found: ",
    paste0("\"", names(vals), "\" (", vals, ")", collapse = ", "), "."))
}
for (col in c("injection_order", "batch_id")) {
  v <- trimws(as.character(sample_info[[col]]))
  x <- suppressWarnings(as.numeric(v))
  bad <- !is.finite(x) | x != round(x)
  if (any(bad)) input_errors <- c(input_errors, paste0(
    "\"", if (col == "batch_id") "Batch ID" else "Injection order", "\" must be a whole number for every ",
    "injection; it is empty or not a whole number for: ",
    names_txt(paste0(sample_info$sample_name[bad], " (", ifelse(txt_empty(v[bad]), "empty", v[bad]), ")")), "."))
}

cat("From the given file:", FILE$i, "\n",
    "Number of samples:", ncol(raw_mat), "\n",
    "Number of features:", nrow(raw_mat), "\n")

# Special control sample categories ------------------------------------------------------

# A concentration given in the injection table (other tools): it is a calibration standard whatever
# its name, and its concentration is not read from the name
conc_given <- if (is.null(given_conc)) rep(NA_real_, nrow(sample_info)) else
  unname(given_conc[as.character(sample_info$sample_name)])
has_conc <- !is.na(conc_given)
sample_info <- sample_info |>
  dplyr::mutate(
    # Control sample categories
    .ctrl_cat = dplyr::case_when(
      sample_type == "Standard" &
        (has_conc | stringr::str_detect(sample_name, "Cal[[:digit:]]")) ~ "CalCurve",
      sample_type == "QC"    ~ "QC",
      sample_type == "Blank" ~ "Blank",
      TRUE ~ ""         # # NA does not behave predictably with `==`
    ) |> 
      labelled::set_label_attribute("Control Sample Category")
  )

sample_info <- sample_info |> 
  dplyr::mutate(
    injection_order = as.integer(injection_order) |> 
      labelled::copy_labels_from(injection_order),
    batch_id = as.integer(batch_id) |> 
      labelled::copy_labels_from(batch_id),
  )

batch_ids <- unique(sample_info$batch_id)   # An empty Batch ID is an input error (above)

# Input errors the user must fix in the file ---------------------------------------------
# Added to `input_errors` (started above) and saved to `input_errors.txt`
# Names of calibration standards that are likely mistakes (shown before processing)
calibrant_notes <- character(0)
# 1. The same injection number twice in a batch
inj_key <- paste(sample_info$batch_id, sample_info$injection_order)
dup_inj <- unique(inj_key[duplicated(inj_key) & !is.na(sample_info$injection_order)])
for (k in dup_inj) {
  i <- which(inj_key == k)
  input_errors <- c(input_errors, sprintf(
    "Injection order %s is used more than once in batch %s (samples: %s).",
    sample_info$injection_order[i[1]], sample_info$batch_id[i[1]],
    paste(sample_info$sample_name[i], collapse = ", ")))
}
# 2. The same name for two internal standards (also volumetric ones)
is_names <- features$feature_name[util$is_internal_std(features$.std_type) | features$.std_type == "vIS"]
for (nm in unique(is_names[duplicated(is_names)])) {
  input_errors <- c(input_errors, sprintf(
    "The internal standard name \"%s\" is used for %d features.", nm, sum(is_names == nm)))
}
# 3. A class used both for QC samples and for study samples
qc_cls <- unique(sample_info$Class[sample_info$.ctrl_cat == "QC"])
study_cls <- unique(sample_info$Class[sample_info$.ctrl_cat == ""])
for (cl in intersect(qc_cls, study_cls)) {
  input_errors <- c(input_errors, sprintf(
    "The class \"%s\" is used both for QC samples and for study samples.", cl))
}
# 4. A missing (or non-numeric) retention time or m/z: the internal standards are matched to the
# features by retention time
for (col in c(".rt", "mz")) {
  miss <- features$feature_name[is.na(features[[col]])]
  if (length(miss) > 0) {
    input_errors <- c(input_errors, sprintf(
      "The %s is empty or not a number for %d feature(s): %s.",
      if (col == ".rt") "retention time (Average Rt(min))" else "m/z", length(miss),
      paste0(paste(utils::head(miss, 10), collapse = ", "), if (length(miss) > 10) ", ..." else "")))
  }
}
# 5. Names of the calibration standards: File type "Standard" and "Cal<concentration>" in the
# name, with "-" as the decimal point (e.g. Cal0-5_E_B1 = 0.5). Only with targeted (Quant) features.
if (!is_non_target_mode) {
  nm <- sample_info$sample_name
  std <- sample_info$sample_type %in% "Standard"
  is_cal <- sample_info$.ctrl_cat == "CalCurve"
  conc_txt <- stringr::str_extract(nm, "Cal([[:digit:]][[:digit:]-]*)", group = 1)
  conc_txt[has_conc] <- NA   # Given in the injection table: the name is not used
  conv <- "(the concentration follows \"Cal\", with \"-\" as the decimal point, e.g. Cal0-5_... for 0.5)"
  # Errors: the concentration cannot be read, or the injection is not recognised as a calibration
  # standard (it would be a study sample)
  bad_dash <- is_cal & !has_conc & (stringr::str_count(conc_txt, "-") > 1 | grepl("-$", conc_txt))
  if (any(bad_dash)) input_errors <- c(input_errors, paste0(
    "Calibration standard name(s) with more than one \"-\" in the concentration, or a \"-\" at its end: ",
    names_txt(nm[bad_dash]), " ", conv, "."))
  bad_dec <- is_cal & !has_conc & grepl("Cal[[:digit:]]+[.,][[:digit:]]", nm)
  if (any(bad_dec)) input_errors <- c(input_errors, paste0(
    "Calibration standard name(s) with a point or a comma in the concentration: ", names_txt(nm[bad_dec]),
    " ", conv, "."))
  near_cal <- std & !is_cal & grepl("cal", nm, ignore.case = TRUE)
  if (any(near_cal)) input_errors <- c(input_errors, paste0(
    "Injection(s) of File type Standard with \"cal\" in the name, but not \"Cal<concentration>\" (upper-case ",
    "C, then the number): ", names_txt(nm[near_cal]), ". They are not recognised as calibration standards ",
    conv, "."))
  conc <- dplyr::coalesce(conc_given, suppressWarnings(as.numeric(sub("-", ".", conc_txt, fixed = TRUE))))[is_cal & !bad_dash]
  if (any(is_cal) && !any(conc == 0, na.rm = TRUE)) input_errors <- c(input_errors,
    "No calibration standard of concentration 0 (Cal0_... or Concentration 0), which the LOD and LLOQ need.")
  # Warnings (shown before processing): likely, but not certainly, mistakes
  std_no_cal <- std & !is_cal & !near_cal
  if (any(std_no_cal)) calibrant_notes <- c(calibrant_notes, paste0(
    "Injection(s) of File type Standard without \"Cal<concentration>\" in the name: ", names_txt(nm[std_no_cal]),
    ". They are not calibration standards and are treated as study samples."))
  cal_other <- !std & grepl("Cal[[:digit:]]", nm)
  if (any(cal_other)) calibrant_notes <- c(calibrant_notes, paste0(
    "Injection(s) named \"Cal<concentration>\" but not of File type Standard: ",
    names_txt(paste0(nm[cal_other], " (", sample_info$sample_type[cal_other], ")")),
    ". They are not used as calibration standards."))
  lead0 <- is_cal & grepl("^0[[:digit:]]", conc_txt)
  if (any(lead0)) calibrant_notes <- c(calibrant_notes, paste0(
    "Calibration standard(s) whose concentration starts with 0: ", names_txt(nm[lead0]),
    ". These are read without the 0 (Cal05 = 5); for 0.5, the name is Cal0-5."))
  if (length(calibrant_notes) > 0) cat("Calibration standard names to check:\n", paste0("  - ", calibrant_notes, "\n"), sep = "")
}
if (length(input_errors) > 0) stop_with_input_errors(input_errors)
if (length(batch_ids) > 1) {
  cat("Multiple batches are detected: ", paste(batch_ids, collapse = ", "), "\n")
  # If not processing per batch, assign all samples to a single batch
  if (! params$per_batch) {
    cat("Processing per batch is disabled. Assigning all samples to a single batch, `all`.\n")
    sample_info <- sample_info |>
      dplyr::mutate(
        org_batch_id = batch_id,
        batch_id = "all"
      )
    batch_ids <- "all"
  }
}
for (i_batch in batch_ids) {
  sinfo_b <- sample_info[sample_info$batch_id == i_batch, ]
  # Blank samples are not required per batch: a batch without them is blank-subtracted with the
  # average of all blank samples (its calibration is not affected)
  if (!any(sinfo_b$.ctrl_cat == "Blank") && any(sample_info$.ctrl_cat == "Blank")) {
    cat("No `Blank` samples in batch ", i_batch,
        ". The average of all blank samples will be subtracted.\n", sep = "")
  }
  # Neither QC nor calibration curve samples are required per batch:
  # - Without QC samples, the evaluations using QC samples are skipped.
  # - Without calibration curve samples, the batch is quantified by the global calibration curve.
  if (!any(sinfo_b$.ctrl_cat == "QC")) {
    cat("No `QC` samples in batch ", i_batch, ". The QC-based evaluations will not include it.\n", sep = "")
  }
  if (!any(sinfo_b$.ctrl_cat == "CalCurve")) {
    cat("No `CalCurve` samples in batch ", i_batch,
        ". It will be quantified using the global calibration curve.\n", sep = "")
  }
}
# Without blank samples, there is no blank filtering and no blank subtraction
if (!any(sample_info$.ctrl_cat == "Blank")) {
  cat("No `Blank` samples in the data: no blank filtering and no blank subtraction.\n")
}
# Calibration requires calibration curve samples in at least one batch
if (!any(sample_info$.ctrl_cat == "CalCurve")) {
  warning("`CalCurve` samples are missing.")
  is_non_target_mode <- TRUE
}

if (is_non_target_mode) {
  # warning("Hence, the processing of the data will be stopped before calibration!")
  # (Not empty: an empty `{}` would make Rscript print "NULL" in the log)
  invisible(NULL)
} else {
  # Function to identify concentration values from the given IDs
  catch_concentration <- function(sid) {
    sid |> 
      stringr::str_extract("Cal([[:digit:]][[:digit:]-]*)", group = 1) |> 
      stringr::str_replace("-", ".") |>     # Replace "-" with "."
      as.numeric()
  }
  # Known concentration of calibration curves, which have been saved into the `sample_info`
  nm_c <- util$spiked_conc_pts_name
  sample_info[[nm_c]] <- ifelse(sample_info$.ctrl_cat == "CalCurve",
                                dplyr::coalesce(conc_given, catch_concentration(sample_info$sample_name)),
                                NA_real_) |>
    labelled::set_label_attribute("Calibrant Concentration")
  cc_conc <- sample_info[[nm_c]][sample_info$.ctrl_cat == "CalCurve"]
  stopifnot(
    "Error in Calibration sample IDs" = all(!is.na(cc_conc)), 
    "Zero concentration is required." = any(cc_conc == 0)
  )
  has_single_cal_pt <- any(table(cc_conc) == 1)
}

# Into "SumExp" class
progress(75)
sumexp <- SumExp::SumExp(
  raw = raw_mat,
  col_df = sample_info,
  row_df = features,
  metadata = rlang::list2(
    file_name = basename(FILE$i),
    file_md5 = digest::digest(FILE$i, algo = "md5", file = TRUE),
    is_non_target_mode = is_non_target_mode,
    concentration_unit = user_inputs$concentration_unit,
    has_single_cal_pt = if (is_non_target_mode) FALSE else has_single_cal_pt,
    comment_notes = comment_notes,   # Comment values that do not follow the naming conventions
    column_notes = column_notes,     # Columns similar to a required column (not used)
    missing_values = missing_values,   # Empty or non-numeric values read as 0, per feature
    calibrant_notes = calibrant_notes, # Calibration standard names that are likely mistakes
    # Histogram counts of all raw values (app 2.6), counted once here instead of in the app
    value_bins = show$value_distribution_bins(raw_mat),
  )
)

# SAVE -----

# Save the "SumExp" object
progress(85)
saveRDS(sumexp, file = FILE$o)
cat("`SumExp` object saved to:", FILE$o, "\n")
# What the app and the reports use of the read data, without the peak areas (they stay in memory
# for as long as the app runs): the features, samples and metadata, and the peak areas of the vIS
info <- util$without_values(sumexp)
SumExp::metadata(info)$vis_raw <- raw_mat[features$.std_type %in% "vIS", , drop = FALSE]
saveRDS(info, file = msdial$get_raw_data_file_name(user_inputs, suffix = "info"))
