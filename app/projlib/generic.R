# ------------------------------------------------------------------------------------------- #
# Data of other tools than MS-DIAL ("Other tools" on page 1 of the app): two tables, with the
# names MS-DIAL uses
#   - the feature table, one row per feature: "Alignment ID", "Metabolite name",
#     "Average Rt(min)", "Average Mz", "Comment" (other columns are kept as feature information),
#     and one column of peak areas per injection, named by the injection
#   - the injection table, one row per injection: "File name" (the column name of its peak areas),
#     "Class", "File type", "Injection order", "Batch ID", and optionally "Concentration" (of the
#     calibration standards)
# The tables are checked, then written as an MS-DIAL alignment export (tab-delimited text) that
# `scripts/read-msdial.R` reads like any other; the concentrations of the injection table are
# written next to it (`concentration_file()`).
# Used by `scripts/read-msdial.R` (the app and `run_quanta.R`).
# ------------------------------------------------------------------------------------------- #

box::use(input_file = ./input_file)

#' The required columns of the feature table (MS-DIAL's names)
#' @export
feature_columns <- c("Alignment ID", "Metabolite name", "Average Rt(min)", "Average Mz", "Comment")

#' The required columns of the injection table (MS-DIAL's names); "Concentration" is optional
#' @export
injection_columns <- c("File name", "Class", "File type", "Injection order", "Batch ID")

#' The values of "File type"
#' @export
file_types <- c("Sample", "QC", "Blank", "Standard")

#' The file types of the tables (for messages)
#' @export
accepted_types_text <- paste(
  "a text file (.csv, .tsv or .txt; separated by commas, semicolons or tabs), an Excel workbook",
  "(.xlsx), or one of these compressed as .zip or .gz"
)

#' Why an uploaded table has a type that cannot be used
#'
#' @param name The original file name
#' @returns A message, or `NULL` when the type is accepted
#' @export
type_problem <- function(name) {
  nm <- tolower(name)
  if (grepl("\\.(csv|tsv|txt|xlsx|zip)$", nm) || grepl("\\.(csv|tsv|txt)\\.gz$", nm)) return(NULL)
  paste0("\"", name, "\" is not a .csv, .tsv, .txt or .xlsx file, or one of these as .zip or .gz.")
}

#' The file with the concentrations of the injection table, next to the converted file
#'
#' @param path The converted file (MS-DIAL layout)
#' @export
concentration_file <- function(path) paste0(tools::file_path_sans_ext(path), ".concentrations.tsv")

#' The concentrations given in the injection table
#'
#' @param path The data file read by `scripts/read-msdial.R`
#' @returns A numeric vector named by the injections, or `NULL` when none were given (always for
#'   MS-DIAL files)
#' @export
read_concentrations <- function(path) {
  f <- concentration_file(path)
  if (!file.exists(f)) return(NULL)
  x <- utils::read.delim(f, check.names = FALSE, colClasses = c("character", "numeric"))
  stats::setNames(x[[2]], x[[1]])
}

# -----  READING  -----------------------------------------------------------------------------

.quote <- function(x) paste0("\"", x, "\"", collapse = ", ")
.some <- function(x, n = 10) paste0(.quote(utils::head(x, n)), if (length(x) > n) ", ..." else "")
.empty <- function(x) is.na(x) | !nzchar(trimws(x))

#' A table as a data frame of text columns, with the names of its first row
#'
#' @param path The file
#' @param name Its original name (for the type)
#' @param key A column name of the table: of a workbook, the first sheet with it is read (the
#'   first sheet if none has it), so that one workbook can hold both tables
.read_table <- function(path, name, key) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("zip", "gz")) {
    tmp <- tempfile("generic_")
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE))
    u <- input_file$unpack(path, name, tmp, max_bytes = 10e9)
    return(.read_table(u$path, u$name, key))
  }
  x <- if (ext == "xlsx") {
    sheets <- input_file$xlsx_sheets(path)
    has_key <- vapply(sheets, function(s) {
      h <- tryCatch(unlist(openxlsx::read.xlsx(path, sheet = s, rows = 1, colNames = FALSE)),
                    error = function(e) NULL)
      key %in% trimws(as.character(h))
    }, logical(1))
    sheet <- sheets[if (any(has_key)) which(has_key)[1] else 1]
    openxlsx::read.xlsx(path, sheet = sheet, colNames = FALSE, skipEmptyRows = TRUE, detectDates = FALSE)
  } else {
    data.table::fread(path, header = FALSE, colClasses = "character", na.strings = c("", "NA"),
                      fill = TRUE, showProgress = FALSE, data.table = FALSE)
  }
  if (is.null(x) || nrow(x) == 0) stop("it is empty.", call. = FALSE)
  hdr <- trimws(as.character(unlist(x[1, ], use.names = FALSE)))
  hdr[is.na(hdr)] <- ""
  x <- x[-1, , drop = FALSE]
  x[] <- lapply(x, as.character)
  # Columns without a name and without values (e.g. separators at the ends of the lines)
  keep <- nzchar(hdr) | vapply(x, function(v) !all(.empty(v)), logical(1))
  x <- x[keep]
  names(x) <- hdr[keep]
  rownames(x) <- NULL
  x
}

.num_comma <- "^\\s*[-+]?[0-9]+,[0-9]+([eE][-+]?[0-9]+)?\\s*$"
.num_point <- "^\\s*[-+]?[0-9]*\\.[0-9]+([eE][-+]?[0-9]+)?\\s*$"

#' Decimal commas in the columns `cols` (numbers with a comma, none with a point): made points
.dec_point <- function(df, cols) {
  if (length(cols) == 0) return(df)
  comma <- FALSE
  for (col in cols) {
    if (any(grepl(.num_point, df[[col]]))) return(df)
    comma <- comma || any(grepl(.num_comma, df[[col]]))
  }
  if (!comma) return(df)
  df[cols] <- lapply(df[cols], function(v) ifelse(grepl(.num_comma, v), sub(",", ".", v, fixed = TRUE), v))
  df
}

# -----  CHECKS  ------------------------------------------------------------------------------

.missing_columns <- function(have, required, what) {
  squash <- function(x) tolower(gsub("[[:space:]_]", "", x))
  unlist(lapply(required[!required %in% have], function(r) {
    similar <- have[squash(have) == squash(r)]
    paste0("The ", what, " has no column \"", r, "\"",
           if (length(similar) > 0) paste0(" (", .quote(similar), " is similar, but the name must be exactly \"",
                                            r, "\", including upper/lower case and spaces)"), ".")
  }))
}

#' Problems with the format of the two tables
#'
#' @param feat,inj The feature and injection tables (data frames of text, from `.read_table()`)
#' @returns A list: `errors` (the tables cannot be used until they are corrected) and `notes`
#' @export
check_tables <- function(feat, inj) {
  out <- function(errors, notes = character()) list(errors = errors, notes = notes)
  if (!"Alignment ID" %in% names(feat) && "File type" %in% names(feat) && "Alignment ID" %in% names(inj)) {
    return(out(paste("The two files seem to be swapped: the feature table (with \"Alignment ID\") was uploaded",
                     "as the injection table, and the injection table as the feature table.")))
  }
  # The columns: without them, nothing else can be checked
  errs <- c(.missing_columns(names(feat), feature_columns, "feature table"),
            .missing_columns(names(inj), injection_columns, "injection table"))
  for (t in list(list(names(feat), "feature table"), list(names(inj), "injection table"))) {
    d <- unique(t[[1]][duplicated(t[[1]])])
    if (length(d) > 0) errs <- c(errs, paste0("Column name(s) used more than once in the ", t[[2]], ": ", .some(d), "."))
    if (!all(nzchar(t[[1]]))) errs <- c(errs, paste0("The ", t[[2]], " has a column with values but no name."))
  }
  if (length(errs) > 0) return(out(errs))
  notes <- character()
  if (nrow(feat) == 0) errs <- c(errs, "The feature table has no features (rows below the column names).")
  if (nrow(inj) == 0) errs <- c(errs, "The injection table has no injections (rows below the column names).")

  # Features: unique IDs, names of the targeted features, an internal standard
  id <- feat[["Alignment ID"]]
  no_id <- .empty(id)
  if (any(no_id)) errs <- c(errs, paste0("\"Alignment ID\" is empty in ", sum(no_id), " row(s) of the feature table ",
                                         "(line ", .some(which(no_id) + 1), ")."))
  dup <- unique(id[duplicated(id) & !no_id])
  if (length(dup) > 0) errs <- c(errs, paste0("\"Alignment ID\" must be unique; used more than once: ", .some(dup), "."))
  cm <- trimws(feat[["Comment"]])
  no_name <- .empty(feat[["Metabolite name"]]) & !.empty(cm)
  if (any(no_name)) errs <- c(errs, paste0("\"Metabolite name\" is empty for feature(s) with a Comment (internal ",
                                           "standards and targeted compounds need a name): Alignment ID ", .some(id[no_name]), "."))
  if (!any(grepl("^IS(\\\\|$)", cm))) errs <- c(errs, paste0("No internal standard: at least one feature needs ",
                                                            "the Comment \"IS\" (or \"IS\\<group>\")."))

  # Injections: unique names, the File types, whole numbers of the order and the batch
  fn <- inj[["File name"]]
  no_fn <- .empty(fn)
  if (any(no_fn)) errs <- c(errs, paste0("\"File name\" is empty in ", sum(no_fn), " row(s) of the injection table ",
                                         "(line ", .some(which(no_fn) + 1), ")."))
  dup <- unique(fn[duplicated(fn) & !no_fn])
  if (length(dup) > 0) errs <- c(errs, paste0("\"File name\" must be unique; used more than once: ", .some(dup), "."))
  ft <- inj[["File type"]]
  bad_ft <- !ft %in% file_types
  if (any(bad_ft)) {
    vals <- table(ifelse(is.na(ft[bad_ft]), "(empty)", ft[bad_ft]))
    errs <- c(errs, paste0("\"File type\" must be Sample, QC, Blank or Standard (exactly so, including upper/lower ",
                           "case); found: ", paste0("\"", names(vals), "\" (", vals, ")", collapse = ", "), "."))
  }
  label <- ifelse(no_fn, paste0("line ", seq_along(fn) + 1), fn)
  for (col in c("Injection order", "Batch ID")) {
    v <- inj[[col]]
    x <- suppressWarnings(as.numeric(v))
    bad <- !is.finite(x) | x != round(x)
    if (any(bad)) errs <- c(errs, paste0("\"", col, "\" must be a whole number for every injection; it is empty or not ",
                                         "a whole number for: ", .some(paste0(label[bad], " (", ifelse(.empty(v[bad]), "empty", v[bad]), ")")), "."))
  }
  if ("Concentration" %in% names(inj)) {
    v <- inj[["Concentration"]]
    given <- !.empty(v)
    x <- suppressWarnings(as.numeric(v))
    bad <- given & (!is.finite(x) | x < 0)
    if (any(bad)) errs <- c(errs, paste0("\"Concentration\" must be a number of 0 or more (or empty); it is not for: ",
                                         .some(paste0(label[bad], " (", v[bad], ")")), "."))
    not_std <- given & !bad_ft & ft != "Standard"
    if (any(not_std)) errs <- c(errs, paste0("\"Concentration\" is only for calibration standards (File type Standard); ",
                                             "leave it empty for: ", .some(paste0(label[not_std], " (", ft[not_std], ")")), "."))
  }

  # The injections and the columns of peak areas
  clash <- intersect(fn, feature_columns)
  if (length(clash) > 0) errs <- c(errs, paste0("Injection(s) named like a required column of the feature table: ",
                                               .some(clash), ". Rename the injection(s)."))
  inj_cols <- intersect(names(feat), setdiff(fn, feature_columns))
  no_col <- setdiff(fn[!no_fn], c(names(feat), feature_columns))
  if (length(no_col) > 0) errs <- c(errs, paste0("Injection(s) of the injection table without a column of peak areas in the ",
                                                "feature table (the column name must be exactly the \"File name\"): ", .some(no_col), "."))
  extra <- setdiff(names(feat), c(feature_columns, fn))
  if (length(extra) > 0) notes <- c(notes, paste0("Column(s) of the feature table that are not injections of the ",
                                                 "injection table, kept as feature information: ", .some(extra), "."))
  neg <- logical(nrow(feat))
  for (col in inj_cols) {
    x <- suppressWarnings(as.numeric(feat[[col]]))
    neg <- neg | (!is.na(x) & x < 0)
  }
  if (any(neg)) errs <- c(errs, paste0("Negative peak areas in ", sum(neg), " feature(s): Alignment ID ", .some(id[neg]), "."))
  out(errs, notes)
}

# -----  CONVERSION  --------------------------------------------------------------------------

#' Read and check the two tables, and write them as an MS-DIAL alignment export
#'
#' @param feature_path,injection_path The feature and the injection table
#' @param out The text file to write (MS-DIAL layout); the concentrations, if any, are written to
#'   `concentration_file(out)`
#' @param feature_name,injection_name The original file names (for the file types)
#' @returns A list: `errors` (nothing is written when there are any) and `notes`
#' @export
to_msdial <- function(feature_path, injection_path, out, feature_name = basename(feature_path),
                      injection_name = basename(injection_path)) {
  unlink(c(out, concentration_file(out)))
  read <- function(path, name, key, what) {
    problem <- type_problem(name)
    if (!is.null(problem)) return(paste("The", what, "cannot be used:", problem))
    tryCatch(.read_table(path, name, key),
             error = function(e) paste0("The ", what, " (", name, ") could not be read: ", conditionMessage(e)))
  }
  feat <- read(feature_path, feature_name, "Alignment ID", "feature table")
  inj <- read(injection_path, injection_name, "File name", "injection table")
  errs <- c(if (is.character(feat)) feat, if (is.character(inj)) inj)
  if (length(errs) > 0) return(list(errors = errs, notes = character()))
  inj[] <- lapply(inj, trimws)
  feat <- .dec_point(feat, intersect(c("Average Rt(min)", "Average Mz", inj[["File name"]]), names(feat)))
  inj <- .dec_point(inj, intersect(c("Injection order", "Batch ID", "Concentration"), names(inj)))
  chk <- check_tables(feat, inj)
  if (length(chk$errors) > 0) return(chk)

  # The feature information first, then the peak areas (in the order of the feature table)
  fn <- inj[["File name"]]
  inj_cols <- names(feat)[names(feat) %in% fn]
  info_cols <- names(feat)[!names(feat) %in% fn]
  j <- inj[match(inj_cols, fn), , drop = FALSE]
  cls <- j[["Class"]]
  no_cls <- .empty(cls)
  cls[no_cls] <- j[["File type"]][no_cls]
  notes <- c(chk$notes, if (any(no_cls)) paste0("\"Class\" is empty for ", sum(no_cls), " injection(s): ",
                                               "their File type is used as their Class (e.g. \"QC\")."))
  # The 4 rows of the injection information above the column names, labelled in the last column
  # of the feature information (as MS-DIAL does)
  top <- matrix("", 5, length(info_cols) + length(inj_cols))
  top[1:4, length(info_cols)] <- c("Class", "File type", "Injection order", "Batch ID")
  k <- length(info_cols) + seq_along(inj_cols)
  top[1, k] <- cls
  top[2, k] <- j[["File type"]]
  top[3, k] <- j[["Injection order"]]
  top[4, k] <- j[["Batch ID"]]
  top[5, ] <- c(info_cols, inj_cols)
  data.table::fwrite(as.data.frame(top), out, sep = "\t", col.names = FALSE, quote = "auto")
  data.table::fwrite(feat[c(info_cols, inj_cols)], out, sep = "\t", col.names = FALSE, quote = "auto", na = "",
                     append = TRUE)

  if ("Concentration" %in% names(inj)) {
    given <- !.empty(inj[["Concentration"]])
    if (any(given)) {
      utils::write.table(data.frame(`File name` = fn[given], Concentration = as.numeric(inj[["Concentration"]][given]),
                                    check.names = FALSE),
                         concentration_file(out), sep = "\t", row.names = FALSE, quote = TRUE)
    }
  }
  # `columns`: the column of each injection in the feature table (the converted file has the feature
  # information first), for the read log
  list(errors = character(), notes = notes, columns = stats::setNames(match(inj_cols, names(feat)), inj_cols))
}
