# ============================================================================================ #
# QuaNTA from the command line
#
# The script runs the steps of the app one after the other: reading the data file, processing,
# exporting the tables and generating the report(s), with the settings below.
#
# Step by step:
#
# 1. Get the code: clone the QuaNTA repository, or download it from GitHub (Code > Download ZIP)
#    and unzip it. The "project folder" is the folder that contains `app/` and this file.
#
# 2. Install the software (once):
#    - R (the version of the Dockerfile, `FROM rocker/shiny:...`, or close to it);
#    - Quarto (https://quarto.org), for the reports;
#    - for the PDF report only: LaTeX, e.g. `quarto install tinytex` in a terminal.
#
# 3. Install the R packages (once), in R with the project folder as working directory:
#        install.packages("renv")
#        renv::restore(exclude = "SumExp")
#        install.packages("app/envs/SumExp_0.2.1.tar.gz", repos = NULL, type = "source")
#    (the same versions as the app; SumExp is QuaNTA's own package, installed from its file).
#
# 4. Fill in the settings in the three sections below: the data file, the output folder and the
#    project information (1), the processing options (2), and the steps and outputs (3).
#    Instead of section 2, `parameters_file` can point to a parameters file saved in the app
#    ("Download parameters") or structured like the example .yml file in the github repo; its settings replace those of this script.
#
# 5. Run the script from the project folder:
#    - in a terminal:    Rscript run_quanta.R
#      (on Windows, if `Rscript` is not found, use its full path, e.g.
#      "C:\Program Files\R\R-4.6.1\bin\Rscript.exe" run_quanta.R)
#    - or in R / RStudio, with the project folder as working directory:  source("run_quanta.R")
#
# 6. Follow the messages: each step prints its log ("==== Processing ====", ...). The script
#    stops at the first step that fails, with its messages above. Unlike the app, it does not ask
#    before processing: check the printed notes (e.g. a setting that was out of range and
#    corrected). At the end it prints "Done. The results are in <output folder>".
#
# 7. The results, in the output folder:
#      params.yml     the settings used (can be loaded in the app with "Load parameters")
#      input/         the data file as read
#      intermediate/  the read and processed data (.rds)
#      tables/        the exported tables (.xlsx)
#      reports/       the report(s)
# ============================================================================================ #

## ---- 1. Data file and project information ---------------------------------------------------
input_file         <- "example_data/QuaNTA_example_ESIpos.zip"   # .txt / .csv / .xlsx, or .zip / .gz of one
sheet              <- NULL     # For an .xlsx file with several sheets: the sheet name with the data
# Data of other tools than MS-DIAL: a feature table and an injection table (.csv / .tsv / .txt /
# .xlsx, or .zip / .gz of one), used instead of `input_file` when both are set; see the tutorial
# section "Other software tools", e.g. "example_data/generic_format/QuaNTA_example_features.csv"
feature_table      <- NULL
injection_table    <- NULL
output_dir         <- "quanta_output"                              # Created if missing
project_title      <- ""
user               <- ""
university         <- ""
concentration_unit <- "ng/mL"
free_text          <- ""   # Free text for the external report

## ---- 2. Processing options ------------------------------------------------------------------
# A parameters file saved in the app: its settings (project information and processing options)
# replace those of this script. NULL: the settings below.
parameters_file <- NULL   # e.g. "quanta_parameters_20261026.yml"

processing <- list(
  # Reading
  per_batch           = TRUE,    # Blank subtraction and calibration per batch (Batch ID)
  # Quality control
  vis_prenorm         = FALSE,   # Pre-normalize all peak areas but the IS by the volumetric IS (vIS)
  rm_outlier          = TRUE,    # Remove outlier samples (> 20% of the IS beyond 3 SD, log scale, or zero)
  rm_outlier_scope    = "no_calib", # "all" injections, or "no_calib": calibration samples always kept
  blank_filter        = TRUE,    # Blank filtering (after normalization, before blank subtraction)
  blank_filter_factor = 5,       # Kept when the study sample max (or mean) > factor x blank mean (>= 0)
  blank_filter_stat   = "max",   # "max" or "mean" of the study samples (not QCs or calibration standards)
  blank_subtract      = TRUE,    # Subtract the blank mean from the QCs and study samples
  rsd_filter          = FALSE,   # Remove features with a high QC RSD%
  rsd_filter_scope    = "both",  # "both", "targeted" or "nontargeted"
  rsd_max_targeted    = 30,      # Maximum QC RSD% of targeted features (1-80)
  rsd_max_nontargeted = 30,      # Maximum QC RSD% of non-targeted features (1-80)
  # Calibration
  optimize_cal_points = TRUE,    # Leave out calibration points above the highest sample
  set_minimum_number  = FALSE,  # With optimize_cal_points: extend the curves to more levels than 3 ...
  min_cal_points      = 3,       # ... namely this many (>= 3; a wish, used only with optimize_cal_points
                                 #     and set_minimum_number; see the app's help of the option)
  average_cal_reps    = TRUE,    # Average calibration replicates per batch (one point per level and batch)
  r2_filter           = FALSE,   # Minimum R2 of the calibration curves ...
  min_r2              = 0.99,    # ... namely this (0-1)
  linear_only         = FALSE,   # Linear models only (no quadratic)
  linear_range_tol    = 20,      # ULOQ of linear curves: top levels deviating more than this % (5-30)
                                 # when back-calculated are above the linear range (log: SCALiR)
  enforce_linear_range = FALSE,  # Cut the curves at the ULOQ and refit them
  log_calibration     = FALSE,   # Straight lines in log-log scale (weighting 1, no quadratic curves)
  weight              = "largestR2",              # "largestR2", "1", "1_div_x" or "1_div_x2"
  llox_method         = "pt_signal_mean",         # "pt_signal_mean" or "pt_signal_mean_plus_sd"
  use_rsd20           = FALSE,   # The LLOQ level must also have an RSD% <= 20%
  impute_llox         = FALSE,   # Values below the LOD/LLOQ: LLOQ/4, LLOQ/2 (FALSE: n.d. / n.q.)
  # Closest RT normalization: IS groups (Comment IS\<group>) and IS (names) NOT used for the
  # features outside their group, e.g. list("PFAS") and list("Atrazine-d5_IS"); empty: all used
  closest_rt_excluded_groups = list(),
  closest_rt_excluded_is     = list()
)

## ---- 3. Steps and outputs -------------------------------------------------------------------
steps <- c(read = TRUE, process = TRUE, export = TRUE, internal_report = TRUE, external_report = FALSE)
# Normalization of the exported tables and the reports: "auto" (the method with the lowest
# median QC RSD%), "loess_norm", "closest_norm", "mvis_norm" or "raw"
norm_method <- "auto"
# Also export the features detected in no study sample (FALSE: left out of the tables; listed in
# the processing history as "Not detected")
keep_excluded <- FALSE


# ============================================================================================ #
# Nothing to change below
# ============================================================================================ #
project_dir <- normalizePath(".", winslash = "/")
app_dir <- file.path(project_dir, "app")
if (!file.exists(file.path(app_dir, "projlib", "msdial.R"))) {
  stop("Run this script from the project folder (the folder that contains app/ and run_quanta.R).")
}
options(box.path = app_dir)
box::use(settings = projlib/settings)
abs_path <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
# Quoted for the command line of the system (paths with spaces)
quote_arg <- function(x) shQuote(x, type = if (.Platform$OS.type == "windows") "cmd" else "sh")

# Settings of a parameters file saved in the app
user_info <- list(project_title = project_title, user = user, university = university,
                  concentration_unit = concentration_unit, free_text = free_text)
if (!is.null(parameters_file)) {
  if (!file.exists(parameters_file)) stop("Parameters file not found: ", parameters_file)
  pf <- settings$read_parameters_file(parameters_file)
  for (k in names(user_info)) if (!is.null(pf[[k]])) user_info[[k]] <- as.character(pf[[k]])
  if (is.list(pf$processing)) {
    processing <- utils::modifyList(processing, pf$processing)
    # Lists of names: replaced as a whole (`modifyList()` would merge them element by element)
    for (k in c("closest_rt_excluded_groups", "closest_rt_excluded_is")) {
      if (!is.null(pf$processing[[k]])) processing[[k]] <- as.list(unlist(pf$processing[[k]]))
    }
  }
  cat("Settings from", parameters_file, "\n")
}

# Output folders
out <- abs_path(output_dir)
dirs <- c(input = "input", intermediate = "intermediate", tables = "tables", report = "reports")
dirs <- vapply(dirs, function(d) { p <- file.path(out, d); dir.create(p, recursive = TRUE, showWarnings = FALSE); p }, "")

# The data file, ready for reading in input/ (as in the app): a .zip / .gz unpacked, an .xlsx sheet
# converted to text, text not separated by tabs (or in UTF-16, or with decimal commas) rewritten
# The tables of other tools: read-msdial.R checks them and writes them as an MS-DIAL file into input/
tables <- list(feature_table = "", injection_table = "")
if (!is.null(feature_table) && !is.null(injection_table)) {
  for (f in c(feature_table, injection_table)) if (!file.exists(f)) stop("Table not found: ", f)
  tables <- list(feature_table = abs_path(feature_table), injection_table = abs_path(injection_table))
  data_file <- file.path(dirs[["input"]], paste0(tools::file_path_sans_ext(basename(feature_table), compression = TRUE), ".txt"))
} else {
  if (!file.exists(input_file)) stop("Data file not found: ", input_file)
  box::use(prep = projlib/input_file)
  prepared <- prep$prepare(abs_path(input_file), basename(input_file), dirs[["input"]], sheet = sheet)
  if (!is.null(prepared$sheets)) {
    stop("The workbook has several sheets; set `sheet` to the one with the data: ",
         paste0("\"", prepared$sheets, "\"", collapse = ", "))
  }
  if (length(prepared$notes) > 0) cat(paste0(prepared$notes, "\n"), sep = "")
  data_file <- prepared$path
}

# The parameters file of the scripts
params_file <- file.path(out, "params.yml")
yaml::write_yaml(c(user_info,
                   list(input_file = abs_path(data_file), intermediate_dir = dirs[["intermediate"]],
                        table_dir = dirs[["tables"]], report_dir = dirs[["report"]],
                        # "data.xlsx [Sheet1]" for a sheet of a workbook, as in the app
                        dataset = if (exists("prepared")) prepared$label else basename(data_file),
                        processing = processing), tables),
                 params_file)
cat("Parameters file written:", params_file, "\n")
Sys.setenv(QUANTA_PARAMS_FILE = params_file, R_BOX_PATH = app_dir, APP_ROOT = app_dir)

# Run one script; stop when it fails
run <- function(what, script, args = character()) {
  cat("\n==== ", what, " ====\n", sep = "")
  status <- system2("Rscript", c(quote_arg(file.path(app_dir, "scripts", script)), args))
  if (!identical(as.integer(status), 0L)) stop(what, " failed (exit status ", status, "); see the messages above.")
}
if (steps[["read"]]) run("Reading the data file", "read-msdial.R")
if (steps[["process"]]) run("Processing", "process.R")

# The normalization method: "auto" is the best one found by processing
base <- tools::file_path_sans_ext(basename(data_file))
method <- norm_method
if (identical(method, "auto") && (steps[["internal_report"]] || steps[["external_report"]])) {
  tr <- readRDS(file.path(dirs[["intermediate"]], paste0(base, "to_report.rds")))
  method <- tr[["best normalization"]]
  cat("\nNormalization of the exports and reports:", method, "\n")
}
if (steps[["export"]]) run("Exporting the tables", "export_data.R", c(paste0("--norm_method=", norm_method),
                                                                      paste0("--keep_excluded=", keep_excluded)))

# Reports (each rendered in a private copy of the report sources, as in the app)
render <- function(what, qmd, format, type) {
  time <- Sys.time()
  out_name <- paste0(base, "-", method, "-", type, "_", format(time, "%Y%m%d_%H%M%S"), ".", format)
  job <- list(reports_dir = file.path(app_dir, "reports"), work_dir = file.path(out, paste0("render_", type)),
              qmd = qmd, output_format = format, out_name = out_name, out_dir = dirs[["report"]],
              execute_params = list(norm_method = method, interactive_plot = FALSE,
                                    project_title = user_info$project_title,
                                    generated_at = format(time, "%Y-%m-%d %H:%M:%S %Z"), on_serve = FALSE))
  job_file <- file.path(out, paste0("job_", type, ".rds"))
  saveRDS(job, job_file)
  on.exit(unlink(job_file))
  run(what, "render_report.R", paste0("--job=", quote_arg(job_file)))
}
if (steps[["internal_report"]]) render("Internal report (HTML)", "report-internal.qmd", "html", "internal")
if (steps[["external_report"]]) render("External report (PDF)", "report-external.qmd", "pdf", "external")

cat("\nDone. The results are in", out, "\n")
