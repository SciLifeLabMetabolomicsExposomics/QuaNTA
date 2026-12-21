# ------------------------------------------------------------------------------------------- #
# Read a parsed MS-Dial file, process, and save the data to an `rds` file
# During processing for quality control, the intermediate data is saved to an `rds` file
# ------------------------------------------------------------------------------------------- #

#  -----  COMMAND LINE OPTIONS  ------------------------------------------------
# The options are used to control the processing steps
option_list <- rlang::list2(
  optparse::make_option(
    c("--optimize_cal_points"),
    type = "logical", default = TRUE,
    help = "Optimize cal curves to exclude points outside sample range [default: %default]"
  ),
  optparse::make_option(
    c("--min_cal_points"),
    type = "integer", default = 3,
    help = paste(
      "With `--optimize_cal_points`: the number of calibration levels a curve is extended to when",
      "possible (a wish: a curve needs 3 levels from the LLOQ to be valid; never above the ULOQ with",
      "`--enforce_linear_range`, where levels below the LLOQ are taken instead) [default: %default]"
    )
  ),
  optparse::make_option(
    c("--rm_outlier"),
    type = "logical", default = TRUE,
    help = "Quality control: remove outlier samples [default: %default]"
  ),
  optparse::make_option(
    c("--rm_outlier_scope"),
    type = "character", default = "no_calib",
    help = paste(
      "Samples that can be removed as outliers: `all` injections, or `no_calib` (all but the",
      "calibration samples, which are always kept) [default: %default]"
    )
  ),
  optparse::make_option(
    c("--r2_filter"),
    type = "logical", default = FALSE,
    help = "Calibration curves with an R2 below `--min_r2` are not valid [default: %default]"
  ),
  optparse::make_option(
    c("--min_r2"),
    type = "double", default = 0.99,
    help = "Minimum R2 of a calibration curve, with `--r2_filter` [default: %default]"
  ),
  optparse::make_option(
    c("--linear_only"),
    type = "logical", default = FALSE,
    help = "Fit linear calibration models only, no quadratic ones [default: %default]"
  ),
  optparse::make_option(
    c("--enforce_linear_range"),
    type = "logical", default = FALSE,
    help = paste(
      "Cut the calibration curves at their ULOQ, the top of their linear range, and refit them (with",
      "`--optimize_cal_points` and `--min_cal_points`, a cut curve with fewer levels takes levels below",
      "the LLOQ, above the LOD, as far as there are). The ULOQ is located also",
      "without this option: for linear curves, the top levels whose back-calculated mean deviates more",
      "than `--linear_range_tol` % from the nominal concentration are left out (down to 3 levels); with",
      "`--log_calibration`, by SCALiR [default: %default]"
    )
  ),
  optparse::make_option(
    c("--linear_range_tol"),
    type = "double", default = 20,
    help = "Maximum deviation (%, 5-30) of the top level of a linear curve, for its ULOQ [default: %default]"
  ),
  optparse::make_option(
    c("--vis_prenorm"),
    type = "logical", default = FALSE,
    help = paste(
      "Pre-normalize all peak areas (not of the IS) by the volumetric internal standard(s): area / vIS",
      "area of the sample * average vIS area of all injections; several vIS one after the other",
      "[default: %default]"
    )
  ),
  optparse::make_option(
    c("--average_cal_reps"),
    type = "logical", default = TRUE,
    help = paste(
      "Average the calibration point replicates within each batch of the data file (one point per level",
      "and batch). Processed per batch (`--per_batch` of read-msdial.R), each batch is calibrated with its",
      "own averaged points; otherwise the curve of all samples has one point per level and batch. Needs",
      "`--use_rsd20=FALSE` and `--llox_method=pt_signal_mean` (set so) [default: %default]"
    )
  ),
  optparse::make_option(
    c("--log_calibration"),
    type = "logical", default = FALSE,
    help = paste(
      "Fit the calibration curves as straight lines in log-log scale: ln(signal) on ln(concentration),",
      "weight 1, no quadratic models (`--weight` and `--linear_only` are then not used); the ULOQ is",
      "found by SCALiR [default: %default]"
    )
  ),
  optparse::make_option(
    c("--weight"),
    type = "character", default = "largestR2",
    help = paste(
      "Weighting method for calibration curve fitting.",
      "Possible values are: `largestR2`, `1`, `1_div_x`, `1_div_x2`.",
      "[default: %default]"
    )
  ),
  optparse::make_option(
    c("--llox_method"),
    type = "character", default = "pt_signal_mean",
    help = "Method to compute LOD/LLOQ"
  ),
  optparse::make_option(
    c("--use_rsd20"),
    type = "logical", default = FALSE,
    help = "Use RSD% 20% threshold for LLOQ [default: %default]"
  ),
  optparse::make_option(
    c("--impute_llox"),
    type = "logical", default = FALSE,
    help = paste(
      "Replace values with a signal below the LOD signal by LLOQ/4, below the average signal of the LLOQ level by LLOQ/2. With FALSE,",
      "they have no value and are reported as `n.d.` and `n.q.` [default: %default]"
    )
  ),
  optparse::make_option(
    c("--blank_filter"),
    type = "logical", default = TRUE,
    help = "Quality control: blank filtering [default: %default]"
  ),
  optparse::make_option(
    c("--blank_filter_factor"),
    type = "double", default = 5,
    help = "Blank filtering factor [default: %default]"
  ),
  optparse::make_option(
    c("--blank_filter_stat"),
    type = "character", default = "max",
    help = paste(
      "Blank filtering: a feature is kept when this statistic of the study samples (not QCs or calibration",
      "standards) is above the factor times the blank mean. Possible values are: `max`, `mean`. [default: %default]"
    )
  ),
  optparse::make_option(
    c("--blank_subtract"),
    type = "logical", default = TRUE,
    help = paste(
      "Subtract the blank mean (per batch) from the QCs and study samples. FALSE: the 'blank-subtracted'",
      "data versions are the normalized data as they are (calibration and exports on them) [default: %default]"
    )
  ),
  optparse::make_option(
    c("--rsd_filter"),
    type = "logical", default = FALSE,
    help = "Quality control: remove features with a QC RSD% above a threshold [default: %default]"
  ),
  optparse::make_option(
    c("--rsd_filter_scope"),
    type = "character", default = "both",
    help = paste(
      "Features the QC RSD% filter applies to.",
      "Possible values are: `both`, `targeted`, `nontargeted`. [default: %default]"
    )
  ),
  optparse::make_option(
    c("--rsd_max_targeted"),
    type = "double", default = 30,
    help = "Maximum QC RSD% (0-80) of targeted features [default: %default]"
  ),
  optparse::make_option(
    c("--rsd_max_nontargeted"),
    type = "double", default = 30,
    help = "Maximum QC RSD% (0-80) of non-targeted features [default: %default]"
  )
)
opt_parser <- optparse::OptionParser(
  option_list = option_list,
  usage = "Usage: %prog [options]",
  description = "Process MS-Dial parsed data and save the results."
)
params <- optparse::parse_args(opt_parser)
# The `processing:` section of the parameters file (e.g. saved in the app) for the options not
# given on the command line; values checked as in the app (projlib/settings.R)
options(box.path = Sys.getenv("R_BOX_PATH", "app/")) # Path to project local libraries
box::use(settings = projlib / settings)
params <- settings$options_with_parameters_file(params, "proc")
# IS groups and IS left out of Closest RT normalization outside their groups (the app's popup)
closest_rt_excluded <- settings$closest_rt_exclusions()
# Averaged calibration points have no replicates within a batch: no RSD% at the LLOQ level and
# no SD of the zero calibrant (the app disables those options then)
settings_overridden <- character()   # For the event log (below)
if (isTRUE(params$average_cal_reps)) {
  if (isTRUE(params$use_rsd20)) settings_overridden <- c(settings_overridden, "RSD% <= 20% for the LLOQ not used")
  if (params$llox_method != "pt_signal_mean") {
    settings_overridden <- c(settings_overridden, "LOD/LLOQ method `pt_signal_mean` used instead of `pt_signal_mean_plus_sd`")
  }
  if (isTRUE(params$use_rsd20) || params$llox_method != "pt_signal_mean") {
    cat("Averaged calibration points: the RSD% 20% threshold is not used and the LOD/LLOQ method is",
        "`pt_signal_mean` (no replicates to compute an SD or RSD%).\n")
  }
  params$use_rsd20 <- FALSE
  params$llox_method <- "pt_signal_mean"
}
# Calibration levels of a curve: at least 3 from the LLOQ upwards (a curve with fewer is not
# valid); `--min_cal_points` is a wish, used only with `--optimize_cal_points`: the number of
# levels an optimized curve is extended to when possible. It never makes a curve invalid and
# never moves the ULOQ.
CAL_MIN_LEVELS <- 3L
CAL_WISH_LEVELS <- if (isTRUE(params$optimize_cal_points)) {
  max(CAL_MIN_LEVELS, suppressWarnings(as.integer(params$min_cal_points)), na.rm = TRUE)
} else CAL_MIN_LEVELS
cat(
  "\nProcessing parameters:\n",
  "  - vIS pre-normalization: ", isTRUE(params$vis_prenorm), "\n",
  "  - Average calibration replicates per batch: ", isTRUE(params$average_cal_reps), "\n",
  "  - Optimize cal points: ", params$optimize_cal_points, "\n",
  "  - Minimum number of cal points (wish, with Optimize): ",
  if (isTRUE(params$optimize_cal_points)) CAL_WISH_LEVELS else "not used (Optimize off)", "\n",
  "  - Linear models only: ", params$linear_only, "\n",
  "  - Linear range: max. ", params$linear_range_tol, "% deviation of the top level; curves cut at the ULOQ: ",
  isTRUE(params$enforce_linear_range), "\n",
  "  - Minimum R2 of calibration curves: ",
  if (isTRUE(params$r2_filter)) params$min_r2 else "none", "\n",
  "  - Outlier removal:", params$rm_outlier,
  if (isTRUE(params$rm_outlier)) paste0(" (", if (identical(params$rm_outlier_scope, "no_calib")) "calibration samples kept" else "all injections", ")"),
  "\n",
  "  - Log scale for calibration:", params$log_calibration, "\n",
  "  - Weight method:", params$weight, "\n",
  "  - LOD/LLOQ method: ", params$llox_method, "\n",
  "  - Use RSD% 20% for LLOQ: ", params$use_rsd20, "\n",
  "  - Values below the LOD/LLOQ: ",
  if (!isFALSE(params$impute_llox)) "replaced (LLOQ/4, LLOQ/2)" else "n.d. / n.q. (no value)", "\n",
  "  - Blank filtering: ", params$blank_filter, "\n",
  "  - Blank filtering factor: ", paste0(params$blank_filter_factor, " (", params$blank_filter_stat, " of the study samples)"), "\n",
  "  - Blank subtraction: ", isTRUE(params$blank_subtract), "\n",
  "  - QC RSD% filtering: ", params$rsd_filter,
  if (isTRUE(params$rsd_filter)) {
    paste0(" (max. ", paste(c(
      if (params$rsd_filter_scope %in% c("both", "targeted")) paste0("targeted ", params$rsd_max_targeted, "%"),
      if (params$rsd_filter_scope %in% c("both", "nontargeted")) paste0("non-targeted ", params$rsd_max_nontargeted, "%")
    ), collapse = ", "), ")")
  }, "\n"
)
stopifnot(
  "`--rsd_filter_scope` must be `both`, `targeted` or `nontargeted`." =
    params$rsd_filter_scope %in% c("both", "targeted", "nontargeted"),
  "`--blank_filter_stat` must be `max` or `mean`." = params$blank_filter_stat %in% c("max", "mean"),
  "The minimum R2 must be between 0 and 1." =
    !isTRUE(params$r2_filter) || (params$min_r2 >= 0 && params$min_r2 <= 1),
  "The maximum QC RSD% must be between 0 and 80." =
    all(c(params$rsd_max_targeted, params$rsd_max_nontargeted) >= 0 &
          c(params$rsd_max_targeted, params$rsd_max_nontargeted) <= 80)
)

#  -----  LIBRARIES AND FILES  -------------------------------------------------
# Load packages and project local libraries
options(box.path = Sys.getenv("R_BOX_PATH", "app/")) # Path to project local libraries
box::use(
  SumExp, # Light SummarizedExperiment, `[`
  projlib / msdial, # Handle MS-Dial files
  util = projlib / msdial_utils, # Utility functions for MS-Dial data
  projlib / proc, # Processing functions
  projlib / show, # Data of the app's figures and tables (prepared at the end)
  projlib / history, # What happened to each feature and sample (from the event log)
)
# Get the input file name provided by the user
user_inputs <- msdial$get_user_input("input_file", "intermediate_dir")

# Output files
FILE <- rlang::list2(
  # Processed data
  proc = msdial$get_raw_data_file_name(user_inputs, suffix = "proc"),
  # Intermediate status of the data for reporting
  to_rep = msdial$get_raw_data_file_name(user_inputs, suffix = "to_report"),
  # The app's copy (see `prepare_app_data()`)
  app = msdial$get_raw_data_file_name(user_inputs, suffix = "app"),
)
# Those of an earlier run go first: a run that stops would otherwise leave them next to new results
unlink(c(FILE$proc, FILE$to_rep, FILE$app,
         Sys.glob(sub("\\.rds$", "*.rds", msdial$get_raw_data_file_name(user_inputs, suffix = "page4_"))),
         unlist(lapply(c("norm", "blk"), \(k) Sys.glob(sub("\\.rds$", "*.rds", msdial$full_matrix_file(user_inputs, k, "")))))))
progress <- util$progress   # How far the processing has come, for the progress bar of the app
cat("\nProcessing steps are started.\n")
progress(1)
# Read the parsed data by `read-msdial.R`. If not available, warn the user
# This 'proc_sumexp' is the main data object that will undergo processing.
proc_sumexp <- msdial$read_parsed_msdial_data(user_inputs)
progress(5)
# Data without blank samples: no blank filtering and no blank subtraction (the app greys them out)
blank_settings_off <- !any(util$ctrl_smpl_cat(proc_sumexp) == "Blank") &&
  (isTRUE(params$blank_filter) || isTRUE(params$blank_subtract))
if (!any(util$ctrl_smpl_cat(proc_sumexp) == "Blank")) {
  if (blank_settings_off) cat("No blank samples in the data: blank filtering and blank subtraction are not done.\n")
  params$blank_filter <- FALSE
  params$blank_subtract <- FALSE
}

# no calibration points model
IS_NON_TARGET_MODE <- SumExp::metadata(proc_sumexp)$is_non_target_mode
stopifnot(!is.null(IS_NON_TARGET_MODE))

# For reports, store intermediate data during quality control steps.
# The list `to_report` contains:
# - `params`: Command-line options for the processing
# - `Completed`: A logical flag indicating whether the processing was completed
# - `is_non_target_mode`: A logical flag indicating if it is non-target mode
# - `blank_filter_factor`: The factor used for blank filtering (default: 5)
# - `before normalization`: `SumExp` object of all features and samples before normalization,
#       without its values (see `util$without_values()`)
# - `internal std. before qc`: `SumExp` object of internal standard features before QC
# - `is failed internal std.`: A logical vector flagging failed internal standards.
#       length() == nrow(`internal std. before qc`)
# - `number of outlier internal std. per sample`: Count of outlying internal standards per sample
#       length() == ncol(`internal std. before qc`)
# - `is outlier sample`: A logical vector flagging outlier samples
#       length() == ncol(`internal std. before qc`)
# - `imputed IS zeros`: The zeros of the internal standards replaced for the normalization:
#       `feature_id`, `sample_id`, `sample_type`, `value`, `fallback` (mean of all samples used)
# - `excluded categories in normalization`: Sample categories excluded from normalization
# - `LOESS fit`: A list of LOESS models for each sample. Output of `proc$get_loess_fit()`
# - `multivariate IS-PCA`: Factor, loadings, etc. of `proc$multivariate_is_pca_normalization()`
#       (absent when it could not be computed)
# - `median RSD% per normalization`: Named vector of the median RSD% of replicates per matrix ID
# - `median RSD% basis`: Sample category of those replicates: "QC", "CalCurve" or NA (none)# - `normalized`: `SumExp` object of the internal standards and targeted compounds after
#       normalization (before blank filtering), all data versions. All features of a version are
#       in the files of `msdial$full_matrix_file()`; see `msdial$read_full_normalized()` and
#       `msdial$read_full_blank_subtracted()`
# - `full data`: The features and samples of those files
# - `qc rsd filter`: Settings of the QC RSD% filter (`enabled`, `scope`, `max_targeted`,
#       `max_nontargeted`) and whether it was `skipped` (with `skip_reason`)
# - `removed features`: Features removed by the blank filter or the QC RSD% filter, per matrix:
#       `mat_id`, `feature_id`, `feature_name`, `targeted`, `reason`, `qc_rsd`
# - `matrix ids to blk subt`: IDs of matrices that underwent blank subtraction
# - `events`: What happened to the features, samples and batches (see `log_event()`)
# - `feature history`, `sample history`: The same per feature and per sample (see `history.R`)
to_report <- rlang::list2(
  "params" = params,
  "Completed" = FALSE,
  "is_non_target_mode" = IS_NON_TARGET_MODE,
  "blank_filter" = params$blank_filter,
  "blank_filter_factor" = params$blank_filter_factor,
)

#' The event log: what happened to a feature, sample or batch on the way, mostly where the data
#' did not allow the usual way (a fallback) or something was removed. One row per event; the
#' exported history tables, the internal report and the app are made from it.
#'
#' @param step The processing step, e.g. "Blank filter"
#' @param scope "feature", "sample", "batch" or "run" (the whole processing)
#' @param id The IDs of the features or samples (row / column names), batch IDs, or a name
#' @param event What happened, e.g. "Removed"
#' @param detail Why or how (one per `id`, or one for all)
#' @param kind "removed", "fallback", "changed" or "note"
#' @param mat_id The data version (matrix ID, e.g. "loess_norm"), `NA` for all
#' @param batch_id The batch, `NA` for all (or the global calibration)
events <- list()
log_event <- function(step, scope, id, event, detail = NA_character_, kind = "note",
                      mat_id = NA_character_, batch_id = NA_character_) {
  if (length(id) == 0) return(invisible())
  events[[length(events) + 1]] <<- tibble::tibble(
    step = step, scope = scope, id = as.character(id), mat_id = mat_id, batch_id = as.character(batch_id),
    kind = kind, event = event, detail = as.character(detail)
  )
  invisible()
}
if (length(settings_overridden) > 0) {
  log_event("Settings", "run", "Average calibration replicates", "Setting not used", settings_overridden, "fallback")
}
if (isTRUE(params$log_calibration) && params$weight != "1") {
  log_event("Settings", "run", "Log-scale calibration", "Setting not used",
            paste0("Weighting `1` used instead of `", params$weight, "` (the only one in log scale)"), "fallback")
}
# "Linear models only" is not logged: log-scale curves are always straight lines
if (blank_settings_off) {
  log_event("Settings", "run", "Blank filter and subtraction", "Setting not used",
            "No blank samples in the data", "fallback")
}


#  -----  NORMALIZATION USING INTERNAL STANDARDS  ------------------------------

#  -----  PRE-NORMALIZATION BY THE VOLUMETRIC INTERNAL STANDARD(S)  -------------
# `--vis_prenorm`: every peak area (not of the IS) is divided by the vIS area of its sample and
# multiplied by the average vIS area of all injections; with several vIS, one after the other.
# The IS and the vIS themselves are not changed (by any vIS). A sample without a vIS value (0 or
# missing) is not corrected by that vIS.
if (isTRUE(params$vis_prenorm)) {
  vis_rows <- which(util$std_type(proc_sumexp) %in% "vIS")
  if (length(vis_rows) == 0) {
    cat("vIS pre-normalization: no volumetric internal standard in the data; skipped.\n")
  } else {
    raw0 <- proc_sumexp[["raw"]]
    out <- raw0
    # Neither the vIS nor the IS are corrected
    not_vis <- !seq_len(nrow(raw0)) %in% vis_rows & !util$is_internal_std(proc_sumexp)
    # The samples left uncorrected by each vIS (named by the vIS), for the internal report and the app
    not_corrected <- list()
    for (v in vis_rows) {
      vis <- raw0[v, ]
      ok <- is.finite(vis) & vis > 0
      factor <- ifelse(ok, mean(vis[ok]) / vis, 1)
      out[not_vis, ] <- sweep(out[not_vis, , drop = FALSE], 2, factor, `*`)
      cat("vIS pre-normalization by ", rownames(raw0)[v], " (average area ", signif(mean(vis[ok]), 4), ")",
          if (any(!ok)) paste0("; ", sum(!ok), " sample(s) without a vIS value not corrected"), ".\n", sep = "")
      if (any(!ok)) {
        not_corrected[[SumExp::row_df(proc_sumexp)$feature_name[v]]] <- as.character(SumExp::col_df(proc_sumexp)$sample_name[!ok])
        log_event("vIS pre-normalization", "sample", colnames(raw0)[!ok], "Not corrected",
                  paste0("No value (0 or missing) of the vIS ", SumExp::row_df(proc_sumexp)$feature_name[v]), "fallback")
      }
    }
    proc_sumexp[["raw"]] <- labelled::set_label_attribute(out, "Raw (vIS pre-normalized)")
    to_report[["vIS prenormalization"]] <- SumExp::row_df(proc_sumexp)$feature_name[vis_rows]
    to_report[["samples without vIS value"]] <- not_corrected
  }
}

# (Only its features and samples are used: no peak areas)
to_report[["before normalization"]] <- util$without_values(proc_sumexp)

# Without internal standards: no IS check, outlier check or normalization; only the raw data goes
# on (blank filter and subtraction, QC RSD% filter, calibration). The IS entries of `to_report`
# are kept, empty, for the app and the reports
HAS_IS <- any(util$is_internal_std(proc_sumexp))
to_report[["no internal standards"]] <- !HAS_IS
if (!HAS_IS) {
  cat("No internal standards in the data: no IS check, outlier check or normalization (raw data only).\n")
  log_event("Normalization", "run", "Internal standards", "Not done",
            "No internal standards in the data: no IS check, outlier check or normalization; raw data only",
            "fallback")
}
# Extract internal standard features
internal_std_se <- local(
  envir = list(se = proc_sumexp),
  {
    se <- se[util$is_internal_std(se), ]
    se[order(util$retention_time(se)), ] # Sort by average retention time
  }
)
# For reports, store intermediate data during quality control steps.
to_report[["internal std. before qc"]] <- internal_std_se

##  FAILED INTERNAL STANDARDS  -----------------------------

num_zeros <- proc$count_zeros_per_feature(internal_std_se[["raw"]])
# Mark features with > 10% zeros
is_failed <- num_zeros > ncol(internal_std_se) * 0.1
to_report[["is failed internal std."]] <- is_failed
log_event("Failed internal standards", "feature", rownames(internal_std_se)[is_failed], "Removed",
          sprintf("Zero in %d of %d injections (%.1f%%; more than 10%%)", num_zeros[is_failed],
                  ncol(internal_std_se), 100 * num_zeros[is_failed] / ncol(internal_std_se)), "removed")
# Remove failed internal standard features
is_failed_in_proc_sumexp <- rownames(proc_sumexp) %in% rownames(internal_std_se)[is_failed]
proc_sumexp <- proc_sumexp[!is_failed_in_proc_sumexp, ]
internal_std_se <- internal_std_se[!is_failed, ]
if (HAS_IS && nrow(internal_std_se) == 0) {
  stop("All ", length(is_failed), " internal standards failed (zero values in more than 10% of the ",
       "injections): the data cannot be normalized. Check the internal standards in the file.",
       call. = FALSE)
}
cat("Internal standards check done (N = ", sum(is_failed), " failed have been removed).\n", sep = "")

##  OUTLIER SAMPLE REMOVAL  --------------------------------

# Outliers are always found and listed (app and report 3.4); they are removed only with
# `--rm_outlier`. Otherwise they stay in the data and are marked in the exported tables. The mean
# and SD of each IS are always of all injections (all batches), also when processed per batch.
{
  # Number of outlying internal standard features per sample
  n_out <- proc$count_outliers_per_sample(internal_std_se, "raw", times = 3)
  n_internal_std <- nrow(internal_std_se)
  # Outlier samples: number of outlying features > 20% of the total number of features
  is_outlier <- n_out > (0.2 * n_internal_std)
  to_report[["outliers removed"]] <- isTRUE(params$rm_outlier)
  to_report[["outliers per batch"]] <- FALSE   # Always global (the app and the report read it for older files)
  # `--rm_outlier_scope=no_calib`: the calibration samples are always kept (they still count for
  # the mean and SD of the internal standards)
  if (isTRUE(params$rm_outlier) && identical(params$rm_outlier_scope, "no_calib")) {
    is_cal <- util$ctrl_smpl_cat(internal_std_se) == "CalCurve"
    if (any(is_outlier & is_cal)) {
      cat("Calibration samples kept although outlying (option): ", sum(is_outlier & is_cal), "\n", sep = "")
      kept <- is_outlier & is_cal
      log_event("Outlier samples", "sample", names(is_outlier)[kept], "Kept although outlying",
                sprintf("%d of %d IS outlying or missing; calibration samples are kept (option)",
                        n_out[kept], n_internal_std), "fallback")
    }
    is_outlier[is_cal] <- FALSE
  }
  to_report[["number of outlier internal std. per sample"]] <- n_out
  to_report[["is outlier sample"]] <- is_outlier
  to_report[["number of internal std. for outliers"]] <- n_internal_std

  if (!isTRUE(params$rm_outlier)) {
    # Kept: marked in the exported tables (row "Outlier sample (N/Tot failed IS)", red columns)
    log_event("Outlier samples", "sample", names(is_outlier)[is_outlier], "Flagged, not removed",
              sprintf("%d of %d IS beyond 3 SD (log scale) or missing; the limit is 20%%. Not removed (option off)",
                      n_out[is_outlier], n_internal_std), "fallback")
    SumExp::col_df(proc_sumexp)[["is_outlier_flag"]] <- ifelse(
      is_outlier[colnames(proc_sumexp)] %in% TRUE,
      sprintf("Outlier sample (%d/%d failed IS)", as.integer(n_out[colnames(proc_sumexp)]), n_internal_std), "")
    cat("Outlier samples (N = ", sum(is_outlier), ") found but not removed (option off).\n", sep = "")
  } else {
  log_event("Outlier samples", "sample", names(is_outlier)[is_outlier], "Removed",
            sprintf("%d of %d IS beyond 3 SD (log scale) or missing; the limit is 20%%",
                    n_out[is_outlier], n_internal_std), "removed")
  if (any(is_outlier)) {
    # Exclude the outlying samples
    stopifnot(identical(names(is_outlier), colnames(internal_std_se)))
    internal_std_se <- internal_std_se[, !is_outlier]
    stopifnot(identical(names(is_outlier), colnames(proc_sumexp)))
    proc_sumexp <- proc_sumexp[, !is_outlier]
    cat("Outlier samples (N = ", sum(is_outlier), ") are removed.\n", sep = "")
  } else {
    cat("No outlier samples are found.\n")
  }
  }
}

##  ZEROS OF THE INTERNAL STANDARDS  -----------------------
# The remaining zeros of the IS (not failed, in the samples kept) replaced by the mean of the
# same sample type; when the IS has no value in that type, by its mean in all samples. Only in
# the IS used for the normalization (after the outlier check: a zero there counts as outlying)
imputed <- proc$impute_zeros_with_mean_of_same_type(internal_std_se, "raw")
internal_std_se <- imputed$se
to_report[["imputed IS zeros"]] <- imputed$imputed
is_name <- stats::setNames(SumExp::row_df(internal_std_se)$feature_name, rownames(internal_std_se))
local({
  imp <- imputed$imputed
  nm <- unname(is_name[imp$feature_id])
  log_event("Zeros of the internal standards", "sample", imp$sample_id, "IS zero replaced",
            ifelse(imp$fallback,
                   paste0(nm, ": its mean in all samples (no value in any ", imp$sample_type, " sample)"),
                   paste0(nm, ": its mean in the ", imp$sample_type, " samples")),
            ifelse(imp$fallback, "fallback", "changed"))
})
if (nrow(imputed$imputed) > 0) {
  cat("Zeros of the internal standards replaced by the mean of the same sample type: ",
      nrow(imputed$imputed), ".\n", sep = "")
  fb <- unique(imputed$imputed[imputed$imputed$fallback, c("feature_id", "sample_type")])
  for (i in seq_len(nrow(fb))) {
    cat("  ", is_name[[fb$feature_id[i]]], " has no value in any ", fb$sample_type[i],
        " sample: its mean in all samples is used there.\n", sep = "")
  }
}

##  ONE DATA VERSION AT A TIME  ------------------------------
# All features of a data version (raw or a normalization method) go through normalization, blank
# filtering, blank subtraction and the QC RSD% filter one version at a time, and are then written
# to a file of their own (`msdial$full_matrix_file()`), so that at most one version of all features
# is in memory. The internal standards and targeted compounds (`is_core`), which the calibration
# and the app use, stay in memory in all versions: they are a small part of the features of
# non-targeted data. The steps treat each feature on its own, so the result is the same as with all
# versions in memory.
is_is_row <- util$is_internal_std(proc_sumexp)
has_targets <- any(util$is_targeted_feature(proc_sumexp))
is_core <- is_is_row | util$is_targeted_feature(proc_sumexp) | util$std_type(proc_sumexp) %in% "vIS"
store_matrix <- function(kind, mat_id, m) saveRDS(m, msdial$full_matrix_file(user_inputs, kind, mat_id))
sub_labelled <- function(m, i) m[i, , drop = FALSE] |> labelled::copy_labels_from(m)

# Events of the steps below, logged in the order of the steps after the loop over the versions
later <- list(blank = list(), rsd = list(), nd = list())
log_later <- function(bucket, ...) {
  later[[bucket]][[length(later[[bucket]]) + 1]] <<- list(...)
  invisible()
}
flush_later <- function(bucket) for (a in later[[bucket]]) do.call(log_event, a)

##  LOESS AND MULTIVARIATE FITS  ---------------------------

progress(12)
excl_cat <- c("Blank", "CalCurve")
to_report[["excluded categories in normalization"]] <- excl_cat

norm_mat_ids <- character(0)   # The normalizations computed (none without IS)
if (HAS_IS) {
  loess_fit <- proc$get_loess_fit(
    istd_se = internal_std_se,
    excl_cat = excl_cat,
    span = 1,
    mat_id = "raw"
  )
  to_report[["LOESS fit"]] <- loess_fit
  n_flat <- sum(vapply(loess_fit, is.numeric, logical(1)))
  if (n_flat > 0) {
    cat("LOESS normalization: ", n_flat, " injection(s) with fewer than 3 internal standards with values: ",
        "a flat correction (the mean of their internal standards) instead of a LOESS curve.\n", sep = "")
  }
  rt <- util$retention_time(proc_sumexp)
  # The RT at which the LOESS fit is read: beyond the RT range of the IS at most
  # `proc$LOESS_MAX_EXTRAPOLATION` min. Features further out are noted (table 4.1, exports, history):
  # no IS represents them, so the RT-based normalizations are extrapolated
  is_rt_range <- attr(loess_fit, "is_rt_range")
  loess_rt_used <- proc$loess_rt(rt, is_rt_range)
  SumExp::row_df(proc_sumexp)[["is_rt_note"]] <- proc$is_rt_range_note(rt, is_rt_range)
  local({
    far <- !is.na(SumExp::row_df(proc_sumexp)[["is_rt_note"]]) & !util$is_internal_std(proc_sumexp)
    to_report[["outside IS RT range"]] <<- rownames(proc_sumexp)[far]
    if (any(far)) {
      cat(sum(far), " feature(s) elute more than ", proc$LOESS_MAX_EXTRAPOLATION, " min outside the RT range of the IS (",
          round(is_rt_range[1], 2), "-", round(is_rt_range[2], 2), " min): LOESS normalization extrapolated at most ",
          proc$LOESS_MAX_EXTRAPOLATION, " min, then held flat.\n", sep = "")
      log_event("Normalization", "feature", rownames(proc_sumexp)[far], "Outside the IS RT range",
                SumExp::row_df(proc_sumexp)[["is_rt_note"]][far], "note")
    }
  })

  # Optional: if it fails (e.g. too few internal standards), the other methods are still used
  norm_mat_ids <- c("loess_norm", "closest_norm")
  mvis_out <- tryCatch(
    proc$multivariate_is_pca_normalization(se = proc_sumexp[is_core, ], istd_se = internal_std_se, mat_id = "raw"),
    error = function(e) {
      warning("Multivariate (PCA) IS normalization skipped: ", conditionMessage(e),
              call. = FALSE, immediate. = TRUE)
      log_event("Normalization", "run", "Multivariate (PCA)", "Method not computed", conditionMessage(e),
                "fallback", mat_id = "mvis_norm")
      NULL
    }
  )
  if (!is.null(mvis_out)) {
    to_report[["multivariate IS-PCA"]] <- mvis_out[c("factor", "loadings", "explained_variance", "is_used")]
    norm_mat_ids <- c(norm_mat_ids, "mvis_norm")
  }
} else {
  # The columns of the IS of each feature, empty (the exports and reports read them)
  for (k in c("is_rt_note", "closest_istd", "closest_istd_how")) SumExp::row_df(proc_sumexp)[[k]] <- NA_character_
  SumExp::row_df(proc_sumexp)[["closest_istd_rt"]] <- NA_real_
  to_report[["outside IS RT range"]] <- character(0)
}

# Matrix IDs to perform blank subtraction. Raw + normalized matrices
to_blk_subt <- c("raw", norm_mat_ids)
to_report[["matrix ids to blk subt"]] <- to_blk_subt
mat_ids_after_blk_subt <- util$mat_id_of_blank_subtracted(to_blk_subt)

##  SETTINGS OF THE STEPS  ---------------------------------

# The features without the internal standards (the data after normalization), without values: each
# data version is put in it in turn
shell <- local({
  # All samples again (`[, 1]` above: not to copy all the values)
  rows <- util$without_values(proc_sumexp[!is_is_row, 1])
  m <- matrix(as.raw(0L), nrow = nrow(rows), ncol = ncol(proc_sumexp), dimnames = list(rownames(rows), colnames(proc_sumexp)))
  SumExp::SumExp(raw = m, col_df = SumExp::col_df(proc_sumexp), row_df = SumExp::row_df(rows), metadata = SumExp::metadata(proc_sumexp))
})
# Removed features are kept as rows of NA (per matrix, i.e. normalization method). Which features
# were removed and why is collected for the app and the reports:
# `removed features`: tibble of `mat_id`, `feature_id`, `feature_name`, `targeted`, `reason`
# ("Blank filter" / "QC RSD%") and `qc_rsd` (QC RSD% of the matrix, NA if not computed)
is_all_na_row <- function(m) rowSums(!is.na(m)) == 0
removed_blank <- list()
removed_rsd <- list()
# The features detected in no study sample, per version (matrix ID): left out of the exports unless
# "Keep excluded features" (export_data.R). Non-targeted features below, after the blank
# subtraction; targeted compounds after the calibration (by their LOD)
not_detected <- list()
blk_subtracted <- isTRUE(params$blank_subtract) && any(util$ctrl_smpl_cat(shell) %in% "Blank")
targeted <- util$is_targeted_feature(shell)
# The volumetric IS is not filtered (blank filter, QC RSD% filter): it is added to every sample,
# also to the blanks, and is not a feature to measure
is_vis <- util$std_type(shell) %in% "vIS"
# Nor are the internal standards by the blank filter: they are added to the blanks too, and they
# were used for the normalization before
is_std <- is_vis | util$is_internal_std(shell)
removed_tbl <- function(mat_id, is_removed, reason, qc_rsd = NA_real_) {
  tibble::tibble(
    mat_id = mat_id,
    feature_id = rownames(shell),
    feature_name = SumExp::row_df(shell)$feature_name,
    targeted = targeted,
    reason = reason,
    qc_rsd = qc_rsd
  )[is_removed, ]
}

# Get batch IDs for per-batch processing
batch_ids <- as.character(SumExp::col_df(shell)[["batch_id"]])
has_multiple_batches <- dplyr::n_distinct(batch_ids) > 1
# Batches without blank samples: blank subtraction with the average of all blank samples. Their
# calibration follows the usual rules (batch-wise if possible, otherwise the global curve).
batches_without_blank <- setdiff(
  unique(batch_ids),
  unique(batch_ids[util$ctrl_smpl_cat(shell) == "Blank"])
)
to_report[["batches without blank"]] <- batches_without_blank
# Which blank average is subtracted from each sample (shown in the exported tables)
SumExp::col_df(shell)[["blank_source"]] <- ifelse(
  batch_ids %in% batches_without_blank, "Average of all batches", "Batch"
)
if (!any(util$ctrl_smpl_cat(shell) == "Blank")) {
  SumExp::col_df(shell)[["blank_source"]] <- "No blanks"
} else if (!isTRUE(params$blank_subtract)) {
  SumExp::col_df(shell)[["blank_source"]] <- "Not subtracted (option off)"
  log_event("Blank subtraction", "run", "Blank subtraction", "Not done", "Option off: nothing subtracted", "fallback")
}

# QC RSD% filter: features whose RSD% among the QC replicates exceeds the threshold are removed,
# per normalization method, after normalization and blank subtraction (the matrices used for
# calibration). RSD% is computed within each QC group, the median over the groups; processed per
# batch, within each batch, the median over the batches (otherwise on the QC samples of all batches
# pooled). Skipped with a warning without QC replicates.
rsd_filter <- list(
  enabled = isTRUE(params$rsd_filter),
  by_batch = has_multiple_batches,
  scope = params$rsd_filter_scope,
  max_targeted = if (params$rsd_filter_scope %in% c("both", "targeted")) params$rsd_max_targeted else NA_real_,
  max_nontargeted = if (params$rsd_filter_scope %in% c("both", "nontargeted")) params$rsd_max_nontargeted else NA_real_,
  skipped = FALSE,
  skip_reason = NA_character_
)
if (rsd_filter$enabled && !proc$has_qc_replicates(shell)) {
  rsd_filter$skipped <- TRUE
  rsd_filter$skip_reason <- paste(
    "Not enough QC samples: at least two QC samples of the same class are needed to compute",
    "RSD%. No features were removed by the QC RSD% filter."
  )
  warning("QC RSD% filtering skipped. ", rsd_filter$skip_reason, call. = FALSE, immediate. = TRUE)
  log_later("rsd", "QC RSD% filter", "run", "QC RSD% filter", "Not done", rsd_filter$skip_reason, "fallback")
}
# The maximum RSD% of each feature; NA where the filter does not apply
rsd_limit <- ifelse(targeted, rsd_filter$max_targeted, rsd_filter$max_nontargeted)
rsd_to_remove <- list()

if (params$blank_filter) {
  ctrl_cat <- util$ctrl_smpl_cat(shell)
  # Skipped by `proc$filter_by_blank()` (blanks are required to read the data, but all of them can
  # be removed as outliers)
  if (!any(ctrl_cat %in% "Blank")) {
    log_later("blank", "Blank filter", "run", "Blank filter", "Not done",
              "No blank samples left (all removed as outliers)", "fallback")
  } else if (!any(is.na(ctrl_cat) | ctrl_cat == "")) {
    log_later("blank", "Blank filter", "run", "Blank filter", "Not done",
              "No study samples to compare with the blanks (QCs and calibration standards do not count)", "fallback")
  }
}

# Without targeted compounds, the median RSD% per method is of all features but the IS: their
# replicates (QCs, calibration levels) are kept for that
nt_rsd_se <- if (!has_targets) proc_sumexp[!is_is_row, util$ctrl_smpl_cat(proc_sumexp) %in% c("QC", "CalCurve")]

##  THE DATA VERSIONS, ONE AT A TIME  ----------------------

core_norm <- list()     # The internal standards and targeted compounds, per version
qc_rsd_rows <- list()   # QC RSD% of the targeted compounds per QC group (and batch), per version
core_filtered <- list() # The same after the blank filter (without the IS)
i_core <- which(is_core[!is_is_row])   # The rows of `shell` kept in memory
for (mat_id in to_blk_subt) {
  progress(20 + 30 * (match(mat_id, to_blk_subt) - 1) / length(to_blk_subt))   # 20-50 %
  blk_mat_id <- util$mat_id_of_blank_subtracted(mat_id)

  ## Normalization
  if (mat_id == "closest_norm") {
    closest_istd <- proc$get_data_of_closest_istd( # @returns mat, feat_nm, rt, how
      se = proc_sumexp,
      istd_se = internal_std_se,
      mat_id = "raw",
      verbose = TRUE,
      excluded_groups = closest_rt_excluded$groups,
      excluded_is = closest_rt_excluded$is
    )
    # How the IS of each targeted compound was chosen: counted in the log, per compound in the history
    local({
      tg <- util$is_targeted_feature(proc_sumexp)
      n <- table(closest_istd$how[tg])
      cat("Closest RT: the IS of the targeted compounds chosen by ",
          paste0(tolower(names(n)), " (", n, ")", collapse = ", "), ".\n", sep = "")
      log_event("Normalization", "feature", rownames(proc_sumexp)[tg], "Closest RT internal standard",
                paste0(closest_istd$feat_nm[tg], " (", tolower(closest_istd$how[tg]), ")"), "note",
                mat_id = "closest_norm")
    })
    SumExp::row_df(shell)[["closest_istd"]] <- closest_istd$feat_nm[!is_is_row]
    SumExp::row_df(shell)[["closest_istd_rt"]] <- closest_istd$rt[!is_is_row]
    SumExp::row_df(proc_sumexp)[["closest_istd"]] <- closest_istd$feat_nm
    SumExp::row_df(proc_sumexp)[["closest_istd_rt"]] <- closest_istd$rt
    SumExp::row_df(proc_sumexp)[["closest_istd_how"]] <- closest_istd$how   # For the IS badge of 4.5
  }
  mat <- switch(
    mat_id,
    raw = proc_sumexp[["raw"]],
    closest_norm = (proc_sumexp[["raw"]] / closest_istd$mat) |>
      labelled::set_variable_labels("Closest RT normalized"),
    loess_norm = sapply(   # Normalize the data by LOESS fit along RT, in log scale
      colnames(proc_sumexp), function(sample_id) {
        # Beyond the RT range of the IS: at most `LOESS_MAX_EXTRAPOLATION` min extrapolated
        # norm_factor <- predict(loess_fit[[sample_id]], newdata = rt)   # Earlier versions
        fit <- loess_fit[[sample_id]]   # A number: a flat fit (fewer than 3 IS)
        norm_factor <- if (is.numeric(fit)) rep(fit, length(loess_rt_used)) else predict(fit, newdata = loess_rt_used)
        exp(log(proc_sumexp[["raw"]][, sample_id]) - norm_factor)
      }
    ) |>
      labelled::set_variable_labels("LOESS normalized"),
    mvis_norm = sweep(proc_sumexp[["raw"]], 2, mvis_out$factor, FUN = "/") |>
      labelled::set_label_attribute("Multivariate (PCA) normalized")
  )
  if (mat_id == "closest_norm") {
    rm(closest_istd)
    cat("Closest internal standard normalization is done.\n")
  }
  if (mat_id == "loess_norm") cat("LOESS normalization is done.\n")
  if (mat_id == "mvis_norm") {
    cat("Multivariate (PCA) IS normalization is done (PC1 explains ",
        round(100 * mvis_out$explained_variance, 1), "% of the IS variance).\n", sep = "")
  }
  store_matrix("norm", mat_id, mat)
  core_norm[[mat_id]] <- sub_labelled(mat, is_core)
  if (!has_targets) nt_rsd_se[[mat_id]] <- sub_labelled(mat, !is_is_row)[, colnames(nt_rsd_se), drop = FALSE]

  se <- shell
  se[[mat_id]] <- sub_labelled(mat, !is_is_row)
  rm(mat)
  invisible(gc(FALSE))

  ## Blank filter
  if (params$blank_filter) {
    cat("Performing blank filtering for matrix:", mat_id, "\n")
    na_before <- is_all_na_row(se[[mat_id]])
    std_values <- se[[mat_id]][is_std, , drop = FALSE]
    # The ratio that decided (the maximum or mean of the study samples over the blank mean), for
    # the event log
    blank_ratio <- proc$blank_ratio(se, mat_id, params$blank_filter_stat)
    se <- proc$filter_by_blank(
      se,
      mat_id = mat_id,
      factor = params$blank_filter_factor,
      stat = params$blank_filter_stat
    )
    se[[mat_id]][is_std, ] <- std_values   # Kept (see `is_std`)
    SumExp::row_df(se)$blank_filtered[is_std] <- TRUE
    is_removed <- !na_before & is_all_na_row(se[[mat_id]])
    removed_blank[[length(removed_blank) + 1]] <- removed_tbl(mat_id, is_removed, "Blank filter")
    r <- blank_ratio[is_removed]
    log_later("blank", "Blank filter", "feature", rownames(se)[is_removed], "Removed",
              ifelse(is.finite(r),
                     sprintf("Study sample %s %.2f × the blank mean (needed: more than %g ×)",
                             if (params$blank_filter_stat == "max") "maximum" else "mean", r, params$blank_filter_factor),
                     "The ratio to the blank mean could not be computed (no value)"),
              "removed", mat_id = mat_id)
  }
  core_filtered[[mat_id]] <- sub_labelled(se[[mat_id]], i_core)
  invisible(gc(FALSE))

  ## Blank subtraction (all batches at once: per batch, the same values)
  se <- proc$add_blank_subtracted_sumexp(
    sumexp = se,
    no_change = util$ctrl_smpl_cat(se) == "CalCurve",
    mat_ids = mat_id,
    out_mat_ids = blk_mat_id,
    subtract = isTRUE(params$blank_subtract)   # `--blank_subtract=FALSE`: the values as they are
  )
  invisible(gc(FALSE))

  ## QC RSD% of the targeted compounds within each QC group, zeros included (app 3.9 and 3.10, the
  ## internal report): after the blank filter and blank subtraction, all batches pooled and, when
  ## processed per batch, per batch
  qc_cols <- util$ctrl_smpl_cat(se) %in% "QC"
  if (has_targets && any(qc_cols)) {
    qc_cd <- SumExp::col_df(se)[qc_cols, , drop = FALSE]
    qc_rsd_rows[[mat_id]] <- proc$qc_rsd_by_group(
      se[[blk_mat_id]][targeted, qc_cols, drop = FALSE], as.character(qc_cd$Class), qc_cd$batch_id,
      by_batch = has_multiple_batches
    ) |> dplyr::mutate(mat_id = mat_id, .before = 1)
  }

  ## QC RSD% filter
  if (rsd_filter$enabled && !rsd_filter$skipped) {
    rsd <- proc$qc_rsd_per_feature(se, blk_mat_id, by_batch = rsd_filter$by_batch)
    already_removed <- is_all_na_row(se[[blk_mat_id]])
    to_remove <- !already_removed & !is_vis & !is.na(rsd_limit) & !is.na(rsd) & rsd > rsd_limit
    se[[blk_mat_id]] <- util$extract_with_na(se[[blk_mat_id]], i = !to_remove)
    rsd_to_remove[[mat_id]] <- to_remove
    removed_rsd[[length(removed_rsd) + 1]] <- removed_tbl(mat_id, to_remove, "QC RSD%", qc_rsd = rsd)
    log_later("rsd", "QC RSD% filter", "feature", rownames(se)[to_remove], "Removed",
              sprintf("QC RSD%% %.1f (maximum %g)", rsd[to_remove], rsd_limit[to_remove]), "removed", mat_id = mat_id)
    cat("QC RSD% filtering for ", mat_id, ": ", sum(to_remove & targeted), " targeted and ",
        sum(to_remove & !targeted), " non-targeted features removed (the volumetric IS is not filtered).\n", sep = "")
  }
  ## Not detected: non-targeted features (not those removed above) without a value above 0 in any
  ## study sample after blank subtraction (or as they are, without it)
  det <- msdial$study_detection(se, blk_mat_id)
  nd <- !targeted & !is_std & !is_all_na_row(se[[blk_mat_id]]) & det$n_det == 0
  not_detected[[mat_id]] <- rownames(se)[nd]
  log_later("nd", "Not detected", "feature", rownames(se)[nd], "Not detected",
            paste0("No value above 0 in any study sample", if (blk_subtracted) " after blank subtraction",
                   ": not exported (unless \"Keep excluded features\")"), "removed", mat_id = mat_id)
  if (any(nd)) cat("Not detected in any study sample (", mat_id, "): ", sum(nd), " non-targeted features, ",
                   "not exported unless \"Keep excluded features\".\n", sep = "")
  rm(det, nd)
  store_matrix("blk", blk_mat_id, se[[blk_mat_id]])
  blk_cols <- SumExp::col_df(se)      # The same for all versions
  rows_after <- SumExp::row_df(se)    # The columns of the blank filter are of the last version
  rm(se)
  invisible(gc(FALSE))
}

# `mat_id` (the version before blank subtraction), `batch` ("Global" or the batch), `QC`,
# `feature_id`, `rsd`, `n`, `n_zero` (see `proc$qc_rsd_by_group()`)
to_report[["qc rsd per group"]] <- dplyr::bind_rows(qc_rsd_rows)
to_report[["qc rsd by batch"]] <- has_multiple_batches
# What is needed to put the files of the versions back together with their features and samples
to_report[["full data"]] <- list(
  norm_rows = SumExp::row_df(proc_sumexp), norm_cols = SumExp::col_df(proc_sumexp),
  blk_rows = rows_after, blk_cols = blk_cols, metadata = SumExp::metadata(proc_sumexp)
)

##  THE INTERNAL STANDARDS AND TARGETED COMPOUNDS  ---------
# From here on, only these: all the versions, in the order of the methods as in the app
normalized_se <- proc_sumexp[is_core, ]
rm(proc_sumexp)
for (m in intersect(c("closest_norm", "loess_norm", "mvis_norm"), norm_mat_ids)) normalized_se[[m]] <- core_norm[[m]]
to_report[["normalized"]] <- normalized_se # Final internal standard normalized data
invisible(gc(FALSE))

##  MEDIAN RSD% PER NORMALIZATION METHOD  ------------------
# Of the replicate QC samples (before blank filtering/subtraction); shown in the internal report.
# Without QC replicates, the replicates of the calibration curve levels are used instead.
rsd_input <- if (has_targets) normalized_se else nt_rsd_se
rsd_basis <- "QC"
median_rsd <- proc$median_rsd_per_matrix(rsd_input, c("raw", norm_mat_ids), cat = "QC")
# (Of the normalizations; without internal standards of the raw data, the only version)
rsd_of <- if (length(norm_mat_ids) > 0) norm_mat_ids else "raw"
if (all(is.na(median_rsd[rsd_of]))) {
  rsd_basis <- "CalCurve"
  median_rsd <- proc$median_rsd_per_matrix(rsd_input, c("raw", norm_mat_ids), cat = "CalCurve")
}
if (all(is.na(median_rsd[rsd_of]))) rsd_basis <- NA_character_
to_report[["median RSD% per normalization"]] <- median_rsd
to_report[["median RSD% basis"]] <- rsd_basis
cat("Median RSD% of ", rsd_basis, " replicates per method: ",
    paste0(names(median_rsd), " = ", round(median_rsd, 2), collapse = ", "), "\n", sep = "")
rm(rsd_input, nt_rsd_se)

# The compounds after the blank filter, without the internal standards
core_shell <- shell
SumExp::row_df(core_shell) <- rows_after
proc_sumexp <- normalized_se[!util$is_internal_std(normalized_se), ]
SumExp::row_df(proc_sumexp) <- SumExp::row_df(core_shell[i_core, 1])
SumExp::col_df(proc_sumexp) <- SumExp::col_df(shell)
for (m in to_blk_subt) proc_sumexp[[m]] <- core_filtered[[m]]
rm(core_shell, core_norm, core_filtered)
invisible(gc(FALSE))

flush_later("blank")


#  -----  BLANK SUBTRACTION  ---------------------------------------------------

progress(52)
if (!any(util$ctrl_smpl_cat(proc_sumexp) == "Blank")) {
  # No blanks in the data (blank subtraction switched off above), or all removed as outliers
  if (!blank_settings_off && isTRUE(params$blank_subtract)) {
    log_event("Blank subtraction", "run", "Blank subtraction", "Not done", "No blank samples left (all removed as outliers)", "fallback")
  }
} else if (isTRUE(params$blank_subtract)) {
  if (has_multiple_batches) {
    cat(
      "Processing blank subtraction per batch.",
      "Found batch_ids:", paste(unique(batch_ids), collapse = ", "), "\n"
    )
  } else {
    cat("Processing blank subtraction for a single batch.\n")
  }
  if (length(batches_without_blank) > 0) {
    cat("Batches without blank samples (the average of all blank samples is subtracted):",
        paste(batches_without_blank, collapse = ", "), "\n")
  }
  log_event("Blank subtraction", "batch", batches_without_blank, "Blank of all batches subtracted",
            "No blank samples in the batch", "fallback", batch_id = batches_without_blank)
}
# The blank samples themselves (normalized, not blank subtracted), quantified after calibration
# for the exported concentration tables
blank_samples_se <- proc_sumexp[, util$ctrl_smpl_cat(proc_sumexp) == "Blank"]
SumExp::col_df(blank_samples_se)[["blank_source"]] <- rep("Not subtracted", ncol(blank_samples_se))

# All batches at once: `proc$add_blank_subtracted_sumexp()` subtracts the blank mean of each batch,
# and in a batch without blanks the mean of all blank samples
proc_sumexp <- proc$add_blank_subtracted_sumexp(
  sumexp = proc_sumexp,
  no_change = util$ctrl_smpl_cat(proc_sumexp) == "CalCurve",
  mat_ids = to_blk_subt,
  out_mat_ids = mat_ids_after_blk_subt,
  subtract = isTRUE(params$blank_subtract)
)
if (isTRUE(params$blank_subtract)) cat("Blank subtraction is done.\n")

# The QC RSD% filter of the versions above, on the compounds in memory
flush_later("rsd")
for (ii in seq_along(to_blk_subt)) {
  to_remove <- rsd_to_remove[[to_blk_subt[ii]]]
  if (is.null(to_remove)) next
  blk_mat_id <- mat_ids_after_blk_subt[ii]
  proc_sumexp[[blk_mat_id]] <- util$extract_with_na(proc_sumexp[[blk_mat_id]], i = !to_remove[i_core])
}
# The non-targeted features detected in no study sample (the targeted ones are added after the
# calibration)
flush_later("nd")
to_report[["not detected"]] <- not_detected
# The same data per batch, for the calibration (the blanks are removed above: a batch of blanks only
# has no samples left and is not calibrated)
per_batch_proc_se_lst <- SumExp::split_columns(proc_sumexp, as.character(SumExp::col_df(proc_sumexp)[["batch_id"]]))
to_report[["qc rsd filter"]] <- rsd_filter
# With its columns also when nothing was removed (no blank or QC RSD% filter): an empty
# `bind_rows()` has no columns at all, which the readers (e.g. figure 2.4) cannot subset
to_report[["removed features"]] <- dplyr::bind_rows(
  c(list(removed_tbl(NA_character_, rep(FALSE, nrow(shell)), NA_character_)), removed_blank, removed_rsd)
)
rm(shell, later, removed_blank, removed_rsd)
invisible(gc(FALSE))


#  -----  CALIBRATION USING CALCURVE  ------------------------------------------

#' A progress bar in the log, e.g. "[######------------------------]  20%". The app's log shows only
#' the latest one (each replaces the one before), so it advances in place.
progress_bar <- function(i, n, width = 30) {
  k <- round(width * i / n)
  cat(sprintf("[%s%s] %3d%%\n", strrep("#", k), strrep("-", width - k), round(100 * i / n)))
  flush(stdout())   # At once, not when the output buffer is full
}

#' The app's copy of the results (`FILE$app`): what the app shows, and the data of its figures and
#' tables prepared here, so that the app does not compute them when it draws them (on a server, one
#' R process draws for all users). The values of figure 3.12 are the files of the data versions
#' (`msdial$full_matrix_file()`), which the app reads when that method is shown.
#'
#' @param tr The completed `to_report`
prepare_app_data <- function(tr) {
  cat("Preparing plots and figures:\n")
  norm <- tr[["normalized"]]
  methods <- intersect(c("raw", "closest_norm", "loess_norm", "mvis_norm"), names(norm))
  n_steps <- 4
  step <- 0
  tick <- function() {
    step <<- step + 1
    progress_bar(step, n_steps)
  }
  progress_bar(0, n_steps)
  is_std <- util$is_internal_std(norm) | util$std_type(norm) %in% "vIS"
  targeted <- util$is_targeted_feature(norm)
  # Only what the app uses: of the normalized data the internal standards (3.8) and the targeted
  # compounds (3.9, 3.10); of the data before normalization the feature information (3.1, 3.2)
  app <- tr[setdiff(names(tr), c("full data", "LOESS fit"))]
  app[["normalized"]] <- norm[is_std | targeted, ]
  app[["before normalization"]] <- tr[["before normalization"]][, 1]
  app[["export table values"]] <- msdial$export_table_values(tr)   # For the note in the export box
  tick()
  prep <- list()
  # 3.2: RSD% of each IS per QC group and sample class, all batches pooled ("Global") and, when
  # processed per batch, per batch
  if (!isTRUE(tr[["no internal standards"]])) {
    prep[["is rsd"]] <- show$is_rsd_by_batch(tr[["internal std. before qc"]], by_batch = isTRUE(tr[["qc rsd by batch"]]))
  }
  tick()
  # (3.9, 3.10: `qc rsd per group`, computed with the blank subtraction above)
  tick()
  # 3.12: the samples and features (all but the internal standards), and their values per method
  all_rows <- tr[["full data"]]$norm_rows
  prep[["blank"]] <- list(col_df = SumExp::col_df(norm),
                          row_df = all_rows[!(util$is_internal_std(all_rows$.std_type) | all_rows$.std_type %in% "vIS"), , drop = FALSE],
                          methods = methods)
  app[["app data"]] <- prep
  saveRDS(app, FILE$app)
  tick()
  cat("The data of the app saved to:", FILE$app, "\n")
}

#' Mark the expected processing has been completed
#'
#' @param lst_proc The calibrated data (`NULL` without calibration), for the feature history
mark_completed_and_save_to_report <- function(lst_proc = NULL) {
  cat("Processing steps are completed.\n")
  # What happened to each feature and sample (exported with the tables, shown in the reports)
  to_report[["events"]] <- history$event_table(events, to_report[["before normalization"]])
  to_report[["feature history"]] <- history$feature_history(to_report, lst_proc)
  to_report[["sample history"]] <- history$sample_history(to_report)
  cat("Events logged: ", nrow(to_report[["events"]]), " (",
      sum(to_report[["events"]]$kind == "fallback"), " fallbacks).\n", sep = "")
  # Figure 3.10: the relative log abundance (RLA) of the study samples and QCs in each data
  # version, over all features but the IS (one version in memory at a time)
  to_report[["rla"]] <- tryCatch(local({
    norm <- to_report[["normalized"]]
    cols <- which(SumExp::col_df(norm)$.ctrl_cat %in% c("", "QC"))
    rows <- which(!util$is_internal_std(to_report[["full data"]]$norm_rows$.std_type))
    if (length(cols) == 0 || length(rows) == 0) return(NULL)
    methods <- intersect(c("raw", "closest_norm", "loess_norm", "mvis_norm"), names(norm))
    list(sample_id = colnames(norm)[cols],
         values = lapply(stats::setNames(methods, methods), function(mm) {
           show$rla_per_sample(readRDS(msdial$full_matrix_file(user_inputs, "norm", mm)), rows, cols)
         }))
  }), error = function(e) { cat("No relative log abundance (3.10):", conditionMessage(e), "\n"); NULL })
  cat("Saving intermediate data during the processing...\n")
  to_report[["Completed"]] <- TRUE
  saveRDS(to_report, file = FILE$to_rep)
  cat("The intermediate data saved to:", FILE$to_rep, "\n")
  prepare_app_data(to_report)
}
# When the data is produced without any targets (no calibration points), skip calibration
if (IS_NON_TARGET_MODE) {
  warning("NO CALIBRATION under non-target mode.")
  mark_completed_and_save_to_report()
  quit(save = "no", status = 0)   # Done: a normal exit, so that the app reports success
}

if (params$log_calibration) cat("Log scale for calibration curve fitting is applied.\n")
if (has_multiple_batches) {
  cat("Processing calibration per batch.\n")
} else {
  cat("Processing calibration for a single batch.\n")
}

##  CALIBRATION FUNCTION  ----------------------------------

#' Concentrations from the signal in `se[[mat_id]]` (original scale) with the fitted
#' models (`calcurve_model`) and limits in `row_df(se)`, and the LOD/LLOQ rules
#'
#' @returns `se` with the matrices `conc0` (before the rules), `conc` and `conc_flag` ("n.d." /
#'   "n.q." where the rules replaced a value below the LOD / LLOQ, otherwise `NA`). Without
#'   `--impute_llox`, those values are removed from `conc` at the end (see `censor_llox()`)
quantify_conc <- function(se, mat_id) {
  se[["conc0"]] <- proc$compute_concentration(se, mat_id) |>
    labelled::set_label_attribute("Concentration before filtering")
  # [[conc0]] is the unfiltered reference; [[conc]] gets the LOD/LLOQ replacements below
  se[["conc"]] <- se[["conc0"]]
  se <- util$save_src_mat_id_for_conc(se, mat_id)
  # The LOD / LLOQ rules, each value decided once from its signal (and concentration): below the
  # LOD signal LLOQ/4, below the average signal of the LLOQ level LLOQ/2, above it but below the
  # LLOQ the LLOQ (see `proc$apply_llox_rules()`); rows are kept intact
  se <- proc$apply_llox_rules(se, conc_mat_id = "conc")
  se[["conc_flag"]] <- proc$llox_flags(se[["conc0"]], se[["conc"]], SumExp::row_df(se)$lloq)
  se
}

#' The reported values below the LOD / LLOQ: [proc$censor_llox()] with `--impute_llox`
#'
#' @param se `NULL` or a `SumExp` object with `conc` and `conc_flag`
#' @param part "concn", "calcurve" or "blank"
censor_llox <- function(se, part = "concn") proc$censor_llox(se, part, impute = !isFALSE(params$impute_llox))

#' Concentrations of the blank samples of a batch, from their normalized signal WITHOUT blank
#' subtraction, with the final calibration of the batch (its own curves, or the global ones)
#'
#' @param blank_se The blank samples of the batch (before blank subtraction)
#' @param concn_se The quantified samples of the batch (`row_df` with the models and limits)
#' @param mat_id_to_calib The ID of the blank-subtracted matrix used for calibration
#' @returns A `SumExp` object of the blanks with `conc0` and `conc` (same chemicals as `concn_se`)
quantify_blanks <- function(blank_se, concn_se, mat_id_to_calib) {
  mat_id <- util$mat_id_in_calibration(mat_id_to_calib)
  src_mat_id <- to_blk_subt[match(mat_id_to_calib, mat_ids_after_blk_subt)]   # Not subtracted
  se <- blank_se[rownames(concn_se), ]
  SumExp::row_df(se) <- SumExp::row_df(concn_se)
  se[[mat_id]] <- se[[src_mat_id]]
  se <- quantify_conc(se, mat_id)
  se[["conc_all"]] <- se[["conc"]]             # All chemicals, as for the samples
  se[["conc_flag_all"]] <- se[["conc_flag"]]
  # Chemicals not exported have no concentrations, as for the samples
  se[["conc"]] <- util$extract_with_na(se[["conc"]], i = SumExp::row_df(se)$to_export, j = TRUE) |>
    labelled::set_label_attribute(labelled::get_label_attribute(concn_se[["conc"]]))
  se[["conc_flag"]] <- util$extract_with_na(se[["conc_flag"]], i = SumExp::row_df(se)$to_export)
  se
}

# Separated as a function to be used for both per-batch and global-mode calibration
quantify_using_calcurve <- function(qt_se, mat_id_to_calib, params) {
  # Whether to fit in log scale (--log_calibration): a straight line of ln(signal) on ln(conc),
  # weight 1 (`proc$loglog_calcurve_model()`). Only the fit is in log scale: the matrices stay in
  # the original scale, and the models take and give original-scale values.
  in_log <- isTRUE(params$log_calibration)
  
  # Restrict to targeted features
  qt_se <- qt_se[util$is_targeted_feature(qt_se), ]
  # Exclude chemicals removed by blank filtering (their rows are all NA). Blank filtering is done
  # before splitting into batches, so the same chemicals are excluded globally and per batch.
  qt_se <- qt_se[rowSums(!is.na(qt_se[[mat_id_to_calib]])) > 0, ]
  
  # Sort by chemical name for presentation consistency in the reports, exported files, etc.
  qt_se <- qt_se[order(SumExp::row_df(qt_se)$feature_name), ]
  # Preserve the signal matrix label (for the quantified samples below)
  signal_mat_label <- labelled::get_label_attribute(qt_se[[mat_id_to_calib]])
  
  # Determine the valid calibration range endpoints and LOD/LLOQ thresholds, always from the
  # signal in the original scale (also with log-scale fitting). The signals of the limits
  # (`lod_signal`, `lloq_signal`, `avg_signal_at_lloq`) are in the original scale.
  fun <- switch(params$llox_method,
                "pt_signal_mean" = proc$compute_llox_signal_using_mean_times,
                "pt_signal_mean_plus_sd" = proc$compute_llox_signal_using_mean_plus_sd_times
  )
  # A curve needs 3 calibration levels from the LLOQ upwards (`CAL_MIN_LEVELS`); with "Optimize",
  # the curve cut at the highest sample is extended upwards to the wished number of levels
  # (`CAL_WISH_LEVELS`), as far as there are levels
  qt_se <- proc$find_calib_lim_pts_and_llox_from_llox_signal(
    qt_se, mat_id_to_calib, fun, params$use_rsd20,
    min_n = CAL_MIN_LEVELS,
    enough_n = if (params$optimize_cal_points) CAL_WISH_LEVELS else Inf
  )

  # Exclude chemicals without a valid calibration range; return early if none qualify.
  # `range_issue` tells why a range is not valid. A failed curve is never fitted: no concentrations
  # (in the "Full" export sheet, n.d. / n.q. by the signal: `proc$fill_not_quantified()`).
  has_proper_range <- proc$has_proper_calibration_range(qt_se)
  rd <- SumExp::row_df(qt_se)
  rd$range_issue[has_proper_range] <- NA_character_
  rd$range_issue[!has_proper_range & is.na(rd$range_issue)] <- "No valid calibration range"
  SumExp::row_df(qt_se) <- cbind(rd, has_proper_range)
  if (sum(has_proper_range) == 0) { # No chemicals with a valid range
    return(list(done = FALSE, data = qt_se))
  }
  # Copy signal into the calibration matrix, which will be modified during calibration
  # This preserves the original signal matrix for reference and for chemicals without a proper calibration range
  mat_id <- util$mat_id_in_calibration(mat_id_to_calib)
  qt_se[[mat_id]] <- qt_se[[mat_id_to_calib]]

  # Split into two parts:
  # - `calcurve_se` : calibration curve samples
  # - `concn_se` : samples to be calibrated
  lst_q_se <- util$split_into_calcurve_and_other(qt_se, c("cc", "concn"))
  calcurve_se <- lst_q_se$cc
  concn_se <- lst_q_se$concn
  
  # Mask calibration points outside the valid concentration range
  calcurve_se <- proc$replace_outside_concentration_range_with_na(calcurve_se, mat_id)
  calcurve_se[[mat_id]] <- util$extract_with_na(calcurve_se[[mat_id]], i = has_proper_range)
  
  # Fit the calibration curve
  e <- list(
    cc_se = calcurve_se, mat_id = mat_id, in_log = in_log, w_method = params$weight,
    linear_only = isTRUE(params$linear_only), util = util, proc = proc
  ) |>
    list2env(parent = baseenv()) # To make sure all required objects are listed here
  calcurve_models <- local(envir = e, { # Isolated scope; intermediates do not leak out
    c_concs <- util$spiked_conc_pts(cc_se)
    if (in_log && w_method != "1") {
      warning("Weighting methods other than `1` are not available under log scale. Using `1`.")
    }
    out <- lapply(seq_len(nrow(cc_se)), function(ii) {
      proc$fit_and_test_calcurve_model(
        c_concs,
        signal = cc_se[[mat_id]][ii, ],
        weight_method = w_method,
        penalty_quadratic = 0.01,
        linear_only = linear_only,
        log_log = in_log   # Log-log: a straight line, weight 1 (no quadratic models)
      )
    })
    names(out) <- rownames(cc_se)
    return(out)
  })
  # Upper limit of quantification (ULOQ): the top of the linear range of each curve, located by
  # back-calculating the levels of linear curves, or by SCALiR with log calibration; quadratic
  # curves (without log calibration) have none. The ULOQ is always the actual top of the linear
  # range, looked for from the highest calibration level down whatever the options ("Optimize",
  # which ends the curve lower, included); the minimum number of levels plays no part in it. With
  # --enforce_linear_range the curve is cut at the ULOQ and refitted (`lr$top`, then
  # `max_c_conc`); the levels above it are out of range. Otherwise the curve keeps its range.
  # Either way, the concentrations between the ULOQ and the top of the curve are above the linear
  # range; higher ones are extrapolated.
  # With "Optimize", a cut curve with fewer levels than wished (`CAL_WISH_LEVELS`) takes levels
  # below its start instead (above the LOD signal, the nearest first), as far as there are: the
  # wish is never met above the ULOQ.
  enforce <- isTRUE(params$enforce_linear_range)
  c_concs <- util$spiked_conc_pts(calcurve_se)
  cc_mat <- calcurve_se[[mat_id]]
  max_c <- SumExp::row_df(concn_se)$max_c_conc
  min_c <- SumExp::row_df(concn_se)$min_c_conc
  lod_sig <- SumExp::row_df(concn_se)$lod_signal
  top0 <- max_c
  uloq <- rep(NA_real_, length(calcurve_models))
  linear_range_note <- rep(NA_character_, length(calcurve_models))
  n_down <- 0L
  for (ii in seq_along(calcurve_models)) {
    m <- calcurve_models[[ii]]
    if (!is.list(m) || !is.finite(max_c[ii])) next
    # The ULOQ is looked for among all levels from the start of the curve (LLOQ) up, not only
    # those of the curve ("Optimize" ends the curve above the highest sample)
    sig_all <- calcurve_se[[mat_id_to_calib]][ii, ]
    sig_all[is.na(c_concs) | c_concs < min_c[ii]] <- NA
    lr <- if (in_log) {
      proc$linear_range_of_log_curve(
        c_concs, sig_all, cc_mat[ii, ], m, min_n = CAL_MIN_LEVELS,
        refit = \(s) proc$fit_and_test_calcurve_model(c_concs, s, log_log = TRUE),
        cut = enforce
      )
    } else if (startsWith(m$best_model_name, "linear")) {
      proc$trim_to_linear_range(
        c_concs, sig_all, m, max_dev = params$linear_range_tol / 100,
        min_n = CAL_MIN_LEVELS, weight_method = params$weight, cut = enforce, signal_fit = cc_mat[ii, ]
      )
    }
    if (is.null(lr)) next
    uloq[ii] <- lr$uloq
    linear_range_note[ii] <- lr$note
    if (enforce && length(lr$dropped) > 0) {
      calcurve_models[[ii]] <- lr$model
      cc_mat[ii, ] <- lr$signal
      max_c[ii] <- lr$top
      # The wished number of levels: downwards, below the start of the curve
      levels_in <- sort(unique(c_concs[!is.na(cc_mat[ii, ])]))
      need <- CAL_WISH_LEVELS - length(levels_in)
      if (need > 0 && length(levels_in) > 0) {
        sig0 <- calcurve_se[[mat_id_to_calib]][ii, ]
        below <- sort(unique(c_concs[!is.na(c_concs) & c_concs > 0 & c_concs < min(levels_in)]), decreasing = TRUE)
        detected <- vapply(below, \(l) isTRUE(mean(sig0[c_concs == l], na.rm = TRUE) > lod_sig[ii]), logical(1))
        # The nearest levels first, without a gap (a level below the LOD signal stops it)
        below <- below[seq_len(if (all(detected)) length(below) else which(!detected)[1] - 1L)]
        add <- utils::head(below, need)
        if (length(add) > 0) {
          cc_mat[ii, c_concs %in% add] <- sig0[c_concs %in% add]
          calcurve_models[[ii]] <- if (in_log) {
            proc$fit_and_test_calcurve_model(c_concs, cc_mat[ii, ], log_log = TRUE)
          } else {
            proc$fit_and_test_calcurve_model(c_concs, cc_mat[ii, ], weight_method = params$weight, linear_only = TRUE)
          }
          min_c[ii] <- min(add)
          n_down <- n_down + 1L
          linear_range_note[ii] <- paste0(
            dplyr::coalesce(linear_range_note[ii], "Linear range"), "; curve extended down to ", signif(min(add), 4),
            " (below the LLOQ) for ", length(levels_in) + length(add), " of the wished ", CAL_WISH_LEVELS, " levels"
          )
        }
      }
    }
  }
  if (enforce) {
    calcurve_se[[mat_id]] <- cc_mat
    SumExp::row_df(concn_se)$max_c_conc <- max_c
    SumExp::row_df(calcurve_se)$max_c_conc <- max_c
    SumExp::row_df(concn_se)$min_c_conc <- min_c
    SumExp::row_df(calcurve_se)$min_c_conc <- min_c
  }
  cat("  ", sum(!is.na(uloq) & uloq < top0), "calibration curve(s) with a linear range below their highest level",
      if (enforce) "(cut at the ULOQ).\n" else "(not cut).\n")
  if (n_down > 0) {
    cat("  ", n_down, "curve(s) cut at the ULOQ extended below the LLOQ towards the wished", CAL_WISH_LEVELS, "levels.\n")
  }
  SumExp::row_df(concn_se)$uloq <- uloq
  SumExp::row_df(calcurve_se)$uloq <- uloq
  SumExp::row_df(concn_se)$linear_range_note <- linear_range_note
  SumExp::row_df(calcurve_se)$linear_range_note <- linear_range_note
  SumExp::row_df(concn_se) <- SumExp::row_df(concn_se) |>
    dplyr::mutate(calcurve_model = calcurve_models)
  # Quadratic curves that bend down: the concentration of their peak, which every signal at or
  # above the peak gets (capped; `proc$quadratic_cap()`): Inf with no cap, NA for other curves
  conc_cap <- vapply(calcurve_models, proc$quadratic_cap, numeric(1), USE.NAMES = FALSE)
  SumExp::row_df(concn_se)$conc_cap <- conc_cap
  SumExp::row_df(calcurve_se)$conc_cap <- conc_cap

  # Minimum R2 (--r2_filter, --min_r2): a curve fitted with a lower R2 is not valid, i.e. no
  # concentrations and not exported
  r2_failed <- rep(FALSE, length(calcurve_models))
  if (isTRUE(params$r2_filter)) {
    r2 <- vapply(calcurve_models, \(m) {
      if (is.list(m)) unname(m$R2s[[m$best_model_name]]) else NA_real_
    }, numeric(1))
    low_r2 <- !is.na(r2) & r2 < params$min_r2 & has_proper_range
    if (any(low_r2)) {
      issue <- sprintf("R² %.3f below the minimum %.3f", r2[low_r2], params$min_r2)
      set_r2_issue <- function(se) {
        rd <- SumExp::row_df(se)
        rd$range_issue[low_r2] <- issue
        rd$has_proper_range[low_r2] <- FALSE
        SumExp::row_df(se) <- rd
        se
      }
      concn_se <- set_r2_issue(concn_se)
      calcurve_se <- set_r2_issue(calcurve_se)
      r2_failed <- low_r2
      cat(sum(low_r2), "calibration curve(s) with R² below", params$min_r2, "(not valid).\n")
    }
  }

  quantify <- function(se) quantify_conc(se, mat_id)
  concn_se <- quantify(concn_se)
  labelled::label_attribute(concn_se) <- signal_mat_label
  # The calibration samples too (back-calculated, all points), for the export with all samples
  cc_conc <- local({
    se <- calcurve_se
    SumExp::row_df(se) <- dplyr::mutate(SumExp::row_df(se), calcurve_model = calcurve_models)
    se[[mat_id]] <- se[[mat_id_to_calib]]
    quantify(se)
  })
  calcurve_se[["conc0"]] <- cc_conc[["conc0"]]

  # Flag chemicals where no study sample exceeded the LLOQ; their concentrations are not exported
  # Quantified: a measured concentration (not replaced by the LOD/LLOQ rules) at or above the LLOQ,
  # in a study sample (`msdial$measured_conc()`, as the "Quantified" count of the export)
  has_ex <- rowSums(!is.na(msdial$measured_conc(concn_se))) > 0
  has_ex[r2_failed] <- FALSE   # Below the minimum R2: no concentrations
  SumExp::row_df(concn_se)[["to_export"]] <- has_ex
  # The concentrations and flags of all chemicals, also those not exported in this batch (`conc_all`,
  # `conc_flag_all`): the "Full" sheet of the export shows them for a batch where a chemical
  # exported in another batch is not (its values there are n.d. / n.q.)
  concn_se[["conc_all"]] <- concn_se[["conc"]]
  concn_se[["conc_flag_all"]] <- concn_se[["conc_flag"]]
  calcurve_se[["conc_all"]] <- cc_conc[["conc"]]
  calcurve_se[["conc_flag_all"]] <- cc_conc[["conc_flag"]]
  # Set concentrations of non-exported chemicals to NA
  unit <- SumExp::metadata(concn_se)$concentration_unit
  concn_se[["conc"]] <- util$extract_with_na(concn_se[["conc"]], i = has_ex, j = TRUE) |>
    labelled::set_label_attribute(paste0("Concentration [", unit, "]"))
  calcurve_se[["conc"]] <- util$extract_with_na(cc_conc[["conc"]], i = has_ex, j = TRUE) |>
    labelled::set_label_attribute(paste0("Concentration [", unit, "]"))
  # Values replaced below the LOD / LLOQ ("n.d." / "n.q."), of the exported chemicals
  concn_se[["conc_flag"]] <- util$extract_with_na(concn_se[["conc_flag"]], i = has_ex)
  calcurve_se[["conc_flag"]] <- util$extract_with_na(cc_conc[["conc_flag"]], i = has_ex)

  return(list(
    done = TRUE,
    calcurve = calcurve_se, # Calibration-curve samples with range metadata; no fitted models
    concn = concn_se # Quantified samples with fitted models, LOD/LLOQ thresholds, and export flags
  ))
}

#' [quantify_using_calcurve()] that reports an error as "not done" instead of stopping, e.g. when
#' a batch has only one sample per calibration level (no SD / RSD% can be computed). Batches that
#' are not done fall back to the global calibration below.
try_quantify_using_calcurve <- function(qt_se, mat_id_to_calib, params, what) {
  tryCatch(
    quantify_using_calcurve(qt_se, mat_id_to_calib, params),
    error = function(e) {
      warning(glue::glue("  Calibration failed for {what}: {conditionMessage(e)}"),
              call. = FALSE, immediate. = TRUE)
      list(done = FALSE, reason = conditionMessage(e))
    }
  )
}

#' Why calibration curve samples are not enough for calibration, or `NULL` if they are enough
#'
#' Replicates are needed for the SD of the zero point (`pt_signal_mean_plus_sd`) and for the
#' RSD% of the calibration points (`--use_rsd20`).
calcurve_replicate_issue <- function(qt_se, params) {
  c_conc <- util$spiked_conc_pts(qt_se)
  n_per_pt <- table(c_conc[!is.na(c_conc)])
  if (length(n_per_pt) == 0) return("no calibration curve samples")
  # A batch can have calibration standards but no zero calibrant (only the data as a whole must
  # have one): no LOD / LLOQ in the batch, which then uses the global curve
  n0 <- if ("0" %in% names(n_per_pt)) n_per_pt[["0"]] else 0L
  if (n0 == 0) return("no zero calibrant (Cal0) in the batch")
  if (params$llox_method == "pt_signal_mean_plus_sd" && n0 < 2) {
    return("< 2 zero-conc cal samples (needed for SD of the LOD/LLOQ)")
  }
  if (params$use_rsd20 && any(n_per_pt[names(n_per_pt) != "0"] < 2)) {
    return("< 2 replicates per cal point (needed for RSD% <= 20%)")
  }
  NULL
}

# Calibration used per batch, collected for the reports. One row per matrix ID and batch
calibration_per_batch <- list()

#' A compact copy of the global calibration (all batches) for the reports
#'
#' Kept for every chemical, also those calibrated batch-wise, so that the reports can show the
#' global curve next to the batch curves. Plain matrices and the model coefficients only: the
#' fitted models themselves (closures holding their data) would make the saved files large.
#'
#' @returns A list of `limits` (a tibble per chemical, with the model name, R2 and coefficients
#'   `coef` of the fit of signal on concentration), the calibration points (`cal_signal`,
#'   `cal_used`, `cal_conc`) and the quantified samples (`conc0`, `signal`); matrices have
#'   chemicals in rows and sample IDs in columns.
compact_global_calibration <- function(cal, mat_id_to_calib) {
  mat_id <- util$mat_id_in_calibration(mat_id_to_calib)
  rd <- SumExp::row_df(cal$concn)
  model_info <- lapply(rd$calcurve_model, function(m) {
    if (!is.list(m) || is.null(m$best_model_name)) {
      return(list(model = NA_character_, r2 = NA_real_, coef = NULL))
    }
    list(model = m$best_model_name, r2 = unname(m$R2s[[m$best_model_name]]),
         coef = unname(stats::coef(m$inv_model)))
  })
  limits <- tibble::tibble(
    feature_id = rownames(cal$concn),
    feature_name = rd$feature_name,
    has_proper_range = rd$has_proper_range,
    range_issue = rd$range_issue,          # Why the range is not valid (NA: valid)
    no_quant_samples = rd$no_quant_samples,   # No sample or QC at or above the LLOQ: full range
    lod = rd$lod, lloq = rd$lloq, max_c_conc = rd$max_c_conc,
    uloq = rd$uloq,   # NA: no ULOQ (quadratic curve without log calibration)
    conc_cap = rd$conc_cap,   # Peak of a quadratic curve that bends down (capped values; see proc$quadratic_cap())
    linear_range_note = rd$linear_range_note,   # Levels above the ULOQ (NA: none)
    is_rt_note = rd$is_rt_note,   # Far outside the RT range of the IS (NA: not)
    model = vapply(model_info, `[[`, "", "model"),
    r2 = vapply(model_info, `[[`, 0, "r2"),
    coef = lapply(model_info, `[[`, "coef")   # Intercept, conc (, conc^2); log-log: of ln(signal) on ln(conc)
  )
  list(
    log_scale = isTRUE(params$log_calibration),
    limits = limits,
    cal_signal = cal$calcurve[[mat_id_to_calib]],
    cal_used = !is.na(cal$calcurve[[mat_id]]),   # Points within the calibration range
    cal_conc = stats::setNames(SumExp::col_df(cal$calcurve)$c_conc, colnames(cal$calcurve)),
    conc0 = cal$concn[["conc0"]],
    # Reported concentrations (after the LOD/LLOQ rules; without `--impute_llox`, no value where
    # "n.d." / "n.q.", as `censor_llox()` does later) and the flags, for the calibration viewer
    conc = if (isFALSE(params$impute_llox) && "conc_flag" %in% names(cal$concn)) {
      ifelse(is.na(cal$concn[["conc_flag"]]), cal$concn[["conc"]], NA_real_)
    } else cal$concn[["conc"]],
    conc_flag = if ("conc_flag" %in% names(cal$concn)) cal$concn[["conc_flag"]],
    signal = cal$concn[[mat_id]]
  )
}
to_report[["global calibration"]] <- list()

##  CALIBRATION  -------------------------------------------

# Collect the output. "mat_id_to_calib" -> "batch_id" -> list of "calcurve" and "concn"
# - "mat_id_to_calib" indicates the ID of the matrix to use for calibration
# - "calcurve" is a SumExp object of the calibration curve
# - "concn" is a SumExp object having calibrated concentrations
lst_proc <- list()

# `--average_cal_reps`: the calibration replicates of each batch (of the data file) are averaged,
# one point per level and batch. Processed per batch, each batch is calibrated with its own
# averaged points (the global curve, on the averaged points of all batches, as the fallback, as
# without the option); otherwise the curve of all samples has one point per level and batch.
AVERAGE_CAL <- isTRUE(params$average_cal_reps)
cal_input_se <- if (AVERAGE_CAL) proc$average_calcurve_replicates(proc_sumexp) else proc_sumexp
if (AVERAGE_CAL) {
  cat("Calibration replicates averaged per batch:", sum(util$ctrl_smpl_cat(proc_sumexp) == "CalCurve"),
      "calibration samples ->", sum(util$ctrl_smpl_cat(cal_input_se) == "CalCurve"), "averaged points.\n")
}

# Per normalization method, then per batch
# Progress 55-85 %: one step per method for the global calibration and one per method and batch
cal_steps <- length(mat_ids_after_blk_subt) * (1 + dplyr::n_distinct(SumExp::col_df(proc_sumexp)[["batch_id"]]))
cal_step <- 0
cal_progress <- function() { cal_step <<- cal_step + 1; progress(55 + 30 * cal_step / cal_steps) }
progress(55)
for (mat_id_to_calib in mat_ids_after_blk_subt) {
  lst_proc[[mat_id_to_calib]] <- list() # Initialize to collect the output per normalization method
  # Label for the normalized data.
  norm_lab <- labelled::get_label_attribute(proc_sumexp[[mat_id_to_calib]])

  # Global calibration for failed batches.
  cal_global <- try_quantify_using_calcurve(cal_input_se, mat_id_to_calib, params, "all samples")
  
  if (cal_global$done) {
    # Source of the calibration curve per chemical. In batch-mode, it can be "Global" or "Batch"
    # or NA (no proper calibration range). Also kept with the concentrations for the exports.
    src_global <- dplyr::if_else(
      SumExp::row_df(cal_global$calcurve)[, "has_proper_range"], "Global", NA_character_
    )
    SumExp::row_df(cal_global$calcurve)[["src_calcurve"]] <- src_global
    SumExp::row_df(cal_global$concn)[["src_calcurve"]] <- src_global
    to_report[["global calibration"]][[mat_id_to_calib]] <-
      compact_global_calibration(cal_global, mat_id_to_calib)
  } else {
    warning(
      "  NO Valid calibration points for any chemical in all samples.",
      call. = FALSE, immediate = TRUE
    )
  }
  cal_progress()

  uniq_batch_ids <- unique(as.character(SumExp::col_df(proc_sumexp)[["batch_id"]]))
  for (batch_id in uniq_batch_ids) {
    # cat(glue::glue("  Processing batch `{batch_id}`."), "\n")

    # Batch-wise calibration, if the batch has enough calibration curve replicates
    batch_se <- per_batch_proc_se_lst[[batch_id]]
    if (AVERAGE_CAL) batch_se <- proc$average_calcurve_replicates(batch_se)
    issue <- calcurve_replicate_issue(batch_se, params)
    cal_batch <- if (is.null(issue)) {
      try_quantify_using_calcurve(batch_se, mat_id_to_calib, params, glue::glue("batch `{batch_id}`"))
    } else {
      list(done = FALSE, reason = issue)
    }
    if (cal_global$done) {
      # The data of the batch in globally calibrated data
      # (Samples of the batch, also when the batch calibration failed and has no output)
      batch_samples <- colnames(per_batch_proc_se_lst[[batch_id]])
      batch_in_global <- lapply(cal_global[c("calcurve", "concn")], \(se) {
        se[, colnames(se) %in% batch_samples]
      })
      # Averaged calibration points have their own names: those of the batch, by batch ID
      if (AVERAGE_CAL) {
        cc <- cal_global$calcurve
        batch_in_global$calcurve <- cc[, as.character(SumExp::col_df(cc)$batch_id) == batch_id]
      }
      # A batch without its own calibration curve samples shows all the global ones, which made
      # its calibration curves (also keeps plots and tables from getting empty data)
      if (ncol(batch_in_global$calcurve) == 0) batch_in_global$calcurve <- cal_global$calcurve
      if (cal_batch$done) {
        stopifnot(exprs = {
          identical(colnames(cal_batch$concn), colnames(batch_in_global$concn))
          identical(colnames(cal_batch$calcurve), colnames(batch_in_global$calcurve))
        })
      }
    }
    
    if (cal_batch$done) { # At least one chemical has proper calibration range
      has_proper_range <- SumExp::row_df(cal_batch$calcurve)[, "has_proper_range"]
      # Source of calibration curve
      src_calcurve <- dplyr::if_else(has_proper_range, "Batch", NA_character_)
      SumExp::row_df(cal_batch$calcurve)[["src_calcurve"]] <- src_calcurve
      SumExp::row_df(cal_batch$concn)[["src_calcurve"]] <- src_calcurve
      # If any chemical has no proper range in the batch calibration, try to use the global calibration
      if (cal_global$done && any(!has_proper_range)) {
        rd_global <- SumExp::row_df(batch_in_global$calcurve)
        # Only global calibration has proper range, replace with global calibration
        in_only_global <- !has_proper_range & rd_global$has_proper_range
        if (sum(in_only_global) > 0) {
          batch_in_only_global <- lapply(batch_in_global, \(x) x[in_only_global, ])
          # Why the batch's own curve is not used (kept with the global curve info below)
          batch_issue <- SumExp::row_df(cal_batch$concn)$range_issue[in_only_global]

          # Replace the values in the batch calibration with the global calibration
          for (m in c("conc", "conc0", "conc_flag", "conc_all", "conc_flag_all")) {
            cal_batch$concn[[m]][in_only_global, ] <- batch_in_only_global$concn[[m]]
            cal_batch$calcurve[[m]][in_only_global, ] <- batch_in_only_global$calcurve[[m]]
          }

          #Replacing information with global curve info
          SumExp::row_df(cal_batch$concn)[in_only_global, ] <- SumExp::row_df(batch_in_only_global$concn)
          SumExp::row_df(cal_batch$calcurve)[in_only_global, ] <- SumExp::row_df(batch_in_only_global$calcurve)
          for (part in c("concn", "calcurve")) {
            SumExp::row_df(cal_batch[[part]])$range_issue[in_only_global] <- batch_issue
          }
        }
      }
      lst_proc[[mat_id_to_calib]][[batch_id]] <- cal_batch
      src <- SumExp::row_df(cal_batch$concn)[["src_calcurve"]]
      batch_cal <- if (any(src %in% "Global")) "Batch + Global" else "Batch"
      note <- if (batch_cal == "Batch") {
        NA_character_
      } else {
        glue::glue("{sum(src %in% 'Global')} chemical(s) without a proper range in the batch use the global calibration")
      }
      # Progress message
      cat(glue::glue("  Calibration of batch `{batch_id}` is done."), "\n")
    } else {
      if (cal_global$done) {
        lst_proc[[mat_id_to_calib]][[batch_id]] <- list(
          done = TRUE,
          calcurve = batch_in_global$calcurve,
          concn = batch_in_global$concn
        )
        # cat(glue::glue("  Globally calibrated data copied to the batch `{batch_id}`."), "\n")
      } else {
        warning(glue::glue(
          "  NO Valid calibration points for any chemical in batch `{batch_id}`.",
        ), call. = FALSE, immediate = TRUE)
      }
      batch_cal <- if (cal_global$done) "Global" else NA_character_
      note <- if (is.null(cal_batch$reason)) {
        "no chemical with a proper calibration range in the batch"
      } else {
        cal_batch$reason
      }
    }

    # The blank samples of the batch, quantified with its final calibration (without blank
    # subtraction)
    in_batch <- as.character(SumExp::col_df(blank_samples_se)[["batch_id"]]) == batch_id
    if (!is.null(lst_proc[[mat_id_to_calib]][[batch_id]]) && any(in_batch)) {
      lst_proc[[mat_id_to_calib]][[batch_id]]$blank <- quantify_blanks(
        blank_samples_se[, in_batch], lst_proc[[mat_id_to_calib]][[batch_id]]$concn, mat_id_to_calib
      )
    }

    # Values without a concentration (no valid curve in the batch nor a global one, or none
    # calculated from the signal): n.d. / n.q. by their signal, with the batch's LOD signal and
    # LLOQ, otherwise the global ones (`proc$fill_not_quantified()`)
    res <- lst_proc[[mat_id_to_calib]][[batch_id]]
    if (!is.null(res)) {
      global_se <- if (isTRUE(cal_global$done)) cal_global$concn else cal_global$data
      exported <- if (is.null(res$concn)) character() else
        rownames(res$concn)[SumExp::row_df(res$concn)$to_export %in% TRUE]
      no_lloq <- character()
      for (part in intersect(c("concn", "calcurve", "blank"), names(res))) {
        # The signals in the original scale: of the blanks without blank subtraction
        sig <- if (part == "blank") util$src_mat_id_for_conc(res[[part]]) else mat_id_to_calib
        filled <- proc$fill_not_quantified(res[[part]], sig, global_se, exported)
        res[[part]] <- filled$se
        if (part == "concn") no_lloq <- filled$no_lloq
      }
      lst_proc[[mat_id_to_calib]][[batch_id]] <- res
      # Study samples and QCs left empty with imputation (blanks and calibrants are never imputed)
      if (length(no_lloq) > 0 && !isFALSE(params$impute_llox)) {
        log_event("Calibration", "feature", no_lloq, "No LLOQ to impute with",
                  "No LLOQ in the batch nor globally: values below the LOD / LLOQ of the study samples and QCs left empty",
                  "note", mat_id = to_blk_subt[match(mat_id_to_calib, mat_ids_after_blk_subt)], batch_id = batch_id)
      }
    }

    # Tag the samples of the batch with the calibration used: "Batch", "Batch + Global"
    # (some chemicals from the global calibration) or "Global" (batch calibration not possible)
    if (!is.null(lst_proc[[mat_id_to_calib]][[batch_id]])) {
      parts <- intersect(c("calcurve", "concn", "blank"), names(lst_proc[[mat_id_to_calib]][[batch_id]]))
      for (part in parts) {
        n_smpl <- ncol(lst_proc[[mat_id_to_calib]][[batch_id]][[part]])   # Can be 0 for "calcurve"
        SumExp::col_df(lst_proc[[mat_id_to_calib]][[batch_id]][[part]])[["calibration"]] <-
          rep(batch_cal, n_smpl)
        SumExp::metadata(lst_proc[[mat_id_to_calib]][[batch_id]][[part]])$calibration_note <- note
      }
    }
    calibration_per_batch[[length(calibration_per_batch) + 1L]] <- tibble::tibble(
      mat_id = mat_id_to_calib, batch_id = batch_id, calibration = batch_cal, note = note
    )
    cal_progress()
  }
}
to_report[["calibration per batch"]] <- dplyr::bind_rows(calibration_per_batch)
cat("\nCalibration used per batch:\n")
print(as.data.frame(to_report[["calibration per batch"]]), right = FALSE)

# The event log of the calibration, from its final result per data version and batch (what was
# used in the end, after the fallbacks to the global curves)
local({
  cpb <- to_report[["calibration per batch"]]
  for (k in seq_len(nrow(cpb))) {
    m <- to_blk_subt[match(cpb$mat_id[k], mat_ids_after_blk_subt)]
    b <- cpb$batch_id[k]
    if (is.na(cpb$calibration[k])) {
      log_event("Calibration", "batch", b, "Not calibrated", cpb$note[k], "removed", mat_id = m, batch_id = b)
    } else if (cpb$calibration[k] == "Global") {
      log_event("Calibration", "batch", b, "Whole batch on global curves", cpb$note[k], "fallback", mat_id = m, batch_id = b)
    }
    res <- lst_proc[[cpb$mat_id[k]]][[b]]
    if (is.null(res$concn)) next
    rd <- SumExp::row_df(res$concn)
    id <- rownames(res$concn)
    flag <- \(x) !is.na(x) & x
    # Chemicals of a batch calibrated with its own curves that use the global one
    if (cpb$calibration[k] == "Batch + Global") {
      g <- rd$src_calcurve %in% "Global"
      log_event("Calibration", "feature", id[g], "Global curve used (compound)",
                paste0("Not valid in the batch: ", dplyr::coalesce(rd$range_issue[g], "no valid range")),
                "fallback", mat_id = m, batch_id = b)
    }
    no_range <- !flag(rd$has_proper_range)
    log_event("Calibration", "feature", id[no_range], "Not quantified",
              dplyr::coalesce(rd$range_issue[no_range], "No valid calibration range"), "removed",
              mat_id = m, batch_id = b)
    full <- flag(rd$no_quant_samples) & !no_range
    log_event("Calibration", "feature", id[full], "Full calibration range used",
              "No sample or QC at or above the LLOQ", "fallback", mat_id = m, batch_id = b)
    lin <- !is.na(rd$linear_range_note) & !no_range
    log_event("Calibration", "feature", id[lin], "Above the linear range", rd$linear_range_note[lin], "note",
              mat_id = m, batch_id = b)
    not_exp <- !no_range & !flag(rd$to_export)
    log_event("Calibration", "feature", id[not_exp], "Not exported",
              dplyr::coalesce(rd$range_issue[not_exp], "No study sample above the LLOQ"), "removed",
              mat_id = m, batch_id = b)
  }
})
# Not detected (targeted compounds): n.d. in every study sample of every batch, i.e. a signal below
# the LOD signal (or, without an LOD, no signal above 0). Left out of the exports unless "Keep
# excluded features" (their concentrations are not exported anyway: no study sample is at or
# above the LLOQ)
for (k in seq_along(to_blk_subt)) {
  m <- to_blk_subt[k]
  cnt <- dplyr::bind_rows(lapply(unname(lst_proc[[mat_ids_after_blk_subt[k]]]), function(res) {
    if (is.null(res$concn)) return(NULL)
    msdial$study_detection(res$concn, util$src_mat_id_for_conc(res$concn), SumExp::row_df(res$concn)$lod_signal)
  }))
  if (nrow(cnt) == 0) next
  cnt <- dplyr::summarise(cnt, n_det = sum(n_det), n_samples = sum(n_samples), .by = id)
  ids <- cnt$id[cnt$n_det == 0 & cnt$n_samples > 0]
  to_report[["not detected"]][[m]] <- union(to_report[["not detected"]][[m]], ids)
  log_event("Not detected", "feature", ids, "Not detected",
            paste0("n.d. (signal below the LOD", if (blk_subtracted) " after blank subtraction",
                   ") in every study sample: not exported (unless \"Keep excluded features\")"),
            "removed", mat_id = m)
  if (length(ids) > 0) cat("Not detected in any study sample (", m, "): ", length(ids), " targeted compounds, ",
                           "not exported unless \"Keep excluded features\".\n", sep = "")
}
# Values below the LOD / LLOQ: replaced, or without a value ("n.d." / "n.q.") without --impute_llox
for (mat_id_to_calib in names(lst_proc)) {
  for (batch_id in names(lst_proc[[mat_id_to_calib]])) {
    for (part in intersect(c("calcurve", "concn", "blank"), names(lst_proc[[mat_id_to_calib]][[batch_id]]))) {
      lst_proc[[mat_id_to_calib]][[batch_id]][[part]] <- censor_llox(lst_proc[[mat_id_to_calib]][[batch_id]][[part]], part)
    }
  }
}
if (isFALSE(params$impute_llox)) {
  cat("Concentrations below the LOD / LLOQ have no value (reported as n.d. / n.q.).\n")
}
# Save the processed data
progress(86)
saveRDS(lst_proc, file = FILE$proc)
cat("The `SumExp` object after processing saved to:", FILE$proc, "\n")
progress(90)

# Page 4 of the app prepared for every normalization method and batch (`show$page4_data()`: the
# data of figures 4.5-4.7 and the rows of tables 4.1 and 4.2), one file each, so that switching the method
# or the batch in the app only reads a file. Never stops the processing: without the files, the
# app builds the data when it is shown.
local(tryCatch({
  t0 <- Sys.time()
  unlink(Sys.glob(sub("\\.rds$", "*.rds", msdial$get_raw_data_file_name(user_inputs, suffix = "page4_"))))
  info <- msdial$read_parsed_data_info(user_inputs)   # The features and samples of the data file
  colors <- lapply(yaml::read_yaml(file.path(Sys.getenv("R_BOX_PATH", "app/"), "constants.yml"))$COLORS, unlist)
  class_colors <- show$get_colors_of_classes(info, colors$.ctrl_cat)
  names_tbl <- tibble::tibble(feature_id = rownames(SumExp::row_df(info)), feature_name = SumExp::row_df(info)$feature_name)
  n_batches <- length(unique(as.character(SumExp::col_df(info)$batch_id)))
  n_files <- 0L
  for (m in c("raw", "closest_norm", "loess_norm", "mvis_norm")) {
    progress(90 + 2 * (match(m, c("raw", "closest_norm", "loess_norm", "mvis_norm")) - 1))   # 90-96 %
    lst <- lst_proc[[util$mat_id_of_blank_subtracted(m)]]
    if (is.null(lst)) next
    qc <- show$conc_figs_data(lst, NULL, class_colors, show$qc_chart_limit(to_report[["qc rsd filter"]]))
    bs <- show$page4_batches(lst, to_report, m)   # "Global" first with several batches
    for (b in bs) {
      # Table 4.2 is the same for every batch: only in the file of the first one (read by the app)
      d <- tryCatch(show$page4_data(lst, b, to_report, m, class_colors, names_tbl, n_batches, qc = qc,
                                    with_tb42 = identical(b, bs[1])),
                    error = function(e) NULL)
      if (is.null(d)) next
      saveRDS(d, show$page4_file(user_inputs, m, b))
      n_files <- n_files + 1L
    }
  }
  progress(98)
  cat("Page 4 of the app prepared for ", n_files, " normalization method / batch combination(s) in ",
      round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), " s.\n", sep = "")
}, error = function(e) {
  cat("Page 4 of the app could not be prepared (the app builds it when shown):", conditionMessage(e), "\n")
}))

# Mark the processing step as completed
mark_completed_and_save_to_report(lst_proc)
