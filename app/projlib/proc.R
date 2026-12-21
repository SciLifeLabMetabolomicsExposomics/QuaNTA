# ------------------------------------------------------------------------------------------- #
# Functions for processing of the data
# ------------------------------------------------------------------------------------------- #
box::use(util = ./msdial_utils)

#  -----  NORMALIZATION WITH I.S.  ---------------------------------------------
# Normalize the data using internal standards

##  DATA CLEANING  -----------------------------------------

#' Count zeros per feature
#'
#' @param mat A numeric matrix
#' @returns A numeric vector of the number of zeros per feature in rows
#' @export
count_zeros_per_feature <- function(mat) {
  rowSums(mat == 0) |>
    labelled::set_label_attribute("Number of zeros")
}

#' Impute zeros with the mean of the same sample type
#'
#' The mean of the non-zero values of the feature in the samples of the same type (`sample_type`).
#' When the feature has no non-zero value in that type, the mean of its non-zero values in all
#' samples is used instead.
#'
#' @param se A [`SumExp::SumExp`] object
#' @param mat_id The name of a matrix in `se` to be imputed
#' @returns A list of two elements:
#' * `se`: the [`SumExp::SumExp`] object with the imputed matrix
#' * `imputed`: a tibble of the imputed values (`feature_id`, `sample_id`, `sample_type`, `value`,
#'   and `fallback`: `TRUE` when the mean of all samples was used)
#' @md
#' @export
impute_zeros_with_mean_of_same_type <- function(se, mat_id) {
  mat <- se[[mat_id]]
  type <- SumExp::col_df(se)[["sample_type"]]
  non_zero <- mat
  non_zero[!is.finite(non_zero) | non_zero == 0] <- NA
  avg_all <- rowMeans(non_zero, na.rm = TRUE)
  imputed <- list()
  for (typ in unique(type)) {
    i_typ <- type == typ
    # The mean of the same type; NaN when the feature has no non-zero value in that type
    avg_typ <- rowMeans(non_zero[, i_typ, drop = FALSE], na.rm = TRUE)
    fallback <- is.nan(avg_typ)
    avg_typ[fallback] <- avg_all[fallback]
    for (ii in seq_len(nrow(mat))) {
      is_zero <- i_typ & mat[ii, ] == 0
      if (!any(is_zero)) next
      mat[ii, is_zero] <- avg_typ[ii]
      imputed[[length(imputed) + 1]] <- tibble::tibble(
        feature_id = rownames(mat)[ii], sample_id = colnames(mat)[is_zero], sample_type = typ,
        value = unname(avg_typ[ii]), fallback = fallback[[ii]]
      )
    }
  }
  se[[mat_id]] <- mat
  imputed <- if (length(imputed) == 0) {
    tibble::tibble(feature_id = character(), sample_id = character(), sample_type = character(),
                   value = numeric(), fallback = logical())
  } else {
    dplyr::bind_rows(imputed)
  }
  list(se = se, imputed = imputed)
}

#' Identify outliers
#'
#' Missing values (`NA`) are left out of the mean and SD, and are not outliers themselves.
#'
#' @param times A numeric value for the threshold. mean +/- times * sd
#' @param x A numeric vector
#'
#' @returns A logical vector indicating whether each element is an outlier
#' @export
identify_outliers <- function(x, times = 3) {
  m <- mean(x, na.rm = TRUE)
  sd <- stats::sd(x, na.rm = TRUE)
  out <- (x > m + times * sd) | (x < m - times * sd)
  out[is.na(out)] <- FALSE
  out
}

#' Count outlying internal standard features per sample
#'
#' In log scale (peak areas deviate by factors). The mean and SD of each internal standard are of
#' its non-zero values; a zero (the IS was not found in the sample) counts as outlying.
#'
#' @param se A [`SumExp::SumExp`] object
#' @param mat_id The name of a matrix in `se`
#' @param times A numeric value for the threshold. mean +/- times * sd
#' @returns A numeric vector of the number of outlying internal standard features per sample
#' @md
#' @export
count_outliers_per_sample <- function(se, mat_id, times = 3) {
  x <- se[[mat_id]]
  if (nrow(x) == 0) return(stats::setNames(rep(0, ncol(x)), colnames(x)))   # No IS left
  is_missing <- !is.finite(x) | x <= 0
  x[is_missing] <- NA
  x <- log(x)
  outlying <- apply(x, 1, identify_outliers, times = times) | t(is_missing)
  # A samples x IS matrix (transposed by `apply` above); `apply` gives a vector with one IS only
  outlying <- matrix(outlying, nrow = ncol(x), dimnames = list(colnames(x), rownames(x)))
  return(rowSums(outlying))
}

##  NORMALIZATION METHODS  ---------------------------------

#' Get the values of the internal standard of each feature for "Closest RT" normalization
#'
#' The IS of a feature, in this order (the first that gives one):
#' 1. Targeted compounds of a compound group (`Quant\<group>`): an IS of the same group
#'    (`IS\<group>`) whose name matches the compound's name ([is_name_match()]).
#' 2. Targeted compounds without a group: an IS without a group (of the general pool) whose name
#'    matches. A name never matches across groups, nor between grouped and ungrouped.
#' 3. Targeted compounds of a group: the IS of the group closest in RT.
#' 4. All features: the IS of the general pool closest in RT (an IS itself: itself).
#' The general pool is all IS but those left out in the app (`excluded_groups`: all IS of these
#' groups; `excluded_is`: these IS by name). Names that are not in the data are ignored.
#'
#' @param se A [`SumExp::SumExp`] object
#' @param istd_se A [`SumExp::SumExp`] object of internal standard features
#' @param mat_id The name of a matrix in `se`
#' @param verbose A logical value indicating whether to show messages
#' @param excluded_groups,excluded_is Groups and IS (names) left out of the general pool
#' @returns A list:
#' * `mat`: a numeric matrix of the values of the IS of each feature (the rows of `se`)
#' * `feat_nm`: the names of these IS
#' * `rt`: their retention times
#' * `how`: how each IS was chosen (e.g. "Name match in group PFAS", "Closest RT")
#' @export
get_data_of_closest_istd <- function(se, istd_se, mat_id, verbose = TRUE,
                                     excluded_groups = character(), excluded_is = character()) {
  rt_x <- util$retention_time(se)
  rt_is <- util$retention_time(istd_se)
  is_name <- SumExp::row_df(istd_se)$feature_name
  is_type <- util$std_type(istd_se)
  is_group <- ifelse(grepl("^IS\\\\", is_type), sub("^IS\\\\", "", is_type), NA_character_)
  f_type <- util$std_type(se)
  f_group <- ifelse(grepl("^Quant\\\\", f_type), sub("^Quant\\\\", "", f_type), NA_character_)
  f_name <- SumExp::row_df(se)$feature_name
  targeted <- util$is_targeted_feature(se)
  is_is <- util$is_internal_std(se)

  groups <- unique(stats::na.omit(is_group))
  if (verbose && length(groups) > 0) cat("Compound groups: ", paste0("IS\\", groups, collapse = ", "), "\n")
  for (g in setdiff(groups, f_group)) warning(paste0("No quantification features for the compound group: IS\\", g))
  general <- !(is_group %in% excluded_groups) & !(is_name %in% excluded_is)
  if (!any(general)) {
    warning("All internal standards are left out of Closest RT normalization outside their groups: all are used.")
    general[] <- TRUE
  }
  closest <- function(x, pool) {
    i <- which(pool)
    if (length(i) == 0 || is.na(x)) return(NA_integer_)
    i[which.min(abs(rt_is[i] - x))]
  }
  idx <- rep(NA_integer_, nrow(se))
  how <- rep(NA_character_, nrow(se))
  for (k in seq_len(nrow(se))) {
    in_group <- !is.na(f_group[k]) & !is.na(is_group) & is_group == f_group[k]
    if (targeted[k] && !is.na(f_group[k])) {
      idx[k] <- is_name_match(f_name[k], is_name, rt_is, rt_x[k], in_group)
      if (!is.na(idx[k])) how[k] <- paste("Name match in group", f_group[k])
    } else if (targeted[k]) {
      idx[k] <- is_name_match(f_name[k], is_name, rt_is, rt_x[k], is.na(is_group) & general)
      if (!is.na(idx[k])) how[k] <- "Name match"
    }
    if (is.na(idx[k]) && any(in_group)) {
      idx[k] <- closest(rt_x[k], in_group)
      if (!is.na(idx[k])) how[k] <- paste("Closest RT in group", f_group[k])
    }
    if (is.na(idx[k])) {
      idx[k] <- closest(rt_x[k], if (is_is[k]) rep(TRUE, length(rt_is)) else general)
      if (!is.na(idx[k])) how[k] <- "Closest RT"
    }
  }
  # dim(mat) == dim(se) Not dim(istd_se)
  mat <- istd_se[[mat_id]][idx, , drop = FALSE]
  rownames(mat) <- rownames(se)
  list(mat = mat, feat_nm = is_name[idx], rt = rt_is[idx], how = how)
}

#' The name of a feature or IS for matching: lower case, without the "_std" and "_IS" labels
#' @noRd
.match_key <- function(x) {
  x <- gsub("_(is|std)(?=[_\\s()]|$)", "", tolower(x), perl = TRUE)
  trimws(gsub("\\s+", " ", x))
}

#' The IS whose name matches a compound's name (for [get_data_of_closest_istd()])
#'
#' Compared without case and without "_std" / "_IS". In this order, the first step with a match
#' gives it (several in a step: the closest in RT):
#' 1. the IS name without "[...]" (e.g. "Perfluoro-n-[13C4]butanoic acid") is the compound name;
#' 2. also without the "-..." parts with a digit at its end (e.g. "Atrazine-d5", "Cotinine-13C-d3")
#'    it is the compound name;
#' 3. the IS name without "[...]" contains the compound name.
#'
#' A branched isomer without a match ("..._branched" / "..._branch", e.g. "Perfluoro-n-octanoic
#' acid_branched"): the same steps with the name without that ending, i.e. the IS of the linear
#' compound.
#'
#' @param name The compound name
#' @param is_name,rt_is The names and RTs of all IS
#' @param rt The compound's RT
#' @param pool Which IS may be used (logical, as `is_name`)
#' @returns The index of the IS in `is_name`, or `NA`
#' @export
is_name_match <- function(name, is_name, rt_is, rt, pool = rep(TRUE, length(is_name))) {
  key <- .match_key(name)
  if (is.na(key) || !nzchar(key) || !any(pool)) return(NA_integer_)
  # Without "[...]" (a label inside the name; "--" left by it made one "-")
  k0 <- trimws(gsub("\\s+", " ", gsub("-{2,}", "-", gsub("\\[[^]]*\\]", "", .match_key(is_name)))))
  # Also without the "-..." parts with a digit at the end (labels such as "-d5", "-13C6")
  k1 <- k0
  repeat {
    k_new <- trimws(sub("-[^- ]*[0-9][^- ]*$", "", k1))
    if (identical(k_new, k1)) break
    k1 <- k_new
  }
  for (hit in list(k0 == key, k1 == key, grepl(key, k0, fixed = TRUE))) {
    i <- which(hit & pool)
    if (length(i) == 0) next
    if (length(i) == 1 || is.na(rt)) return(i[1])
    return(i[which.min(abs(rt_is[i] - rt))])
  }
  # A branched isomer without an IS of its own: the IS of the compound without "_branched"
  stem <- trimws(sub("[_ ]branch(ed)?$", "", key))
  if (!identical(stem, key) && nzchar(stem)) return(is_name_match(stem, is_name, rt_is, rt, pool))
  NA_integer_
}

#' Get the LOESS fit model
#'
#' Per sample, a robust (`family = "symmetric"`: an IS that disagrees with the others gets less
#' weight) straight-line (`degree = 1`) LOESS of log(IS / its mean) along RT, fitted on the internal
#' standards only. It can predict outside the RT range of the IS (`surface = "direct"`): the trend
#' goes on in a straight line; how far is limited by [loess_rt()].
#'
#' Earlier versions added copies of the first and last IS at the ends of the RT range of all
#' features (so that every feature got a value); those copies counted the edge IS twice and pulled
#' the curve towards them, e.g. when an edge IS collapsed in some injections.
#'
#' @param istd_se A [`SumExp::SumExp`] object of internal standard features
#' @param excl_cat A character vector of the categories to exclude
#' @param span A numeric value for the span of the LOESS fit
#' @param mat_id The name of a matrix in `istd_se`
#'
#' A sample with fewer than 3 internal standards with values gets a flat fit instead (a number: the
#' mean of its log(IS / mean)), as the LOESS fit fails with 2 points and is flat at 0 with 1.
#'
#' @returns A list of the LOESS fit models (or flat fits, numbers), one per sample; attribute
#'   `is_rt_range`: the RT range of the internal standards
#' @md
#' @export
get_loess_fit <- function(istd_se, excl_cat, span, mat_id) {
  # Log-transform the data
  istd_log <- log(istd_se[[mat_id]])
  rt_istd <- util$retention_time(istd_se)

  # Normalize the data using the internal standards
  # Mean of each internal standard feature for overall measurement samples
  # , excluding the calibration curve and blank samples
  mat <- log(util$exclude_ctrl_smpl_cat(istd_se, excl_cat)[[mat_id]])
  stopifnot("Failed interncal control(s)! value = 0" = all(is.finite(mat)))
  istd_m <- rowMeans(mat)
  # Subtract the mean from the data
  fr_m_log <- istd_log - istd_m

  # # Earlier versions: copies of the first and last IS at the ends of the RT range of all features
  # istd_smallest_rt <- fr_m_log[which.min(rt_istd), ]
  # istd_largest_rt <- fr_m_log[which.max(rt_istd), ]
  # fr_m_log <- rbind(istd_smallest_rt, istd_largest_rt, fr_m_log)
  # LOESS fit of the internal standard features along RT (robust, straight line; see above)
  loess_fit <- purrr::map(seq_len(ncol(fr_m_log)), function(ii) {
    y <- fr_m_log[, ii]
    y[is.finite(y) == FALSE] <- NA
    stopifnot(identical(names(y), rownames(istd_se)))
    if (sum(!is.na(y)) < 3) return(mean(y, na.rm = TRUE))   # Flat (see above)
    suppressWarnings(stats::loess(y ~ rt_istd, span = span, degree = 1, family = "symmetric",
                                  surface = "direct"))
    # suppressWarnings(stats::loess(y ~ c(overall_rt_range, rt_istd), span = span))   # Earlier
  })
  names(loess_fit) <- colnames(fr_m_log)
  attr(loess_fit, "is_rt_range") <- range(rt_istd, na.rm = TRUE)
  loess_fit
}

#' Maximum extrapolation of the LOESS normalization beyond the RT range of the internal standards
#' (minutes): further out, the trend at that distance is used (held flat)
#' @export
LOESS_MAX_EXTRAPOLATION <- 1

#' The RT at which the LOESS fit is read for features at `rt`: their own RT within the RT range of
#' the IS and up to [LOESS_MAX_EXTRAPOLATION] minutes beyond it; further out, that limit
#'
#' @param rt Retention times of the features
#' @param is_rt_range The RT range of the internal standards (attribute `is_rt_range` of
#'   [get_loess_fit()])
#' @export
loess_rt <- function(rt, is_rt_range) {
  pmin(pmax(rt, is_rt_range[1] - LOESS_MAX_EXTRAPOLATION), is_rt_range[2] + LOESS_MAX_EXTRAPOLATION)
}

#' A note per feature eluting more than [LOESS_MAX_EXTRAPOLATION] minutes outside the RT range of
#' the internal standards (`NA`: within)
#'
#' @inheritParams loess_rt
#' @export
is_rt_range_note <- function(rt, is_rt_range) {
  d_before <- is_rt_range[1] - rt
  d_after <- rt - is_rt_range[2]
  dplyr::case_when(
    d_before > LOESS_MAX_EXTRAPOLATION ~ sprintf(
      "Elutes %.1f min before the first IS (%.2f min): no IS nearby; RT-based normalization (LOESS, Closest RT) is extrapolated",
      d_before, is_rt_range[1]),
    d_after > LOESS_MAX_EXTRAPOLATION ~ sprintf(
      "Elutes %.1f min after the last IS (%.2f min): no IS nearby; RT-based normalization (LOESS, Closest RT) is extrapolated",
      d_after, is_rt_range[2]),
    TRUE ~ NA_character_
  )
}

#' Multivariate (PCA) internal standard normalization
#'
#' Per-sample normalization factor derived from the first principal component of UVN-scaled
#' (unit-variance scaled, NOT mean-centered) internal standard peak areas. The factor is rescaled
#' to a mean of 1 so the normalized values stay in the same order of magnitude as the raw data.
#' Follows Surowiec et al. (2017), Metabolomics 13:114.
#'
#' @param se A [`SumExp::SumExp`] object with the features to be normalized
#' @param istd_se A [`SumExp::SumExp`] object of internal standard features only, with the same
#'   samples in the same order as `se`
#' @param mat_id The name of a matrix in `se` and `istd_se`
#'
#' @returns A list:
#' * `normalized`: a numeric matrix with the same dimensions as `se[[mat_id]]`
#' * `factor`: the per-sample normalization factor (PC1 score / its mean), named by sample ID
#' * `loadings`: the loadings of the internal standards on PC1
#' * `explained_variance`: the fraction of the (uncentered) internal standard variance on PC1
#' * `is_used`: IDs of the internal standards used (those with a positive, finite variance)
#' @md
#' @export
multivariate_is_pca_normalization <- function(se, istd_se, mat_id) {
  stopifnot(identical(colnames(se), colnames(istd_se)))
  is_x <- t(istd_se[[mat_id]]) # Samples in rows, internal standards in columns
  if (any(!is.finite(is_x))) stop("Internal standard data contain NA, NaN or infinite values.")
  if (any(is_x <= 0)) stop("Internal standard peak areas must be > 0.")

  # UVN scaling WITHOUT mean centering
  is_sd <- apply(is_x, 2, stats::sd)
  keep <- is.finite(is_sd) & is_sd > 0
  if (sum(keep) < 2) stop("At least two internal standards with non-zero variance are required.")
  is_scaled <- sweep(is_x[, keep, drop = FALSE], 2, is_sd[keep], FUN = "/")

  # PCA without centering via SVD (`prcomp()` centers by default)
  svd_fit <- svd(is_scaled, nu = 1, nv = 1)
  t1 <- svd_fit$u[, 1] * svd_fit$d[1]
  p1 <- svd_fit$v[, 1]
  if (sum(p1) < 0) { # The sign of a PC is arbitrary; orient it along the peak areas
    t1 <- -t1
    p1 <- -p1
  }
  if (any(t1 <= 0)) stop("Non-positive PC1 scores; the normalization factor is undefined.")
  norm_factor <- stats::setNames(t1 / mean(t1), colnames(se))

  list(
    normalized = sweep(se[[mat_id]], 2, norm_factor, FUN = "/"),
    factor = norm_factor,
    loadings = stats::setNames(p1, colnames(is_x)[keep]),
    explained_variance = svd_fit$d[1]^2 / sum(svd_fit$d^2),
    is_used = colnames(is_x)[keep]
  )
}

##  COMPARISON OF NORMALIZATION METHODS  -------------------

#' RSD% of a vector (100 × SD / mean): missing values left out; `NA` with fewer than 2 values or a
#' mean of 0 or less. The one definition used by the app, the reports and the QC filter.
#'
#' @param x A numeric vector
#' @returns A number
#' @export
rsd_perc <- function(x) {
  x <- x[!is.na(x)]
  m <- mean(x)
  if (length(x) < 2 || !is.finite(m) || m <= 0) NA_real_ else 100 * stats::sd(x) / m
}

#' Median RSD% of replicate samples per matrix
#'
#' RSD% is computed per feature within each class (replicate group, e.g. a QC class or a
#' calibration level) of the sample category `cat`, then the median over all features and classes
#' is taken. Targeted features are used; if there are none (non-target mode), all features except
#' internal standards are used.
#'
#' @param se A [`SumExp::SumExp`] object, including the matrices in `mat_ids`
#' @param mat_ids A character vector of matrix IDs to compare
#' @param cat The sample category of the replicates, e.g. `"QC"` or `"CalCurve"`
#' @returns A named numeric vector of the median RSD% per matrix ID. `NA` when it cannot be
#'   computed, e.g. without replicates.
#' @md
#' @export
median_rsd_per_matrix <- function(se, mat_ids, cat = "QC") {
  qc_se <- util$extract_ctrl_smpl_cat(se, cat)
  is_tgt <- util$is_targeted_feature(qc_se)
  qc_se <- if (any(is_tgt)) qc_se[is_tgt, ] else qc_se[!util$is_internal_std(qc_se), ]
  qc_class <- SumExp::col_df(qc_se)$Class
  vapply(stats::setNames(nm = mat_ids), function(mat_id) {
    rsd <- unlist(lapply(unique(qc_class), function(cl) {
      apply(qc_se[[mat_id]][, qc_class == cl, drop = FALSE], 1, rsd_perc)
    }))
    rsd <- rsd[is.finite(rsd)]
    if (length(rsd) == 0) NA_real_ else stats::median(rsd)
  }, numeric(1))
}

#' Whether there are QC replicates to compute RSD% (a QC class with at least two samples)
#'
#' @param se A [`SumExp::SumExp`] object
#' @returns `TRUE` or `FALSE`
#' @export
has_qc_replicates <- function(se) {
  qc_class <- SumExp::col_df(util$extract_ctrl_smpl_cat(se, "QC"))$Class
  any(table(qc_class) >= 2)
}

#' QC RSD% of each feature
#'
#' RSD% is computed within each QC class with at least two samples; with several QC classes the
#' median over the classes is taken. Per batch (`by_batch`): within each QC class of each batch,
#' the median over the classes of a batch, then the median over the batches.
#'
#' @param se A [`SumExp::SumExp`] object
#' @param mat_id The name of a matrix in `se`
#' @param by_batch Per batch (`batch_id`) instead of all batches pooled
#' @returns A numeric vector of RSD% per feature (rows of `se`); `NA` when it cannot be computed,
#'   e.g. all values are zero or missing
#' @export
qc_rsd_per_feature <- function(se, mat_id, by_batch = FALSE) {
  qc_se <- util$extract_ctrl_smpl_cat(se, "QC")
  batch <- as.character(SumExp::col_df(qc_se)$batch_id)
  median_na <- function(m) apply(m, 1, \(v) if (all(is.na(v))) NA_real_ else stats::median(v, na.rm = TRUE))
  if (by_batch && length(unique(batch)) > 1) {
    per_batch <- vapply(unique(batch), function(b) {
      unname(.qc_rsd_median_over_classes(qc_se[, batch == b], mat_id))
    }, numeric(nrow(se)))
    out <- median_na(matrix(per_batch, nrow = nrow(se)))
  } else {
    out <- .qc_rsd_median_over_classes(qc_se, mat_id)
  }
  stats::setNames(out, rownames(se))
}

#' The median over the QC classes (with at least two samples) of the RSD% within each class
.qc_rsd_median_over_classes <- function(qc_se, mat_id) {
  qc_class <- SumExp::col_df(qc_se)$Class
  classes <- names(which(table(qc_class) >= 2))
  if (length(classes) == 0) return(rep(NA_real_, nrow(qc_se)))
  per_class <- vapply(classes, function(cl) {
    apply(qc_se[[mat_id]][, qc_class == cl, drop = FALSE], 1, rsd_perc)
  }, numeric(nrow(qc_se)))
  per_class <- matrix(per_class, nrow = nrow(qc_se))
  apply(per_class, 1, \(v) if (all(is.na(v))) NA_real_ else stats::median(v, na.rm = TRUE))
}

#' RSD% of each feature within each QC group, for all batches pooled ("Global") and, per batch,
#' within each batch
#'
#' Zeros (not detected, or at most the blank after blank subtraction) are included and counted. A
#' feature without values (removed, e.g. by the blank filter) has no RSD% and no count of zeros.
#'
#' @param m A numeric matrix (features in rows, the QC injections in columns)
#' @param qc_class The QC group of each column
#' @param batch The batch of each column
#' @param by_batch Also per batch
#' @returns A tibble of `batch` ("Global" or the batch ID), `QC`, `feature_id` (the row names of
#'   `m`), `rsd` (`NA` when all values are zero or missing), `n` (QC injections) and `n_zero`
#' @export
qc_rsd_by_group <- function(m, qc_class, batch, by_batch = FALSE) {
  batch <- as.character(batch)
  sets <- c(list(Global = rep(TRUE, ncol(m))),
            if (by_batch && length(unique(batch)) > 1) lapply(stats::setNames(nm = unique(batch)), \(b) batch == b))
  rows <- lapply(names(sets), function(b) {
    lapply(unique(qc_class[sets[[b]]]), function(cl) {
      cols <- sets[[b]] & qc_class == cl
      if (sum(cols) < 2) return(NULL)
      x <- m[, cols, drop = FALSE]
      n_val <- rowSums(!is.na(x))
      removed <- n_val == 0
      mu <- rowMeans(x, na.rm = TRUE)
      sd <- sqrt(rowSums((x - mu)^2, na.rm = TRUE) / (n_val - 1))
      rsd <- ifelse(n_val >= 2 & is.finite(mu) & mu > 0, 100 * sd / mu, NA_real_)
      tibble::tibble(batch = b, QC = cl, feature_id = rownames(m), rsd = rsd, n = sum(cols),
                     n_zero = ifelse(removed, NA_integer_, as.integer(rowSums(!is.na(x) & x <= 0))))
    })
  })
  out <- dplyr::bind_rows(unlist(rows, recursive = FALSE))
  if (nrow(out) == 0) {
    out <- tibble::tibble(batch = character(), QC = character(), feature_id = character(),
                          rsd = numeric(), n = integer(), n_zero = integer())
  }
  out
}

#  -----  BLANK FILTERING  -----------------------------------------------------

#' The ratio of the blank filter: the maximum or the mean of each feature in the study samples
#' over its mean in the blanks
#'
#' Only the study samples count: not the QCs, calibration standards or blanks (their injection
#' type, `.ctrl_cat`, is empty).
#'
#' @param sumexp A [`SumExp::SumExp`] object
#' @param mat_id The name of a matrix in `sumexp`
#' @param stat "max" or "mean": the statistic of the study samples
#' @returns A named numeric vector (one per feature); `NA` (or `Inf`, `NaN`) when it cannot be
#'   computed, e.g. no study samples, no blanks or no values
#' @export
blank_ratio <- function(sumexp, mat_id, stat = c("max", "mean")) {
  stat <- match.arg(stat)
  cat_ <- util$ctrl_smpl_cat(sumexp)
  m <- sumexp[[mat_id]]
  is_blank <- cat_ %in% "Blank"
  is_study <- is.na(cat_) | cat_ == ""
  blank_avg <- rowMeans(m[, is_blank, drop = FALSE], na.rm = TRUE)
  s <- m[, is_study, drop = FALSE]
  sample_stat <- if (stat == "max") {
    suppressWarnings(apply(s, 1, max, na.rm = TRUE))   # -Inf without values
  } else {
    rowMeans(s, na.rm = TRUE)
  }
  stats::setNames(sample_stat / blank_avg, rownames(m))
}

#' Filter features based on blank samples
#'
#' Criteria: Keep a feature if [`stat`] (maximum or mean) of the study samples > [`factor`] *
#' mean of the blanks (QCs and calibration standards do not count; see [blank_ratio()])
#'
#' @param se A [`SumExp::SumExp`] object
#' @param mat_id The name of a matrix in `se`
#' @param factor A numeric value for the filtering factor.
#' @param stat "max" or "mean": the statistic of the study samples compared with the blanks
#' @returns A [`SumExp::SumExp`] object with the features filtered
#' @export
filter_by_blank <- function(sumexp, mat_id, factor = 5, stat = c("max", "mean")) {
  stat <- match.arg(stat)
  cat_ <- util$ctrl_smpl_cat(sumexp)
  if (!any(cat_ %in% "Blank")) {
    warning("No blank samples found. Skipping blank filtering.")
    return(sumexp)
  }
  if (!any(is.na(cat_) | cat_ == "")) {
    warning("No study samples found. Skipping blank filtering.")
    return(sumexp)
  }

  # A blank mean of 0 gives Inf (kept) or, without a signal in the samples either, NaN (removed)
  to_keep <- blank_ratio(sumexp, mat_id, stat) > factor
  to_keep[is.na(to_keep)] <- FALSE

  cat("Blank filtering: ", sum(!to_keep), " features removed (", sum(to_keep), " remain).\n", sep = "")
  sumexp[[mat_id]] <- util$extract_with_na(sumexp[[mat_id]], i = to_keep)

  SumExp::row_df(sumexp)[["blank_filtered"]] <- to_keep

  sumexp
}

##  BLANK SUBTRACTION  -------------------------------------

#' Subtract the average values of the blank samples from the samples
#'
#' @param sumexp A [`SumExp::SumExp`] object of the samples
#' @param no_change A condition to select the samples that should not be changed.
#' @param mat_ids The names of matrices in `sumexp`, from which the blank values are subtracted
#' @param out_mat_ids The names of the output matrices in the returned object.
#'   These should be the same size as `mat_ids` in the same order.
#'
#' Each batch is subtracted by the average of its own blank samples. A batch without blank samples
#' is subtracted by the average of all blank samples (of all batches).
#'
#' @param subtract `FALSE`: nothing is subtracted (processing option `--blank_subtract`); the
#'   output matrices are the input ones, without the blanks
#' @returns A [`SumExp::SumExp`] object with the blank values subtracted.
#'   The columns of the blanks are removed from the `sumexp`.
#' @md
#' @export
add_blank_subtracted_sumexp <- function(sumexp,
                                        no_change,
                                        mat_ids,
                                        out_mat_ids,
                                        subtract = TRUE) {
  stopifnot(length(mat_ids) == length(out_mat_ids))
  g <- ifelse(util$ctrl_smpl_cat(sumexp) == "Blank", "Blank", "Other")
  se_lst <- SumExp::split_columns(sumexp, g)
  blank_se <- se_lst[["Blank"]]     # NULL when there are no blank samples (e.g. a batch without)
  has_blank <- !is.null(blank_se) && ncol(blank_se) > 0
  sumexp <- se_lst[["Other"]]
  no_change <- no_change[g == "Other"]    # Blank has been split already
  if (!subtract) has_blank <- FALSE        # Nothing subtracted
  for (ii in seq(mat_ids)) {      # Paired `mat_ids` and `out_mat_ids`
    mat_id <- mat_ids[ii]
    blank_bat_ids <- if (has_blank) SumExp::col_df(blank_se)[["batch_id"]] else character(0)
    se_bat_ids <- SumExp::col_df(sumexp)[["batch_id"]]
    x_mat <- sumexp[[mat_id]]
    x_lab <- labelled::get_label_attribute(x_mat)
    mat_subt <- x_mat   # To store the blank-subtracted data
    for (i_batch in unique(blank_bat_ids)) {
      # Mean per feature of the blank samples in the batch
      blank_mean <- rowMeans(blank_se[[mat_id]][, blank_bat_ids == i_batch, drop = FALSE])
      # <<---- Subtract by blank average ---->> #
      is_batch_i <- se_bat_ids == i_batch
      to_be_chg <- is_batch_i & !no_change
      mat_subt[, to_be_chg] <- x_mat[, to_be_chg] - blank_mean
    }
    # Batches without blank samples: subtract the average of all blank samples
    no_blank_batches <- setdiff(unique(se_bat_ids), unique(blank_bat_ids))
    if (length(no_blank_batches) > 0 && has_blank) {
      all_blank_mean <- rowMeans(blank_se[[mat_id]])
      to_be_chg <- se_bat_ids %in% no_blank_batches & !no_change
      mat_subt[, to_be_chg] <- x_mat[, to_be_chg] - all_blank_mean
    }
    mat_subt[mat_subt < 0] <- 0
    sumexp[[out_mat_ids[ii]]] <- mat_subt |>
      labelled::set_label_attribute(paste(x_lab, if (subtract) "(blank adjusted)" else "(no blank subtraction)"))
  }
  sumexp
}


#  -----  CALIBRATION  ---------------------------------------------------------

##  CALIBRATION WORKING RANGE - UTILS  ---------------------

#' Get the values satisfying the condition
#'
#' @param cond A logical vector to select the values.
#' @param values A numeric or character vector of values.
#'   When it is a character vector, the values are converted to numeric.
#'
#' @returns The `values` that satisfies the condition `cond`.
#'   If no value satisfies the condition, return `NA_real_`.
#' @md
satisfying_values <- function(cond, values = names(cond)) {
  stopifnot(length(cond) == length(values))
  values <- as.numeric(values)
  if (all(!cond | is.na(cond))) {
    return(NA_real_)
  }
  values[which(cond)]
}

#' Split in columns and sort by the spiked concentration
#'
#' Split a matrix column-wise at the spiked concentration points and sort by the values
#'
#' @param cc_se A [`SumExp::SumExp`] object of the calibration curve samples
#' @param mat_id A matrix ID in the `cc_se`
#'
#' @returns A list of matrices of `mat_id` split column-wise. The names of the list are the
#'   spiked concentration points.
#'   Each element of the list is a matrix with the same number of rows as `mat_id` and the number
#'   of columns equal to the number of samples with the same spiked concentration.
#'   The list is sorted by the concentration values.
#' @md
split_in_columns_and_sort_by_spiked_conc <- function(cc_se, mat_id) {
  # Split the columns by the values
  conc <- util$spiked_conc_pts(cc_se)
  stopifnot("Spiked concentration values are not numeric" = is.numeric(conc))
  sorted <- stats::setNames(nm = sort(unique(conc)))

  lapply(sorted, \(.x) cc_se[[mat_id]][, conc == .x, drop = FALSE])
}

#' Apply a function to the values in `mat_id` of spiked concentration points
#'
#' @inheritParams split_in_columns_and_sort_by_spiked_conc
#' @inheritParams base::apply
#' @param FUN A function to apply to the values in `mat_id` of spiked concentration points.
#'   Ideally, the function should return a single value.
#' @returns A matrix (or vector when only one point) of the results of applying `FUN` to the
#'   values in `mat_id` per spiked concentration point
#' @md
apply_per_spiked_conc <- function(cc_se, mat_id, MARGIN, FUN, ..., simplify = TRUE) { # nolint
  cc_lst <- split_in_columns_and_sort_by_spiked_conc(cc_se, mat_id)

  # Checking that calibration standards are increasing with higher conc and if
  # not replacing lower signals with 0

  # Creating df with ncol = number of concentration points and nrow = number of compounds
  cal_curve_df <- data.frame(matrix(ncol = length(cc_lst), nrow = nrow(cc_se)))
  rownames(cal_curve_df) <- rownames(cc_se)
  colnames(cal_curve_df) <- names(cc_lst)

  # Looping through all concentrations and averaging all injections of same conc
  # for all compounds simultaneously
  for (i in seq_len(length(cc_lst))) {
    cal_curve_df[, i] <- rowMeans(cc_lst[[i]])
  }

  # Checking starting index of increase for all compounds
  for (comp in seq_len(nrow(cal_curve_df))) {
    start_ind <- find_increasing_start(cal_curve_df[comp, ])
    # NA: missing signals, e.g. chemicals removed by blank filtering (rows set to NA). Left as
    # they are; they end up without a proper calibration range
    if (is.na(start_ind)) next

    if (start_ind > 1) { # Change to 2 here if 0 always kept

      for (lst_ind in seq_len((start_ind - 1))) { # Remove first if 0 always kept seq_len((start_ind-1))[-1]
        cc_lst[[lst_ind]][comp, ] <- rep(0, ncol(cc_lst[[lst_ind]]))
      }
    }
  }

  out <- sapply(cc_lst, apply, MARGIN, FUN, ..., simplify = TRUE)
  # One chemical: a vector of the points; kept a matrix (one row)
  # (its names are then "<level>.<chemical>": the levels from the list)
  if (MARGIN == 1 && nrow(cc_se) == 1 && !is.matrix(out)) out <- matrix(out, 1, dimnames = list(rownames(cc_se), names(cc_lst)))
  out
}

#' Get the values of the given concentration points
#'
#' @param mat A matrix of values, in which the rows are chemicals and the columns are
#'   calibration points. The column names should be the concentration values at each point.
#' @param given_conc A vector or one value of the concentration points. If it is a vector, the
#'   length should be the same as the number of rows in `mat`.
#' @returns A vector of the values of the given concentration points
values_of_given_conc_in_mat <- function(mat, given_conc) {
  stopifnot(nrow(mat) == length(given_conc) || length(given_conc) == 1)
  stopifnot(any(!is.na(given_conc)))   # At least one value is not NA
  # Concentration values
  conc <- as.numeric(colnames(mat))
  stopifnot(all(given_conc[!is.na(given_conc)] %in% conc), anyDuplicated(conc) == 0)
  # Extract the value of the concentration point
  if (length(given_conc) == 1) {
    mat[, conc == given_conc]
  } else {
    sapply(seq_len(nrow(mat)), \(ii) {
      if (is.na(given_conc[ii])) {
        return(NA_real_)
      }
      mat[ii, conc == given_conc[ii]]
    })
  }
}

##  LOD/LLOQ  ----------------------------------------------

#' Compute the LOD/LLOQ
#'
#' @name compute_llox
#'
#' @param m_neg A numeric vector of the mean signals of the negative control samples
#' @param sd_neg A numeric vector of the standard deviation of the signals of the negative
#'   control samples
#' @param times Multiplication factor to the standard deviation of the signal to get the LOD or
#'   LLOQ. Common values are 3 and 10 for LOD and LLOQ, respectively.
#'
#' @returns A numeric vector of the LOD/LLOQ signal values for each chemical
NULL

#' Compute the LOD/LLOQ signal using mean + SD * times
#'
#' @inheritParams compute_llox
#' @inherit compute_llox returns
#' @export
compute_llox_signal_using_mean_plus_sd_times <- function(m_neg, sd_neg, times) {
  stopifnot(exprs = {
    length(m_neg) == length(sd_neg)
    length(times) == 1
  })
  if (any(is.na(sd_neg))) {
    stop("NA values in sd_neg. Cannot compute LOD/LLOQ using mean + SD * times.")
  }
  # Compute LOD/LLOQ using mean + SD * times
  llox_signal <- m_neg + times * sd_neg
  # Set the chemical IDs as names
  names(llox_signal) <- names(m_neg)
  llox_signal
}

#' Compute the LOD/LLOQ signal using mean * times
#'
#' @inheritParams compute_llox
#' @param sd_neg Not used. It is included to keep the same function signature as other
#'   `compute_llox*` functions.
#' @inherit compute_llox returns
#' @export
compute_llox_signal_using_mean_times <- function(m_neg, sd_neg, times) {
  stopifnot(exprs = {
    length(m_neg) == length(sd_neg)
    length(times) == 1
  })
  # Compute LOD/LLOQ using mean * times
  llox_signal <- m_neg * times
  # Set the chemical IDs as names
  names(llox_signal) <- names(m_neg)
  llox_signal
}

#' Get the minimum concentration points that satisfy the condition
#'
#' @param mat_cond A logical matrix, where each row is a chemical and each column is a concentration
#'   point. The spiked concentration points should be sorted in ascending order.
#'
#' @returns A numeric vector of the same length as the number of rows in `mat_cond`.
#' @md
#' @export
identify_min_pt_satisfying <- function(mat_cond) {
  apply(mat_cond, 1, \(.x) min(satisfying_values(.x)))
}

##  WITH DERIVED MIN/MAX CONCENTRATION  --------------------

#' Identify the maximum concentration point of the calibration samples
#'
#' @param mat_m A matrix of the mean signals per spiked concentration point. The columns are
#'   the spiked concentration points, which should be sorted in ascending order.
#' @param mat_q A matrix of the peak areas of the samples of interest
#'
#' @returns A numeric vector of the upper limit concentration points for the calibration curve.
#'   The names of the returned vector are the row names.
#'   Some returned values mean:
#'   * `0`  : All values of `mat_q` are zero for the row
#' @md
max_conc_for_curve <- function(mat_m, mat_q) {
  stopifnot(exprs = {
    nrow(mat_m) == nrow(mat_q)
    identical(rownames(mat_m), rownames(mat_q))
  })
  # Find maximum peak area of the samples of non-calibration samples
  max_in_q <- apply(mat_q, 1, max, na.rm = TRUE)
  # Find the concentration point that is just above the maximum peak area
  out <- identify_min_pt_satisfying(mat_m > max_in_q)
  out[max_in_q == 0] <- 0
  # Set to maximum concentration when all values are less than the maximum peak area
  max_pt <- max(as.numeric(colnames(mat_m)))
  out[is.na(out)] <- max_pt
  out <- labelled::set_label_attribute(out, "Maximum Concentration")
  stopifnot(identical(names(out), rownames(mat_q)))
  out
}

#' Make sure to have enough calibration curve samples
#'
#' @param max_conc A vector of the maximum concentration
#' @param min_conc A vector of the minimum concentration
#' @param conc_pts A numeric vector of spiked concentrations
#' @param min_n Required minimum number of concentrations for the calibration curve. If the
#'   number of concentrations is less than this, `NA` is returned.
#' @param enough_n Enough number of concentrations for the calibration curve; a range with fewer
#'   points is extended upwards to `max(enough_n, min_n)` points
#'
#' @returns A numeric vector of the maximum concentrations that provide enough number of spiked
#'   concentrations. The names are the same as the input vector `max_conc`. If the number of
#'   concentrations points is less than `min_n`, the returned value is set to `NA_real_`
#' @md
make_sure_to_have_enough_calcurve_pts <- function(max_conc, min_conc, conc_pts, min_n, enough_n) {
  stopifnot(length(max_conc) == length(min_conc))
  uniq_conc <- sort(unique(conc_pts))
  n_uniq_conc <- length(uniq_conc)
  # Indices of the minimum/maximum concentration points
  i_min <- match(min_conc, uniq_conc)
  i_max <- match(max_conc, c(0, uniq_conc)) - 1 # If `max_conc` == 0, take the largest range
  # Counting from minimum: at least `min_n` points (a range cut at the highest sample is extended
  # to the required minimum, not only to `enough_n`, which may be smaller)
  i_enough_from_min <- i_min + max(enough_n, min_n) - 1
  # Find the indices of the maximums that provide enough number of spiked concentration points
  i_max <- ifelse(i_enough_from_min <= i_max, i_max, i_enough_from_min)
  # Limit when `i_enough_from_min` > number of concentration points
  i_max <- ifelse(i_max > n_uniq_conc, n_uniq_conc, i_max)
  # If the number of valid concentration points is less than `min_n`, return NA
  i_max <- ifelse(i_max >= i_min + min_n - 1, i_max, NA_real_)
  out <- uniq_conc[i_max]
  names(out) <- names(max_conc)
  out <- labelled::copy_labels(max_conc, out)
  stopifnot(identical(names(out), names(max_conc)))
  out
}

#' Find the calibration curve limits and the LOD/LLOQ
#'
#' @param sumexp A [`SumExp::SumExp`] object including the calibration curve samples
#' @param mat_id The name of a matrix in `sumexp`
#' @param compute_llox_signal_fun A function to compute the LOD and LLOQ signals.
#'   It is expected to take three arguments: `m_neg`, `sd_neg`, and `times`.
#'   The function should return a numeric vector of the LOD or LLOQ signals for each chemical.
#' @param use_rsd20 A logical value indicating whether to use the RSD <= 20% condition for the
#'  LLOQ. If `FALSE`, only the signal > LLOQ signal condition is used.
#' @param min_n Required minimum number of concentrations for the calibration curve. 
#' @param enough_n Enough number of concentrations for the calibration curve
#'
#' @returns A [`SumExp::SumExp`] object with the calibration curve limits and the LOD/LLOQ. The
#'   added columns to the [`SumExp::row_df()`] of `sumexp` are: `min_c_conc`, `max_c_conc`, `lod`,
#'   `lloq`, `avg_signal_at_lloq`, `lod_signal`, `lloq_signal`, which are the lower and upper limits
#'   of the calibration curve, the LOD and LLOQ, the average signal at the LLOQ point, and the LOD
#'   and LLOQ in signal perspective, respectively.
#'   Some values in the columns are set to have the following meanings:
#'   * `min_c_conc` = NA : No valid concentration even at the top of the calibration curve
#'   * `max_c_conc` = NA : Not enough calibration curve samples to make a calibration curve
#'   * `max_c_conc` = 0  : All values are zero for the row
#'
#' @md
#' @seealso [max_conc_for_curve()]
#' @export
find_calib_lim_pts_and_llox_from_llox_signal <- function(sumexp,
                                                         mat_id,
                                                         compute_llox_signal_fun,
                                                         use_rsd20,
                                                         min_n,
                                                         enough_n) {
  neg_ctrl_or_not <- local({
    c_pt <- util$spiked_conc_pts(sumexp)
    is_neg_ctrl <- !is.na(c_pt) & c_pt == 0
    g <- ifelse(is_neg_ctrl, "Yes", "No")
    SumExp::split_columns(sumexp, g)
  })
  neg_ctrl_se <- neg_ctrl_or_not[["Yes"]]
  not_neg_ctrl_se <- neg_ctrl_or_not[["No"]]
  # Compute the mean and standard deviation of the negative control samples
  m_neg <- rowMeans(neg_ctrl_se[[mat_id]], na.rm = TRUE)
  sd_neg <- apply(neg_ctrl_se[[mat_id]], 1, stats::sd, na.rm = TRUE)
  stopifnot(exprs = {
    identical(names(m_neg), names(sd_neg))
    identical(names(m_neg), rownames(sumexp))
  })

  # Split the samples into calibration curve and other samples
  se_lst <- util$split_into_calcurve_and_other(not_neg_ctrl_se, out_names = c("cc", "quant"))
  # Get mean of signal per spiked concentration point
  # - Columns: spiked concentration points (sorted)
  # - Rows: chemicals
  mat_m <- apply_per_spiked_conc(se_lst$cc, mat_id, 1, mean, na.rm = TRUE)
  stopifnot(is.matrix(mat_m))

  # Limit of detection
  lod_signal <- compute_llox_signal_fun(m_neg, sd_neg, times = 3)
  stopifnot(identical(rownames(sumexp), names(lod_signal)))
  lod <- apply(mat_m > lod_signal, 1, \(.x) min(satisfying_values(.x)))

  # Lower limit of quantification
  lloq_signal <- compute_llox_signal_fun(m_neg, sd_neg, times = 10)
  stopifnot(identical(rownames(sumexp), names(lloq_signal)))
  mat_cond <- mat_m > lloq_signal

  # Throwing error telling user that no cal points > lloq
  if (!any(mat_cond)) {
    stop("No cal points above lloq_signal")
  }

  if (use_rsd20) {
    if (any(table(util$spiked_conc_pts(se_lst$cc)) < 2)) {
      stop("Some spiked concentration points have less than two samples. Cannot compute LLOQ")
    }
    # Get standard deviation of signal per spiked concentration point
    mat_sd <- apply_per_spiked_conc(se_lst$cc, mat_id, 1, stats::sd, na.rm = TRUE)
    stopifnot(is.matrix(mat_sd))

    mat_rsd <- mat_sd / mat_m
    mat_rsd[mat_m == 0] <- Inf  # Avoid division by zero
    mat_cond <- mat_cond & (mat_rsd <= 0.2)

    # Throwing error telling user that no cal points survived cut-offs
    if (!any(mat_cond)) {
      stop("No cal point RSD < 20% and above lloq_signal")
    }
  }
  lloq <- apply(mat_cond, 1, \(.x) min(satisfying_values(.x)))
  # Average signal of the LLOQ point
  avg_signal_at_lloq <- values_of_given_conc_in_mat(mat_m, lloq)
  # Calibration curve concentration lower limit.
  min_c_conc <- lloq
  min_c_conc <- labelled::set_label_attribute(min_c_conc, "Minimum Concentration")
  # Calibration curve concentration upper limit
  mat_q <- util$exclude_ctrl_smpl_cat(se_lst$quant, excl_cat = "QC")[[mat_id]]
  conc_pts <- as.numeric(colnames(mat_m))
  max_c_conc <- max_conc_for_curve(mat_m, mat_q) |>
    make_sure_to_have_enough_calcurve_pts(min_c_conc, conc_pts, min_n, enough_n)
  stopifnot(identical(names(min_c_conc), names(max_c_conc)))
  # Why a chemical has no valid calibration range (NA: valid), in the order of the checks above
  n_from_lloq <- vapply(lloq, \(l) if (is.na(l)) 0L else sum(conc_pts >= l), integer(1))
  range_issue <- dplyr::case_when(
    rowSums(mat_m > lloq_signal, na.rm = TRUE) == 0 ~
      "No calibration level above the LLOQ signal",
    is.na(lloq) ~ "No calibration level above the LLOQ signal with RSD% <= 20%",
    is.na(max_c_conc) ~ sprintf("Only %d calibration level(s) from the LLOQ upwards (minimum %d)",
                                n_from_lloq, min_n),
    TRUE ~ NA_character_
  )
  # No study sample or QC at or above the LLOQ (signal below the mean signal of the LLOQ level):
  # the full calibration range, from the LLOQ to the highest level, instead of one cut at the
  # highest sample (`enough_n`), to show where the chemical could have been quantified
  mat_sq <- util$exclude_ctrl_smpl_cat(se_lst$quant, excl_cat = "Blank")[[mat_id]]
  max_in_sq <- suppressWarnings(apply(mat_sq, 1, max, na.rm = TRUE))
  no_quant_samples <- !is.na(lloq) & !(max_in_sq >= avg_signal_at_lloq)
  no_quant_samples[is.na(no_quant_samples)] <- FALSE
  full <- no_quant_samples & !is.na(max_c_conc)
  max_c_conc[full] <- max(conc_pts)
  # data.frame for SumExp::row_df, instead of tibble
  limits_df <- data.frame(min_c_conc, max_c_conc, lod, lloq, avg_signal_at_lloq,
                          lod_signal, lloq_signal, range_issue, no_quant_samples)
  stopifnot(identical(rownames(limits_df), rownames(sumexp)))
  SumExp::row_df(sumexp) <- cbind(SumExp::row_df(sumexp), limits_df)
  sumexp
}

#' Check if the calibration curve has a proper calibration range
#'
#' @param sumexp A [`SumExp::SumExp`] object of the calibration curve samples.
#'   The object should have the calibration curve limits added by
#'   [add_calibration_curve_limits()]
#'   The minimum and maximum points are required.
#'
#' @returns A logical vector
#' @md
#' @export
has_proper_calibration_range <- function(sumexp) {
  # No LLOQ (no valid concentration point), or not enough calibration levels from the LLOQ upwards
  # (`make_sure_to_have_enough_calcurve_pts()` gives a level or NA, never 0)
  !is.na(SumExp::row_df(sumexp)[["min_c_conc"]]) & !is.na(SumExp::row_df(sumexp)[["max_c_conc"]])
}

#' Average the calibration curve replicates within each batch
#'
#' The calibration curve samples of each batch and concentration level are replaced by one sample
#' with their average (of every matrix; `NA` values left out). The other samples are unchanged.
#' The batches are those of the data file: without processing per batch (all samples in one batch,
#' `all`), its batch ID (`org_batch_id`), so that every batch still gives one point per level.
#' The averaged samples are named "CalAvg_B<batch>_<concentration>" (sample ID and name) and keep
#' the sample information of the first replicate; `n_averaged` is the number of replicates.
#'
#' @param se A [`SumExp::SumExp`] object with all samples
#' @returns A [`SumExp::SumExp`] object with the averaged calibration curve samples last
#' @export
average_calcurve_replicates <- function(se) {
  cd <- SumExp::col_df(se)
  is_cc <- util$ctrl_smpl_cat(se) == "CalCurve"
  if (!any(is_cc)) return(se)
  conc <- util$spiked_conc_pts(se)
  batch <- as.character(cd$batch_id)
  if ("org_batch_id" %in% names(cd)) batch <- dplyr::coalesce(as.character(cd$org_batch_id), batch)
  key <- ifelse(is_cc, paste(batch, conc, sep = "|"), NA_character_)
  keys <- unique(key[is_cc])
  first <- match(keys, key)
  ids <- paste0("CalAvg_B", batch[first], "_",
                format(conc[first], scientific = FALSE, drop0trailing = TRUE, trim = TRUE))
  average <- function(m) {
    avg <- vapply(keys, function(k) {
      r <- rowMeans(m[, key %in% k, drop = FALSE], na.rm = TRUE)
      r[is.nan(r)] <- NA_real_
      r
    }, numeric(nrow(m)))
    avg <- matrix(avg, nrow = nrow(m), dimnames = list(rownames(m), ids))
    labelled::copy_labels(m, cbind(m[, !is_cc, drop = FALSE], avg))
  }
  new_cd <- cd[c(which(!is_cc), first), , drop = FALSE]
  rownames(new_cd) <- c(rownames(cd)[!is_cc], ids)
  new_cd$sample_name[sum(!is_cc) + seq_along(ids)] <- ids
  new_cd$n_averaged <- c(rep(1L, sum(!is_cc)), as.integer(table(factor(key[is_cc], levels = keys))))
  mats <- lapply(stats::setNames(nm = names(se)), function(nm) average(se[[nm]]))
  do.call(SumExp::SumExp, c(mats, list(col_df = new_cd, row_df = SumExp::row_df(se),
                                       metadata = SumExp::metadata(se))))
}

#' Replace values outside the concentration range with NA
#'
#' @param x [`SumExp::SumExp`] object or a matrix of the calibration curve samples
#' @param ... Additional arguments. Not used.
#' @param mat_id The name of a matrix in `x` when `x` is a [`SumExp::SumExp`] object
#' @param conc A vector of concentrations of the calibration curve samples (`matrix`)
#' @param min_conc,max_conc A vector of minimum and maximum valid concentrations (`matrix`)
#'
#' @returns An object of the same class as `x` with the values outside the concentration range
#'   replaced with NA
#' @md
#' @export
replace_outside_concentration_range_with_na <- function(x, ...) {
  UseMethod("replace_outside_concentration_range_with_na")
}
#' @rdname replace_outside_concentration_range_with_na
#' @method replace_outside_concentration_range_with_na matrix
#' @export
replace_outside_concentration_range_with_na.matrix <-
  function(x, conc, min_conc, max_conc) {
    stopifnot(exprs = {
      length(conc) == ncol(x)
      length(min_conc) == nrow(x)
      length(max_conc) == nrow(x)
    })
    # Concentration values in a matrix, rows are features and columns are concentrations
    conc_mat <- matrix(rep(conc, each = nrow(x)), nrow = nrow(x))
    to_na <- conc_mat < min_conc | conc_mat > max_conc
    x[to_na] <- NA_real_
    x
  }
#' @rdname replace_outside_concentration_range_with_na
#' @method replace_outside_concentration_range_with_na SumExp
#' @export
replace_outside_concentration_range_with_na.SumExp <- function(x, mat_id) {
  x[[mat_id]] <- replace_outside_concentration_range_with_na.matrix(
    x = x[[mat_id]],
    conc = util$spiked_conc_pts(x),
    min_conc = SumExp::row_df(x)[["min_c_conc"]],
    max_conc = SumExp::row_df(x)[["max_c_conc"]]
  )
  x
}

#' Upper limit of quantification (ULOQ): the top of the linear range of a calibration curve
#'
#' The ULOQ is located the same way whether the curve is cut (`--enforce_linear_range`) or not,
#' and regardless of the minimum number of calibration levels: it is always the actual top of the
#' linear range. A cut curve keeps at least the minimum number of levels, so it can end above the
#' ULOQ (`top`); only `cut` decides whether the returned model and signal are the cut ones.
#'
#' - Linear models ([trim_to_linear_range()]): back-calculation of the calibration levels.
#' - Log calibration, any model ([linear_range_of_log_curve()]): the SCALiR algorithm.
#' - Quadratic models (without log calibration): no ULOQ.
#'
#' Values between the ULOQ and the top of the curve are above the linear range; values above the
#' top of the curve are extrapolated.
#' @name uloq
NULL

# Levels below which the linear range is not looked for: a line through two levels fits them exactly
.uloq_min_levels <- 3

#' The note of the linear range of a curve: the levels above the ULOQ, and where the curve ends
#'
#' @param label "Linear range" or "Linear range (SCALiR)"
#' @param uloq,top The ULOQ and the top of the (cut) curve
#' @param above The levels above the ULOQ (highest first)
#' @param dev Their back-calculated deviations (`NULL`: not shown)
#' @param cut,min_n As in [trim_to_linear_range()]
#' @param extra Further notes
#' @noRd
.linear_range_note <- function(label, uloq, top, above, dev = NULL, cut, min_n, extra = NULL) {
  pct <- function(x) sprintf("%.1f%%", 100 * x)
  num <- function(x) as.character(signif(x, 4))
  kept <- above[above <= top]   # In the cut curve although above the ULOQ (minimum of levels)
  note <- c(
    if (length(above) > 0) {
      sprintf("%s up to %s: level(s) %s above it%s; %s", label, num(uloq), paste(num(above), collapse = ", "),
              if (length(dev) > 0) paste0(" (back-calculated deviation ", paste(pct(dev), collapse = ", "), ")") else "",
              if (!cut) "not cut" else if (length(kept) == 0) "dropped" else
                sprintf("level(s) %s kept in the curve (minimum of %d levels), the others dropped",
                        paste(num(kept), collapse = ", "), min_n))
    },
    extra
  )
  if (length(note) == 0) NA_character_ else paste(note, collapse = "; ")
}

#' Cut a calibration curve at the ULOQ, keeping at least `min_n` levels
#'
#' @param conc Spiked concentration of each calibration sample
#' @param signal_fit The signal the curve is fitted on (`NA`: not in the curve)
#' @param model The fitted model of the curve
#' @param uloq The ULOQ
#' @param min_n The minimum number of calibration levels
#' @param refit A function of `signal_fit` that refits the model
#' @returns A list of `top`, `model`, `signal` and `dropped` (as [trim_to_linear_range()])
#' @noRd
.cut_curve_at <- function(conc, signal_fit, model, uloq, min_n, refit) {
  levels <- sort(unique(conc[!is.na(signal_fit)]))
  top <- min(max(levels), max(uloq, levels[min(min_n, length(levels))]))
  dropped <- sort(levels[levels > top], decreasing = TRUE)
  if (length(dropped) > 0) {
    signal_fit[!is.na(conc) & conc > top] <- NA
    model <- refit(signal_fit)
  }
  list(top = top, model = model, signal = signal_fit, dropped = dropped)
}

#' Trim a linear calibration curve to its linear range
#'
#' The ULOQ is looked for in `signal`, all calibration levels from the LLOQ up, whatever the range
#' of the curve (`signal_fit`, e.g. shortened by "Optimize"): the mean signal of each level is
#' back-calculated with a linear model of `signal`. While the top level deviates from its nominal
#' concentration by more than `max_dev` and more than 3 levels are left, the top level is left out
#' and the linear model refitted (with the same weighting method, linear models only). The highest
#' level left is the ULOQ. The curve keeps at least `min_n` levels: when cut, it ends at the ULOQ
#' or at its `min_n`-th level (`top`), and never above its own top.
#'
#' @param conc Spiked concentration of each calibration sample
#' @param signal Signal of the calibration samples of one chemical, all levels from the LLOQ up
#'   (`NA`: not used)
#' @param model The fitted linear model of the curve ([fit_and_test_calcurve_model()])
#' @param max_dev The maximum relative deviation of the top level (e.g. 0.15 for 15%)
#' @param min_n The minimum number of calibration levels
#' @param weight_method As in [fit_and_test_calcurve_model()]
#' @param cut Whether the curve is cut (`--enforce_linear_range`); only changes the note
#' @param signal_fit The signal the curve is fitted on (`NA`: not in the curve); by default `signal`
#' @returns A list of `uloq`, `top` (the top of the cut curve: the ULOQ, or higher to keep `min_n`
#'   levels), `model` (refitted on the levels up to `top`), `signal` (`signal_fit` with the levels
#'   above `top` `NA`), `dropped` (the levels of the curve above `top`) and `note` (`NA` when the
#'   curve is linear over its whole range)
#' @seealso [uloq]
#' @export
trim_to_linear_range <- function(conc, signal, model, max_dev, min_n, weight_method, cut = TRUE,
                                 signal_fit = signal) {
  refit <- \(s) fit_and_test_calcurve_model(conc, s, weight_method = weight_method, linear_only = TRUE)
  m <- if (identical(signal, signal_fit)) model else refit(signal)
  above <- numeric()
  dev <- numeric()
  repeat {
    levels <- sort(unique(conc[!is.na(signal)]))
    top <- levels[length(levels)]
    top_mean <- mean(signal[!is.na(signal) & conc == top])
    top_dev <- abs(m$best_model(top_mean) - top) / top
    if (!is.finite(top_dev) || top_dev <= max_dev || length(levels) <= .uloq_min_levels) break
    above <- c(above, top)
    dev <- c(dev, top_dev)
    signal[conc == top] <- NA
    m <- refit(signal)
  }
  curve <- .cut_curve_at(conc, signal_fit, model, top, min_n, refit)
  still <- if (is.finite(top_dev) && top_dev > max_dev) {
    sprintf("%s level %s still deviates %.1f%% (%d levels left)",
            if (length(above) > 0) "its top" else "Linear range: the top", signif(top, 4), 100 * top_dev, length(levels))
  }
  # The note names the levels of the curve only (not those above a curve shortened by "Optimize")
  in_curve <- above %in% conc[!is.na(signal_fit)]
  c(list(uloq = top), curve,
    list(note = .linear_range_note("Linear range", top, curve$top, above[in_curve], dev[in_curve], cut, min_n, still)))
}

#' The top of the linear range by the SCALiR algorithm
#'
#' Ponce et al. 2024, Anal. Chem. 96, 6566: ln(signal) = ln(conc) + b (slope 1); while the mean
#' squared residual is above `max_resid` and more than `min_n` points are left, the point farthest
#' from the line is removed. The top is the highest concentration left.
#'
#' @param conc Spiked concentration of each calibration sample
#' @param signal Signal of the calibration samples of one chemical, in the original scale (`NA`:
#'   not in the curve)
#' @returns The top of the linear range, `NA` with fewer than `min_n` positive points
#' @export
scalir_top <- function(conc, signal, max_resid = 0.01, min_n = 3) {
  ok <- !is.na(signal) & conc > 0 & signal > 0
  if (sum(ok) < min_n) return(NA_real_)
  cx <- conc[ok]
  x <- log(cx)
  y <- log(signal[ok])
  repeat {
    res <- y - (x + mean(y - x))   # Residuals of the line with slope 1
    if (mean(res^2) <= max_resid || length(x) <= min_n) break
    j <- which.max(abs(res))
    x <- x[-j]; y <- y[-j]; cx <- cx[-j]
  }
  max(cx)
}

#' The linear range of a calibration curve fitted in log scale (`--log_calibration`)
#'
#' The ULOQ is the top of the linear range by SCALiR ([scalir_top()]) among all points of `signal`
#' (all levels from the LLOQ up, whatever the range of the curve, e.g. shortened by "Optimize").
#' Without the points above it, the points SCALiR removed below it count again, so SCALiR is run
#' again on the points up to the ULOQ, until the ULOQ does not change. The curve keeps at least
#' `min_n` levels: when cut, it ends at the ULOQ or at its `min_n`-th level (`top`), never above
#' its own top, and the model is refitted on the points up to there.
#'
#' @param conc Spiked concentration of each calibration sample
#' @param signal Signal of the calibration samples of one chemical, in the original scale, all
#'   levels from the LLOQ up (`NA`: not used)
#' @param signal_fit The signal the curve is fitted on (original scale; `NA`: not in the curve)
#' @param model The fitted model of [fit_and_test_calcurve_model()]
#' @param min_n The minimum number of calibration levels
#' @param refit A function of `signal_fit` that refits the model
#' @param cut Whether the curve is cut (`--enforce_linear_range`); only changes the note
#' @returns A list as [trim_to_linear_range()]
#' @seealso [uloq]
#' @export
linear_range_of_log_curve <- function(conc, signal, signal_fit, model, min_n, refit, cut = TRUE) {
  levels <- sort(unique(conc[!is.na(signal_fit)]))
  sig <- signal
  uloq <- NA_real_
  repeat {
    u <- scalir_top(conc, sig)
    if (is.na(u)) break   # Fewer than 3 points left: the ULOQ found so far
    uloq <- u
    if (!any(!is.na(sig) & conc > u)) break
    sig[conc > u] <- NA
  }
  if (is.na(uloq)) {
    return(list(uloq = NA_real_, top = max(levels), model = model, signal = signal_fit, dropped = numeric(),
                note = "Linear range (SCALiR): fewer than 3 points with a signal"))
  }
  # The curve: up to the ULOQ, but at least `min_n` levels
  curve <- .cut_curve_at(conc, signal_fit, model, uloq, min_n, refit)
  c(list(uloq = uloq), curve,
    list(note = .linear_range_note("Linear range (SCALiR)", uloq, curve$top, sort(levels[levels > uloq], decreasing = TRUE),
                                   cut = cut, min_n = min_n)))
}

##  CALIBRATION CURVE FITTING  -----------------------------

#' Fit and test calibration curve models
#'
#' @param conc A vector of concentrations
#' @param signal A vector of signal values
#' @param weight_method The method to use for weighting the models. The options are:
#'   - `largestR2`: The model with the largest R2 value is used as the weight
#'   - `1`: Constant weight of 1
#'   - `1/x`: Inverse of the concentration
#'   - `1/x2`: Inverse of the concentration squared
#' @param penalty_quadratic The penalty for the quadratic models
#' @param linear_only Whether to fit linear models only (no quadratic ones)
#' @param log_log Whether to fit a straight line in log-log scale (`--log_calibration`; see
#'   [loglog_calcurve_model()]): then the weight is 1 and there are no quadratic models.
#'   `conc` and `signal` are always given in the original scale.
#'
#' @returns A list with the best model, the name of it, the R2 values of all models, and the
#'   number of unique concentrations. The best model is chosen as the model with the highest R2
#'   after applying the penalty to quadratic models; the penalty is used only for this choice
#'   (`R2s` are the real R2 values, `R2s_adj` those with the penalty). `NA` without a signal.
#' @examples
#' conc <- rep(c(0.1, 0.2, 0.5, 1, 2), 3)
#' signal <- conc * 5 + rnorm(length(conc))
#' fit_and_test_calcurve_model(conc, signal)
#' @name fit_calcurve_model
#' @md
NULL
#' @rdname fit_calcurve_model
#' @export
fit_and_test_calcurve_model <- function(conc,
                                        signal,
                                        weight_method = "largestR2",
                                        penalty_quadratic = 0,
                                        linear_only = FALSE,
                                        log_log = FALSE) {
  # If no signal return NA
  if (all(is.na(signal) | signal == 0)) {
    return(NA)
  }
  if (log_log) {
    m <- loglog_calcurve_model(conc, signal)
    if (is.null(m)) return(NA)
    r2 <- c("linear-1" = suppressWarnings(summary(m$inv_mod)$r.squared))
    return(rlang::list2(
      "best_model" = m$model, "best_model_name" = "linear-1", "R2s" = r2, "R2s_adj" = r2,
      "n_conc" = length(unique(conc[!is.na(signal)])), "inv_model" = m$inv_mod
    ))
  }

  # Weight alternatives
  weights_alt <- rlang::list2(
    "1" = rep(1, length(conc)),
    "1_div_x" = 1 / conc,
    "1_div_x2" = 1 / (conc^2),
  )

  # Limit the weight alternatives when one has been chosen
  if (weight_method != "largestR2") {
    weights_alt <- weights_alt[weight_method]
  }
  # Linear and quadratic models
  lmodels <- lapply(weights_alt, \(w) linear_calcurve_model(conc, signal, weights = w))
  names(lmodels) <- paste("linear", names(lmodels), sep = "-")

  # Quadratic models only when not restricted to linear ones (`--linear_only`)
  qmodels <- if (linear_only) list() else lapply(weights_alt, \(w) quadratic_calcurve_model(conc, signal, weights = w))
  if (length(qmodels) > 0) names(qmodels) <- paste("quadratic", names(qmodels), sep = "-")

  models <- c(lmodels, qmodels)
  r2s <- sapply(models, \(x) suppressWarnings(summary(x$inv_mod)$r.squared))
  # Panelty to quadratic models
  r2s_adj <- r2s
  is_quadratic <- grepl("quadratic", names(models))
  r2s_adj[is_quadratic] <- r2s[is_quadratic] - penalty_quadratic
  i_best <- which.max(r2s_adj)
  rlang::list2(
    "best_model" = models[[i_best]]$model,        # Best model by R2
    "best_model_name" = names(models)[i_best],
    "R2s" = r2s,
    "R2s_adj" = r2s_adj,
    "n_conc" = length(unique(conc[!is.na(signal)])),      # Number of unique concentrations
    "inv_model" = models[[i_best]]$inv_mod
  )
}
#' @param weights weights for linear model fit
#' @rdname fit_calcurve_model
quadratic_calcurve_model <- function(conc, signal, weights) {
  lmfit <- stats::lm(signal ~ conc + I(conc^2), weights = weights, model = FALSE)
  beta <- stats::coef(lmfit)
  a <- beta[["I(conc^2)"]]
  b <- beta[["conc"]]
  cc <- beta[["(Intercept)"]]
  model <- function(x) {
    det <- b^2 - 4 * a * (cc - x)
    det <- ifelse(det < 0, 0, det) # det < 0
    conc <- (-b + sqrt(det)) / (2 * a)
    conc
  }
  list(model = model, inv_mod = lmfit)
}
#' The highest concentration a quadratic curve gives: the concentration of its peak
#'
#' A quadratic curve that bends down (a < 0) rises to a peak and falls again. A signal at or above
#' the peak has no concentration on the curve: [quadratic_calcurve_model()] gives it the
#' concentration of the peak, -b / (2a), the same for all such signals (capped).
#'
#' @param m A fitted model of [fit_and_test_calcurve_model()] (`NA`: none)
#' @returns The capped concentration; `Inf` for a quadratic curve that bends up (no cap); `NA`
#'   for other curves (linear, log-log) or without a model
#' @export
quadratic_cap <- function(m) {
  if (!is.list(m) || !startsWith(m$best_model_name, "quadratic")) return(NA_real_)
  beta <- stats::coef(m$inv_model)
  a <- beta[["I(conc^2)"]]
  if (!is.finite(a) || a >= 0) return(Inf)
  -beta[["conc"]] / (2 * a)
}
#' @rdname fit_calcurve_model
linear_calcurve_model <- function(conc, signal, weights) {
  lmfit <- stats::lm(signal ~ conc, weights = weights, model = FALSE)
  beta <- stats::coef(lmfit)
  b1 <- beta[["conc"]]
  b0 <- beta[["(Intercept)"]]
  model <- function(x) {
    (x - b0) / b1
  }
  list(model = model, inv_mod = lmfit)
}
#' A straight line in log-log scale (`--log_calibration`): ln(signal) = b0 + b1 ln(conc), weight 1,
#' fitted on the points with a positive signal and concentration (a log of 0 does not exist). The
#' same scale as SCALiR, which finds the ULOQ of these curves ([scalir_top()]).
#'
#' @returns `NULL` with fewer than 2 such points; otherwise `model` (the concentration of a signal,
#'   both in the original scale; 0 for a signal of 0 or less, which is below the LOD) and `inv_mod`
#'   (the fit, `lm` of the log signal on `conc` = the log concentration)
#' @rdname fit_calcurve_model
loglog_calcurve_model <- function(conc, signal) {
  ok <- !is.na(signal) & !is.na(conc) & signal > 0 & conc > 0
  if (sum(ok) < 2) return(NULL)
  d <- data.frame(conc = log(conc[ok]), signal = log(signal[ok]))
  lmfit <- stats::lm(signal ~ conc, data = d, model = FALSE)
  beta <- stats::coef(lmfit)
  b1 <- beta[["conc"]]
  b0 <- beta[["(Intercept)"]]
  model <- function(x) {
    out <- ifelse(is.na(x), NA_real_, 0)
    pos <- !is.na(x) & x > 0
    out[pos] <- exp((log(x[pos]) - b0) / b1)
    out
  }
  list(model = model, inv_mod = lmfit)
}

#' Compute the concentration of features
#'
#' @param sumexp A [`SumExp::SumExp`] object of the samples
#' @param mat_id The name of a matrix in `sumexp` (the signal, in the original scale; also for
#'   curves fitted in log-log scale, whose models take the original scale)
#'
#' @returns A matrix of the concentration of features
#' @md
#' @export
compute_concentration <- function(sumexp, mat_id) {
  mat <- sumexp[[mat_id]]
  models <- SumExp::row_df(sumexp)$calcurve_model
  no_model <- is.na(models)
  # Calculate the concentration of each feature: one row each (`rbind`, not `sapply()`, which gives
  # a vector instead of a matrix with a single injection, e.g. one blank in a batch)
  conc <- do.call(rbind, lapply(seq_len(nrow(mat)), \(k) {
    if (no_model[k]) {
      return(rep(NA_real_, ncol(mat)))
    }
    # Concentration by the best model
    models[[k]]$best_model(mat[k, ])
  }))
  if (is.null(conc)) conc <- mat[, , drop = FALSE] * NA_real_   # No features
  dimnames(conc) <- dimnames(mat)
  conc <- labelled::set_label_attribute(conc, "Concentration")
  conc
}

##  POST CALIBRATION  --------------------------------------

#' Replace the values of a concentration matrix where a condition holds
#'
#' Where the condition or the replacement is `NA` (e.g. no LLOQ), the value is kept.
#'
#' @param c_mat A concentration matrix (chemicals in rows)
#' @param cond A logical matrix of the same size
#' @param value The replacement, one per chemical (row)
#' @returns `c_mat` with the replaced values and its labels
.replace_where <- function(c_mat, cond, value) {
  value <- matrix(value, nrow = nrow(c_mat), ncol = ncol(c_mat))
  cond <- cond & !is.na(value)
  cond[is.na(cond)] <- FALSE
  out <- c_mat
  out[cond] <- value[cond]
  labelled::copy_labels(c_mat, out)
}

#' Apply the LOD / LLOQ rules to the calibrated concentrations
#'
#' Each value is decided once, from its calculated concentration and its signal (no value is
#' replaced again after a first replacement):
#'
#' | Signal                                          | Concentration | Result      |
#' |-------------------------------------------------|---------------|-------------|
#' | below the LOD signal                            | any           | LLOQ / 4    |
#' | from the LOD signal to below the average signal | any           | LLOQ / 2    |
#' |   of the LLOQ level                             |               |             |
#' | at or above the average signal of the LLOQ level | below the LLOQ | the LLOQ   |
#' | at or above the average signal of the LLOQ level | at or above the LLOQ | unchanged (calibrated) |
#'
#' Chemicals without an LLOQ or the signals of the limits are not changed by the rules that need
#' them.
#'
#' @param sumexp A [`SumExp::SumExp`] object with the concentrations, the signal they were
#'   calculated from (see `util$src_mat_id_for_conc()`) and the `lloq`, `lod_signal` and
#'   `avg_signal_at_lloq` of each chemical (`row_df`; signals in the original scale)
#' @param conc_mat_id The name of the matrix with the calculated concentrations; it is replaced by
#'   the result
#' @returns `sumexp` with the concentrations after the rules
#' @md
#' @export
apply_llox_rules <- function(sumexp, conc_mat_id) {
  stopifnot(conc_mat_id %in% names(sumexp))
  conc <- sumexp[[conc_mat_id]]
  signal <- sumexp[[util$src_mat_id_for_conc(sumexp)]]
  rd <- SumExp::row_df(sumexp)
  lloq <- rd[["lloq"]]
  # Thresholds of each chemical (row) as matrices (signals in the original scale)
  as_mat <- function(v) matrix(v, nrow = nrow(conc), ncol = ncol(conc))
  lod_sig <- as_mat(rd[["lod_signal"]])
  lloq_sig <- as_mat(rd[["avg_signal_at_lloq"]])
  # The groups, all from the values before any replacement. A signal of 0 is never detected (also
  # when the LOD signal is 0, i.e. no signal in Cal0; see `util$is_detected()`)
  not_detected <- !util$is_detected(signal, lod_sig)
  detected <- !not_detected & signal < lloq_sig
  below_lloq <- signal >= lloq_sig & conc < as_mat(lloq)
  out <- conc
  out <- .replace_where(out, not_detected, lloq / 4)
  out <- .replace_where(out, detected, lloq / 2)
  out <- .replace_where(out, below_lloq, lloq)
  sumexp[[conc_mat_id]] <- labelled::copy_labels(conc, out)
  sumexp
}

#' Which concentrations the LOD/LLOQ rules replaced below the LOD or the LLOQ
#'
#' @param conc0 The concentrations before the rules
#' @param conc The concentrations after the rules (same dimensions)
#' @param lloq The LLOQ of each chemical (row)
#' @returns A character matrix: "n.d." (not detected: replaced by LLOQ/4), "n.q." (not quantified:
#'   replaced by LLOQ/2), otherwise `NA` (also for values set to the LLOQ, whose signal is at or
#'   above the LLOQ level)
#' @export
llox_flags <- function(conc0, conc, lloq) {
  lloq <- matrix(lloq, nrow = nrow(conc), ncol = ncol(conc))
  replaced <- !is.na(conc) & !is.na(lloq) & (is.na(conc0) | conc != conc0)
  flag <- matrix(NA_character_, nrow = nrow(conc), ncol = ncol(conc), dimnames = dimnames(conc))
  flag[replaced & conc == lloq / 4] <- "n.d."
  flag[replaced & conc == lloq / 2] <- "n.q."
  flag
}

#' The reported values below the LOD / LLOQ. Done after the decisions that use the replaced values
#' (e.g. which chemicals are exported), so that these are the same with and without replacement.
#'
#' - Study samples and QCs (`concn`): with `impute`, the replaced values (LLOQ/4, LLOQ/2, the
#'   LLOQ); a value without one (no LLOQ to impute with, see [fill_not_quantified()]) has no flag
#'   either, i.e. an empty cell. Without it, no value (`NA` in `conc`; `conc_flag` tells "n.d." /
#'   "n.q.").
#' - Blanks and calibration standards (`blank`, `calcurve`): never replaced. A value the rules
#'   would replace (also one set to the LLOQ, "n.q.") has no value: with `impute` no flag
#'   either (an empty cell), without it "n.d." / "n.q.".
#'
#' @param se `NULL` or a `SumExp` object with `conc` and `conc_flag` (and `conc_all`, `conc_flag_all`)
#' @param part "concn", "calcurve" or "blank"
#' @param impute Whether the values below the LOD / LLOQ are replaced (`--impute_llox`)
#' @returns `se` with the reported values
#' @export
censor_llox <- function(se, part = "concn", impute = TRUE) {
  if (is.null(se)) return(se)
  SumExp::metadata(se)$llox_imputed <- impute
  if (!all(c("conc", "conc_flag") %in% names(se))) return(se)
  pairs <- list(c("conc", "conc_flag"))
  if (all(c("conc_all", "conc_flag_all") %in% names(se))) pairs <- c(pairs, list(c("conc_all", "conc_flag_all")))
  lloq <- SumExp::row_df(se)$lloq
  for (p in pairs) {
    conc <- se[[p[1]]]
    flag <- se[[p[2]]]
    if (part %in% c("calcurve", "blank")) {
      # A value set to the LLOQ (signal at or above the LLOQ level, concentration below the LLOQ)
      if ("conc0" %in% names(se) && !is.null(lloq)) {
        l <- matrix(lloq, nrow(conc), ncol(conc))
        c0 <- se[["conc0"]]
        to_lloq <- is.na(flag) & !is.na(conc) & !is.na(l) & conc == l & (is.na(c0) | c0 != conc)
        flag[to_lloq] <- "n.q."
      }
      conc[!is.na(flag)] <- NA
      if (impute) flag[] <- NA_character_
    } else if (impute) {
      flag[is.na(conc)] <- NA_character_   # No LLOQ to impute with: an empty cell
    } else {
      conc[!is.na(flag)] <- NA
    }
    se[[p[1]]] <- conc
    se[[p[2]]] <- flag
  }
  se
}

#' Values without a concentration: "n.d." / "n.q." by their signal, as the LOD/LLOQ rules
#'
#' A value has no concentration when the chemical has no valid calibration curve in the batch
#' (neither its own nor the global one), or when none could be calculated from its signal. It gets
#' "n.d." when its signal is below the LOD signal (or missing or zero), otherwise "n.q.", with the
#' value of that rule (LLOQ/4, LLOQ/2). The LOD signal and the LLOQ are those of the chemical in
#' the batch, otherwise the global ones; without any LLOQ the value stays `NA` (with the flag).
#' Filled: the values of all chemicals (`conc_all`, `conc_flag_all`; the "Full" export sheet) and,
#' of the chemicals exported in the batch, `conc` and `conc_flag`. [censor_llox()] then decides
#' what is reported (blanks and calibration standards are never imputed).
#'
#' @param se `NULL` or a `SumExp` object of one batch (`concn`, `calcurve` or `blank`)
#' @param signal_mat The matrix of the signals of `se` in the original scale (as the LOD signal)
#' @param global_se `NULL` or a `SumExp` object of the global calibration with `lod_signal` and
#'   `lloq` in its `row_df`
#' @param exported The IDs of the chemicals exported in the batch
#' @returns A list of `se` and `no_lloq`: the chemicals with a value left without one (no LLOQ)
#' @export
fill_not_quantified <- function(se, signal_mat, global_se, exported) {
  none <- list(se = se, no_lloq = character())
  if (is.null(se) || ncol(se) == 0 || !all(c("conc_all", "conc_flag_all", signal_mat) %in% names(se))) {
    return(none)
  }
  rd <- SumExp::row_df(se)
  grd <- if (is.null(global_se)) NULL else SumExp::row_df(global_se)
  # A column of the batch, its missing values from the global calibration
  batch_or_global <- function(col) {
    v <- if (col %in% names(rd)) as.numeric(rd[[col]]) else rep(NA_real_, nrow(se))
    v[!is.finite(v)] <- NA
    if (!is.null(grd) && col %in% names(grd)) {
      g <- as.numeric(grd[[col]])[match(rownames(se), rownames(global_se))]
      g[!is.finite(g)] <- NA
      v <- dplyr::coalesce(v, g)
    }
    v
  }
  conc <- se[["conc_all"]]
  flag <- se[["conc_flag_all"]]
  empty <- is.na(conc) & is.na(flag)
  if (!any(empty)) return(none)
  as_mat <- function(v) matrix(v, nrow(conc), ncol(conc))
  lloq <- batch_or_global("lloq")
  signal <- se[[signal_mat]]
  detected <- util$is_detected(signal, as_mat(batch_or_global("lod_signal")))
  # No LOD signal at all: detected when there is a signal
  no_lod <- is.na(detected)
  detected[no_lod] <- (!is.na(signal) & signal > 0)[no_lod]
  flag[empty] <- ifelse(detected, "n.q.", "n.d.")[empty]
  conc[empty] <- (as_mat(lloq) * ifelse(detected, 1 / 2, 1 / 4))[empty]
  se[["conc_all"]] <- conc
  se[["conc_flag_all"]] <- flag
  ex <- rownames(se) %in% exported
  if (any(ex) && all(c("conc", "conc_flag") %in% names(se))) {
    c_ex <- se[["conc"]]
    f_ex <- se[["conc_flag"]]
    c_ex[ex, ] <- conc[ex, ]
    f_ex[ex, ] <- flag[ex, ]
    se[["conc"]] <- c_ex
    se[["conc_flag"]] <- f_ex
  }
  list(se = se, no_lloq = rownames(se)[rowSums(empty) > 0 & is.na(lloq)])
}

#' Find out in which calibration point there is continuous increase in following points
#'
#' @param signal A vector with signals from instrument sorted in increasing theoretical conc
#'
#' @returns Index of the cal point from which the signal always increases, up to the level with
#'   the highest signal (a top that flattens or falls, e.g. a saturating detector, does not count:
#'   that is for the ULOQ). `NA` when any signal is missing.
#' @md
#' @export
find_increasing_start <- function(signal) {
  signal <- as.double(unlist(signal)) # Also accepts a one-row data frame
  if (anyNA(signal)) return(NA_integer_)
  n <- which.max(signal)
  for (i in seq_len(n)) {
    if (all(diff(as.double(signal[i:n])) > 0)) {
      return(i)
    }
  }
  return(NA) # No such index found
}
