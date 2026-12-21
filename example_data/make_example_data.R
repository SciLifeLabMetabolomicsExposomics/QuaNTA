# ------------------------------------------------------------------------------------------- #
# Create the synthetic QuaNTA example dataset (MS-DIAL alignment export format)
#
# The dataset is fully synthetic: every value is drawn from the rules in this script (seeded, so
# the result is always the same). No measured data is used. The rules give each feature its own
# behaviour, typical of LC-HRMS (ESI+) data:
#   - 151 environmental chemicals and drugs (targeted, "Quant"), 22 internal standards ("IS"),
#     1 volumetric IS ("vIS") and 3 features marked for removal ("R"): names and IS groups as
#     listed below; m/z = [M+H]+ with a small mass error; retention times drawn by rule (a labelled
#     IS elutes with its compound)
#   - 45 common serum metabolites (targeted, with calibration curves; 2 not detectable)
#   - 1000 non-targeted features ("Unknown")
#   - per batch: 3 injections of a 14-level calibration curve (0-50 ng/mL), procedural blanks,
#     QCs (5 QC groups, 2 replicates each; not spiked with the environmental chemicals) and study
#     samples ("Healthy" and "Sick")
#   - built in: group differences, injection-order drift, matrix effects, batch effects (strong
#     for some features), outliers, failed injections (outlier samples), failing internal
#     standards, blank contaminants, carry-over, noisy features in QCs and missing values (zeros)
#
# Usage (from the project root):
#   Rscript example_data/make_example_data.R
#     the example dataset: example_data/QuaNTA_example_ESIpos.txt and .zip, and the same data as
#     the two tables of other tools in example_data/generic_format/
#   Rscript example_data/make_example_data.R --large <folder>
#     the large dataset (9 batches, 915 injections, 50,028 non-targeted features), zipped, into
#     <folder> (too large for the repository)
# ------------------------------------------------------------------------------------------- #

args <- commandArgs(TRUE)
large <- "--large" %in% args
if (large) {
  out_dir <- args[which(args == "--large") + 1]
  if (is.na(out_dir)) stop("--large needs an output folder")
  out_name <- "QuaNTA_synthetic_50250x915"
  n_batch <- 9L
  n_per_group_batch <- 21L                     # Study samples per group and batch
  n_blank <- rep(c(8L, 8L, 7L), 3)             # Procedural blanks per batch
  n_nontarget <- 50028L
} else {
  out_dir <- "example_data"
  out_name <- "QuaNTA_example_ESIpos"
  n_batch <- 3L
  n_per_group_batch <- 20L
  n_blank <- c(7L, 8L, 8L)
  n_nontarget <- 1000L
}
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
set.seed(20261218)
batches <- as.character(seq_len(n_batch))
special <- "3"                                 # The batch with outlying calibration points etc.

lnorm <- function(n, sd, meanlog = 0) exp(stats::rnorm(n, meanlog, sd))

# -----  TARGETED FEATURES  ----------------------------------------------------------------- #
# Name, Comment (IS groups: "Quant\<group>" compounds use the IS "IS\<group>") and the [M+H]+ m/z
targets <- utils::read.csv(text = '
name,comment,mz
Clothianidin,Quant,250.0160
"1,3-benzothiazole",Quant,136.0214
"1,3-Di-o-tolylguanidine",Quant,240.1495
"1,3-Diphenylguanidine",Quant,212.1182
1H-Benzimidazole,Quant,119.0604
1H-Benzotriazole,Quant,120.0556
1-Methyl-1H-benzotriazole,Quant\\1MTBZ,134.0713
1-Methylbenzotriazole-d3_IS,IS\\1MTBZ,137.0901
2-Hydroxybenzimidazole,Quant,135.0553
3\'-Hydroxycotinine,Quant\\Cotinine,193.0972
4- & 5-Methyl-1H-benzotriazole,Quant,134.0713
4-(Methylnitrosamino)-1-(3-pyridyl)-1-butanol,Quant\\NNAL,210.1237
4-(Methylnitrosamino)-1-(3-pyridyl)-1-butanol-d5_IS,IS\\NNAL,215.1551
4-Methyl Hippuric Acid,Quant,194.0812
"5,6-Dimethylbenzimidazole",Quant,147.0917
Primidone,Quant,219.1128
Amoxicillin,Quant,366.1118
Arnicolide C,Quant,335.1853
Atenolol,Quant,267.1703
Atorvastatin,Quant,559.2603
Atrazine,Quant\\ATZ,216.1010
Atrazine desethyl,Quant,188.0697
Isoproturon,Quant,207.1492
Atrazine desisopropyl,Quant,174.0541
Atrazine-2-hydroxy,Quant\\ATZ_2OH,198.1349
Atrazine-2-hydroxy-d5_IS,IS\\ATZ_2OH,203.1663
Atrazine-d5_IS,IS\\ATZ,221.1324
Benodanil,Quant,323.9883
Benzenesulfonamide,Quant,158.0270
Benzoic acid,Quant,123.0441
Cymoxanil,Quant,199.0826
Pyrimethanil,Quant,200.1182
Dimethomorph,Quant,388.1310
"Bis(1,3-dichloro-2-propyl) Phosphate_IS",R,328.9849
Butocarboxim,Quant,213.0692
Caffeine,Quant,195.0877
Caprolactam,Quant,114.0913
Carbamazepine,Quant\\CBZ,237.1022
"Carbamazepine-10,11-epoxide",Quant\\CBZ,253.0972
Carbamazepine-d10_IS,IS\\CBZ,247.1650
Carbendazim,Quant\\CBDZ,192.0768
Carbendazim-d3_IS,IS\\CBDZ,195.0956
Carbofuran,Quant,222.1125
Cefoperazone,Quant,646.1490
Telmisartan,Quant,515.2442
Chlormequat,Quant,122.0731
2-Ethylhexyl diphenyl phosphate,Quant,363.1720
4-Methylbenzylidene camphor,Quant,255.1743
Thiacloprid,Quant,253.0309
Levetiracetam,Quant,171.1128
Clenbuterol,Quant,277.0869
Tris(2-chloroethyl) phosphate,Quant,284.9611
Tris(1-chloro-2-propyl) phosphate,Quant,327.0080
Imazalil,Quant,297.0556
Codeine,Quant,300.1594
Corticosterone,Quant,347.2217
Cortisol,Quant,363.2166
Cotinine,Quant\\Cotinine,177.1022
Cotinine-13C-d3_IS,IS\\Cotinine,181.1241
Coumaphos,Quant,363.0217
Crystal violet,Quant,372.2434
Nicotine,Quant,163.1230
Cyclohexylamine,Quant,100.1121
Metoclopramide,Quant,300.1474
Daidzein,Quant\\Daidzein,255.0652
Daidzein-d6_IS,IS\\Daidzein,261.1028
DEET,Quant\\DEET,192.1383
DEET-d10_IS,IS\\DEET,202.2010
Dehydrocostus lactone,Quant,231.1380
Dexpanthenol,Quant,206.1387
Methoxyfenozide,Quant,369.2173
Terbuthylazine,Quant,230.1167
Dibutyl Phthalate-d4_IS,IS,283.1842
Aldicarb,Quant,191.0849
Diclofenac,Quant\\Diclofenac,296.0240
Diclofenac-d4_IS,IS\\Diclofenac,300.0491
Diethyl Phthalate-d4_IS,IS,227.1216
Dimethoate,Quant,230.0063
Propoxur,Quant,210.1125
Di-n-octyl-phthalate-d4_IS,R,395.3089
Diphenyl Phosphate,Quant\\DPP,251.0468
Diphenyl Phosphate-d10_IS,IS\\DPP,261.1096
Disperse Orange 1,Quant,319.1190
Disperse yellow 3,Quant,270.1237
Diuron,Quant,233.0243
Diuron-d6_IS,vIS,239.0620
Fluoxetine,Quant,310.1413
Enterolactone,Quant\\Enterolactone,299.1278
Enterolactone-13C3_IS,IS\\Enterolactone,302.1379
Fenuron,Quant,165.1022
Fexofenadine,Quant,502.2949
Flamprop,Quant,322.0641
Fluconazole,Quant,307.1113
Hexazinone,Quant,253.1659
Cyprodinil,Quant,226.1339
Icaridin,Quant,230.1751
Erythromycin,Quant,734.4685
Amitriptyline,Quant,278.1903
Indigo Blue,Quant,263.0815
Ipconazole,Quant,334.1681
Irbesartan,Quant,429.2397
Ivermectin B1a,Quant,897.4998
Lamotrigine,Quant,256.0151
Azoxystrobin,Quant,404.1241
Temazepam,Quant,301.0738
Malaoxon,Quant,315.0662
Malathion,Quant,331.0433
Memantine,Quant,180.1747
Metalaxyl,Quant,280.1543
Quetiapine,Quant,384.1740
Metformin,Quant,130.1087
Metformin-d6_IS,R,136.1463
Methamidophos,Quant,142.0086
Melamine,Quant,127.0727
Myclobutanil,Quant,289.1215
Metronidazole,Quant,172.0717
"N,N-Diethyl-4-methoxybenzamide",Quant,208.1332
"N,N-Dimethyldecylamine N-oxide",Quant,202.2165
Chlorotoluron,Quant,213.0789
Nigericin,Quant,742.5100
Difenoconazole,Quant,406.0720
N-Lauroylsarcosine,Quant,272.2220
N-Methyldodecylamine,Quant,200.2373
N-n-Butylbenzenesulfonamide,Quant,214.0896
Norharmane,Quant\\Norharmane,169.0760
Norharmane-d7_IS,IS\\Norharmane,176.1199
Octocrylene,Quant,362.2115
O-Desmethylvenlafaxine,Quant,264.1958
Methadone,Quant,310.2165
Oxazepam,Quant,287.0582
Oxybenzone,Quant\\Oxybenzone,229.0859
Oxybenzone-d3_IS,IS\\Oxybenzone,232.1048
Paracetamol,Quant,152.0706
Phenylparaben,Quant,215.0703
Progesterone,Quant\\Progesterone,315.2319
Progesterone-d9_IS,IS\\Progesterone,324.2884
Ondansetron,Quant,294.1601
Propiconazole,Quant,342.0771
Propranolol,Quant,260.1645
Pyrazosulfuron ethyl,Quant,415.1027
Quinoline,Quant,130.0651
Terbutryn,Quant,242.1434
Red 2G,Quant,466.0359
Lorazepam,Quant,321.0192
Rupestonic acid,Quant,249.1485
Salbutamol,Quant,240.1594
Sertraline,Quant,306.0811
Ketamine,Quant,238.0993
Sotalol,Quant,273.1267
Mirtazapine,Quant,266.1652
Spiroxamine,Quant,298.2741
Sulfamethazine,Quant,279.0910
Sulfamethoxazole,Quant,254.0594
Sulisobenzone,Quant,309.0427
TCMTB,Quant,238.9766
Sulfapyridine,Quant,250.0645
Tepraloxydim_1,Quant,342.1467
Tepraloxydim_2,Quant,342.1467
Testosterone,Quant\\Testosterone,289.2162
Testosterone-d3_IS,IS\\Testosterone,292.2351
Flutriafol,Quant,302.1099
Thyroxine,Quant\\Thyrox,777.6942
Thyroxine-13C6_IS,IS\\Thyrox,783.7143
Prochloraz,Quant,376.0381
Tributyl phosphate-d27_IS,IS\\TBP,294.3410
Diltiazem,Quant,415.1686
Triclocarban,Quant,314.9853
Triethyl Phosphate-d15_IS,IS,198.1721
Trimethoprim,Quant,291.1452
Tri-N-butyl phosphate,Quant\\TBP,267.1716
Triphenyl phosphate,Quant\\TPP,327.0781
Triphenyl phosphate-d15_IS,IS\\TPP,342.1722
Methomyl,Quant,163.0536
Morphine,Quant,286.1438
Tylosin,Quant,916.5264
Valsartan,Quant,436.2343
Venlafaxine,Quant,278.2115
', strip.white = TRUE, colClasses = c("character", "character", "numeric"))
n_t <- nrow(targets)
kind <- sub("\\\\.*", "", targets$comment)                       # Quant, IS, vIS, R
group <- ifelse(grepl("\\\\", targets$comment), sub(".*\\\\", "", targets$comment), NA)
is_q <- kind == "Quant"
is_is <- !is_q                                                   # IS, vIS and R: IS-like signals

# Retention times: compounds spread over the gradient (more of them late); a labelled IS elutes
# with its compound (same IS group, or the same name without the label), others anywhere
rt <- 0.8 + 14 * stats::rbeta(n_t, 1.6, 1.1)
base_name <- function(x) tolower(sub("(-(13C[0-9]*|d[0-9]+))+(_IS)?$|_IS$", "", sub("-13C-d3", "-d3", x)))
for (i in which(is_is)) {
  partner <- if (!is.na(group[i])) which(is_q & group %in% group[i])[1] else which(is_q & tolower(targets$name) == base_name(targets$name[i]))[1]
  if (!is.na(partner)) rt[i] <- rt[partner] + stats::rnorm(1, 0, 0.03)
}
mz <- targets$mz * (1 + stats::rnorm(n_t, 0, 2e-6))               # Mass error, ~2 ppm

# Response of each compound: signal = slope * conc^p / (1 + conc / sat), plus a background
# (procedural, in every injection, as a concentration); detection limit (as a concentration):
# below it a signal is mostly not detected (0)
slope <- 10^pmax(4.7, 8.4 - exp(stats::rnorm(n_t, log(1.1), 0.6)))
p_exp <- stats::rnorm(n_t, 1, 0.05)
sat <- ifelse(stats::runif(n_t) < 0.25, stats::runif(n_t, 40, 200), Inf)
dl_levels <- c(0.003, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.5, 1, 2, 5, 20, 40)
dl <- sample(dl_levels, n_t, replace = TRUE, prob = c(32, 4, 15, 21, 33, 15, 4, 9, 3, 9, 1, 4, 1)) *
  exp(stats::runif(n_t, -0.3, 0))
bkg <- ifelse(stats::runif(n_t) < 0.45, 0, exp(stats::rnorm(n_t, log(0.02), 1.6)))
contam <- sample(which(is_q), round(0.05 * sum(is_q)))           # Contaminants of the procedure
bkg[contam] <- stats::runif(length(contam), 1, 10)
cv0 <- stats::runif(n_t, 0.04, 0.12)                              # Replicate variation (log scale)
is_level <- 10^stats::runif(n_t, 7, 8.15)                        # Signal of the IS-like features
resp <- function(conc) slope * conc^p_exp / (1 + conc / sat)

# QCs (pooled serum, not spiked): most environmental chemicals are absent or near the detection
# limit; a level per QC group
qc_groups <- c("QCall", "QC1", "QC2", "QC3", "QC4")
qc_base <- ifelse(stats::runif(n_t) < 0.55, 0, pmin(exp(stats::rnorm(n_t, log(0.6), 1.8)), 40))
qc_conc <- sapply(qc_groups, function(g) qc_base * lnorm(n_t, if (g == "QCall") 0.1 else 0.4))

# Study samples: most compounds within the calibration range, some rarely detected; 10 with a
# group difference (Sick vs Healthy)
rare <- stats::runif(n_t) < 0.2 | dl > 5
med_conc <- exp(stats::runif(n_t, log(pmin(3 * dl, 5)), log(20)))
sd_conc <- stats::runif(n_t, 0.4, 0.8)
de_targets <- sample(which(is_q & !rare & dl <= 0.5), 10)
de_targets_fold <- stats::runif(10, 1.5, 3)^sample(c(-1, 1), 10, replace = TRUE)

# Batch response per feature (mild), strong for 8 compounds in the special batch (corrected by
# batch-wise calibration)
f_batch <- sapply(batches, function(b) lnorm(n_t, 0.15))
strong_bt_targets <- sample(which(is_q), 8)
if (special %in% batches) {
  f_batch[strong_bt_targets, special] <- ifelse(stats::runif(8) < 0.5, stats::runif(8, 0.4, 0.6), stats::runif(8, 1.8, 2.5))
}

# -----  INJECTIONS  ------------------------------------------------------------------------ #
cal_levels <- c(0, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.5, 1, 2, 5, 10, 20, 50)
cal_label <- sub("\\.", "-", format(cal_levels, scientific = FALSE, drop0trailing = TRUE, trim = TRUE))
# Per batch: blank, calibration curve A, blank, then the study samples with the QCs and blanks
# evenly spread (calibration curve C in the middle), then blank, calibration curve B, blank
seq_all <- list()
io_next <- 1L
n_no <- c(Healthy = 0L, Sick = 0L)
for (b in batches) {
  cal <- function(curve) data.frame(type = "Standard", class = paste0("C", cal_label), conc = cal_levels,
                                    curve = curve, tag = paste0("Cal", cal_label, "_E"))
  qcs <- data.frame(type = "QC", class = rep(qc_groups, each = 2), conc = NA, curve = NA,
                    tag = ifelse(rep(qc_groups, each = 2) == "QCall", "QCall", paste0(rep(qc_groups, each = 2), "_QC")))
  qcs <- qcs[sample(nrow(qcs)), ]
  blk_grp <- sample(rep_len(paste0("PROCBLK", 1:4), n_blank[as.integer(b)]))
  blks <- data.frame(type = "Blank", class = "Blk", conc = NA, curve = NA, tag = blk_grp)
  smp <- data.frame(type = "Sample", class = sample(rep(c("Healthy", "Sick"), each = n_per_group_batch)),
                    conc = NA, curve = NA, tag = NA)
  n_s <- nrow(smp)
  n_mid_blk <- nrow(blks) - 4L
  qc_at <- round(seq(0, n_s, length.out = nrow(qcs)))[-1]
  blk_at <- if (n_mid_blk > 0) round(seq(0, n_s, length.out = n_mid_blk + 2))[-c(1, n_mid_blk + 2)] else integer()
  mid <- list(qcs[1, ])
  qi <- 2L
  bi <- 3L
  for (s in seq_len(n_s)) {
    mid[[length(mid) + 1]] <- smp[s, ]
    if (s %in% blk_at && bi <= nrow(blks) - 2L) { mid[[length(mid) + 1]] <- blks[bi, ]; bi <- bi + 1L }
    while (qi <= nrow(qcs) && qi - 1L <= sum(qc_at <= s)) { mid[[length(mid) + 1]] <- qcs[qi, ]; qi <- qi + 1L }
    if (s == n_s %/% 2) mid[[length(mid) + 1]] <- cal("C")
  }
  ord <- rbind(blks[1, ], cal("A"), blks[2, ], do.call(rbind, mid), blks[nrow(blks) - 1L, ], cal("B"), blks[nrow(blks), ])
  stopifnot(nrow(ord) == 3 * 14 + nrow(qcs) + nrow(blks) + n_s)
  ord$batch <- b
  ord$io <- seq(io_next, length.out = nrow(ord))
  io_next <- io_next + nrow(ord)
  ord$pos <- (seq_len(nrow(ord)) - 1) / (nrow(ord) - 1)            # Position in the batch (drift)
  for (r in which(ord$type == "Sample")) {
    k <- ord$class[r]
    n_no[[k]] <- n_no[[k]] + 1L
    ord$tag[r] <- sprintf("%s%03d", substr(k, 1, 1), n_no[[k]])
  }
  ord$name <- sprintf("%s_B%s_%d", ord$tag, b, ord$io)
  seq_all[[b]] <- ord
}
inj <- do.call(rbind, seq_all)
rownames(inj) <- NULL
n_inj <- nrow(inj)
is_smp <- inj$type == "Sample"
is_serum <- inj$type %in% c("Sample", "QC")

# Signal level of each injection, common to all features (so that the internal standards correct
# it): injection-to-injection variation, drift over the injection order (per batch), the matrix
# effect of serum, and failed injections (a far too low or high signal; outlier samples)
drift_rate <- stats::setNames(stats::runif(n_batch, 0.15, 0.35), batches)
lev <- lnorm(n_inj, 0.12) * exp(-drift_rate[inj$batch] * inj$pos)
lev[is_serum] <- lev[is_serum] * 0.75 * lnorm(sum(is_serum), 0.2)
failed <- list("1" = 0.1, "2" = c(0.08, 8), "3" = 0.12)
for (b in intersect(names(failed), batches)) {
  j <- sample(which(is_smp & inj$batch == b), length(failed[[b]]))
  lev[j] <- lev[j] * failed[[b]]
}

# -----  TARGETED VALUES  ------------------------------------------------------------------- #
qc_col <- match(inj$class, qc_groups)
vals_t <- matrix(0, n_t, n_inj)
for (r in seq_len(n_inj)) {
  b <- inj$batch[r]
  conc <- switch(
    inj$type[r],
    Standard = rep(inj$conc[r], n_t),
    QC = qc_conc[, qc_col[r]],
    Blank = rep(0, n_t),
    Sample = {
      cc <- med_conc * lnorm(n_t, sd_conc)
      cc[rare] <- ifelse(stats::runif(sum(rare)) < 0.8, 0, cc[rare] * 0.1)
      if (inj$class[r] == "Sick") cc[de_targets] <- cc[de_targets] * de_targets_fold
      pmin(cc, 40)
    }
  )
  b_r <- bkg * if (inj$type[r] == "Blank") lnorm(n_t, 0.5) else 1
  expected <- (resp(conc) + slope * b_r) * f_batch[, b] * lev[r]
  sdlog <- cv0 * (1 + 1.5 * pmin(1, dl / pmax(conc + b_r, 1e-6)))
  v <- expected * exp(stats::rnorm(n_t, 0, sdlog))
  # Not detected: mostly below the detection limit, sometimes just above it
  thr <- slope * dl
  p_nd <- ifelse(expected < thr, 0.85, ifelse(expected < 2 * thr, 0.25, 0))
  v[stats::runif(n_t) < p_nd] <- 0
  # IS-like features: the IS level, the same in every injection type
  v[is_is] <- is_level[is_is] * f_batch[is_is, b] * lev[r] * lnorm(sum(is_is), 0.06)
  vals_t[, r] <- v
}
# Outlying values in the study samples
sc <- which(is_smp)
k <- sample(length(vals_t[is_q, sc]), round(0.01 * length(vals_t[is_q, sc])))
vals_t[is_q, sc][k] <- vals_t[is_q, sc][k] * stats::runif(length(k), 5, 15)
# The special batch: single outlying calibration points (~10% of the compounds), extreme values in
# a few QC injections, and carry-over into one blank
if (special %in% batches) {
  cal_sp <- which(inj$batch == special & inj$type == "Standard")
  for (i in sample(which(is_q), round(0.1 * sum(is_q)))) {
    j <- sample(cal_sp, 1)
    vals_t[i, j] <- vals_t[i, j] * sample(c(stats::runif(1, 2.5, 4), 0.25), 1)
  }
  qc_sp <- which(inj$batch == special & inj$type == "QC")
  k <- sample(length(vals_t[is_q, qc_sp]), round(0.02 * length(vals_t[is_q, qc_sp])))
  vals_t[is_q, qc_sp][k] <- vals_t[is_q, qc_sp][k] * stats::runif(length(k), 3, 8)
  blk_sp <- sample(which(inj$batch == special & inj$type == "Blank"), 1)
  cal_mid <- cal_sp[inj$conc[cal_sp] == 0.5][1]
  carry <- sample(which(is_q), 5)
  vals_t[carry, blk_sp] <- pmax(vals_t[carry, blk_sp], vals_t[carry, cal_mid]) * stats::runif(5, 1, 3)
}
# Failing internal standards: not detected in part of the injections
for (f in list(c("Thyroxine-13C6_IS", 0.15), c("Progesterone-d9_IS", 0.2))) {
  i <- which(targets$name == f[1])
  vals_t[i, sample(n_inj, round(as.numeric(f[2]) * n_inj))] <- 0
}

# -----  SERUM METABOLITES (targeted, all injections)  -------------------------------------- #
mets <- utils::read.csv(text = "
name,mz,rt
Creatinine,114.06619,1.02
Creatine,132.07675,0.95
L-Carnitine,162.11247,0.91
Acetylcarnitine,204.12303,1.21
Lysine,147.11301,0.86
Dimethylglycine,104.07043,0.90
5-Hydroxyindoleacetic acid,192.06612,4.21
Hexanoylcarnitine,260.18563,6.03
Octanoylcarnitine,288.21693,7.42
Decanoylcarnitine,316.24824,8.64
Palmitoylcarnitine,400.34214,11.83
Ornithine,133.09670,0.84
Valine,118.08626,1.12
Leucine,132.10191,2.31
Isoleucine,132.10191,2.12
Methionine,150.05833,1.52
Phenylalanine,166.08626,3.58
Tyrosine,182.08117,1.93
LysoPC(18:0),524.37009,13.62
Proline,116.07060,0.98
Guanosine,284.09907,1.88
LysoPC(20:4),544.34170,12.71
Cytidine,244.09244,0.97
Kynurenic acid,190.04987,5.18
Indole-3-propionic acid,190.08626,8.12
Indole-3-acetic acid,176.07060,7.21
Hippuric acid,180.06552,4.93
Phenylacetylglutamine,265.11828,5.11
Glycodeoxycholic acid,450.32164,11.94
Pyridoxine,170.08149,1.41
Xanthine,153.04070,1.33
Paraxanthine,181.07200,3.71
Arginine,175.11953,0.87
Trigonelline,138.05495,0.92
Nicotinamide,123.05529,1.62
Pantothenic acid,220.11795,3.33
Riboflavin,377.14556,5.62
Serotonin,177.10224,2.41
Carnosine,227.11399,0.90
Glycocholic acid,466.31631,10.62
Taurocholic acid,516.29895,10.14
Glycochenodeoxycholic acid,450.32140,11.58
Cholic acid,409.29485,11.21
Adenosine,268.10405,2.02
Serine,106.04995,0.83
", strip.white = TRUE)
n_m <- nrow(mets)
m_slope <- exp(stats::rnorm(n_m, log(2e7), 1))                    # Signal per ng/mL
m_sat <- ifelse(stats::runif(n_m) < 0.3, stats::runif(n_m, 40, 150), Inf)   # Some saturate
m_bkg <- m_slope * stats::runif(n_m, 0.001, 0.01)                 # Signal of the zero calibrant
m_cv <- stats::runif(n_m, 0.04, 0.10)                             # Replicate variation
m_med <- exp(stats::runif(n_m, log(0.5), log(15)))                # Median concentration in serum
m_bio_sd <- stats::runif(n_m, 0.25, 0.6)
m_nd <- match(c("Riboflavin", "Serotonin"), mets$name)            # Not detectable in serum
m_med[m_nd] <- 0
m_de <- sample(setdiff(seq_len(n_m), m_nd), 10)                   # Clear group differences
m_de_fold <- stats::runif(10, 2, 4)^sample(c(-1, 1), 10, replace = TRUE)
m_qc_conc <- sapply(qc_groups, function(g) m_med * lnorm(n_m, if (g == "QCall") 0.1 else 0.4))
m_rb <- sapply(batches, function(b) lnorm(n_m, 0.1))               # Batch response
vals_m <- matrix(0, n_m, n_inj)
for (r in seq_len(n_inj)) {
  t <- inj$type[r]
  conc <- switch(t,
    Standard = rep(inj$conc[r], n_m),
    QC = m_qc_conc[, qc_col[r]],
    Sample = {
      cc <- m_med * lnorm(n_m, m_bio_sd)
      if (inj$class[r] == "Sick") cc[m_de] <- cc[m_de] * m_de_fold
      cc
    },
    Blank = rep(0, n_m)
  )
  vals_m[, r] <- if (t == "Blank") m_bkg * lnorm(n_m, 0.3) else
    (m_slope * m_rb[, inj$batch[r]] * conc / (1 + conc / m_sat) + m_bkg) * lev[r] * lnorm(n_m, m_cv)
}
k <- sample(length(vals_m[, sc]), round(0.01 * length(vals_m[, sc])))
vals_m[, sc][k] <- vals_m[, sc][k] * stats::runif(length(k), 5, 15)
vals_m[vals_m < 1000 & matrix(stats::runif(length(vals_m)) < 0.7, n_m)] <- 0

# -----  NON-TARGETED FEATURES (all injections)  -------------------------------------------- #
nt_mu <- exp(stats::rnorm(n_nontarget, log(2e5), 1.8))
nt_bio_sd <- stats::runif(n_nontarget, 0.15, 0.5)
nt_qc_cv <- stats::runif(n_nontarget, 0.03, 0.15)
nt_noisy <- sample(n_nontarget, round(0.08 * n_nontarget))        # Noisy in the QCs
nt_qc_cv[nt_noisy] <- stats::runif(length(nt_noisy), 0.3, 0.7)
nt_contam <- sample(n_nontarget, round(0.06 * n_nontarget))       # Blank contaminants
nt_blank_frac <- stats::runif(n_nontarget, 0.005, 0.03)
nt_blank_frac[nt_contam] <- stats::runif(length(nt_contam), 0.4, 1.2)
n_de <- round(0.097 * n_nontarget)                                 # Group differences: moderate and strong
n_de1 <- round(n_de * 50 / 97)
nt_de <- sample(n_nontarget, n_de)
nt_de_fold <- c(stats::runif(n_de1, 1.5, 3), stats::runif(n_de - n_de1, 2, 4))^sample(c(-1, 1), n_de, replace = TRUE)
nt_qc_level <- sapply(qc_groups, function(g) nt_mu * lnorm(n_nontarget, if (g == "QCall") 0.1 else 0.3))
nt_strong_bt <- sample(n_nontarget, round(0.05 * n_nontarget))
nt_batch <- sapply(batches, function(b) {
  f <- lnorm(n_nontarget, 0.1)
  f[nt_strong_bt] <- lnorm(length(nt_strong_bt), 0.6)
  f
})
nt_drift_sens <- stats::runif(n_nontarget, -1, 1)                  # Feature-specific drift (LOESS corrects it)
vals_nt <- matrix(0, n_nontarget, n_inj)
for (r in seq_len(n_inj)) {
  t <- inj$type[r]
  drift <- exp(-0.3 * nt_drift_sens * inj$pos[r])
  v <- if (t == "Sample") {
    lvl <- nt_mu * lnorm(n_nontarget, nt_bio_sd)
    if (inj$class[r] == "Sick") lvl[nt_de] <- lvl[nt_de] * nt_de_fold
    lvl * lev[r] * drift
  } else if (t == "QC") {
    nt_qc_level[, qc_col[r]] * lnorm(n_nontarget, nt_qc_cv) * lev[r] * drift
  } else {                                                          # Blanks and calibrants: background
    nt_mu * nt_blank_frac * lnorm(n_nontarget, 0.3)
  }
  v <- v * nt_batch[, inj$batch[r]]
  if (t == "Sample") {                                              # Outliers
    k <- stats::runif(n_nontarget) < 0.005
    v[k] <- v[k] * stats::runif(sum(k), 5, 20)
  }
  v[v < 1500 & stats::runif(n_nontarget) < 0.7] <- 0               # Low signals often not detected
  vals_nt[, r] <- v
}

# -----  ASSEMBLE AND WRITE  ---------------------------------------------------------------- #
vals <- rbind(vals_t, vals_m, vals_nt)
rm(vals_nt)
stopifnot(!anyNA(vals), all(vals >= 0))
n_all <- nrow(vals)
ids <- sample(0:max(99999L, 2L * n_all), n_all)
ids[(n_t + n_m + 1):n_all] <- sort(ids[(n_t + n_m + 1):n_all])
feat <- data.frame(
  `Alignment ID` = ids,
  `Average Rt(min)` = sprintf("%.3f", c(rt, mets$rt, stats::runif(n_nontarget, 0.8, 15))),
  `Average Mz` = sprintf("%.5f", c(mz, mets$mz * (1 + stats::rnorm(n_m, 0, 2e-6)), stats::runif(n_nontarget, 100, 900))),
  `Metabolite name` = c(targets$name, mets$name, rep("Unknown", n_nontarget)),
  `Adduct type` = "[M+H]+",
  Comment = c(targets$comment, rep("Quant", n_m), rep("", n_nontarget)),
  `S/N average` = sprintf("%.2f", c(exp(stats::rnorm(n_t, log(50), 1)), exp(stats::rnorm(n_m, log(200), 1)),
                                    exp(stats::rnorm(n_nontarget, log(30), 1)))),
  `Spectrum reference file name` = "QC1_QC_B1_example",
  `MS1 isotopic spectrum` = "",
  `MS/MS spectrum` = "",
  check.names = FALSE
)

# MS-DIAL alignment export: 4 header rows (class, file type, injection order, batch), the column
# names, then one row per feature (names with a comma in quotes, as MS-DIAL writes them); in
# blocks of rows, so that the large dataset is never held as text all at once
blank_feat <- rep("", ncol(feat) - 1L)
feat_txt <- feat
feat_txt$`Metabolite name` <- ifelse(grepl(",", feat$`Metabolite name`), paste0('"', feat$`Metabolite name`, '"'), feat$`Metabolite name`)
feat_txt <- do.call(paste, c(feat_txt, sep = "\t"))
txt <- file.path(out_dir, paste0(out_name, ".txt"))
con <- file(txt, "w")
writeLines(c(
  paste(c(blank_feat, "Class", inj$class), collapse = "\t"),
  paste(c(blank_feat, "File type", inj$type), collapse = "\t"),
  paste(c(blank_feat, "Injection order", inj$io), collapse = "\t"),
  paste(c(blank_feat, "Batch ID", inj$batch), collapse = "\t"),
  paste(c(names(feat), inj$name), collapse = "\t")
), con)
for (rows in split(seq_len(n_all), ceiling(seq_len(n_all) / 2000))) {
  v <- matrix(sprintf("%.0f", vals[rows, , drop = FALSE]), length(rows))
  writeLines(paste(feat_txt[rows], apply(v, 1, paste, collapse = "\t"), sep = "\t"), con)
}
close(con)
zip_file <- file.path(normalizePath(out_dir), paste0(out_name, ".zip"))   # zip() changes the wd
unlink(zip_file)
zip::zip(zip_file, basename(txt), root = normalizePath(out_dir))

# The same data as the two tables of other tools (feature table and injection table)
if (!large) {
  gen <- file.path(out_dir, "generic_format")
  dir.create(gen, showWarnings = FALSE)
  ft <- cbind(feat[, c("Alignment ID", "Metabolite name", "Average Rt(min)", "Average Mz", "Comment")],
              stats::setNames(as.data.frame(matrix(sprintf("%.0f", vals), n_all)), inj$name), stringsAsFactors = FALSE)
  data.table::fwrite(ft, file.path(gen, "QuaNTA_example_features.csv"))
  it <- data.frame(`File name` = inj$name, Class = inj$class, `File type` = inj$type,
                   `Injection order` = inj$io, `Batch ID` = inj$batch,
                   Concentration = ifelse(inj$type == "Standard", format(inj$conc, scientific = FALSE, drop0trailing = TRUE, trim = TRUE), ""),
                   check.names = FALSE)
  utils::write.csv(it, file.path(gen, "QuaNTA_example_injections.csv"), row.names = FALSE, quote = FALSE)
}

cat(sprintf("Features: %d targeted/IS + %d serum metabolites + %d non-targeted = %d\n", n_t, n_m, n_nontarget, n_all))
print(table(type = inj$type, batch = inj$batch))
cat("Targeted features with a group difference:", paste(targets$name[de_targets], collapse = ", "), "\n")
cat("Targeted features with a strong batch", special, "effect:", paste(targets$name[strong_bt_targets], collapse = ", "), "\n")
cat("Serum metabolites with a group difference:", paste(mets$name[m_de], collapse = ", "), "\n")
cat(sprintf("Text: %.1f MB, zip: %.1f MB -> %s\n", file.size(txt) / 1e6, file.size(zip_file) / 1e6, zip_file))
