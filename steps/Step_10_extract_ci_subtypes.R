# ==============================================================================
# Step_10_extract_ci_subtypes：只读提取各组 95% CI、204 例气道事件亚型、CO2 1-df 交互及 0-6 h 早期事件拆解
#
# 【新手复现说明】
#   - 连接数据库 : 无（只读 Step_04 + Step_07 数据）
#   - 参考 SQL   : 无
#   - 前置步骤   : Step_04 + Step_07
#   - 对应图表   : Main Table 2 各组 95% CI / Table S4-S6 / Table A4a, A8b
#   - 预计耗时   : 约 2-4 分钟
#   - 成功标志   : 比特级复算误差 = 0；CO2 1-df 交互 -8.79 pp (P=0.457)；204 例气道事件分层完整
#
# 【两种零门槛运行方式】
#   方式 1（最简单）：双击根目录 RUN_MENU.bat，在菜单里输入本步骤编号即可
#   方式 2（RStudio）：用 RStudio 打开本文件，点击右上角 "Source" 按钮
# ==============================================================================

.find_cfg <- function() {
  cands <- c(
    file.path(Sys.getenv("REPRO_CODE_ROOT", unset = ""), "00_config.R"),
    file.path(getwd(), "00_config.R"),
    file.path(dirname(getwd()), "00_config.R")
  )
  args <- commandArgs(trailingOnly = FALSE)
  farg <- grep("^--file=", args, value = TRUE)
  if (length(farg) > 0L) {
    sp <- normalizePath(sub("^--file=", "", farg[1L]), winslash = "/", mustWork = FALSE)
    cands <- c(file.path(dirname(dirname(sp)), "00_config.R"), cands)
  }
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    ap <- tryCatch(rstudioapi::getActiveDocumentContext()$path, error = function(e) "")
    if (nzchar(ap)) cands <- c(file.path(dirname(dirname(ap)), "00_config.R"), cands)
  }
  hit <- cands[file.exists(cands)]
  if (!length(hit)) stop("未找到 00_config.R！请确认您已进入本代码文件夹，或直接双击 RUN_MENU.bat 运行。")
  hit[1L]
}
source(.find_cfg())
.t_step_start <- proc.time()[3]
step_banner("Step_10_extract_ci_subtypes", "只读提取各组 95% CI、204 例气道事件亚型、CO2 1-df 交互及 0-6 h 早期事件拆解", "比特级复算误差 = 0；CO2 1-df 交互 -8.79 pp (P=0.457)；204 例气道事件分层完整")

# 03b_extract_review_addenda_v26.R
# Strictly READ-ONLY extraction from frozen analysis_v2.6/ objects into manuscript_v2.6/review_addenda_v26.json.
# NEVER modifies anything inside analysis_v2.6/. Zero patient/stay/hadm IDs exported.

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
  library(splines)
})

v26_root <- V26_OUT_ROOT
ms_dir   <- MS_OUT_ROOT

source(file.path(LIB_DIR, "00_common_v26.R"))
s1 <- readRDS(file.path(v26_root, "data", "mimic_stage1_v26.rds"))
s2 <- readRDS(file.path(v26_root, "data", "mimic_stage2_v26.rds"))

d_bi  <- copy(s2$d_bi)
d_niv <- copy(s2$d_niv)
X_bi  <- s1$ps_bipap$X
X_niv <- s1$ps_niv$X
lam_bi  <- s1$ps_bipap$chosen_lam
lam_niv <- s1$ps_niv$chosen_lam

# 1. Re-run EXACT primary (seed=20261220) & secondary (seed=20261221) B=2,000 bootstraps
#    to obtain arm-specific 95% CIs + exact unweighted counts, asserting max|RD diff| == 0!
extract_arm_cis <- function(dt_in, X_in, lam, seed, ref_res) {
  specs <- ref_res$table[, .(col = outcome_col, is_bin = is_bin)]
  K <- nrow(specs)
  A <- as.integer(dt_in$arm == "NIV")
  ft0 <- fit_ridge_logit_v2(X_in, A, lam = lam, support_scale = FALSE)
  w0  <- ifelse(A == 1L, 1.0 - ft0$ps, ft0$ps)

  Y <- matrix(NA_real_, nrow = nrow(dt_in), ncol = K)
  for (k in seq_len(K)) Y[, k] <- as.numeric(dt_in[[specs$col[k]]])

  eval_Y <- function(a, w, ym) {
    r1 <- numeric(K); r0 <- numeric(K)
    for (k in seq_len(K)) {
      ok1 <- (a == 1L) & !is.na(ym[, k]) & (w > 0)
      ok0 <- (a == 0L) & !is.na(ym[, k]) & (w > 0)
      r1[k] <- sum(w[ok1] * ym[ok1, k]) / sum(w[ok1])
      r0[k] <- sum(w[ok0] * ym[ok0, k]) / sum(w[ok0])
    }
    list(r1 = r1, r0 = r0, rd = r1 - r0)
  }
  pt <- eval_Y(A, w0, Y)

  B <- 2000L
  set.seed(seed)
  cl_list <- split(seq_len(nrow(dt_in)), dt_in$subject_id)
  n_cl <- length(cl_list)
  b_r1 <- matrix(NA_real_, B, K)
  b_r0 <- matrix(NA_real_, B, K)
  b_rd <- matrix(NA_real_, B, K)
  for (b in seq_len(B)) {
    idx <- unlist(cl_list[sample.int(n_cl, n_cl, replace = TRUE)], use.names = FALSE)
    ab <- A[idx]
    if (sum(ab == 1L) < 5L || sum(ab == 0L) < 5L) next
    fb <- try(fit_ridge_logit_v2(X_in[idx, , drop = FALSE], ab, lam = lam, support_scale = FALSE), silent = TRUE)
    if (inherits(fb, "try-error")) next
    wb <- ifelse(ab == 1L, 1.0 - fb$ps, fb$ps)
    if (sum(wb[ab == 1L] > 0) < 3L || sum(wb[ab == 0L] > 0) < 3L) next
    eb <- eval_Y(ab, wb, Y[idx, , drop = FALSE])
    b_r1[b, ] <- eb$r1; b_r0[b, ] <- eb$r0; b_rd[b, ] <- eb$rd
  }

  max_err <- max(abs(b_rd - ref_res$boot_rd), na.rm = TRUE)
  stopifnot(max_err < 1e-12)
  cat(sprintf("  Bit-exact bootstrap check (seed=%d): max |RD diff| = %.3e\n", seed, max_err))

  rows <- lapply(seq_len(K), function(k) {
    mult <- if (specs$is_bin[k]) 100.0 else 1.0
    c1 <- quantile(b_r1[, k], c(0.025, 0.975), na.rm = TRUE, names = FALSE) * mult
    c0 <- quantile(b_r0[, k], c(0.025, 0.975), na.rm = TRUE, names = FALSE) * mult
    y1 <- Y[A == 1L, k]; y0 <- Y[A == 0L, k]
    n1_ev <- if (specs$is_bin[k]) as.integer(sum(y1 == 1, na.rm = TRUE)) else NA_integer_
    n0_ev <- if (specs$is_bin[k]) as.integer(sum(y0 == 1, na.rm = TRUE)) else NA_integer_
    data.table(
      outcome_col = specs$col[k],
      is_bin = specs$is_bin[k],
      n1_ev = n1_ev, n1_den = sum(!is.na(y1)),
      n0_ev = n0_ev, n0_den = sum(!is.na(y0)),
      ow_arm1 = round(pt$r1[k] * mult, 2),
      ow_arm1_lo = round(c1[1], 2), ow_arm1_hi = round(c1[2], 2),
      ow_arm0 = round(pt$r0[k] * mult, 2),
      ow_arm0_lo = round(c0[1], 2), ow_arm0_hi = round(c0[2], 2)
    )
  })
  list(table = rbindlist(rows), max_rd_err = max_err)
}

cat("[1/5] Extracting exact arm-specific 95% CIs (B=2,000)...\n")
arm_bi  <- extract_arm_cis(d_bi,  X_bi,  lam_bi,  20261220L, s2$res_bi_2000)
arm_niv <- extract_arm_cis(d_niv, X_niv, lam_niv, 20261221L, s2$res_niv_2000)

# 2. Secondary Total NIV paired coding shifts (unrounded point estimates directly from w_niv, AUD-04!)
cat("[2/7] Extracting Total NIV (n=862) unrounded paired coding shifts (AUD-04)...\n")
t_niv <- s2$res_niv_2000$table
w_niv <- s2$res_niv_2000$w
A_niv <- as.integer(d_niv$arm == "NIV")
mk_niv_pair <- function(nv_col, ac_col) {
  i_nv <- which(t_niv$outcome_col == nv_col)
  i_ac <- which(t_niv$outcome_col == ac_col)
  d_b  <- (s2$res_niv_2000$boot_rd[, i_nv] - s2$res_niv_2000$boot_rd[, i_ac]) * 100
  d_b  <- d_b[is.finite(d_b)]
  yv   <- as.numeric(d_niv[[nv_col]]) - as.numeric(d_niv[[ac_col]])
  d_pt <- 100 * (weighted.mean(yv[A_niv == 1L], w_niv[A_niv == 1L]) - weighted.mean(yv[A_niv == 0L], w_niv[A_niv == 0L]))
  ci   <- quantile(d_b, c(0.025, 0.975), names = FALSE)
  list(diff_pp = round(d_pt, 2), diff_exact = round(d_pt, 6), ci_lo = round(ci[1], 2), ci_hi = round(ci[2], 2),
       p_wald = round(2 * pnorm(-abs(d_pt / sd(d_b))), 4))
}
niv_pair_comp <- mk_niv_pair("fail_72h_naive", "fail_72h_prim")
niv_pair_air  <- mk_niv_pair("reint_72h_naive", "reint_prim_72h")
cat(sprintf("  Total NIV paired composite: %+.2f (%.6f; %+.2f to %+.2f) | airway-only: %+.2f (%.6f; %+.2f to %+.2f)\n",
            niv_pair_comp$diff_pp, niv_pair_comp$diff_exact, niv_pair_comp$ci_lo, niv_pair_comp$ci_hi,
            niv_pair_air$diff_pp, niv_pair_air$diff_exact, niv_pair_air$ci_lo, niv_pair_air$ci_hi))

# 3. C1 exact unweighted 72-h composite / airway / death / 0-6 h / mutually exclusive airway breakdown
cat("[3/5] Extracting C1 exact 72-h composite, death, 0-6 h, and mutually exclusive airway breakdown...\n")
bi <- d_bi[arm_detail == "BiPAP"]
hf <- d_bi[arm_detail == "HFNC"]

c1_counts <- list(
  fail72_bi = sum(bi$fail_72h_prim == 1L), fail72_hf = sum(hf$fail_72h_prim == 1L),
  fail72_tot = sum(d_bi$fail_72h_prim == 1L),
  air72_bi = sum(bi$reint_prim_72h == 1L), air72_hf = sum(hf$reint_prim_72h == 1L),
  air72_tot = sum(d_bi$reint_prim_72h == 1L),
  air72_share_of_comp_pct = round(100 * sum(d_bi$reint_prim_72h == 1L) / sum(d_bi$fail_72h_prim == 1L), 1),
  death_wo_air72_bi = sum(bi$death_wo_reint_72h == 1L), death_wo_air72_hf = sum(hf$death_wo_reint_72h == 1L),
  death_wo_air72_tot = sum(d_bi$death_wo_reint_72h == 1L),
  death72_all_bi = sum(bi$death_72h == 1L), death72_all_hf = sum(hf$death_72h == 1L),
  death72_all_tot = sum(d_bi$death_72h == 1L),
  both_air_and_death72_bi = sum(bi$reint_prim_72h == 1L & bi$death_72h == 1L),
  both_air_and_death72_hf = sum(hf$reint_prim_72h == 1L & hf$death_72h == 1L),
  both_air_and_death72_tot = sum(d_bi$reint_prim_72h == 1L & d_bi$death_72h == 1L),
  early6h_comp_bi = sum(bi$hrs_fail_prim > 0 & bi$hrs_fail_prim <= 6.0),
  early6h_comp_hf = sum(hf$hrs_fail_prim > 0 & hf$hrs_fail_prim <= 6.0),
  early6h_comp_tot = sum(d_bi$hrs_fail_prim > 0 & d_bi$hrs_fail_prim <= 6.0),
  early6h_air_bi = sum(bi$hrs_reint_prim > 0 & bi$hrs_reint_prim <= 6.0),
  early6h_air_hf = sum(hf$hrs_reint_prim > 0 & hf$hrs_reint_prim <= 6.0),
  early6h_air_tot = sum(d_bi$hrs_reint_prim > 0 & d_bi$hrs_reint_prim <= 6.0)
)
print(unlist(c1_counts))

# Mutually exclusive classification of the 204 unweighted 72-h corroborated airway events
# Check available columns on d_bi[reint_prim_72h == 1L]:
#   - trach_72h (any new tracheostomy record within 72 h)
#   - hrs_step9_proc_only <= 72 (any of 4 hard invasive airway procedure codes: 224385 intub, 225792 IMV, 225448/226237 trach)
#   - reint_p1_72h == 1 vs P2-only (reint_prim_72h == 1 & reint_p1_72h == 0)
ev204 <- d_bi[reint_prim_72h == 1L]
ev204[, has_proc4_72h := as.integer(is.finite(hrs_step9_proc_only) & hrs_step9_proc_only > 0 & hrs_step9_proc_only <= 72.0)]
ev204[, airway_cat := fifelse(
  reint_p1_72h == 0L, "4_P2_Concurrent_ETT_Vent_Only",
  fifelse(trach_72h == 1L & has_proc4_72h == 1L, "2_Trach_Within72h_WithProc4",
  fifelse(trach_72h == 1L & has_proc4_72h == 0L, "3_Trach_Within72h_NoProc4",
  fifelse(has_proc4_72h == 1L, "1_NonTrach_With_HardProc4", "5_NonTrach_CorrobVent_NoProc4")))
)]
cat("  Airway 204 breakdown (d_bi cols):\n")
print(ev204[, .N, by = .(arm_detail, airway_cat)][order(airway_cat, arm_detail)])

# Also check if we can compute exact mutually exclusive airway categories + OW risk per category!
# Priority (documented explicitly):
#   1. New tracheostomy recorded within 72 h (trach_72h == 1; whether isolated or with intubation/IMV codes)
#   2. Non-tracheostomy airway event with explicit invasive airway procedure code within 72 h (224385 or 225792; has_proc4_72h == 1 & trach_72h == 0)
#   3. Non-tracheostomy corroborated InvasiveVent segment without a 72-h hard procedure code (reint_p1_72h == 1 & trach_72h == 0 & has_proc4_72h == 0)
#   4. P2-only concurrent ETT + ventilator settings without P1 or tracheostomy (reint_prim_72h == 1 & reint_p1_72h == 0)
d_bi[, has_proc4_72h := as.integer(is.finite(hrs_step9_proc_only) & hrs_step9_proc_only > 0 & hrs_step9_proc_only <= 72.0)]
d_bi[, air_subcat := fifelse(
  reint_prim_72h == 0L, "0_None",
  fifelse(trach_72h == 1L, "1_NewTrach_Any72h",
  fifelse(reint_p1_72h == 1L & has_proc4_72h == 1L, "2_NonTrach_With_InvProc",
  fifelse(reint_p1_72h == 1L & has_proc4_72h == 0L, "3_NonTrach_CorrobVent_Only",
          "4_P2_Concurrent_ETT_Vent_Only")))
)]
w_bi <- s2$res_bi_2000$w
A_bi <- as.integer(d_bi$arm == "NIV")
air_cats <- c("2_NonTrach_With_InvProc", "3_NonTrach_CorrobVent_Only", "1_NewTrach_Any72h", "4_P2_Concurrent_ETT_Vent_Only")
air_breakdown_dt <- rbindlist(lapply(air_cats, function(cc) {
  y <- as.integer(d_bi$air_subcat == cc)
  data.table(
    category = cc,
    bipap_n = sum(y[A_bi == 1L]),
    hfnc_n  = sum(y[A_bi == 0L]),
    total_n = sum(y),
    bipap_ow_pct = round(100 * weighted.mean(y[A_bi == 1L], w_bi[A_bi == 1L]), 2),
    hfnc_ow_pct  = round(100 * weighted.mean(y[A_bi == 0L], w_bi[A_bi == 0L]), 2)
  )
}))
stopifnot(sum(air_breakdown_dt$bipap_n) == 111L, sum(air_breakdown_dt$hfnc_n) == 93L)
print(air_breakdown_dt)

# 4. C2 mutually exclusive entry pathways + timing checks
cat("[4/5] Extracting C2 mutually exclusive entry pathways & A6 arterial/venous check...\n")
d_bi[, entry_cat := fifelse(
  n_paths >= 2L, "5_MultiPath_ge2",
  fifelse(p1_rr == 1L, "1_RR_Only",
  fifelse(p2_sp == 1L, "2_SpO2_Only",
  fifelse(p3_o2 == 1L, "3_O2_SF_Only", "4_HypercapAcid_Only")))
)]
ent_cats <- c("1_RR_Only", "2_SpO2_Only", "3_O2_SF_Only", "4_HypercapAcid_Only", "5_MultiPath_ge2")
entry_dt <- rbindlist(lapply(ent_cats, function(cc) {
  y <- as.integer(d_bi$entry_cat == cc)
  data.table(
    category = cc,
    bipap_n = sum(y[A_bi == 1L]), bipap_pct = round(100 * mean(y[A_bi == 1L]), 1),
    hfnc_n  = sum(y[A_bi == 0L]), hfnc_pct  = round(100 * mean(y[A_bi == 0L]), 1),
    total_n = sum(y), total_pct = round(100 * mean(y), 1)
  )
}))
stopifnot(sum(entry_dt$bipap_n) == 358L, sum(entry_dt$hfnc_n) == 313L)
print(entry_dt)

# Check A6: arterial vs venous simultaneous presence & difference vs logical OR
both_av <- d_bi[!is.na(pco2_art) & !is.na(pco2_vbg)]
or_hypercap <- as.integer((!is.na(d_bi$pco2_art) & d_bi$pco2_art >= 45) | (!is.na(d_bi$pco2_vbg) & d_bi$pco2_vbg >= 50))
a6_check <- list(
  both_art_and_ven_n = nrow(both_av),
  diff_vs_or_n = sum(or_hypercap != d_bi$hypercap_any),
  diff_vs_or_bipap_n = sum(or_hypercap != d_bi$hypercap_any & d_bi$arm_detail == "BiPAP"),
  diff_vs_or_hfnc_n  = sum(or_hypercap != d_bi$hypercap_any & d_bi$arm_detail == "HFNC")
)
cat("  A6 arterial-first vs OR check:", paste(names(a6_check), a6_check, sep="=", collapse=", "), "\n")

# 5. C3 exact 1-df measured-only CO2 interaction (Hypercapnia vs Non-hypercapnic BG, seed=201L)
cat("[5/5] Extracting exact 1-df measured-only CO2 interaction (seed=201L)...\n")
grp_levels <- c("1_Hypercap", "2_NonHypercap", "3_Unmeasured")
X_sb <- build_mimic_X_v26(d_bi, mode = "full", subgrp_interact = "co2_3cat")
ft_sb <- fit_ridge_logit_v2(X_sb, A_bi, lam = 0.015)
w_sb  <- ifelse(A_bi == 1L, 1.0 - ft_sb$ps, ft_sb$ps)
g <- d_bi$co2_3cat; yf <- d_bi$fail_72h_prim
eval_co2 <- function(a, w, gv, y) {
  rd <- numeric(3L)
  for (j in 1:3) {
    m1 <- (gv == grp_levels[j] & a == 1L); m0 <- (gv == grp_levels[j] & a == 0L)
    if (sum(m1) < 2L || sum(m0) < 2L) { rd[j] <- NA_real_; next }
    rd[j] <- 100 * (weighted.mean(y[m1], w[m1]) - weighted.mean(y[m0], w[m0]))
  }
  rd
}
pt_co2 <- eval_co2(A_bi, w_sb, g, yf)
set.seed(201L)
cl <- split(seq_len(nrow(d_bi)), d_bi$subject_id); n_cl <- length(cl)
b_co2 <- matrix(NA_real_, 2000L, 3L)
for (b in 1:2000L) {
  idx <- unlist(cl[sample.int(n_cl, n_cl, replace = TRUE)], use.names = FALSE)
  ab <- A_bi[idx]; if (sum(ab == 1L) < 5L || sum(ab == 0L) < 5L) next
  fb <- try(fit_ridge_logit_v2(X_sb[idx, , drop = FALSE], ab, lam = 0.015), silent = TRUE)
  if (inherits(fb, "try-error")) next
  wb <- ifelse(ab == 1L, 1.0 - fb$ps, fb$ps)
  b_co2[b, ] <- eval_co2(ab, wb, g[idx], yf[idx])
}
diff_hyp_vs_nonhyp_pt <- pt_co2[1] - pt_co2[2]
diff_hyp_vs_nonhyp_b  <- b_co2[, 1] - b_co2[, 2]
diff_hyp_vs_nonhyp_b  <- diff_hyp_vs_nonhyp_b[is.finite(diff_hyp_vs_nonhyp_b)]
ci_co2_1df <- quantile(diff_hyp_vs_nonhyp_b, c(0.025, 0.975), names = FALSE)
p_co2_1df  <- 2 * pnorm(-abs(diff_hyp_vs_nonhyp_pt / sd(diff_hyp_vs_nonhyp_b)))
stopifnot(abs(round(p_co2_1df, 4) - 0.4569) < 1e-4)
co2_1df <- list(
  hypercap_rd = round(pt_co2[1], 2),
  nonhypercap_rd = round(pt_co2[2], 2),
  diff_hyp_minus_nonhyp_pp = round(diff_hyp_vs_nonhyp_pt, 2),
  ci_lo = round(ci_co2_1df[1], 2),
  ci_hi = round(ci_co2_1df[2], 2),
  p_wald_1df = round(p_co2_1df, 4)
)
cat(sprintf("  Measured-only CO2 1-df (Hypercap - NonHypercap): %+.2f (%+.2f to %+.2f) pp, P=%.4f\n",
            co2_1df$diff_hyp_minus_nonhyp_pp, co2_1df$ci_lo, co2_1df$ci_hi, co2_1df$p_wald_1df))

# Also verify S5a near2h_abn & C-to-T > 60 min & S2 O2 missing counts
c2_extras <- list(
  s2_o2_missing_tot = sum(d_bi$has_ref == 0L),
  s2_o2_missing_bi  = sum(bi$has_ref == 0L),
  s2_o2_missing_hf  = sum(hf$has_ref == 0L),
  near2h_abn_bi_n   = sum(bi$near2h_abn == 1L), near2h_abn_bi_pct = round(100 * mean(bi$near2h_abn == 1L), 1),
  near2h_abn_hf_n   = sum(hf$near2h_abn == 1L), near2h_abn_hf_pct = round(100 * mean(hf$near2h_abn == 1L), 1),
  early2h_p4_only_bi = sum(bi$solely_p4_early_bg == 1L),
  early2h_p4_only_hf = sum(hf$solely_p4_early_bg == 1L),
  early2h_p4_only_tot = sum(d_bi$solely_p4_early_bg == 1L)
)

# 6. AUD-02 & AUD-03 & R2-M3: Near-2h 168 breakdown, 5-cohort 0-6h exploratory check,
#    n=503 28-d arm CIs, Urgent surgical 0-6h breakdown, Table 2B trach vs non-trach, & submode breakdown!
cat("[6/7] Extracting near-2h 168 breakdown, urgent surgical 0-6h, Table 2B arithmetic, and submode breakdown...\n")
non2h <- d_bi[near2h_abn == 0L]
near2h_168 <- list(
  total_non_near2h = nrow(non2h),
  both_meas_below_n = sum(!is.na(non2h$rr_2h_last) & !is.na(non2h$sp_2h_last)),
  one_meas_below_n  = sum(xor(!is.na(non2h$rr_2h_last), !is.na(non2h$sp_2h_last))),
  neither_meas_n    = sum(is.na(non2h$rr_2h_last) & is.na(non2h$sp_2h_last))
)
stopifnot(near2h_168$total_non_near2h == 168L,
          near2h_168$both_meas_below_n + near2h_168$one_meas_below_n + near2h_168$neither_meas_n == 168L)
cat("  Non-near-2h 168 breakdown:", paste(names(near2h_168), near2h_168, sep="=", collapse=", "), "\n")

# Table 2B exact unrounded trach vs non-trach arithmetic (AUD-03 / R2-M1)
y_tr  <- as.integer(d_bi$air_subcat == "1_NewTrach_Any72h")
y_ntr <- as.integer(d_bi$reint_prim_72h == 1L & d_bi$air_subcat != "1_NewTrach_Any72h")
tr_b  <- 100 * weighted.mean(y_tr[A_bi == 1L],  w_bi[A_bi == 1L])
tr_h  <- 100 * weighted.mean(y_tr[A_bi == 0L],  w_bi[A_bi == 0L])
ntr_b <- 100 * weighted.mean(y_ntr[A_bi == 1L], w_bi[A_bi == 1L])
ntr_h <- 100 * weighted.mean(y_ntr[A_bi == 0L], w_bi[A_bi == 0L])
air_trach_arith <- list(
  trach_bi_pct = round(tr_b, 2), trach_hf_pct = round(tr_h, 2), trach_rd_pp = round(tr_b - tr_h, 2),
  nontrach_bi_pct = round(ntr_b, 2), nontrach_hf_pct = round(ntr_h, 2), nontrach_rd_pp = round(ntr_b - ntr_h, 2)
)
cat(sprintf("  Table 2B arith: Trach %.2f vs %.2f (RD %+.2f) | Non-trach %.2f vs %.2f (RD %+.2f)\n",
            air_trach_arith$trach_bi_pct, air_trach_arith$trach_hf_pct, air_trach_arith$trach_rd_pp,
            air_trach_arith$nontrach_bi_pct, air_trach_arith$nontrach_hf_pct, air_trach_arith$nontrach_rd_pp))

# Urgent surgical proxy 0-6 h exact breakdown under adm_cat subgroup-balanced weights (AUD-03 / R1-M3)
X_adm <- build_mimic_X_v26(d_bi, mode = "full", subgrp_interact = "adm_cat")
ft_adm <- fit_ridge_logit_v2(X_adm, A_bi, lam = 0.015)
w_adm  <- ifelse(A_bi == 1L, 1.0 - ft_adm$ps, ft_adm$ps)
u_idx  <- (d_bi$adm_cat == "3_Surgical_Urgent")
u1     <- u_idx & (A_bi == 1L); u0 <- u_idx & (A_bi == 0L)
f6_u   <- as.integer(d_bi$hrs_fail_prim > 0 & d_bi$hrs_fail_prim <= 6.0)
r6_u   <- as.integer(d_bi$hrs_reint_prim > 0 & d_bi$hrs_reint_prim <= 6.0)
d6_wo  <- as.integer(f6_u == 1L & r6_u == 0L)
u_f6_b <- 100 * weighted.mean(f6_u[u1], w_adm[u1]); u_f6_h <- 100 * weighted.mean(f6_u[u0], w_adm[u0])
u_r6_b <- 100 * weighted.mean(r6_u[u1], w_adm[u1]); u_r6_h <- 100 * weighted.mean(r6_u[u0], w_adm[u0])
urgent_surg_6h <- list(
  n1 = sum(u1), n0 = sum(u0),
  comp6_bi_n = sum(f6_u[u1]), comp6_hf_n = sum(f6_u[u0]),
  air6_bi_n  = sum(r6_u[u1]), air6_hf_n  = sum(r6_u[u0]),
  dwo6_bi_n  = sum(d6_wo[u1]), dwo6_hf_n = sum(d6_wo[u0]),
  comp6_bi_ow = round(u_f6_b, 2), comp6_hf_ow = round(u_f6_h, 2), comp6_rd_pp = round(u_f6_b - u_f6_h, 2),
  air6_bi_ow  = round(u_r6_b, 2), air6_hf_ow  = round(u_r6_h, 2), air6_rd_pp  = round(u_r6_b - u_r6_h, 2)
)
cat(sprintf("  Urgent surg 0-6h: comp %d/%d vs %d/%d (OW %.2f vs %.2f, RD %+.2f) | air %d vs %d (OW %.2f vs %.2f) | d_wo %d vs %d\n",
            urgent_surg_6h$comp6_bi_n, urgent_surg_6h$n1, urgent_surg_6h$comp6_hf_n, urgent_surg_6h$n0,
            urgent_surg_6h$comp6_bi_ow, urgent_surg_6h$comp6_hf_ow, urgent_surg_6h$comp6_rd_pp,
            urgent_surg_6h$air6_bi_n, urgent_surg_6h$air6_hf_n, urgent_surg_6h$air6_bi_ow, urgent_surg_6h$air6_hf_ow,
            urgent_surg_6h$dwo6_bi_n, urgent_surg_6h$dwo6_hf_n))

# Confirmation submode + fixed-weight discordance contribution (R2-M3)
# Strict T=0 confirmation submode & fixed-weight shift decomposition
d_bi[, comp_changed := as.integer(fail_72h_naive == 1L & fail_72h_prim == 0L)]
d_bi[, air_changed  := as.integer(reint_72h_naive == 1L & reint_prim_72h == 0L)]
d_bi[, fail_6h      := as.integer(hrs_fail_prim > 0 & hrs_fail_prim <= 6.0)]
w_bi_sum1 <- sum(w_bi[A_bi == 1L]); w_bi_sum0 <- sum(w_bi[A_bi == 0L])
submode_t0_dt <- rbindlist(lapply(c("BiPAP_Label", "BiPAP_PairedParam", "HFNC_Label"), function(sm) {
  m <- (d_bi$submode == sm)
  is1 <- all(A_bi[m] == 1L)
  w_den <- if (is1) w_bi_sum1 else w_bi_sum0
  sgn   <- if (is1) 1.0 else -1.0
  data.table(
    submode = sm,
    n = sum(m),
    arm_ow_share_pct = round(100 * sum(w_bi[m]) / w_den, 1),
    acimv_72h_n = sum(d_bi$fail_72h_prim[m]),
    acimv_72h_pct = round(100 * mean(d_bi$fail_72h_prim[m]), 1),
    acimv_72h_ow_pct = round(100 * weighted.mean(d_bi$fail_72h_prim[m], w_bi[m]), 1),
    air_disagree_n = sum(d_bi$air_changed[m]),
    comp_change_n = sum(d_bi$comp_changed[m]),
    signed_shift_pp = round(sgn * 100 * sum(w_bi[m] * d_bi$comp_changed[m]) / w_den, 3)
  )
}))
print(submode_t0_dt)

# Additional 83 BiPAP stays vs 275 shared BiPAP stays normalized 6-h risk (AUD-02 / R1-M2)
m83 <- (A_bi == 1L & d_bi$in_v21_primary == FALSE)
m275 <- (A_bi == 1L & d_bi$in_v21_primary == TRUE)
add83_6h <- list(
  n83 = sum(m83), fail6_83_n = sum(d_bi$fail_6h[m83]),
  ow_fail6_83_pct = round(100 * weighted.mean(d_bi$fail_6h[m83], w_bi[m83]), 2),
  n275 = sum(m275), fail6_275_n = sum(d_bi$fail_6h[m275]),
  ow_fail6_275_pct = round(100 * weighted.mean(d_bi$fail_6h[m275], w_bi[m275]), 2)
)
cat(sprintf("  BiPAP 6-h split: add-83 %d/%d (norm OW %.2f%%) vs shared-275 %d/%d (norm OW %.2f%%)\n",
            add83_6h$fail6_83_n, add83_6h$n83, add83_6h$ow_fail6_83_pct,
            add83_6h$fail6_275_n, add83_6h$n275, add83_6h$ow_fail6_275_pct))

# 7. Post-review exploratory 0-6 h 5-cohort table + n=503 28-d arm-specific CIs (AUD-02 / R1-M1 / R1-M2 / R2-M2)
cat("[7/7] Running post-review exploratory 0-6 h check across 4 sensitivity subsets (B=2,000 each)...\n")
run_6h_subset <- function(lbl, dt_sub, lam, mode, seed, expect_f72_rd) {
  X_s <- build_mimic_X_v26(dt_sub, mode = mode)
  A_s <- as.integer(dt_sub$arm == "NIV")
  ft0 <- fit_ridge_logit_v2(X_s, A_s, lam = lam, support_scale = FALSE)
  w0  <- ifelse(A_s == 1L, 1.0 - ft0$ps, ft0$ps)
  # Check design max |SMD|
  des_smds <- apply(X_s[, -1, drop = FALSE], 2, calc_smd_unw, a = A_s, w = w0)
  max_smd  <- max(abs(des_smds), na.rm = TRUE)
  y6  <- as.numeric(dt_sub$hrs_fail_prim > 0 & dt_sub$hrs_fail_prim <= 6.0)
  y72 <- as.numeric(dt_sub$fail_72h_prim)
  y28 <- as.numeric(dt_sub$death_28d)
  r6_1  <- 100 * weighted.mean(y6[A_s == 1L],  w0[A_s == 1L])
  r6_0  <- 100 * weighted.mean(y6[A_s == 0L],  w0[A_s == 0L])
  r72_1 <- 100 * weighted.mean(y72[A_s == 1L], w0[A_s == 1L])
  r72_0 <- 100 * weighted.mean(y72[A_s == 0L], w0[A_s == 0L])
  r28_1 <- 100 * weighted.mean(y28[A_s == 1L], w0[A_s == 1L])
  r28_0 <- 100 * weighted.mean(y28[A_s == 0L], w0[A_s == 0L])
  stopifnot(abs(round(r72_1 - r72_0, 2) - expect_f72_rd) <= 0.01)

  set.seed(seed)
  cl_s <- split(seq_len(nrow(dt_sub)), dt_sub$subject_id); n_cl <- length(cl_s)
  b_rd6 <- b_r28_1 <- b_r28_0 <- b_rd28 <- numeric(2000L)
  b_rd6[] <- NA_real_; b_r28_1[] <- NA_real_; b_r28_0[] <- NA_real_; b_rd28[] <- NA_real_
  for (b in 1:2000L) {
    idx <- unlist(cl_s[sample.int(n_cl, n_cl, replace = TRUE)], use.names = FALSE)
    ab <- A_s[idx]; if (sum(ab == 1L) < 5L || sum(ab == 0L) < 5L) next
    fb <- try(fit_ridge_logit_v2(X_s[idx, , drop = FALSE], ab, lam = lam, support_scale = FALSE), silent = TRUE)
    if (inherits(fb, "try-error")) next
    wb <- ifelse(ab == 1L, 1.0 - fb$ps, fb$ps)
    b_rd6[b]   <- 100 * (weighted.mean(y6[idx][ab == 1L],  wb[ab == 1L]) - weighted.mean(y6[idx][ab == 0L],  wb[ab == 0L]))
    b_r28_1[b] <- 100 * weighted.mean(y28[idx][ab == 1L], wb[ab == 1L])
    b_r28_0[b] <- 100 * weighted.mean(y28[idx][ab == 0L], wb[ab == 0L])
    b_rd28[b]  <- b_r28_1[b] - b_r28_0[b]
  }
  ci6   <- quantile(b_rd6,   c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  ci28_1 <- quantile(b_r28_1, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  ci28_0 <- quantile(b_r28_0, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  ci28_d <- quantile(b_rd28,  c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  cat(sprintf("  6-h [%s]: n=%d (%d/%d) | 6h %d vs %d | OW %.2f%% vs %.2f%% | RD %+.2f (%+.2f to %+.2f) | max|SMD|=%.4f\n",
              lbl, nrow(dt_sub), sum(A_s==1), sum(A_s==0), sum(y6[A_s==1]), sum(y6[A_s==0]),
              r6_1, r6_0, r6_1 - r6_0, ci6[1], ci6[2], max_smd))
  data.table(
    subset = lbl, n = nrow(dt_sub), n1 = sum(A_s==1L), n0 = sum(A_s==0L),
    p_cols = ncol(X_s) - 1L, max_design_smd = round(max_smd, 4),
    ev6_bi = as.integer(sum(y6[A_s==1L])), ev6_hf = as.integer(sum(y6[A_s==0L])),
    ow6_bi = round(r6_1, 2), ow6_hf = round(r6_0, 2),
    rd6_pp = round(r6_1 - r6_0, 2), rd6_lo = round(ci6[1], 2), rd6_hi = round(ci6[2], 2),
    ow28_bi = round(r28_1, 2), ow28_bi_lo = round(ci28_1[1], 2), ow28_bi_hi = round(ci28_1[2], 2),
    ow28_hf = round(r28_0, 2), ow28_hf_lo = round(ci28_0[1], 2), ow28_hf_hi = round(ci28_0[2], 2),
    rd28_pp = round(r28_1 - r28_0, 2), rd28_lo = round(ci28_d[1], 2), rd28_hi = round(ci28_d[2], 2)
  )
}

c6_prim <- s2$res_bi_2000$curves[hour == 6]
s6_prim <- s2$res_bi_2000$sim_band[hour == 6]
row_6h_prim <- data.table(
  subset = "Primary_671", n = nrow(d_bi), n1 = sum(A_bi==1L), n0 = sum(A_bi==0L),
  p_cols = ncol(X_bi) - 1L, max_design_smd = 0.0304,
  ev6_bi = as.integer(sum(d_bi$fail_6h[A_bi==1L])), ev6_hf = as.integer(sum(d_bi$fail_6h[A_bi==0L])),
  ow6_bi = c6_prim$bipap_fail_pct, ow6_hf = c6_prim$hfnc_fail_pct,
  rd6_pp = s6_prim$rd_pp, rd6_lo = s6_prim$pt_lo, rd6_hi = s6_prim$pt_hi,
  ow28_bi = arm_bi$table[outcome_col=="death_28d", ow_arm1],
  ow28_bi_lo = arm_bi$table[outcome_col=="death_28d", ow_arm1_lo],
  ow28_bi_hi = arm_bi$table[outcome_col=="death_28d", ow_arm1_hi],
  ow28_hf = arm_bi$table[outcome_col=="death_28d", ow_arm0],
  ow28_hf_lo = arm_bi$table[outcome_col=="death_28d", ow_arm0_lo],
  ow28_hf_hi = arm_bi$table[outcome_col=="death_28d", ow_arm0_hi],
  rd28_pp = s2$res_bi_2000$table[outcome_col=="death_28d", rd_or_md],
  rd28_lo = s2$res_bi_2000$table[outcome_col=="death_28d", ci_lo],
  rd28_hi = s2$res_bi_2000$table[outcome_col=="death_28d", ci_hi]
)

early6h_subsets_dt <- rbindlist(list(
  row_6h_prim,
  run_6h_subset("S4a_CeqT_593",              d_bi[has_early_cue == FALSE],                        0.005, "full",         109L,      2.72),
  run_6h_subset("S10b3_EarlierRule_588",     d_bi[in_v21_primary == TRUE],                        0.005, "full",         20261234L, -0.40),
  run_6h_subset("S13b_CeqT_PairedChg_541",   d_bi[has_early_cue == FALSE & paired_change_ok==TRUE], 0.005, "full",       20261235L, 2.84),
  run_6h_subset("S5a_Near2h_Abnormal_503",   d_bi[near2h_abn == 1L],                              0.005, "parsimonious", 115L,      1.86)
))

out_obj <- list(
  arm_cis_primary = arm_bi$table,
  arm_cis_secondary = arm_niv$table,
  max_rd_err_primary = arm_bi$max_rd_err,
  max_rd_err_secondary = arm_niv$max_rd_err,
  niv_paired_composite = niv_pair_comp,
  niv_paired_airway = niv_pair_air,
  c1_counts = c1_counts,
  airway_204_breakdown = air_breakdown_dt,
  airway_trach_arith = air_trach_arith,
  entry_pathways_671 = entry_dt,
  c2_extras = c2_extras,
  near2h_168 = near2h_168,
  urgent_surg_6h = urgent_surg_6h,
  submode_t0 = submode_t0_dt,
  add83_6h = add83_6h,
  early6h_subsets = early6h_subsets_dt,
  a6_check = a6_check,
  co2_measured_1df = co2_1df
)

out_path <- file.path(ms_dir, "review_addenda_v26.json")
write_json(out_obj, out_path, auto_unbox = TRUE, pretty = TRUE)
cat("Saved verified read-only review addenda ->", out_path, "\n")

step_done("Step_10_extract_ci_subtypes", .t_step_start, "outputs/manuscript_addenda/review_addenda_v26.json")
