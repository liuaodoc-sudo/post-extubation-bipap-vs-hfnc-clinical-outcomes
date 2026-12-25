# ==============================================================================
# Step_08_eicu_boot_loho：运行 eICU 26 家医院整群自助法（B=2,000）与 9 家双臂医院留一法（LOHO）验证
#
# 【新手复现说明】
#   - 连接数据库 : 无（读 Step_02 + Step_06 数据）
#   - 参考 SQL   : 无
#   - 前置步骤   : Step_02 + Step_06
#   - 对应图表   : Figure S2 底部 eICU 面板 / Table S10 / Table A10a-b
#   - 预计耗时   : 约 1-2 分钟
#   - 成功标志   : eICU 26 家医院 72h 复合终点 RD +0.64 pp (-11.15 至 +12.43)；9 家双臂医院 RD -5.36 pp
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
step_banner("Step_08_eicu_boot_loho", "运行 eICU 26 家医院整群自助法（B=2,000）与 9 家双臂医院留一法（LOHO）验证", "eICU 26 家医院 72h 复合终点 RD +0.64 pp (-11.15 至 +12.43)；9 家双臂医院 RD -5.36 pp")

# ==============================================================================
# 06_unblind_eicu_outcomes_v26.R
# Formal v2.6 Stage 2 — eICU-CRD v2.0 Multi-Center Practice-Heterogeneity Audit
#
# UPGRADES IN v2.6 (Addressing C6, AUD-09, AUD-10):
#   1. Corrects contributing hospital count labels (Total NIV = 26 contrib hosp;
#      Strict <=T BiPAP = 19 contrib hosp [mother=26]) and renames 9DualHosp FE
#      explicitly to PartialFE_3SmallPooled (6 indiv + 3 small dual pooled).
#   2. Decouples model-specification change from DualHosp_01 omission by running the
#      EXACT 2x2 AUD-09 matrix with B=2,000 patient- and hospital-clustered CIs:
#      Parsimonious 20/19-col (All vs Excl DualHosp_01) AND Fixed 9-col (All vs Excl).
#   3. Runs ALL 9 Leave-One-Hospital-Out (LOHO) drops under the IDENTICAL fixed 9-col
#      model with B=2,000 patient & hospital CIs, omitted-hospital OW weight share,
#      and explicit pat_boot_valid / hosp_boot_valid counts!
#   4. Records SHA-256 of read-only v2.0 outcome dependency; ZERO raw IDs exported.
# ==============================================================================

.scr_dir <- LIB_DIR
source(file.path(LIB_DIR, "00_common_v26.R"))
setDTthreads(4L)
t0 <- proc.time()[3]
set.seed(20261225L)

cat("========================================================================\n")
cat("v2.6 STAGE 2 — eICU-CRD MULTI-CENTER AUDIT (PARSIMONIOUS PS, HOSP-CLUST, LOHO)\n")
cat("========================================================================\n\n")

# Load Stage 1 v2.6 eICU objects + bit-exact outcomes from read-only v2.0 eICU Stage 2 RDS
es1 <- readRDS(file.path(V26_DATA, "eicu_sicdb_stage1_v26.rds"))
v20_e2_path <- file.path(dirname(V26_ROOT), "analysis_v2.0", "data", "eicu_stage2_unblinded_v2.rds")
stopifnot(file.exists(v20_e2_path))
v20_e2_sha256 <- toupper(digest(file = v20_e2_path, algo = "sha256"))
v20_e2 <- readRDS(v20_e2_path)
out_cols <- c("patientunitstayid", "reint_lv1_72h", "reint_lv3_72h", "death_72h", "fail_lv1_72h", "fail_lv3_72h", "hosp_mort")
de    <- merge(copy(es1$eicu_total_niv), v20_e2$de[, ..out_cols], by = "patientunitstayid")[order(patientunitstayid)]
de_bi <- merge(copy(es1$eicu_bipap_leT), v20_e2$de[, ..out_cols], by = "patientunitstayid")[order(patientunitstayid)]
stopifnot(nrow(de) == 289L, nrow(de_bi) == 165L)

# Parsimonious eICU design matrix (p <= 20 so p/min_arm <= 0.25 on n0=81; smaller still for leave-out!)
build_eicu_X_v26 <- function(dt_in, include_hosp_fe = FALSE, ultra_compact = FALSE) {
  d <- copy(dt_in)
  d[, `:=`(log_imv_h = log1p(dur_h), is_surg = as.integer(adm_cat != "1_Medical"),
           sf_m = as.integer(is.na(sf_pre_min)),
           sf_c = fifelse(!is.na(sf_pre_min), sf_pre_min - mean(sf_pre_min, na.rm = TRUE), 0.0),
           fi3_c = fifelse(!is.na(fi3_max), fi3_max - mean(fi3_max, na.rm = TRUE), 0.0),
           pco2_c = fifelse(!is.na(pco2_art), pco2_art - mean(pco2_art, na.rm = TRUE), 0.0),
           is_hypercap = as.integer(co2_3cat == "1_Hypercap"),
           is_bg_unmeas = as.integer(co2_3cat == "3_Unmeasured"),
           is_dualhosp01 = as.integer(hosp_anon == "DualHosp_01"))]
  for (cc in c("bmi","rr_pre_max","spo2_pre_min","hr_pre_max","map_min","wbc_pre")) {
    mv <- median(d[[cc]], na.rm = TRUE); d[is.na(get(cc)), (cc) := mv]
  }
  if (isTRUE(ultra_compact)) {
    # <= 10 core covariates for small leave-DualHosp_01-out subsets (n0 = 35 -> p/min_arm <= 0.29!)
    terms <- c("age", "male", if (uniqueN(d$is_surg)>1) "is_surg", "log_imv_h",
               "rr_pre_max", "spo2_pre_min", "sf_c", "is_hypercap", "sofa_preC")
  } else {
    terms <- c("age", "male", "bmi", if (uniqueN(d$is_surg)>1) "is_surg",
               "log_imv_h", "hrs_E_to_C", "is_night_C", "prior_copd", "prior_chf",
               "rr_pre_max", "spo2_pre_min", "sf_m", "sf_c", "fi3_c",
               "is_hypercap", "is_bg_unmeas", "pco2_c", "sofa_preC", "vaso_preC")
    if (isTRUE(include_hosp_fe)) {
      hc <- d[, .(n1 = sum(arm=="NIV"), n0 = sum(arm=="HFNC")), by = hosp_anon]
      big_h <- hc[n1 >= 3L & n0 >= 3L]$hosp_anon
      d[, h_fe := fifelse(hosp_anon %in% big_h, hosp_anon, "H_SmallDual")]
      if (uniqueN(d$h_fe) > 1L) terms <- c(terms, "factor(h_fe)")
    } else if (uniqueN(d$is_dualhosp01) > 1L) {
      terms <- c(terms, "is_dualhosp01")
    }
  }
  X <- model.matrix(as.formula(paste("~", paste(terms, collapse = " + "))), data = d)
  q <- qr(X, tol = 1e-7); X[, q$pivot[seq_len(q$rank)], drop = FALSE]
}

E_OUTS <- c("fail_lv1_72h", "fail_lv3_72h", "reint_lv1_72h", "reint_lv3_72h", "death_72h", "hosp_mort")

run_eicu_boot_v26 <- function(dt_in, tag, role = "locked_v22_spec", include_hosp_fe = FALSE, ultra_compact = FALSE,
                              lam = 0.010, B = 2000L, seed = 300L) {
  A <- as.integer(dt_in$arm == "NIV")
  X <- build_eicu_X_v26(dt_in, include_hosp_fe = include_hosp_fe, ultra_compact = ultra_compact)
  ft0 <- fit_ridge_logit_v2(X, A, lam = lam, support_scale = TRUE)
  w0  <- ifelse(A == 1L, 1.0 - ft0$ps, ft0$ps)
  ess1 <- sum(w0[A==1])^2 / sum(w0[A==1]^2); ess0 <- sum(w0[A==0])^2 / sum(w0[A==0]^2)
  Y <- as.matrix(dt_in[, ..E_OUTS]); K <- ncol(Y)
  ev <- function(a, w, ym) {
    r1 <- vapply(seq_len(K), function(k) 100 * weighted.mean(ym[a==1, k], w[a==1]), numeric(1L))
    r0 <- vapply(seq_len(K), function(k) 100 * weighted.mean(ym[a==0, k], w[a==0]), numeric(1L))
    list(r1 = r1, r0 = r0, rd = r1 - r0)
  }
  pt <- ev(A, w0, Y); cr <- ev(A, rep(1.0, length(A)), Y)

  # (1) Patient-clustered B=2,000 bootstrap
  set.seed(seed); cl_p <- split(seq_len(nrow(dt_in)), dt_in$uniquepid); np <- length(cl_p)
  brd_p <- matrix(NA_real_, B, K)
  for (b in seq_len(B)) {
    idx <- unlist(cl_p[sample.int(np, np, replace = TRUE)], use.names = FALSE)
    ab <- A[idx]; if (sum(ab==1) < 5L || sum(ab==0) < 5L) next
    fb <- try(fit_ridge_logit_v2(X[idx, , drop=FALSE], ab, lam = lam, support_scale = TRUE), silent = TRUE)
    if (inherits(fb, "try-error")) next
    brd_p[b, ] <- ev(ab, ifelse(ab==1, 1-fb$ps, fb$ps), Y[idx, , drop=FALSE])$rd
  }

  # (2) Hospital-clustered B=2,000 bootstrap (accounts for multi-center clustering!)
  set.seed(seed + 1000L); cl_h <- split(seq_len(nrow(dt_in)), dt_in$hosp_anon); nh <- length(cl_h)
  brd_h <- matrix(NA_real_, B, K)
  for (b in seq_len(B)) {
    idx <- unlist(cl_h[sample.int(nh, nh, replace = TRUE)], use.names = FALSE)
    ab <- A[idx]; if (sum(ab==1) < 5L || sum(ab==0) < 5L) next
    fb <- try(fit_ridge_logit_v2(X[idx, , drop=FALSE], ab, lam = lam, support_scale = TRUE), silent = TRUE)
    if (inherits(fb, "try-error")) next
    brd_h[b, ] <- ev(ab, ifelse(ab==1, 1-fb$ps, fb$ps), Y[idx, , drop=FALSE])$rd
  }

  rbindlist(lapply(seq_len(K), function(k) {
    bp <- brd_p[, k]; bp <- bp[is.finite(bp)]; ci_p <- quantile(bp, c(0.025, 0.975), names = FALSE)
    bh <- brd_h[, k]; bh <- bh[is.finite(bh)]; ci_h <- if (length(bh) >= 20L) quantile(bh, c(0.025, 0.975), names = FALSE) else c(NA_real_, NA_real_)
    data.table(
      analysis = tag, analysis_role = role, outcome = E_OUTS[k],
      n = nrow(dt_in), n1 = sum(A==1), n0 = sum(A==0),
      n_contrib_hosp = uniqueN(dt_in$hosp_anon), n_dual_hosp = uniqueN(dt_in[is_dual == TRUE]$hosp_anon),
      p_cols = ncol(X) - 1L, p_over_min = round((ncol(X) - 1L) / min(sum(A==1), sum(A==0)), 3),
      ess1 = round(ess1, 1), ess0 = round(ess0, 1),
      crude_arm1 = round(cr$r1[k], 2), crude_arm0 = round(cr$r0[k], 2),
      ow_arm1 = round(pt$r1[k], 2), ow_arm0 = round(pt$r0[k], 2),
      rd_pp = round(pt$rd[k], 2),
      ci_lo = round(ci_p[1], 2), ci_hi = round(ci_p[2], 2), p_val = round(2 * pnorm(-abs(pt$rd[k] / sd(bp))), 4),
      pat_boot_valid = length(bp),
      hosp_ci_lo = round(ci_h[1], 2), hosp_ci_hi = round(ci_h[2], 2),
      hosp_p_val = if (length(bh) >= 20L && sd(bh) > 0) round(2 * pnorm(-abs(pt$rd[k] / sd(bh))), 4) else NA_real_,
      hosp_boot_valid = length(bh)
    )
  }))
}

e_res <- rbindlist(list(
  run_eicu_boot_v26(de,                                "eICU_Total_NIV_All26Hosp_Pars20",               "locked_v22_spec",     FALSE, FALSE, lam = 0.010, B = 2000L, seed = 301L),
  run_eicu_boot_v26(de_bi,                             "eICU_Strict_leT_BiPAP_19ContribHosp_Pars20",    "locked_v22_spec",     FALSE, FALSE, lam = 0.010, B = 2000L, seed = 302L),
  run_eicu_boot_v26(de[is_dual == TRUE],               "eICU_Total_NIV_9DualHosp_PartialFE_3SmallPool", "locked_v22_spec",     TRUE,  FALSE, lam = 0.010, B = 2000L, seed = 303L),
  run_eicu_boot_v26(de,                                "eICU_Total_NIV_All26Hosp_Fixed9Col",            "post_unblinding_aud", FALSE, TRUE,  lam = 0.010, B = 2000L, seed = 306L),
  run_eicu_boot_v26(de[hosp_anon != "DualHosp_01"],    "eICU_Total_NIV_Excl_DualHosp01_Fixed9Col",      "locked_v22_spec",     FALSE, TRUE,  lam = 0.010, B = 2000L, seed = 304L),
  run_eicu_boot_v26(de[hosp_anon != "DualHosp_01"],    "eICU_Total_NIV_Excl_DualHosp01_Pars19",         "post_unblinding_aud", FALSE, FALSE, lam = 0.010, B = 2000L, seed = 307L),
  run_eicu_boot_v26(de_bi,                             "eICU_Strict_leT_BiPAP_19ContribHosp_Fixed9Col", "post_unblinding_aud", FALSE, TRUE,  lam = 0.010, B = 2000L, seed = 308L),
  run_eicu_boot_v26(de_bi[hosp_anon != "DualHosp_01"], "eICU_Strict_leT_BiPAP_Excl_DualHosp01_Fixed9Col","locked_v22_spec",    FALSE, TRUE,  lam = 0.010, B = 2000L, seed = 305L)
))

# Leave-One-Hospital-Out (LOHO) FIXED 9-col model across ALL 9 dual-arm hospitals + full reference,
# WITH B=2,000 hospital-clustered CIs, valid boot counts, and omitted hospital OW weight share (AUD-09)!
X_all_9 <- build_eicu_X_v26(de, include_hosp_fe = FALSE, ultra_compact = TRUE)
ft_all_9 <- fit_ridge_logit_v2(X_all_9, as.integer(de$arm == "NIV"), lam = 0.010, support_scale = TRUE)
w_all_9  <- ifelse(de$arm == "NIV", 1.0 - ft_all_9$ps, ft_all_9$ps)
hosp_wt_share <- de[, .(ow_wt_pct_fixed9 = round(100 * sum(w_all_9[.I]) / sum(w_all_9), 1),
                        n_hosp_stays = .N, n_hosp_niv = sum(arm=="NIV"), n_hosp_hfnc = sum(arm=="HFNC")), by = hosp_anon]

dual_hs <- sort(unique(de[is_dual == TRUE]$hosp_anon))
loho_list <- vector("list", length(dual_hs) + 1L)
# Row 0: All 26 hospitals under identical Fixed 9-col reference
r_ref9_lv1 <- e_res[analysis == "eICU_Total_NIV_All26Hosp_Fixed9Col" & outcome == "fail_lv1_72h"]
r_ref9_lv3 <- e_res[analysis == "eICU_Total_NIV_All26Hosp_Fixed9Col" & outcome == "fail_lv3_72h"]
r_ref9_hm  <- e_res[analysis == "eICU_Total_NIV_All26Hosp_Fixed9Col" & outcome == "hosp_mort"]
loho_list[[1L]] <- data.table(
  omitted_hosp = "NONE_All26Hosp_Ref", p_cols = r_ref9_lv1$p_cols,
  omitted_n = 0L, omitted_ow_wt_pct = 0.0,
  n_rem = r_ref9_lv1$n, n_niv_rem = r_ref9_lv1$n1, n_hfnc_rem = r_ref9_lv1$n0,
  lv1_rd = r_ref9_lv1$rd_pp, lv1_hosp_ci = sprintf("(%+.2f, %+.2f)", r_ref9_lv1$hosp_ci_lo, r_ref9_lv1$hosp_ci_hi),
  lv3_rd = r_ref9_lv3$rd_pp, hmort_rd = r_ref9_hm$rd_pp,
  hosp_boot_valid = r_ref9_lv1$hosp_boot_valid
)
for (idx_h in seq_along(dual_hs)) {
  hh <- dual_hs[idx_h]
  if (hh == "DualHosp_01") {
    # Reuse exact Table 6.1 seed-304L row so Table 6.1 and Table 6.2 match to 0.00 pp!
    r1 <- e_res[analysis == "eICU_Total_NIV_Excl_DualHosp01_Fixed9Col" & outcome == "fail_lv1_72h"]
    r3 <- e_res[analysis == "eICU_Total_NIV_Excl_DualHosp01_Fixed9Col" & outcome == "fail_lv3_72h"]
    rm <- e_res[analysis == "eICU_Total_NIV_Excl_DualHosp01_Fixed9Col" & outcome == "hosp_mort"]
  } else {
    sub <- de[hosp_anon != hh]
    res_h <- run_eicu_boot_v26(sub, paste0("LOHO_Excl_", hh), "post_unblinding_aud",
                               include_hosp_fe = FALSE, ultra_compact = TRUE, lam = 0.010, B = 2000L, seed = 400L + idx_h)
    r1 <- res_h[outcome == "fail_lv1_72h"]; r3 <- res_h[outcome == "fail_lv3_72h"]; rm <- res_h[outcome == "hosp_mort"]
  }
  hw <- hosp_wt_share[hosp_anon == hh]
  loho_list[[idx_h + 1L]] <- data.table(
    omitted_hosp = hh, p_cols = r1$p_cols,
    omitted_n = hw$n_hosp_stays, omitted_ow_wt_pct = hw$ow_wt_pct_fixed9,
    n_rem = r1$n, n_niv_rem = r1$n1, n_hfnc_rem = r1$n0,
    lv1_rd = r1$rd_pp, lv1_hosp_ci = sprintf("(%+.2f, %+.2f)", r1$hosp_ci_lo, r1$hosp_ci_hi),
    lv3_rd = r3$rd_pp, hmort_rd = rm$rd_pp,
    hosp_boot_valid = r1$hosp_boot_valid
  )
}
loho_dt <- rbindlist(loho_list)

cat("\n=== eICU-CRD v2.6 MULTI-CENTER AUDIT (Fixed-Model Decoupled 2x2 + Hosp-Clust B=2,000) ===\n")
print(e_res[outcome %in% c("fail_lv1_72h", "fail_lv3_72h", "hosp_mort"),
            .(analysis, outcome, n, n_contrib_hosp, p_cols, ess1, ess0, rd_pp, hosp_ci_lo, hosp_ci_hi, hosp_boot_valid)])
cat("\n=== eICU Leave-One-Hospital-Out (LOHO) Fixed 9-Col Model Across All 9 Dual-Arm Hospitals ===\n")
print(loho_dt)

fwrite(e_res,   file.path(V26_RES, "eicu_stage2_outcomes_v26.csv"))
fwrite(loho_dt, file.path(V26_RES, "eicu_loho_jackknife_v26.csv"))
write_json(list(
  version = "v2.6-Audit-Closure",
  upstream_v20_dependency = list(file = "analysis_v2.0/data/eicu_stage2_unblinded_v2.rds", sha256 = v20_e2_sha256),
  outcome_definitions = list(
    Lv1_Strict = "Confirmed endotracheal reintubation (treatment table intubation/reintubation/tracheostomy string OR respiratorycharting ETT placement/lip position/device OR careplangeneral Intubated ETT corroborated within +/-120 min by vent settings/mode OR tracheostomy corroborated by vent parameters) strictly > T_min within 72 h, or 72-h ICU/hospital death.",
    Lv3_Guarded = "All Lv1 events PLUS guarded non-NIV invasive mechanical ventilation signals (set tidal volume 150-1500 mL, invasive ventilator mode, or ventilator device tag strictly > T_min within 72 h, excluding entries within +/-15 min of NIV/HFNC or uncorroborated single entries within 120 min after NIV/HFNC), or 72-h death."
  ),
  outcomes = e_res,
  loho_jackknife_fixed9 = loho_dt
), file.path(V26_RES, "eicu_stage2_outcomes_v26.json"), auto_unbox = TRUE, pretty = TRUE)
saveRDS(list(de = de, de_bi = de_bi, e_res = e_res, loho_dt = loho_dt), file.path(V26_DATA, "eicu_stage2_v26.rds"))

cat(sprintf("\neICU-CRD v2.6 Stage 2 COMPLETE in %.1fs!\n", proc.time()[3] - t0))

step_done("Step_08_eicu_boot_loho", .t_step_start, "outputs/analysis_v2.6/results/eicu_stage2_outcomes_v26.csv 与 eicu_loho_jackknife_v26.csv")
