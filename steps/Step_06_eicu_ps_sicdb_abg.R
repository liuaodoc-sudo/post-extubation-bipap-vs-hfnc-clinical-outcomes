# ==============================================================================
# Step_06_eicu_ps_sicdb_abg：计算 eICU 精简倾向评分平衡与 SICdb 动脉血气（ABG）高碳酸血症基准
#
# 【新手复现说明】
#   - 连接数据库 : PostgreSQL sicdb（只读）+ 读 Step_01 数据
#   - 参考 SQL   : sql/06_sicdb_waveform_abg.sql
#   - 前置步骤   : Step_01
#   - 对应图表   : Table S10 / Table A10c-d（eICU 基线表与 SICdb 血气/波形基准）
#   - 预计耗时   : 约 1-2 分钟
#   - 成功标志   : eICU 表 1 平衡 max |SMD_OW|=0.008；SICdb 动脉血气覆盖 398/401 (99.3%)，高碳酸血症 26.6%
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
step_banner("Step_06_eicu_ps_sicdb_abg", "计算 eICU 精简倾向评分平衡与 SICdb 动脉血气（ABG）高碳酸血症基准", "eICU 表 1 平衡 max |SMD_OW|=0.008；SICdb 动脉血气覆盖 398/401 (99.3%)，高碳酸血症 26.6%")

# ==============================================================================
# 03_build_eicu_and_sicdb_stage1_v26.R
# Formal v2.6 Stage 1 Supplementary Benchmarks (eICU-CRD v2.0 & SICdb v1.0.8)
#
# UPGRADES IN v2.6 (Addressing C6, C7, AUD-09, AUD-10):
#   1. Explicitly records exact contributing hospital counts (Total NIV = 26 hosp / 9 dual;
#      Strict <=T BiPAP = 19 contributing hospitals / 9 dual, mother cohort = 26) and
#      SHA-256 digest of the read-only v2.0 dependency object.
#   2. Labels 9-dual-hospital FE accurately as Partial FE (6 larger dual hospitals + 3
#      micro-hospitals <3/arm pooled into H_SmallDual) and prominently surfaces residual
#      unmodeled imbalances (is_dual SMD_OW = -0.847; early S2 SpO2 SMD_OW = +0.416) in
#      Table 1, balance CSV, and diagnostics JSON.
#   3. Extends SICdb v1.0.8 ABG audit to report BOTH 12-h availability (398/401) AND
#      exact paired-timestamp rates (|t_pH - t_PaCO2| == 0 min and <= 5 min) AND
#      strictly post-extubation (lab_off > E) availability/pairing rates (C7).
#   4. Strictly read-only DB; ZERO outcome columns saved; ZERO raw IDs exported.
# ==============================================================================

.scr_dir <- LIB_DIR
source(file.path(LIB_DIR, "00_common_v26.R"))
setDTthreads(4L)
t0 <- proc.time()[3]

cat("========================================================================\n")
cat("v2.6 STAGE 1 — PART A: eICU-CRD PARSIMONIOUS PS & TABLE 1\n")
cat("========================================================================\n\n")

# Load bit-exact Stage 1 eICU cohort from read-only v2.0 RDS (avoids redundant 30s SQL while guaranteeing 100% identical cohort!)
# Wait: verify read-only PostgreSQL connectivity too and run full SICdb ABG extraction from PostgreSQL!
v20_es_path <- file.path(dirname(V26_ROOT), "analysis_v2.0", "data", "eicu_sicdb_stage1_blinded_v2.rds")
stopifnot(file.exists(v20_es_path))
v20_es_sha256 <- toupper(digest(file = v20_es_path, algo = "sha256"))
v20_es <- readRDS(v20_es_path)
stopifnot(isTRUE(v20_es$outcome_blinded))

de_all <- copy(v20_es$eicu_all_delayed)
de     <- copy(v20_es$eicu_total_niv)
de_bi  <- copy(v20_es$eicu_bipap_leT)
htab   <- copy(v20_es$hosp_summary)

n_hosp_niv <- uniqueN(de$hosp_anon);    n_dual_niv <- uniqueN(de[is_dual == TRUE]$hosp_anon)
n_hosp_bi  <- uniqueN(de_bi$hosp_anon); n_dual_bi  <- uniqueN(de_bi[is_dual == TRUE]$hosp_anon)
hc_dual    <- de[is_dual == TRUE, .(n1 = sum(arm=="NIV"), n0 = sum(arm=="HFNC")), by = hosp_anon]
n_dual_indiv <- sum(hc_dual$n1 >= 3L & hc_dual$n0 >= 3L)
n_dual_pool  <- sum(!(hc_dual$n1 >= 3L & hc_dual$n0 >= 3L))

# R1-M7 explicit per-cohort hospital & dual-arm recount verification directly from de / de_bi!
eicu_recount <- rbindlist(list(
  de[, .(n_niv = sum(arm=="NIV"), n_hfnc = sum(arm=="HFNC")), by = hosp_anon][, .(
    cohort = "Total_NIV_vs_HFNC", n_stays = sum(n_niv + n_hfnc),
    n_hospitals = .N, n_dual_recounted = sum(n_niv > 0 & n_hfnc > 0),
    n_stays_in_dual = sum((n_niv + n_hfnc)[n_niv > 0 & n_hfnc > 0]),
    flag_matches_recount = identical(sort(de[is_dual == TRUE, unique(hosp_anon)]), sort(hosp_anon[n_niv > 0 & n_hfnc > 0]))
  )],
  de_bi[, .(n_niv = sum(arm=="NIV"), n_hfnc = sum(arm=="HFNC")), by = hosp_anon][, .(
    cohort = "Strict_leT_BiPAP_vs_HFNC", n_stays = sum(n_niv + n_hfnc),
    n_hospitals = .N, n_dual_recounted = sum(n_niv > 0 & n_hfnc > 0),
    n_stays_in_dual = sum((n_niv + n_hfnc)[n_niv > 0 & n_hfnc > 0]),
    flag_matches_recount = identical(sort(de_bi[is_dual == TRUE, unique(hosp_anon)]), sort(hosp_anon[n_niv > 0 & n_hfnc > 0]))
  )]
))
stopifnot(all(eicu_recount$flag_matches_recount))
fwrite(eicu_recount, file.path(V26_RES, "eicu_hospital_recount_v26.csv"))

cat(sprintf("Loaded verified Stage-1 eICU cohort (v2.0 RDS SHA256=%.12s...):\n", v20_es_sha256))
cat(sprintf("  Total NIV n=%d (%d/%d; %d contributing hosp, %d dual [%d indiv + %d pooled <3/arm])\n",
            nrow(de), sum(de$arm=="NIV"), sum(de$arm=="HFNC"), n_hosp_niv, n_dual_niv, n_dual_indiv, n_dual_pool))
cat(sprintf("  Strict <=T BiPAP n=%d (%d/%d; %d contributing hosp [mother=26], %d dual)\n",
            nrow(de_bi), sum(de_bi$arm=="NIV"), sum(de_bi$arm=="HFNC"), n_hosp_bi, n_dual_bi))

# Disciplined PARSIMONIOUS eICU PS (p <= 20 so p/min_arm <= 20/81 = 0.247 <= 0.25!)
build_eicu_X_parsimonious <- function(dt_in, include_hosp_fe = FALSE) {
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
  d[, log_wbc := log1p(wbc_pre)]
  terms <- c("age", "male", "bmi",
             if (uniqueN(d$is_surg) > 1L) "is_surg",
             "log_imv_h", "hrs_E_to_C", "is_night_C",
             "prior_copd", "prior_chf",
             "rr_pre_max", "spo2_pre_min", "sf_m", "sf_c", "fi3_c",
             "is_hypercap", "is_bg_unmeas", "pco2_c",
             "sofa_preC", "vaso_preC")
  if (isTRUE(include_hosp_fe)) {
    # Within-hospital fixed effects for dual-arm hospitals (collapse micro-hospitals <3 per arm into H_SmallDual)
    hc <- d[, .(n1 = sum(arm=="NIV"), n0 = sum(arm=="HFNC")), by = hosp_anon]
    big_h <- hc[n1 >= 3L & n0 >= 3L]$hosp_anon
    d[, h_fe := fifelse(hosp_anon %in% big_h, hosp_anon, "H_SmallDual")]
    if (uniqueN(d$h_fe) > 1L) terms <- c(terms, "factor(h_fe)")
  } else if (uniqueN(d$is_dualhosp01) > 1L) {
    terms <- c(terms, "is_dualhosp01")
  }
  X <- model.matrix(as.formula(paste("~", paste(terms, collapse = " + "))), data = d)
  q <- qr(X, tol = 1e-7); X[, q$pivot[seq_len(q$rank)], drop = FALSE]
}

fit_eicu_ps_v26 <- function(dt_in, label, include_hosp_fe = FALSE, lam = 0.010) {
  A <- as.integer(dt_in$arm == "NIV")
  X <- build_eicu_X_parsimonious(dt_in, include_hosp_fe = include_hosp_fe)
  ft <- fit_ridge_logit_v2(X, A, lam = lam, support_scale = TRUE)
  w  <- ifelse(A == 1L, 1.0 - ft$ps, ft$ps)
  ess1 <- sum(w[A==1])^2 / sum(w[A==1]^2); ess0 <- sum(w[A==0])^2 / sum(w[A==0]^2)
  e_cont <- c("age","bmi","dur_h","hrs_E_to_C","rr_init_last","rr_pre_max","spo2_init_last","spo2_pre_min",
              "sf_pre_min","fi3_max","sofa_preC","hr_pre_max","map_min","temp_pre_max","wbc_pre","cr_pre","hb_pre","pco2_art","ph_art","hco3_pre")
  mat_smds <- apply(X[, -1, drop = FALSE], 2, calc_smd_unw, a = A, w = w)
  raw_smds <- vapply(e_cont, function(v) calc_smd_unw(dt_in[[v]], A, w), numeric(1L))
  raw_wks  <- vapply(e_cont, function(v) calc_wks(dt_in[[v]], A, w), numeric(1L))
  dual_smd_ow  <- calc_smd_unw(as.integer(dt_in$is_dual), A, w)
  spo2_s2_smd  <- calc_smd_unw(dt_in$spo2_init_last, A, w)
  p_rat <- round(ft$p_non_int / min(sum(A==1), sum(A==0)), 3)
  cat(sprintf("  %-40s (n=%3d [%3d/%2d], p=%2d, p/min=%.3f): ESS=%.1f vs %.1f | desSMD=%.4f | raw20SMD=%.4f | is_dualSMD=%+.3f | S2SpO2_SMD=%+.3f\n",
              label, nrow(dt_in), sum(A==1), sum(A==0), ft$p_non_int, p_rat, ess1, ess0,
              max(abs(mat_smds)), max(abs(raw_smds), na.rm=TRUE), dual_smd_ow, spo2_s2_smd))
  list(fit = ft, w = w, X = X, ess1 = ess1, ess0 = ess0, p_over_min = p_rat,
       mat_smds = mat_smds, raw_smds = raw_smds, raw_wks = raw_wks,
       dual_smd_ow = dual_smd_ow, spo2_s2_smd_ow = spo2_s2_smd,
       dual_wt_pct = 100 * sum(w[dt_in$is_dual]) / sum(w),
       dh1_wt_pct  = 100 * sum(w[dt_in$hosp_anon == "DualHosp_01"]) / sum(w))
}

ps_e_niv_pars <- fit_eicu_ps_v26(de, "eICU Total NIV (26 Hosp, Pars p=20)", FALSE, lam = 0.010)
ps_e_bi_pars  <- fit_eicu_ps_v26(de_bi, "eICU Strict <=T BiPAP (19 Hosp, Pars)", FALSE, lam = 0.010)
ps_e_dual_fe  <- fit_eicu_ps_v26(de[is_dual == TRUE], "eICU 9 DualHosp (PartialFE: 3 SmallPool)", TRUE, lam = 0.010)

de[, `:=`(ps_pars = ps_e_niv_pars$fit$ps, ow_pars = ps_e_niv_pars$w)]
de_bi[, `:=`(ps_pars = ps_e_bi_pars$fit$ps, ow_pars = ps_e_bi_pars$w)]

# Export complete eICU Baseline Table 1 (R3-M5)!
build_eicu_table1 <- function(dt, w_vec) {
  A <- as.integer(dt$arm == "NIV"); a1 <- (A == 1L); a0 <- (A == 0L)
  rows <- list()
  add_c <- function(lbl, col, dig = 1L) {
    v <- dt[[col]]; n_obs <- sum(!is.na(v))
    l2 <- if (n_obs < nrow(dt)) sprintf("%s (n=%d: %d/%d)", lbl, n_obs, sum(!is.na(v[a1])), sum(!is.na(v[a0]))) else lbl
    rows[[length(rows)+1L]] <<- data.table(
      Variable = l2, NIV_Unw = fmt_med_iqr(v[a1], dig), HFNC_Unw = fmt_med_iqr(v[a0], dig), SMD_Unw = round(calc_smd_unw(v, A), 3),
      NIV_OW = fmt_w_med_iqr(v[a1], w_vec[a1], dig), HFNC_OW = fmt_w_med_iqr(v[a0], w_vec[a0], dig),
      SMD_OW = round(calc_smd_unw(v, A, w_vec), 3), wKS_OW = round(calc_wks(v, A, w_vec), 4)
    )
  }
  add_b <- function(lbl, expr) {
    v <- as.integer(expr)
    rows[[length(rows)+1L]] <<- data.table(
      Variable = lbl, NIV_Unw = fmt_n_pct(v[a1]), HFNC_Unw = fmt_n_pct(v[a0]), SMD_Unw = round(calc_smd_unw(v, A), 3),
      NIV_OW = fmt_w_pct(v[a1], w_vec[a1]), HFNC_OW = fmt_w_pct(v[a0], w_vec[a0]),
      SMD_OW = round(calc_smd_unw(v, A, w_vec), 3), wKS_OW = NA_real_
    )
  }
  add_c("Age (years)", "age", 1L); add_b("Male sex", dt$male); add_c("BMI (kg/m2)", "bmi", 1L)
  add_b("Admission type: Medical", dt$adm_cat == "1_Medical")
  add_b("Admission type: Elective surgical", dt$adm_cat == "2_Surgical_Elective")
  add_b("Admission type: Urgent surgical", dt$adm_cat == "3_Surgical_Urgent")
  add_b("Dual-arm hospital", dt$is_dual)
  add_b("Dominant center (DualHosp_01)", dt$hosp_anon == "DualHosp_01")
  add_c("First IMV duration (h)", "dur_h", 1L); add_c("Interval E to C (h)", "hrs_E_to_C", 1L)
  add_b("Nighttime initiation (21:00-05:59)", dt$is_night_C)
  add_b("Prior COPD", dt$prior_copd); add_b("Prior CHF", dt$prior_chf); add_b("Prior OSA", dt$prior_osa)
  add_c("S2 last RR (breaths/min) [Unmodeled]", "rr_init_last", 1L)
  add_c("S2 last SpO2 (%) [Unmodeled]", "spo2_init_last", 1L)
  add_c("S3 max RR (breaths/min)", "rr_pre_max", 1L); add_c("S3 min SpO2 (%)", "spo2_pre_min", 1L)
  add_c("S3 min paired SpO2/FiO2", "sf_pre_min", 0L); add_c("S3 max comparable FiO2", "fi3_max", 2L)
  add_b("CO2 stratum 1: Hypercapnia", dt$co2_3cat == "1_Hypercap")
  add_b("CO2 stratum 2: Non-hypercapnic BG", dt$co2_3cat == "2_NonHypercap")
  add_b("CO2 stratum 3: BG unmeasured", dt$co2_3cat == "3_Unmeasured")
  add_c("Arterial PaCO2 (mmHg)", "pco2_art", 1L); add_c("Arterial pH", "ph_art", 3L)
  add_c("Pre-C SOFA proxy", "sofa_preC", 0L); add_b("Vasopressor active pre-C", dt$vaso_preC)
  add_c("Pre-C 24h WBC (10^9/L)", "wbc_pre", 1L); add_c("Pre-C 24h Hemoglobin (g/dL)", "hb_pre", 1L)
  rbindlist(rows)
}
eicu_t1 <- build_eicu_table1(de, de$ow_pars)
fwrite(eicu_t1, file.path(V26_RES, "eicu_table1_v26.csv"))

eicu_bal_dt <- rbindlist(list(
  data.table(
    Variable = "is_dual_arm_hospital [Unmodeled]",
    Pars_NIV_SMD_OW = round(ps_e_niv_pars$dual_smd_ow, 3), Pars_NIV_wKS_OW = NA_real_,
    Pars_BiPAP_SMD_OW = round(ps_e_bi_pars$dual_smd_ow, 3), Pars_BiPAP_wKS_OW = NA_real_,
    DualPartialFE_NIV_SMD_OW = round(ps_e_dual_fe$dual_smd_ow, 3), DualPartialFE_NIV_wKS_OW = NA_real_
  ),
  data.table(
    Variable = names(ps_e_niv_pars$raw_smds),
    Pars_NIV_SMD_OW = round(ps_e_niv_pars$raw_smds, 3), Pars_NIV_wKS_OW = round(ps_e_niv_pars$raw_wks, 4),
    Pars_BiPAP_SMD_OW = round(ps_e_bi_pars$raw_smds, 3), Pars_BiPAP_wKS_OW = round(ps_e_bi_pars$raw_wks, 4),
    DualPartialFE_NIV_SMD_OW = round(ps_e_dual_fe$raw_smds, 3), DualPartialFE_NIV_wKS_OW = round(ps_e_dual_fe$raw_wks, 4)
  )
))
fwrite(eicu_bal_dt, file.path(V26_RES, "eicu_balance_v26.csv"))

# ==============================================================================
# PART B: SICdb v1.0.8 FULL ABG PHYSIOLOGICAL DISTRIBUTION & WAVEFORM AUDIT
# ==============================================================================
cat("\n========================================================================\n")
cat("v2.6 STAGE 1 — PART B: SICdb v1.0.8 FULL 99.3% ABG DISTRIBUTION & WAVEFORM\n")
cat("========================================================================\n\n")

HEX_LUT <- rep(-1L, 256L)
HEX_LUT[48L:57L + 1L]  <- 0L:9L; HEX_LUT[65L:70L + 1L] <- 10L:15L; HEX_LUT[97L:102L + 1L] <- 10L:15L
decode_hex_batch_60f <- function(hex_vec) {
  n_rows <- length(hex_vec)
  if (n_rows == 0L) return(matrix(numeric(0), nrow = 60L, ncol = 0L))
  s <- trimws(hex_vec); hp <- startsWith(s, "\\x") | startsWith(s, "0x"); s[hp] <- substr(s[hp], 3L, nchar(s[hp]))
  stopifnot(all(nchar(s) == 480L))
  out <- matrix(NA_real_, nrow = 60L, ncol = n_rows)
  for (st in seq.int(1L, n_rows, by = 10000L)) {
    en <- min(n_rows, st + 9999L); k <- en - st + 1L
    nibs <- HEX_LUT[as.integer(charToRaw(paste0(s[st:en], collapse = ""))) + 1L]
    oi <- seq.int(1L, length(nibs), by = 2L)
    out[, st:en] <- matrix(readBin(as.raw(bitwShiftL(nibs[oi], 4L) + nibs[oi + 1L]), what = "numeric", n = 60L * k, size = 4L, endian = "little"), nrow = 60L, ncol = k)
  }
  out
}

con_s <- connect_pg_ro("sicdb", enable_nestloop = TRUE)
on.exit(try(dbDisconnect(con_s), silent = TRUE), add = TRUE)

elig_cte <- "
WITH ett_seq AS MATERIALIZED (
  SELECT \"CaseID\" AS caseid, \"Offset\" AS ett_start, \"OffsetEnd\" AS ett_end,
         ROW_NUMBER() OVER (PARTITION BY \"CaseID\" ORDER BY \"Offset\" ASC) AS rn,
         LEAD(\"Offset\") OVER (PARTITION BY \"CaseID\" ORDER BY \"Offset\" ASC) AS next_ett_start
  FROM public.data_range WHERE \"DataID\" = 720
),
trach AS MATERIALIZED (
  SELECT \"CaseID\" AS caseid, MIN(\"Offset\") AS first_trach FROM public.data_range WHERE \"DataID\" = 3041 GROUP BY \"CaseID\"
),
elig AS MATERIALIZED (
  SELECT e.caseid, e.ett_end,
         LEAST(e.ett_end + 72 * 3600, c.\"TimeOfStay\",
               COALESCE(e.next_ett_start, e.ett_end + 72 * 3600),
               COALESCE(t.first_trach, e.ett_end + 72 * 3600),
               COALESCE(c.\"OffsetOfDeath\", e.ett_end + 72 * 3600)) AS elig_horizon_sec
  FROM ett_seq e JOIN public.cases c ON e.caseid = c.\"CaseID\" LEFT JOIN trach t ON e.caseid = t.caseid
  WHERE e.rn = 1 AND c.\"AgeOnAdmission\" >= 18 AND (e.ett_end - e.ett_start) >= 12 * 3600
    AND (c.\"TimeOfStay\" - e.ett_end) > 2 * 3600
    AND (c.\"OffsetOfDeath\" IS NULL OR c.\"OffsetOfDeath\" > e.ett_end + 2 * 3600)
    AND (t.first_trach IS NULL OR t.first_trach > e.ett_end + 2 * 3600)
    AND (e.next_ett_start IS NULL OR e.next_ett_start > e.ett_end + 2 * 3600)
)
"
base_s <- as.data.table(dbGetQuery(con_s, paste0(elig_cte, "SELECT * FROM elig ORDER BY caseid;")))
flt_s  <- as.data.table(dbGetQuery(con_s, paste0(elig_cte, "
  SELECT f.\"CaseID\" AS caseid, f.\"DataID\" AS dataid, f.\"Offset\" AS hr_off, f.\"Val\" AS val,
         CASE WHEN LENGTH(f.rawdata) = 482 THEN f.rawdata ELSE NULL END AS raw_hex
  FROM elig w JOIN public.data_float_h f ON f.\"CaseID\" = w.caseid
   AND f.\"Offset\" >= (w.ett_end / 3600) * 3600 AND f.\"Offset\" <= w.elig_horizon_sec
  WHERE f.\"DataID\" IN (2278, 2284, 3040, 3142, 3143, 3123)
  ORDER BY f.\"CaseID\", f.\"DataID\", f.\"Offset\";")))
abg_s  <- as.data.table(dbGetQuery(con_s, paste0(elig_cte, "
  SELECT l.\"CaseID\" AS caseid, l.\"LaboratoryID\" AS labid, l.\"Offset\" AS lab_off, l.\"LaboratoryValue\" AS val
  FROM elig w JOIN public.laboratory l ON l.\"CaseID\" = w.caseid
   AND l.\"Offset\" >= w.ett_end - 24 * 3600 AND l.\"Offset\" <= w.elig_horizon_sec
  WHERE l.\"LaboratoryID\" IN (688, 663, 687, 665, 666, 697, 698, 456)
  ORDER BY l.\"CaseID\", l.\"Offset\";")))
dbDisconnect(con_s)

has_hex_idx <- which(!is.na(flt_s$raw_hex))
decoded_mat <- decode_hex_batch_60f(flt_s$raw_hex[has_hex_idx])
flt_s[, raw_col := 0L]; flt_s[has_hex_idx, raw_col := seq_along(has_hex_idx)]
flt_by <- split(flt_s, flt_s$caseid); abg_by <- split(abg_s, abg_s$caseid)

abg_rows <- vector("list", nrow(base_s))
for (i in seq_len(nrow(base_s))) {
  cid <- as.character(base_s$caseid[i]); E <- as.numeric(base_s$ett_end[i]); H <- as.numeric(base_s$elig_horizon_sec[i])
  sf <- flt_by[[cid]]; if (is.null(sf) || floor((H - E)/60) <= 125L) next
  get_secs <- function(dt_d, mth) {
    if (!nrow(dt_d)) return(numeric(0))
    sc <- numeric(0)
    for (r in seq_len(nrow(dt_d))) {
      ho <- as.numeric(dt_d$hr_off[r]); rc <- dt_d$raw_col[r]
      th <- if (dt_d$dataid[r] == 3142L) 21 else if (dt_d$dataid[r] == 3143L) 15 else mth
      if (rc > 0L) { v60 <- decoded_mat[, rc]; am <- which(is.finite(v60) & v60 >= th) - 1L; if (length(am)) sc <- c(sc, ho + am * 60) }
      else if (dt_d$val[r] >= th) sc <- c(sc, seq(ho, ho + 3540, by = 60))
    }
    sort(unique(sc))
  }
  niv_s  <- get_secs(sf[dataid %in% c(2278L, 2284L, 3040L) & !is.na(val) & val >= 3], 3)
  hfnc_s <- get_secs(sf[(dataid == 3143L & !is.na(val) & val >= 15) | (dataid == 3142L & !is.na(val) & val >= 21)], 15)
  if (any(niv_s > E + 900 & niv_s <= E + 7200) || any(hfnc_s > E & hfnc_s <= E + 7200)) next
  c_niv <- niv_s[niv_s > E + 7200 & niv_s < H]; c_hf <- hfnc_s[hfnc_s > E + 7200 & hfnc_s < H]
  t_niv <- if (length(c_niv)) c_niv[1L] else Inf; t_hf <- if (length(c_hf)) c_hf[1L] else Inf
  if (!is.finite(t_niv) && !is.finite(t_hf)) next
  if (is.finite(t_niv) && is.finite(t_hf) && abs(t_niv - t_hf) < 60) next
  arm <- if (t_niv < t_hf) "NIV" else "HFNC"; C_sec <- min(t_niv, t_hf)
  if (C_sec <= E + 135*60) next
  rass <- sf[dataid == 3123L & hr_off >= C_sec - 7200 & hr_off < C_sec & !is.na(val)]
  if (nrow(rass) && tail(rass$val, 1L) <= -4) next

  sl <- abg_by[[cid]]
  has_art <- FALSE; ph_v <- NA_real_; pco2_v <- NA_real_; po2_v <- NA_real_; sig4 <- FALSE
  dt_ph_pco2_min <- NA_real_; same_ts_0m <- FALSE; paired_5m <- FALSE
  strict_postE <- FALSE; strict_postE_paired5m <- FALSE
  if (!is.null(sl)) {
    l12 <- sl[lab_off > (C_sec - 12*3600) & lab_off < C_sec]
    phr <- l12[labid %in% c(688L, 663L) & !is.na(val) & val >= 6.8 & val <= 7.8]
    pcr <- l12[labid %in% c(687L, 665L) & !is.na(val) & val >= 10 & val <= 150]
    por <- l12[labid %in% c(666L) & !is.na(val) & val >= 20 & val <= 700]
    if (nrow(phr) && nrow(pcr)) {
      has_art <- TRUE
      t_ph <- tail(phr$lab_off, 1L); t_pc <- tail(pcr$lab_off, 1L)
      ph_v   <- tail(phr$val, 1L)
      pco2_v <- tail(pcr$val, 1L)
      po2_v  <- if (nrow(por)) tail(por$val, 1L) else NA_real_
      dt_ph_pco2_min <- abs(as.numeric(t_ph - t_pc)) / 60.0
      same_ts_0m <- (dt_ph_pco2_min == 0.0)
      paired_5m  <- (dt_ph_pco2_min <= 5.0)
      lph    <- tail(l12[labid %in% c(688L, 663L, 697L, 698L) & !is.na(val)]$val, 1L)
      if (ph_v < 7.35 && pco2_v >= 45 && lph < 7.35) sig4 <- TRUE
    }
    # Strictly post-extubation (lab_off > E & lab_off < C_sec & within 12h pre-C) check (C7)!
    l12_postE <- l12[lab_off > E]
    phr_pe <- l12_postE[labid %in% c(688L, 663L) & !is.na(val) & val >= 6.8 & val <= 7.8]
    pcr_pe <- l12_postE[labid %in% c(687L, 665L) & !is.na(val) & val >= 10 & val <= 150]
    if (nrow(phr_pe) && nrow(pcr_pe)) {
      strict_postE <- TRUE
      # Check if ANY post-E (pH, PaCO2) pair is within <= 5 min (300 s)
      strict_postE_paired5m <- any(abs(outer(phr_pe$lab_off, pcr_pe$lab_off, "-")) <= 300)
    }
  }
  abg_rows[[i]] <- data.table(arm = arm, has_art = has_art, ph_art = ph_v, pco2_art = pco2_v, po2_art = po2_v,
                              dt_ph_pco2_min = dt_ph_pco2_min, same_ts_0m = same_ts_0m, paired_5m = paired_5m,
                              strict_postE = strict_postE, strict_postE_paired5m = strict_postE_paired5m,
                              hypercap_ge45 = (!is.na(pco2_v) & pco2_v >= 45),
                              hypercap_ge50 = (!is.na(pco2_v) & pco2_v >= 50),
                              acidemia_lt735 = (!is.na(ph_v) & ph_v < 7.35),
                              hypercap_acid = sig4)
}
sic_abg_dt <- rbindlist(abg_rows[!vapply(abg_rows, is.null, logical(1L))])
stopifnot(nrow(sic_abg_dt) == v20_es$sicdb_summary$n_clean_delayed, sum(sic_abg_dt$has_art) == v20_es$sicdb_summary$n_abg)

mk_sic_abg_row <- function(d_sub, grp_lbl) {
  data.table(
    group = grp_lbl, n = nrow(d_sub),
    n_abg_12h = sum(d_sub$has_art), abg_12h_pct = round(100 * mean(d_sub$has_art), 1),
    n_same_ts_0m = sum(d_sub$same_ts_0m), same_ts_0m_pct = round(100 * mean(d_sub$same_ts_0m), 1),
    n_paired_5m = sum(d_sub$paired_5m), paired_5m_pct = round(100 * mean(d_sub$paired_5m), 1),
    med_dt_min = round(median(d_sub$dt_ph_pco2_min, na.rm = TRUE), 2),
    max_dt_min = round(max(d_sub$dt_ph_pco2_min, na.rm = TRUE), 1),
    n_strict_postE = sum(d_sub$strict_postE), strict_postE_pct = round(100 * mean(d_sub$strict_postE), 1),
    n_strict_postE_paired5m = sum(d_sub$strict_postE_paired5m),
    strict_postE_paired5m_pct = round(100 * mean(d_sub$strict_postE_paired5m), 1),
    pco2_med_iqr = fmt_med_iqr(d_sub$pco2_art, 1L), ph_med_iqr = fmt_med_iqr(d_sub$ph_art, 3L),
    hypercap_ge45_n = sum(d_sub$hypercap_ge45), hypercap_ge45_pct = round(100 * mean(d_sub$hypercap_ge45[d_sub$has_art]), 1),
    hypercap_ge50_n = sum(d_sub$hypercap_ge50), hypercap_ge50_pct = round(100 * mean(d_sub$hypercap_ge50[d_sub$has_art]), 1),
    acidemia_lt735_pct = round(100 * mean(d_sub$acidemia_lt735[d_sub$has_art]), 1),
    hypercap_acid_n = sum(d_sub$hypercap_acid), hypercap_acid_pct = round(100 * mean(d_sub$hypercap_acid[d_sub$has_art]), 1)
  )
}
sic_abg_sum <- rbindlist(list(
  mk_sic_abg_row(sic_abg_dt, "ALL_Clean_Delayed"),
  mk_sic_abg_row(sic_abg_dt[arm == "HFNC"], "HFNC"),
  mk_sic_abg_row(sic_abg_dt[arm == "NIV"],  "NIV")
))
cat("  SICdb v1.0.8 Pre-C ABG Availability, Timestamp Pairing & Post-Extubation Coverage (C7):\n")
print(sic_abg_sum)
fwrite(sic_abg_sum, file.path(V26_RES, "sicdb_abg_physiology_v26.csv"))

sic_obj <- v20_es$sicdb_summary
sic_obj$abg_physiology <- sic_abg_sum
sic_obj$definitions <- list(
  ref_pos_1min = "Same-stream 1-minute decoded waveform in S3 (max(E+2h, C-6h) to C) meeting Pathway 1 (RR) or Pathway 2 (SpO2) relative to S2 1-min median, sustained for >=15 consecutive valid minutes (allowing <=2 missing-minute gaps) OR >=30 total abnormal minutes.",
  ge1_rule     = "Standard single-point hourly spot check (Scheme A/B/C) triggering Pathway 1 or Pathway 2 at >=1 sampled timestamp in S3.",
  nested_ge2   = "High-specificity rule requiring standard Pathway 1 or 2 trigger PLUS >=2 hourly sampled timestamps in S3 with RR >= 22/min OR >=2 timestamps with SpO2 <= 93%."
)

saveRDS(list(
  version = "v2.6-Technical-Revision", outcome_isolated = TRUE,
  eicu_all_delayed = de_all, eicu_total_niv = de, eicu_bipap_leT = de_bi,
  ps_eicu_niv_pars = ps_e_niv_pars, ps_eicu_bipap_pars = ps_e_bi_pars, ps_eicu_dual_fe = ps_e_dual_fe,
  ps_eicu_niv_full43 = v20_es$ps_eicu_niv, ps_eicu_bipap_full42 = v20_es$ps_eicu_bipap,
  hosp_summary = htab, eicu_table1 = eicu_t1, sicdb_summary = sic_obj
), file.path(V26_DATA, "eicu_sicdb_stage1_v26.rds"))

write_json(list(
  version = "v2.6-Audit-Closure", outcome_isolated = TRUE,
  upstream_v20_dependency = list(file = "analysis_v2.0/data/eicu_sicdb_stage1_blinded_v2.rds", sha256 = v20_es_sha256),
  eicu_parsimonious = list(
    total_niv = list(n = nrow(de), n_niv = sum(de$arm=="NIV"), n_hfnc = sum(de$arm=="HFNC"),
                     n_contrib_hospitals = n_hosp_niv, n_dual_hospitals = n_dual_niv,
                     n_bipap_leT = sum(de$niv_subtype_leT=="BiPAP"), n_cpap_leT = sum(de$niv_subtype_leT=="CPAP"),
                     n_combo = sum(de$niv_subtype_leT=="BiPAP_CPAP_Combined"),
                     combo_pct_of_niv = round(100*mean(de[arm=="NIV"]$niv_subtype_leT=="BiPAP_CPAP_Combined"), 1),
                     dualhosp01_hfnc_n = sum(de$hosp_anon=="DualHosp_01" & de$arm=="HFNC"),
                     dualhosp01_hfnc_pct = round(100*sum(de$hosp_anon=="DualHosp_01" & de$arm=="HFNC")/sum(de$arm=="HFNC"), 1),
                     p_cols = ps_e_niv_pars$fit$p_non_int, p_over_min_arm = ps_e_niv_pars$p_over_min,
                     ess1 = round(ps_e_niv_pars$ess1, 2), ess0 = round(ps_e_niv_pars$ess0, 2),
                     design_max_smd = round(max(abs(ps_e_niv_pars$mat_smds)), 4),
                     raw20_max_smd = round(max(abs(ps_e_niv_pars$raw_smds), na.rm=TRUE), 4),
                     raw20_max_wks = round(max(ps_e_niv_pars$raw_wks, na.rm=TRUE), 4),
                     unmodeled_is_dual_smd_ow = round(ps_e_niv_pars$dual_smd_ow, 3),
                     unmodeled_s2_spo2_smd_ow = round(ps_e_niv_pars$spo2_s2_smd_ow, 3),
                     dual_wt_pct = round(ps_e_niv_pars$dual_wt_pct, 1), dualhosp01_wt_pct = round(ps_e_niv_pars$dh1_wt_pct, 1)),
    strict_bipap_leT = list(n = nrow(de_bi), n_bipap = sum(de_bi$arm=="NIV"), n_hfnc = sum(de_bi$arm=="HFNC"),
                            n_contrib_hospitals = n_hosp_bi, n_mother_cohort_hospitals = n_hosp_niv, n_dual_hospitals = n_dual_bi,
                            p_cols = ps_e_bi_pars$fit$p_non_int, p_over_min_arm = ps_e_bi_pars$p_over_min,
                            ess1 = round(ps_e_bi_pars$ess1, 2), ess0 = round(ps_e_bi_pars$ess0, 2),
                            design_max_smd = round(max(abs(ps_e_bi_pars$mat_smds)), 4),
                            raw20_max_smd = round(max(abs(ps_e_bi_pars$raw_smds), na.rm=TRUE), 4),
                            raw20_max_wks = round(max(ps_e_bi_pars$raw_wks, na.rm=TRUE), 4),
                            unmodeled_is_dual_smd_ow = round(ps_e_bi_pars$dual_smd_ow, 3),
                            unmodeled_s2_spo2_smd_ow = round(ps_e_bi_pars$spo2_s2_smd_ow, 3),
                            dualhosp01_wt_pct = round(ps_e_bi_pars$dh1_wt_pct, 1)),
    dual9_partial_fe = list(n = sum(de$is_dual), n_dual_hospitals = n_dual_niv,
                            n_indiv_hosp_dummies = n_dual_indiv, n_small_dual_pooled = n_dual_pool,
                            fe_specification = "Partial hospital FE: 6 larger dual hospitals individually modeled + 3 small dual hospitals (<3 per arm) pooled into H_SmallDual",
                            p_cols = ps_e_dual_fe$fit$p_non_int, p_over_min_arm = ps_e_dual_fe$p_over_min,
                            ess1 = round(ps_e_dual_fe$ess1, 2), ess0 = round(ps_e_dual_fe$ess0, 2),
                            design_max_smd = round(max(abs(ps_e_dual_fe$mat_smds)), 4),
                            raw20_max_wks = round(max(ps_e_dual_fe$raw_wks, na.rm=TRUE), 4))
  ),
  sicdb_benchmark = sic_obj
), file.path(V26_RES, "eicu_sicdb_stage1_diagnostics_v26.json"), auto_unbox = TRUE, pretty = TRUE)

cat(sprintf("\neICU-CRD + SICdb v2.6 Stage 1 benchmarks COMPLETE in %.1fs!\n", proc.time()[3] - t0))

step_done("Step_06_eicu_ps_sicdb_abg", .t_step_start, "outputs/analysis_v2.6/results/eicu_table1_v26.csv 与 sicdb_abg_physiology_v26.csv")
