# ==============================================================================
# Step_07_mimic_stage2_outcomes：计算 MIMIC-IV 全部主次临床结局、0-168 h 风险曲线、39 项敏感性、亚组与偏倚分析（核心大步）
#
# 【新手复现说明】
#   - 连接数据库 : PostgreSQL mimiciv（只读）+ 读 Step_03/04/05 数据
#   - 参考 SQL   : sql/03_mimic_stage2_outcomes.sql
#   - 前置步骤   : Step_04 + Step_05
#   - 对应图表   : Main Table 2 / Table 3a / Figure 2 数据 / Figure S2-S3 数据 / Table S4-S6, S9 / Table A4-A6, A8-A9
#   - 预计耗时   : 约 12-25 分钟（含多组 B=2,000 自助法，请耐心等待勿关闭窗口）
#   - 成功标志   : 72h 复合终点 OW RD +2.07 pp (-5.31 至 +9.45, P=0.583)；28 天死亡 RD +2.54 pp；配对偏移 +8.32 pp (P<0.001)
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
step_banner("Step_07_mimic_stage2_outcomes", "计算 MIMIC-IV 全部主次临床结局、0-168 h 风险曲线、39 项敏感性、亚组与偏倚分析（核心大步）", "72h 复合终点 OW RD +2.07 pp (-5.31 至 +9.45, P=0.583)；28 天死亡 RD +2.54 pp；配对偏移 +8.32 pp (P<0.001)")

# ==============================================================================
# 05_unblind_mimic_outcomes_v26.R
# Formal v2.6 Stage 2 — MIMIC-IV v3.1 Complete Unblinded Clinical & Audit Engine
#
# KEY v2.6 AUDIT CLOSURES (Addressing C1-C5, R1-M5, R3-M7, R3-m2, AUD-02..08, AUD-10):
#   1. Reads Stage 1 RDS purged of ALL post-T timestamps (queries icustays.outtime here).
#   2. Exports exact Naive vs AC-IMV 2x2 cross-tab (incl. 4 naive-only BiPAP stays with
#      >72h corroborated airway events), exact 223849 mode frequency table on discordant
#      stays, AND paired same-bootstrap RD difference (Naive - AC-IMV) + 95% CI (AUD-02).
#   3. Builds TRULY BLIND, randomized-ID, ZERO-HINT C1 Airway-Event clinician review
#      packet + sealed key with inverse-probability sampling weights in internal_physionet_only/
#      (all 33 discordant + all >2h back-dated + all +84 added + stratified concordant +/-,
#      deduplicated by hadm_id).
#   4. Exports exact observation-state table (Failed / Discharged Alive / In-Hospital
#      Observable) across 0-168 h (AUD-05) plus explicit 72-168 h incremental rows.
#   5. Reports BOTH live discharge definitions with fresh B=2,000 CIs (Index-Admission Live
#      Discharge vs Discharged Alive & Alive at Day 28) + date-only dod precision bounds (AUD-06).
#   6. Adds VFD-28 sensitivity excluding non-ventilated tracheostomy spans (AUD-07) and splits
#      first-24h delivered support into initiation, pre-crossover, and full 24-h windows (R3-m2).
#   7. Renames DR-AIPW -> Augmented Overlap-Weighting (AOW) Sensitivity Analysis (R1-M5) and
#      directly evaluates CPAP propensity support on the BiPAP-vs-HFNC ATO target (R3-M7).
#   8. Completes 2x2 AUD-03 matrix (S10a, S10b lam=0.003, S10b2 lam=0.005, S10c Naive588 lam=0.005)
#      and adds AUD-08 B=2,000 sensitivity S11_SameSpecimen_PF_Only (rebuilding SOFA resp).
#   9. Unified B = 2,000 everywhere; ZERO Pre-Reg overclaims; ZERO raw IDs exported.
# ==============================================================================

.scr_dir <- LIB_DIR
source(file.path(LIB_DIR, "00_common_v26.R"))
setDTthreads(4L)
t0 <- proc.time()[3]
set.seed(20261221L)

cat("========================================================================\n")
cat("v2.6 STAGE 2 — MIMIC-IV v3.1 COMPLETE CLINICAL & METHODOLOGICAL ENGINE\n")
cat("========================================================================\n\n")

s1 <- readRDS(file.path(V26_DATA, "mimic_stage1_v26.rds"))
nf <- readRDS(file.path(V26_DATA, "mimic_note_flags_v26.rds"))
stopifnot(isTRUE(s1$outcome_isolated), isTRUE(s1$postT_purged))

d_delay      <- copy(s1$d_delay_clean)
d_bi         <- copy(s1$d_bipap_primary)
d_niv        <- copy(s1$d_niv_secondary)
d_str        <- copy(s1$d_bipap_strict)
d_periph_670 <- copy(s1$d_bipap_periph_ven_670)
d_legacy_672 <- copy(s1$d_bipap_legacy_v23_672)
d_unconf     <- copy(s1$d_unconf_s4_det)

if (!("in_v21_primary" %in% names(d_bi)) || anyNA(d_bi$in_v21_primary) || sum(d_bi$in_v21_primary) != 588L || nrow(d_bi) != 671L || any(d_bi$arm_detail[!d_bi$in_v21_primary] != "BiPAP")) {
  stop("Full historical report and 208-case C1 design require audited v2.1 membership (588 legacy + 83 newly added BiPAP). Regenerate Stage 1 with history.")
}
has_v21 <- TRUE
stopifnot(identical(d_bi$ow_v2, s1$ps_bipap$w), identical(d_niv$ow_v2, s1$ps_niv$w),
          !anyDuplicated(d_bi$hadm_id))
cat(sprintf("Loaded v2.6 Stage 1 MIMIC (postT_purged=TRUE): Full Delayed=%d | Primary BiPAP=%d (%d/%d; in_v21=%s) | Secondary NIV=%d | Strict S2=%d | PeriphVEN=%d | LegacyWideGas=%d | Unconf S4=%d\n",
            nrow(d_delay), nrow(d_bi), sum(d_bi$arm_detail=="BiPAP"), sum(d_bi$arm_detail=="HFNC"),
            if (has_v21) as.character(sum(d_bi$in_v21_primary, na.rm = TRUE)) else "NA(standalone)",
            nrow(d_niv), nrow(d_str), nrow(d_periph_670), nrow(d_legacy_672), nrow(d_unconf)))

# ------------------------------------------------------------------------------
# STEP 1: Extract Outcomes, VFD-28 Vent Duration, Delivered Support & P1 Corroboration
# ------------------------------------------------------------------------------
cat("\n[1/8] Extracting post-T outcomes, 7d/hospital reintubation, VFD-28, crossover & delivered settings...\n")
con <- connect_pg_ro("mimic", enable_nestloop = TRUE)
on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)

ref_meta <- unique(rbindlist(list(
  d_delay[,  .(stay_id, hadm_id, arm, arm_detail, E_true, C_sym, T_conf)],
  d_str[!stay_id %in% d_delay$stay_id, .(stay_id, hadm_id, arm, arm_detail, E_true, C_sym, T_conf)],
  d_unconf[!stay_id %in% c(d_delay$stay_id, d_str$stay_id), .(stay_id, hadm_id, arm, arm_detail, E_true, C_sym, T_conf)]
)), by = "stay_id")

hids_sql <- paste(unique(ref_meta$hadm_id), collapse = ",")
adm_out <- as.data.table(dbGetQuery(con, sprintf("
  SELECT a.hadm_id, a.dischtime, a.deathtime, a.hospital_expire_flag, p.dod
  FROM mimiciv_hosp.admissions a JOIN mimiciv_hosp.patients p ON a.subject_id = p.subject_id
  WHERE a.hadm_id IN (%s)
", hids_sql)))
hadm_stays <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, hadm_id, intime, outtime FROM mimiciv_icu.icustays WHERE hadm_id IN (%s)
", hids_sql)))
hosp_sids_sql <- paste(unique(hadm_stays$stay_id), collapse = ",")

vent_out <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, starttime, endtime, ventilation_status
  FROM mimiciv_derived.ventilation
  WHERE stay_id IN (%s) AND ventilation_status IN ('InvasiveVent', 'Tracheostomy', 'NonInvasiveVent', 'HFNC')
", hosp_sids_sql)))
proc_out <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, starttime, endtime, itemid
  FROM mimiciv_icu.procedureevents
  WHERE stay_id IN (%s) AND itemid IN (224385, 225792, 225448, 226237, 225794)
", hosp_sids_sql)))
ce_out <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, charttime, itemid, TRIM(value) AS val, valuenum
  FROM mimiciv_icu.chartevents
  WHERE stay_id IN (%s)
    AND itemid IN (226732, 220339, 223848, 223849, 224684, 224685, 224695, 224701,
                   227579, 227580, 227582, 223834, 223835)
", hosp_sids_sql)))
inp_rsi <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, starttime, itemid FROM mimiciv_icu.inputevents
  WHERE stay_id IN (%s) AND itemid IN (221555, 221712, 222062, 222168, 229233)
", hosp_sids_sql)))
emar_rsi <- as.data.table(dbGetQuery(con, sprintf("
  SELECT hadm_id, charttime, TRIM(medication) AS med FROM mimiciv_hosp.emar
  WHERE hadm_id IN (%s)
    AND medication ~* 'etomidate|succinylcholine|rocuronium|vecuronium|cisatracurium|atracurium|ketamine|propofol'
", hids_sql)))
disch_all <- as.data.table(dbGetQuery(con, sprintf("
  SELECT hadm_id, text FROM mimiciv_note.discharge WHERE hadm_id IN (%s)
", hids_sql)))[, .(text = paste(text, collapse = "\n")), by = hadm_id]
dbDisconnect(con)

stays_by_h <- split(hadm_stays, hadm_stays$hadm_id)
vent_by_h  <- split(merge(vent_out, hadm_stays[, .(stay_id, hadm_id)], by = "stay_id"),
                    merge(vent_out, hadm_stays[, .(stay_id, hadm_id)], by = "stay_id")$hadm_id)
proc_by_h  <- split(merge(proc_out, hadm_stays[, .(stay_id, hadm_id)], by = "stay_id"),
                    merge(proc_out, hadm_stays[, .(stay_id, hadm_id)], by = "stay_id")$hadm_id)
ce_by_h    <- split(merge(ce_out,   hadm_stays[, .(stay_id, hadm_id)], by = "stay_id"),
                    merge(ce_out,   hadm_stays[, .(stay_id, hadm_id)], by = "stay_id")$hadm_id)
inp_by_h   <- split(merge(inp_rsi,  hadm_stays[, .(stay_id, hadm_id)], by = "stay_id"),
                    merge(inp_rsi,  hadm_stays[, .(stay_id, hadm_id)], by = "stay_id")$hadm_id)
emar_by_h  <- split(emar_rsi, emar_rsi$hadm_id)
note_by_h  <- setNames(disch_all$text, as.character(disch_all$hadm_id))
setkey(adm_out, hadm_id)
prim_sids  <- d_bi$stay_id

# Helper to merge overlapping time intervals [st, en] and compute total hours
calc_union_hours <- function(sts, ens, win_lo, win_hi) {
  s <- pmax(as.numeric(sts), as.numeric(win_lo))
  e <- pmin(as.numeric(ens), as.numeric(win_hi))
  ok <- is.finite(s) & is.finite(e) & (e > s)
  if (!any(ok)) return(0.0)
  s <- s[ok]; e <- e[ok]; ord <- order(s); s <- s[ord]; e <- e[ord]
  cs <- s[1L]; ce <- e[1L]; tot <- 0.0
  if (length(s) > 1L) {
    for (k in 2L:length(s)) {
      if (s[k] <= ce) { if (e[k] > ce) ce <- e[k] }
      else { tot <- tot + (ce - cs); cs <- s[k]; ce <- e[k] }
    }
  }
  (tot + (ce - cs)) / 3600.0
}

out_rows <- vector("list", nrow(ref_meta))
p1_corrob_rows <- list()
misclass_rows  <- list()
disc_mode_rows <- list()
c1_ev_list     <- list()
c1_meta_list   <- list()
strict_dose_rows <- list()
at_T_rows        <- list()
hfnc_cross_rows  <- list()
loc_rows         <- list()
setkey(hadm_stays, stay_id)

for (i in seq_len(nrow(ref_meta))) {
  r0 <- ref_meta[i]; sid <- r0$stay_id; hid <- r0$hadm_id; hid_c <- as.character(hid)
  T0 <- r0$T_conf; tz <- attr(T0, "tzone")
  ao <- adm_out[J(hid)]
  idx_outtime <- hadm_stays[J(sid)]$outtime[1L]

  dt_death <- ao$deathtime[1L]; dod_val <- ao$dod[1L]
  hosp_exp <- as.integer(!is.na(ao$hospital_expire_flag[1L]) && ao$hospital_expire_flag[1L] == 1L)
  death_date_only <- (is.na(dt_death) && !is.na(dod_val))
  dod_day_diff <- if (death_date_only) as.numeric(as.Date(dod_val) - as.Date(T0)) else NA_real_
  hrs_death <- if (!is.na(dt_death)) as.numeric(difftime(dt_death, T0, units = "hours")) else if (!is.na(dod_val)) {
    dd <- as.numeric(as.Date(dod_val) - as.Date(T0)); if (dd <= 0) 12.0 else dd * 24.0
  } else Inf
  # Exact lower (00:00 of dod) & upper (23:59:59 of dod) bounds for date-only dod sensitivity (AUD-06)
  hrs_death_lo <- if (!is.na(dt_death)) hrs_death else if (!is.na(dod_val)) {
    t_lo <- as.POSIXct(paste0(as.character(as.Date(dod_val)), " 00:00:00"), tz = tz)
    max(0.01, as.numeric(difftime(t_lo, T0, units = "hours")))
  } else Inf
  hrs_death_hi <- if (!is.na(dt_death)) hrs_death else if (!is.na(dod_val)) {
    t_hi <- as.POSIXct(paste0(as.character(as.Date(dod_val)), " 23:59:59"), tz = tz)
    max(0.01, as.numeric(difftime(t_hi, T0, units = "hours")))
  } else Inf

  death_72h <- as.integer(hrs_death > 0 & hrs_death <= 72.0)
  death_7d  <- as.integer(hrs_death > 0 & hrs_death <= 168.0)
  death_28d <- as.integer(hrs_death > 0 & hrs_death <= 672.0)
  icu_los_postT_d  <- max(0, as.numeric(difftime(idx_outtime, T0, units = "days")))
  hosp_los_postT_d <- if (!is.na(ao$dischtime[1L])) max(0, as.numeric(difftime(ao$dischtime[1L], T0, units = "days"))) else NA_real_

  sh <- stays_by_h[[hid_c]]; vh <- vent_by_h[[hid_c]]; ph <- proc_by_h[[hid_c]]; ch <- ce_by_h[[hid_c]]

  # Extract hard invasive airway / procedure / controlled-mode timestamps (> T0) for AC-IMV corroboration
  p1_proc_t <- if (!is.null(ph)) ph[itemid %in% c(224385L, 225792L) & starttime > T0, starttime] else as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
  tr_t_vec  <- c(
    if (!is.null(ph)) ph[itemid %in% c(225448L, 226237L) & starttime > T0, starttime] else as.POSIXct(numeric(0), origin="1970-01-01", tz=tz),
    if (!is.null(vh)) vh[ventilation_status == "Tracheostomy" & starttime > T0, starttime] else as.POSIXct(numeric(0), origin="1970-01-01", tz=tz),
    if (!is.null(ch)) ch[itemid == 226732L & val %in% c("Tracheostomy tube", "Trach mask") & charttime > T0, charttime] else as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
  )
  ett_all_t <- if (!is.null(ch)) ch[itemid == 226732L & val %in% c("Endotracheal tube", "Tracheostomy tube") & charttime > T0, charttime] else as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
  niv_mask_t <- if (!is.null(ch)) ch[itemid == 226732L & val %in% c("Bipap mask", "CPAP mask") & charttime > (T0 - 7200), charttime] else as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
  ctrl_raw_t <- if (!is.null(ch)) ch[itemid == 223849L & is_controlled_invasive_mode(val) & charttime > T0, charttime] else as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
  ctrl_clean_t <- if (length(ctrl_raw_t) > 0L) {
    ctrl_raw_t[vapply(ctrl_raw_t, function(ct) {
      has_niv1 <- length(niv_mask_t) > 0L && any(abs(as.numeric(difftime(niv_mask_t, ct, units = "secs"))) <= 3600)
      has_ett1 <- length(ett_all_t)  > 0L && any(abs(as.numeric(difftime(ett_all_t,  ct, units = "secs"))) <= 3600)
      !(has_niv1 && !has_ett1)
    }, logical(1L))]
  } else as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)

  # All hard invasive corroboration points (> T0)
  ac_points_t        <- c(p1_proc_t, tr_t_vec, ett_all_t, ctrl_clean_t)
  ac_points_nomask_t <- c(p1_proc_t, tr_t_vec, ett_all_t, ctrl_raw_t)
  ac_points_nomode_t <- c(p1_proc_t, tr_t_vec, ett_all_t)

  # Stepwise P1 rule helper (C04): isolates each sequential step from Naive -> AC-IMV P1!
  eval_p1_step <- function(corrob_pts, trim_start = TRUE, allow_spanning = TRUE) {
    vt <- as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
    if (!is.null(vh)) {
      iv_s <- if (allow_spanning) vh[ventilation_status == "InvasiveVent" & endtime > T0]
              else vh[ventilation_status == "InvasiveVent" & starttime > T0]
      if (nrow(iv_s) > 0L) {
        if (is.null(corrob_pts)) {
          vt <- iv_s$starttime
        } else if (length(corrob_pts) > 0L) {
          for (kk in seq_len(nrow(iv_s))) {
            sk <- iv_s$starttime[kk]; ek <- iv_s$endtime[kk]
            hk <- corrob_pts[corrob_pts >= (sk - 6*3600) & corrob_pts <= (ek + 2*3600)]
            if (length(hk) > 0L) {
              tp <- if (trim_start) max(sk, min(hk)) else sk
              if (tp > T0) vt <- c(vt, tp)
            }
          }
        }
      }
    }
    all_t <- c(p1_proc_t, tr_t_vec, vt)
    if (length(all_t) > 0L) as.numeric(difftime(min(all_t), T0, units = "hours")) else Inf
  }
  hrs_step2_ev_nomask <- eval_p1_step(ac_points_nomask_t, trim_start = FALSE, allow_spanning = FALSE)
  hrs_step3_mask      <- eval_p1_step(ac_points_t,        trim_start = FALSE, allow_spanning = FALSE)
  hrs_step4_trim      <- eval_p1_step(ac_points_t,        trim_start = TRUE,  allow_spanning = FALSE)
  hrs_step7_nomode    <- eval_p1_step(ac_points_nomode_t, trim_start = TRUE,  allow_spanning = TRUE)
  hrs_step8_nomask_p1 <- eval_p1_step(ac_points_nomask_t, trim_start = TRUE,  allow_spanning = TRUE)
  p1_proc4_t          <- if (!is.null(ph)) ph[itemid %in% c(224385L, 225792L, 225448L, 226237L) & starttime > T0, starttime] else as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
  hrs_step9_proc_only <- if (length(p1_proc4_t) > 0L) as.numeric(difftime(min(p1_proc4_t), T0, units = "hours")) else Inf

  # Corroborate & trim every post-T mimiciv_derived.ventilation 'InvasiveVent' segment!
  # Track BOTH standard vfd_st/vfd_en (incl. Tracheostomy spans) AND vfd_notr_st/vfd_notr_en (AC-IMV spans only, AUD-07)!
  p1_ac_vent_t <- as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
  vfd_st <- as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
  vfd_en <- as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
  vfd_notr_st <- as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
  vfd_notr_en <- as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
  if (!is.null(vh)) {
    tr_segs <- vh[ventilation_status == "Tracheostomy" & endtime > T0 & starttime < (T0 + 28*86400)]
    if (nrow(tr_segs) > 0L) { vfd_st <- c(vfd_st, tr_segs$starttime); vfd_en <- c(vfd_en, tr_segs$endtime) }
    iv_segs <- vh[ventilation_status == "InvasiveVent" & endtime > T0]
    if (nrow(iv_segs) > 0L && length(ac_points_t) > 0L) {
      for (k in seq_len(nrow(iv_segs))) {
        st_k <- iv_segs$starttime[k]; en_k <- iv_segs$endtime[k]
        hits_k <- ac_points_t[ac_points_t >= (st_k - 6*3600) & ac_points_t <= (en_k + 2*3600)]
        if (length(hits_k) > 0L) {
          t_first_ac <- min(hits_k)
          t_p1_seg   <- max(st_k, t_first_ac)
          if (t_p1_seg > T0) p1_ac_vent_t <- c(p1_ac_vent_t, t_p1_seg)
          st_vfd <- max(st_k, t_first_ac - 1800)
          if (st_vfd < (T0 + 28*86400) && en_k > T0 && en_k > st_vfd) {
            vfd_st <- c(vfd_st, st_vfd); vfd_en <- c(vfd_en, en_k)
            vfd_notr_st <- c(vfd_notr_st, st_vfd); vfd_notr_en <- c(vfd_notr_en, en_k)
          }
        }
      }
    }
  }

  # Unified 28-Day Competing-Risk Free-Days (VFD-28, VFD-28 excl. non-vent trach, IFD-28 across ALL hosp ICU stays, HFD-28)
  inv_vent_h_28d      <- if (length(vfd_st) > 0L)      calc_union_hours(vfd_st, vfd_en, T0, T0 + 28*86400) else 0.0
  inv_vent_notr_h_28d <- if (length(vfd_notr_st) > 0L) calc_union_hours(vfd_notr_st, vfd_notr_en, T0, T0 + 28*86400) else 0.0
  icu_all_h_28d       <- if (!is.null(sh) && nrow(sh) > 0L) calc_union_hours(sh$intime, sh$outtime, T0, T0 + 28*86400) else min(28*24, icu_los_postT_d * 24)
  vfd_28         <- if (death_28d == 1L) 0.0 else max(0.0, 28.0 - inv_vent_h_28d / 24.0)
  vfd_28_no_trach <- if (death_28d == 1L) 0.0 else max(0.0, 28.0 - inv_vent_notr_h_28d / 24.0)
  ifd_28         <- if (death_28d == 1L) 0.0 else max(0.0, 28.0 - icu_all_h_28d / 24.0)
  hfd_28         <- if (death_28d == 1L || is.na(hosp_los_postT_d)) 0.0 else max(0.0, 28.0 - min(28.0, hosp_los_postT_d))

  # AUD-06: Report BOTH discharge definitions cleanly with distinct names & fresh B=2,000 CIs!
  live_disch_index_14d   <- as.integer(hosp_exp == 0L && !is.na(hosp_los_postT_d) && hosp_los_postT_d <= 14.0)
  live_disch_index_28d   <- as.integer(hosp_exp == 0L && !is.na(hosp_los_postT_d) && hosp_los_postT_d <= 28.0)
  live_disch_alive28_14d <- as.integer(death_28d == 0L && hosp_exp == 0L && !is.na(hosp_los_postT_d) && hosp_los_postT_d <= 14.0)
  live_disch_alive28_28d <- as.integer(death_28d == 0L && hosp_exp == 0L && !is.na(hosp_los_postT_d) && hosp_los_postT_d <= 28.0)

  # Tiered Airway-Corroborated Reintubation / Tracheostomy (> T0)
  p1_t_vec <- c(p1_proc_t, p1_ac_vent_t)
  t_p1 <- if (length(p1_t_vec)) min(p1_t_vec) else as.POSIXct(NA, tz=tz)
  t_tr <- if (length(tr_t_vec)) min(tr_t_vec) else as.POSIXct(NA, tz=tz)
  hrs_p1 <- if (!is.na(t_p1)) as.numeric(difftime(t_p1, T0, units = "hours")) else Inf
  hrs_tr <- if (!is.na(t_tr)) as.numeric(difftime(t_tr, T0, units = "hours")) else Inf

  # Also compute NAIVE (uncorroborated mimiciv_derived.ventilation) P1 for methodological audit S10a!
  p1_vent_naive_t <- if (!is.null(vh)) vh[ventilation_status == "InvasiveVent" & starttime > T0, starttime] else as.POSIXct(numeric(0), origin="1970-01-01", tz=tz)
  p1_naive_vec <- c(p1_proc_t, p1_vent_naive_t, tr_t_vec)
  hrs_reint_naive <- if (length(p1_naive_vec)) as.numeric(difftime(min(p1_naive_vec), T0, units = "hours")) else Inf
  reint_72h_naive <- as.integer(hrs_reint_naive > 0 & hrs_reint_naive <= 72.0)
  fail_72h_naive  <- as.integer(reint_72h_naive == 1L | death_72h == 1L)

  t_p2 <- as.POSIXct(NA, tz=tz); t_p3 <- as.POSIXct(NA, tz=tz)
  if (!is.null(ch)) {
    ett_post <- sort(unique(ch[itemid == 226732L & val == "Endotracheal tube" & charttime > T0, charttime]))
    if (length(ett_post) > 0L) {
      inv_set_t <- ch[charttime > (T0 - 1800) & (
        (itemid == 223849L & !is.na(val) & !grepl("CPAP/PSV|NIV|BiPAP|Standby|APRV/BiLevel", val, ignore.case = TRUE)) |
        (itemid == 223848L & !is.na(val) & !grepl("BiPAP|CPAP|Other", val, ignore.case = TRUE)) |
        (itemid %in% c(224684L, 224685L) & !is.na(valuenum) & valuenum >= 150 & valuenum <= 1500) |
        (itemid == 224695L & !is.na(valuenum) & valuenum >= 8 & valuenum <= 80)
      ), charttime]
      niv_hf_t <- ch[itemid == 226732L & val %in% c("Bipap mask", "CPAP mask", "High flow nasal cannula") & charttime > T0, charttime]
      p2_hits <- ett_post[vapply(ett_post, function(et) {
        any(abs(as.numeric(difftime(inv_set_t, et, units="mins"))) <= 30.0) &&
          !any(abs(as.numeric(difftime(niv_hf_t, et, units="mins"))) <= 5.0)
      }, logical(1L))]
      if (length(p2_hits)) t_p2 <- min(p2_hits)
      p3_hits <- ett_post[ett_post <= (T0 + 72*3600)]
      if (length(p3_hits)) t_p3 <- min(p3_hits)
    }
  }
  hrs_p2 <- if (!is.na(t_p2)) as.numeric(difftime(t_p2, T0, units = "hours")) else Inf
  hrs_p3 <- if (!is.na(t_p3)) as.numeric(difftime(t_p3, T0, units = "hours")) else Inf

  hrs_reint_p1   <- min(hrs_p1, hrs_tr)
  hrs_reint_prim <- min(hrs_p1, hrs_p2, hrs_tr)
  reint_p1_72h   <- as.integer(hrs_reint_p1 > 0 & hrs_reint_p1 <= 72.0)
  reint_prim_72h <- as.integer(hrs_reint_prim > 0 & hrs_reint_prim <= 72.0)
  reint_72_168h  <- as.integer(hrs_reint_prim > 72.0 & hrs_reint_prim <= 168.0)
  reint_7d       <- as.integer(hrs_reint_prim > 0 & hrs_reint_prim <= 168.0)
  reint_ever     <- as.integer(is.finite(hrs_reint_prim) & hrs_reint_prim > 0)
  reint_after72h <- as.integer(is.finite(hrs_reint_prim) & hrs_reint_prim > 72.0)
  trach_72h      <- as.integer(hrs_tr > 0 & hrs_tr <= 72.0)
  has_p3_only_72h <- as.integer(reint_prim_72h == 0L & hrs_p3 > 0 & hrs_p3 <= 72.0)

  # C05 UPGRADE: Collect COMPLETE E_true -> index discharge structured evidence for C1 long timeline (ZERO truncation!)
  if (sid %in% prim_sids) {
    exit_t <- if (!is.na(ao$dischtime[1L])) max(ao$dischtime[1L], T0) else max(idx_outtime, T0)
    c1_meta_list[[as.character(sid)]] <- data.table(stay_id = sid, hadm_id = hid, E = r0$E_true, T = T0, exit = exit_t)
    ev_parts <- list()
    if (!is.null(ch)) {
      c_all <- ch[charttime >= r0$E_true & charttime <= exit_t]
      if (nrow(c_all) > 0L) {
        c_lbl <- c_all[itemid %in% c(226732L, 223849L, 223848L) & !is.na(val) & nzchar(val),
                       .(stay_id = sid, t = charttime,
                         kind = fifelse(itemid==226732L, "O2_Device_226732",
                                fifelse(itemid==223849L, "Vent_Mode_223849", "Vent_Type_223848")),
                         value = val)]
        c_num <- c_all[itemid %in% c(227580L, 227579L, 220339L, 224701L, 224695L, 224684L, 224685L, 223834L, 223835L) & !is.na(valuenum),
                       .(stay_id = sid, t = charttime,
                         kind = fifelse(itemid==227580L, "IPAP_227580",
                                fifelse(itemid==227579L, "EPAP_227579",
                                fifelse(itemid==220339L, "PEEP_220339",
                                fifelse(itemid==224701L, "PSV_224701",
                                fifelse(itemid==224695L, "PIP_224695",
                                fifelse(itemid==224684L, "TidalVol_Set_224684",
                                fifelse(itemid==224685L, "TidalVol_Obs_224685",
                                fifelse(itemid==223834L, "O2_Flow_223834", "FiO2_223835")))))))),
                         value = as.character(round(valuenum, 2)))]
        if (nrow(c_lbl) > 0L) ev_parts[[length(ev_parts)+1L]] <- c_lbl
        if (nrow(c_num) > 0L) ev_parts[[length(ev_parts)+1L]] <- c_num
      }
    }
    if (!is.null(sh) && nrow(sh) > 0L) {
      s_in  <- sh[intime  >= r0$E_true & intime  <= exit_t, .(stay_id = sid, t = intime,  kind = "ICU_Stay_In",  value = ifelse(stay_id == sid, "index_icu", "readmit_icu"))]
      s_out <- sh[outtime >= r0$E_true & outtime <= exit_t, .(stay_id = sid, t = outtime, kind = "ICU_Stay_Out", value = ifelse(stay_id == sid, "index_icu", "readmit_icu"))]
      if (nrow(s_in)  > 0L) ev_parts[[length(ev_parts)+1L]] <- s_in
      if (nrow(s_out) > 0L) ev_parts[[length(ev_parts)+1L]] <- s_out
    }
    if (!is.null(ph)) {
      p_all <- ph[itemid %in% c(224385L, 225792L, 225448L, 226237L, 225794L) & starttime >= r0$E_true & starttime <= exit_t]
      if (nrow(p_all) > 0L) {
        ev_parts[[length(ev_parts)+1L]] <- p_all[, .(
          stay_id = sid, t = starttime, kind = "ProcedureEvent",
          value = fifelse(itemid==224385L, "Intubation_224385",
                  fifelse(itemid==225792L, "InvasiveVent_225792",
                  fifelse(itemid==225794L, "NonInvasiveVent_225794",
                  fifelse(itemid==225448L, "Trach_Perc_225448", "Trach_Open_226237"))))
        )]
      }
    }
    ih <- inp_by_h[[hid_c]]; eh <- emar_by_h[[hid_c]]
    if (!is.null(ih)) {
      i_sub <- ih[starttime >= r0$E_true & starttime <= exit_t]
      if (nrow(i_sub) > 0L) ev_parts[[length(ev_parts)+1L]] <- i_sub[, .(stay_id = sid, t = starttime, kind = "ICU_Sed_NMB_Input", value = paste0("itemid_", itemid))]
    }
    if (!is.null(eh)) {
      e_sub <- eh[charttime >= r0$E_true & charttime <= exit_t]
      if (nrow(e_sub) > 0L) ev_parts[[length(ev_parts)+1L]] <- e_sub[, .(stay_id = sid, t = charttime, kind = "eMAR_Sed_NMB", value = med)]
    }
    if (length(ev_parts) > 0L) c1_ev_list[[as.character(sid)]] <- rbindlist(ev_parts, use.names = TRUE)
  }

  # Record naive derived.ventilation misclassification audit strictly on Primary cohort (d_bi)
  backdated_gt2h_flag <- FALSE
  if (sid %in% prim_sids && reint_72h_naive == 1L) {
    t_nv <- min(p1_naive_vec)
    modes_nv <- if (!is.null(ch)) ch[itemid == 223849L & abs(as.numeric(difftime(charttime, t_nv, units="hours"))) <= 2.0, unique(val)] else character(0)
    devs_nv  <- if (!is.null(ch)) ch[itemid == 226732L & abs(as.numeric(difftime(charttime, t_nv, units="hours"))) <= 2.0, unique(val)] else character(0)
    is_ph    <- (reint_prim_72h == 0L)
    sh_h     <- if (!is_ph) hrs_reint_prim - hrs_reint_naive else NA_real_
    backdated_gt2h_flag <- (!is_ph && is.finite(sh_h) && sh_h > 2.0)
    misclass_rows[[length(misclass_rows)+1L]] <- data.table(
      arm_detail = r0$arm_detail, is_phantom_72h = is_ph,
      later_acimv_gt72h = (is_ph && reint_after72h == 1L),
      backdated_gt2h = backdated_gt2h_flag,
      shift_h = sh_h, naive_0_6h = (hrs_reint_naive <= 6.0), ac_0_6h = (reint_prim_72h == 1L && hrs_reint_prim <= 6.0),
      has_nonctrl_regex = any(grepl(NON_CTRL_VENT_MODE_REGEX, modes_nv, perl = TRUE)),
      has_literal_cpap_psv = any(modes_nv == "CPAP/PSV"),
      has_niv_mask = any(devs_nv %in% c("Bipap mask", "CPAP mask")),
      death_28d = death_28d
    )
    if (is_ph) {
      m_lbls <- if (length(modes_nv) > 0L) modes_nv else "[No 223849 within +/-2h]"
      for (ml in m_lbls) {
        disc_mode_rows[[length(disc_mode_rows) + 1L]] <- data.table(
          arm_detail = r0$arm_detail, mode_223849 = ml,
          has_niv_mask = any(devs_nv %in% c("Bipap mask", "CPAP mask")),
          later_acimv_gt72h = (reint_after72h == 1L)
        )
      }
    }
  }

  # P1 multi-source corroboration audit STRICTLY on Primary cohort (d_bi) 72h P1 reintubations!
  if (sid %in% prim_sids && reint_p1_72h == 1L) {
    t_ev <- if (hrs_p1 <= hrs_tr) t_p1 else t_tr
    has_proc_6h <- any(abs(as.numeric(difftime(p1_proc_t, t_ev, units="hours"))) <= 6.0)
    has_vent_6h <- any(abs(as.numeric(difftime(p1_ac_vent_t, t_ev, units="hours"))) <= 6.0)
    has_ett_6h  <- length(ett_all_t) > 0L && any(abs(as.numeric(difftime(ett_all_t, t_ev, units="hours"))) <= 6.0)
    ih <- inp_by_h[[hid_c]]; eh <- emar_by_h[[hid_c]]
    has_rsi_2h <- (!is.null(ih) && any(abs(as.numeric(difftime(ih$starttime, t_ev, units="hours"))) <= 2.0)) ||
                  (!is.null(eh) && any(abs(as.numeric(difftime(eh$charttime, t_ev, units="hours"))) <= 2.0))
    nt <- unname(note_by_h[hid_c]); has_nt <- length(nt) == 1L && !is.na(nt) && nzchar(nt)
    nt_reint <- has_nt && grepl("(?i)\\b(re-?intubat\\w*|reintubat\\w*|intubated (again|a second)|required (repeat |emergent )?intubation|tracheostom\\w*)\\b", nt, perl = TRUE)
    p1_corrob_rows[[length(p1_corrob_rows)+1L]] <- data.table(
      arm_detail = r0$arm_detail, has_proc = has_proc_6h, has_vent = has_vent_6h,
      has_ett = has_ett_6h, has_rsi_2h = has_rsi_2h, has_note = has_nt, note_reint = nt_reint,
      n_struct_sources = as.integer(has_proc_6h) + as.integer(has_vent_6h) + as.integer(has_ett_6h)
    )
  }

  hrs_fail_prim <- min(hrs_reint_prim, hrs_death)
  fail_72h_prim <- as.integer(reint_prim_72h == 1L | death_72h == 1L)
  fail_72_168h  <- as.integer(hrs_fail_prim > 72.0 & hrs_fail_prim <= 168.0)
  fail_7d       <- as.integer(reint_7d == 1L | death_7d == 1L)
  fail_72h_p1   <- as.integer(reint_p1_72h == 1L | death_72h == 1L)
  fail_72h_p3all <- as.integer(reint_prim_72h == 1L | has_p3_only_72h == 1L | death_72h == 1L)
  death_wo_reint_72h <- as.integer(reint_prim_72h == 0L & death_72h == 1L)

  # Detailed crossover breakdown prior to failure (R1-M3): HFNC->BiPAP vs HFNC->CPAP vs BiPAP->HFNC!
  t_cross <- Inf; cross_target <- "None"
  if (!is.null(ch)) {
    end_w <- min(72.0, hrs_fail_prim)
    if (r0$arm == "NIV") {
      cr_r <- ch[itemid == 226732L & val == "High flow nasal cannula" & charttime > T0 & charttime <= (T0 + end_w*3600)]
      if (nrow(cr_r) > 0L) { t_cross <- as.numeric(difftime(min(cr_r$charttime), T0, units="hours")); cross_target <- "HFNC" }
    } else {
      cr_r <- ch[itemid == 226732L & val %in% c("Bipap mask", "CPAP mask") & charttime > T0 & charttime <= (T0 + end_w*3600)][order(charttime)]
      if (nrow(cr_r) > 0L) {
        t_cross <- as.numeric(difftime(cr_r$charttime[1L], T0, units="hours"))
        cross_target <- if (cr_r$val[1L] == "Bipap mask") "BiPAP" else "CPAP"
      }
    }
  }
  crossover_72h <- as.integer(is.finite(t_cross) && t_cross > 0 && t_cross <= 72.0)

  # C06 / V07: Exact 4-State Location Partition across ALL ICU Stays of the Index Admission (0, 6, 24, 48, 72, 120, 168 h)!
  if (sid %in% prim_sids) {
    obs_hrs_v <- c(0, 6, 24, 48, 72, 120, 168)
    for (hh in obs_hrs_v) {
      th <- T0 + hh * 3600
      st_lbl <- if (hrs_fail_prim > 0 && hrs_fail_prim <= hh) {
        if (hrs_reint_prim <= hrs_death) "1_Failed_Airway" else "2_Failed_DeathNoReint"
      } else if (hosp_exp == 0L && !is.na(ao$dischtime[1L]) && ao$dischtime[1L] <= th) {
        "5_Discharged_Alive"
      } else if (!is.null(sh) && nrow(sh) > 0L && any(sh$intime <= th & sh$outtime > th)) {
        "3_In_Any_ICU"
      } else {
        "4_In_Hospital_Outside_ICU"
      }
      loc_rows[[length(loc_rows) + 1L]] <- data.table(stay_id = sid, arm_detail = r0$arm_detail, hour = hh, state = st_lbl)
    }
  }

  # F4 / C03 STRICT Delivered Support Audit: [T0, min(T0+2h/24h, t_cross, t_fail, disch)] with STRICT < competing-event timestamp!
  # Enforces per-stay monotonicity (2h subset of 24h) and tracks Dedicated NIV, ICU-Ventilator NIV, Strong-Sync (Mask+Drager+CPAP/PSV+PEEP+PSV), and HFNC!
  if (sid %in% prim_sids) {
    hrs_disch <- if (!is.na(ao$dischtime[1L])) max(0, as.numeric(difftime(ao$dischtime[1L], T0, units = "hours"))) else Inf
    end_strict_h <- min(hrs_fail_prim, t_cross, hrs_disch)
    lim_strict_sec <- if (is.finite(end_strict_h)) round(end_strict_h * 3600) else Inf
    fail_lt15m    <- (is.finite(hrs_fail_prim) && hrs_fail_prim < 0.25)
    cross_eq_fail <- (is.finite(t_cross) && is.finite(hrs_fail_prim) && abs(t_cross - hrs_fail_prim) < 1e-6)
    ch_sec_v <- if (!is.null(ch)) as.numeric(difftime(ch$charttime, T0, units = "secs")) else numeric(0)
    eval_strict_win <- function(max_h) {
      empty_res <- list(ded_pair = FALSE, ded_pair_mask = FALSE, icu_peep = FALSE, icu_psv = FALSE,
                        icu_pip = FALSE, icu_mode = FALSE, any_posp = FALSE,
                        strong_sync = FALSE, strong_sync_atT = FALSE,
                        hf_pair = FALSE, hf_pair_any_ge30 = FALSE, hf_pair_first_ge30 = FALSE)
      if (is.null(ch) || nrow(ch) == 0L || lim_strict_sec <= 0) return(empty_res)
      # Strictly < competing-event timestamp AND <= max_h*3600 (eliminates exact 2.0h / 24.0h tie leak!)
      cw <- ch[ch_sec_v >= 0 & ch_sec_v <= (max_h * 3600) & ch_sec_v < lim_strict_sec]
      if (nrow(cw) == 0L) return(empty_res)
      ts_dose <- cw[, {
        val1 <- function(it, lo, hi) {
          x <- unique(valuenum[itemid == it & !is.na(valuenum) & valuenum >= lo & valuenum <= hi])
          if (length(x) == 1L) x else NA_real_
        }
        good <- function(it, hi) any(itemid == it & !is.na(valuenum) & valuenum > 0 & valuenum <= hi)
        txt  <- function(it) unique(val[itemid == it & !is.na(val) & nzchar(val)])
        dev <- txt(226732L); typ <- txt(223848L); mod <- txt(223849L)
        ip <- val1(227580L, 4, 40); ep <- val1(227579L, 2, 25); fl <- val1(223834L, 10, 80)
        bi <- (length(dev) == 1L && dev == "Bipap mask")
        hf <- (length(dev) == 1L && dev == "High flow nasal cannula")
        dr <- (length(typ) == 1L && grepl("Dr(a|ae|ä)ger", typ, ignore.case = TRUE))
        cp <- (length(mod) == 1L && mod == "CPAP/PSV")
        peep <- good(220339L, 30); psv <- good(224701L, 40); pip <- good(224695L, 80)
        pair <- (!is.na(ip) && !is.na(ep) && ip > ep)
        .(pair = pair, pair_mask = (pair && bi), peep = peep, psv = psv, pip = pip,
          has_mode = (length(mod) > 0L), pos = (pair || peep || psv || pip),
          strong_sync = (bi && dr && cp && peep && psv),
          hf_pair = (hf && !is.na(fl)), fl = fl)
      }, by = charttime][order(charttime)]
      hf_fls <- ts_dose[hf_pair == TRUE, fl]
      list(ded_pair = any(ts_dose$pair), ded_pair_mask = any(ts_dose$pair_mask),
           icu_peep = any(ts_dose$peep), icu_psv = any(ts_dose$psv),
           icu_pip = any(ts_dose$pip), icu_mode = any(ts_dose$has_mode),
           any_posp = any(ts_dose$pos),
           strong_sync = any(ts_dose$strong_sync),
           strong_sync_atT = any(ts_dose$charttime == T0 & ts_dose$strong_sync),
           hf_pair = (length(hf_fls) > 0L),
           hf_pair_any_ge30 = any(hf_fls >= 30.0),
           hf_pair_first_ge30 = if (length(hf_fls) > 0L) (hf_fls[1L] >= 30.0) else FALSE)
    }
    w2  <- eval_strict_win(2.0)
    w24 <- eval_strict_win(24.0)
    # Per-stay monotonicity guard (F4): 2-h strict window MUST be a subset of 24-h strict window!
    stopifnot(!w2$ded_pair || w24$ded_pair,
              !w2$any_posp || w24$any_posp,
              !w2$strong_sync || w24$strong_sync,
              !w2$hf_pair || w24$hf_pair)
    strict_dose_rows[[length(strict_dose_rows) + 1L]] <- data.table(
      stay_id = sid, arm_detail = r0$arm_detail,
      fail_lt15m = fail_lt15m, cross_eq_fail = cross_eq_fail,
      ded_pair_2h = w2$ded_pair, ded_pair_mask_2h = w2$ded_pair_mask, ded_pair_24h = w24$ded_pair,
      icu_peep_2h = w2$icu_peep, icu_psv_2h = w2$icu_psv, icu_pip_2h = w2$icu_pip, icu_mode_2h = w2$icu_mode,
      icu_peep_24h = w24$icu_peep, icu_psv_24h = w24$icu_psv, icu_mode_24h = w24$icu_mode,
      any_posp_2h = w2$any_posp, any_posp_24h = w24$any_posp,
      strong_sync_2h = w2$strong_sync, strong_sync_24h = w24$strong_sync, strong_sync_atT = w2$strong_sync_atT,
      hf_pair_2h = w2$hf_pair, hf_pair_any_ge30_2h = w2$hf_pair_any_ge30,
      hf_pair_first_ge30_2h = w2$hf_pair_first_ge30, hf_pair_24h = w24$hf_pair
    )
    # R2-M2: Exact T=0 same-second support audit (strictly sec == 0, pre-event)
    w0_t <- eval_strict_win(0.0)
    at_T_rows[[length(at_T_rows) + 1L]] <- data.table(
      stay_id = sid, arm_detail = r0$arm_detail,
      paired_atT = w0_t$ded_pair, strong_sync_atT = w0_t$strong_sync,
      paired_or_sync_atT = (w0_t$ded_pair || w0_t$strong_sync),
      hf_flow_atT = w0_t$hf_pair, hf_ge30_atT = w0_t$hf_pair_any_ge30
    )
    # R2-M2: HFNC competing paired-pressure (IPAP>EPAP within 15 min, no non-NIV mask conflict) strictly before label crossover/failure/discharge
    if (r0$arm_detail == "HFNC") {
      early_pair_sec <- Inf
      if (!is.null(ch) && nrow(ch) > 0L && lim_strict_sec > 0) {
        vhf <- ch[ch_sec_v >= 0 & ch_sec_v <= 72*3600 & ch_sec_v < lim_strict_sec & itemid %in% c(226732L, 227579L, 227580L)]
        if (nrow(vhf) > 0L) {
          vhf[, sec := round(as.numeric(difftime(charttime, T0, units = "secs")))]
          setorder(vhf, sec, itemid, valuenum)
          tp_u <- unique(vhf[sec > 0 & itemid %in% c(227579L, 227580L) & !is.na(valuenum) & valuenum > 0, sec])
          for (tt in tp_u) {
            wb <- vhf[sec >= (tt - 900) & sec <= tt]
            if (any(wb[itemid == 226732L & !is.na(val), !(val %in% c("Bipap mask", "CPAP mask"))])) next
            ip_w <- wb[itemid == 227580L & !is.na(valuenum) & valuenum > 0]
            ep_w <- wb[itemid == 227579L & !is.na(valuenum) & valuenum > 0]
            if (nrow(ip_w) > 0L && nrow(ep_w) > 0L && ip_w[.N, valuenum] > ep_w[.N, valuenum]) { early_pair_sec <- tt; break }
          }
        }
      }
      hfnc_cross_rows[[length(hfnc_cross_rows) + 1L]] <- data.table(
        stay_id = sid, has_label_cross = is.finite(t_cross), has_early_pair = is.finite(early_pair_sec)
      )
    }
  }

  # R3-m2: Split delivered respiratory support into (a) Initiation [T, min(T+2h, fail, cross, disch)),
  # (b) Pre-crossover / pre-failure [T, min(T+24h, t_cross, t_fail, disch)), and (c) Full 24h [T, min(T+24h, t_fail, disch))!
  # Strict T0 start and strictly < competing-event timestamp (F4 exact-boundary fix)!
  del_ipap <- NA_real_; del_epap <- NA_real_; del_hf_flow <- NA_real_; del_fio2 <- NA_real_; del_span_h <- NA_real_; del_n_obs <- 0L
  init_ipap <- NA_real_; init_epap <- NA_real_; init_hf_flow <- NA_real_
  pc_ipap <- NA_real_; pc_epap <- NA_real_; pc_hf_flow <- NA_real_; pc_span_h <- NA_real_
  hf_flow_ge30_init <- NA_integer_; hf_flow_lt30_24h <- NA_integer_
  if (!is.null(ch) && nrow(ch) > 0L) {
    hrs_d_lim <- if (!is.na(ao$dischtime[1L])) max(0, as.numeric(difftime(ao$dischtime[1L], T0, units = "hours"))) else Inf
    lim_f_sec  <- { v <- min(hrs_fail_prim, hrs_d_lim);          if (is.finite(v)) round(v * 3600) else Inf }
    lim_fc_sec <- { v <- min(hrs_fail_prim, t_cross, hrs_d_lim); if (is.finite(v)) round(v * 3600) else Inf }
    cs_all <- as.numeric(difftime(ch$charttime, T0, units = "secs"))
    c24   <- ch[cs_all >= 0 & cs_all <= 24*3600 & cs_all < lim_f_sec]
    cinit <- ch[cs_all >= 0 & cs_all <=  2*3600 & cs_all < lim_fc_sec]
    cpc   <- ch[cs_all >= 0 & cs_all <= 24*3600 & cs_all < lim_fc_sec]
    if (nrow(c24) > 0L) {
      fi_v <- c24[itemid == 223835L & !is.na(valuenum) & valuenum >= 21 & valuenum <= 100, valuenum]
      if (length(fi_v)) del_fio2 <- median(fi_v)
      if (r0$arm == "NIV") {
        ip_v <- c24[itemid == 227580L & !is.na(valuenum) & valuenum >= 4 & valuenum <= 40, valuenum]
        ep_v <- c24[itemid == 227579L & !is.na(valuenum) & valuenum >= 2 & valuenum <= 25, valuenum]
        if (length(ip_v)) del_ipap <- median(ip_v)
        if (length(ep_v)) del_epap <- median(ep_v)
        ip_i <- cinit[itemid == 227580L & !is.na(valuenum) & valuenum >= 4 & valuenum <= 40][order(charttime), valuenum]
        ep_i <- cinit[itemid == 227579L & !is.na(valuenum) & valuenum >= 2 & valuenum <= 25][order(charttime), valuenum]
        if (length(ip_i)) init_ipap <- ip_i[1L]
        if (length(ep_i)) init_epap <- ep_i[1L]
        ip_p <- cpc[itemid == 227580L & !is.na(valuenum) & valuenum >= 4 & valuenum <= 40, valuenum]
        ep_p <- cpc[itemid == 227579L & !is.na(valuenum) & valuenum >= 2 & valuenum <= 25, valuenum]
        if (length(ip_p)) pc_ipap <- median(ip_p)
        if (length(ep_p)) pc_epap <- median(ep_p)
        ts_a <- c24[(itemid == 226732L & val %in% c("Bipap mask","CPAP mask")) | (itemid %in% c(227579L, 227580L) & !is.na(valuenum) & valuenum > 0), unique(charttime)]
        ts_p <- cpc[(itemid == 226732L & val %in% c("Bipap mask","CPAP mask")) | (itemid %in% c(227579L, 227580L) & !is.na(valuenum) & valuenum > 0), unique(charttime)]
        del_n_obs <- length(ts_a)
        if (length(ts_a) >= 1L) del_span_h <- max(0, as.numeric(difftime(max(ts_a), T0, units="hours")))
        if (length(ts_p) >= 1L) pc_span_h  <- max(0, as.numeric(difftime(max(ts_p), T0, units="hours")))
      } else {
        fl_v <- c24[itemid == 223834L & !is.na(valuenum) & valuenum >= 10 & valuenum <= 80, valuenum]
        if (length(fl_v)) { del_hf_flow <- median(fl_v); hf_flow_lt30_24h <- as.integer(del_hf_flow < 30.0) }
        fl_i <- cinit[itemid == 223834L & !is.na(valuenum) & valuenum >= 10 & valuenum <= 80][order(charttime), valuenum]
        if (length(fl_i)) { init_hf_flow <- fl_i[1L]; hf_flow_ge30_init <- as.integer(init_hf_flow >= 30.0) }
        fl_p <- cpc[itemid == 223834L & !is.na(valuenum) & valuenum >= 10 & valuenum <= 80, valuenum]
        if (length(fl_p)) pc_hf_flow <- median(fl_p)
        ts_a <- c24[(itemid == 226732L & val == "High flow nasal cannula") | (itemid == 223834L & !is.na(valuenum) & valuenum >= 20), unique(charttime)]
        ts_p <- cpc[(itemid == 226732L & val == "High flow nasal cannula") | (itemid == 223834L & !is.na(valuenum) & valuenum >= 20), unique(charttime)]
        del_n_obs <- length(ts_a)
        if (length(ts_a) >= 1L) del_span_h <- max(0, as.numeric(difftime(max(ts_a), T0, units="hours")))
        if (length(ts_p) >= 1L) pc_span_h  <- max(0, as.numeric(difftime(max(ts_p), T0, units="hours")))
      }
    }
  }

  out_rows[[i]] <- data.table(
    stay_id = sid, hrs_reint_p1 = hrs_reint_p1, hrs_reint_prim = hrs_reint_prim, hrs_reint_naive = hrs_reint_naive,
    hrs_step2_ev_nomask = hrs_step2_ev_nomask, hrs_step3_mask = hrs_step3_mask,
    hrs_step4_trim = hrs_step4_trim, hrs_step7_nomode = hrs_step7_nomode, hrs_step8_nomask_p1 = hrs_step8_nomask_p1,
    hrs_step9_proc_only = hrs_step9_proc_only,
    hrs_death = hrs_death, hrs_death_lo = hrs_death_lo, hrs_death_hi = hrs_death_hi,
    death_date_only = death_date_only, dod_day_diff = dod_day_diff, hrs_fail_prim = hrs_fail_prim,
    reint_p1_72h = reint_p1_72h, reint_prim_72h = reint_prim_72h, reint_72_168h = reint_72_168h,
    reint_7d = reint_7d, reint_ever = reint_ever, reint_after72h = reint_after72h,
    reint_72h_naive = reint_72h_naive, fail_72h_naive = fail_72h_naive, backdated_gt2h_flag = backdated_gt2h_flag,
    trach_72h = trach_72h, has_p3_only_72h = has_p3_only_72h,
    death_72h = death_72h, death_wo_reint_72h = death_wo_reint_72h, death_7d = death_7d, death_28d = death_28d, hosp_mort = hosp_exp,
    fail_72h_prim = fail_72h_prim, fail_72_168h = fail_72_168h, fail_7d = fail_7d, fail_72h_p1 = fail_72h_p1, fail_72h_p3all = fail_72h_p3all,
    crossover_72h = crossover_72h, hrs_to_cross = ifelse(is.finite(t_cross), t_cross, NA_real_), cross_target = cross_target,
    icu_los_postT_d = icu_los_postT_d, hosp_los_postT_d = hosp_los_postT_d,
    vfd_28 = vfd_28, vfd_28_no_trach = vfd_28_no_trach, hfd_28 = hfd_28, ifd_28 = ifd_28,
    live_disch_index_14d = live_disch_index_14d, live_disch_index_28d = live_disch_index_28d,
    live_disch_alive28_14d = live_disch_alive28_14d, live_disch_alive28_28d = live_disch_alive28_28d,
    del_ipap = del_ipap, del_epap = del_epap, del_hf_flow = del_hf_flow, del_fio2 = del_fio2, del_span_h = del_span_h, del_n_obs = del_n_obs,
    init_ipap = init_ipap, init_epap = init_epap, init_hf_flow = init_hf_flow,
    pc_ipap = pc_ipap, pc_epap = pc_epap, pc_hf_flow = pc_hf_flow, pc_span_h = pc_span_h,
    hf_flow_ge30_init = hf_flow_ge30_init, hf_flow_lt30_24h = hf_flow_lt30_24h
  )
}
out_dt <- rbindlist(out_rows)
p1_corrob_dt <- rbindlist(p1_corrob_rows)
p1_audit_sum <- p1_corrob_dt[, .(
  n_p1_events = .N,
  corrob_ge2_struct_pct = round(100*mean(n_struct_sources >= 2L), 1),
  has_proc_pct = round(100*mean(has_proc), 1),
  has_vent_pct = round(100*mean(has_vent), 1),
  has_ett_pct  = round(100*mean(has_ett), 1),
  has_rsi_2h_pct = round(100*mean(has_rsi_2h), 1),
  n_with_disch_note = sum(has_note),
  discharge_airway_keyword_hit_pct = round(100*mean(note_reint[has_note]), 1)
), by = arm_detail][order(arm_detail)]
cat("  Primary Cohort P1 Multi-Source Reintubation Corroboration Audit (AC-IMV):\n")
print(p1_audit_sum)
fwrite(p1_audit_sum, file.path(V26_RES, "mimic_p1_corroboration_audit_v26.csv"))

misclass_dt <- rbindlist(misclass_rows)
misclass_sum <- misclass_dt[, .(
  n_naive_p1_72h = .N,
  n_discordant_naive_only_72h = sum(is_phantom_72h),
  pct_discordant_72h = round(100 * mean(is_phantom_72h), 1),
  discordant_later_acimv_gt72h_n = sum(later_acimv_gt72h),
  discordant_nonctrl_regex_n = sum(is_phantom_72h & has_nonctrl_regex),
  discordant_literal_cpap_psv_n = sum(is_phantom_72h & has_literal_cpap_psv),
  discordant_niv_mask_n = sum(is_phantom_72h & has_niv_mask),
  discordant_mort28_pct = if (sum(is_phantom_72h) > 0L) round(100 * mean(death_28d[is_phantom_72h]), 1) else NA_real_,
  n_backdated_gt2h = sum(backdated_gt2h),
  med_backdate_h = if (sum(backdated_gt2h) > 0L) round(median(shift_h[backdated_gt2h], na.rm = TRUE), 1) else NA_real_,
  naive_0_6h_n = sum(naive_0_6h),
  ac_imv_0_6h_n = sum(ac_0_6h)
), by = arm_detail][order(arm_detail)]
cat("  MIMIC-IV Derived Ventilation Discordance Audit (Naive vs AC-IMV):\n")
print(misclass_sum)
fwrite(misclass_sum, file.path(V26_RES, "mimic_derived_vent_misclass_audit_v26.csv"))

disc_modes_dt <- rbindlist(disc_mode_rows)[, .(
  n_stays_with_mode = .N,
  with_niv_mask_n = sum(has_niv_mask),
  later_acimv_gt72h_n = sum(later_acimv_gt72h)
), by = .(arm_detail, mode_223849)][order(arm_detail, -n_stays_with_mode)]
cat("  [AUD-02] Exact 223849 Mode Frequencies on 33 Discordant Stays:\n")
print(disc_modes_dt)
fwrite(disc_modes_dt, file.path(V26_RES, "mimic_discordant_modes_v26.csv"))

d_delay      <- merge(d_delay,      out_dt, by = "stay_id")
d_bi         <- merge(d_bi,         out_dt, by = "stay_id")
d_niv        <- merge(d_niv,        out_dt, by = "stay_id")
d_str        <- merge(d_str,        out_dt, by = "stay_id")
d_periph_670 <- merge(d_periph_670, out_dt, by = "stay_id")
d_legacy_672 <- merge(d_legacy_672, out_dt, by = "stay_id")
d_unconf     <- merge(d_unconf,     out_dt, by = "stay_id")
nf_cols  <- nf[, .(stay_id, header_type, has_note_text, sleep_home_pap, intent_cat, has_preC_cxr, cxr_edema, cxr_effusion, cxr_atelectasis, cxr_pna_opac)]
d_bi     <- merge(d_bi,  nf_cols, by = "stay_id", all.x = TRUE)
d_niv    <- merge(d_niv, nf_cols, by = "stay_id", all.x = TRUE)
setorder(d_bi, stay_id); setorder(d_niv, stay_id); setorder(d_str, stay_id); setorder(d_delay, stay_id)
setorder(d_periph_670, stay_id); setorder(d_legacy_672, stay_id); setorder(d_unconf, stay_id)

# AUD-02: Exact 2x2 Naive vs AC-IMV 72-h Cross-Tab on Primary Cohort!
crosstab_dt <- d_bi[, .(
  n_arm = .N,
  both_pos = sum(reint_72h_naive == 1L & reint_prim_72h == 1L),
  naive_only_pos = sum(reint_72h_naive == 1L & reint_prim_72h == 0L),
  acimv_only_pos = sum(reint_72h_naive == 0L & reint_prim_72h == 1L),
  both_neg = sum(reint_72h_naive == 0L & reint_prim_72h == 0L),
  fail72_changed_n = sum(fail_72h_naive != fail_72h_prim),
  naive_only_later_acimv_gt72h = sum(reint_72h_naive == 1L & reint_prim_72h == 0L & reint_after72h == 1L)
), by = arm_detail][order(arm_detail)]
cat(sprintf("  [AUD-02] Exact 72-h Naive vs AC-IMV 2x2 Cross-Tabulation (n=%d):\n", nrow(d_bi)))
print(crosstab_dt)
fwrite(crosstab_dt, file.path(V26_RES, "mimic_naive_vs_acimv_crosstab_v26.csv"))

# C04: Stepwise P1 Algorithm Audit (Naive -> Corroboration -> Mask Filter -> Time Trim -> Spanning P1 -> P1+P2 -> NoMode / NoMaskFilter)!
A_st <- as.integer(d_bi$arm == "NIV"); w_st <- d_bi$ow_v2
eval_step_row <- function(step_lbl, h_vec) {
  f6  <- as.integer((h_vec > 0 & h_vec <= 6.0)  | (d_bi$hrs_death > 0 & d_bi$hrs_death <= 6.0))
  f72 <- as.integer((h_vec > 0 & h_vec <= 72.0) | d_bi$death_72h == 1L)
  r6_1  <- 100 * weighted.mean(f6[A_st==1],  w_st[A_st==1]);  r6_0  <- 100 * weighted.mean(f6[A_st==0],  w_st[A_st==0])
  r72_1 <- 100 * weighted.mean(f72[A_st==1], w_st[A_st==1]);  r72_0 <- 100 * weighted.mean(f72[A_st==0], w_st[A_st==0])
  data.table(step = step_lbl,
             fail6_bipap_ow = round(r6_1, 2), fail6_hfnc_ow = round(r6_0, 2), fail6_rd_pp = round(r6_1 - r6_0, 2),
             fail72_bipap_ow = round(r72_1, 2), fail72_hfnc_ow = round(r72_0, 2), fail72_rd_pp = round(r72_1 - r72_0, 2))
}
stepwise_p1_dt <- rbindlist(list(
  eval_step_row("1_Naive_Derived_Vent (Uncorroborated)",      d_bi$hrs_reint_naive),
  eval_step_row("2_Require_Evidence_NoMaskFilter_NoTrim",     d_bi$hrs_step2_ev_nomask),
  eval_step_row("3_Add_NIV_Mask_Filter_NoTrim",               d_bi$hrs_step3_mask),
  eval_step_row("4_Add_StartTime_Trim_NonSpanning",           d_bi$hrs_step4_trim),
  eval_step_row("5_Add_Spanning_T_Segments_Primary_P1",       d_bi$hrs_reint_p1),
  eval_step_row("6_Add_P2_Primary_ACIMV_P1_plus_P2",          d_bi$hrs_reint_prim),
  eval_step_row("7_Alt_NoModeCorrob_Proc_ETT_Trach_Only_P1",  d_bi$hrs_step7_nomode),
  eval_step_row("8_Alt_Spanning_Trim_NoMaskFilter_P1",        d_bi$hrs_step8_nomask_p1),
  eval_step_row("9_Alt_Procedures_Only_4Codes",               d_bi$hrs_step9_proc_only)
))
cat("  [C04] Stepwise AC-IMV P1 Algorithm Audit (6 h and 72 h Composite Failure OW RD):\n")
print(stepwise_p1_dt)
fwrite(stepwise_p1_dt, file.path(V26_RES, "mimic_acimv_stepwise_audit_v26.csv"))

# C06 / V07: Exact 4-State Location Partition across ALL ICU stays of index admission (Failed / In Any ICU / Outside ICU In Hospital / Discharged Alive)!
loc_dt <- merge(rbindlist(loc_rows), d_bi[, .(stay_id, ow_v2)], by = "stay_id")
obs_state_dt <- loc_dt[, .(
  n_total = .N,
  failed_reint_first_n       = sum(state == "1_Failed_Airway"),
  failed_death_noreint_n     = sum(state == "2_Failed_DeathNoReint"),
  failed_total_n             = sum(state %in% c("1_Failed_Airway", "2_Failed_DeathNoReint")),
  in_any_icu_nofail_n        = sum(state == "3_In_Any_ICU"),
  in_hosp_outside_icu_n      = sum(state == "4_In_Hospital_Outside_ICU"),
  disch_alive_nofail_n       = sum(state == "5_Discharged_Alive"),
  inhosp_nofail_n            = sum(state %in% c("3_In_Any_ICU", "4_In_Hospital_Outside_ICU")),
  failed_ow_pct              = round(100 * weighted.mean(state %in% c("1_Failed_Airway", "2_Failed_DeathNoReint"), ow_v2), 1),
  in_any_icu_ow_pct          = round(100 * weighted.mean(state == "3_In_Any_ICU", ow_v2), 1),
  outside_icu_hosp_ow_pct    = round(100 * weighted.mean(state == "4_In_Hospital_Outside_ICU", ow_v2), 1),
  disch_alive_ow_pct         = round(100 * weighted.mean(state == "5_Discharged_Alive", ow_v2), 1),
  inhosp_nofail_ess          = round({ ok <- state %in% c("3_In_Any_ICU", "4_In_Hospital_Outside_ICU"); if (!any(ok)) 0 else sum(ow_v2[ok])^2 / sum(ow_v2[ok]^2) }, 1),
  in_any_icu_ess             = round({ ok <- state == "3_In_Any_ICU"; if (!any(ok)) 0 else sum(ow_v2[ok])^2 / sum(ow_v2[ok]^2) }, 1)
), by = .(hour, arm_detail)][order(hour, arm_detail)]
stopifnot(all(obs_state_dt[, failed_total_n + in_any_icu_nofail_n + in_hosp_outside_icu_n + disch_alive_nofail_n == n_total]))
cat("  [C06 / V07] Exact 4-State Location Partition (All Index-Admission ICU Stays) at 72 h and 168 h:\n")
print(obs_state_dt[hour %in% c(72, 168), .(hour, arm_detail, n_total, failed_total_n, in_any_icu_nofail_n, in_hosp_outside_icu_n, disch_alive_nofail_n, in_any_icu_ow_pct, outside_icu_hosp_ow_pct, disch_alive_ow_pct)])
fwrite(obs_state_dt, file.path(V26_RES, "mimic_observation_state_table_v26.csv"))

# C06: Extreme single-sided recording-opportunity sensitivity illustration (NOT an estimate of under-reporting!)
rd72_ow_pt <- 100 * (weighted.mean(d_bi$fail_72h_prim[A_st==1], w_st[A_st==1]) - weighted.mean(d_bi$fail_72h_prim[A_st==0], w_st[A_st==0]))
rd_inc_72_168_pt <- 100 * (weighted.mean(d_bi$fail_72_168h[A_st==1], w_st[A_st==1]) - weighted.mean(d_bi$fail_72_168h[A_st==0], w_st[A_st==0]))
hf_nonicu_72_w  <- obs_state_dt[hour == 72 & arm_detail == "HFNC",  outside_icu_hosp_ow_pct + disch_alive_ow_pct]
bi_nonicu_72_w  <- obs_state_dt[hour == 72 & arm_detail == "BiPAP", outside_icu_hosp_ow_pct + disch_alive_ow_pct]
bi_nonicu_168_w <- obs_state_dt[hour == 168 & arm_detail == "BiPAP", outside_icu_hosp_ow_pct + disch_alive_ow_pct]
rec_opp_dt <- data.table(
  scenario = c("Offset_72h_Composite_RD_via_HFNC_NonICU_Pool",
               "Offset_72_168h_Incremental_RD_via_BiPAP_NonICU_Pool_at_168h",
               "Offset_72_168h_Incremental_RD_via_BiPAP_NonICU_Pool_at_72h"),
  observed_rd_pp = c(round(rd72_ow_pt, 2), round(rd_inc_72_168_pt, 2), round(rd_inc_72_168_pt, 2)),
  target_arm = c("HFNC", "BiPAP", "BiPAP"),
  non_icu_plus_disch_ow_pct = c(round(hf_nonicu_72_w, 1), round(bi_nonicu_168_w, 1), round(bi_nonicu_72_w, 1)),
  unrecorded_share_needed_to_null_pct = c(
    round(100 * abs(rd72_ow_pt) / hf_nonicu_72_w, 1),
    round(100 * abs(rd_inc_72_168_pt) / bi_nonicu_168_w, 1),
    round(100 * abs(rd_inc_72_168_pt) / bi_nonicu_72_w, 1)
  ),
  interpretation_note = "Arithmetic illustration only (single-timepoint shares do not track ICU readmissions or non-ICU person-time); NOT an empirical under-reporting estimate"
)
fwrite(rec_opp_dt, file.path(V26_RES, "mimic_recording_opportunity_scenarios_v26.csv"))

# R1-M4 / R3-M5: Exact 72-168 h union ICU vs non-ICU person-time (stopping at failure, discharge, or 168 h) & late-airway ICU boundary check!
icu_union_h <- function(intv, start_h, end_h) {
  if (!is.finite(end_h) || end_h <= start_h || is.null(intv) || nrow(intv) == 0L) return(0.0)
  x <- intv[order(lo)]
  hi <- start_h; ans <- 0.0
  for (ii in seq_len(nrow(x))) {
    ans <- ans + max(0.0, min(end_h, x$up[ii]) - max(hi, x$lo[ii]))
    hi  <- max(hi, x$up[ii])
  }
  ans
}
st_rel <- merge(hadm_stays, d_bi[, .(hadm_id, T_conf)], by = "hadm_id")
st_rel[, `:=`(lo = as.numeric(difftime(intime, T_conf, units = "hours")),
              up = as.numeric(difftime(outtime, T_conf, units = "hours")))]
st_split <- split(st_rel[, .(lo, up)], as.character(st_rel$hadm_id))
z_loc <- copy(d_bi)
z_loc[, stop_h := pmin(168.0, hosp_los_postT_d * 24.0, hrs_fail_prim)]
z_loc[, obs_h  := pmax(0.0, stop_h - 72.0)]
z_loc[, icu_h  := vapply(seq_len(.N), function(i) icu_union_h(st_split[[as.character(hadm_id[i])]], 72.0, stop_h[i]), numeric(1L))]
z_loc[, outside_h := pmax(0.0, obs_h - icu_h)]
z_loc[, late_airway := (hrs_reint_prim > 72.0 & hrs_reint_prim <= 168.0 & hrs_reint_prim <= hrs_fail_prim)]
z_loc[, late_in_icu := vapply(seq_len(.N), function(i) {
  if (!late_airway[i]) return(FALSE)
  u <- st_split[[as.character(hadm_id[i])]]; t <- hrs_reint_prim[i]
  any(u$lo <= t & u$up > t)
}, logical(1L))]
z_loc[, late_within_1h_pre_icu := vapply(seq_len(.N), function(i) {
  if (!late_airway[i] || late_in_icu[i]) return(FALSE)
  u <- st_split[[as.character(hadm_id[i])]]; t <- hrs_reint_prim[i]
  any(u$lo > t & (u$lo - t) <= 1.0)
}, logical(1L))]
late_loc_dt <- z_loc[, .(
  n = .N,
  observable_gt0_n = sum(obs_h > 0),
  total_icu_hrs = round(sum(icu_h), 1),
  total_nonicu_hrs = round(sum(outside_h), 1),
  ow_icu_hr_per_adm = round(weighted.mean(icu_h, ow_v2), 2),
  ow_nonicu_hr_per_adm = round(weighted.mean(outside_h, ow_v2), 2),
  ow_icu_share_of_obs_pct = round(100 * sum(icu_h * ow_v2) / sum(obs_h * ow_v2), 2),
  no_icu_after72_n = sum(obs_h > 0 & icu_h == 0),
  any_ward_after72_n = sum(outside_h > 1e-7),
  first_composite_72_168_n = sum(fail_72_168h),
  late_airway_n = sum(late_airway),
  late_airway_in_icu_n = sum(late_in_icu),
  late_airway_within_1h_pre_icu_readmit_n = sum(late_within_1h_pre_icu),
  first_death_only_72_168_n = sum(fail_72_168h) - sum(late_airway)
), by = arm_detail][order(arm_detail)]
cat("  [R1-M4 / R3-M5] 72-168 h Union ICU vs Non-ICU Person-Time & Late Airway Boundary Audit:\n")
print(late_loc_dt)
fwrite(late_loc_dt, file.path(V26_RES, "mimic_late_72_168h_person_time_v26.csv"))

# V06 / R1-m3: Date-Only dod Precision Audit & True Arm-Opposite Date-Precision Scenarios (NOT Confidence Intervals!)
dod_aud_dt <- d_bi[, .(
  n_arm = .N,
  death_28d_total = sum(death_28d),
  date_only_dod_any = sum(death_date_only),
  date_only_dod_le28d = sum(death_date_only & death_28d == 1L),
  date_only_dd_le0 = sum(death_date_only & dod_day_diff <= 0, na.rm = TRUE),
  date_only_dd_3_72h_bndry = sum(death_date_only & dod_day_diff == 3, na.rm = TRUE),
  date_only_dd_7_7d_bndry  = sum(death_date_only & dod_day_diff == 7, na.rm = TRUE),
  date_only_dd_28_28d_bndry = sum(death_date_only & dod_day_diff == 28, na.rm = TRUE)
), by = arm_detail][order(arm_detail)]
eval_dod_rd <- function(use_hrs_arm1, use_hrs_arm0) {
  A_d <- as.integer(d_bi$arm == "NIV"); w_d <- d_bi$ow_v2
  u <- ifelse(A_d == 1L, use_hrs_arm1, use_hrs_arm0)
  d72 <- as.integer(u > 0 & u <= 72.0)
  f72 <- as.integer(d_bi$reint_prim_72h == 1L | d72 == 1L)
  d28 <- as.integer(u > 0 & u <= 672.0)
  c(fail72_rd  = round(100*(weighted.mean(f72[A_d==1], w_d[A_d==1]) - weighted.mean(f72[A_d==0], w_d[A_d==0])), 2),
    death72_rd = round(100*(weighted.mean(d72[A_d==1], w_d[A_d==1]) - weighted.mean(d72[A_d==0], w_d[A_d==0])), 2),
    death28_rd = round(100*(weighted.mean(d28[A_d==1], w_d[A_d==1]) - weighted.mean(d28[A_d==0], w_d[A_d==0])), 2))
}
dod_nom      <- eval_dod_rd(d_bi$hrs_death,    d_bi$hrs_death)
dod_both_lo  <- eval_dod_rd(d_bi$hrs_death_lo, d_bi$hrs_death_lo)
dod_both_hi  <- eval_dod_rd(d_bi$hrs_death_hi, d_bi$hrs_death_hi)
# True arm-opposite extremes: BiPAP late (fewer deaths <=72h) + HFNC early (more deaths <=72h) = MIN RD; reverse = MAX RD!
dod_opp_min  <- eval_dod_rd(d_bi$hrs_death_hi, d_bi$hrs_death_lo)
dod_opp_max  <- eval_dod_rd(d_bi$hrs_death_lo, d_bi$hrs_death_hi)
dod_bounds_dt <- data.table(
  scenario = c("1_Nominal_Primary_Approx",
               "2_Both_Arms_Early_00h00_on_dod",
               "3_Both_Arms_Late_23h59_on_dod",
               "4_ArmOpposite_MinRD_BiPAP_23h59_HFNC_00h00",
               "5_ArmOpposite_MaxRD_BiPAP_00h00_HFNC_23h59"),
  scenario_type = c("Primary_Point", "Same_Direction_Date_Scenario", "Same_Direction_Date_Scenario",
                    "Arm_Opposite_Lower_Date_Extreme", "Arm_Opposite_Upper_Date_Extreme"),
  fail72_ow_rd_pp  = c(dod_nom["fail72_rd"],  dod_both_lo["fail72_rd"],  dod_both_hi["fail72_rd"],  dod_opp_min["fail72_rd"],  dod_opp_max["fail72_rd"]),
  death72_ow_rd_pp = c(dod_nom["death72_rd"], dod_both_lo["death72_rd"], dod_both_hi["death72_rd"], dod_opp_min["death72_rd"], dod_opp_max["death72_rd"]),
  death28_ow_rd_pp = c(dod_nom["death28_rd"], dod_both_lo["death28_rd"], dod_both_hi["death28_rd"], dod_opp_min["death28_rd"], dod_opp_max["death28_rd"])
)
cat("  [V06] Date-Only dod Precision Audit & 5-Scenario Bounds (incl. Arm-Opposite Extremes):\n")
print(dod_aud_dt); print(dod_bounds_dt)
fwrite(dod_aud_dt,    file.path(V26_RES, "mimic_dod_precision_audit_v26.csv"))
fwrite(dod_bounds_dt, file.path(V26_RES, "mimic_dod_precision_bounds_v26.csv"))

# C05 + C03 UPGRADED ALGORITHM-BLINDED C1 AIRWAY-EVENT & EXPOSURE-SUPPORT ADJUDICATION PACKET!
# Uses 04_adjudication_engine_v26.R (complete E -> index discharge relative-seconds long table, ZERO 96h/10-row truncation!)
source(file.path(.scr_dir, "04_adjudication_engine_v26.R"))
c1_pool <- copy(d_bi[, .(stay_id, hadm_id, arm_detail, submode, in_v21_primary, reint_72h_naive, reint_prim_72h,
                         reint_after72h, backdated_gt2h_flag, hrs_reint_naive, hrs_reint_prim, death_72h)])
c1_pool[, c1_stratum := fifelse(reint_72h_naive != reint_prim_72h, "1_Discordant_Naive_vs_ACIMV",
                        fifelse(reint_72h_naive == 1L & reint_prim_72h == 1L & backdated_gt2h_flag, "2_ConcordantPos_Backdated_gt2h",
                        fifelse(has_v21 & !is.na(in_v21_primary) & !in_v21_primary, "3_NewlyAdded_v22_BiPAP_Other",
                        fifelse(reint_72h_naive == 1L & reint_prim_72h == 1L, paste0("4_ConcordantPos_Other_", arm_detail),
                                paste0("5_ConcordantNeg_Other_", arm_detail)))))]
set.seed(20261232L)
c1_parts <- list()
for (st in sort(unique(c1_pool$c1_stratum))) {
  sub <- c1_pool[c1_stratum == st]
  n_N <- nrow(sub)
  if (grepl("^[123]_", st)) {
    pick <- copy(sub); n_k <- nrow(pick)
  } else {
    n_k <- min(n_N, 20L); pick <- sub[sample.int(n_N, n_k)]
  }
  pick[, `:=`(stratum_N = n_N, stratum_n = n_k, inv_prob_wt = round(n_N / n_k, 4))]
  c1_parts[[length(c1_parts) + 1L]] <- pick
}
c1_samp <- rbindlist(c1_parts)
stopifnot(!anyDuplicated(c1_samp$hadm_id))
set.seed(20261233L)
c1_samp <- c1_samp[sample.int(nrow(c1_samp))]
c1_samp[, case_id := sprintf("AIRWAY_%03d", .I)]

# Build complete E -> index discharge relative-seconds structured evidence via timeline(ev, meta)!
c1_meta_dt <- merge(c1_samp[, .(case_id, stay_id)], rbindlist(c1_meta_list, use.names = TRUE), by = "stay_id")
c1_ev_raw  <- rbindlist(c1_ev_list[as.character(c1_samp$stay_id)], use.names = TRUE)
c1_ev_dt   <- merge(c1_samp[, .(case_id, stay_id)], c1_ev_raw, by = "stay_id")[, .(case_id, t, kind, value)]
c1_tl_obj  <- timeline(c1_ev_dt, c1_meta_dt[, .(case_id, E, T, exit)])
fwrite(c1_tl_obj$events,   file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_full_timeline_long_v2.6.csv"))
fwrite(c1_tl_obj$coverage, file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_coverage_v2.6.csv"))

# Generate blank independent reader1 & reader2 CSV forms (incl. exposure_support_verified per C03!)
c1_forms <- blank_cases(c1_samp$case_id, task = "C1")
fwrite(c1_forms$reader1, file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_adjudication_form_reader1_v2.6.csv"))
fwrite(c1_forms$reader2, file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_adjudication_form_reader2_v2.6.csv"))

c1_sheet_lines <- c(
  "# C1 AIRWAY-EVENT & EXPOSURE-SUPPORT ALGORITHM-BLINDED CLINICIAN ADJUDICATION PACKET — INTERNAL PHYSIONET USE ONLY",
  "",
  "> **DATA GOVERNANCE WARNING (PhysioNet MIMIC-IV v3.1 DUA)**:",
  "> This packet is for **independent dual-physician adjudication ONLY** inside a PhysioNet-authorized environment.",
  "> MUST NOT be distributed publicly or uploaded to open repositories.",
  ">",
  "> **UPGRADED v2.6 ADJUDICATION DESIGN (C03 & C05)**:",
  sprintf("> - Total unique hospitalizations sampled: **`n = %d`** (synchronized to the exact v2.6 primary cohort `n = %d`: 100%% of Naive-vs-AC-IMV discordant stays, 100%% of >2h back-dated concordant positive stays, 100%% of remaining newly added BiPAP stays, plus stratified samples of concordant positive & negative stays).", nrow(c1_samp), nrow(d_bi)),
  "> - Case IDs (`AIRWAY_001`..) are **randomly shuffled**. **Algorithmic verdicts and arm flags are hidden** (`naive_72h`, `acimv_72h`, `stratum`, `in_v21`, `arm_detail` do NOT appear in review files). Organic device/parameter/mode rows remain visible, so blinding is strictly **algorithm-blinded** (NOT zero-hint device-blinded).",
  sprintf("> - **Complete Un-Truncated Timeline**: Full structured evidence from `E` through index hospital discharge (`%d` event rows across `E_to_T`, `postT_through_72h`, and `after72h_to_exit` in relative seconds from `T = 0`, including tidal volumes `224684`/`224685` and `ICU_Stay_In`/`ICU_Stay_Out` boundaries) is provided in `DO_NOT_DISTRIBUTE_C1_full_timeline_long_v2.6.csv` with coverage bounds in `DO_NOT_DISTRIBUTE_C1_coverage_v2.6.csv`.", nrow(c1_tl_obj$events)),
  "> - **Independent Dual-Reader Forms**: Record independent judgments in `DO_NOT_DISTRIBUTE_C1_adjudication_form_reader1_v2.6.csv` and `reader2`: `decision` (`Y`/`N`/`U` for first incident invasive airway in `(T, T+72h]`), `airway_second`, `late_to_index_discharge` (`Y`/`N`/`U`/`not_applicable`; use `not_applicable` if `to_sec <= 72*3600` or `decision == 'Y'`; early `decision == 'U'` cannot be paired with `late_to_index_discharge == 'Y'`), `eligible_at_T` (`Y`/`N`/`U`), `airway_type` (`none`/`intubation`/`new_trach`/`preexisting_trach`/`unknown`), and `exposure_support_verified` (`dedicated_niv`/`icu_vent_niv`/`label_only`/`hfnc_device_flow`/`transport_or_transition`/`conflict`/`indeterminate`).",
  "> - Post-adjudication multi-field schema validation (`review_guard()`), adjudicated field distributions (`field_summary()`), pre-arbitration Cohen's kappa, late-applicability agreement, IPW + IPW*OW reconstruction, and fixed-cohort finite-population difference SE are executed via the single formal entry point `assess_adjudication()` in `scripts/04_adjudication_engine_v26.R` against `DO_NOT_DISTRIBUTE_C1_SEALED_KEY_v2.6.csv`.",
  "",
  "| Case_ID | From_Sec (E - T) | To_Sec (Exit - T) | Has_Structured_Events |",
  "|---|---:|---:|---|",
  sprintf("| %s | %.0f | %.0f | %s |",
          c1_tl_obj$coverage$case_id, c1_tl_obj$coverage$from_sec, c1_tl_obj$coverage$to_sec,
          ifelse(c1_tl_obj$coverage$has_any, "TRUE", "FALSE"))
)
writeLines(enc2utf8(c1_sheet_lines), file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_blinded_airway_review_sheet_v2.6.md"), useBytes = TRUE)
fwrite(c1_samp[, .(case_id, stay_id, hadm_id, arm_detail, submode, in_v21_primary, c1_stratum, stratum_N, stratum_n, inv_prob_wt,
                   algo_reint_72h_naive = reint_72h_naive, algo_reint_72h_acimv = reint_prim_72h,
                   algo_reint_after72h = reint_after72h, algo_backdated_gt2h = backdated_gt2h_flag,
                   hrs_reint_naive = round(hrs_reint_naive, 2), hrs_reint_acimv = round(hrs_reint_prim, 2), death_72h)],
       file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_SEALED_KEY_v2.6.csv"))
c1_strata_summary <- c1_samp[, .(stratum_N = stratum_N[1L], sampled_n = .N, inv_prob_wt = inv_prob_wt[1L]), by = c1_stratum][order(c1_stratum)]
fwrite(c1_strata_summary, file.path(V26_RES, "mimic_c1_adjudication_sampling_plan_v26.csv"))
cat(sprintf("  [C05] Algorithm-blinded C1 packet written: n=%d stays | %d full E->disch event rows | reader1/reader2 CSVs + sealed key.\n",
            nrow(c1_samp), nrow(c1_tl_obj$events)))

# F4 / C03 STRICT Delivered Support Audit Table (Dedicated NIV + ICU-Ventilator NIV + Strong-Sync + HFNC!)
sd_dt <- merge(rbindlist(strict_dose_rows),
               d_bi[, .(stay_id, submode, in_v21_primary, anchor_year_group, ow_v2, init_ipap, init_epap,
                        fail_6h = as.integer(hrs_fail_prim > 0 & hrs_fail_prim <= 6.0),
                        fail_72h_prim, fail_72h_naive)],
               by = "stay_id")
sd_dt[, source_class := fifelse(arm_detail == "HFNC", "5_HFNC_All",
                        fifelse(has_v21 & !is.na(in_v21_primary) & !in_v21_primary, "3_BiPAP_NewlyAdded_Label",
                        fifelse(submode == "BiPAP_PairedParam", "2_BiPAP_Legacy_PairedParam", "1_BiPAP_Legacy_Label")))]
tot_ow_bi <- sum(sd_dt[arm_detail == "BiPAP", ow_v2])
mk_sd_summary <- function(dt_g, grp_lbl) {
  data.table(
    group = grp_lbl, n = nrow(dt_g),
    ow_share_within_bipap_pct = if (nrow(dt_g) > 0L && all(dt_g$arm_detail == "BiPAP")) round(100 * sum(dt_g$ow_v2) / tot_ow_bi, 1) else NA_real_,
    era_2008_2013_n = sum(dt_g$anchor_year_group %in% c("2008 - 2010", "2011 - 2013")),
    fail_lt15m_n = sum(dt_g$fail_lt15m), cross_eq_fail_n = sum(dt_g$cross_eq_fail),
    init_ipap_avail = sprintf("%d/%d", sum(!is.na(dt_g$init_ipap)), nrow(dt_g)),
    ded_niv_pair_0_2h_n = sum(dt_g$ded_pair_2h),
    ded_niv_pair_mask_0_2h_n = sum(dt_g$ded_pair_mask_2h),
    ded_niv_pair_0_24h_n = sum(dt_g$ded_pair_24h),
    icu_vent_peep_0_2h_n = sum(dt_g$icu_peep_2h),
    icu_vent_psv_0_2h_n  = sum(dt_g$icu_psv_2h),
    icu_vent_mode_0_24h_n = sum(dt_g$icu_mode_24h),
    strong_sync_0_2h_n  = sum(dt_g$strong_sync_2h),
    strong_sync_0_24h_n = sum(dt_g$strong_sync_24h),
    strong_sync_atT_n   = sum(dt_g$strong_sync_atT),
    any_posp_0_2h_n_pct  = sprintf("%d/%d (%.1f%%)", sum(dt_g$any_posp_2h),  nrow(dt_g), 100 * mean(dt_g$any_posp_2h)),
    any_posp_0_24h_n_pct = sprintf("%d/%d (%.1f%%)", sum(dt_g$any_posp_24h), nrow(dt_g), 100 * mean(dt_g$any_posp_24h)),
    hfnc_paired_dev_flow_0_2h_n   = sum(dt_g$hf_pair_2h),
    hfnc_paired_any_ge30_0_2h_n   = sum(dt_g$hf_pair_any_ge30_2h),
    hfnc_paired_first_ge30_0_2h_n = sum(dt_g$hf_pair_first_ge30_2h),
    hfnc_paired_dev_flow_0_24h_n  = sum(dt_g$hf_pair_24h),
    crude_fail6h_n_pct  = sprintf("%d (%.1f%%)", sum(dt_g$fail_6h),       100 * mean(dt_g$fail_6h)),
    crude_fail72h_n_pct = sprintf("%d (%.1f%%)", sum(dt_g$fail_72h_prim), 100 * mean(dt_g$fail_72h_prim))
  )
}
strict_dose_dt <- rbindlist(Filter(function(x) x$n > 0L, list(
  mk_sd_summary(sd_dt[source_class == "1_BiPAP_Legacy_Label"],       "1_BiPAP_Legacy_Label"),
  mk_sd_summary(sd_dt[source_class == "2_BiPAP_Legacy_PairedParam"], "2_BiPAP_Legacy_PairedParam"),
  mk_sd_summary(sd_dt[source_class == "3_BiPAP_NewlyAdded_Label"],   "3_BiPAP_NewlyAdded_Label"),
  mk_sd_summary(sd_dt[arm_detail == "BiPAP"],                        "4_BiPAP_All"),
  mk_sd_summary(sd_dt[arm_detail == "HFNC"],                         "5_HFNC_All")
)))
cat("  [F4 / C03] Strict [T, min(2h/24h, cross, fail, disch)) Delivered Support Audit (Monotonicity Verified):\n")
print(strict_dose_dt[, .(group, n, ded_niv_pair_0_2h_n, strong_sync_0_2h_n, strong_sync_0_24h_n, any_posp_0_2h_n_pct, any_posp_0_24h_n_pct, hfnc_paired_dev_flow_0_2h_n, hfnc_paired_dev_flow_0_24h_n)])
fwrite(strict_dose_dt, file.path(V26_RES, "mimic_strict_delivered_support_v26.csv"))

# F4: Cross-sectional delivered-support evidence strength table (1_Strong_Sync / 2_Other_Pressure_Signal / 3_No_Recorded_Pressure_Signal)
sd_dt[, ow_arm_pct := 100 * ow_v2 / sum(ow_v2), by = arm_detail]
sd_dt[, ow_grp_pct := 100 * ow_v2 / sum(ow_v2), by = source_class]
mk_dose_strength <- function(h) {
  ev <- if (h == 2L) {
    fifelse(sd_dt$strong_sync_2h, "1_Strong_Sync",
    fifelse(sd_dt$any_posp_2h,    "2_Other_Pressure_Signal", "3_No_Recorded_Pressure_Signal"))
  } else {
    fifelse(sd_dt$strong_sync_24h, "1_Strong_Sync",
    fifelse(sd_dt$any_posp_24h,    "2_Other_Pressure_Signal", "3_No_Recorded_Pressure_Signal"))
  }
  tmp <- copy(sd_dt)[, evidence := ev]
  tmp[, .(
    hours = h,
    n = .N,
    ow_arm_pct   = round(sum(ow_arm_pct), 2),
    ow_group_pct = round(sum(ow_grp_pct), 2),
    rule_changes = sum(fail_72h_naive - fail_72h_prim),
    delta_pp     = round(sum((fail_72h_naive - fail_72h_prim) * ow_arm_pct), 2)
  ), by = .(group = source_class, evidence)][order(group, evidence)]
}
dose_strength_dt <- rbindlist(list(mk_dose_strength(2L), mk_dose_strength(24L)))
fwrite(dose_strength_dt, file.path(V26_RES, "mimic_dose_strength_v26.csv"))

# R2-M2: Export exact T=0 same-second support & HFNC paired-pressure pre-crossover audit!
at_T_dt <- merge(rbindlist(at_T_rows), d_bi[, .(stay_id, submode)], by = "stay_id")[, .(
  n = .N,
  paired_atT_n = sum(paired_atT),
  strong_sync_atT_n = sum(strong_sync_atT),
  paired_or_sync_atT_n = sum(paired_or_sync_atT),
  hf_flow_atT_n = sum(hf_flow_atT),
  hf_ge30_atT_n = sum(hf_ge30_atT)
), by = .(arm_detail, submode)][order(arm_detail, submode)]
hfnc_pair_cross_dt <- rbindlist(hfnc_cross_rows)[, .(
  arm = "HFNC", n = .N,
  label_crossovers_n = sum(has_label_cross),
  paired_pressure_before_label_or_fail_n = sum(has_early_pair),
  new_crossovers_added_n = sum(has_early_pair & !has_label_cross)
)]
cat("  [R2-M2] Exact T=0 Same-Second Support & HFNC Paired-Pressure Pre-Crossover Audit:\n")
print(at_T_dt); print(hfnc_pair_cross_dt)
fwrite(at_T_dt,            file.path(V26_RES, "mimic_support_at_T_v26.csv"))
fwrite(hfnc_pair_cross_dt, file.path(V26_RES, "mimic_hfnc_paired_cross_audit_v26.csv"))

# Export R3-m2 split delivered respiratory support & crossover breakdown tables (with explicit denominators & renamed time-to-last-entry!)
deliv_sum <- d_bi[, .(
  n = .N,
  init_ipap_denom      = sprintf("%d/%d", sum(!is.na(init_ipap)), .N),
  init_ipap_med_iqr    = fmt_med_iqr(init_ipap, 1L),
  init_epap_denom      = sprintf("%d/%d", sum(!is.na(init_epap)), .N),
  init_epap_med_iqr    = fmt_med_iqr(init_epap, 1L),
  init_hf_flow_denom   = sprintf("%d/%d", sum(!is.na(init_hf_flow)), .N),
  init_hf_flow_med_iqr = fmt_med_iqr(init_hf_flow, 1L),
  init_hf_ge30_n_pct   = if (.BY$arm_detail == "HFNC") sprintf("%d/%d (%.1f%%)", sum(hf_flow_ge30_init == 1L, na.rm=TRUE), sum(!is.na(hf_flow_ge30_init)), 100*mean(hf_flow_ge30_init == 1L, na.rm=TRUE)) else "-",
  precross_ipap_med_iqr    = fmt_med_iqr(pc_ipap, 1L),
  precross_epap_med_iqr    = fmt_med_iqr(pc_epap, 1L),
  precross_hf_flow_med_iqr = fmt_med_iqr(pc_hf_flow, 1L),
  precross_time_to_last_entry_h = fmt_med_iqr(pc_span_h, 1L),
  w24_ipap_med_iqr     = fmt_med_iqr(del_ipap, 1L),
  w24_epap_med_iqr     = fmt_med_iqr(del_epap, 1L),
  w24_hf_flow_med_iqr  = fmt_med_iqr(del_hf_flow, 1L),
  w24_hf_lt30_n_pct    = if (.BY$arm_detail == "HFNC") sprintf("%d/%d (%.1f%%)", sum(hf_flow_lt30_24h == 1L, na.rm=TRUE), sum(!is.na(hf_flow_lt30_24h)), 100*mean(hf_flow_lt30_24h == 1L, na.rm=TRUE)) else "-",
  w24_fio2_med_iqr     = fmt_med_iqr(del_fio2, 0L),
  w24_time_to_last_entry_h = fmt_med_iqr(del_span_h, 1L),
  w24_n_obs_med_iqr    = fmt_med_iqr(del_n_obs, 0L)
), by = arm_detail]
cat("  Delivered Support Parameters Split by Strict Initiation / Pre-Crossover / 24h (V07 / R1-m5):\n")
print(deliv_sum[, .(arm_detail, n, init_ipap_denom, init_ipap_med_iqr, init_epap_med_iqr, init_hf_flow_denom, init_hf_flow_med_iqr, w24_time_to_last_entry_h)])
fwrite(deliv_sum, file.path(V26_RES, "mimic_delivered_support_24h_v26.csv"))

cross_sum <- d_bi[crossover_72h == 1L, .(
  n_cross = .N,
  hrs_to_cross_med_iqr = fmt_med_iqr(hrs_to_cross, 1L),
  post_cross_fail72_pct = round(100*mean(fail_72h_prim), 1),
  post_cross_reint72_pct = round(100*mean(reint_prim_72h), 1),
  post_cross_mort28_pct = round(100*mean(death_28d), 1),
  hosp_los_med_iqr = fmt_med_iqr(hosp_los_postT_d, 1L)
), by = .(arm_detail, cross_target)][order(arm_detail, cross_target)]
cat("  Detailed 72-h Crossover Breakdown (R1-M3):\n")
print(cross_sum)
fwrite(cross_sum, file.path(V26_RES, "mimic_crossover_breakdown_v26.csv"))

# ------------------------------------------------------------------------------
# STEP 2: Unified B = 2,000 Patient-Clustered Bootstrap Engine (Primary + Curves + Piecewise)
# ------------------------------------------------------------------------------
cat("\n[2/8] Running UNIFIED B=2,000 cluster bootstrap for Primary, Secondary, 0-168h CI Curves & Piecewise Windows...\n")

OUTCOME_SPECS <- list(
  list(col = "fail_72h_prim",          label = "72-h Composite Failure (AC-IMV Reintub/Trach or Death)", is_bin = TRUE),
  list(col = "reint_prim_72h",         label = "72-h AC-IMV Reintubation / Tracheostomy",                is_bin = TRUE),
  list(col = "death_wo_reint_72h",     label = "72-h Death Without Prior AC-IMV Reintubation",           is_bin = TRUE),
  list(col = "death_72h",              label = "72-h All-Cause Linkable Mortality (Total)",              is_bin = TRUE),
  list(col = "reint_72_168h",          label = "72-168 h Incremental AC-IMV Reintubation / Trach",       is_bin = TRUE),
  list(col = "fail_72_168h",           label = "72-168 h Incremental Composite Failure",                 is_bin = TRUE),
  list(col = "reint_7d",               label = "7-Day Cumulative AC-IMV Reintubation / Tracheostomy",    is_bin = TRUE),
  list(col = "fail_7d",                label = "7-Day Composite Failure (AC-IMV or Death)",              is_bin = TRUE),
  list(col = "death_7d",               label = "7-Day All-Cause Linkable Mortality",                     is_bin = TRUE),
  list(col = "reint_after72h",         label = "Post-72 h to End-of-Hospitalization Reintub / Trach",    is_bin = TRUE),
  list(col = "reint_ever",             label = "Entire-Hospitalization AC-IMV Reintubation / Trach",     is_bin = TRUE),
  list(col = "death_28d",              label = "28-Day All-Cause Linkable Mortality",                    is_bin = TRUE),
  list(col = "hosp_mort",              label = "Index-Admission In-Hospital Mortality",                  is_bin = TRUE),
  list(col = "crossover_72h",          label = "72-h Modality Crossover Prior to Failure",               is_bin = TRUE),
  list(col = "fail_72h_p1",            label = "72-h Failure (P1 Hard Procedure/Corroborated Vent Only)",is_bin = TRUE),
  list(col = "fail_72h_p3all",         label = "72-h Failure (P1+P2 + All Isolated P3 ETT)",             is_bin = TRUE),
  list(col = "fail_72h_naive",         label = "72-h Failure (Naive derived.ventilation Rule, Audit)",   is_bin = TRUE),
  list(col = "reint_72h_naive",        label = "72-h Reintub (Naive derived.ventilation Rule, Audit)",   is_bin = TRUE),
  list(col = "vfd_28",                 label = "28-Day Ventilator-Free Days (AC-IMV + Trach Spans, d)",  is_bin = FALSE),
  list(col = "vfd_28_no_trach",        label = "28-Day VFD Excluding Derived 'Tracheostomy' Spans (AC-IMV Only, d)", is_bin = FALSE),
  list(col = "ifd_28",                 label = "28-Day ICU-Free Days (All Hosp ICU Stays, d)",           is_bin = FALSE),
  list(col = "hfd_28",                 label = "28-Day Hospital-Free Days (Index Hosp, d)",              is_bin = FALSE),
  list(col = "live_disch_index_14d",   label = "Index-Admission Live Discharge by Day 14",               is_bin = TRUE),
  list(col = "live_disch_index_28d",   label = "Index-Admission Live Discharge by Day 28",               is_bin = TRUE),
  list(col = "live_disch_alive28_14d", label = "Discharged Alive by Day 14 & Alive at Day 28",           is_bin = TRUE),
  list(col = "live_disch_alive28_28d", label = "Discharged Alive by Day 28 & Alive at Day 28",           is_bin = TRUE),
  list(col = "icu_los_postT_d",        label = "Post-T Index-ICU Length of Stay (All Stays, d)",         is_bin = FALSE),
  list(col = "hosp_los_postT_d",       label = "Post-T Index-Hospital Length of Stay (All Stays, d)",    is_bin = FALSE)
)

CURVE_HRS <- c(0, 1, 2, 3, 6, 12, 18, 24, 36, 48, 60, 72, 96, 120, 144, 168)
PW_BINS   <- list(c(0, 1, "0-1 h"), c(1, 2, "1-2 h"), c(2, 6, "2-6 h"),
                  c(6, 24, "6-24 h"), c(24, 72, "24-72 h"), c(72, 168, "72-168 h"))

run_ow_cluster_boot_v26 <- function(dt_in, X_in, lam, B = 2000L, seed = 20261221L,
                                    weight_mode = "OW", specs = OUTCOME_SPECS, track_curves = FALSE) {
  A <- as.integer(dt_in$arm == "NIV")
  ft0 <- fit_ridge_logit_v2(X_in, A, lam = lam, support_scale = FALSE)
  ps0 <- ft0$ps
  get_w <- function(a, ps) {
    if (weight_mode == "OW") ifelse(a == 1L, 1.0 - ps, ps)
    else if (weight_mode == "IPTW_TRIM") {
      p1 <- mean(a); keep <- (ps >= 0.05 & ps <= 0.95)
      ifelse(keep, ifelse(a == 1L, p1 / ps, (1 - p1) / (1 - ps)), 0.0)
    } else stop("unknown weight_mode")
  }
  w0 <- get_w(A, ps0)
  n_nz1 <- sum(A == 1L & w0 > 0); n_nz0 <- sum(A == 0L & w0 > 0)
  ess1 <- sum(w0[A == 1L])^2 / sum(w0[A == 1L]^2)
  ess0 <- sum(w0[A == 0L])^2 / sum(w0[A == 0L]^2)

  K <- length(specs)
  Y <- matrix(NA_real_, nrow = nrow(dt_in), ncol = K)
  is_bin <- logical(K)
  for (k in seq_len(K)) { Y[, k] <- as.numeric(dt_in[[specs[[k]]$col]]); is_bin[k] <- specs[[k]]$is_bin }

  eval_Y <- function(a, w, ym) {
    r1 <- numeric(K); r0 <- numeric(K)
    for (k in seq_len(K)) {
      ok1 <- (a == 1L) & !is.na(ym[, k]) & (w > 0); ok0 <- (a == 0L) & !is.na(ym[, k]) & (w > 0)
      r1[k] <- sum(w[ok1] * ym[ok1, k]) / sum(w[ok1]); r0[k] <- sum(w[ok0] * ym[ok0, k]) / sum(w[ok0])
    }
    list(r1 = r1, r0 = r0, rd = r1 - r0, rr = ifelse(is_bin & r0 > 0, r1 / r0, NA_real_))
  }
  pt <- eval_Y(A, w0, Y); cr <- eval_Y(A, rep(1.0, length(A)), Y)

  # Optional curve + piecewise window bootstrap tracking (zero extra refits!)
  if (isTRUE(track_curves)) {
    nh <- length(CURVE_HRS); npw <- length(PW_BINS)
    hf_vec <- dt_in$hrs_fail_prim; hr_vec <- dt_in$hrs_reint_prim
    eval_c <- function(a, w, hfv, hrv) {
      f1 <- f0 <- r1 <- r0 <- numeric(nh)
      for (j in seq_len(nh)) {
        h <- CURVE_HRS[j]
        ff <- as.numeric(hfv > 0 & hfv <= h); rr <- as.numeric(hrv > 0 & hrv <= h)
        f1[j] <- 100 * weighted.mean(ff[a==1], w[a==1]); f0[j] <- 100 * weighted.mean(ff[a==0], w[a==0])
        r1[j] <- 100 * weighted.mean(rr[a==1], w[a==1]); r0[j] <- 100 * weighted.mean(rr[a==0], w[a==0])
      }
      pf1 <- pf0 <- pr1 <- pr0 <- numeric(npw)
      for (j in seq_len(npw)) {
        lo <- as.numeric(PW_BINS[[j]][1]); hi <- as.numeric(PW_BINS[[j]][2])
        ff <- as.numeric(hfv > lo & hfv <= hi); rr <- as.numeric(hrv > lo & hrv <= hi)
        pf1[j] <- 100 * weighted.mean(ff[a==1], w[a==1]); pf0[j] <- 100 * weighted.mean(ff[a==0], w[a==0])
        pr1[j] <- 100 * weighted.mean(rr[a==1], w[a==1]); pr0[j] <- 100 * weighted.mean(rr[a==0], w[a==0])
      }
      list(f1=f1, f0=f0, r1=r1, r0=r0, pf1=pf1, pf0=pf0, pr1=pr1, pr0=pr0)
    }
    c_pt <- eval_c(A, w0, hf_vec, hr_vec)
    bf1 <- bf0 <- br1 <- br0 <- matrix(NA_real_, B, nh)
    bpwf <- bpwr <- matrix(NA_real_, B, npw)
  }

  set.seed(seed)
  cl_list <- split(seq_len(nrow(dt_in)), dt_in$subject_id); n_cl <- length(cl_list)
  boot_rd <- matrix(NA_real_, B, K); boot_rr <- matrix(NA_real_, B, K)
  for (b in seq_len(B)) {
    idx <- unlist(cl_list[sample.int(n_cl, n_cl, replace = TRUE)], use.names = FALSE)
    ab <- A[idx]; if (sum(ab == 1L) < 5L || sum(ab == 0L) < 5L) next
    fb <- try(fit_ridge_logit_v2(X_in[idx, , drop = FALSE], ab, lam = lam, support_scale = FALSE), silent = TRUE)
    if (inherits(fb, "try-error")) next
    wb <- get_w(ab, fb$ps)
    if (sum(wb[ab == 1L] > 0) < 3L || sum(wb[ab == 0L] > 0) < 3L) next
    eb <- eval_Y(ab, wb, Y[idx, , drop = FALSE])
    boot_rd[b, ] <- eb$rd; boot_rr[b, ] <- eb$rr
    if (isTRUE(track_curves)) {
      ec <- eval_c(ab, wb, hf_vec[idx], hr_vec[idx])
      bf1[b, ] <- ec$f1; bf0[b, ] <- ec$f0; br1[b, ] <- ec$r1; br0[b, ] <- ec$r0
      bpwf[b, ] <- ec$pf1 - ec$pf0; bpwr[b, ] <- ec$pr1 - ec$pr0
    }
  }

  res_rows <- vector("list", K)
  for (k in seq_len(K)) {
    mult <- if (is_bin[k]) 100.0 else 1.0
    b_rd <- boot_rd[, k]; b_rd <- b_rd[is.finite(b_rd)]
    se_rd <- sd(b_rd)
    ci_rd <- quantile(b_rd, c(0.025, 0.975), names = FALSE)
    p_wald <- if (is.finite(se_rd) && se_rd > 0) 2 * pnorm(-abs(pt$rd[k] / se_rd)) else NA_real_
    p_emp  <- (1 + 2 * min(sum(b_rd <= 0), sum(b_rd >= 0))) / (length(b_rd) + 1)
    if (is_bin[k]) {
      b_rr <- boot_rr[, k]; b_rr <- b_rr[is.finite(b_rr) & b_rr > 0]
      n_rr_ok <- length(b_rr)
      ci_rr <- if (n_rr_ok >= 20L) quantile(b_rr, c(0.025, 0.975), names = FALSE) else c(NA_real_, NA_real_)
      ev <- calc_evalue(pt$rr[k], ci_rr[1], ci_rr[2])
    } else {
      n_rr_ok <- NA_integer_
      ci_rr <- c(NA_real_, NA_real_)
      ev <- list(ev_point = NA_real_, ev_ci = NA_real_, ev_to_cross_sig_harm = NA_real_, ev_to_rr085_benefit = NA_real_)
    }
    res_rows[[k]] <- data.table(
      outcome_col = specs[[k]]$col, outcome = specs[[k]]$label, is_bin = is_bin[k],
      n = nrow(dt_in), n1 = sum(A == 1L), n0 = sum(A == 0L),
      n_nz = n_nz1 + n_nz0, n_nz1 = n_nz1, n_nz0 = n_nz0,
      ess1 = round(ess1, 1), ess0 = round(ess0, 1),
      p_cols = ncol(X_in) - 1L, p_over_min = round((ncol(X_in) - 1L) / min(sum(A==1L), sum(A==0L)), 3),
      crude_arm1 = round(cr$r1[k] * mult, 2), crude_arm0 = round(cr$r0[k] * mult, 2), crude_diff = round(cr$rd[k] * mult, 2),
      ow_arm1 = round(pt$r1[k] * mult, 2), ow_arm0 = round(pt$r0[k] * mult, 2),
      rd_or_md = round(pt$rd[k] * mult, 2), se = round(se_rd * mult, 2),
      ci_lo = round(ci_rd[1] * mult, 2), ci_hi = round(ci_rd[2] * mult, 2),
      p_val = round(p_wald, 4), p_emp = round(p_emp, 4),
      rr = round(pt$rr[k], 3), rr_lo = round(ci_rr[1], 3), rr_hi = round(ci_rr[2], 3),
      evalue_pt = ev$ev_point, evalue_ci = ev$ev_ci,
      evalue_to_sig_harm = ev$ev_to_cross_sig_harm, evalue_to_rr085 = ev$ev_to_rr085_benefit,
      n_boot_ok = length(b_rd), n_boot_rr_ok = n_rr_ok
    )
  }
  out <- list(table = rbindlist(res_rows), boot_rd = boot_rd, ps = ps0, w = w0, ess1 = ess1, ess0 = ess0)
  if (isTRUE(track_curves)) {
    qcol <- function(m, p) apply(m, 2, quantile, probs = p, na.rm = TRUE, names = FALSE)
    # Effective weighted at-risk sample sizes at each hour (BOTH all failure-free AND in-hospital observable, AUD-05!)
    atrisk_eff1 <- vapply(CURVE_HRS, function(h) { ok <- (A==1 & dt_in$hrs_fail_prim > h); if (!any(ok)) 0 else sum(w0[ok])^2/sum(w0[ok]^2) }, numeric(1L))
    atrisk_eff0 <- vapply(CURVE_HRS, function(h) { ok <- (A==0 & dt_in$hrs_fail_prim > h); if (!any(ok)) 0 else sum(w0[ok])^2/sum(w0[ok]^2) }, numeric(1L))
    atrisk_n1   <- vapply(CURVE_HRS, function(h) sum(A==1 & dt_in$hrs_fail_prim > h), integer(1L))
    atrisk_n0   <- vapply(CURVE_HRS, function(h) sum(A==0 & dt_in$hrs_fail_prim > h), integer(1L))
    inhosp_n1   <- vapply(CURVE_HRS, function(h) sum(A==1 & dt_in$hrs_fail_prim > h & !(dt_in$hosp_mort == 0L & !is.na(dt_in$hosp_los_postT_d) & dt_in$hosp_los_postT_d * 24 <= h)), integer(1L))
    inhosp_n0   <- vapply(CURVE_HRS, function(h) sum(A==0 & dt_in$hrs_fail_prim > h & !(dt_in$hosp_mort == 0L & !is.na(dt_in$hosp_los_postT_d) & dt_in$hosp_los_postT_d * 24 <= h)), integer(1L))
    inhosp_ess1 <- vapply(CURVE_HRS, function(h) { ok <- (A==1 & dt_in$hrs_fail_prim > h & !(dt_in$hosp_mort == 0L & !is.na(dt_in$hosp_los_postT_d) & dt_in$hosp_los_postT_d * 24 <= h)); if (!any(ok)) 0 else sum(w0[ok])^2/sum(w0[ok]^2) }, numeric(1L))
    inhosp_ess0 <- vapply(CURVE_HRS, function(h) { ok <- (A==0 & dt_in$hrs_fail_prim > h & !(dt_in$hosp_mort == 0L & !is.na(dt_in$hosp_los_postT_d) & dt_in$hosp_los_postT_d * 24 <= h)); if (!any(ok)) 0 else sum(w0[ok])^2/sum(w0[ok]^2) }, numeric(1L))
    # Also attach exact in-any-ICU no-fail counts at matching hours for Figure 1A (C06)
    icu_n1 <- vapply(CURVE_HRS, function(h) { r <- obs_state_dt[hour == h & arm_detail == "BiPAP", in_any_icu_nofail_n]; if (length(r)) r[1L] else NA_integer_ }, integer(1L))
    icu_n0 <- vapply(CURVE_HRS, function(h) { r <- obs_state_dt[hour == h & arm_detail == "HFNC",  in_any_icu_nofail_n]; if (length(r)) r[1L] else NA_integer_ }, integer(1L))
    out$curves <- data.table(
      hour = CURVE_HRS,
      bipap_fail_pct = round(c_pt$f1, 2), bipap_fail_lo = round(qcol(bf1, 0.025), 2), bipap_fail_hi = round(qcol(bf1, 0.975), 2),
      hfnc_fail_pct  = round(c_pt$f0, 2), hfnc_fail_lo  = round(qcol(bf0, 0.025), 2), hfnc_fail_hi  = round(qcol(bf0, 0.975), 2),
      rd_fail_pct    = round(c_pt$f1 - c_pt$f0, 2), rd_fail_lo = round(qcol(bf1 - bf0, 0.025), 2), rd_fail_hi = round(qcol(bf1 - bf0, 0.975), 2),
      bipap_reint_pct = round(c_pt$r1, 2), bipap_reint_lo = round(qcol(br1, 0.025), 2), bipap_reint_hi = round(qcol(br1, 0.975), 2),
      hfnc_reint_pct  = round(c_pt$r0, 2), hfnc_reint_lo  = round(qcol(br0, 0.025), 2), hfnc_reint_hi  = round(qcol(br0, 0.975), 2),
      rd_reint_pct    = round(c_pt$r1 - c_pt$r0, 2), rd_reint_lo = round(qcol(br1 - br0, 0.025), 2), rd_reint_hi = round(qcol(br1 - br0, 0.975), 2),
      atrisk_n1 = atrisk_n1, atrisk_n0 = atrisk_n0, atrisk_ess1 = round(atrisk_eff1, 1), atrisk_ess0 = round(atrisk_eff0, 1),
      inhosp_nofail_n1 = inhosp_n1, inhosp_nofail_n0 = inhosp_n0, inhosp_nofail_ess1 = round(inhosp_ess1, 1), inhosp_nofail_ess0 = round(inhosp_ess0, 1),
      in_any_icu_n1 = icu_n1, in_any_icu_n0 = icu_n0
    )
    # R1-M4 / Synthesis: Exploratory 15-point simultaneous 95% confidence band across all nonzero curve hours!
    nz_idx <- which(CURVE_HRS > 0)
    rd_pt_nz <- (c_pt$f1 - c_pt$f0)[nz_idx]
    rd_b_nz  <- (bf1 - bf0)[, nz_idx, drop = FALSE]
    rd_dif   <- sweep(rd_b_nz, 2L, rd_pt_nz, "-")
    rd_se_nz <- apply(rd_dif, 2L, sd, na.rm = TRUE)
    maxZ_b   <- apply(abs(sweep(rd_dif, 2L, rd_se_nz, "/")), 1L, max, na.rm = TRUE)
    crit_sim <- as.numeric(quantile(maxZ_b[is.finite(maxZ_b)], 0.95, names = FALSE))
    out$sim_band <- data.table(
      hour   = CURVE_HRS[nz_idx],
      rd_pp  = round(rd_pt_nz, 2),
      pt_lo  = round(qcol(rd_b_nz, 0.025), 2),
      pt_hi  = round(qcol(rd_b_nz, 0.975), 2),
      se_pp  = round(rd_se_nz, 3),
      crit_95 = round(crit_sim, 3),
      sim_lo = round(rd_pt_nz - crit_sim * rd_se_nz, 2),
      sim_hi = round(rd_pt_nz + crit_sim * rd_se_nz, 2)
    )
    out$piecewise <- rbindlist(lapply(seq_len(npw), function(j) {
      bf <- bpwf[, j]; bf <- bf[is.finite(bf)]; br <- bpwr[, j]; br <- br[is.finite(br)]
      df <- c_pt$pf1[j] - c_pt$pf0[j]; dr <- c_pt$pr1[j] - c_pt$pr0[j]
      cf <- quantile(bf, c(0.025, 0.975), names = FALSE); cr_ci <- quantile(br, c(0.025, 0.975), names = FALSE)
      data.table(window = PW_BINS[[j]][3],
                 fail_bipap_pct = round(c_pt$pf1[j], 2), fail_hfnc_pct = round(c_pt$pf0[j], 2),
                 fail_inc_rd = round(df, 2), fail_lo = round(cf[1], 2), fail_hi = round(cf[2], 2),
                 fail_p = round(2 * pnorm(-abs(df / sd(bf))), 4),
                 reint_bipap_pct = round(c_pt$pr1[j], 2), reint_hfnc_pct = round(c_pt$pr0[j], 2),
                 reint_inc_rd = round(dr, 2), reint_lo = round(cr_ci[1], 2), reint_hi = round(cr_ci[2], 2),
                 reint_p = round(2 * pnorm(-abs(dr / sd(br))), 4))
    }))
  }
  out
}

X_bi  <- s1$ps_bipap$X; X_niv <- s1$ps_niv$X
lam_bi <- s1$ps_bipap$chosen_lam; lam_niv <- s1$ps_niv$chosen_lam

res_bi_2000  <- run_ow_cluster_boot_v26(d_bi,  X_bi,  lam = lam_bi,  B = 2000L, seed = 20261220L, track_curves = TRUE)
res_niv_2000 <- run_ow_cluster_boot_v26(d_niv, X_niv, lam = lam_niv, B = 2000L, seed = 20261221L, track_curves = FALSE)

# AUD-02: Paired same-bootstrap coding-rule contrast (Naive derived.ventilation RD minus AC-IMV RD, B=2,000)!
idx_f72_ac <- which(res_bi_2000$table$outcome_col == "fail_72h_prim")
idx_f72_nv <- which(res_bi_2000$table$outcome_col == "fail_72h_naive")
idx_r72_ac <- which(res_bi_2000$table$outcome_col == "reint_prim_72h")
idx_r72_nv <- which(res_bi_2000$table$outcome_col == "reint_72h_naive")
mk_paired_row <- function(lbl, i_nv, i_ac) {
  d_boot <- (res_bi_2000$boot_rd[, i_nv] - res_bi_2000$boot_rd[, i_ac]) * 100
  d_boot <- d_boot[is.finite(d_boot)]
  pt_nv  <- res_bi_2000$table$rd_or_md[i_nv]; pt_ac <- res_bi_2000$table$rd_or_md[i_ac]
  d_pt   <- pt_nv - pt_ac
  ci_d   <- quantile(d_boot, c(0.025, 0.975), names = FALSE)
  data.table(
    endpoint = lbl, naive_rd_pp = pt_nv, acimv_rd_pp = pt_ac,
    paired_diff_naive_minus_acimv_pp = round(d_pt, 2),
    paired_se_pp = round(sd(d_boot), 2),
    paired_ci_lo = round(ci_d[1], 2), paired_ci_hi = round(ci_d[2], 2),
    paired_p_wald = round(2 * pnorm(-abs(d_pt / sd(d_boot))), 6),
    paired_p_emp  = round((1 + 2 * min(sum(d_boot <= 0), sum(d_boot >= 0))) / (length(d_boot) + 1), 6),
    n_boot_ok = length(d_boot)
  )
}
paired_coding_dt <- rbindlist(list(
  mk_paired_row("72-h Composite Failure (Naive - AC-IMV)", idx_f72_nv, idx_f72_ac),
  mk_paired_row("72-h Airway Event (Naive - AC-IMV)",      idx_r72_nv, idx_r72_ac)
))
cat("  [AUD-02] Paired Same-Bootstrap Rule Contrast (Naive - AC-IMV, B=2,000):\n")
print(paired_coding_dt)
fwrite(paired_coding_dt, file.path(V26_RES, "mimic_paired_coding_diff_v26.csv"))

# F5: Fixed-Primary-Weight Decomposition of the +8.32 pp Naive-vs-AC-IMV Contrast (never re-normalized within band!)
dec_tmp <- copy(d_bi)
dec_tmp[, decomp_group := fifelse(arm_detail == "HFNC", "HFNC",
                          fifelse(has_v21 & !is.na(in_v21_primary) & !in_v21_primary, "new_BiPAP", "legacy_BiPAP"))]
dec_tmp[, decomp_era   := fifelse(grepl("^2008|^2011", anchor_year_group), "early_anchor_2008_2013", "later_anchor_2014_2022")]
dec_tmp[, ow_mass_pct  := 100 * ow_v2 / sum(ow_v2), by = arm_detail]
dec_tmp[, d_airway     := reint_72h_naive - reint_prim_72h]
dec_tmp[, d_fail       := fail_72h_naive  - fail_72h_prim]
stopifnot(all(dec_tmp$d_airway >= 0L), all(dec_tmp$d_fail >= 0L))
mk_decomp <- function(by_cols) {
  dec_tmp[, .(
    n = .N,
    arm_ow_pct         = round(sum(ow_mass_pct), 2),
    airway_disagree_n  = sum(d_airway),
    composite_change_n = sum(d_fail),
    airway_shift_pp    = round(sum(ow_mass_pct * d_airway), 3),
    composite_shift_pp = round(sum(ow_mass_pct * d_fail), 3),
    signed_fail_pp     = round(sum(ow_mass_pct * d_fail * ifelse(arm_detail == "BiPAP", 1, -1)), 3),
    signed_early6_pp   = round(sum(ow_mass_pct * as.integer(hrs_fail_prim <= 6.0) * ifelse(arm_detail == "BiPAP", 1, -1)), 3)
  ), by = by_cols]
}
decomp_grp_dt <- mk_decomp("decomp_group")[order(decomp_group)]
decomp_era_dt <- mk_decomp(c("decomp_group", "decomp_era"))[order(decomp_group, decomp_era)]
stopifnot(abs(sum(decomp_grp_dt$signed_fail_pp) - paired_coding_dt[1L, paired_diff_naive_minus_acimv_pp]) < 0.015)
cat("  [F5] Fixed-Primary-Weight Decomposition of Naive - AC-IMV Shift:\n")
print(decomp_grp_dt)
fwrite(decomp_grp_dt, file.path(V26_RES, "mimic_rule_diff_decomposition_v26.csv"))
fwrite(decomp_era_dt, file.path(V26_RES, "mimic_rule_diff_decomposition_era_v26.csv"))

# Hospital-Survivor-Only LOS using EXACT GLOBAL PRIMARY OW WEIGHTS (B=2,000, refitting global PS inside
# every cluster bootstrap replicate so Table 2.4 Part A and Part B agree to 0.00 d — ZERO subset-refit drift!)
run_global_ow_survivor_los <- function(dt_in, X_in, lam, B = 2000L, seed = 20261229L) {
  A <- as.integer(dt_in$arm == "NIV"); surv <- (dt_in$hosp_mort == 0L)
  specs <- list(list(col = "hosp_los_postT_d", label = "Survivor Post-T Hospital LOS (Global OW, days)"),
                list(col = "icu_los_postT_d",  label = "Survivor Post-T ICU LOS (Global OW, days)"))
  Y <- cbind(as.numeric(dt_in$hosp_los_postT_d), as.numeric(dt_in$icu_los_postT_d))
  fit0 <- fit_ridge_logit_v2(X_in, A, lam = lam, support_scale = FALSE)
  w0 <- ifelse(A == 1L, 1.0 - fit0$ps, fit0$ps)
  eval_s <- function(a, w, sv, Ym) {
    m1 <- (a == 1L & sv); m0 <- (a == 0L & sv)
    r1 <- r0 <- numeric(2L)
    for (k in 1:2) {
      ok1 <- m1 & !is.na(Ym[, k]); ok0 <- m0 & !is.na(Ym[, k])
      r1[k] <- sum(w[ok1] * Ym[ok1, k]) / sum(w[ok1])
      r0[k] <- sum(w[ok0] * Ym[ok0, k]) / sum(w[ok0])
    }
    list(r1 = r1, r0 = r0, rd = r1 - r0)
  }
  pt <- eval_s(A, w0, surv, Y)
  cr <- eval_s(A, rep(1.0, nrow(dt_in)), surv, Y)
  set.seed(seed); cl <- split(seq_len(nrow(dt_in)), dt_in$subject_id); n_cl <- length(cl)
  bm <- matrix(NA_real_, B, 2L)
  for (b in seq_len(B)) {
    idx <- unlist(cl[sample.int(n_cl, n_cl, replace = TRUE)], use.names = FALSE)
    ab <- A[idx]; if (sum(ab == 1L) < 5L || sum(ab == 0L) < 5L) next
    fb <- try(fit_ridge_logit_v2(X_in[idx, , drop = FALSE], ab, lam = lam, support_scale = FALSE), silent = TRUE)
    if (inherits(fb, "try-error")) next
    wb <- ifelse(ab == 1L, 1.0 - fb$ps, fb$ps)
    bm[b, ] <- eval_s(ab, wb, surv[idx], Y[idx, , drop = FALSE])$rd
  }
  ess1 <- sum(w0[A==1 & surv])^2 / sum(w0[A==1 & surv]^2)
  ess0 <- sum(w0[A==0 & surv])^2 / sum(w0[A==0 & surv]^2)
  rbindlist(lapply(1:2, function(k) {
    bk <- bm[, k]; bk <- bk[is.finite(bk)]
    se <- sd(bk); ci <- quantile(bk, c(0.025, 0.975), names = FALSE)
    data.table(
      outcome_col = specs[[k]]$col, outcome = specs[[k]]$label, is_bin = FALSE,
      n = sum(surv), n1 = sum(A==1 & surv), n0 = sum(A==0 & surv),
      ess1 = round(ess1, 1), ess0 = round(ess0, 1),
      crude_arm1 = round(cr$r1[k], 2), crude_arm0 = round(cr$r0[k], 2), crude_diff = round(cr$rd[k], 2),
      ow_arm1 = round(pt$r1[k], 2), ow_arm0 = round(pt$r0[k], 2), rd_or_md = round(pt$rd[k], 2),
      se = round(se, 2), ci_lo = round(ci[1], 2), ci_hi = round(ci[2], 2),
      p_val = round(2 * pnorm(-abs(pt$rd[k] / se)), 4),
      p_emp = round((1 + 2 * min(sum(bk <= 0), sum(bk >= 0))) / (length(bk) + 1), 4),
      rr = NA_real_, rr_lo = NA_real_, rr_hi = NA_real_,
      evalue_pt = NA_real_, evalue_ci = NA_real_, evalue_to_sig_harm = NA_real_, evalue_to_rr085 = NA_real_,
      n_boot_ok = length(bk)
    )
  }))
}
res_surv_los <- list(table = run_global_ow_survivor_los(d_bi, X_bi, lam = lam_bi, B = 2000L, seed = 20261229L))
surv_med_dt <- d_bi[, .(
  group = ifelse(hosp_mort == 0L, "Hospital_Survivors", "Hospital_Decedents"),
  arm_detail = arm_detail, hosp_los = hosp_los_postT_d, icu_los = icu_los_postT_d, w = ow_v2
)][, .(n = .N, hlos_crude_med_iqr = fmt_med_iqr(hosp_los, 1L), hlos_ow_med_iqr = fmt_w_med_iqr(hosp_los, w, 1L),
       hlos_ow_mean = round(weighted.mean(hosp_los, w, na.rm=TRUE), 2), n_gt30d = sum(hosp_los > 30, na.rm=TRUE),
       ilos_ow_med_iqr = fmt_w_med_iqr(icu_los, w, 1L)), by = .(group, arm_detail)][order(group, arm_detail)]
fwrite(surv_med_dt, file.path(V26_RES, "mimic_survivor_decedent_los_v26.csv"))
fwrite(res_surv_los$table, file.path(V26_RES, "mimic_survivor_los_boot_v26.csv"))

cat(sprintf("\n=== PRIMARY RESULT (v2.6 AC-IMV, B=2,000): MIMIC-IV Pure BiPAP vs HFNC (n=%d) ===\n", nrow(d_bi)))
print(res_bi_2000$table[, .(outcome_col, ow_arm1, ow_arm0, rd_or_md, ci_lo, ci_hi, p_val, p_emp, rr)])
cat("\n=== PIECEWISE TIME-WINDOW INCREMENTS (B=2,000) ===\n")
print(res_bi_2000$piecewise)

fwrite(res_bi_2000$table,     file.path(V26_RES, "mimic_primary_bipap_outcomes_v26.csv"))
fwrite(res_niv_2000$table,    file.path(V26_RES, "mimic_secondary_niv_outcomes_v26.csv"))
fwrite(res_bi_2000$curves,    file.path(V26_RES, "mimic_bipap_ow_168h_curves_ci_v26.csv"))
fwrite(res_bi_2000$sim_band,  file.path(V26_RES, "mimic_bipap_ow_168h_simband_v26.csv"))
fwrite(res_bi_2000$piecewise, file.path(V26_RES, "mimic_bipap_piecewise_windows_v26.csv"))

# ------------------------------------------------------------------------------
# STEP 3: Augmented Overlap-Weighting (AOW, R1-M5) + Section 3 Fixed-Target Standardization + Direct CPAP Support on ATO (R3-M7)
# ------------------------------------------------------------------------------
cat("\n[3/8] Running B=2,000 Augmented Overlap-Weighting (AOW), Fixed-Target Standardization CIs & CPAP-on-ATO support...\n")

run_aow_ato_v26 <- function(dt_in, X_in, y_col, lam_ps, lam_out = 0.05, B = 2000L, seed = 20261222L) {
  A <- as.integer(dt_in$arm == "NIV"); y <- as.numeric(dt_in[[y_col]])
  calc_one <- function(X, a, yv) {
    ps <- fit_ridge_logit_v2(X, a, lam = lam_ps)$ps
    f1 <- fit_ridge_logit_v2(X[a == 1L, , drop = FALSE], yv[a == 1L], lam = lam_out)
    f0 <- fit_ridge_logit_v2(X[a == 0L, , drop = FALSE], yv[a == 0L], lam = lam_out)
    m1 <- predict_ridge_logit_v2(f1, X); m0 <- predict_ridge_logit_v2(f0, X)
    h_wt <- ps * (1.0 - ps)
    est1 <- sum(h_wt * m1 + (1.0 - ps) * a * (yv - m1)) / sum(h_wt)
    est0 <- sum(h_wt * m0 + ps * (1.0 - a) * (yv - m0)) / sum(h_wt)
    c(est1 = est1 * 100, est0 = est0 * 100, rd = (est1 - est0) * 100)
  }
  pt <- calc_one(X_in, A, y)
  # R1-m4 / R3-m2: Patient-clustered 5-fold CV WITH strict within-fold imputation, centering & spline preprocessing!
  cal1 <- cv_calib_ridge(y = y[A == 1L], lam = lam_out, seed = seed + 1L,
                         cluster_id = dt_in$subject_id[A == 1L], dt_in = dt_in[A == 1L], x_mode = "full")
  cal0 <- cv_calib_ridge(y = y[A == 0L], lam = lam_out, seed = seed + 2L,
                         cluster_id = dt_in$subject_id[A == 0L], dt_in = dt_in[A == 0L], x_mode = "full")
  set.seed(seed); cl <- split(seq_len(nrow(dt_in)), dt_in$subject_id); n_cl <- length(cl)
  br <- numeric(B)
  for (b in seq_len(B)) {
    idx <- unlist(cl[sample.int(n_cl, n_cl, replace = TRUE)], use.names = FALSE)
    ab <- A[idx]; yvb <- y[idx]
    if (sum(ab==1 & yvb==1) < 2L || sum(ab==0 & yvb==1) < 2L) { br[b] <- NA_real_; next }
    o <- try(calc_one(X_in[idx, , drop = FALSE], ab, yvb), silent = TRUE)
    br[b] <- if (inherits(o, "try-error")) NA_real_ else o["rd"]
  }
  br <- br[is.finite(br)]
  ci <- quantile(br, c(0.025, 0.975), names = FALSE)
  list(estimator = "Augmented Overlap-Weighting (AOW) Sensitivity Analysis",
       est1 = round(pt["est1"], 2), est0 = round(pt["est0"], 2), rd = round(pt["rd"], 2),
       ci_lo = round(ci[1], 2), ci_hi = round(ci[2], 2), p_val = round(2 * pnorm(-abs(pt["rd"] / sd(br))), 4),
       lam_ps = lam_ps, lam_out = lam_out, n_boot_ok = length(br),
       calib_bipap = cal1, calib_hfnc = cal0)
}
aow_fail72 <- run_aow_ato_v26(d_bi, X_bi, "fail_72h_prim", lam_ps = lam_bi, lam_out = 0.05, B = 2000L, seed = 20261222L)
aow_m28    <- run_aow_ato_v26(d_bi, X_bi, "death_28d",     lam_ps = lam_bi, lam_out = 0.05, B = 2000L, seed = 20261223L)
cat(sprintf("  AOW Sensitivity (B=2,000): 72h Fail RD=%+.2f (%+.2f, %+.2f, p=%.4f; BiPAP AUC=%.3f slope=%.3f | HFNC AUC=%.3f slope=%.3f)\n",
            aow_fail72$rd, aow_fail72$ci_lo, aow_fail72$ci_hi, aow_fail72$p_val,
            aow_fail72$calib_bipap$auc, aow_fail72$calib_bipap$cal_slope,
            aow_fail72$calib_hfnc$auc, aow_fail72$calib_hfnc$cal_slope))

# Section 3 Fixed-Target Standardization WITH B=2,000 patient-clustered bootstrap 95% CIs + DIRECT CPAP-on-ATO support (R3-M7)!
X_niv_all <- build_mimic_X_v26(d_niv, mode = "full")
bi_idx_in_niv <- which(d_niv$arm_detail %in% c("BiPAP", "HFNC"))
stopifnot(identical(d_niv$stay_id[bi_idx_in_niv], d_bi$stay_id))

# C07 / V08: Evaluate CPAP support on BiPAP-vs-HFNC ATO target using BOTH:
#   (a) EXACT frozen primary 66-col transform (fit_mimic_X_transform_v26(d_bi)), verified max|X_diff| < 1e-10, AND
#   (b) Legacy parsimonious comparison!
X_niv_pars <- build_mimic_X_v26(d_niv, mode = "parsimonious")
ps_cp_all  <- fit_ridge_logit_v2(X_niv_pars, as.integer(d_niv$arm_detail == "CPAP"), lam = 0.010)$ps
hw_bi_ato  <- d_bi$ps_v2 * (1.0 - d_bi$ps_v2)
ps_cp_on_bi <- ps_cp_all[bi_idx_in_niv]
ps_cp_in_cp <- ps_cp_all[d_niv$arm_detail == "CPAP"]

# (a) Exact primary-model frozen transform -> CPAP importance weights on primary ATO target!
fx_prim <- fit_mimic_X_transform_v26(d_bi, mode = "full")
stopifnot(max(abs(fx_prim$X - X_bi)) < 1e-10)
fit_prim_exact <- fit_ridge_logit_v2(fx_prim$X, as.integer(d_bi$arm_detail == "BiPAP"), lam = lam_bi)
stopifnot(max(abs(fit_prim_exact$ps - d_bi$ps_v2)) < 1e-10)
X_cp_exact  <- apply_mimic_X_transform_v26(fx_prim, d_niv[arm_detail == "CPAP"])
ps_bi_on_cp_exact <- predict_ridge_logit_v2(fit_prim_exact, X_cp_exact)
w_cp_to_ato_exact <- ((1.0 - ps_cp_in_cp) / pmax(ps_cp_in_cp, 1e-4)) * (ps_bi_on_cp_exact * (1.0 - ps_bi_on_cp_exact))
cpap_ess_exact  <- sum(w_cp_to_ato_exact)^2 / sum(w_cp_to_ato_exact^2)
cpap_top5_exact <- round(100 * sum(sort(w_cp_to_ato_exact, decreasing = TRUE)[1:5]) / sum(w_cp_to_ato_exact), 2)

# (b) Parsimonious approximation (kept strictly for audit comparison)
ps_bi_fit_pars <- fit_ridge_logit_v2(X_niv_pars[bi_idx_in_niv, , drop = FALSE], as.integer(d_bi$arm_detail == "BiPAP"), lam = 0.010)
ps_bi_on_cp_pars <- predict_ridge_logit_v2(ps_bi_fit_pars, X_niv_pars[d_niv$arm_detail == "CPAP", , drop = FALSE])
w_cp_to_ato_pars <- ((1.0 - ps_cp_in_cp) / pmax(ps_cp_in_cp, 1e-4)) * (ps_bi_on_cp_pars * (1.0 - ps_bi_on_cp_pars))
cpap_ess_pars  <- sum(w_cp_to_ato_pars)^2 / sum(w_cp_to_ato_pars^2)
cpap_top5_pars <- round(100 * sum(sort(w_cp_to_ato_pars, decreasing = TRUE)[1:5]) / sum(w_cp_to_ato_pars), 2)

d_cp_vs_bi <- d_niv[arm_detail %in% c("CPAP", "BiPAP")]
ps_cp_bi <- fit_ridge_logit_v2(build_mimic_X_v26(d_cp_vs_bi, mode = "parsimonious"),
                               as.integer(d_cp_vs_bi$arm_detail == "CPAP"), lam = 0.010)$ps
cpap_pos_diag <- list(
  n_cpap = sum(d_niv$arm_detail == "CPAP"),
  cpap_raw_fail72_n = sum(d_niv$arm_detail == "CPAP" & d_niv$fail_72h_prim == 1L),
  cpap_raw_reint72_n = sum(d_niv$arm_detail == "CPAP" & d_niv$reint_prim_72h == 1L),
  cpap_raw_death_wo_reint72_n = sum(d_niv$arm_detail == "CPAP" & d_niv$death_wo_reint_72h == 1L),
  cpap_raw_mort28_n = sum(d_niv$arm_detail == "CPAP" & d_niv$death_28d == 1L),
  cpap_vs_bipap_ps_cs_05_95_pct = round(100 * mean(ps_cp_bi >= 0.05 & ps_cp_bi <= 0.95), 1),
  cpap_vs_bipap_ps_med_cpap = round(median(ps_cp_bi[d_cp_vs_bi$arm_detail == "CPAP"]), 3),
  cpap_vs_bipap_ps_med_bipap = round(median(ps_cp_bi[d_cp_vs_bi$arm_detail == "BiPAP"]), 3),
  ato_target_p_cpap_med = round(w_quantile(ps_cp_on_bi, hw_bi_ato, 0.5), 3),
  ato_target_p_cpap_iqr = fmt_w_med_iqr(ps_cp_on_bi, hw_bi_ato, 3L),
  ato_target_p_cpap_lt005_pct = round(100 * weighted.mean(ps_cp_on_bi < 0.05, hw_bi_ato), 1),
  ato_target_p_cpap_lt010_pct = round(100 * weighted.mean(ps_cp_on_bi < 0.10, hw_bi_ato), 1),
  cpap_reweighted_to_ato_ess_exact = round(cpap_ess_exact, 2),
  cpap_reweighted_top5_wt_pct_exact = cpap_top5_exact,
  cpap_reweighted_to_ato_ess_parsimonious = round(cpap_ess_pars, 2),
  cpap_reweighted_top5_wt_pct_parsimonious = cpap_top5_pars
)
cat(sprintf("  [C07 / V08] CPAP Support on Exact Primary ATO Target: ATO-wt med P(CPAP|X)=%.3f | P<0.05=%.1f%% | Exact Primary-Model CPAP->ATO ESS=%.2f (top-5=%.2f%%) | Parsimonious ESS=%.2f (top-5=%.2f%%)\n",
            cpap_pos_diag$ato_target_p_cpap_med, cpap_pos_diag$ato_target_p_cpap_lt005_pct,
            cpap_pos_diag$cpap_reweighted_to_ato_ess_exact, cpap_pos_diag$cpap_reweighted_top5_wt_pct_exact,
            cpap_pos_diag$cpap_reweighted_to_ato_ess_parsimonious, cpap_pos_diag$cpap_reweighted_top5_wt_pct_parsimonious))

# F7: Align target weights h(X) STRICTLY to the 671-row primary PS basis (X_bi) inside point & bootstrap!
X_ps_all <- matrix(NA_real_, nrow(X_niv_all), ncol(X_bi))
X_ps_all[bi_idx_in_niv, ] <- X_bi
ps_orig_862sub <- fit_ridge_logit_v2(X_niv_all[bi_idx_in_niv, , drop = FALSE], as.integer(d_bi$arm_detail == "BiPAP"), lam = lam_bi)$ps
ps_algn_671    <- fit_ridge_logit_v2(X_bi, as.integer(d_bi$arm_detail == "BiPAP"), lam = lam_bi)$ps
stopifnot(max(abs(ps_algn_671 - d_bi$ps_v2)) < 1e-10)
norm_hw <- function(p) p * (1.0 - p) / sum(p * (1.0 - p))

eval_ft_one <- function(X_n, X_ps, arm_det, y_mat, lam_ps = 0.003, lam_out = 0.05) {
  bi_m <- (arm_det %in% c("BiPAP", "HFNC"))
  X_t  <- X_n[bi_m, , drop = FALSE]; a_t <- as.integer(arm_det[bi_m] == "BiPAP")
  ps_t <- fit_ridge_logit_v2(X_ps[bi_m, , drop = FALSE], a_t, lam = lam_ps)$ps
  hw   <- ps_t * (1.0 - ps_t)
  res  <- numeric(ncol(y_mat) * 7L)
  for (k in seq_len(ncol(y_mat))) {
    yv <- y_mat[, k]
    p_bi  <- predict_ridge_logit_v2(fit_ridge_logit_v2(X_n[arm_det=="BiPAP", , drop=FALSE], yv[arm_det=="BiPAP"], lam=lam_out), X_t)
    p_cp  <- predict_ridge_logit_v2(fit_ridge_logit_v2(X_n[arm_det=="CPAP",  , drop=FALSE], yv[arm_det=="CPAP"],  lam=lam_out), X_t)
    p_nv  <- predict_ridge_logit_v2(fit_ridge_logit_v2(X_n[arm_det!="HFNC",  , drop=FALSE], yv[arm_det!="HFNC"],  lam=lam_out), X_t)
    p_hf  <- predict_ridge_logit_v2(fit_ridge_logit_v2(X_n[arm_det=="HFNC",  , drop=FALSE], yv[arm_det=="HFNC"],  lam=lam_out), X_t)
    r_bi <- 100*weighted.mean(p_bi, hw); r_cp <- 100*weighted.mean(p_cp, hw)
    r_nv <- 100*weighted.mean(p_nv, hw); r_hf <- 100*weighted.mean(p_hf, hw)
    res[((k-1L)*7L + 1L):(k*7L)] <- c(r_bi, r_cp, r_nv, r_hf, r_bi - r_hf, r_cp - r_hf, r_nv - r_hf)
  }
  res
}
ft_cols <- c("fail_72h_prim", "reint_prim_72h", "death_28d")
Y_ft <- as.matrix(d_niv[, ..ft_cols])
ft_pt_unaligned <- eval_ft_one(X_niv_all, X_niv_all, d_niv$arm_detail, Y_ft, lam_ps = lam_bi)
ft_pt           <- eval_ft_one(X_niv_all, X_ps_all,  d_niv$arm_detail, Y_ft, lam_ps = lam_bi)
target_mass_dt  <- data.table(
  max_PS_diff              = round(max(abs(ps_algn_671 - ps_orig_862sub)), 6),
  max_mass_diff            = round(max(abs(norm_hw(ps_algn_671) - norm_hw(ps_orig_862sub))), 6),
  total_variation_dist     = round(0.5 * sum(abs(norm_hw(ps_algn_671) - norm_hw(ps_orig_862sub))), 6),
  cpap_vs_hfnc_fail72_orig = round(ft_pt_unaligned[6L], 4),
  cpap_vs_hfnc_fail72_algn = round(ft_pt[6L], 4),
  cpap_vs_hfnc_diff_pp     = round(ft_pt[6L] - ft_pt_unaligned[6L], 4)
)
cat(sprintf("  [F7] Target-Mass Alignment (671-row primary basis vs 862-row subset): max|PS|=%.5f | TV=%.5f | CPAP-HFNC 72h RD: %.4f -> %.4f (diff %+.4f pp)\n",
            target_mass_dt$max_PS_diff, target_mass_dt$total_variation_dist,
            target_mass_dt$cpap_vs_hfnc_fail72_orig, target_mass_dt$cpap_vs_hfnc_fail72_algn, target_mass_dt$cpap_vs_hfnc_diff_pp))
fwrite(target_mass_dt, file.path(V26_RES, "mimic_target_mass_alignment_v26.csv"))

set.seed(20261224L)
cl_niv <- split(seq_len(nrow(d_niv)), d_niv$subject_id); n_cl_niv <- length(cl_niv)
B_ft <- 2000L
ft_boot <- matrix(NA_real_, B_ft, length(ft_pt))
for (b in seq_len(B_ft)) {
  idx <- unlist(cl_niv[sample.int(n_cl_niv, n_cl_niv, replace = TRUE)], use.names = FALSE)
  ad <- d_niv$arm_detail[idx]
  if (sum(ad=="BiPAP") < 10L || sum(ad=="CPAP") < 10L || sum(ad=="HFNC") < 10L) next
  o <- try(eval_ft_one(X_niv_all[idx, , drop = FALSE], X_ps_all[idx, , drop = FALSE], ad, Y_ft[idx, , drop = FALSE], lam_ps = lam_bi), silent = TRUE)
  if (!inherits(o, "try-error")) ft_boot[b, ] <- o
}
fixed_target_dt <- rbindlist(lapply(seq_along(ft_cols), function(k) {
  off <- (k - 1L) * 7L
  ci_bi <- quantile(ft_boot[, off+5L], c(0.025, 0.975), na.rm=TRUE, names=FALSE)
  ci_cp <- quantile(ft_boot[, off+6L], c(0.025, 0.975), na.rm=TRUE, names=FALSE)
  ci_nv <- quantile(ft_boot[, off+7L], c(0.025, 0.975), na.rm=TRUE, names=FALSE)
  data.table(
    outcome = ft_cols[k], target_pop = "Primary_BiPAP_vs_HFNC_ATO_Target", lam_out = 0.05,
    BiPAP_std_pct = round(ft_pt[off+1L], 2), CPAP_std_pct = round(ft_pt[off+2L], 2),
    TotalNIV_std_pct = round(ft_pt[off+3L], 2), HFNC_std_pct = round(ft_pt[off+4L], 2),
    RD_BiPAP_vs_HFNC = round(ft_pt[off+5L], 2), RD_BiPAP_CI = sprintf("(%+.2f, %+.2f)", ci_bi[1], ci_bi[2]),
    RD_CPAP_vs_HFNC  = round(ft_pt[off+6L], 2), RD_CPAP_CI  = sprintf("(%+.2f, %+.2f)", ci_cp[1], ci_cp[2]),
    RD_TotalNIV_vs_HFNC = round(ft_pt[off+7L], 2), RD_TotalNIV_CI = sprintf("(%+.2f, %+.2f)", ci_nv[1], ci_nv[2]),
    n_boot_ok = sum(is.finite(ft_boot[, off+5L]))
  )
}))
print(fixed_target_dt)
fwrite(fixed_target_dt, file.path(V26_RES, "mimic_fixed_target_standardization_v26.csv"))

# ------------------------------------------------------------------------------
# STEP 4: Target Population Profile Comparison (Crude vs ATO vs Trimmed ATE vs Dropped n=92)
# ------------------------------------------------------------------------------
cat("\n[4/8] Computing Target Population Comparison Table (R1-M6, R2-M2)...\n")
A_bi <- as.integer(d_bi$arm == "NIV"); ps_bi <- d_bi$ps_v2; w_ow <- d_bi$ow_v2
keep_cs <- (ps_bi >= 0.05 & ps_bi <= 0.95)
w_iptw  <- ifelse(keep_cs, ifelse(A_bi==1, mean(A_bi)/ps_bi, (1-mean(A_bi))/(1-ps_bi)), 0.0)
pop_prof <- rbindlist(list(
  d_bi[, .(Pop = sprintf("1_Unweighted_Full (n=%d)", nrow(d_bi)), n = .N, hypercap_pct = round(100*mean(co2_3cat=="1_Hypercap"),1),
           surg_pct = round(100*mean(adm_cat!="1_Medical"),1), surg_urg_pct = round(100*mean(adm_cat=="3_Surgical_Urgent"),1),
           age_med = round(median(age),1), sofa_med = round(median(sofa_preC),1),
           fail72_pct = round(100*mean(fail_72h_prim),1), mort28_pct = round(100*mean(death_28d),1)), by = arm_detail],
  d_bi[, .(Pop = sprintf("2_ATO_Overlap_Target (ESS %.1f/%.1f)", res_bi_2000$ess1, res_bi_2000$ess0), n = .N,
           hypercap_pct = round(100*weighted.mean(co2_3cat=="1_Hypercap", ow_v2),1),
           surg_pct = round(100*weighted.mean(adm_cat!="1_Medical", ow_v2),1),
           surg_urg_pct = round(100*weighted.mean(adm_cat=="3_Surgical_Urgent", ow_v2),1),
           age_med = round(w_quantile(age, ow_v2, 0.5),1), sofa_med = round(w_quantile(sofa_preC, ow_v2, 0.5),1),
           fail72_pct = round(100*weighted.mean(fail_72h_prim, ow_v2),1), mort28_pct = round(100*weighted.mean(death_28d, ow_v2),1)), by = arm_detail],
  d_bi[keep_cs, .(Pop = sprintf("3_Trimmed_IPTW_ATE (n=%d kept)", sum(keep_cs)), n = .N,
                  hypercap_pct = round(100*weighted.mean(co2_3cat=="1_Hypercap", w_iptw[keep_cs & d_bi$arm_detail==.BY$arm_detail]),1),
                  surg_pct = round(100*weighted.mean(adm_cat!="1_Medical", w_iptw[keep_cs & d_bi$arm_detail==.BY$arm_detail]),1),
                  surg_urg_pct = round(100*weighted.mean(adm_cat=="3_Surgical_Urgent", w_iptw[keep_cs & d_bi$arm_detail==.BY$arm_detail]),1),
                  age_med = round(w_quantile(age, w_iptw[keep_cs & d_bi$arm_detail==.BY$arm_detail], 0.5),1),
                  sofa_med = round(w_quantile(sofa_preC, w_iptw[keep_cs & d_bi$arm_detail==.BY$arm_detail], 0.5),1),
                  fail72_pct = round(100*weighted.mean(fail_72h_prim, w_iptw[keep_cs & d_bi$arm_detail==.BY$arm_detail]),1),
                  mort28_pct = round(100*weighted.mean(death_28d, w_iptw[keep_cs & d_bi$arm_detail==.BY$arm_detail]),1)), by = arm_detail],
  d_bi[!keep_cs, .(Pop = sprintf("4_Dropped_ExtremePS (n=%d, ps<0.05 or >0.95)", sum(!keep_cs)), n = .N,
                   hypercap_pct = round(100*mean(co2_3cat=="1_Hypercap"),1),
                   surg_pct = round(100*mean(adm_cat!="1_Medical"),1),
                   surg_urg_pct = round(100*mean(adm_cat=="3_Surgical_Urgent"),1),
                   age_med = round(median(age),1), sofa_med = round(median(sofa_preC),1),
                   fail72_pct = round(100*mean(fail_72h_prim),1), mort28_pct = round(100*mean(death_28d),1)), by = arm_detail]
))
fwrite(pop_prof, file.path(V26_RES, "mimic_target_population_profile_v26.csv"))

# ------------------------------------------------------------------------------
# STEP 5: Comprehensive Repaired Sensitivity Matrix — UNIFIED B = 2,000 EVERYWHERE!
# ------------------------------------------------------------------------------
cat("\n[5/8] Running COMPLETE repaired sensitivity matrix (UNIFIED B=2,000, S4c, Landmarks, Fixed S7b/S7c)...\n")
SENS_OUTS <- list(
  list(col = "fail_72h_prim",  label = "fail_72h",  is_bin = TRUE),
  list(col = "reint_prim_72h", label = "reint_72h", is_bin = TRUE),
  list(col = "death_28d",      label = "death_28d", is_bin = TRUE)
)

run_sens_v26 <- function(tag, dt_sub, lam = 0.003, mode = "full", weight_mode = "OW",
                         add_cxr = FALSE, add_cxr_miss = FALSE, add_miss_ind = FALSE,
                         role = "locked_v22_spec", seed = 100L) {
  X_s <- build_mimic_X_v26(dt_sub, mode = mode, add_cxr = add_cxr, add_cxr_miss = add_cxr_miss, add_miss_ind = add_miss_ind)
  out <- run_ow_cluster_boot_v26(dt_sub, X_s, lam = lam, B = 2000L, seed = seed,
                                 weight_mode = weight_mode, specs = SENS_OUTS)
  t <- out$table
  t[, `:=`(analysis = tag, analysis_role = role, ps_spec = mode, lam_used = lam, weight_type = weight_mode, source_key = "fresh_boot_2000")]
  t
}

# R1-M6 Unconditional Preprocessing Bootstrap (rebuilds imputation, centering & splines INSIDE every bootstrap draw!)
run_uncond_preproc_boot_v26 <- function(dt_in, lam, B = 2000L, seed = 131L) {
  A <- as.integer(dt_in$arm == "NIV")
  X0 <- build_mimic_X_v26(dt_in, mode = "full")
  ft0 <- fit_ridge_logit_v2(X0, A, lam = lam, support_scale = FALSE)
  w0  <- ifelse(A == 1L, 1.0 - ft0$ps, ft0$ps)
  ess1 <- sum(w0[A==1])^2 / sum(w0[A==1]^2); ess0 <- sum(w0[A==0])^2 / sum(w0[A==0]^2)
  Y <- cbind(as.numeric(dt_in$fail_72h_prim), as.numeric(dt_in$reint_prim_72h), as.numeric(dt_in$death_28d))
  eval_3 <- function(a, w, ym) {
    r1 <- vapply(1:3, function(k) sum(w[a==1]*ym[a==1,k])/sum(w[a==1]), numeric(1L))
    r0 <- vapply(1:3, function(k) sum(w[a==0]*ym[a==0,k])/sum(w[a==0]), numeric(1L))
    list(r1 = r1, r0 = r0, rd = r1 - r0, rr = ifelse(r0 > 0, r1 / r0, NA_real_))
  }
  pt <- eval_3(A, w0, Y); cr <- eval_3(A, rep(1.0, nrow(dt_in)), Y)
  set.seed(seed); cl <- split(seq_len(nrow(dt_in)), dt_in$subject_id); n_cl <- length(cl)
  brd <- matrix(NA_real_, B, 3L); brr <- matrix(NA_real_, B, 3L)
  for (b in seq_len(B)) {
    idx <- unlist(cl[sample.int(n_cl, n_cl, replace = TRUE)], use.names = FALSE)
    ab <- A[idx]; if (sum(ab == 1L) < 5L || sum(ab == 0L) < 5L) next
    Xb <- try(build_mimic_X_v26(dt_in[idx], mode = "full"), silent = TRUE)
    if (inherits(Xb, "try-error")) next
    fb <- try(fit_ridge_logit_v2(Xb, ab, lam = lam, support_scale = FALSE), silent = TRUE)
    if (inherits(fb, "try-error")) next
    wb <- ifelse(ab == 1L, 1.0 - fb$ps, fb$ps)
    eb <- eval_3(ab, wb, Y[idx, , drop = FALSE])
    brd[b, ] <- eb$rd; brr[b, ] <- eb$rr
  }
  rbindlist(lapply(1:3, function(k) {
    bk <- brd[, k]; bk <- bk[is.finite(bk)]; se <- sd(bk); ci <- quantile(bk, c(0.025, 0.975), names = FALSE)
    rrk <- brr[, k]; rrk <- rrk[is.finite(rrk) & rrk > 0]; cir <- quantile(rrk, c(0.025, 0.975), names = FALSE)
    ev <- calc_evalue(pt$rr[k], cir[1], cir[2])
    data.table(
      outcome_col = SENS_OUTS[[k]]$col, outcome = SENS_OUTS[[k]]$label, is_bin = TRUE,
      n = nrow(dt_in), n1 = sum(A==1), n0 = sum(A==0), n_nz = nrow(dt_in), n_nz1 = sum(A==1), n_nz0 = sum(A==0),
      ess1 = round(ess1, 1), ess0 = round(ess0, 1), p_cols = ncol(X0) - 1L,
      p_over_min = round((ncol(X0) - 1L) / min(sum(A==1), sum(A==0)), 3),
      crude_arm1 = round(cr$r1[k]*100, 2), crude_arm0 = round(cr$r0[k]*100, 2), crude_diff = round(cr$rd[k]*100, 2),
      ow_arm1 = round(pt$r1[k]*100, 2), ow_arm0 = round(pt$r0[k]*100, 2),
      rd_or_md = round(pt$rd[k]*100, 2), se = round(se*100, 2),
      ci_lo = round(ci[1]*100, 2), ci_hi = round(ci[2]*100, 2),
      p_val = round(2 * pnorm(-abs(pt$rd[k] / se)), 4),
      p_emp = round((1 + 2 * min(sum(bk <= 0), sum(bk >= 0))) / (length(bk) + 1), 4),
      rr = round(pt$rr[k], 3), rr_lo = round(cir[1], 3), rr_hi = round(cir[2], 3),
      evalue_pt = ev$ev_point, evalue_ci = ev$ev_ci, evalue_to_sig_harm = ev$ev_to_cross_sig_harm, evalue_to_rr085 = ev$ev_to_rr085_benefit,
      n_boot_ok = length(bk), n_boot_rr_ok = length(rrk),
      analysis = sprintf("S0e_Rebuilt_InBoot_Preproc_FixedLam (lam=%.3f, Audit)", lam),
      analysis_role = "post_unblinding_audit", ps_spec = "full_rebuilt_in_boot",
      lam_used = lam, weight_type = "OW", source_key = "rebuilt_inboot_preproc_2000"
    )
  }))
}

# Reuse EXACT B=2,000 rows for Primary S0a, Secondary S1a, AND S10a Naive (V09 fix — 0.00 pp match with Table 2.1!)
s0a_tag   <- sprintf("S0a_Primary_BiPAP_vs_HFNC (lam=%.3f)", lam_bi)
alt_lam   <- if (abs(lam_bi - 0.005) < 1e-6) 0.003 else 0.005
s0b_tag   <- sprintf("S0b_AltPenalty (lam=%.3f)", alt_lam)
s0a_reuse <- copy(res_bi_2000$table[outcome_col %in% c("fail_72h_prim","reint_prim_72h","death_28d")])[
  , `:=`(analysis = s0a_tag, analysis_role = "locked_v22_spec", ps_spec = "full", lam_used = lam_bi, weight_type = "OW", source_key = "reused_from_res_bi_2000")]
s1a_reuse <- copy(res_niv_2000$table[outcome_col %in% c("fail_72h_prim","reint_prim_72h","death_28d")])[
  , `:=`(analysis = "S1a_Secondary_Total_NIV_vs_HFNC", analysis_role = "locked_v22_spec", ps_spec = "full", lam_used = lam_niv, weight_type = "OW", source_key = "reused_from_res_niv_2000")]
s10a_reuse <- copy(res_bi_2000$table[outcome_col %in% c("fail_72h_naive","reint_72h_naive","death_28d")])
s10a_reuse[, outcome_col := fifelse(outcome_col == "fail_72h_naive", "fail_72h_prim",
                            fifelse(outcome_col == "reint_72h_naive", "reint_prim_72h", "death_28d"))]
s10a_reuse[, `:=`(analysis = sprintf("S10a_Naive_Derived_InvasiveVent_P1 (n=%d)", nrow(d_bi)),
                  analysis_role = "locked_v22_spec", ps_spec = "full", lam_used = lam_bi, weight_type = "OW", source_key = "reused_from_res_bi_2000")]

# Build S4c dataset: Primary BiPAP vs HFNC + eligible deteriorated single-arm unconfirmed cues
d_s4c <- rbindlist(list(d_bi, d_unconf), fill = TRUE)
setorder(d_s4c, stay_id)
cat(sprintf("  S4c cohort (Primary + Eligible Deteriorated Unconf Cues): N=%d (NIV=%d [+%d mode-unknown], HFNC=%d [+%d])\n",
            nrow(d_s4c), sum(d_s4c$arm=="NIV"), sum(d_unconf$arm=="NIV"),
            sum(d_s4c$arm=="HFNC"), sum(d_unconf$arm=="HFNC")))

d_era <- d_bi[anchor_year_group != "2020 - 2022"]

# Legacy v2.1 588 subsets (M-D: guarded cleanly if running standalone without analysis_v2.1/)
if (has_v21) {
  v21_sids_588 <- d_bi[in_v21_primary == TRUE, stay_id]
  d_v21_ac     <- copy(d_legacy_672[stay_id %in% v21_sids_588])
  d_v21_naive  <- copy(d_v21_ac)
  d_v21_naive[, `:=`(fail_72h_prim = fail_72h_naive, reint_prim_72h = reint_72h_naive)]
  d_v21_curbg  <- copy(d_bi[in_v21_primary == TRUE])
  stopifnot(nrow(d_v21_ac) == 588L, nrow(d_v21_naive) == 588L, nrow(d_v21_curbg) == 588L)
}
d_s13b <- copy(d_bi[C_sym == T_conf & paired_change_ok == TRUE])

# F5 / Post-review paired checks on legacy588 (current BG) & strict C=T + paired-change (n=541), B=2,000!
run_postreview_paired <- function(u, tag, lam = 0.005, B = 2000L, seed = 20261220L) {
  xx <- build_mimic_X_v26(u, mode = "full")
  yy <- cbind(AC = u$fail_72h_prim, naive = u$fail_72h_naive,
              paired_naive_minus_ac = u$fail_72h_naive - u$fail_72h_prim,
              early6 = as.integer(u$hrs_fail_prim <= 6.0), death28 = u$death_28d) * 100
  a  <- as.integer(u$arm == "NIV")
  cl <- split(seq_len(nrow(u)), u$subject_id); nc <- length(cl)
  step <- function(idx, full = FALSE) {
    z <- a[idx]; p <- fit_ridge_logit_v2(xx[idx, , drop = FALSE], z, lam = lam)$ps
    b <- (1 - p) * z; h <- p * (1 - z)
    rw <- cbind(b / sum(b), h / sum(h))
    m  <- crossprod(rw, yy[idx, , drop = FALSE])
    if (!full) return(m[1, ] - m[2, ])
    list(arm1 = m[1, ], arm0 = m[2, ], rd = m[1, ] - m[2, ], w = b + h, ess = 1 / colSums(rw^2))
  }
  pt <- step(seq_len(nrow(u)), full = TRUE)
  set.seed(seed)
  bm <- replicate(B, step(unlist(cl[sample.int(nc, nc, replace = TRUE)], use.names = FALSE)))
  g  <- (a == 1L)
  smds <- apply(xx[, -1, drop = FALSE], 2, function(v) abs(calc_smd_unw(v, a, pt$w)))
  data.table(
    cohort = tag, endpoint = colnames(yy), n = nrow(u), n1 = sum(g), n0 = sum(!g), patients = nc,
    ess1 = round(pt$ess[1], 1), ess0 = round(pt$ess[2], 1), max_basis_smd = round(max(smds, na.rm = TRUE), 4),
    arm1_pct = round(pt$arm1, 2), arm0_pct = round(pt$arm0, 2), rd_pp = round(pt$rd, 2),
    ci_lo = round(apply(bm, 1, quantile, probs = 0.025, names = FALSE), 2),
    ci_hi = round(apply(bm, 1, quantile, probs = 0.975, names = FALSE), 2),
    n_boot_ok = B
  )
}
pr_checks_list <- list(run_postreview_paired(d_s13b, "same_time_CeqT_and_paired_change", lam = lam_bi, B = 2000L, seed = 20261235L))
if (has_v21) pr_checks_list <- c(list(run_postreview_paired(d_v21_curbg, "legacy588_current_gas", lam = lam_bi, B = 2000L, seed = 20261234L)), pr_checks_list)
postreview_paired_dt <- rbindlist(pr_checks_list)
cat("  [F5] Post-Review Paired Checks (Legacy 588 Current BG & Strict C=T + Paired Change, B=2,000):\n")
print(postreview_paired_dt[, .(cohort, endpoint, n1, n0, ess1, ess0, max_basis_smd, rd_pp, ci_lo, ci_hi)])
fwrite(postreview_paired_dt, file.path(V26_RES, "mimic_postreview_paired_checks_v26.csv"))

# AUD-08 Post-Unblinding Sensitivity S11: Same-Specimen ABG P/F Only + Rebuilt SOFA_resp via S/F fallback!
d_bi_s11 <- copy(d_bi)
d_bi_s11[pf_fio2_src != "1_SameSpecimen_ABG_FiO2", pf_art := NA_real_]
d_bi_s11[, sofa_resp_new := fifelse(!is.na(pf_art), fifelse(pf_art < 200, 2L, fifelse(pf_art < 300, 1L, 0L)),
                            fifelse(!is.na(sf_pre_min), fifelse(sf_pre_min < 235, 2L, fifelse(sf_pre_min < 315, 1L, 0L)), 0L))]
n_s11_sofa_changed <- sum(d_bi_s11$sofa_resp_new != d_bi_s11$sofa_resp)
d_bi_s11[, sofa_preC := sofa_preC - sofa_resp + sofa_resp_new]
cat(sprintf("  [AUD-08] S11 Same-Specimen P/F Only: %d non-same-specimen P/F set NA; %d stays changed sofa_resp.\n",
            sum(d_bi$pf_fio2_src %in% c("2_S3_Window_fi3_max_Proxy", "3_Default_021_RoomAir")), n_s11_sofa_changed))

sens_list <- list(
  s0a_reuse,
  run_sens_v26(s0b_tag,                                           d_bi, lam = alt_lam, mode = "full", seed = 102L),
  run_sens_v26("S0c_TrimmedIPTW_ATE [0.05,0.95]",                 d_bi, lam = lam_bi, mode = "full", weight_mode = "IPTW_TRIM", seed = 103L),
  run_sens_v26("S0d_Poly_HighWKS_plus_Esrc_MultiPath",            d_bi, lam = 0.005, mode = "spline_wks", seed = 104L),
  run_uncond_preproc_boot_v26(d_bi, lam = lam_bi, B = 2000L, seed = 131L),
  s1a_reuse,
  run_sens_v26("S1b_CPAP_vs_HFNC (Exploratory, Pars)",            d_niv[arm_detail %in% c("CPAP","HFNC")], lam = 0.005, mode = "parsimonious", seed = 105L),
  run_sens_v26("S2a_Explicit_1A_227194_Only",                     d_bi[E_src == "1A_Explicit_227194"], lam = 0.005, mode = "parsimonious", seed = 106L),
  run_sens_v26("S2b_1B_Transition_Only (Pars)",                   d_bi[E_src == "1B_ETT_to_NonETT_Transition"], lam = 0.010, mode = "parsimonious", seed = 107L),
  run_sens_v26("S3_Strict_PostE_S2_O2_Window",                    d_str, lam = 0.003, mode = "full", seed = 108L),
  run_sens_v26("S4a_Strict_NoEarlyCue_C_eq_T",                    d_bi[has_early_cue == FALSE], lam = lam_bi, mode = "full", seed = 109L),
  run_sens_v26("S4b_Excl_Early2h_P4_Only",                        d_bi[solely_p4_early_bg == FALSE], lam = 0.003, mode = "full", seed = 110L),
  run_sens_v26("S4c_Incl_Unconf_ModeUnknown_Cues_Csym",           d_s4c, lam = 0.003, mode = "full", seed = 111L),
  run_sens_v26("S4d_Landmark_gt1h (Excl 0-1h Fail)",              d_bi[hrs_fail_prim > 1.0], lam = 0.005, mode = "full", seed = 112L),
  run_sens_v26("S4e_Landmark_gt2h (Excl 0-2h Fail)",              d_bi[hrs_fail_prim > 2.0], lam = 0.005, mode = "full", seed = 113L),
  run_sens_v26("S4f_Landmark_gt6h (Excl 0-6h Fail)",              d_bi[hrs_fail_prim > 6.0], lam = 0.005, mode = "parsimonious", seed = 114L),
  run_sens_v26("S5a_Near2h_Active_Deterioration (Pars)",          d_bi[near2h_abn == 1L], lam = 0.005, mode = "parsimonious", seed = 115L),
  run_sens_v26("S5b_Full_Delayed_BiPAP_NoDetFilter",              d_delay[arm_detail %in% c("BiPAP","HFNC")], lam = 0.003, mode = "full", seed = 116L),
  run_sens_v26("S5c_MultiPath_ge2_HighSpec (Pars)",               d_bi[n_paths >= 2L], lam = 0.005, mode = "parsimonious", seed = 117L),
  run_sens_v26("S6_Daytime_Escalation_06_20h (Pars)",             d_bi[is_night_C == 0L], lam = 0.010, mode = "parsimonious", seed = 118L),
  run_sens_v26("S7a_2008_2019_NoteEra",                           d_era, lam = 0.005, mode = "full", seed = 119L),
  run_sens_v26("S7b_FIXED_2008_2019_Excl_SleepOnly",              d_era[intent_cat != "3_Sleep_HomePAP_Only_NoAcuteCue"], lam = 0.005, mode = "full", seed = 120L),
  run_sens_v26("S7c_FIXED_2008_2019_CXR_FullEra_MissInd",         d_era, lam = 0.005, mode = "full", add_cxr = TRUE, add_cxr_miss = TRUE, seed = 121L),
  run_sens_v26("S7c_Decomp_CXRSubset_NoCXR (Pars)",               d_bi[has_preC_cxr == TRUE], lam = 0.010, mode = "parsimonious", add_cxr = FALSE, seed = 122L),
  run_sens_v26("S7c_Decomp_CXRSubset_WithCXR (Pars)",             d_bi[has_preC_cxr == TRUE], lam = 0.010, mode = "parsimonious", add_cxr = TRUE,  seed = 123L),
  run_sens_v26("S8_BiPAP_Label_Only_NoPairedParam (Pars)",        d_bi[submode != "BiPAP_PairedParam"], lam = 0.005, mode = "parsimonious", seed = 124L),
  run_sens_v26("S9_Excl_PostE_ETT_and_S2O2Fallback",              d_bi[has_postE_ett_0m == FALSE & det_nofb == TRUE], lam = 0.003, mode = "full", seed = 125L),
  s10a_reuse,
  if (has_v21) run_sens_v26("S10b_v21_Locked588_AC_IMV (lam=0.003)",            d_v21_ac,    lam = 0.003,  mode = "full", seed = 127L) else NULL,
  if (has_v21) run_sens_v26("S10b2_v21_Locked588_AC_IMV (lam=0.005, Audit)",    d_v21_ac,    lam = 0.005,  mode = "full", role = "post_unblinding_audit", seed = 128L) else NULL,
  if (has_v21) run_sens_v26("S10b3_v21_Locked588_CurrentBG (lam=0.005, Audit)", d_v21_curbg, lam = lam_bi, mode = "full", role = "post_unblinding_audit", seed = 20261234L)[, source_key := "shared_paired_seed_2000"] else NULL,
  if (has_v21) run_sens_v26("S10c_v21_Locked588_Naive (lam=0.005, Audit)",      d_v21_naive, lam = 0.005,  mode = "full", role = "post_unblinding_audit", seed = 129L) else NULL,
  run_sens_v26("S11_SameSpecimen_PF_Only_RebuildSOFA (Audit)",    d_bi_s11, lam = lam_bi, mode = "full", role = "post_unblinding_audit", seed = 130L),
  run_sens_v26("S12_Add_Missingness_Indicators (Audit)",          d_bi, lam = lam_bi, mode = "full", add_miss_ind = TRUE, role = "post_unblinding_audit", seed = 132L),
  run_sens_v26("S13_Paired_Change_Required (Audit)",              d_bi[paired_change_ok == TRUE], lam = lam_bi, mode = "full", role = "post_unblinding_audit", seed = 133L),
  run_sens_v26("S13b_Strict_CeqT_and_PairedChange (Audit)",       d_s13b, lam = lam_bi, mode = "full", role = "post_unblinding_audit", seed = 20261235L)[, source_key := "shared_paired_seed_2000"],
  run_sens_v26(sprintf("S15a_Strict_PeriphVEN_Only (n=%d, Audit)", nrow(d_periph_670)), d_periph_670, lam = lam_bi, mode = "full", role = "post_unblinding_audit", seed = 134L),
  run_sens_v26(sprintf("S15b_Legacy_v23_WideGas (n=%d, Audit)",    nrow(d_legacy_672)), d_legacy_672, lam = lam_bi, mode = "full", role = "post_unblinding_audit", seed = 135L)
)
sens_list <- Filter(Negate(is.null), sens_list)
sens_dt <- rbindlist(sens_list, use.names = TRUE)
setcolorder(sens_dt, c("analysis","analysis_role","source_key","weight_type","ps_spec","lam_used","outcome_col","n","n1","n0","n_nz","n_nz1","n_nz0","p_cols","p_over_min","ess1","ess0","ow_arm1","ow_arm0","rd_or_md","ci_lo","ci_hi","p_val","rr","rr_lo","rr_hi"))
fwrite(sens_dt, file.path(V26_RES, "mimic_sensitivity_matrix_v26.csv"))
# Verify exact 0.00 pp CI match between shared-seed paired checks and sensitivity matrix (R1-m5 / R2-m4 / R3-m4)!
stopifnot(
  identical(sens_dt[analysis == "S10b3_v21_Locked588_CurrentBG (lam=0.005, Audit)" & outcome_col == "fail_72h_prim", .(rd_or_md, ci_lo, ci_hi)],
            postreview_paired_dt[cohort == "legacy588_current_gas" & endpoint == "AC", .(rd_or_md = rd_pp, ci_lo, ci_hi)]),
  identical(sens_dt[analysis == "S13b_Strict_CeqT_and_PairedChange (Audit)" & outcome_col == "fail_72h_prim", .(rd_or_md, ci_lo, ci_hi)],
            postreview_paired_dt[cohort == "same_time_CeqT_and_paired_change" & endpoint == "AC", .(rd_or_md = rd_pp, ci_lo, ci_hi)])
)
cat("  Repaired Sensitivity Matrix (72-h Failure, B=2,000):\n")
print(sens_dt[outcome_col == "fail_72h_prim", .(analysis, n_nz, p_over_min, ess1, ess0, rd_or_md, ci_lo, ci_hi, p_val)])

# ------------------------------------------------------------------------------
# STEP 6: Subgroup-Balanced Overlap Weighting (B=2,000) + Within-Subgroup Balance + True 2-df Wald Tests!
# ------------------------------------------------------------------------------
cat("\n[6/8] Running Subgroup-Balanced OW (B=2,000), within-subgroup SMD audit & true 2-df Wald tests...\n")
d_bi[, adm_bin := fifelse(adm_cat == "1_Medical", "1_Medical", "2_Surgical")]
d_bi[, night_lbl := fifelse(is_night_C == 1L, "1_Night_21_05h", "2_Day_06_20h")]

BAL_VARS_17 <- c("age", "male", "dur_h", "hrs_E_to_C", "rr_pre_max", "spo2_pre_min", "sf_pre_min", "fi3_max",
                 "pco2_art", "ph_art", "sofa_preC", "hr_pre_max", "map_min", "vaso_preC", "wbc_pre", "cr_pre", "hb_pre")

run_subgrp_balanced_v26 <- function(dt_in, grp_col, grp_levels, lam_sb = 0.015, B = 2000L, seed = 200L) {
  A <- as.integer(dt_in$arm == "NIV"); g <- dt_in[[grp_col]]
  y_f <- dt_in$fail_72h_prim; y_r <- dt_in$reint_prim_72h; y_m <- dt_in$death_28d
  # Build subgroup-interaction PS matrix (Yang et al. 2021 Subgroup-Balanced OW)
  X_sb <- build_mimic_X_v26(dt_in, mode = "full", subgrp_interact = grp_col)
  ft0  <- fit_ridge_logit_v2(X_sb, A, lam = lam_sb)
  w_sb <- ifelse(A == 1L, 1.0 - ft0$ps, ft0$ps)
  w_gl <- dt_in$ow_v2

  eval_g <- function(a, w, gv, yf, yr, ym) {
    out <- matrix(NA_real_, length(grp_levels), 9L)
    for (j in seq_along(grp_levels)) {
      m1 <- (gv == grp_levels[j] & a == 1L); m0 <- (gv == grp_levels[j] & a == 0L)
      if (sum(m1) < 2L || sum(m0) < 2L) next
      f1 <- 100*weighted.mean(yf[m1], w[m1]); f0 <- 100*weighted.mean(yf[m0], w[m0])
      r1 <- 100*weighted.mean(yr[m1], w[m1]); r0 <- 100*weighted.mean(yr[m0], w[m0])
      m1v <- 100*weighted.mean(ym[m1], w[m1]); m0v <- 100*weighted.mean(ym[m0], w[m0])
      out[j, ] <- c(f1, f0, f1 - f0, r1, r0, r1 - r0, m1v, m0v, m1v - m0v)
    }
    out
  }
  pt_m <- eval_g(A, w_sb, g, y_f, y_r, y_m)

  set.seed(seed); cl <- split(seq_len(nrow(dt_in)), dt_in$subject_id); n_cl <- length(cl)
  b_f <- b_r <- b_m <- matrix(NA_real_, B, length(grp_levels))
  for (b in seq_len(B)) {
    idx <- unlist(cl[sample.int(n_cl, n_cl, replace = TRUE)], use.names = FALSE)
    ab <- A[idx]; if (sum(ab==1) < 5L || sum(ab==0) < 5L) next
    fb <- try(fit_ridge_logit_v2(X_sb[idx, , drop = FALSE], ab, lam = lam_sb), silent = TRUE)
    if (inherits(fb, "try-error")) next
    wb <- ifelse(ab == 1L, 1.0 - fb$ps, fb$ps)
    em <- eval_g(ab, wb, g[idx], y_f[idx], y_r[idx], y_m[idx])
    b_f[b, ] <- em[, 3]; b_r[b, ] <- em[, 6]; b_m[b, ] <- em[, 9]
  }

  # True joint (K-1)-df Wald interaction test across ALL levels!
  jw_f <- calc_joint_wald_boot(pt_m[, 3], b_f)
  jw_r <- calc_joint_wald_boot(pt_m[, 6], b_r)
  jw_m <- calc_joint_wald_boot(pt_m[, 9], b_m)

  rows <- lapply(seq_along(grp_levels), function(j) {
    lv <- grp_levels[j]; m1 <- (g == lv & A == 1L); m0 <- (g == lv & A == 0L); sg <- dt_in[g == lv]
    a_g <- as.integer(sg$arm == "NIV"); wg_sb <- w_sb[g == lv]
    # Compare within-subgroup max|SMD|: global slice vs subgroup-balanced OW (17 core vars + FULL 66-col design + 4 missingness flags!)
    max_smd_gl <- max(abs(vapply(BAL_VARS_17, function(v) calc_smd_unw(sg[[v]], a_g, w_gl[g == lv]), numeric(1L))), na.rm = TRUE)
    max_smd_sb <- max(abs(vapply(BAL_VARS_17, function(v) calc_smd_unw(sg[[v]], a_g, wg_sb), numeric(1L))), na.rm = TRUE)
    X_sg <- X_bi[g == lv, -1, drop = FALSE]
    des_smds <- apply(X_sg, 2, calc_smd_unw, a = a_g, w = wg_sb)
    max_smd_des66 <- max(abs(des_smds), na.rm = TRUE)
    miss_smds <- vapply(c("s2_o2_last", "wbc_pre", "cr_pre", "hb_pre"),
                        function(v) calc_smd_unw(as.integer(is.na(sg[[v]])), a_g, wg_sb), numeric(1L))
    max_smd_miss4 <- max(abs(miss_smds), na.rm = TRUE)
    e1 <- sum(w_sb[m1])^2 / sum(w_sb[m1]^2); e0 <- sum(w_sb[m0])^2 / sum(w_sb[m0]^2)
    bf <- b_f[, j]; bf <- bf[is.finite(bf)]; cf <- quantile(bf, c(0.025, 0.975), names = FALSE)
    br <- b_r[, j]; br <- br[is.finite(br)]; cr <- quantile(br, c(0.025, 0.975), names = FALSE)
    bm <- b_m[, j]; bm <- bm[is.finite(bm)]; cm <- quantile(bm, c(0.025, 0.975), names = FALSE)
    p_vs1 <- if (j == 1L) NA_real_ else { df <- b_f[, j] - b_f[, 1L]; df <- df[is.finite(df)]; 2 * pnorm(-abs((pt_m[j, 3] - pt_m[1, 3]) / sd(df))) }
    data.table(
      subgroup_var = grp_col, level = lv, n = sum(g == lv), n1 = sum(m1), n0 = sum(m0),
      ess1 = round(e1, 1), ess0 = round(e0, 1),
      within_max_smd_global_slice = round(max_smd_gl, 3),
      within_max_smd_subgrp_bal   = round(max_smd_sb, 3),
      within_max_smd_design66     = round(max_smd_des66, 3),
      within_max_smd_miss4        = round(max_smd_miss4, 3),
      fail72_arm1 = round(pt_m[j, 1], 2), fail72_arm0 = round(pt_m[j, 2], 2),
      fail72_rd = round(pt_m[j, 3], 2), fail72_lo = round(cf[1], 2), fail72_hi = round(cf[2], 2),
      p_int_vs_ref = round(p_vs1, 4),
      joint_int_df = jw_f$df, joint_int_p_fail72 = jw_f$p_val,
      reint72_rd = round(pt_m[j, 6], 2), reint72_lo = round(cr[1], 2), reint72_hi = round(cr[2], 2),
      joint_int_p_reint72 = jw_r$p_val,
      mort28_rd = round(pt_m[j, 9], 2), mort28_lo = round(cm[1], 2), mort28_hi = round(cm[2], 2),
      joint_int_p_mort28 = jw_m$p_val
    )
  })
  # Also compute pairwise 2 vs 3 for 3-level subgroups!
  p_2_vs_3 <- if (length(grp_levels) == 3L) {
    df23 <- b_f[, 2L] - b_f[, 3L]; df23 <- df23[is.finite(df23)]
    round(2 * pnorm(-abs((pt_m[2L, 3] - pt_m[3L, 3]) / sd(df23))), 4)
  } else NA_real_
  dt_out <- rbindlist(rows)
  dt_out[, p_int_lv2_vs_lv3 := p_2_vs_3]
  dt_out
}

sub_dt <- rbindlist(list(
  run_subgrp_balanced_v26(d_bi, "co2_3cat",  c("1_Hypercap", "2_NonHypercap", "3_Unmeasured"),      lam_sb = 0.015, B = 2000L, seed = 201L),
  run_subgrp_balanced_v26(d_bi, "adm_cat",   c("1_Medical", "2_Surgical_Elective", "3_Surgical_Urgent"), lam_sb = 0.015, B = 2000L, seed = 202L),
  run_subgrp_balanced_v26(d_bi, "adm_bin",   c("1_Medical", "2_Surgical"),                          lam_sb = 0.015, B = 2000L, seed = 203L),
  run_subgrp_balanced_v26(d_bi, "night_lbl", c("1_Night_21_05h", "2_Day_06_20h"),                   lam_sb = 0.015, B = 2000L, seed = 204L)
))
print(sub_dt[, .(subgroup_var, level, n, ess1, ess0, within_max_smd_global_slice, within_max_smd_subgrp_bal, fail72_rd, fail72_lo, fail72_hi, joint_int_df, joint_int_p_fail72, p_int_lv2_vs_lv3)])
fwrite(sub_dt, file.path(V26_RES, "mimic_subgroups_v26.csv"))

# R1-M5 / R2-M4: Descriptive proxy decomposition for adm_cat (locked interaction design lam=0.015) + top residual-SMD table!
X_adm_sb <- build_mimic_X_v26(d_bi, mode = "full", subgrp_interact = "adm_cat")
f_adm_sb <- fit_ridge_logit_v2(X_adm_sb, A_bi, lam = 0.015)
w_adm_sb <- ifelse(A_bi == 1L, 1.0 - f_adm_sb$ps, f_adm_sb$ps)
adm_proxy_dt <- rbindlist(lapply(c("1_Medical", "2_Surgical_Elective", "3_Surgical_Urgent"), function(lv) {
  u <- d_bi[adm_cat == lv]; wu <- w_adm_sb[d_bi$adm_cat == lv]; au <- (u$arm == "NIV")
  rd_u <- function(v) round(100 * (weighted.mean(v[au], wu[au]) - weighted.mean(v[!au], wu[!au])), 2)
  data.table(
    level = lv, n = nrow(u), bi_n = sum(au), hf_n = sum(!au),
    ac_fail72_rd = rd_u(u$fail_72h_prim),
    airway72_rd = rd_u(u$reint_prim_72h),
    death_wo_airway72_rd = rd_u(u$death_wo_reint_72h),
    death28_rd = rd_u(u$death_28d),
    naive_fail72_rd = rd_u(u$fail_72h_naive),
    proc_only_fail72_rd = rd_u(as.integer(u$hrs_step9_proc_only <= 72.0 | u$death_72h == 1L)),
    early_0_6h_rd = rd_u(as.integer(u$hrs_fail_prim <= 6.0)),
    later_6_72h_rd = rd_u(as.integer(u$hrs_fail_prim > 6.0 & u$hrs_fail_prim <= 72.0))
  )
}))
stopifnot(all(abs(adm_proxy_dt$ac_fail72_rd - adm_proxy_dt$airway72_rd - adm_proxy_dt$death_wo_airway72_rd) <= 0.011))
urg_m <- (d_bi$adm_cat == "3_Surgical_Urgent")
urg_smds <- apply(X_bi[urg_m, -1, drop = FALSE], 2, calc_smd_unw, a = A_bi[urg_m], w = w_adm_sb[urg_m])
adm_urg_imb_dt <- data.table(design_col = names(urg_smds), smd_ow = round(unname(urg_smds), 3))[order(-abs(smd_ow))][1:10]
cat("  [R1-M5 / R2-M4] Admission-Category Proxy Decomposition & Top Residual-SMD Vars in 3_Surgical_Urgent:\n")
print(adm_proxy_dt); print(adm_urg_imb_dt[1:6])
fwrite(adm_proxy_dt,   file.path(V26_RES, "mimic_adm_cat_proxy_breakdown_v26.csv"))
fwrite(adm_urg_imb_dt, file.path(V26_RES, "mimic_adm_cat_urgent_top_imbalance_v26.csv"))

# ------------------------------------------------------------------------------
# STEP 7: Expanded Signed Unmeasured-Confounding QBA Surface (Covers RD=0 & CI=0 Contours!)
# ------------------------------------------------------------------------------
cat("\n[7/8] Generating Expanded Signed QBA Surface (RD=0 & 95% CI Lower-Bound Contours)...\n")
r_f72 <- res_bi_2000$table[outcome_col == "fail_72h_prim"]
# Formula: Bias = (delta_U / 100) * beta_U ; RD_adj = RD_obs - Bias ; CI_lo_adj = CI_lo - Bias ; CI_hi_adj = CI_hi - Bias
qba_conf_grid <- CJ(
  delta_U_pct = seq(-30, 30, by = 5),
  effect_U_pp = c(-40, -30, -20, -10, 10, 20, 30, 40)
)
qba_conf_grid[, `:=`(
  bias_pp = round((delta_U_pct / 100) * effect_U_pp, 2),
  bias_adjusted_rd_pp = round(r_f72$rd_or_md - (delta_U_pct / 100) * effect_U_pp, 2),
  bias_adjusted_ci_lo = round(r_f72$ci_lo    - (delta_U_pct / 100) * effect_U_pp, 2),
  bias_adjusted_ci_hi = round(r_f72$ci_hi    - (delta_U_pct / 100) * effect_U_pp, 2)
)]
fwrite(qba_conf_grid, file.path(V26_RES, "mimic_qba_unmeasured_confounding_v26.csv"))

# Concise P3 summary (no degenerate 16-row table!)
p3_w_bi <- sum(d_bi$ow_v2[A_bi==1 & d_bi$has_p3_only_72h==1 & d_bi$death_72h==0]) / sum(d_bi$ow_v2[A_bi==1])
p3_w_hf <- sum(d_bi$ow_v2[A_bi==0 & d_bi$has_p3_only_72h==1 & d_bi$death_72h==0]) / sum(d_bi$ow_v2[A_bi==0])
p3_concise <- list(
  n_p1 = sum(d_bi$reint_p1_72h), n_p2_only = sum(d_bi$reint_prim_72h==1 & d_bi$reint_p1_72h==0),
  n_trach = sum(d_bi$trach_72h),
  n_p3_only_bipap = sum(d_bi$has_p3_only_72h==1 & d_bi$arm_detail=="BiPAP"),
  n_p3_only_hfnc  = sum(d_bi$has_p3_only_72h==1 & d_bi$arm_detail=="HFNC"),
  p3_hfnc_note_available = if (sum(d_bi$has_p3_only_72h==1 & d_bi$arm_detail=="HFNC")==1L) as.logical(d_bi[has_p3_only_72h==1 & arm_detail=="HFNC", has_discharge]) else NA,
  p3_hfnc_rsi_evidence = NA,
  p3_weight_share_bipap_pct = round(100*p3_w_bi, 2),
  p3_weight_share_hfnc_pct  = round(100*p3_w_hf, 2),
  worst_case_rd_lo = round(r_f72$rd_or_md - 100*p3_w_hf, 2),
  worst_case_rd_hi = round(r_f72$rd_or_md + 100*p3_w_bi, 2)
)

# ------------------------------------------------------------------------------
# STEP 8: Save Complete Stage 2 RDS & JSON Summary
# ------------------------------------------------------------------------------
cat("\n[8/8] Saving Stage 2 v2.6 RDS & JSON summary...\n")
saveRDS(list(
  version = "v2.6-Audit-Closure",
  d_bi = d_bi, d_niv = d_niv, d_delay = d_delay, d_str = d_str, d_unconf = d_unconf,
  res_bi_2000 = res_bi_2000, res_niv_2000 = res_niv_2000,
  res_surv_los = res_surv_los, surv_med_dt = surv_med_dt,
  aow_fail72 = aow_fail72, aow_m28 = aow_m28,
  fixed_target = fixed_target_dt, target_mass_dt = target_mass_dt, cpap_pos_diag = cpap_pos_diag,
  pop_prof = pop_prof, sens_dt = sens_dt, sub_dt = sub_dt,
  p1_audit_sum = p1_audit_sum, misclass_sum = misclass_sum,
  crosstab_dt = crosstab_dt, disc_modes_dt = disc_modes_dt, paired_coding_dt = paired_coding_dt,
  decomp_grp_dt = decomp_grp_dt, decomp_era_dt = decomp_era_dt,
  postreview_paired_dt = postreview_paired_dt,
  stepwise_p1_dt = stepwise_p1_dt,
  obs_state_dt = obs_state_dt, rec_opp_dt = rec_opp_dt, late_loc_dt = late_loc_dt,
  dod_aud_dt = dod_aud_dt, dod_bounds_dt = dod_bounds_dt,
  c1_strata_summary = c1_strata_summary,
  strict_dose_dt = strict_dose_dt, dose_strength_dt = dose_strength_dt,
  at_T_dt = at_T_dt, hfnc_pair_cross_dt = hfnc_pair_cross_dt,
  adm_proxy_dt = adm_proxy_dt, adm_urg_imb_dt = adm_urg_imb_dt,
  deliv_sum = deliv_sum, cross_sum = cross_sum,
  p3_concise = p3_concise, qba_conf_grid = qba_conf_grid,
  s11_sofa_changed_n = n_s11_sofa_changed, legacy_v21_available = has_v21
), file.path(V26_DATA, "mimic_stage2_v26.rds"))

write_json(list(
  version = "v2.6-Audit-Closure",
  bootstrap_B_all = 2000L,
  primary_bipap_vs_hfnc = res_bi_2000$table,
  secondary_total_niv_vs_hfnc = res_niv_2000$table,
  paired_coding_contrast = paired_coding_dt,
  rule_diff_decomposition = decomp_grp_dt,
  rule_diff_decomposition_era = decomp_era_dt,
  postreview_paired_checks = postreview_paired_dt,
  stepwise_p1_audit = stepwise_p1_dt,
  naive_vs_acimv_crosstab = crosstab_dt,
  discordant_223849_modes = disc_modes_dt,
  observation_state_table = obs_state_dt,
  recording_opportunity_scenarios = rec_opp_dt,
  late_72_168h_person_time = late_loc_dt,
  dod_precision_audit = dod_aud_dt,
  dod_precision_bounds = dod_bounds_dt,
  c1_adjudication_sampling_plan = c1_strata_summary,
  piecewise_windows = res_bi_2000$piecewise,
  simultaneous_band_15pt = res_bi_2000$sim_band,
  survivor_los_boot = res_surv_los$table,
  survivor_decedent_los = surv_med_dt,
  aow_augmented_ow = list(fail_72h = aow_fail72, death_28d = aow_m28),
  fixed_target_standardization = fixed_target_dt,
  target_mass_alignment = target_mass_dt,
  cpap_positivity_diagnostic = cpap_pos_diag,
  p1_corroboration_audit = p1_audit_sum,
  derived_vent_misclass_audit = misclass_sum,
  p3_concise_summary = p3_concise,
  strict_delivered_support = strict_dose_dt,
  dose_strength_audit = dose_strength_dt,
  support_at_T = at_T_dt,
  hfnc_paired_cross_audit = hfnc_pair_cross_dt,
  adm_cat_proxy_breakdown = adm_proxy_dt,
  adm_cat_urgent_top_imbalance = adm_urg_imb_dt,
  delivered_support_24h = deliv_sum,
  crossover_breakdown = cross_sum,
  target_population_profile = pop_prof,
  subgroups_balanced = sub_dt,
  sensitivities_fail72 = sens_dt[outcome_col == "fail_72h_prim"],
  s11_sofa_changed_n = n_s11_sofa_changed,
  legacy_v21_available = has_v21
), file.path(V26_RES, "mimic_stage2_summary_v26.json"), auto_unbox = TRUE, pretty = TRUE)

cat(sprintf("\nMIMIC-IV v2.6 Stage 2 COMPLETE in %.1fs!\n", proc.time()[3] - t0))

step_done("Step_07_mimic_stage2_outcomes", .t_step_start, "outputs/analysis_v2.6/results/ 全部主次结局、敏感性、亚组与 QBA 表格")
