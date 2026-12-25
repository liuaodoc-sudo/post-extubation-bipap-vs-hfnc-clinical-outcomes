# ==============================================================================
# Step_03_mimic_legacy588：构建旧版 588 例基线对照队列（用于 Table S9 / A8a 敏感性分析 S22 与新增病例溯源）
#
# 【新手复现说明】
#   - 连接数据库 : PostgreSQL mimiciv（只读）
#   - 参考 SQL   : sql/01_mimic_stage1_cohort_covs.sql
#   - 前置步骤   : Step_00
#   - 对应图表   : Table S9 / Table A8a (S22 旧版队列对照) & Table A8c (新增 83 例溯源)
#   - 预计耗时   : 约 3-5 分钟
#   - 成功标志   : 旧版对照队列 n=588 (BiPAP=275, HFNC=313)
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
step_banner("Step_03_mimic_legacy588", "构建旧版 588 例基线对照队列（用于 Table S9 / A8a 敏感性分析 S22 与新增病例溯源）", "旧版对照队列 n=588 (BiPAP=275, HFNC=313)")

# ==============================================================================
# 01_build_mimic_stage1_v21.R
# Formal v2.1 Stage 1 (Outcome-Isolated) MIMIC-IV v3.1 Cohort Build & Diagnostics
#
# UPGRADES OVER v2.0 (Addressing R1-M1/M4/M5, R1-m3/m5, R2-M3, R3-M2/m3/m5, AUD-07):
#   1. Bit-exact cohort fidelity check against v2.0 Primary (n=588) & Secondary (n=774).
#   2. Preserves ALL 207 single-arm unconfirmed delayed-cue stays inside 1A+1B
#      (136 UNCONF_225794_ONLY + 45 UNCONF_PARAM_ONLY + 26 UNCONF_HF30_ONLY) with
#      full < C_sym covariates so Stage 2 executes the pre-registered S4 sensitivity!
#   3. Audits the 1,909 excluded 2_Unconfirmed_SegEnd survivors (ICU unit, year, NRS rate).
#   4. Logs explicit Protocol Deviation notice when raw23_max_smd > 0.05 (raw WBC=0.0714
#      vs log1p(WBC)=0.001), lists ALL anchor_year_group strata & multi_path_ge2 in Table 1.
#   5. Exports 1A vs 1B baseline table, BiPAP_PairedParam (n=43) vs BiPAP_Label (n=232)
#      baseline table, and weighted eCDF summaries for the 3 wKS > 0.10 variables.
#   6. Strictly read-only DB; ZERO outcome columns saved in Stage 1 RDS; ZERO raw IDs exported.
# ==============================================================================

source(file.path(LIB_DIR, "00_common_v21.R"))
setDTthreads(4L)
t0 <- proc.time()[3]

cat("========================================================================\n")
cat("v2.1 STAGE 1 (OUTCOME-ISOLATED) — MIMIC-IV v3.1 COHORT, S4 CUES & PS\n")
cat("========================================================================\n\n")

con <- connect_pg_ro("mimic", enable_nestloop = TRUE)
on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)

cat("[1/7] Loading adult IMV stays, ventilation spans, 226732 airway & procedureevents...\n")
icu <- as.data.table(dbGetQuery(con, "
  SELECT i.stay_id, i.subject_id, i.hadm_id, i.intime, i.outtime, i.first_careunit,
         a.admittime, a.admission_type, a.deathtime AS pre_t_death_elig_only,
         ag.age, p.gender, p.anchor_year_group
  FROM mimiciv_icu.icustays i
  JOIN mimiciv_hosp.admissions a ON i.hadm_id = a.hadm_id
  JOIN mimiciv_derived.age ag ON i.hadm_id = ag.hadm_id
  JOIN mimiciv_hosp.patients p ON i.subject_id = p.subject_id
  WHERE ag.age >= 18
"))

vent <- as.data.table(dbGetQuery(con, "
  SELECT stay_id, starttime, endtime, ventilation_status
  FROM mimiciv_derived.ventilation
  WHERE stay_id IN (SELECT stay_id FROM mimiciv_derived.ventilation WHERE ventilation_status = 'InvasiveVent')
"))
adult_iv_sids <- intersect(unique(vent[ventilation_status == "InvasiveVent", stay_id]), icu$stay_id)
sids_iv_sql <- paste(adult_iv_sids, collapse = ",")

ce_airway <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, charttime, TRIM(value) AS val
  FROM mimiciv_icu.chartevents
  WHERE stay_id IN (%s) AND itemid = 226732 AND value IS NOT NULL
", sids_iv_sql)))

proc_airway <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, starttime, endtime, itemid
  FROM mimiciv_icu.procedureevents
  WHERE stay_id IN (%s) AND itemid IN (227194, 225468, 225477, 225792, 225448, 226237, 224385, 225794, 225466)
", sids_iv_sql)))
cat(sprintf("  Adult IV stays=%d | ce_airway=%d | proc_airway=%d (%.1fs)\n",
            length(adult_iv_sids), nrow(ce_airway), nrow(proc_airway), proc.time()[3] - t0))

non_inv_devs <- c("None", "Nasal cannula", "Oxymizer", "Face tent", "Aerosol-cool",
                  "Venti mask", "Medium conc mask", "Non-rebreather", "High flow neb",
                  "Bipap mask", "CPAP mask", "High flow nasal cannula")
nrs_devs     <- c("Bipap mask", "CPAP mask", "High flow nasal cannula")

iv      <- vent[stay_id %in% adult_iv_sids & ventilation_status == "InvasiveVent", .(stay_id, starttime, endtime)]
ext_ev  <- proc_airway[itemid %in% c(227194L, 225468L, 225477L), .(stay_id, t = starttime, itemid)]
p225792 <- proc_airway[itemid == 225792L & !is.na(starttime) & !is.na(endtime) & endtime >= starttime,
                       .(stay_id, st = starttime, en = endtime)]
ett_ev  <- ce_airway[val == "Endotracheal tube", .(stay_id, t = charttime)]
non_ev  <- ce_airway[val %in% non_inv_devs, .(stay_id, t = charttime, val)]

cat("\n[2/7] Applying 225792 interior-extubation split guard & reconstructing first IMV episodes...\n")
p225792[, row_id := .I]
p92_ext_hits <- merge(p225792, ext_ev, by = "stay_id", allow.cartesian = TRUE)[
  t > (st + 900) & t < (en - 900),
  .(cap_en = min(t)), by = row_id
]
n_p92_capped <- nrow(p92_ext_hits)
if (n_p92_capped > 0L) p225792[p92_ext_hits, on = "row_id", en := i.cap_en]
p225792[, row_id := NULL]

iv_comb <- rbindlist(list(
  iv[, .(stay_id, starttime, endtime, src = "vent")],
  p225792[stay_id %in% adult_iv_sids, .(stay_id, starttime = st, endtime = en, src = "p225792")]
))
setorder(iv_comb, stay_id, starttime, endtime)

iv_split  <- split(iv_comb, iv_comb$stay_id)
ext_split <- split(ext_ev, ext_ev$stay_id)
p92_split <- split(p225792, p225792$stay_id)
ett_split <- split(ett_ev, ett_ev$stay_id)
non_split <- split(non_ev, non_ev$stay_id)

reconstruct_ep1_v2 <- function(sid_chr) {
  d  <- iv_split[[sid_chr]]; ex <- ext_split[[sid_chr]]; p9 <- p92_split[[sid_chr]]
  et <- ett_split[[sid_chr]]; no <- non_split[[sid_chr]]
  tz <- attr(d$starttime, "tzone")
  n <- nrow(d); ep_st <- d$starttime[1L]; ep_en <- d$endtime[1L]; next_ep_st <- as.POSIXct(NA, tz = tz)
  if (!is.null(ex)) {
    early_ex <- ex[t >= (ep_st + 900) & t < (ep_en - 7200), t]
    if (length(early_ex) > 0L) {
      t_first_ex <- min(early_ex)
      if (!is.null(no) && any(no$t >= t_first_ex & no$t < ep_en)) ep_en <- t_first_ex
    }
  }
  if (n > 1L) {
    for (k in 2L:n) {
      s2 <- d$starttime[k]; e2 <- d$endtime[k]
      if (s2 <= ep_en) {
        has_ex_mid <- !is.null(ex) && any(ex$t >= (ep_en - 900) & ex$t <= (ep_en + 900)) && (e2 > ep_en + 7200)
        if (!has_ex_mid && e2 > ep_en) ep_en <- e2
        next
      }
      gap_h <- as.numeric(difftime(s2, ep_en, units = "hours"))
      has_ext <- !is.null(ex) && any(ex$t >= (ep_en - 900) & ex$t <= (s2 + 900))
      if (gap_h <= 1.0 && !has_ext) { if (e2 > ep_en) ep_en <- e2; next }
      has_p92_bridge <- !is.null(p9) && any(p9$st <= (ep_en + 3600) & p9$en >= (s2 - 3600))
      has_non <- !is.null(no) && any(no$t > ep_en & no$t < s2)
      has_ett_mid <- !is.null(et) && any(et$t > ep_en & et$t < s2)
      if (!has_ext && (has_p92_bridge || (!has_non && (gap_h <= 12.0 || has_ett_mid)))) {
        if (e2 > ep_en) ep_en <- e2
      } else { next_ep_st <- s2; break }
    }
  }
  first_non_after <- if (!is.null(no)) {
    v <- no$t[no$t >= ep_en & (is.na(next_ep_st) | no$t < next_ep_st)]
    if (length(v)) min(v) else as.POSIXct(NA, tz = tz)
  } else as.POSIXct(NA, tz = tz)
  if (!is.null(et)) {
    et_after <- et$t[et$t > ep_en & (is.na(first_non_after) | et$t < first_non_after) & (is.na(next_ep_st) | et$t < next_ep_st)]
    if (length(et_after) > 0L) {
      ext_before_et <- if (!is.null(ex)) ex$t[ex$t >= (ep_en - 900) & ex$t < max(et_after)] else as.POSIXct(numeric(0), origin = "1970-01-01")
      if (length(ext_before_et) == 0L) ep_en <- max(ep_en, max(et_after))
    }
  }
  ext_plan <- if (!is.null(ex)) ex[itemid == 227194L & t >= (ep_en - 7200) & t <= (ep_en + 7200), t] else as.POSIXct(numeric(0), origin = "1970-01-01")
  ext_unpl <- if (!is.null(ex)) ex[itemid %in% c(225468L, 225477L) & t >= (ep_en - 7200) & t <= (ep_en + 7200), t] else as.POSIXct(numeric(0), origin = "1970-01-01")
  if (length(ext_plan) == 0L && !is.null(ex)) {
    ext_sbt <- ex[itemid == 227194L & t > (ep_en + 7200) & t <= (ep_en + 6*3600) & (is.na(next_ep_st) | t < next_ep_st), t]
    if (length(ext_sbt) > 0L) {
      t_cand <- min(ext_sbt)
      if (!(!is.null(no) && any(no$t > ep_en & no$t < (t_cand - 900)))) ext_plan <- t_cand
    }
  }
  has_ett_pre <- !is.null(et) && any(et$t <= ep_en & et$t >= (ep_en - 12*3600))
  non_near    <- if (!is.null(no)) no$t[no$t >= ep_en & no$t <= (ep_en + 2*3600)] else as.POSIXct(numeric(0), origin = "1970-01-01")
  has_trans   <- has_ett_pre && length(non_near) > 0L
  if (length(ext_plan) > 0L) {
    e_true <- min(ext_plan); e_src <- "1A_Explicit_227194"
    if (!is.na(next_ep_st) && next_ep_st <= e_true) {
      later_s <- d$starttime[d$starttime > (e_true + 900)]
      next_ep_st <- if (length(later_s)) min(later_s) else as.POSIXct(NA, tz = tz)
    }
  } else if (has_trans) { e_true <- ep_en; e_src <- "1B_ETT_to_NonETT_Transition"
  } else { e_true <- ep_en; e_src <- "2_Unconfirmed_SegEnd" }
  has_prior_ext <- !is.null(ex) && any(ex$t < (e_true - 7200))
  dur_h <- as.numeric(difftime(e_true, ep_st, units = "hours"))
  list(stay_id = as.integer(sid_chr), imv_start = ep_st, ep1_end = ep_en, E_true = e_true,
       E_src = e_src, dur_h = dur_h, unpl_near_E = (length(ext_unpl) > 0L),
       has_prior_ext_before_E = has_prior_ext, next_iv_st = next_ep_st)
}

ep_dt <- rbindlist(lapply(names(iv_split), reconstruct_ep1_v2))
ep12  <- merge(ep_dt[dur_h >= 12.0], icu, by = "stay_id")
setorder(ep12, hadm_id, imv_start, stay_id)
base0 <- ep12[, .SD[1L], by = hadm_id]
n_base0_all <- nrow(base0); n_base0_1a <- sum(base0$E_src=="1A_Explicit_227194")
n_base0_1b  <- sum(base0$E_src=="1B_ETT_to_NonETT_Transition"); n_base0_unconf <- sum(base0$E_src=="2_Unconfirmed_SegEnd")

base1a <- base0[outtime > (E_true + 7200) &
                (is.na(pre_t_death_elig_only) | pre_t_death_elig_only > (E_true + 7200)) &
                (is.na(next_iv_st) | next_iv_st > (E_true + 7200))]
n_base1a <- nrow(base1a)

cat("\n[3/7] Screening tracheostomy, early NRS [E, E+2h], 2-72h cues & auditing 1,909 SegEnd survivors...\n")
sids_b1_sql <- paste(base1a$stay_id, collapse = ",")
hids_b1_sql <- paste(unique(base1a$hadm_id), collapse = ",")

ce_trach_nrs <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, charttime, itemid, TRIM(value) AS val, valuenum
  FROM mimiciv_icu.chartevents
  WHERE stay_id IN (%s)
    AND itemid IN (226732, 227577, 227579, 227580, 227582, 223834,
                   224829, 224830, 224831, 227130, 229504, 223847)
", sids_b1_sql)))
ce_trach_nrs <- merge(ce_trach_nrs, base1a[, .(stay_id, E_true)], by = "stay_id")

icd_tr_surg <- as.data.table(dbGetQuery(con, sprintf("
  SELECT p.hadm_id, p.chartdate, p.icd_code, p.icd_version, d.long_title
  FROM mimiciv_hosp.procedures_icd p
  JOIN mimiciv_hosp.d_icd_procedures d ON p.icd_code = d.icd_code AND p.icd_version = d.icd_version
  WHERE p.hadm_id IN (%s)
    AND (
      (p.icd_version = 9 AND p.icd_code LIKE '311%%') OR
      (p.icd_version = 9 AND p.icd_code LIKE '312%%') OR
      (p.icd_version = 10 AND p.icd_code LIKE '0B11%%') OR
      d.long_title ILIKE '%%tracheostom%%' OR
      ((d.long_title ILIKE '%%facial%%' OR d.long_title ILIKE '%%mandib%%' OR d.long_title ILIKE '%%maxill%%'
        OR d.long_title ILIKE '%%laryngectomy%%' OR d.long_title ILIKE '%%pharyng%%' OR d.long_title ILIKE '%%nasal bone%%'
        OR d.long_title ILIKE '%%palate%%' OR d.long_title ILIKE '%%jaw%%')
       AND d.long_title NOT ILIKE '%%endotracheal%%' AND d.long_title NOT ILIKE '%%intubation%%'
       AND d.long_title NOT ILIKE '%%tracheostom%%')
    )
", hids_b1_sql)))

tr_icd_only <- icd_tr_surg[grepl("tracheostom", long_title, ignore.case = TRUE) |
                           (icd_version == 9L & grepl("^31[12]", icd_code)) |
                           (icd_version == 10L & grepl("^0B11", icd_code))]
surg_cf     <- icd_tr_surg[!grepl("tracheostom", long_title, ignore.case = TRUE) &
                           !(icd_version == 9L & grepl("^31[12]", icd_code)) &
                           !(icd_version == 10L & grepl("^0B11", icd_code))]

vent_b1 <- merge(vent[stay_id %in% base1a$stay_id], base1a[, .(stay_id, E_true)], by = "stay_id")
proc_b1 <- merge(proc_airway[stay_id %in% base1a$stay_id], base1a[, .(stay_id, E_true)], by = "stay_id")

tr_pre2h <- unique(c(
  vent_b1[ventilation_status == "Tracheostomy" & starttime <= (E_true + 7200), stay_id],
  ce_trach_nrs[charttime <= (E_true + 7200) & (
    (itemid == 226732L & val %in% c("Tracheostomy tube", "Trach mask")) |
    (itemid %in% c(224829L, 224830L, 224831L) & !is.na(val) & !val %in% c("Not applicable", "None", "")) |
    (itemid %in% c(227130L, 229504L) & !is.na(valuenum) & valuenum == 1) |
    (itemid == 223847L & !is.na(val) & val == "Yes")
  ), stay_id],
  proc_b1[itemid %in% c(225448L, 226237L) & starttime <= (E_true + 7200), stay_id],
  merge(tr_icd_only, base1a[, .(stay_id, hadm_id, E_true)], by = "hadm_id", allow.cartesian = TRUE)[
    as.Date(chartdate) < as.Date(E_true), stay_id]
))
base1b <- base1a[!stay_id %in% tr_pre2h]; n_base1b <- nrow(base1b)

ce_b1b <- ce_trach_nrs[stay_id %in% base1b$stay_id]
hf_flow_raw <- ce_b1b[itemid == 223834L & !is.na(valuenum) & valuenum >= 30 & valuenum <= 80, .(stay_id, charttime)]
comp_at_hf  <- ce_b1b[itemid == 226732L & val %in% c("Endotracheal tube", "Tracheostomy tube", "Trach mask",
                                                     "Bipap mask", "CPAP mask", "Non-rebreather", "High flow neb",
                                                     "Face tent", "Aerosol-cool", "Venti mask", "Medium conc mask"),
                      .(stay_id, charttime)]
hf_flow_prot <- merge(fsetdiff(unique(hf_flow_raw), unique(comp_at_hf)), base1b[, .(stay_id, E_true)], by = "stay_id")

early_nrs <- unique(c(
  vent_b1[stay_id %in% base1b$stay_id & ventilation_status %in% c("NonInvasiveVent", "HFNC") &
          endtime > E_true & starttime <= (E_true + 7200), stay_id],
  ce_b1b[itemid == 226732L & val %in% nrs_devs & charttime >= E_true & charttime <= (E_true + 7200), stay_id],
  ce_b1b[((itemid %in% c(227579L, 227580L, 227582L) & !is.na(valuenum) & valuenum > 0) |
          (itemid == 227577L & !is.na(val) & val != "Not applicable")) &
         charttime >= E_true & charttime <= (E_true + 7200), stay_id],
  proc_b1[stay_id %in% base1b$stay_id & itemid == 225794L & endtime > E_true & starttime <= (E_true + 7200), stay_id],
  hf_flow_prot[charttime >= E_true & charttime <= (E_true + 7200), stay_id]
))
elig_2h <- base1b[!stay_id %in% early_nrs]
n_elig2h_all <- nrow(elig_2h); n_elig2h_1ab <- sum(elig_2h$E_src != "2_Unconfirmed_SegEnd")

# Post-(E+2h) hard invasive events & 2-72h cues
trach_post <- rbindlist(list(
  vent_b1[stay_id %in% elig_2h$stay_id & ventilation_status == "Tracheostomy" & starttime > (E_true + 7200), .(stay_id, t_tr = starttime)],
  ce_b1b[stay_id %in% elig_2h$stay_id & charttime > (E_true + 7200) & (
    (itemid == 226732L & val %in% c("Tracheostomy tube", "Trach mask")) |
    (itemid %in% c(224829L, 224830L, 224831L) & !is.na(val) & !val %in% c("Not applicable", "None", "")) |
    (itemid %in% c(227130L, 229504L) & !is.na(valuenum) & valuenum == 1) |
    (itemid == 223847L & !is.na(val) & val == "Yes")
  ), .(stay_id, t_tr = charttime)],
  proc_b1[stay_id %in% elig_2h$stay_id & itemid %in% c(225448L, 226237L) & starttime > (E_true + 7200), .(stay_id, t_tr = starttime)]
))[, .(first_trach_pre = min(t_tr)), by = stay_id]
intub_post <- proc_b1[stay_id %in% elig_2h$stay_id & itemid == 224385L & starttime > (E_true + 7200), .(first_intub_proc = min(starttime)), by = stay_id]

ce_win  <- ce_b1b[stay_id %in% elig_2h$stay_id & charttime > (E_true + 7200) & charttime <= (E_true + 72*3600) &
                  itemid %in% c(226732L, 227579L, 227580L, 227582L, 227577L)]
hf_win  <- hf_flow_prot[stay_id %in% elig_2h$stay_id & charttime > (E_true + 7200) & charttime <= (E_true + 72*3600)]
p94_win <- proc_b1[stay_id %in% elig_2h$stay_id & itemid == 225794L & starttime > (E_true + 7200) & starttime <= (E_true + 72*3600)]

cand_sids <- unique(c(
  ce_win[(itemid == 226732L & val %in% nrs_devs) |
         (itemid %in% c(227579L, 227580L, 227582L) & !is.na(valuenum) & valuenum > 0) |
         (itemid == 227577L & !is.na(val) & val != "Not applicable"), stay_id],
  hf_win$stay_id, p94_win$stay_id
))

# NEW v2.1 AUDIT (R1-M5): Characterize the 1,909 excluded 2_Unconfirmed_SegEnd survivors vs 14,663 1A+1B survivors
elig_2h[, `:=`(
  unit_cat = fifelse(grepl("MICU/SICU", first_careunit), "2_Mixed",
             fifelse(grepl("SICU", first_careunit), "3_SICU_TSICU",
             fifelse(grepl("CCU|CVICU", first_careunit), "4_Card", "1_MICU_Neuro"))),
  has_2_72h_nrs_cue = stay_id %in% cand_sids,
  has_2_72h_bipap_lbl = stay_id %in% ce_win[itemid == 226732L & val == "Bipap mask", stay_id],
  has_2_72h_hfnc_lbl  = stay_id %in% ce_win[itemid == 226732L & val == "High flow nasal cannula", stay_id],
  has_2_72h_cpap_lbl  = stay_id %in% ce_win[itemid == 226732L & val == "CPAP mask", stay_id]
)]
segend_audit <- elig_2h[, .(
  n = .N,
  age_med = round(median(age, na.rm = TRUE), 1),
  dur_h_med = round(median(dur_h, na.rm = TRUE), 1),
  card_icu_pct = round(100 * mean(unit_cat == "4_Card"), 1),
  sicu_pct     = round(100 * mean(unit_cat == "3_SICU_TSICU"), 1),
  micu_pct     = round(100 * mean(unit_cat == "1_MICU_Neuro"), 1),
  yr_2020_22_pct = round(100 * mean(anchor_year_group == "2020 - 2022"), 1),
  any_2_72h_nrs_cue_n   = sum(has_2_72h_nrs_cue),
  any_2_72h_nrs_cue_pct = round(100 * mean(has_2_72h_nrs_cue), 1),
  bipap_lbl_n = sum(has_2_72h_bipap_lbl),
  hfnc_lbl_n  = sum(has_2_72h_hfnc_lbl),
  cpap_lbl_n  = sum(has_2_72h_cpap_lbl)
), by = .(group = fifelse(E_src == "2_Unconfirmed_SegEnd", "Excluded_2_Unconfirmed_SegEnd", "Included_1A_1B"))]
cat("  Audit of 1,909 excluded 2_Unconfirmed_SegEnd survivors vs 14,663 1A+1B:\n")
print(segend_audit)
fwrite(segend_audit, file.path(V21_RES, "mimic_unconf_segend_audit_v21.csv"))

# Extract confirmed AND unconfirmed single-arm cue timestamps!
ce_win_s  <- split(ce_win[stay_id %in% cand_sids], ce_win[stay_id %in% cand_sids]$stay_id)
hf_win_s  <- split(hf_win[stay_id %in% cand_sids], hf_win[stay_id %in% cand_sids]$stay_id)
p94_win_s <- split(p94_win[stay_id %in% cand_sids], p94_win[stay_id %in% cand_sids]$stay_id)
inv_pre_dt <- Reduce(function(a, b) merge(a, b, by = "stay_id", all.x = TRUE),
                     list(elig_2h[stay_id %in% cand_sids, .(stay_id, next_iv_st)], trach_post, intub_post))
inv_pre_dt[, first_hard_inv := pmin(next_iv_st, first_trach_pre, first_intub_proc, na.rm = TRUE)]
inv_map <- setNames(inv_pre_dt$first_hard_inv, as.character(inv_pre_dt$stay_id))

extract_sym_v21 <- function(sid_chr) {
  cs <- ce_win_s[[sid_chr]]; hf <- hf_win_s[[sid_chr]]; p9 <- p94_win_s[[sid_chr]]; inv_t <- inv_map[[sid_chr]]
  tz <- if (!is.null(cs)) attr(cs$charttime, "tzone") else if (!is.null(hf)) attr(hf$charttime, "tzone") else attr(p9$starttime, "tzone")
  na_t <- as.POSIXct(NA, tz = tz)
  p1_niv_t <- na_t; p1_hfnc_t <- na_t; p2_niv_t <- na_t; p1_niv_mode <- NA_character_; tie_t <- na_t

  if (!is.null(cs) && nrow(cs) > 0L) {
    setorder(cs, charttime, itemid)
    for (tc in sort(unique(cs$charttime))) {
      at_t <- cs[charttime == tc]
      devs <- unique(at_t[itemid == 226732L & !is.na(val), val])
      has_inv <- any(devs %in% c("Endotracheal tube", "Tracheostomy tube", "Trach mask")) || (!is.na(inv_t) && tc >= inv_t)
      has_bi  <- any(devs == "Bipap mask"); has_cp <- any(devs == "CPAP mask"); has_hf <- any(devs == "High flow nasal cannula")
      if (!has_inv && (has_bi || has_cp) && has_hf) { tie_t <- as.POSIXct(tc, origin = "1970-01-01", tz = tz); break }
      if (!has_inv && (has_bi || has_cp) && is.na(p1_niv_t)) {
        p1_niv_t <- as.POSIXct(tc, origin = "1970-01-01", tz = tz)
        p1_niv_mode <- if (has_bi) "BiPAP_Label" else "CPAP_Label"
      }
      if (!has_inv && has_hf && is.na(p1_hfnc_t)) p1_hfnc_t <- as.POSIXct(tc, origin = "1970-01-01", tz = tz)
      if (is.na(p2_niv_t) && !has_inv && !has_hf && any(at_t$itemid %in% c(227579L, 227580L) & !is.na(at_t$valuenum) & at_t$valuenum > 0)) {
        wb <- cs[charttime >= (tc - 900) & charttime <= tc]
        ip <- wb[itemid == 227580L & !is.na(valuenum) & valuenum > 0]
        ep <- wb[itemid == 227579L & !is.na(valuenum) & valuenum > 0]
        if (nrow(ip) > 0L && nrow(ep) > 0L && ip[.N, valuenum] > ep[.N, valuenum]) {
          if (!any(wb[itemid == 226732L & !is.na(val), !val %in% c("Bipap mask", "CPAP mask")]))
            p2_niv_t <- as.POSIXct(tc, origin = "1970-01-01", tz = tz)
        }
      }
      if (!is.na(p1_niv_t) || !is.na(p1_hfnc_t) || !is.na(p2_niv_t)) break
    }
  }
  if (!is.na(tie_t)) return(list(stay_id = as.integer(sid_chr), status = "TIE", arm = NA_character_, submode = NA_character_,
                                 T_conf = tie_t, C_sym = tie_t, has_early_cue = FALSE, early_cue_min = 0))
  t_niv <- pmin(p1_niv_t, p2_niv_t, na.rm = TRUE); t_hf <- p1_hfnc_t
  if (is.na(t_niv) && is.na(t_hf)) {
    has_p94 <- !is.null(p9) && nrow(p9) > 0L; has_hf30 <- !is.null(hf) && nrow(hf) > 0L
    st_lbl <- if (has_p94 && !has_hf30) "UNCONF_225794_ONLY" else if (has_hf30 && !has_p94) "UNCONF_HF30_ONLY" else if (has_p94 && has_hf30) "UNCONF_BOTH" else "UNCONF_PARAM_ONLY"
    # NEW v2.1: record single-arm unconfirmed cue timestamp & putative arm for pre-registered S4 sensitivity!
    u_arm <- NA_character_; u_sub <- NA_character_; u_t <- na_t
    if (st_lbl == "UNCONF_225794_ONLY") {
      u_arm <- "NIV"; u_sub <- "UNCONF_225794_ONLY"; u_t <- min(p9$starttime)
    } else if (st_lbl == "UNCONF_PARAM_ONLY") {
      u_arm <- "NIV"; u_sub <- "UNCONF_PARAM_ONLY"
      p_ts <- if (!is.null(cs)) cs[((itemid %in% c(227579L, 227580L, 227582L) & !is.na(valuenum) & valuenum > 0) |
                                    (itemid == 227577L & !is.na(val) & val != "Not applicable")), charttime] else as.POSIXct(numeric(0), origin = "1970-01-01", tz = tz)
      if (length(p_ts) > 0L) u_t <- min(p_ts)
    } else if (st_lbl == "UNCONF_HF30_ONLY") {
      u_arm <- "HFNC"; u_sub <- "UNCONF_HF30_ONLY"; u_t <- min(hf$charttime)
    }
    return(list(stay_id = as.integer(sid_chr), status = st_lbl, arm = u_arm, submode = u_sub,
                T_conf = u_t, C_sym = u_t, has_early_cue = FALSE, early_cue_min = 0))
  }
  if (!is.na(t_niv) && !is.na(t_hf) && t_niv == t_hf) {
    return(list(stay_id = as.integer(sid_chr), status = "TIE", arm = NA_character_, submode = NA_character_,
                T_conf = t_niv, C_sym = t_niv, has_early_cue = FALSE, early_cue_min = 0))
  }
  if (!is.na(t_niv) && (is.na(t_hf) || t_niv < t_hf)) {
    arm <- "NIV"; T_conf <- t_niv
    subm <- if (!is.na(p1_niv_t) && p1_niv_t == T_conf) p1_niv_mode else "BiPAP_PairedParam"
    if (!is.null(hf) && any(hf$charttime < T_conf))
      return(list(stay_id = as.integer(sid_chr), status = "CROSS_ARM_EARLY_CONFLICT", arm = arm, submode = subm,
                  T_conf = T_conf, C_sym = T_conf, has_early_cue = TRUE, early_cue_min = NA_real_))
    same_cues <- c(
      if (!is.null(p9)) p9$starttime[p9$starttime < T_conf & p9$endtime >= (T_conf - 3600)] else as.POSIXct(numeric(0), origin = "1970-01-01", tz = tz),
      if (!is.null(cs)) cs[((itemid %in% c(227579L, 227580L, 227582L) & !is.na(valuenum) & valuenum > 0) |
                            (itemid == 227577L & !is.na(val) & val != "Not applicable")) & charttime < T_conf, charttime] else as.POSIXct(numeric(0), origin = "1970-01-01", tz = tz)
    )
    C_sym <- if (length(same_cues) > 0L) min(c(same_cues, T_conf)) else T_conf
    lag_m <- as.numeric(difftime(T_conf, C_sym, units = "mins"))
    return(list(stay_id = as.integer(sid_chr), status = "CONFIRMED", arm = arm, submode = subm,
                T_conf = T_conf, C_sym = C_sym, has_early_cue = (lag_m > 0), early_cue_min = lag_m))
  } else {
    arm <- "HFNC"; T_conf <- t_hf; subm <- "HFNC_Label"
    opp_niv <- (!is.null(p9) && any(p9$starttime < T_conf)) ||
               (!is.null(cs) && any(((cs$itemid %in% c(227579L, 227580L, 227582L) & !is.na(cs$valuenum) & cs$valuenum > 0) |
                                     (cs$itemid == 227577L & !is.na(cs$val) & cs$val != "Not applicable")) & cs$charttime < T_conf))
    if (opp_niv)
      return(list(stay_id = as.integer(sid_chr), status = "CROSS_ARM_EARLY_CONFLICT", arm = arm, submode = subm,
                  T_conf = T_conf, C_sym = T_conf, has_early_cue = TRUE, early_cue_min = NA_real_))
    same_cues <- if (!is.null(hf)) hf$charttime[hf$charttime < T_conf] else as.POSIXct(numeric(0), origin = "1970-01-01", tz = tz)
    C_sym <- if (length(same_cues) > 0L) min(c(same_cues, T_conf)) else T_conf
    lag_m <- as.numeric(difftime(T_conf, C_sym, units = "mins"))
    return(list(stay_id = as.integer(sid_chr), status = "CONFIRMED", arm = arm, submode = subm,
                T_conf = T_conf, C_sym = C_sym, has_early_cue = (lag_m > 0), early_cue_min = lag_m))
  }
}

res_cand <- rbindlist(lapply(as.character(cand_sids), extract_sym_v21))
cd <- Reduce(function(x, y) merge(x, y, by = "stay_id", all.x = TRUE),
             list(elig_2h[stay_id %in% cand_sids, .(stay_id, subject_id, hadm_id, intime, outtime, first_careunit,
                                                     admittime, admission_type, pre_t_death_elig_only, age, gender,
                                                     anchor_year_group, imv_start, ep1_end, E_true, E_src, dur_h,
                                                     unpl_near_E, has_prior_ext_before_E, next_iv_st)],
                  res_cand, inv_pre_dt[, .(stay_id, first_hard_inv)],
                  proc_b1[itemid == 225466L, .(first_cpr = min(starttime)), by = stay_id]))

# Compute airway-purity flags on ALL candidates with valid T_conf (BOTH CONFIRMED & single-arm UNCONF!)
postE_ett_15m_ids <- merge(ett_ev[stay_id %in% cd[!is.na(T_conf), stay_id]], cd[!is.na(T_conf), .(stay_id, E_true, T_conf)], by = "stay_id")[
  t > (E_true + 900) & t < T_conf, unique(stay_id)]
postE_ett_0m_ids  <- merge(ett_ev[stay_id %in% cd[!is.na(T_conf), stay_id]], cd[!is.na(T_conf), .(stay_id, E_true, T_conf)], by = "stay_id")[
  t > E_true & t < T_conf, unique(stay_id)]
late_227194_ids   <- merge(ext_ev[itemid == 227194L & stay_id %in% cd[!is.na(T_conf), stay_id]], cd[!is.na(T_conf), .(stay_id, E_true, T_conf)], by = "stay_id")[
  t > (E_true + 7200) & t <= T_conf, unique(stay_id)]
close_227194_ids  <- merge(ext_ev[itemid == 227194L & stay_id %in% cd[!is.na(T_conf), stay_id]], cd[!is.na(T_conf), .(stay_id, E_true, T_conf)], by = "stay_id")[
  t >= (T_conf - 7200) & t <= T_conf, unique(stay_id)]
p92_postE_ids     <- merge(p225792[stay_id %in% cd[!is.na(T_conf), stay_id]], cd[!is.na(T_conf), .(stay_id, E_true, T_conf)], by = "stay_id")[
  en > (E_true + 900) & st < T_conf, unique(stay_id)]

cd[, `:=`(
  ex_unconf_E   = (E_src == "2_Unconfirmed_SegEnd"),
  ex_unconf_nrs = (status != "CONFIRMED"),
  ex_hard_inv   = (!is.na(T_conf) & !is.na(first_hard_inv) & first_hard_inv <= T_conf),
  ex_out        = (!is.na(T_conf) & outtime <= T_conf),
  ex_death_preT = (!is.na(T_conf) & !is.na(pre_t_death_elig_only) & pre_t_death_elig_only <= T_conf),
  ex_unplan     = unpl_near_E,
  ex_prior_ext  = has_prior_ext_before_E,
  ex_cpr        = (!is.na(C_sym) & !is.na(first_cpr) & first_cpr <= C_sym),
  has_postE_ett_15m = stay_id %in% postE_ett_15m_ids,
  has_postE_ett_0m  = stay_id %in% postE_ett_0m_ids,
  has_late_227194   = stay_id %in% late_227194_ids,
  has_close_227194  = stay_id %in% close_227194_ids,
  has_p92_postE     = stay_id %in% p92_postE_ids
)]
# IMMEDIATELY DROP pre_t_death_elig_only!
cd[, pre_t_death_elig_only := NULL]

unconf_audit_dt <- cd[E_src != "2_Unconfirmed_SegEnd" & status != "CONFIRMED", .N, by = .(E_src, status)][order(E_src, status)]
cd_1ab <- cd[E_src != "2_Unconfirmed_SegEnd"]
cd_1ab[, wf_excl := fifelse(ex_unconf_nrs, paste0("1_", status),
                    fifelse(ex_hard_inv | ex_out | ex_death_preT, "2_PreT_HardExit_Reint_Trach_Out_Death",
                    fifelse(ex_unplan | ex_prior_ext, "3_Unplanned_or_Prior_Extubation",
                    fifelse(has_postE_ett_15m | has_late_227194 | has_p92_postE, "4_PostE_Airway_Contamination",
                    fifelse(ex_cpr, "5_PreC_CPR", "KEEP_FOR_CLIN_SCREEN")))))]

cd_keep <- cd_1ab[wf_excl == "KEEP_FOR_CLIN_SCREEN"]
stopifnot(sum(cd_keep$has_prior_ext_before_E) == 0L, sum(cd_keep$has_postE_ett_15m) == 0L,
          sum(cd_keep$has_late_227194) == 0L, sum(cd_keep$has_close_227194) == 0L,
          sum(cd_keep$has_p92_postE) == 0L, sum(cd_keep$unpl_near_E) == 0L)

# NEW v2.1: Also screen the 207 single-arm unconfirmed cues with IDENTICAL pre-C_sym eligibility rules!
cd_u_raw <- cd_1ab[status %in% c("UNCONF_225794_ONLY", "UNCONF_PARAM_ONLY", "UNCONF_HF30_ONLY") & !is.na(C_sym)]
cd_u_raw[, u_excl := fifelse(ex_hard_inv | ex_out | ex_death_preT, "1_PreC_HardExit_Reint_Trach_Out_Death",
                     fifelse(ex_unplan | ex_prior_ext, "2_Unplanned_or_Prior_Extubation",
                     fifelse(has_postE_ett_15m | has_late_227194 | has_p92_postE, "3_PostE_Airway_Contamination",
                     fifelse(ex_cpr, "4_PreC_CPR", "KEEP_FOR_CLIN_SCREEN"))))]
cd_u_keep <- cd_u_raw[u_excl == "KEEP_FOR_CLIN_SCREEN"]
cat(sprintf("  Unconfirmed single-arm cues (N=%d): passing airway/pre-C screen = %d (225794=%d, PARAM=%d, HF30=%d)\n",
            nrow(cd_u_raw), nrow(cd_u_keep),
            sum(cd_u_keep$status=="UNCONF_225794_ONLY"), sum(cd_u_keep$status=="UNCONF_PARAM_ONLY"), sum(cd_u_keep$status=="UNCONF_HF30_ONLY")))

# Combine confirmed + eligible unconfirmed for a single clean < C_sym covariate query!
cd_all_screen <- rbindlist(list(
  cd_keep[, is_unconf_s4 := FALSE],
  cd_u_keep[, is_unconf_s4 := TRUE]
), fill = TRUE)

cat(sprintf("\n[4/7] Querying < C_sym covariates for %d confirmed + %d unconfirmed S4 stays...\n", nrow(cd_keep), nrow(cd_u_keep)))
sids_c  <- paste(cd_all_screen$stay_id, collapse = ",")
hids_c  <- paste(unique(cd_all_screen$hadm_id), collapse = ",")
subjs_c <- paste(unique(cd_all_screen$subject_id), collapse = ",")

ce_cov <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, charttime, itemid, TRIM(value) AS val, valuenum
  FROM mimiciv_icu.chartevents
  WHERE stay_id IN (%s)
    AND itemid IN (226732, 223834, 223835,
                   220210, 224690, 220277, 220045, 220052, 220181, 225312,
                   220739, 223900, 223901, 223758, 228687, 226512, 226730,
                   223761, 223762)
", sids_c)))
vaso_c <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, starttime, endtime
  FROM mimiciv_icu.inputevents
  WHERE stay_id IN (%s) AND itemid IN (221906, 221289, 221749, 222315, 221662)
", sids_c)))
lab_c <- as.data.table(dbGetQuery(con, sprintf("
  SELECT hadm_id, specimen_id, charttime, storetime, itemid, TRIM(value) AS val, valuenum
  FROM mimiciv_hosp.labevents
  WHERE hadm_id IN (%s)
    AND itemid IN (50820, 50818, 50821, 50816, 52033, 50882, 50912, 51222, 51301, 51300, 50813, 51265, 50885)
", hids_c)))
srv_c <- as.data.table(dbGetQuery(con, sprintf("
  SELECT hadm_id, transfertime, curr_service FROM mimiciv_hosp.services WHERE hadm_id IN (%s)
", hids_c)))
prior_diag <- as.data.table(dbGetQuery(con, sprintf("
  SELECT a.subject_id, a.hadm_id AS prior_hadm_id, a.admittime AS prior_admittime, d.icd_code, d.icd_version
  FROM mimiciv_hosp.admissions a
  JOIN mimiciv_hosp.diagnoses_icd d ON a.hadm_id = d.hadm_id
  WHERE a.subject_id IN (%s)
", subjs_c)))
note_cov <- as.data.table(dbGetQuery(con, sprintf("
  SELECT hadm_id, TRUE AS has_discharge FROM mimiciv_note.discharge WHERE hadm_id IN (%s)
", hids_c)))
rad_cov <- as.data.table(dbGetQuery(con, sprintf("
  SELECT DISTINCT hadm_id, TRUE AS has_radiology FROM mimiciv_note.radiology WHERE hadm_id IN (%s)
", hids_c)))
dbDisconnect(con)

ce_cov <- merge(ce_cov, cd_all_screen[, .(stay_id, E_true, C_sym)], by = "stay_id")[charttime < C_sym]
lab_c  <- merge(lab_c, cd_all_screen[, .(stay_id, hadm_id, E_true, C_sym)], by = "hadm_id", allow.cartesian = TRUE)[
  charttime < C_sym & (is.na(storetime) | storetime < C_sym)]

code_s <- ce_cov[itemid %in% c(223758L, 228687L) & !is.na(val)][order(stay_id, charttime)]
code_agg <- code_s[, .(
  ex_dni   = grepl("DNI|Do Not Intubate|Comfort", last(val), ignore.case = TRUE),
  code_cat = fifelse(grepl("Full Code", last(val), ignore.case = TRUE), "Full_Code", "DNR_or_Other")
), by = stay_id]

ce_pre6 <- ce_cov[charttime > pmax(E_true, C_sym - 6*3600)]
gcs_l <- ce_pre6[itemid %in% c(220739L, 223900L, 223901L) & !is.na(valuenum),
                 .(gcs_sum = if (uniqueN(itemid) == 3L) sum(valuenum) else NA_real_), by = .(stay_id, charttime)][
  order(stay_id, charttime)][!is.na(gcs_sum), .(gcs_last = last(gcs_sum)), by = stay_id]
map_r <- ce_pre6[itemid %in% c(220052L, 220181L, 225312L) & !is.na(valuenum) & valuenum >= 20 & valuenum <= 220]
map_r[, is_art := itemid %in% c(220052L, 225312L)]
setorder(map_r, stay_id, charttime, -is_art)
map_l <- map_r[, .SD[1L], by = .(stay_id, charttime)][, .(map_last = last(valuenum), map_min = min(valuenum)), by = stay_id]
vp_s  <- merge(vaso_c, cd_all_screen[, .(stay_id, E_true, C_sym)], by = "stay_id")[
  endtime > pmax(E_true, C_sym - 6*3600) & starttime < C_sym, .(vaso_preC = 1L), by = stay_id]
surg_hit <- merge(cd_all_screen[, .(stay_id, hadm_id, admittime, C_sym)], surg_cf, by = "hadm_id")[
  as.Date(chartdate) >= as.Date(admittime) & as.Date(chartdate) < as.Date(C_sym), unique(stay_id)]

cd_all_screen <- Reduce(function(x, y) merge(x, y, by = "stay_id", all.x = TRUE),
                        list(cd_all_screen, code_agg, gcs_l, map_l, vp_s))
cd_all_screen[is.na(ex_dni), ex_dni := FALSE]
cd_all_screen[is.na(code_cat), code_cat := "Unrecorded"]
cd_all_screen[is.na(vaso_preC), vaso_preC := 0L]
cd_all_screen[, `:=`(
  ex_gcs   = (!is.na(gcs_last) & gcs_last < 8),
  ex_shock = (!is.na(map_last) & map_last < 50 & vaso_preC == 1L),
  ex_surg  = (stay_id %in% surg_hit)
)]
cd_all_screen[, clin_excl := fifelse(ex_dni, "1_DNI_Comfort",
                             fifelse(ex_gcs, "2_GCS_lt8",
                             fifelse(ex_shock, "3_Shock_MAP50_Vaso",
                             fifelse(ex_surg, "4_Contraind_Surgery", "PASS"))))]

d_pass_all <- cd_all_screen[clin_excl == "PASS"]
setorder(d_pass_all, stay_id)

cat(sprintf("\n[5/7] Computing deterioration pathways & baseline features (Confirmed=%d, Unconf_S4=%d)...\n",
            sum(!d_pass_all$is_unconf_s4), sum(d_pass_all$is_unconf_s4)))
ce_d <- ce_cov[stay_id %in% d_pass_all$stay_id][order(stay_id, charttime, itemid, val)]
ett_ts_s2  <- unique(ce_d[itemid == 226732L & val == "Endotracheal tube", .(stay_id, charttime)])
ce_d_noett <- ce_d[!ett_ts_s2, on = .(stay_id, charttime)]
ett_conflict_n <- nrow(ce_d_noett[itemid == 226732L & val == "Endotracheal tube"])
stopifnot(ett_conflict_n == 0L)

g_s2_inc <- calc_seg_o2_and_sf(ce_d_noett[charttime >= E_true & charttime <= (E_true + 7200)], TRUE)
g_s2_str <- calc_seg_o2_and_sf(ce_d_noett[charttime >  E_true & charttime <= (E_true + 7200)], TRUE)
g_s3     <- calc_seg_o2_and_sf(ce_d_noett[charttime > pmax(E_true + 7200, C_sym - 6*3600)], FALSE)

vit_s2 <- ce_d[charttime > E_true & charttime <= (E_true + 7200), .(
  rr_init_last   = { v <- valuenum[itemid %in% c(220210L, 224690L) & valuenum >= 4 & valuenum <= 70]; if (length(v)) last(v) else NA_real_ },
  spo2_init_last = { v <- valuenum[itemid == 220277L & valuenum >= 40 & valuenum <= 100]; if (length(v)) last(v) else NA_real_ }
), by = stay_id]
vit_s3 <- ce_d[charttime > pmax(E_true + 7200, C_sym - 6*3600), .(
  rr_pre_max    = { v <- valuenum[itemid %in% c(220210L, 224690L) & valuenum >= 4 & valuenum <= 70]; if (length(v)) max(v) else NA_real_ },
  spo2_pre_min  = { v <- valuenum[itemid == 220277L & valuenum >= 40 & valuenum <= 100]; if (length(v)) min(v) else NA_real_ },
  hr_pre_max    = { v <- valuenum[itemid == 220045L & valuenum >= 25 & valuenum <= 220]; if (length(v)) max(v) else NA_real_ },
  temp_pre_max  = { v <- fifelse(itemid == 223761L, (valuenum - 32)*5/9, fifelse(itemid == 223762L, valuenum, NA_real_))
                    v <- v[!is.na(v) & v >= 30 & v <= 43]; if (length(v)) max(v) else NA_real_ }
), by = stay_id]
near2_dt <- ce_d[charttime > pmax(E_true + 7200, C_sym - 2*3600), .(
  rr_2h_last = { v <- valuenum[itemid %in% c(220210L, 224690L) & valuenum >= 4 & valuenum <= 70]; if (length(v)) last(v) else NA_real_ },
  sp_2h_last = { v <- valuenum[itemid == 220277L & valuenum >= 40 & valuenum <= 100]; if (length(v)) last(v) else NA_real_ }
), by = stay_id]

lab_d <- lab_c[stay_id %in% d_pass_all$stay_id]
bg_sp <- lab_d[charttime > pmax(E_true, C_sym - 12*3600) & itemid %in% c(50820L, 50818L, 50821L, 50816L, 52033L), .(
  charttime = max(charttime),
  ph      = { v <- valuenum[itemid == 50820L & valuenum >= 6.8 & valuenum <= 7.8]; if (length(v)) median(v) else NA_real_ },
  pco2    = { v <- valuenum[itemid == 50818L & valuenum >= 10 & valuenum <= 150]; if (length(v)) median(v) else NA_real_ },
  po2     = { v <- valuenum[itemid == 50821L & valuenum >= 20 & valuenum <= 700]; if (length(v)) median(v) else NA_real_ },
  fio2_bg = { v <- valuenum[itemid == 50816L & valuenum >= 21 & valuenum <= 100]; if (length(v)) median(v)/100 else NA_real_ },
  is_art  = any(itemid == 52033L & grepl("^ART", val, ignore.case = TRUE))
), by = .(stay_id, specimen_id)][!is.na(ph) & !is.na(pco2)][order(stay_id, charttime)]
bg_agg <- bg_sp[, .(
  last_bg_ph   = last(ph), last_bg_time = last(charttime),
  pco2_art     = { ix <- which(is_art); if (length(ix)) pco2[tail(ix, 1L)] else NA_real_ },
  ph_art       = { ix <- which(is_art); if (length(ix)) ph[tail(ix, 1L)] else NA_real_ },
  po2_art      = { ix <- which(is_art); if (length(ix)) po2[tail(ix, 1L)] else NA_real_ },
  fio2_abg     = { ix <- which(is_art); if (length(ix)) fio2_bg[tail(ix, 1L)] else NA_real_ },
  pco2_vbg     = { ix <- which(!is_art); if (length(ix)) pco2[tail(ix, 1L)] else NA_real_ },
  ph_vbg       = { ix <- which(!is_art); if (length(ix)) ph[tail(ix, 1L)] else NA_real_ }
), by = stay_id]
bg_agg[, c3c_acid := (last_bg_ph < 7.35) & ((!is.na(ph_art) & ph_art < 7.35 & !is.na(pco2_art) & pco2_art >= 45) |
                                            (is.na(ph_art) & !is.na(ph_vbg) & ph_vbg < 7.32 & !is.na(pco2_vbg) & pco2_vbg >= 50))]

lab24_agg <- lab_d[charttime >= (C_sym - 24*3600)][order(stay_id, charttime)][, .(
  hco3_pre = { v <- valuenum[itemid == 50882L & valuenum >= 5 & valuenum <= 60]; if (length(v)) last(v) else NA_real_ },
  cr_pre   = { v <- valuenum[itemid == 50912L & valuenum >= 0.1 & valuenum <= 25]; if (length(v)) last(v) else NA_real_ },
  hb_pre   = { v <- valuenum[itemid == 51222L & valuenum >= 3 & valuenum <= 25]; if (length(v)) last(v) else NA_real_ },
  wbc_pre  = { v <- valuenum[itemid %in% c(51301L, 51300L) & valuenum > 0.1 & valuenum < 200]; if (length(v)) last(v) else NA_real_ },
  lac_pre  = { v <- valuenum[itemid == 50813L & valuenum > 0.1 & valuenum < 30]; if (length(v)) last(v) else NA_real_ },
  plt_min  = { v <- valuenum[itemid == 51265L & valuenum >= 1 & valuenum < 2000]; if (length(v)) min(v) else NA_real_ },
  bili_max = { v <- valuenum[itemid == 50885L & valuenum >= 0 & valuenum < 80]; if (length(v)) max(v) else NA_real_ }
), by = stay_id]
anth <- ce_d[itemid %in% c(226512L, 226730L) & !is.na(valuenum), .(
  wt = { v <- valuenum[itemid == 226512L & valuenum >= 25 & valuenum <= 300]; if (length(v)) last(v) else NA_real_ },
  ht = { v <- valuenum[itemid == 226730L & valuenum >= 120 & valuenum <= 230]; if (length(v)) last(v) else NA_real_ }
), by = stay_id]
srv_l <- merge(srv_c, d_pass_all[, .(hadm_id, stay_id, C_sym)], by = "hadm_id", allow.cartesian = TRUE)[
  transfertime <= C_sym][order(stay_id, transfertime)][, .(last_srv = tail(curr_service, 1L)), by = stay_id]
comorb <- merge(prior_diag, d_pass_all[, .(stay_id, subject_id, hadm_id, admittime)], by = "subject_id", allow.cartesian = TRUE)[
  prior_hadm_id != hadm_id & prior_admittime < admittime, .(
    has_prior_hosp = 1L,
    prior_copd     = as.integer(any((icd_version == 9L & grepl("^(491|492|496)", icd_code)) | (icd_version == 10L & grepl("^J4[1-4]", icd_code)))),
    prior_chf      = as.integer(any((icd_version == 9L & grepl("^428", icd_code)) | (icd_version == 10L & grepl("^I50", icd_code)))),
    prior_osa      = as.integer(any((icd_version == 9L & grepl("^(32723|27803|78057)", icd_code)) | (icd_version == 10L & grepl("^(G4733|E662)", icd_code)))),
    prior_chr_niv  = as.integer(any((icd_version == 9L & grepl("^(V462|V461)", icd_code)) | (icd_version == 10L & grepl("^(Z9981|Z991)", icd_code))))
  ), by = stay_id]

assemble_cohort <- function(base_dt, g_s2) {
  s2_o2 <- copy(g_s2$o2_sum)
  setnames(s2_o2, c("dev_last","tier_last","tier_max","any_elev_mask","o2_last","o2_max","fi_last","fi_max","t_o2_high"),
                  c("s2_dev_last","s2_tier_eff","s2_tier_max","s2_any_mask","s2_o2_last","s2_o2_max","s2_fi_last","s2_fi_max","t_s2_o2h"))
  s2_sf <- copy(g_s2$sf_sum); setnames(s2_sf, "sf_val", "sf_init_last")
  s3_o2 <- copy(g_s3$o2_sum)
  setnames(s3_o2, c("dev_last","tier_last","tier_max","any_elev_mask","o2_last","o2_max","fi_last","fi_max","t_o2_high"),
                  c("s3_dev_last","s3_tier_eff","s3_tier_max","s3_any_mask","o2_pre_last","o2_pre_max","fi_pre_last","fi_pre_max","t_s3_o2h"))
  s3_sf <- copy(g_s3$sf_sum); setnames(s3_sf, "sf_val", "sf_pre_min")

  x <- Reduce(function(a, b) merge(a, b, by = "stay_id", all.x = TRUE),
              list(base_dt, s2_o2, s2_sf, s3_o2, s3_sf, vit_s2, vit_s3, near2_dt, bg_agg, lab24_agg, anth, srv_l, comorb))
  x <- merge(x, note_cov, by = "hadm_id", all.x = TRUE)
  x <- merge(x, rad_cov, by = "hadm_id", all.x = TRUE)
  x[is.na(has_discharge), has_discharge := FALSE]
  x[is.na(has_radiology), has_radiology := FALSE]
  for (cc in c("has_prior_hosp", "prior_copd", "prior_chf", "prior_osa", "prior_chr_niv")) x[is.na(get(cc)), (cc) := 0L]
  x[is.na(c3c_acid), c3c_acid := FALSE]

  x[, fi2_last := fifelse(!is.na(s2_fi_last), s2_fi_last,
                  fifelse(!is.na(s2_dev_last) & s2_dev_last == "None", 0.21,
                  fifelse((is.na(s2_dev_last) | s2_dev_last %in% NC_DEVS) & !is.na(s2_o2_last) & s2_o2_last <= 6, 0.21 + 0.03*s2_o2_last, NA_real_)))]
  x[, fi3_max  := fifelse(!is.na(fi_pre_max), fi_pre_max,
                  fifelse(!is.na(s3_dev_last) & s3_dev_last == "None", 0.21,
                  fifelse((is.na(s3_dev_last) | s3_dev_last %in% NC_DEVS) & !is.na(o2_pre_max) & o2_pre_max <= 6, 0.21 + 0.03*o2_pre_max, NA_real_)))]
  x[, p1_rr := (!is.na(rr_init_last) & rr_init_last < 22 & !is.na(rr_pre_max) & rr_pre_max >= 22) |
               (!is.na(rr_init_last) & rr_init_last >= 22 & !is.na(rr_pre_max) & (rr_pre_max - rr_init_last) >= 4) |
               (is.na(rr_init_last) & !is.na(rr_pre_max) & rr_pre_max > 25)]
  x[, p2_sp := (!is.na(spo2_init_last) & spo2_init_last > 93 & !is.na(spo2_pre_min) & spo2_pre_min <= 93) |
               (!is.na(spo2_init_last) & spo2_init_last <= 93 & !is.na(spo2_pre_min) & (spo2_pre_min - spo2_init_last) <= -3) |
               (is.na(spo2_init_last) & !is.na(spo2_pre_min) & spo2_pre_min <= 90)]
  x[, has_ref := !is.na(s2_tier_eff) | !is.na(s2_o2_last) | !is.na(s2_fi_last)]
  x[, s3_oevl := !is.na(s3_tier_eff) | !is.na(o2_pre_max) | !is.na(fi_pre_max)]
  x[, p3_o2_rel := has_ref & s3_oevl & (
    (!is.na(s2_tier_eff) & s2_tier_eff <= 1L & !is.na(s3_tier_eff) & s3_tier_eff <= 1L &
       !is.na(o2_pre_max) & ((!is.na(s2_o2_last) & (o2_pre_max - s2_o2_last) >= 2) | (s2_tier_eff == 0L & o2_pre_max >= 2))) |
    (!is.na(s2_tier_eff) & !is.na(s3_tier_eff) & s3_tier_eff > s2_tier_eff) |
    (!is.na(fi2_last) & !is.na(fi3_max) & (fi3_max - fi2_last) >= 0.06) |
    (!is.na(sf_init_last) & !is.na(sf_pre_min) & sf_pre_min <= 260 & (sf_pre_min - sf_init_last) <= -25)
  )]
  x[, p3_o2_fb := !has_ref & s3_oevl & ((!is.na(o2_pre_max) & o2_pre_max >= 6) | (!is.na(s3_tier_eff) & s3_tier_eff >= 2L) | (!is.na(fi3_max) & fi3_max >= 0.40))]
  x[, p3_o2    := p3_o2_rel | p3_o2_fb]
  x[, det_any  := p1_rr | p2_sp | p3_o2 | c3c_acid]
  x[, det_nofb := p1_rr | p2_sp | p3_o2_rel | c3c_acid]
  x[, n_paths  := as.integer(p1_rr) + as.integer(p2_sp) + as.integer(p3_o2) + as.integer(c3c_acid)]
  x[, solely_p4_early_bg := (!p1_rr & !p2_sp & !p3_o2 & c3c_acid & !is.na(last_bg_time) & last_bg_time <= (E_true + 7200))]

  surg_srvs <- c("SURG","CSURG","NSURG","TSURG","VSURG","ORTHO","TRAUM","GYN","GU","ENT","PSURG","OBS")
  x[, is_surg_srv := !is.na(last_srv) & (last_srv %in% surg_srvs)]
  x[, adm_cat := fifelse(!is_surg_srv & !grepl("SURGICAL|ELECTIVE", admission_type), "1_Medical",
                 fifelse(admission_type %in% c("SURGICAL SAME DAY ADMISSION", "ELECTIVE"), "2_Surgical_Elective", "3_Surgical_Urgent"))]
  x[, unit_cat := fifelse(grepl("MICU/SICU", first_careunit), "2_Mixed",
                  fifelse(grepl("SICU", first_careunit), "3_SICU_TSICU",
                  fifelse(grepl("CCU|CVICU", first_careunit), "4_Card", "1_MICU_Neuro")))]
  x[, male := as.integer(gender == "M")]
  x[, bmi  := fifelse(!is.na(wt) & !is.na(ht), wt / ((ht/100)^2), NA_real_)]
  x[!is.na(bmi) & (bmi < 12 | bmi > 90), bmi := NA_real_]
  x[, obese30 := fifelse(!is.na(bmi), as.integer(bmi >= 30.0), NA_integer_)]
  x[, hrs_E_to_C := as.numeric(difftime(C_sym, E_true, units = "hours"))]
  x[, is_night_C := as.integer(as.POSIXlt(C_sym)$hour >= 21L | as.POSIXlt(C_sym)$hour < 6L)]
  x[, near2h_abn := as.integer((!is.na(rr_2h_last) & rr_2h_last >= 22) | (!is.na(sp_2h_last) & sp_2h_last <= 93))]
  x[, delta_rr   := rr_pre_max - rr_init_last]
  x[, delta_spo2 := spo2_pre_min - spo2_init_last]
  x[, s3_mask    := as.integer(!is.na(s3_tier_eff) & s3_tier_eff >= 2L)]
  x[, s2_elev    := as.integer((!is.na(s2_o2_last) & s2_o2_last >= 4) | (!is.na(s2_tier_eff) & s2_tier_eff >= 2L) | (!is.na(fi2_last) & fi2_last >= 0.35))]
  x[, fi_for_pf  := fifelse(!is.na(fio2_abg), fio2_abg, fifelse(!is.na(fi3_max), fi3_max, 0.21))]
  x[, pf_art     := fifelse(!is.na(po2_art) & !is.na(fi_for_pf) & fi_for_pf > 0, po2_art / fi_for_pf, NA_real_)]
  x[, sofa_resp  := fifelse(!is.na(pf_art), fifelse(pf_art < 200, 2L, fifelse(pf_art < 300, 1L, 0L)),
                    fifelse(!is.na(sf_pre_min), fifelse(sf_pre_min < 235, 2L, fifelse(sf_pre_min < 315, 1L, 0L)), 0L))]
  x[, sofa_coag  := fifelse(is.na(plt_min), 0L, fifelse(plt_min < 20, 4L, fifelse(plt_min < 50, 3L, fifelse(plt_min < 100, 2L, fifelse(plt_min < 150, 1L, 0L)))))]
  x[, sofa_liv   := fifelse(is.na(bili_max), 0L, fifelse(bili_max >= 12, 4L, fifelse(bili_max >= 6, 3L, fifelse(bili_max >= 2, 2L, fifelse(bili_max >= 1.2, 1L, 0L)))))]
  x[, sofa_cv    := fifelse(vaso_preC == 1L, 3L, fifelse(!is.na(map_min) & map_min < 70, 1L, 0L))]
  x[, sofa_cns   := fifelse(is.na(gcs_last) | gcs_last >= 15, 0L, fifelse(gcs_last >= 13, 1L, fifelse(gcs_last >= 10, 2L, 3L)))]
  x[, sofa_ren   := fifelse(is.na(cr_pre), 0L, fifelse(cr_pre >= 5, 4L, fifelse(cr_pre >= 3.5, 3L, fifelse(cr_pre >= 2, 2L, fifelse(cr_pre >= 1.2, 1L, 0L)))))]
  x[, sofa_preC  := sofa_resp + sofa_coag + sofa_liv + sofa_cv + sofa_cns + sofa_ren]
  x[, gcs_cat    := fifelse(is.na(gcs_last), "4_Unrecorded", fifelse(gcs_last == 15, "1_GCS_15", fifelse(gcs_last >= 13, "2_GCS_13_14", "3_GCS_8_12")))]
  x[, has_abg    := !is.na(pco2_art)]
  x[, has_any_bg := !is.na(pco2_art) | !is.na(pco2_vbg)]
  x[, hypercap_any := (!is.na(pco2_art) & pco2_art >= 45) | (is.na(pco2_art) & !is.na(pco2_vbg) & pco2_vbg >= 50)]
  x[, co2_3cat   := fifelse(hypercap_any, "1_Hypercap", fifelse(has_any_bg, "2_NonHypercap", "3_Unmeasured"))]
  x[, sf_cat     := fifelse(!is.na(sf_pre_min), "1_Measured_SF",
                    fifelse(!is.na(spo2_pre_min) & spo2_pre_min > 97, "2_SpO2_gt97_NonHypox", "3_O2_or_SpO2_Unpaired"))]
  x[, arm_detail := fifelse(arm == "HFNC", "HFNC", fifelse(submode == "CPAP_Label", "CPAP",
                    fifelse(is_unconf_s4 == TRUE, "UNCONF_NIV", "BiPAP")))]
  setorder(x, stay_id)
  x
}

d_inc_all <- assemble_cohort(d_pass_all, g_s2_inc)
d_str_all <- assemble_cohort(d_pass_all[is_unconf_s4 == FALSE], g_s2_str)

d_delay_inc   <- copy(d_inc_all[is_unconf_s4 == FALSE])
d_niv_sec     <- copy(d_delay_inc[det_any == TRUE])
d_bipap_pr    <- copy(d_niv_sec[arm_detail %in% c("BiPAP", "HFNC")])
d_bipap_str   <- copy(d_str_all[det_any == TRUE & arm_detail %in% c("BiPAP", "HFNC")])

# Pre-registered S4 unconfirmed single-arm cue cohort (eligible + deteriorated!)
d_unconf_pass <- copy(d_inc_all[is_unconf_s4 == TRUE])
d_unconf_det  <- copy(d_unconf_pass[det_any == TRUE])
s4_funnel <- data.table(
  stage = c("Raw_SingleArm_Unconf_1A_1B", "Pass_Airway_PreC_HardExit", "Pass_PreC_ClinExcl", "Pass_Deterioration_4Path_S4_Eligible"),
  total = c(nrow(cd_u_raw), nrow(cd_u_keep), nrow(d_unconf_pass), nrow(d_unconf_det)),
  unconf_225794_niv = c(sum(cd_u_raw$status=="UNCONF_225794_ONLY"), sum(cd_u_keep$status=="UNCONF_225794_ONLY"),
                        sum(d_unconf_pass$status=="UNCONF_225794_ONLY"), sum(d_unconf_det$status=="UNCONF_225794_ONLY")),
  unconf_param_niv  = c(sum(cd_u_raw$status=="UNCONF_PARAM_ONLY"), sum(cd_u_keep$status=="UNCONF_PARAM_ONLY"),
                        sum(d_unconf_pass$status=="UNCONF_PARAM_ONLY"), sum(d_unconf_det$status=="UNCONF_PARAM_ONLY")),
  unconf_hf30_hfnc  = c(sum(cd_u_raw$status=="UNCONF_HF30_ONLY"), sum(cd_u_keep$status=="UNCONF_HF30_ONLY"),
                        sum(d_unconf_pass$status=="UNCONF_HF30_ONLY"), sum(d_unconf_det$status=="UNCONF_HF30_ONLY"))
)
cat("  Pre-registered S4 unconfirmed-cue screening funnel:\n")
print(s4_funnel)
fwrite(s4_funnel, file.path(V21_RES, "mimic_unconf_s4_funnel_v21.csv"))

# Bit-exact verification against v2.0 primary & secondary stay_ids!
v20_s1_path <- file.path(dirname(V21_ROOT), "analysis_v2.0", "data", "mimic_stage1_blinded_v2.rds")
if (file.exists(v20_s1_path)) {
  v20_s1 <- readRDS(v20_s1_path)
  stopifnot(identical(d_bipap_pr$stay_id, v20_s1$d_bipap_primary$stay_id))
  stopifnot(identical(d_niv_sec$stay_id,  v20_s1$d_niv_secondary$stay_id))
  stopifnot(identical(d_bipap_str$stay_id, v20_s1$d_bipap_strict$stay_id))
  cat("  [VERIFY] 100% bit-exact stay_id match with locked v2.0 Primary (588), Secondary (774), and Strict S2 (589)!\n")
}

cat("\n[6/7] Fitting disciplined v2.1 OW PS with explicit Protocol Deviation Logging & wKS diagnostics...\n")
CONT_23 <- c("age", "bmi", "dur_h", "hrs_E_to_C", "rr_init_last", "rr_pre_max",
             "spo2_init_last", "spo2_pre_min", "sf_init_last", "sf_pre_min", "fi3_max", "pf_art",
             "sofa_preC", "hr_pre_max", "map_min", "temp_pre_max", "wbc_pre", "cr_pre", "hb_pre",
             "lac_pre", "pco2_art", "ph_art", "hco3_pre")

fit_and_select_ps_v21 <- function(dt_in, label) {
  A <- as.integer(dt_in$arm == "NIV")
  X <- build_mimic_X_v21(dt_in, mode = "full")
  lams <- c(0.010, 0.005, 0.003)
  grid_rows <- list(); fits <- list()
  for (lm in lams) {
    ft <- fit_ridge_logit_v2(X, A, lam = lm, support_scale = FALSE)
    w  <- ifelse(A == 1L, 1.0 - ft$ps, ft$ps)
    ess1 <- sum(w[A == 1L])^2 / sum(w[A == 1L]^2)
    ess0 <- sum(w[A == 0L])^2 / sum(w[A == 0L]^2)
    se_th <- sqrt(0.27 * 0.73 * (1/ess1 + 1/ess0)) * 100
    cs_pct <- 100 * mean(ft$ps >= 0.05 & ft$ps <= 0.95)
    mat_smds <- apply(X[, -1, drop = FALSE], 2, calc_smd_unw, a = A, w = w)
    raw_smds <- vapply(CONT_23, function(v) calc_smd_unw(dt_in[[v]], A, w), numeric(1L))
    raw_wks  <- vapply(CONT_23, function(v) calc_wks(dt_in[[v]], A, w), numeric(1L))
    log_wbc_smd <- calc_smd_unw(log1p(dt_in$wbc_pre), A, w)
    grid_rows[[length(grid_rows) + 1L]] <- data.table(
      comparison = label, lam = lm, n = nrow(dt_in), n1 = sum(A == 1L), n0 = sum(A == 0L),
      p_cols = ft$p_non_int, p_over_min_arm = round(ft$p_non_int / min(sum(A == 1L), sum(A == 0L)), 3),
      ess1 = round(ess1, 2), ess0 = round(ess0, 2), cs_05_95_pct = round(cs_pct, 1),
      ps_min = round(min(ft$ps), 4), ps_max = round(max(ft$ps), 4),
      design_max_smd = round(max(abs(mat_smds)), 4),
      raw23_max_smd  = round(max(abs(raw_smds), na.rm = TRUE), 4),
      raw23_max_var  = names(which.max(abs(raw_smds))),
      log_wbc_smd    = round(log_wbc_smd, 4),
      raw23_max_wks  = round(max(raw_wks, na.rm = TRUE), 4),
      n_wks_gt10     = sum(raw_wks > 0.10, na.rm = TRUE),
      wks_gt10_vars  = paste(sprintf("%s=%.3f", names(raw_wks)[!is.na(raw_wks) & raw_wks > 0.10],
                                     raw_wks[!is.na(raw_wks) & raw_wks > 0.10]), collapse = "; "),
      se_th_pp = round(se_th, 2), mde80_pp = round(2.80 * se_th, 1), ci95_hw_pp = round(1.96 * se_th, 1)
    )
    fits[[as.character(lm)]] <- list(fit = ft, w = w, X = X, mat_smds = mat_smds, raw_smds = raw_smds, raw_wks = raw_wks)
  }
  grid_dt <- rbindlist(grid_rows)
  elig_l <- grid_dt[design_max_smd < 0.05 & raw23_max_smd < 0.05]
  rule_dev <- FALSE
  if (nrow(elig_l) > 0L) {
    chosen_lam <- elig_l[order(n_wks_gt10, -lam)]$lam[1L]
  } else {
    chosen_lam <- grid_dt[order(raw23_max_smd)]$lam[1L]
    rule_dev <- TRUE
    cat(sprintf("  [PROTOCOL DEVIATION LOG] %s: No lambda in grid met raw23_max_smd < 0.05 (min=%.4f on raw '%s'; modeled log1p(wbc_pre) SMD=%.4f). Fallback selected lam=%.3f (note: lam=0.005 sensitivity also reported).\n",
                label, min(grid_dt$raw23_max_smd), grid_dt[which.min(raw23_max_smd)]$raw23_max_var,
                grid_dt[which.min(raw23_max_smd)]$log_wbc_smd, chosen_lam))
  }
  sel <- fits[[as.character(chosen_lam)]]
  list(chosen_lam = chosen_lam, rule_deviation = rule_dev, grid = grid_dt, fit = sel$fit, w = sel$w, X = sel$X,
       mat_smds = sel$mat_smds, raw_smds = sel$raw_smds, raw_wks = sel$raw_wks)
}

ps_bipap <- fit_and_select_ps_v21(d_bipap_pr, "PRIMARY_BiPAP_vs_HFNC")
ps_niv   <- fit_and_select_ps_v21(d_niv_sec,  "SECONDARY_Total_NIV_vs_HFNC")
d_bipap_pr[, `:=`(ps_v2 = ps_bipap$fit$ps, ow_v2 = ps_bipap$w)]
d_niv_sec[,  `:=`(ps_v2 = ps_niv$fit$ps,   ow_v2 = ps_niv$w)]

# Export weighted eCDF quantiles for the 3 high-wKS variables (R3-m3)
ecdf_vars <- c("sf_init_last", "fi3_max", "ph_art")
A_bi <- as.integer(d_bipap_pr$arm == "NIV"); w_bi <- d_bipap_pr$ow_v2
ecdf_dt <- rbindlist(lapply(ecdf_vars, function(v) {
  x <- d_bipap_pr[[v]]
  q_p <- c(0.10, 0.25, 0.50, 0.75, 0.90)
  q1 <- w_quantile(x[A_bi==1], w_bi[A_bi==1], q_p)
  q0 <- w_quantile(x[A_bi==0], w_bi[A_bi==0], q_p)
  data.table(variable = v, n_obs = sum(!is.na(x)),
             smd_ow = round(calc_smd_unw(x, A_bi, w_bi), 4),
             wks_ow = round(calc_wks(x, A_bi, w_bi), 4),
             bipap_q10_q25_q50_q75_q90 = paste(round(q1, 3), collapse = " / "),
             hfnc_q10_q25_q50_q75_q90  = paste(round(q0, 3), collapse = " / "))
}))
fwrite(ecdf_dt, file.path(V21_RES, "mimic_high_wks_ecdf_v21.csv"))

# Export expanded Table 1 (including ALL anchor_year_group strata, log1p(WBC), multi_path_ge2!)
cat("\n[7/7] Exporting expanded Table 1, 1A vs 1B, BiPAP_PairedParam vs Label & Stage 1 RDS...\n")
build_table1_v21 <- function(dt, include_submodes = FALSE) {
  A <- as.integer(dt$arm == "NIV"); w <- dt$ow_v2; a1 <- (A == 1L); a0 <- (A == 0L)
  rows <- list()
  add_cont <- function(lbl, vec, role, digits = 1L) {
    v <- vec; n_obs <- sum(!is.na(v))
    lbl2 <- if (n_obs < nrow(dt)) sprintf("%s (n=%d: %d/%d)", lbl, n_obs, sum(!is.na(v[a1])), sum(!is.na(v[a0]))) else lbl
    r <- data.table(
      Variable = lbl2, Role = role,
      Arm1_Unw = fmt_med_iqr(v[a1], digits), Arm0_Unw = fmt_med_iqr(v[a0], digits), SMD_Unw = round(calc_smd_unw(v, A), 3),
      Arm1_OW = fmt_w_med_iqr(v[a1], w[a1], digits), Arm0_OW = fmt_w_med_iqr(v[a0], w[a0], digits),
      SMD_OW = round(calc_smd_unw(v, A, w), 3), wKS_OW = round(calc_wks(v, A, w), 4)
    )
    if (include_submodes) r[, `:=`(BiPAP_Unw = fmt_med_iqr(v[dt$arm_detail=="BiPAP"], digits), CPAP_Unw = fmt_med_iqr(v[dt$arm_detail=="CPAP"], digits))]
    rows[[length(rows) + 1L]] <<- r
  }
  add_bin <- function(lbl, expr_vec, role) {
    v <- as.integer(expr_vec)
    r <- data.table(
      Variable = lbl, Role = role,
      Arm1_Unw = fmt_n_pct(v[a1]), Arm0_Unw = fmt_n_pct(v[a0]), SMD_Unw = round(calc_smd_unw(v, A), 3),
      Arm1_OW = fmt_w_pct(v[a1], w[a1]), Arm0_OW = fmt_w_pct(v[a0], w[a0]),
      SMD_OW = round(calc_smd_unw(v, A, w), 3), wKS_OW = NA_real_
    )
    if (include_submodes) r[, `:=`(BiPAP_Unw = fmt_n_pct(v[dt$arm_detail=="BiPAP"]), CPAP_Unw = fmt_n_pct(v[dt$arm_detail=="CPAP"]))]
    rows[[length(rows) + 1L]] <<- r
  }
  add_cont("Age (years)", dt$age, "PS_Modeled", 1L)
  add_bin("Male sex", dt$male, "PS_Modeled")
  add_cont("BMI (kg/m2)", dt$bmi, "PS_Modeled", 1L)
  add_bin("Obesity (BMI >= 30 kg/m2)", dt$obese30, "Display")
  add_bin("Admission type: Medical", dt$adm_cat == "1_Medical", "PS_Modeled")
  add_bin("Admission type: Elective surgical", dt$adm_cat == "2_Surgical_Elective", "PS_Modeled")
  add_bin("Admission type: Urgent surgical", dt$adm_cat == "3_Surgical_Urgent", "PS_Modeled")
  add_bin("ICU unit: MICU/Neuro", dt$unit_cat == "1_MICU_Neuro", "PS_Modeled")
  add_bin("ICU unit: Mixed MICU/SICU", dt$unit_cat == "2_Mixed", "PS_Modeled")
  add_bin("ICU unit: SICU/TSICU", dt$unit_cat == "3_SICU_TSICU", "PS_Modeled")
  add_bin("ICU unit: Cardiac (CCU/CVICU)", dt$unit_cat == "4_Card", "PS_Modeled")
  for (yg in sort(unique(dt$anchor_year_group))) {
    add_bin(sprintf("Anchor year: %s", gsub(" - ", "-", yg)), dt$anchor_year_group == yg, "PS_Modeled")
  }
  add_bin("Extubation anchor: 1A Explicit 227194", dt$E_src == "1A_Explicit_227194", "Display")
  add_cont("First continuous IMV duration (h)", dt$dur_h, "PS_Modeled", 1L)
  add_bin("Prior hospitalization record", dt$has_prior_hosp, "PS_Modeled")
  add_bin("Prior COPD", dt$prior_copd, "PS_Modeled")
  add_bin("Prior CHF", dt$prior_chf, "PS_Modeled")
  add_bin("Prior OSA / OHS", dt$prior_osa, "PS_Modeled")
  add_bin("Prior home O2 / chronic NIV", dt$prior_chr_niv, "PS_Modeled")
  add_cont("Interval E_true to C_sym (h)", dt$hrs_E_to_C, "PS_Modeled", 1L)
  add_bin("Nighttime C_sym (21:00-05:59)", dt$is_night_C, "PS_Modeled")
  add_bin("Symmetric early-cue shift (C_sym < T_conf)", dt$has_early_cue, "Display")
  add_bin("Multi-pathway deterioration (>= 2 pathways)", dt$n_paths >= 2L, "Display")
  add_cont("S2 last RR (breaths/min)", dt$rr_init_last, "PS_Modeled", 1L)
  add_cont("S3 max RR (breaths/min)", dt$rr_pre_max, "PS_Modeled", 1L)
  add_cont("Delta RR (S3 max - S2 last)", dt$delta_rr, "Display", 1L)
  add_cont("S2 last SpO2 (%)", dt$spo2_init_last, "PS_Modeled", 1L)
  add_cont("S3 min SpO2 (%)", dt$spo2_pre_min, "PS_Modeled", 1L)
  add_cont("Delta SpO2 (S3 min - S2 last)", dt$delta_spo2, "Display", 1L)
  add_cont("S2 baseline paired SpO2/FiO2", dt$sf_init_last, "PS_Modeled", 0L)
  add_cont("S3 min time-paired SpO2/FiO2", dt$sf_pre_min, "PS_Modeled", 0L)
  add_cont("S3 max comparable FiO2 (0-1)", dt$fi3_max, "PS_Modeled", 2L)
  add_bin("S3 elevated mask tier (Tier >= 2)", dt$s3_mask, "PS_Modeled")
  add_bin("Near-2h last vital still abnormal", dt$near2h_abn, "PS_Modeled")
  add_bin("ABG measured (<12h, storetime<C)", dt$has_abg, "Display")
  add_cont("Arterial PaO2/FiO2 (mmHg)", dt$pf_art, "PS_Modeled", 0L)
  add_cont("Arterial pH", dt$ph_art, "PS_Modeled", 3L)
  add_cont("Arterial PaCO2 (mmHg)", dt$pco2_art, "PS_Modeled", 1L)
  add_bin("CO2 stratum 1: Hypercapnia", dt$co2_3cat == "1_Hypercap", "PS_Modeled")
  add_bin("  - Uncorrected hypercapnic acidemia", dt$c3c_acid, "PS_Modeled")
  add_bin("CO2 stratum 2: Non-hypercapnic BG", dt$co2_3cat == "2_NonHypercap", "PS_Modeled")
  add_bin("CO2 stratum 3: BG unmeasured", dt$co2_3cat == "3_Unmeasured", "PS_Modeled")
  add_cont("Serum HCO3- (mmol/L, 24h)", dt$hco3_pre, "PS_Modeled", 1L)
  add_cont("Simplified pre-C SOFA proxy", dt$sofa_preC, "PS_Modeled", 0L)
  add_cont("Pre-C 6h max HR (bpm)", dt$hr_pre_max, "PS_Modeled", 0L)
  add_cont("Pre-C 6h min MAP (mmHg)", dt$map_min, "PS_Modeled", 0L)
  add_bin("Vasopressor active pre-C", dt$vaso_preC, "PS_Modeled")
  add_bin("GCS = 15 (fully alert)", dt$gcs_cat == "1_GCS_15", "PS_Modeled")
  add_bin("GCS 13-14 (mildly drowsy)", dt$gcs_cat == "2_GCS_13_14", "PS_Modeled")
  add_bin("GCS 8-12 (moderate impairment)", dt$gcs_cat == "3_GCS_8_12", "PS_Modeled")
  add_bin("GCS unrecorded pre-C 6h", dt$gcs_cat == "4_Unrecorded", "PS_Modeled")
  add_cont("Pre-C 6h max Temperature (C)", dt$temp_pre_max, "PS_Modeled", 1L)
  add_cont("Pre-C 24h WBC raw (10^9/L)", dt$wbc_pre, "Display_RawScale", 1L)
  add_cont("Pre-C 24h log1p(WBC) [modeled]", log1p(dt$wbc_pre), "PS_Modeled", 2L)
  add_cont("Pre-C 24h Lactate (mmol/L)", dt$lac_pre, "PS_Modeled", 1L)
  add_cont("Pre-C 24h Creatinine (mg/dL)", dt$cr_pre, "PS_Modeled", 2L)
  add_cont("Pre-C 24h Hemoglobin (g/dL)", dt$hb_pre, "PS_Modeled", 1L)
  add_bin("Code status: Full Code", dt$code_cat == "Full_Code", "PS_Modeled")
  add_bin("MIMIC-IV-Note discharge summary available", dt$has_discharge, "Display")
  out_t <- rbindlist(rows)
  if (include_submodes) setcolorder(out_t, c("Variable","Role","Arm1_Unw","BiPAP_Unw","CPAP_Unw","Arm0_Unw","SMD_Unw","Arm1_OW","Arm0_OW","SMD_OW","wKS_OW"))
  out_t
}

t1_bi  <- build_table1_v21(d_bipap_pr, FALSE)
t1_niv <- build_table1_v21(d_niv_sec,  TRUE)
fwrite(t1_bi,  file.path(V21_RES, "mimic_table1_bipap_primary_v21.csv"))
fwrite(t1_niv, file.path(V21_RES, "mimic_table1_niv_secondary_v21.csv"))

# 1A vs 1B baseline descriptive table (R1-M5)
esrc_tab <- d_bipap_pr[, .(
  n = .N, bipap_n = sum(arm_detail=="BiPAP"), hfnc_n = sum(arm_detail=="HFNC"),
  age_med = round(median(age), 1), dur_h_med = round(median(dur_h), 1),
  hrs_EC_med = round(median(hrs_E_to_C), 1),
  surg_pct = round(100*mean(adm_cat != "1_Medical"), 1),
  surg_urg_pct = round(100*mean(adm_cat == "3_Surgical_Urgent"), 1),
  card_icu_pct = round(100*mean(unit_cat == "4_Card"), 1),
  hypercap_pct = round(100*mean(co2_3cat == "1_Hypercap"), 1),
  sofa_med = round(median(sofa_preC), 1),
  multi_path_pct = round(100*mean(n_paths >= 2L), 1)
), by = .(E_src, arm_detail)][order(E_src, arm_detail)]
fwrite(esrc_tab, file.path(V21_RES, "mimic_1A_vs_1B_baseline_v21.csv"))

# BiPAP_PairedParam (n=43) vs BiPAP_Label (n=232) descriptive table (R1-m5)
subm_tab <- d_bipap_pr[arm_detail == "BiPAP", .(
  n = .N, age_med = round(median(age), 1), dur_h_med = round(median(dur_h), 1),
  hrs_EC_med = round(median(hrs_E_to_C), 1),
  night_pct = round(100*mean(is_night_C), 1),
  surg_pct = round(100*mean(adm_cat != "1_Medical"), 1),
  hypercap_pct = round(100*mean(co2_3cat == "1_Hypercap"), 1),
  osa_pct = round(100*mean(prior_osa), 1),
  sofa_med = round(median(sofa_preC), 1),
  rr_max_med = round(median(rr_pre_max, na.rm=TRUE), 1),
  spo2_min_med = round(median(spo2_pre_min, na.rm=TRUE), 1),
  early_cue_pct = round(100*mean(has_early_cue), 1)
), by = submode]
fwrite(subm_tab, file.path(V21_RES, "mimic_bipap_submode_baseline_v21.csv"))

# Waterfall & Signal pathways
wf_dt <- data.table(
  step = c("01_Adult_IMV_Stays_Any","02_First_Bridged_Continuous_IMV_ge12h_Hosp",
           "02a_Explicit_1A_227194","02b_Explicit_1B_ETT_to_NonETT","02c_Unconfirmed_SegEnd_Excluded_Design",
           "03_Alive_InICU_NoEarlyReint_gt_E2h","04_No_PreExisting_Tracheostomy_le_E2h",
           "05_No_Early_Prophylactic_NRS_le_E2h_All","05a_No_Early_NRS_Explicit_1A_1B",
           "06_Raw_2_72h_NRS_Cue_Candidates_1A_1B","07_Excl_Unconfirmed_or_Tie_or_CrossArm_1A_1B",
           "08_Excl_PreT_HardExit_Reint_Trach_Out_Death","09_Excl_Unplanned_or_Prior_Extubation",
           "10_Excl_PostE_Airway_Contamination_ETT_227194_225792","11_Excl_PreC_Clinical_CPR_DNI_GCS_Shock_Surg",
           "12_Clean_Full_Delayed_1A_1B","13_Deteriorated_Secondary_Total_NIV_vs_HFNC",
           "14_Deteriorated_Primary_Pure_BiPAP_vs_HFNC"),
  count = c(length(adult_iv_sids), n_base0_all, n_base0_1a, n_base0_1b, n_base0_unconf,
            n_base1a, n_base1b, n_elig2h_all, n_elig2h_1ab, nrow(cd_1ab),
            sum(cd_1ab$ex_unconf_nrs), sum(cd_1ab$wf_excl=="2_PreT_HardExit_Reint_Trach_Out_Death"),
            sum(cd_1ab$wf_excl=="3_Unplanned_or_Prior_Extubation"),
            sum(cd_1ab$wf_excl=="4_PostE_Airway_Contamination"),
            sum(cd_1ab$wf_excl=="5_PreC_CPR") + sum(cd_all_screen[is_unconf_s4==FALSE]$clin_excl != "PASS"),
            nrow(d_delay_inc), nrow(d_niv_sec), nrow(d_bipap_pr))
)
fwrite(wf_dt, file.path(V21_RES, "mimic_waterfall_v21.csv"))

sig_dt <- d_niv_sec[, .(
  n = .N, p1_rr = sum(p1_rr), p1_only = sum(p1_rr & !p2_sp & !p3_o2 & !c3c_acid),
  p2_sp = sum(p2_sp), p2_only = sum(!p1_rr & p2_sp & !p3_o2 & !c3c_acid),
  p3_o2 = sum(p3_o2), p3_only = sum(!p1_rr & !p2_sp & p3_o2 & !c3c_acid),
  p4_acid = sum(c3c_acid), p4_only = sum(!p1_rr & !p2_sp & !p3_o2 & c3c_acid),
  p4_only_early2h = sum(solely_p4_early_bg), multi_path_ge2 = sum(n_paths >= 2L),
  s2_o2_ref_pct = round(100 * mean(has_ref), 1), det_nofb = sum(det_nofb),
  near2h_abn_pct = round(100 * mean(near2h_abn), 1),
  early_cue_shift_n = sum(has_early_cue), early_cue_shift_pct = round(100 * mean(has_early_cue), 1),
  note_disch_n = sum(has_discharge), note_disch_pct = round(100 * mean(has_discharge), 1)
), by = arm_detail]
fwrite(sig_dt, file.path(V21_RES, "mimic_signal_pathways_v21.csv"))

diag_json <- list(
  version = "v2.1-Technical-Revision",
  outcome_isolated = TRUE,
  p225792_interior_extub_capped_rows = n_p92_capped,
  airway_purity_assertions = list(
    prior_227194_before_E = 0L, postE_ett_gt15m = sum(d_niv_sec$has_postE_ett_15m),
    postE_ett_gt0m_bipap = sum(d_bipap_pr$has_postE_ett_0m),
    postE_ett_gt0m_bipap_arm1 = sum(d_bipap_pr$has_postE_ett_0m & d_bipap_pr$arm_detail=="BiPAP"),
    postE_ett_gt0m_bipap_arm0 = sum(d_bipap_pr$has_postE_ett_0m & d_bipap_pr$arm_detail=="HFNC"),
    postE_ett_gt0m_niv = sum(d_niv_sec$has_postE_ett_0m),
    late_227194 = sum(d_niv_sec$has_late_227194), close_227194 = sum(d_niv_sec$has_close_227194),
    p225792_postE = sum(d_niv_sec$has_p92_postE), E_concurrent_ett_fio2_conflict = ett_conflict_n,
    tie_count_1A_1B = sum(cd_1ab$status == "TIE")
  ),
  primary_bipap_vs_hfnc = list(
    n = nrow(d_bipap_pr), n_bipap = sum(d_bipap_pr$arm_detail=="BiPAP"), n_hfnc = sum(d_bipap_pr$arm_detail=="HFNC"),
    n_unique_patients = uniqueN(d_bipap_pr$subject_id),
    n_1A = sum(d_bipap_pr$E_src=="1A_Explicit_227194"), n_1B = sum(d_bipap_pr$E_src=="1B_ETT_to_NonETT_Transition"),
    n_paired_param_bipap = sum(d_bipap_pr$submode=="BiPAP_PairedParam"),
    s2_o2_ref_pct = round(100*mean(d_bipap_pr$has_ref), 1), det_nofb = sum(d_bipap_pr$det_nofb),
    selected_lam = ps_bipap$chosen_lam, raw23_rule_deviation = ps_bipap$rule_deviation,
    lam_grid = ps_bipap$grid
  ),
  secondary_total_niv_vs_hfnc = list(
    n = nrow(d_niv_sec), n_niv = sum(d_niv_sec$arm=="NIV"),
    n_bipap = sum(d_niv_sec$arm_detail=="BiPAP"), n_cpap = sum(d_niv_sec$arm_detail=="CPAP"),
    n_hfnc = sum(d_niv_sec$arm_detail=="HFNC"), n_unique_patients = uniqueN(d_niv_sec$subject_id),
    selected_lam = ps_niv$chosen_lam, raw23_rule_deviation = ps_niv$rule_deviation,
    lam_grid = ps_niv$grid
  ),
  unconfirmed_s4_funnel = s4_funnel,
  unconfirmed_cues_1A_1B = unconf_audit_dt,
  unconfirmed_segend_audit = segend_audit,
  high_wks_ecdf = ecdf_dt
)
write_json(diag_json, file.path(V21_RES, "mimic_ps_balance_diagnostics_v21.json"), auto_unbox = TRUE, pretty = TRUE)

# Hard outcome-isolation check
bad_pat <- "(dod|mort|expire|deathtime|reintub_72|fail_72|outcome)"
for (nm in c(names(d_delay_inc), names(d_bipap_pr), names(d_niv_sec), names(d_unconf_det))) {
  if (grepl(bad_pat, nm, ignore.case = TRUE)) stop(sprintf("OUTCOME ISOLATION VIOLATION: '%s'", nm))
}

saveRDS(list(
  version = "v2.1-Technical-Revision", outcome_isolated = TRUE,
  d_delay_clean = d_delay_inc, d_bipap_primary = d_bipap_pr,
  d_niv_secondary = d_niv_sec, d_bipap_strict = d_bipap_str,
  d_unconf_s4_all = d_unconf_pass, d_unconf_s4_det = d_unconf_det,
  ps_bipap = ps_bipap, ps_niv = ps_niv,
  waterfall = wf_dt, unconf_audit = unconf_audit_dt, s4_funnel = s4_funnel,
  segend_audit = segend_audit, signal_pathways = sig_dt, ecdf_dt = ecdf_dt
), file.path(V21_DATA, "mimic_stage1_v21.rds"))

cat(sprintf("\nMIMIC-IV v2.1 Stage 1 build COMPLETE in %.1fs!\n", proc.time()[3] - t0))

step_done("Step_03_mimic_legacy588", .t_step_start, "outputs/analysis_v2.1/data/mimic_stage1_v21.rds")
