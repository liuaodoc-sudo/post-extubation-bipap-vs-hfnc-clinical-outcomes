# ==============================================================================
# Step_01_eicu_sicdb_stage1：提取外部验证库 eICU-CRD v2.0 队列与 SICdb v1.0.8 一分钟波形基准
#
# 【新手复现说明】
#   - 连接数据库 : PostgreSQL eicu + sicdb（只读）
#   - 参考 SQL   : sql/05_eicu_stage1_stage2.sql + sql/06_sicdb_waveform_abg.sql
#   - 前置步骤   : Step_00
#   - 对应图表   : Table S10 / Table A10d（SICdb 1 分钟下采样基准与 eICU 一期基础数据）
#   - 预计耗时   : 约 3-6 分钟
#   - 成功标志   : eICU n=441 (26 家医院)；SICdb 延迟队列 n=401，1-min 波形 n=389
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
step_banner("Step_01_eicu_sicdb_stage1", "提取外部验证库 eICU-CRD v2.0 队列与 SICdb v1.0.8 一分钟波形基准", "eICU n=441 (26 家医院)；SICdb 延迟队列 n=401，1-min 波形 n=389")

# ==============================================================================
# 03_build_eicu_and_sicdb_stage1_blinded.R
# Formal v2.0 Stage 1 (100% OUTCOME-BLINDED) Supplementary Benchmarks:
#   Part A: eICU-CRD v2.0 multi-center benchmark (n=289 Total NIV vs HFNC AND
#           strict <=T Pure BiPAP vs HFNC), fixing v1.6.5 residual imbalances
#           by modeling adm_category, paired S/F, FiO2, SOFA, WBC & 4-level GCS
#           under unified unweighted-SD SMD and full wKS disclosure.
#   Part B: SICdb v1.0.8 1-minute waveform sampling fidelity (Schemes A/B/C,
#           explicitly documenting >=30 min tail-anchor rule) & 99.3% ABG audit.
#
# GUARDRAILS:
#   1. Read-only DB connections (SET default_transaction_read_only = on asserted).
#   2. 100% OUTCOME-BLINDED: ZERO hospital/ICU mortality or post-T reintubation
#      outcomes queried or saved!
#   3. ZERO raw hospitalid / patientunitstayid / uniquepid / CaseID exported
#      to reports or summary CSVs (hospitals anonymized as DualHosp_01..).
# ==============================================================================

source(file.path(LIB_DIR, "00_common_v2.R"))
setDTthreads(4L)
t0 <- proc.time()[3]

cat("========================================================================\n")
cat("v2.0 STAGE 1 (BLINDED) — PART A: eICU-CRD v2.0 MULTI-CENTER BENCHMARK\n")
cat("========================================================================\n\n")

con_e <- connect_pg_ro("eicu", enable_nestloop = TRUE)
on.exit(try(dbDisconnect(con_e), silent = TRUE), add = TRUE)

cat("[A1/3] Querying eICU-CRD v2.0 adult IMV>=12h stays & respiratory/airway events...\n")
sql_all_imv <- "
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
)
SELECT p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid,
       p.unittype, p.gender, p.apacheadmissiondx, p.unitadmittime24,
       p.hospitaladmitoffset, p.unitdischargeoffset,
       CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END AS age,
       CASE WHEN p.admissionweight > 25 AND p.admissionweight < 300 THEN p.admissionweight END AS wt,
       CASE WHEN p.admissionheight > 120 AND p.admissionheight < 230 THEN p.admissionheight END AS ht
FROM span12 s
JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
  AND p.unitdischargeoffset > s.min_off + 14 * 60;
"
imv_stays_all <- as.data.table(dbGetQuery(con_e, sql_all_imv))
setorder(imv_stays_all, patienthealthsystemstayid, -hospitaladmitoffset, patientunitstayid)
imv_uniq_hosp <- imv_stays_all[, .SD[1L], by = patienthealthsystemstayid]

ni_ids_dt <- as.data.table(dbGetQuery(con_e, "
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
"))
cand <- imv_uniq_hosp[patientunitstayid %in% ni_ids_dt$patientunitstayid]
sids <- paste(cand$patientunitstayid, collapse = ",")

cpl_dt <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, cplitemoffset AS off_min, cplgroup, TRIM(cplitemvalue) AS val
  FROM public.careplangeneral WHERE patientunitstayid IN (%s) AND cplgroup IN ('Airway', 'Care Limitation')
", sids)))
rc_dt <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, respchartoffset AS off_min, respchartvaluelabel AS lbl, TRIM(respchartvalue) AS val
  FROM public.respiratorycharting
  WHERE patientunitstayid IN (%s) AND respchartoffset >= -1440
    AND (respchartvaluelabel IN ('Vent Rate', 'Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)',
                                 'Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked',
                                 'Mechanical Ventilator Mode', 'O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device',
                                 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode', 'Bipap Delivery Mode',
                                 'IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'EPAP', 'B2: EPAP', 'NIV Setting EPAP',
                                 'PS above PEEP', 'Pressure Support', 'PEEP', 'PEEP/CPAP', 'FiO2', 'FIO2 (%%)', 'Set Fraction of Inspired Oxygen (FIO2)')
         OR respchartvalue ~* 'trach|bi-?pap|^cpap$|hfnc|high flow|optiflow|vapotherm|nppv|ventilator|endotrach|ett|nasal can|room air|mask|non-rebreather')
", sids)))
nc_dt <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, nursingchartoffset AS off_min, 'NC_O2_Device' AS lbl, TRIM(nursingchartvalue) AS val
  FROM public.nursecharting
  WHERE patientunitstayid IN (%s) AND nursingchartcelltypevalname = 'O2 Admin Device' AND nursingchartoffset >= -1440
", sids)))

ev_dt <- rbindlist(list(rc_dt, nc_dt, cpl_dt[cplgroup == "Airway", .(patientunitstayid, off_min, lbl = "CPL_Airway", val)]), use.names = TRUE)
setorder(ev_dt, patientunitstayid, off_min)

dev_lbls <- c("O2 Device", "Oxygen Delivery Method", "RETIRED O2 Device", "Adult Con O2 Delivery Device", "Non-invasive Ventilation Mode", "NC_O2_Device")
ev_dt[, `:=`(
  is_trach = grepl("trach|^tc$|^tm$", val, ignore.case = TRUE),
  num_v    = suppressWarnings(as.numeric(val))
)]
ev_dt[, is_hfnc := (!is_trach) & (lbl %in% dev_lbls) &
        grepl("high flow nasal|heated high flow|^hfnc$|^hhfnc$|optiflow|vapotherm|airvo|^nchh$|^nch$|^hi-?flow$|^hi flow$|^high flow$", val, ignore.case = TRUE) &
        !grepl("mask", val, ignore.case = TRUE)]
ev_dt[, is_bipap_cpap_combo := (!is_trach) & (lbl %in% dev_lbls) &
        (grepl("bipap/cpap|cpap/bipap", val, ignore.case = TRUE) | grepl("^(niv|nppv|non-?invasive)$", val, ignore.case = TRUE))]
ev_dt[, is_bipap_only := (!is_trach & !is_bipap_cpap_combo) &
        (((lbl %in% dev_lbls) & grepl("bi-?pap|^s/t$", val, ignore.case = TRUE)) | (lbl == "Bipap Delivery Mode" & nchar(val) > 0))]
ev_dt[, is_cpap_only  := (!is_trach & !is_bipap_cpap_combo) & (lbl %in% dev_lbls) & grepl("^cpap$", val, ignore.case = TRUE)]
ev_dt[, is_ipap       := (!is_trach) & lbl %in% c("IPAP", "B1: IPAP", "NIV Setting IPAP") & !is.na(num_v) & num_v > 0]
ev_dt[, is_epap       := (!is_trach) & lbl %in% c("EPAP", "B2: EPAP", "NIV Setting EPAP") & !is.na(num_v) & num_v > 0]
ev_dt[, is_ps         := (!is_trach) & lbl %in% c("PS above PEEP", "Pressure Support") & !is.na(num_v) & num_v > 0]
ev_dt[, is_any_ni     := is_hfnc | is_bipap_cpap_combo | is_bipap_only | is_cpap_only | is_ipap | is_epap]
ev_dt[, is_bedside_conv_o2 := (!is_trach & !is_any_ni) & (lbl %in% dev_lbls) &
        grepl("room air|^ra$|^r/a$|^none|nasal can|^nc$|oxymizer|oximizer|mask|venturi|^vm$|non-?rebreather|face tent|oxymask|misty", val, ignore.case = TRUE)]
ev_dt[, is_inv_raw := (!is_trach & !is_any_ni) & (
  (lbl == "CPL_Airway" & grepl("^Intubated/(oral|nasal) ETT", val, ignore.case = TRUE)) |
  lbl %in% c("Endotracheal Tube Placement", "Endotracheal Position at Lip", "Endotracheal Tube Placement Checked") |
  (lbl %in% c("Tidal Volume (set)", "Adult Con Setting Set Vt", "Set Vt (Servo,LTV)") & !is.na(num_v) & num_v >= 150 & num_v <= 1500) |
  (lbl == "Mechanical Ventilator Mode" & !grepl("niv|bipap|cpap|non-?invasive", val, ignore.case = TRUE)) |
  ((lbl %in% dev_lbls) & grepl("^(ventilator|mechanical ventilator|vent|vented|ett|endotrach|et tube)$", val, ignore.case = TRUE))
)]

ev_by <- split(ev_dt, ev_dt$patientunitstayid)
esc_list <- list()
for (i in seq_len(nrow(cand))) {
  sid <- cand$patientunitstayid[i]; sid_c <- as.character(sid)
  d <- ev_by[[sid_c]]; if (is.null(d)) next
  ni_ts  <- unique(d$off_min[d$is_any_ni])
  inv_ts <- sort(unique(d$off_min[d$is_inv_raw]))
  if (length(ni_ts) > 0L && length(inv_ts) > 0L) inv_ts <- inv_ts[vapply(inv_ts, function(t) !any(abs(ni_ts - t) <= 15.0), logical(1L))]
  if (length(inv_ts) < 2L) next

  non_ts <- sort(unique(d$off_min[d$is_bedside_conv_o2 | d$is_any_ni]))
  ep_start <- inv_ts[1L]; ep_end <- inv_ts[1L]; found_ep <- FALSE
  for (k in 2L:length(inv_ts)) {
    tc <- inv_ts[k]
    if ((tc - ep_end <= 360.0) && !any(non_ts > ep_end & non_ts < tc)) ep_end <- tc
    else { if ((ep_end - ep_start) >= 720.0) { found_ep <- TRUE; break }; ep_start <- tc; ep_end <- tc }
  }
  if (!found_ep && (ep_end - ep_start) >= 720.0) found_ep <- TRUE
  if (!found_ep) next

  post_conv <- sort(unique(d$off_min[d$is_bedside_conv_o2 & d$off_min > ep_end & d$off_min <= ep_end + 360.0]))
  if (length(post_conv) == 0L) next
  E <- if ((post_conv[1L] - ep_end) <= 60.0) post_conv[1L] else ep_end

  udisch <- cand$unitdischargeoffset[i]
  tr_ts  <- d$off_min[d$is_trach]
  re_inv <- inv_ts[inv_ts > ep_end & inv_ts > E]
  if (udisch <= E + 120.0 || any(tr_ts <= E + 120.0) || any(re_inv <= E + 120.0)) next
  if (any(d$is_any_ni & d$off_min > ep_end & d$off_min <= E + 120.0)) next

  H_exit <- min(udisch, if (length(re_inv) > 0L) min(re_inv) else Inf, if (any(tr_ts > E + 120.0)) min(tr_ts[tr_ts > E + 120.0]) else Inf)
  H <- min(E + 4320.0, H_exit)
  if (H <= E + 120.0) next
  d2 <- d[off_min > E + 120.0 & off_min < H]
  if (!any(d2$is_hfnc | d2$is_bipap_only | d2$is_cpap_only | d2$is_bipap_cpap_combo | d2$is_ipap)) next

  t_p2 <- Inf
  if (any(d2$is_ipap) && any(d2$is_epap)) {
    for (ct in sort(unique(d2$off_min[d2$is_ipap | d2$is_epap]))) {
      ip_r <- d2[is_ipap & off_min >= ct - 15.0 & off_min <= ct]
      ep_r <- d2[is_epap & off_min >= ct - 15.0 & off_min <= ct]
      if (nrow(ip_r) > 0L && nrow(ep_r) > 0L && max(ip_r$num_v) > min(ep_r$num_v)) { t_p2 <- ct; break }
    }
  }
  t_hf     <- if (any(d2$is_hfnc)) min(d2$off_min[d2$is_hfnc]) else Inf
  t_lbl_bp <- if (any(d2$is_bipap_only)) min(d2$off_min[d2$is_bipap_only]) else Inf
  t_bp     <- min(t_lbl_bp, t_p2)
  t_cp     <- if (any(d2$is_cpap_only)) min(d2$off_min[d2$is_cpap_only]) else Inf
  t_cmb    <- if (any(d2$is_bipap_cpap_combo)) min(d2$off_min[d2$is_bipap_cpap_combo]) else Inf
  t_niv    <- min(t_bp, t_cp, t_cmb)
  if (!is.finite(t_hf) && !is.finite(t_niv)) next
  if (is.finite(t_hf) && is.finite(t_niv) && t_hf == t_niv) next

  T_min <- min(t_hf, t_niv)
  arm   <- if (t_niv < t_hf) "NIV" else "HFNC"
  C_min <- if (arm == "NIV") {
    pp <- d2$off_min[(d2$is_ipap | d2$is_epap) & d2$off_min >= T_min - 15.0 & d2$off_min <= T_min]
    if (length(pp) > 0L) min(pp) else T_min
  } else T_min
  if (C_min <= E + 120.0) next

  # STRICT <= T_min bilevel classification (ZERO > T future information!)
  if (arm == "HFNC") {
    sub_mode <- "HFNC"; bp_at_T <- FALSE
  } else {
    w0 <- d2[off_min >= C_min - 15.0 & off_min <= T_min]
    bp_at_T <- any(w0$is_bipap_only) || (any(w0$is_ipap) && any(w0$is_epap) && max(w0$num_v[w0$is_ipap]) > min(w0$num_v[w0$is_epap])) || any(w0$is_ps)
    cp_at_T <- any(w0$is_cpap_only) && !bp_at_T
    sub_mode <- if (bp_at_T) "BiPAP" else if (cp_at_T) "CPAP" else "BiPAP_CPAP_Combined"
  }

  esc_list[[length(esc_list) + 1L]] <- data.table(
    patientunitstayid = sid, patienthealthsystemstayid = cand$patienthealthsystemstayid[i],
    uniquepid = cand$uniquepid[i], hospitalid = cand$hospitalid[i],
    unittype = cand$unittype[i], gender = cand$gender[i], age = cand$age[i],
    wt = cand$wt[i], ht = cand$ht[i], apacheadmissiondx = cand$apacheadmissiondx[i],
    unitadmittime24 = cand$unitadmittime24[i], hospitaladmitoffset = cand$hospitaladmitoffset[i],
    unitdischargeoffset = cand$unitdischargeoffset[i], dur_h = (ep_end - ep_start) / 60.0,
    E = E, C_min = C_min, T_min = T_min, arm = arm, niv_subtype_leT = sub_mode, bp_at_T = bp_at_T
  )
}
esc_dt <- rbindlist(esc_list)
e_ids  <- paste(esc_dt$patientunitstayid, collapse = ",")
cat(sprintf("  eICU delayed candidates=%d (%.1fs)\n", nrow(esc_dt), proc.time()[3] - t0))

cat("[A2/3] Extracting < C_min eICU vitals, GCS, O2/SF, labs, comorbidities & exclusions...\n")
dni_sub  <- cpl_dt[cplgroup == "Care Limitation" & patientunitstayid %in% esc_dt$patientunitstayid]
vit_e    <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, nursingchartoffset AS off_min,
         nursingchartcelltypevallabel AS vlabel, nursingchartcelltypevalname AS lbl, TRIM(nursingchartvalue) AS val
  FROM public.nursecharting
  WHERE patientunitstayid IN (%s)
    AND (nursingchartcelltypevalname IN ('Respiratory Rate', 'O2 Saturation', 'O2 L/%%',
                                         'Heart Rate', 'Non-Invasive BP Mean', 'Invasive BP Mean',
                                         'Temperature (C)', 'Temperature (F)', 'GCS Total')
         OR nursingchartcelltypevallabel IN ('Glasgow coma score', 'Score (Glasgow Coma Scale)'))
", e_ids)))
pe_gcs_e <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, physicalexamoffset AS off_min, physicalexampath AS path, TRIM(physicalexamvalue) AS val
  FROM public.physicalexam WHERE patientunitstayid IN (%s) AND physicalexampath ~* 'Neurologic/GCS'
", e_ids)))
dx_pre_e <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, diagnosisoffset AS off_min, diagnosisstring, icd9code FROM public.diagnosis WHERE patientunitstayid IN (%s)
", e_ids)))
vp_e     <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, observationoffset AS off_min, respiration AS rr, sao2 AS spo2, heartrate AS hr,
         systemicmean AS ibp_map, temperature AS temp_c
  FROM public.vitalperiodic WHERE patientunitstayid IN (%s)
", e_ids)))
vap_e    <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, observationoffset AS off_min, noninvasivemean AS nibp_map
  FROM public.vitalaperiodic WHERE patientunitstayid IN (%s) AND noninvasivemean IS NOT NULL
", e_ids)))
vaso_e   <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, infusionoffset AS off_min, drugname
  FROM public.infusiondrug
  WHERE patientunitstayid IN (%s)
    AND drugname ~* 'norepinephrine|levophed|epinephrine|vasopressin|phenylephrine|neosynephrine|dopamine'
    AND (drugrate ~ '^[0-9]+(\\.[0-9]+)?$' AND drugrate::numeric > 0)
", e_ids)))
trt_e    <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, treatmentoffset AS off_min, treatmentstring
  FROM public.treatment
  WHERE patientunitstayid IN (%s)
    AND treatmentstring ~* 'cardiopulmonary resuscitation|CPR|esophag|gastrect|laryngect|pharyng|craniotom|transsphenoid'
", e_ids)))
apv_e    <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, electivesurgery FROM public.apachepredvar WHERE patientunitstayid IN (%s)
", e_ids)))
phx_e    <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, pasthistoryoffset AS off_min, pasthistorypath FROM public.pasthistory WHERE patientunitstayid IN (%s)
", e_ids)))
adx_e    <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, admitdxenteredoffset AS off_min, admitdxpath FROM public.admissiondx WHERE patientunitstayid IN (%s)
", e_ids)))
lab_e    <- as.data.table(dbGetQuery(con_e, sprintf("
  SELECT patientunitstayid, labresultoffset AS off_min, labresultrevisedoffset AS rev_off_min, labname, labresult AS val
  FROM public.lab
  WHERE patientunitstayid IN (%s) AND labresult IS NOT NULL
    AND labname IN ('pH', 'paCO2', 'paO2', 'FiO2', 'HCO3', 'bicarbonate', 'Total CO2',
                    'creatinine', 'Hgb', 'WBC x 1000', 'lactate', 'platelets x 1000', 'total bilirubin')
", e_ids)))
dbDisconnect(con_e)

dni_by <- split(dni_sub, dni_sub$patientunitstayid); vit_by <- split(vit_e, vit_e$patientunitstayid)
pegcs_by <- split(pe_gcs_e, pe_gcs_e$patientunitstayid); vp_by <- split(vp_e, vp_e$patientunitstayid)
vap_by <- split(vap_e, vap_e$patientunitstayid); vaso_by <- split(vaso_e, vaso_e$patientunitstayid)
trt_by <- split(trt_e, trt_e$patientunitstayid); phx_by <- split(phx_e, phx_e$patientunitstayid)
adx_by <- split(adx_e, adx_e$patientunitstayid); dx_by <- split(dx_pre_e, dx_pre_e$patientunitstayid)
lab_by <- split(lab_e, lab_e$patientunitstayid); setkey(apv_e, patientunitstayid)

extract_eicu_gcs <- function(vt_dt, pe_dt, lo, hi) {
  pts <- list()
  if (!is.null(vt_dt)) {
    g_nc <- vt_dt[(vlabel %in% c("Glasgow coma score", "Score (Glasgow Coma Scale)") | lbl == "GCS Total") & off_min > lo & off_min < hi]
    if (nrow(g_nc) > 0L) {
      tot_rows <- g_nc[lbl %in% c("GCS Total", "Value")]
      if (nrow(tot_rows) > 0L) {
        tot_rows[, nv := suppressWarnings(as.numeric(val))]
        v_tot <- tot_rows[!is.na(nv) & nv >= 3 & nv <= 15, .(off_min, gcs = nv)]
        if (nrow(v_tot) > 0L) pts[[length(pts) + 1L]] <- v_tot
      }
      comp_rows <- g_nc[lbl %in% c("Eyes", "Motor", "Verbal")]
      if (nrow(comp_rows) > 0L) {
        comp_rows[, nv := suppressWarnings(as.numeric(val))]
        c_sum <- comp_rows[!is.na(nv), .(n_c = uniqueN(lbl),
                                         e = if (any(lbl=="Eyes")) median(nv[lbl=="Eyes"]) else NA_real_,
                                         m = if (any(lbl=="Motor")) median(nv[lbl=="Motor"]) else NA_real_,
                                         v = if (any(lbl=="Verbal")) median(nv[lbl=="Verbal"]) else NA_real_),
                           by = off_min][n_c == 3L]
        if (nrow(c_sum) > 0L) {
          c_sum[, gcs := e + m + v]
          c_sum <- c_sum[gcs >= 3 & gcs <= 15, .(off_min, gcs)]
          if (nrow(c_sum) > 0L) pts[[length(pts) + 1L]] <- c_sum
        }
      }
    }
  }
  if (!is.null(pe_dt)) {
    g_pe <- pe_dt[off_min > lo & off_min < hi]
    if (nrow(g_pe) > 0L) {
      d_pe <- g_pe[grepl("/GCS/[0-9]+$", path)]
      if (nrow(d_pe) > 0L) {
        d_pe[, nv := suppressWarnings(as.numeric(val))]
        d_pe <- d_pe[!is.na(nv) & nv >= 3 & nv <= 15, .(off_min, gcs = nv)]
        if (nrow(d_pe) > 0L) pts[[length(pts) + 1L]] <- d_pe
      }
      c_pe <- g_pe[grepl("/GCS/(Eyes|Motor|Verbal) Score/", path)]
      if (nrow(c_pe) > 0L) {
        c_pe[, comp := fifelse(grepl("Eyes", path), "E", fifelse(grepl("Motor", path), "M", "V"))]
        c_pe[, nv := suppressWarnings(as.numeric(val))]
        cs_pe <- c_pe[!is.na(nv), .(n_c = uniqueN(comp), gcs = sum(nv[!duplicated(comp)])), by = off_min][n_c == 3L & gcs >= 3 & gcs <= 15, .(off_min, gcs)]
        if (nrow(cs_pe) > 0L) pts[[length(pts) + 1L]] <- cs_pe
      }
    }
  }
  if (length(pts) == 0L) return(NA_real_)
  all_g <- rbindlist(pts)[order(off_min)]
  median(all_g[off_min == tail(all_g$off_min, 1L)]$gcs)
}

build_eicu_oxy <- function(dsub, vt_dt, vp_dt, E, s2_hi, s3_lo, C_min) {
  conv_tier <- function(v) {
    ifelse(grepl("room air|^ra$|^r/a$|^none", v, ignore.case = TRUE), 0L,
    ifelse(grepl("nasal can|^nc$|oxymizer|oximizer", v, ignore.case = TRUE) & !grepl("high flow", v, ignore.case = TRUE), 1L,
    ifelse(grepl("non-?rebreather|high flow mask", v, ignore.case = TRUE), 3L,
    ifelse(grepl("venturi|^vm$|simple mask|face mask|aerosol mask|oxymask|misty", v, ignore.case = TRUE), 2L, NA_integer_))))
  }
  ev_c <- dsub[off_min > E & off_min < C_min]
  ev_c[, tier := conv_tier(val)]
  tier_ts <- ev_c[!is.na(tier), .(off_min, tier)][order(off_min)]
  s2_tier <- if (nrow(tier_ts[off_min <= s2_hi])) tail(tier_ts[off_min <= s2_hi]$tier, 1L) else NA_integer_
  s3_tier <- if (nrow(tier_ts[off_min > s3_lo]))  max(tier_ts[off_min > s3_lo]$tier)       else NA_integer_

  fi_list <- list()
  if (nrow(tier_ts[tier == 0L])) fi_list[[length(fi_list) + 1L]] <- tier_ts[tier == 0L, .(off_min, fio2 = 0.21, o2_lpm = 0.0)]
  rc_fi <- ev_c[lbl %in% c("FiO2", "FIO2 (%)", "Set Fraction of Inspired Oxygen (FIO2)") & !is.na(num_v) & num_v >= 21 & num_v <= 100,
                .(off_min, fio2 = num_v / 100.0, o2_lpm = NA_real_)]
  if (nrow(rc_fi)) fi_list[[length(fi_list) + 1L]] <- rc_fi
  s2_o2 <- NA_real_; s3_o2 <- NA_real_
  if (!is.null(vt_dt)) {
    o2_rows <- vt_dt[lbl == "O2 L/%" & off_min > E & off_min < C_min][order(off_min)]
    if (nrow(o2_rows)) {
      o2_rows[, nv := suppressWarnings(as.numeric(val))]
      o2_rows <- o2_rows[!is.na(nv)]
      if (nrow(o2_rows)) {
        o2_rows[, cur_tier := vapply(off_min, function(tm) { tt <- tier_ts[off_min <= tm + 15.0]$tier; if (length(tt)) tail(tt, 1L) else NA_integer_ }, integer(1L))]
        o2_rows[, fio2 := fifelse(nv >= 21 & nv <= 100, nv / 100.0,
                          fifelse(nv > 0 & nv <= 15 & (is.na(cur_tier) | cur_tier <= 1L), 0.21 + 0.03 * pmin(nv, 6.0), NA_real_))]
        o2_rows[, o2_lpm := fifelse(nv > 0 & nv <= 15, nv, NA_real_)]
        fi_list[[length(fi_list) + 1L]] <- o2_rows[!is.na(fio2) | !is.na(o2_lpm), .(off_min, fio2, o2_lpm)]
        if (any(o2_rows$off_min <= s2_hi & !is.na(o2_rows$o2_lpm))) s2_o2 <- tail(o2_rows[off_min <= s2_hi & !is.na(o2_lpm)]$o2_lpm, 1L)
        if (any(o2_rows$off_min >  s3_lo & !is.na(o2_rows$o2_lpm))) s3_o2 <- max(o2_rows[off_min > s3_lo & !is.na(o2_lpm)]$o2_lpm)
      }
    }
  }
  fi_ts <- if (length(fi_list)) rbindlist(fi_list)[!is.na(fio2)][order(off_min)] else data.table(off_min = numeric(0), fio2 = numeric(0))
  fi2 <- if (nrow(fi_ts[off_min <= s2_hi])) tail(fi_ts[off_min <= s2_hi]$fio2, 1L) else NA_real_
  fi3 <- if (nrow(fi_ts[off_min > s3_lo]))  max(fi_ts[off_min > s3_lo]$fio2)       else NA_real_

  sp_ts <- data.table(off_min = numeric(0), sp = numeric(0))
  if (!is.null(vt_dt)) {
    sp_nc <- vt_dt[lbl == "O2 Saturation" & off_min > E & off_min < C_min]
    if (nrow(sp_nc)) { sp_nc[, sp := suppressWarnings(as.numeric(val))]; sp_ts <- sp_nc[!is.na(sp) & sp >= 40 & sp <= 100, .(off_min, sp)][order(off_min)] }
  }
  if (!nrow(sp_ts) && !is.null(vp_dt)) sp_ts <- vp_dt[off_min > E & off_min < C_min & !is.na(spo2) & spo2 >= 40 & spo2 <= 100, .(off_min, sp = as.numeric(spo2))][order(off_min)]

  pair_sf <- function(w_lo, w_hi, take_last = FALSE) {
    sub_sp <- sp_ts[off_min > w_lo & off_min <= w_hi & sp <= 97.0]
    if (!nrow(sub_sp) || !nrow(fi_ts)) return(NA_real_)
    sfs <- vapply(seq_len(nrow(sub_sp)), function(k) {
      tm <- sub_sp$off_min[k]
      cand_fi <- fi_ts[off_min >= max(E, tm - 240.0) & off_min <= min(C_min - 1e-6, tm + 15.0)]
      if (!nrow(cand_fi)) return(NA_real_)
      d <- ifelse(cand_fi$off_min <= tm, tm - cand_fi$off_min, cand_fi$off_min - tm)
      sub_sp$sp[k] / cand_fi$fio2[which.min(d)]
    }, numeric(1L))
    sfs <- sfs[!is.na(sfs)]
    if (!length(sfs)) return(NA_real_)
    if (take_last) tail(sfs, 1L) else min(sfs)
  }
  list(s2_tier = s2_tier, s3_tier = s3_tier, s2_o2 = s2_o2, s3_o2 = s3_o2, fi2 = fi2, fi3 = fi3,
       sf_init = pair_sf(E, s2_hi, TRUE), sf_pre = pair_sf(s3_lo, C_min - 1e-6, FALSE))
}

clean_rows <- list()
for (i in seq_len(nrow(esc_dt))) {
  r0 <- esc_dt[i]; sid <- r0$patientunitstayid; sid_c <- as.character(sid)
  E <- r0$E; C_min <- r0$C_min; T_min <- r0$T_min
  dn <- dni_by[[sid_c]]
  if (!is.null(dn)) { dnp <- dn[off_min < C_min][order(off_min)]; if (nrow(dnp) && tail(dnp$val, 1L) %in% c("No intubation", "Comfort measures only", "No augmentation of care")) next }
  tr <- trt_by[[sid_c]]
  if (!is.null(tr)) {
    if (any(grepl("cardiopulmonary resuscitation|CPR", tr$treatmentstring, ignore.case = TRUE) & tr$off_min >= E & tr$off_min < C_min)) next
    if (any(grepl("esophag|gastrect|laryngect|pharyng|transsphenoid", tr$treatmentstring, ignore.case = TRUE) & tr$off_min < C_min)) next
  }
  if (!is.na(r0$apacheadmissiondx) && grepl("esophag|gastrect|laryng|pharyng|head and neck cancer surgery", r0$apacheadmissiondx, ignore.case = TRUE)) next

  vt <- vit_by[[sid_c]]; vp <- vp_by[[sid_c]]; peg <- pegcs_by[[sid_c]]
  gcs_last <- extract_eicu_gcs(vt, peg, max(E, C_min - 360.0), C_min)
  if (is.na(gcs_last) && C_min - E > 360.0) gcs_last <- extract_eicu_gcs(vt, peg, E, C_min)
  if (!is.na(gcs_last) && gcs_last < 8.0) next
  gcs_cat <- if (is.na(gcs_last)) "4_Unrecorded" else if (gcs_last >= 15) "1_GCS_15" else if (gcs_last >= 13) "2_GCS_13_14" else "3_GCS_8_12"

  vs <- vaso_by[[sid_c]]; vaso_preC <- as.integer(!is.null(vs) && any(vs$off_min > C_min - 120.0 & vs$off_min < C_min))
  map_vec <- numeric(0)
  if (!is.null(vt)) {
    ib <- suppressWarnings(as.numeric(vt[lbl == "Invasive BP Mean" & off_min > max(E, C_min - 360.0) & off_min < C_min][order(off_min)]$val))
    nb <- suppressWarnings(as.numeric(vt[lbl == "Non-Invasive BP Mean" & off_min > max(E, C_min - 360.0) & off_min < C_min][order(off_min)]$val))
    ib <- ib[!is.na(ib) & ib >= 20 & ib <= 220]; nb <- nb[!is.na(nb) & nb >= 20 & nb <= 220]
    map_vec <- if (length(ib)) ib else nb
  }
  if (!length(map_vec)) {
    ib <- if (!is.null(vp)) vp[off_min > max(E, C_min - 360.0) & off_min < C_min & !is.na(ibp_map) & ibp_map >= 20 & ibp_map <= 220][order(off_min)]$ibp_map else numeric(0)
    vap <- vap_by[[sid_c]]
    nb <- if (!is.null(vap)) vap[off_min > max(E, C_min - 360.0) & off_min < C_min & nibp_map >= 20 & nibp_map <= 220][order(off_min)]$nibp_map else numeric(0)
    map_vec <- if (length(ib)) ib else nb
  }
  map_last <- if (length(map_vec)) tail(map_vec, 1L) else NA_real_; map_min <- if (length(map_vec)) min(map_vec) else NA_real_
  if (vaso_preC == 1L && !is.na(map_last) && map_last < 50.0) next

  get_v <- function(nc_lbl, vp_col, lo, hi, vmin, vmax) {
    v <- numeric(0)
    if (!is.null(vt)) { vv <- suppressWarnings(as.numeric(vt[lbl == nc_lbl & off_min > lo & off_min <= hi][order(off_min)]$val)); v <- vv[!is.na(vv) & vv >= vmin & vv <= vmax] }
    if (!length(v) && !is.null(vp)) { vv <- vp[off_min > lo & off_min <= hi][order(off_min)][[vp_col]]; v <- vv[!is.na(vv) & vv >= vmin & vv <= vmax] }
    v
  }
  s2_hi <- min(C_min - 1, E + 120.0); s3_lo <- max(E + 120.0, C_min - 360.0); n2_lo <- max(E + 120.0, C_min - 120.0)
  rr2 <- get_v("Respiratory Rate", "rr", E, s2_hi, 2, 80); rr3 <- get_v("Respiratory Rate", "rr", s3_lo, C_min - 1, 2, 80); rr_n2 <- get_v("Respiratory Rate", "rr", n2_lo, C_min - 1, 2, 80)
  sp2 <- get_v("O2 Saturation", "spo2", E, s2_hi, 40, 100); sp3 <- get_v("O2 Saturation", "spo2", s3_lo, C_min - 1, 40, 100); sp_n2 <- get_v("O2 Saturation", "spo2", n2_lo, C_min - 1, 40, 100)
  hr3 <- get_v("Heart Rate", "hr", max(E, C_min - 360.0), C_min - 1, 20, 240)
  temp_vec <- numeric(0)
  if (!is.null(vt)) {
    tc1 <- suppressWarnings(as.numeric(vt[lbl == "Temperature (C)" & off_min > max(E, C_min - 360.0) & off_min < C_min]$val))
    tf1 <- (suppressWarnings(as.numeric(vt[lbl == "Temperature (F)" & off_min > max(E, C_min - 360.0) & off_min < C_min]$val)) - 32) * 5 / 9
    temp_vec <- c(tc1, tf1); temp_vec <- temp_vec[!is.na(temp_vec) & temp_vec >= 30 & temp_vec <= 43]
  }
  if (!length(temp_vec) && !is.null(vp)) { tc2 <- vp[off_min > max(E, C_min - 360.0) & off_min < C_min]$temp_c; temp_vec <- tc2[!is.na(tc2) & tc2 >= 30 & tc2 <= 43] }

  rr_init_last <- if (length(rr2)) tail(rr2, 1L) else NA_real_; rr_pre_max <- if (length(rr3)) max(rr3) else NA_real_
  spo2_init_last <- if (length(sp2)) tail(sp2, 1L) else NA_real_; spo2_pre_min <- if (length(sp3)) min(sp3) else NA_real_
  hr_pre_max <- if (length(hr3)) max(hr3) else NA_real_; temp_pre_max <- if (length(temp_vec)) max(temp_vec) else NA_real_

  sig1 <- (!is.na(rr_init_last) && !is.na(rr_pre_max) && ((rr_init_last < 22 && rr_pre_max >= 22) || (rr_init_last >= 22 && (rr_pre_max - rr_init_last) >= 4))) || (is.na(rr_init_last) && !is.na(rr_pre_max) && rr_pre_max > 25)
  sig2 <- (!is.na(spo2_init_last) && !is.na(spo2_pre_min) && ((spo2_init_last > 93 && spo2_pre_min <= 93) || (spo2_init_last <= 93 && (spo2_pre_min - spo2_init_last) <= -3))) || (is.na(spo2_init_last) && !is.na(spo2_pre_min) && spo2_pre_min <= 90)
  ox <- build_eicu_oxy(ev_by[[sid_c]], vt, vp, E, s2_hi, s3_lo, C_min)
  sig3 <- ((!is.na(ox$s2_tier) && ox$s2_tier <= 1L && (is.na(ox$s3_tier) || ox$s3_tier <= 1L) && !is.na(ox$s3_o2) &&
            ((!is.na(ox$s2_o2) && (ox$s3_o2 - ox$s2_o2) >= 2.0) || (ox$s2_tier == 0L && ox$s3_o2 >= 2.0))) ||
           (!is.na(ox$s2_tier) && !is.na(ox$s3_tier) && ox$s3_tier > ox$s2_tier) ||
           (!is.na(ox$fi2) && !is.na(ox$fi3) && (ox$fi3 - ox$fi2) >= 0.06) ||
           (!is.na(ox$sf_init) && !is.na(ox$sf_pre) && ox$sf_pre <= 260 && (ox$sf_pre - ox$sf_init) <= -25))

  lb <- lab_by[[sid_c]]
  ph_art <- NA_real_; pco2_art <- NA_real_; pf_art <- NA_real_; ph_vbg <- NA_real_; pco2_vbg <- NA_real_
  hco3_pre <- NA_real_; cr_pre <- NA_real_; hb_pre <- NA_real_; wbc_pre <- NA_real_; lac_pre <- NA_real_; plt_min <- NA_real_; bili_max <- NA_real_; sig4 <- FALSE
  if (!is.null(lb)) {
    lb12 <- lb[off_min > max(E, C_min - 720.0) & off_min < C_min]
    if (nrow(lb12)) {
      wbg <- lb12[labname %in% c("pH", "paCO2", "paO2", "FiO2"),
                  .(ph = if (any(labname=="pH")) mean(val[labname=="pH"]) else NA_real_,
                    pco2 = if (any(labname=="paCO2")) mean(val[labname=="paCO2"]) else NA_real_,
                    po2 = if (any(labname=="paO2")) mean(val[labname=="paO2"]) else NA_real_,
                    fio = if (any(labname=="FiO2")) mean(val[labname=="FiO2"]) else NA_real_), by = off_min][
        !is.na(ph) & !is.na(pco2) & ph >= 6.8 & ph <= 7.8 & pco2 >= 10 & pco2 <= 150][order(off_min)]
      if (nrow(wbg)) {
        art_r <- wbg[!is.na(po2)]; ven_r <- wbg[is.na(po2)]
        if (nrow(art_r)) { la <- tail(art_r, 1L); ph_art <- la$ph; pco2_art <- la$pco2; fi_u <- if (!is.na(la$fio) && la$fio >= 21 && la$fio <= 100) la$fio/100 else if (!is.na(ox$fi3)) ox$fi3 else 0.21; pf_art <- la$po2 / fi_u }
        else if (nrow(ven_r)) { lv <- tail(ven_r, 1L); ph_vbg <- lv$ph; pco2_vbg <- lv$pco2 }
        last_ph <- tail(wbg$ph, 1L)
        if ((!is.na(ph_art) && ph_art < 7.35 && pco2_art >= 45 && last_ph < 7.35) || (is.na(ph_art) && !is.na(ph_vbg) && ph_vbg < 7.32 && pco2_vbg >= 50 && last_ph < 7.35)) sig4 <- TRUE
      }
    }
    lb24 <- lb[off_min > C_min - 1440.0 & off_min < C_min][order(off_min)]
    if (nrow(lb24)) {
      v <- lb24[labname %in% c("HCO3","bicarbonate","Total CO2") & val >= 5 & val <= 60]$val; if (length(v)) hco3_pre <- tail(v, 1L)
      v <- lb24[labname == "creatinine" & val >= 0.1 & val <= 25]$val; if (length(v)) cr_pre <- tail(v, 1L)
      v <- lb24[labname == "Hgb" & val >= 3 & val <= 25]$val; if (length(v)) hb_pre <- tail(v, 1L)
      v <- lb24[labname == "WBC x 1000" & val >= 0.1 & val <= 200]$val; if (length(v)) wbc_pre <- tail(v, 1L)
      v <- lb24[labname == "lactate" & val >= 0.1 & val <= 30]$val; if (length(v)) lac_pre <- tail(v, 1L)
      v <- lb24[labname == "platelets x 1000" & val >= 1 & val <= 2000]$val; if (length(v)) plt_min <- min(v)
      v <- lb24[labname == "total bilirubin" & val >= 0 & val <= 80]$val; if (length(v)) bili_max <- max(v)
    }
  }
  ph <- phx_by[[sid_c]]; ax <- adx_by[[sid_c]]; dxs <- dx_by[[sid_c]]
  dx_str <- if (!is.null(dxs)) paste(c(dxs[off_min <= E]$diagnosisstring, dxs[off_min <= E]$icd9code), collapse = " | ") else ""
  ax_str <- paste(c(if (!is.null(ax)) ax[off_min <= E]$admitdxpath else "", as.character(r0$apacheadmissiondx)), collapse = " | ")
  ph_txt <- paste(c(if (!is.null(ph)) ph[off_min <= E]$pasthistorypath else "", ax_str, dx_str), collapse = " | ")
  el_row <- apv_e[J(sid)]
  el_val <- if (nrow(el_row) && !is.na(el_row$electivesurgery[1L])) el_row$electivesurgery[1L] else NA_integer_
  ax_clean <- gsub("non-operative", "medical_nonop", ax_str, ignore.case = TRUE)
  is_op_dx <- (!is.na(el_val) && el_val == 1L) || grepl("\\boperative\\b|post-op|surgery for|CABG|valve", ax_clean, ignore.case = TRUE)
  adm_cat  <- if (!is.na(el_val) && el_val == 1L) "2_Surgical_Elective" else if (is_op_dx) "3_Surgical_Urgent" else "1_Medical"
  adm_parts <- as.numeric(strsplit(r0$unitadmittime24, ":")[[1]])
  clock_hr  <- floor((((if (length(adm_parts) >= 2) adm_parts[1]*60 + adm_parts[2] else 0) + C_min) %% 1440) / 60)
  bmi <- if (!is.na(r0$wt) && !is.na(r0$ht)) r0$wt / ((r0$ht/100)^2) else NA_real_; if (!is.na(bmi) && (bmi < 12 || bmi > 90)) bmi <- NA_real_

  s_resp <- if (!is.na(pf_art)) { if (pf_art < 200) 2L else if (pf_art < 300) 1L else 0L } else if (!is.na(ox$sf_pre)) { if (ox$sf_pre < 235) 2L else if (ox$sf_pre < 315) 1L else 0L } else 0L
  s_coag <- if (is.na(plt_min)) 0L else if (plt_min < 20) 4L else if (plt_min < 50) 3L else if (plt_min < 100) 2L else if (plt_min < 150) 1L else 0L
  s_liv  <- if (is.na(bili_max)) 0L else if (bili_max >= 12) 4L else if (bili_max >= 6) 3L else if (bili_max >= 2) 2L else if (bili_max >= 1.2) 1L else 0L
  s_cv   <- if (vaso_preC == 1L) 3L else if (!is.na(map_min) && map_min < 70) 1L else 0L
  s_cns  <- if (is.na(gcs_last) || gcs_last >= 15) 0L else if (gcs_last >= 13) 1L else if (gcs_last >= 10) 2L else 3L
  s_ren  <- if (is.na(cr_pre)) 0L else if (cr_pre >= 5) 4L else if (cr_pre >= 3.5) 3L else if (cr_pre >= 2) 2L else if (cr_pre >= 1.2) 1L else 0L
  is_hc  <- (!is.na(pco2_art) && pco2_art >= 45) || (is.na(pco2_art) && !is.na(pco2_vbg) && pco2_vbg >= 50)
  co2_3cat <- if (is_hc) "1_Hypercap" else if (!is.na(pco2_art) || !is.na(pco2_vbg)) "2_NonHypercap" else "3_Unmeasured"

  clean_rows[[length(clean_rows) + 1L]] <- data.table(
    patientunitstayid = sid, patienthealthsystemstayid = r0$patienthealthsystemstayid,
    uniquepid = r0$uniquepid, hospitalid = r0$hospitalid, E = E, C_min = C_min, T_min = T_min,
    arm = r0$arm, niv_subtype_leT = r0$niv_subtype_leT, bp_at_T = r0$bp_at_T,
    any_4sig = (sig1 || sig2 || sig3 || sig4), sig1 = sig1, sig2 = sig2, sig3 = sig3, sig4 = sig4,
    age = r0$age, male = as.integer(r0$gender == "Male"), bmi = bmi, adm_cat = adm_cat,
    unit_cat = fifelse(grepl("SICU|CSICU", r0$unittype), "Surg", fifelse(grepl("CCU|CTICU", r0$unittype), "Card", "MedNeuro")),
    dur_h = r0$dur_h, hrs_E_to_C = (C_min - E) / 60.0, is_night_C = as.integer(clock_hr >= 21 || clock_hr <= 5),
    prior_copd = as.integer(grepl("COPD|emphysema|chronic bronchitis|491|492|496|J43|J44", ph_txt, ignore.case = TRUE)),
    prior_chf  = as.integer(grepl("CHF|congestive heart failure|heart failure|428|I50", ph_txt, ignore.case = TRUE)),
    prior_osa  = as.integer(grepl("sleep apnea|hypoventilation|OSA|327\\.23|780\\.53|780\\.57|278\\.03|G47\\.3|E66\\.2", ph_txt, ignore.case = TRUE)),
    rr_init_last = rr_init_last, rr_pre_max = rr_pre_max, spo2_init_last = spo2_init_last, spo2_pre_min = spo2_pre_min,
    s3_mask = as.integer(!is.na(ox$s3_tier) && ox$s3_tier >= 2L), fi3_max = ox$fi3, sf_pre_min = ox$sf_pre,
    near2h_abn = as.integer((length(rr_n2) && tail(rr_n2, 1L) >= 22) || (length(sp_n2) && tail(sp_n2, 1L) <= 93)),
    ph_art = ph_art, pco2_art = pco2_art, pf_art = pf_art, hco3_pre = hco3_pre, co2_3cat = co2_3cat,
    sofa_preC = s_resp + s_coag + s_liv + s_cv + s_cns + s_ren, hr_pre_max = hr_pre_max, map_min = map_min,
    vaso_preC = vaso_preC, gcs_last = gcs_last, gcs_cat = gcs_cat,
    temp_pre_max = temp_pre_max, wbc_pre = wbc_pre, lac_pre = lac_pre, cr_pre = cr_pre, hb_pre = hb_pre
  )
}
de_all <- rbindlist(clean_rows)[order(patientunitstayid)]
de <- copy(de_all[any_4sig == TRUE])

# Anonymize hospitals cleanly (DualHosp_01.. sorted by total volume)
htab <- de[, .(n_tot = .N, n_niv = sum(arm == "NIV"), n_hf = sum(arm == "HFNC")), by = hospitalid][order(-(n_niv > 0 & n_hf > 0), -n_tot)]
htab[, is_dual := (n_niv > 0 & n_hf > 0)]
htab[, hosp_anon := fifelse(is_dual, sprintf("DualHosp_%02d", cumsum(is_dual)), sprintf("SingleHosp_%02d", cumsum(!is_dual)))]
de <- merge(de, htab[, .(hospitalid, hosp_anon, is_dual)], by = "hospitalid")
setorder(de, patientunitstayid)

cat(sprintf("[A3/3] eICU deteriorated cohort: n=%d (NIV=%d [BiPAP_leT=%d, CPAP_leT=%d, Combo=%d], HFNC=%d; hospitals=%d, dual=%d)\n",
            nrow(de), sum(de$arm=="NIV"), sum(de$niv_subtype_leT=="BiPAP"), sum(de$niv_subtype_leT=="CPAP"),
            sum(de$niv_subtype_leT=="BiPAP_CPAP_Combined"), sum(de$arm=="HFNC"), uniqueN(de$hospitalid), sum(htab$is_dual)))

# Fit v2.0 cleaned eICU PS (fixing adm_cat, SF, FiO2, SOFA, WBC, 4-level GCS!) for BOTH Total NIV & Pure BiPAP_leT!
fit_eicu_v2_ps <- function(dt_in, label, lam = 0.005) {
  d <- copy(dt_in)
  A <- as.integer(d$arm == "NIV")
  d[, log_imv_h := log1p(dur_h)]
  d[, is_surg   := as.integer(adm_cat != "1_Medical")]
  d[, gcs_f     := factor(gcs_cat, levels = c("1_GCS_15", "2_GCS_13_14", "3_GCS_8_12", "4_Unrecorded"))]
  d[, sf_m      := as.integer(is.na(sf_pre_min))]
  d[, sf_c      := fifelse(!is.na(sf_pre_min), sf_pre_min - mean(sf_pre_min, na.rm = TRUE), 0.0)]
  d[, fi3_m     := as.integer(is.na(fi3_max))]
  d[, fi3_c     := fifelse(!is.na(fi3_max), fi3_max - mean(fi3_max, na.rm = TRUE), 0.0)]
  d[, pco2_c    := fifelse(!is.na(pco2_art), pco2_art - mean(pco2_art, na.rm = TRUE), 0.0)]
  d[, ph_c      := fifelse(!is.na(ph_art), ph_art - mean(ph_art, na.rm = TRUE), 0.0)]
  d[, hco3_c    := fifelse(!is.na(hco3_pre), hco3_pre - mean(hco3_pre, na.rm = TRUE), 0.0)]
  for (cc in c("bmi","rr_init_last","rr_pre_max","spo2_init_last","spo2_pre_min","hr_pre_max","map_min","cr_pre","hb_pre","temp_pre_max","wbc_pre")) {
    mv <- median(d[[cc]], na.rm = TRUE); d[is.na(get(cc)), (cc) := mv]
  }
  d[, log_wbc := log1p(wbc_pre)]
  # Hospital grouping: top dual-arm hospitals with >= 5 per arm, rest H_Pooled
  hc <- d[, .(n1 = sum(arm == "NIV"), n0 = sum(arm == "HFNC")), by = hosp_anon]
  big_h <- hc[n1 >= 4L & n0 >= 4L]$hosp_anon
  d[, hosp_grp := fifelse(hosp_anon %in% big_h, hosp_anon, "H_Pooled")]

  fml <- ~ age + male + bmi + is_surg + factor(unit_cat) + factor(hosp_grp) +
           log_imv_h + ns(hrs_E_to_C, df = 2) + is_night_C +
           prior_copd + prior_chf + rr_init_last + rr_pre_max + spo2_init_last + spo2_pre_min + near2h_abn +
           s3_mask + sf_m + sf_c + fi3_m + fi3_c +
           factor(co2_3cat) + pco2_c + ph_c + hco3_c +
           sofa_preC + gcs_f + hr_pre_max + map_min + vaso_preC + temp_pre_max + log_wbc + cr_pre + hb_pre
  X <- model.matrix(fml, data = d)
  q <- qr(X, tol = 1e-7); X <- X[, q$pivot[seq_len(q$rank)], drop = FALSE]
  ft <- fit_ridge_logit_v2(X, A, lam = lam, support_scale = TRUE)
  w  <- ifelse(A == 1L, 1.0 - ft$ps, ft$ps)
  ess1 <- sum(w[A == 1L])^2 / sum(w[A == 1L]^2)
  ess0 <- sum(w[A == 0L])^2 / sum(w[A == 0L]^2)
  mat_smds <- apply(X[, -1, drop = FALSE], 2, calc_smd_unw, a = A, w = w)
  e_cont <- c("age","bmi","dur_h","hrs_E_to_C","rr_init_last","rr_pre_max","spo2_init_last","spo2_pre_min",
              "sf_pre_min","fi3_max","sofa_preC","hr_pre_max","map_min","temp_pre_max","wbc_pre","cr_pre","hb_pre","pco2_art","ph_art","hco3_pre")
  raw_smds <- vapply(e_cont, function(v) calc_smd_unw(dt_in[[v]], A, w), numeric(1L))
  raw_wks  <- vapply(e_cont, function(v) calc_wks(dt_in[[v]], A, w), numeric(1L))
  dual_wt  <- 100 * sum(w[dt_in$is_dual]) / sum(w)
  dh1_wt   <- 100 * sum(w[dt_in$hosp_anon == "DualHosp_01"]) / sum(w)
  cat(sprintf("  %s (n=%d: %d vs %d, p=%d): ESS=%.1f vs %.1f | Design max|SMD|=%.4f | Raw20 max|SMD|=%.4f (%s) | max wKS=%.4f (%s)\n",
              label, nrow(d), sum(A==1), sum(A==0), ft$p_non_int, ess1, ess0,
              max(abs(mat_smds)), max(abs(raw_smds), na.rm=TRUE), names(which.max(abs(raw_smds))),
              max(raw_wks, na.rm=TRUE), names(which.max(raw_wks))))
  cat(sprintf("    Key SMDs: Medical=%+.3f, SF=%+.3f, FiO2=%+.3f, SOFA=%+.3f, WBC=%+.3f | DualHosp wt=%.1f%% (DualHosp_01=%.1f%%)\n",
              calc_smd_unw(as.integer(dt_in$adm_cat=="1_Medical"), A, w),
              raw_smds["sf_pre_min"], raw_smds["fi3_max"], raw_smds["sofa_preC"], raw_smds["wbc_pre"], dual_wt, dh1_wt))
  list(fit = ft, w = w, X = X, ess1 = ess1, ess0 = ess0, mat_smds = mat_smds, raw_smds = raw_smds, raw_wks = raw_wks,
       dual_wt_pct = dual_wt, dh1_wt_pct = dh1_wt)
}

ps_e_niv <- fit_eicu_v2_ps(de, "eICU Total NIV vs HFNC", lam = 0.005)
de_bi    <- copy(de[arm == "HFNC" | bp_at_T == TRUE])
ps_e_bi  <- fit_eicu_v2_ps(de_bi, "eICU Strict <=T BiPAP vs HFNC", lam = 0.005)

de[, `:=`(ps_v2 = ps_e_niv$fit$ps, ow_v2 = ps_e_niv$w)]
de_bi[, `:=`(ps_v2 = ps_e_bi$fit$ps, ow_v2 = ps_e_bi$w)]

# Export concise eICU balance summary CSV (ZERO raw hospital IDs!)
eicu_bal_dt <- data.table(
  Variable = names(ps_e_niv$raw_smds),
  Total_NIV_SMD_OW = round(ps_e_niv$raw_smds, 3),
  Total_NIV_wKS_OW = round(ps_e_niv$raw_wks, 4),
  BiPAP_leT_SMD_OW = round(ps_e_bi$raw_smds, 3),
  BiPAP_leT_wKS_OW = round(ps_e_bi$raw_wks, 4)
)
fwrite(eicu_bal_dt, file.path(V2_RES, "eicu_balance_v2.csv"))

# ==============================================================================
# PART B: SICdb v1.0.8 High-Frequency (1-Minute) Waveform Sampling Fidelity & ABG Audit
# ==============================================================================
cat("\n========================================================================\n")
cat("v2.0 STAGE 1 (BLINDED) — PART B: SICdb v1.0.8 WAVEFORM & 99.3% ABG AUDIT\n")
cat("========================================================================\n\n")

HEX_LUT <- rep(-1L, 256L)
HEX_LUT[48L:57L + 1L]  <- 0L:9L
HEX_LUT[65L:70L + 1L]  <- 10L:15L
HEX_LUT[97L:102L + 1L] <- 10L:15L

decode_hex_batch_60f <- function(hex_vec) {
  n_rows <- length(hex_vec)
  if (n_rows == 0L) return(matrix(numeric(0), nrow = 60L, ncol = 0L))
  s <- trimws(hex_vec)
  has_pref <- startsWith(s, "\\x") | startsWith(s, "0x")
  s[has_pref] <- substr(s[has_pref], 3L, nchar(s[has_pref]))
  stopifnot(all(nchar(s) == 480L))
  out <- matrix(NA_real_, nrow = 60L, ncol = n_rows)
  for (st in seq.int(1L, n_rows, by = 10000L)) {
    en <- min(n_rows, st + 9999L); k <- en - st + 1L
    nibs <- HEX_LUT[as.integer(charToRaw(paste0(s[st:en], collapse = ""))) + 1L]
    odd_idx <- seq.int(1L, length(nibs), by = 2L)
    raw_bytes <- as.raw(bitwShiftL(nibs[odd_idx], 4L) + nibs[odd_idx + 1L])
    out[, st:en] <- matrix(readBin(raw_bytes, what = "numeric", n = 60L * k, size = 4L, endian = "little"), nrow = 60L, ncol = k)
  }
  out
}

max_sustained_run <- function(abn_vec, valid_vec, max_gap = 2L) {
  best <- 0L; cur <- 0L; gap <- 0L
  for (i in seq_along(abn_vec)) {
    if (!valid_vec[i]) { if (cur > 0L) { gap <- gap + 1L; if (gap > max_gap) { cur <- 0L; gap <- 0L } }; next }
    if (abn_vec[i]) { cur <- cur + 1L; gap <- 0L; if (cur > best) best <- cur } else { cur <- 0L; gap <- 0L }
  }
  best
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
  WHERE f.\"DataID\" IN (710, 719, 2274, 2280, 2278, 2284, 3040, 2283, 3140, 3141, 3142, 3143, 3144, 3123)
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

eval_spot <- function(rr_1m, spo2_1m, s2_idx, s3_idx, tail_s2, tail_s3) {
  get_spots <- function(vec, idxs, add_tail) {
    if (!length(idxs)) return(numeric(0))
    anc <- seq(30L, max(idxs), by = 60L); anc <- anc[anc >= min(idxs) & anc <= max(idxs)]
    if (add_tail && (!length(anc) || (max(idxs) - tail(anc, 1L)) >= 30L)) anc <- unique(c(anc, max(min(idxs), max(idxs) - 10L)))
    vals <- numeric(0)
    for (a in anc) { win <- max(min(idxs), a - 3L):min(max(idxs), a + 3L); ok <- win[is.finite(vec[win])]; if (length(ok)) vals <- c(vals, vec[ok[1L]]) }
    vals
  }
  r2 <- get_spots(rr_1m, s2_idx, tail_s2); r3 <- get_spots(rr_1m, s3_idx, tail_s3)
  s2 <- get_spots(spo2_1m, s2_idx, tail_s2); s3 <- get_spots(spo2_1m, s3_idx, tail_s3)
  r2_l <- if (length(r2)) tail(r2, 1L) else NA_real_; s2_l <- if (length(s2)) tail(s2, 1L) else NA_real_
  r3_m <- if (length(r3)) max(r3) else NA_real_; s3_m <- if (length(s3)) min(s3) else NA_real_
  sig1 <- (!is.na(r2_l) && !is.na(r3_m) && ((r2_l < 22 && r3_m >= 22) || (r2_l >= 22 && (r3_m - r2_l) >= 4))) || (is.na(r2_l) && !is.na(r3_m) && r3_m > 25)
  sig2 <- (!is.na(s2_l) && !is.na(s3_m) && ((s2_l > 93 && s3_m <= 93) || (s2_l <= 93 && (s3_m - s2_l) <= -3))) || (is.na(s2_l) && !is.na(s3_m) && s3_m <= 90)
  sig12 <- (sig1 || sig2)
  list(sig12 = sig12, ge2 = sig12 && ((sum(r3 >= 22) >= 2L) || (sum(s3 <= 93) >= 2L)))
}

s_rows <- vector("list", nrow(base_s))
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

  nm <- as.integer(floor((C_sec - E)/60)); sp1 <- rep(NA_real_, nm); rr1 <- rep(NA_real_, nm)
  vr <- sf[dataid %in% c(710L, 719L, 2274L) & raw_col > 0L]
  if (nrow(vr)) {
    for (r in seq_len(nrow(vr))) {
      did <- vr$dataid[r]; ho <- as.numeric(vr$hr_off[r]); v60 <- decoded_mat[, vr$raw_col[r]]
      mr <- as.integer(floor((ho - E)/60)) + 0L:59L; kp <- (mr >= 0L) & (mr < nm); if (!any(kp)) next
      ix <- mr[kp] + 1L; vv <- v60[kp]
      if (did == 710L) { ok <- is.finite(vv) & vv >= 40 & vv <= 100; if (any(ok)) sp1[ix[ok]] <- vv[ok] }
      else { ok <- is.finite(vv) & vv > 2 & vv < 80; if (any(ok)) { po <- ix[ok]; vo <- vv[ok]; cu <- rr1[po]; up <- is.na(cu) | (vo > cu); if (any(up)) rr1[po[up]] <- vo[up] } }
    }
  }
  s2_i <- 1L:min(120L, nm); s3_st <- max(121L, nm - 359L); s3_i <- if (s3_st <= nm) s3_st:nm else integer(0)
  scA <- eval_spot(rr1, sp1, s2_i, s3_i, TRUE, TRUE); scB <- eval_spot(rr1, sp1, s2_i, s3_i, FALSE, FALSE); scC <- eval_spot(rr1, sp1, s2_i, s3_i, FALSE, TRUE)
  rr3 <- rr1[s3_i]; sp3 <- sp1[s3_i]; rv3 <- is.finite(rr3); sv3 <- is.finite(sp3); av3 <- rv3 | sv3
  r2m <- if (any(is.finite(rr1[s2_i]))) median(rr1[s2_i], na.rm = TRUE) else NA_real_
  s2m <- if (any(is.finite(sp1[s2_i]))) median(sp1[s2_i], na.rm = TRUE) else NA_real_
  rt1 <- rv3 & ((is.na(r2m) & rr3 > 25) | (!is.na(r2m) & r2m < 22 & rr3 >= 22) | (!is.na(r2m) & r2m >= 22 & (rr3 - r2m) >= 4))
  st1 <- sv3 & ((is.na(s2m) & sp3 <= 90) | (!is.na(s2m) & s2m > 93 & sp3 <= 93) | (!is.na(s2m) & s2m <= 93 & (sp3 - s2m) <= -3))
  at1 <- rt1 | st1
  sl <- abg_by[[cid]]; has_art <- FALSE; sig4 <- FALSE
  if (!is.null(sl)) {
    l12 <- sl[lab_off > (C_sec - 12*3600) & lab_off < C_sec]
    phr <- l12[labid %in% c(688L, 663L) & !is.na(val)]; pcr <- l12[labid %in% c(687L, 665L) & !is.na(val)]
    if (nrow(phr) && nrow(pcr)) {
      has_art <- TRUE; lph <- tail(l12[labid %in% c(688L, 663L, 697L, 698L) & !is.na(val)]$val, 1L)
      if (tail(phr$val, 1L) < 7.35 && tail(pcr$val, 1L) >= 45 && lph < 7.35) sig4 <- TRUE
    }
  }
  s_rows[[i]] <- data.table(arm = arm, valid_1m = sum(av3), tot_true = sum(at1), max_run_true = max_sustained_run(at1, av3, 2L),
                            sig12_A = scA$sig12, ge2_A = scA$ge2, sig12_B = scB$sig12, ge2_B = scB$ge2,
                            sig12_C = scC$sig12, ge2_C = scC$ge2, has_art = has_art, sig4 = sig4)
}
sdt <- rbindlist(s_rows[!vapply(s_rows, is.null, logical(1L))])
wdt <- sdt[valid_1m >= 30L]; wdt[, ref_pos := (max_run_true >= 15L | tot_true >= 30L)]
c2x2 <- function(pr, rf) {
  tp <- sum(pr & rf); fp <- sum(pr & !rf); fn <- sum(!pr & rf); tn <- sum(!pr & !rf)
  list(tp=tp, fp=fp, fn=fn, tn=tn, sens_pct=round(100*tp/(tp+fn),1), spec_pct=round(100*tn/(tn+fp),1), ppv_pct=round(100*tp/(tp+fp),1))
}

sic_obj <- list(
  database = "SICdb v1.0.8", outcome_blinded = TRUE,
  tail_anchor_gap_min = 30L,
  n_base_ett12_surv2h = nrow(base_s), n_clean_delayed = nrow(sdt),
  n_abg = sum(sdt$has_art), abg_pct = round(100*mean(sdt$has_art), 1),
  n_waveform = nrow(wdt), n_ref_pos = sum(wdt$ref_pos), n_ref_neg = sum(!wdt$ref_pos),
  scheme_A_ge1 = c2x2(wdt$sig12_A, wdt$ref_pos), scheme_A_ge2 = c2x2(wdt$ge2_A, wdt$ref_pos),
  scheme_C_ge1 = c2x2(wdt$sig12_C, wdt$ref_pos), scheme_C_ge2 = c2x2(wdt$ge2_C, wdt$ref_pos),
  scheme_B_ge1 = c2x2(wdt$sig12_B, wdt$ref_pos), scheme_B_ge2 = c2x2(wdt$ge2_B, wdt$ref_pos)
)
cat(sprintf("  SICdb N=%d | ABG=%d (%.1f%%) | Waveform n=%d (Ref+=%d, Ref-=%d)\n",
            sic_obj$n_clean_delayed, sic_obj$n_abg, sic_obj$abg_pct, sic_obj$n_waveform, sic_obj$n_ref_pos, sic_obj$n_ref_neg))
cat(sprintf("  Scheme A (>=30m tail anchor): >=1 Sens=%.1f%%/Spec=%.1f%% | >=2 Sens=%.1f%%/Spec=%.1f%%\n",
            sic_obj$scheme_A_ge1$sens_pct, sic_obj$scheme_A_ge1$spec_pct, sic_obj$scheme_A_ge2$sens_pct, sic_obj$scheme_A_ge2$spec_pct))
cat(sprintf("  Scheme C (S3 tail only):      >=1 Sens=%.1f%%/Spec=%.1f%% | >=2 Sens=%.1f%%/Spec=%.1f%%\n",
            sic_obj$scheme_C_ge1$sens_pct, sic_obj$scheme_C_ge1$spec_pct, sic_obj$scheme_C_ge2$sens_pct, sic_obj$scheme_C_ge2$spec_pct))
cat(sprintf("  Scheme B (pure 60m periodic): >=1 Sens=%.1f%%/Spec=%.1f%% | >=2 Sens=%.1f%%/Spec=%.1f%%\n",
            sic_obj$scheme_B_ge1$sens_pct, sic_obj$scheme_B_ge1$spec_pct, sic_obj$scheme_B_ge2$sens_pct, sic_obj$scheme_B_ge2$spec_pct))

# Save eICU + SICdb Stage 1 blinded RDS & JSON (assert ZERO outcome columns!)
bad_pat <- "(dod|mort|expire|deathtime|reintub_72|fail_72|outcome)"
for (nm in c(names(de), names(de_bi))) if (grepl(bad_pat, nm, ignore.case = TRUE)) stop(sprintf("BLINDING VIOLATION: %s", nm))

saveRDS(list(outcome_blinded = TRUE, eicu_all_delayed = de_all, eicu_total_niv = de, eicu_bipap_leT = de_bi,
             ps_eicu_niv = ps_e_niv, ps_eicu_bipap = ps_e_bi, hosp_summary = htab[, .(hosp_anon, is_dual, n_tot, n_niv, n_hf)],
             sicdb_summary = sic_obj),
        file.path(V2_DATA, "eicu_sicdb_stage1_blinded_v2.rds"))

write_json(list(
  outcome_blinded = TRUE,
  eicu_total_niv = list(n = nrow(de), n_niv = sum(de$arm=="NIV"), n_bipap_leT = sum(de$niv_subtype_leT=="BiPAP"),
                        n_cpap_leT = sum(de$niv_subtype_leT=="CPAP"), n_combo = sum(de$niv_subtype_leT=="BiPAP_CPAP_Combined"),
                        n_hfnc = sum(de$arm=="HFNC"), n_patients = uniqueN(de$uniquepid), n_hospitals = uniqueN(de$hospitalid),
                        n_dual_hospitals = sum(htab$is_dual), ess1 = round(ps_e_niv$ess1, 2), ess0 = round(ps_e_niv$ess0, 2),
                        p_cols = ps_e_niv$fit$p_non_int, design_max_smd = round(max(abs(ps_e_niv$mat_smds)), 4),
                        raw20_max_smd = round(max(abs(ps_e_niv$raw_smds), na.rm=TRUE), 4),
                        raw20_max_wks = round(max(ps_e_niv$raw_wks, na.rm=TRUE), 4),
                        dual_wt_pct = round(ps_e_niv$dual_wt_pct, 1), dualhosp01_wt_pct = round(ps_e_niv$dh1_wt_pct, 1)),
  eicu_bipap_leT = list(n = nrow(de_bi), n_bipap = sum(de_bi$arm=="NIV"), n_hfnc = sum(de_bi$arm=="HFNC"),
                        ess1 = round(ps_e_bi$ess1, 2), ess0 = round(ps_e_bi$ess0, 2),
                        p_cols = ps_e_bi$fit$p_non_int, design_max_smd = round(max(abs(ps_e_bi$mat_smds)), 4),
                        raw20_max_smd = round(max(abs(ps_e_bi$raw_smds), na.rm=TRUE), 4),
                        raw20_max_wks = round(max(ps_e_bi$raw_wks, na.rm=TRUE), 4),
                        dual_wt_pct = round(ps_e_bi$dual_wt_pct, 1), dualhosp01_wt_pct = round(ps_e_bi$dh1_wt_pct, 1)),
  sicdb_benchmark = sic_obj
), file.path(V2_RES, "eicu_sicdb_stage1_diagnostics_v2.json"), auto_unbox = TRUE, pretty = TRUE)

cat(sprintf("\neICU-CRD + SICdb v2.0 Stage 1 blinded benchmarks COMPLETE in %.1fs!\n", proc.time()[3] - t0))

step_done("Step_01_eicu_sicdb_stage1", .t_step_start, "outputs/analysis_v2.0/data/ 与 results/")
