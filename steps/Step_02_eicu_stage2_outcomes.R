# ==============================================================================
# Step_02_eicu_stage2_outcomes：提取外部验证库 eICU-CRD v2.0 临床结局（供 Step_08 医院聚类分析使用）
#
# 【新手复现说明】
#   - 连接数据库 : PostgreSQL eicu（只读）+ 读 Step_01 数据
#   - 参考 SQL   : sql/05_eicu_stage1_stage2.sql
#   - 前置步骤   : Step_01
#   - 对应图表   : Table S10 / Table A10a（eICU 结局中间数据）
#   - 预计耗时   : 约 30-60 秒
#   - 成功标志   : eICU 结局提取完成（72h 结局与 28 天死亡率）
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
step_banner("Step_02_eicu_stage2_outcomes", "提取外部验证库 eICU-CRD v2.0 临床结局（供 Step_08 医院聚类分析使用）", "eICU 结局提取完成（72h 结局与 28 天死亡率）")

# ==============================================================================
# 06_unblind_eicu_outcomes.R
# Formal v2.0 Stage 2 (AUTHORIZED UNBLINDING) — eICU-CRD v2.0 Multi-Center
# Supplementary Benchmark (Total NIV n=289, Strict <=T BiPAP n=165,
# Dual-Arm Hospitals Only, & Leave-DualHosp_01-Out Sensitivity)
#
# GUARDRAILS:
#   - Loads bit-exact locked Stage 1 eICU cohort & weights (eicu_sicdb_stage1_blinded_v2.rds)
#   - Strictly read-only DB (SET default_transaction_read_only = on asserted)
#   - Patient-clustered (uniquepid) B=1,000 bootstrap refitting full v2.0 PS
#   - ZERO raw hospitalid / patientunitstayid / uniquepid exported
# ==============================================================================

source(file.path(LIB_DIR, "00_common_v2.R"))
setDTthreads(4L)
t0 <- proc.time()[3]
set.seed(20261225L)

cat("========================================================================\n")
cat("v2.0 STAGE 2 (UNBLINDED) — eICU-CRD v2.0 MULTI-CENTER BENCHMARK\n")
cat("========================================================================\n\n")

s1_es <- readRDS(file.path(V2_DATA, "eicu_sicdb_stage1_blinded_v2.rds"))
stopifnot(isTRUE(s1_es$outcome_blinded))
de    <- copy(s1_es$eicu_total_niv)
de_bi <- copy(s1_es$eicu_bipap_leT)
stopifnot(identical(de$ow_v2, s1_es$ps_eicu_niv$w), identical(de_bi$ow_v2, s1_es$ps_eicu_bipap$w))
cat(sprintf("Loaded locked Stage 1 eICU: Total NIV vs HFNC n=%d | Strict <=T BiPAP vs HFNC n=%d\n", nrow(de), nrow(de_bi)))

con <- connect_pg_ro("eicu", enable_nestloop = TRUE)
on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)

hsys_sql <- paste(unique(de$patienthealthsystemstayid), collapse = ",")
pat_all <- as.data.table(dbGetQuery(con, sprintf("
  SELECT patientunitstayid, patienthealthsystemstayid, uniquepid, hospitalid,
         hospitaladmitoffset, unitdischargeoffset, TRIM(unitdischargestatus) AS unitdischargestatus,
         hospitaldischargeoffset, TRIM(hospitaldischargestatus) AS hospitaldischargestatus
  FROM public.patient WHERE patienthealthsystemstayid IN (%s)
", hsys_sql)))
u_sql <- paste(unique(pat_all$patientunitstayid), collapse = ",")

cpl_out <- as.data.table(dbGetQuery(con, sprintf("
  SELECT patientunitstayid, cplitemoffset AS off_min, 'CPL_Airway' AS lbl, TRIM(cplitemvalue) AS val
  FROM public.careplangeneral WHERE patientunitstayid IN (%s) AND cplgroup = 'Airway'
", u_sql)))
rc_out <- as.data.table(dbGetQuery(con, sprintf("
  SELECT patientunitstayid, respchartoffset AS off_min, respchartvaluelabel AS lbl, TRIM(respchartvalue) AS val
  FROM public.respiratorycharting
  WHERE patientunitstayid IN (%s)
    AND (respchartvaluelabel IN ('Vent Rate', 'Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)',
                                 'Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked',
                                 'Mechanical Ventilator Mode', 'O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device',
                                 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode', 'Bipap Delivery Mode',
                                 'IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'EPAP', 'B2: EPAP', 'NIV Setting EPAP',
                                 'PS above PEEP', 'Pressure Support', 'PEEP', 'PEEP/CPAP')
         OR respchartvalue ~* 'trach|bi-?pap|^cpap$|hfnc|high flow|optiflow|vapotherm|nppv|ventilator|endotrach|ett')
", u_sql)))
nc_out <- as.data.table(dbGetQuery(con, sprintf("
  SELECT patientunitstayid, nursingchartoffset AS off_min, 'NC_O2_Device' AS lbl, TRIM(nursingchartvalue) AS val
  FROM public.nursecharting WHERE patientunitstayid IN (%s) AND nursingchartcelltypevalname = 'O2 Admin Device'
", u_sql)))
trt_out <- as.data.table(dbGetQuery(con, sprintf("
  SELECT patientunitstayid, treatmentoffset AS off_min, TRIM(treatmentstring) AS val
  FROM public.treatment WHERE patientunitstayid IN (%s)
    AND treatmentstring ~* 'endotracheal|intubation|reintubation|tracheostom|tracheotom|mechanical ventilation'
", u_sql)))
dbDisconnect(con)

dev_lbls <- c("O2 Device", "Oxygen Delivery Method", "RETIRED O2 Device", "Adult Con O2 Delivery Device", "Non-invasive Ventilation Mode", "NC_O2_Device")
ev_all <- rbindlist(list(rc_out, nc_out, cpl_out), use.names = TRUE)
ev_all[, `:=`(is_trach = grepl("trach|^tc$|^tm$", val, ignore.case = TRUE), num_v = suppressWarnings(as.numeric(val)))]
ev_all[, is_hfnc := (!is_trach) & (lbl %in% dev_lbls) & grepl("high flow nasal|heated high flow|^hfnc$|^hhfnc$|optiflow|vapotherm|airvo|^nchh$|^nch$|^hi-?flow$|^hi flow$|^high flow$", val, ignore.case = TRUE) & !grepl("mask", val, ignore.case = TRUE)]
ev_all[, is_niv  := (!is_trach) & ((lbl %in% dev_lbls & grepl("bi-?pap|^cpap$|^s/t$|nppv|non-?invasive|^niv$", val, ignore.case = TRUE)) | lbl %in% c("IPAP","B1: IPAP","NIV Setting IPAP","EPAP","B2: EPAP","NIV Setting EPAP","Bipap Delivery Mode"))]
ev_all[, is_any_ni := is_hfnc | is_niv]

pat_by_h <- split(pat_all, pat_all$patienthealthsystemstayid)
ev_by_u  <- split(ev_all, ev_all$patientunitstayid)
trt_by_u <- split(trt_out, trt_out$patientunitstayid)

out_e <- vector("list", nrow(de))
for (i in seq_len(nrow(de))) {
  r0 <- de[i]; sid0 <- r0$patientunitstayid; hsys_c <- as.character(r0$patienthealthsystemstayid)
  units <- copy(pat_by_h[[hsys_c]]); u0 <- units[patientunitstayid == sid0][1L]
  hadm0 <- u0$hospitaladmitoffset; T0 <- r0$T_min; T_hosp0 <- T0 - hadm0
  udisch0 <- u0$unitdischargeoffset; hdisch0 <- u0$hospitaldischargeoffset
  units[, `:=`(unit_start_hosp = -hospitaladmitoffset, is_index = (patientunitstayid == sid0))]
  units[, is_subseq := (!is_index) & (unit_start_hosp >= (udisch0 - hadm0 - 60.0))]
  rel <- units[is_index | is_subseq]

  ev_l <- list(); tr_l <- list()
  for (k in seq_len(nrow(rel))) {
    uid_c <- as.character(rel$patientunitstayid[k]); uh <- rel$hospitaladmitoffset[k]; is_i <- rel$is_index[k]
    eu <- ev_by_u[[uid_c]]
    if (!is.null(eu) && nrow(eu)) { ec <- copy(eu); ec[, dmin := if (is_i) (off_min - T0) else ((off_min - uh) - T_hosp0)]; ev_l[[length(ev_l)+1L]] <- ec[dmin > -120] }
    tu <- trt_by_u[[uid_c]]
    if (!is.null(tu) && nrow(tu)) { tc <- copy(tu); tc[, dmin := if (is_i) (off_min - T0) else ((off_min - uh) - T_hosp0)]; tr_l[[length(tr_l)+1L]] <- tc[dmin > 0] }
  }
  ev_p <- if (length(ev_l)) rbindlist(ev_l) else NULL
  tr_p <- if (length(tr_l)) rbindlist(tr_l) else NULL

  hdisch_m <- c(hdisch0 - T0, (rel$hospitaldischargeoffset - rel$hospitaladmitoffset) - T_hosp0)
  max_hd   <- if (any(!is.na(hdisch_m))) max(hdisch_m, na.rm = TRUE) else (udisch0 - T0)

  # Mortality
  icu_exp  <- any(rel$unitdischargestatus == "Expired", na.rm = TRUE)
  hosp_exp <- any(rel$hospitaldischargestatus == "Expired", na.rm = TRUE) || icu_exp
  t_death_min <- Inf
  if (icu_exp) {
    dm <- ifelse(rel$is_index, rel$unitdischargeoffset - T0, (rel$unitdischargeoffset - rel$hospitaladmitoffset) - T_hosp0)[rel$unitdischargestatus == "Expired"]
    if (length(dm[!is.na(dm)])) t_death_min <- min(t_death_min, min(dm, na.rm = TRUE))
  }
  if (hosp_exp && !is.finite(t_death_min) && is.finite(max_hd)) t_death_min <- max_hd
  death_72h <- as.integer(t_death_min > 0 & t_death_min <= 4320.0)

  # Lv1: Confirmed ETT or New Trach + Vent
  p1 <- numeric(0)
  if (!is.null(tr_p)) {
    p1 <- c(p1, tr_p[grepl("endotracheal|intubation|reintubation|tracheostom|tracheotom", val, ignore.case = TRUE) &
                     !grepl("non-?invasive|extubation|gastro|nasogastric", val, ignore.case = TRUE)]$dmin)
  }
  if (!is.null(ev_p)) {
    ep <- ev_p[dmin > 0]
    p1 <- c(p1, ep[lbl %in% c("Endotracheal Tube Placement","Endotracheal Position at Lip","Endotracheal Tube Placement Checked") |
                   (lbl %in% dev_lbls & grepl("^(ett|endotrach|et tube)$", val, ignore.case = TRUE))]$dmin)
    cpl_e <- ep[lbl == "CPL_Airway" & grepl("^Intubated/(oral|nasal) ETT", val, ignore.case = TRUE)]$dmin
    if (length(cpl_e)) {
      vcor <- ev_p[dmin > -60 & ((lbl %in% c("Tidal Volume (set)","Adult Con Setting Set Vt","Set Vt (Servo,LTV)") & !is.na(num_v) & num_v >= 150 & num_v <= 1500) |
                                 (lbl == "Mechanical Ventilator Mode" & !grepl("niv|bipap|cpap|non-?invasive", val, ignore.case = TRUE)) |
                                 (lbl %in% dev_lbls & grepl("^(ventilator|mechanical ventilator|vent|vented|ett|endotrach|et tube)$", val, ignore.case = TRUE)))]$dmin
      for (ct in cpl_e) if (any(abs(vcor - ct) <= 120)) p1 <- c(p1, ct)
    }
    tr_e <- ep[is_trach == TRUE]$dmin
    if (length(tr_e)) {
      vpar <- ep[lbl %in% c("Vent Rate","Tidal Volume (set)","Adult Con Setting Set Vt","Set Vt (Servo,LTV)","Mechanical Ventilator Mode","PEEP","PEEP/CPAP")]$dmin
      for (tt in tr_e) if (any(abs(vpar - tt) <= 120)) p1 <- c(p1, tt)
    }
  }
  p1 <- p1[p1 > 0 & p1 <= max_hd + 60]
  t_lv1 <- if (length(p1)) min(p1) else Inf

  # Lv3: Guarded Invasive Ventilation (all Lv1 + corroborated non-NIV mechanical vent)
  p3 <- numeric(0)
  if (!is.null(ev_p)) {
    ni_ts <- sort(unique(ev_p$dmin[ev_p$is_any_ni]))
    inv_r <- ev_p[dmin > 0 & dmin <= max_hd + 60 & (
      (lbl %in% c("Tidal Volume (set)","Adult Con Setting Set Vt","Set Vt (Servo,LTV)") & !is.na(num_v) & num_v >= 150 & num_v <= 1500) |
      (lbl == "Mechanical Ventilator Mode" & !grepl("niv|bipap|cpap|non-?invasive|standby|ambient", val, ignore.case = TRUE)) |
      (lbl %in% dev_lbls & grepl("^(ventilator|mechanical ventilator|vent|vented)$", val, ignore.case = TRUE))
    )]
    tr_i <- if (!is.null(tr_p)) tr_p[dmin <= max_hd + 60 & grepl("mechanical ventilation", val, ignore.case = TRUE) & !grepl("non-?invasive", val, ignore.case = TRUE)]$dmin else numeric(0)
    raw3 <- sort(unique(c(inv_r$dmin, tr_i)))
    cor3 <- ev_p[dmin > 0 & (lbl %in% c("Endotracheal Tube Placement","Endotracheal Position at Lip","Endotracheal Tube Placement Checked") | is_trach |
                             (lbl %in% dev_lbls & grepl("^(ventilator|mechanical ventilator|vent|vented|ett|endotrach|et tube)$", val, ignore.case = TRUE)) |
                             (lbl == "Mechanical Ventilator Mode" & !grepl("niv|bipap|cpap|psv|pressure support|spont|standby|ambient", val, ignore.case = TRUE)))]$dmin
    vts3 <- ev_p[dmin > 0 & lbl %in% c("Tidal Volume (set)","Adult Con Setting Set Vt","Set Vt (Servo,LTV)") & !is.na(num_v) & num_v >= 150 & num_v <= 1500]$dmin
    for (pt in raw3) {
      if (any(abs(ni_ts - pt) <= 15)) next
      pre120 <- any(ni_ts >= pt - 120 & ni_ts < pt); post120 <- any(ni_ts > pt & ni_ts <= pt + 120)
      has_c  <- any(cor3 >= pt - 30 & cor3 <= pt + 120) || (!post120 && sum(vts3 >= pt & vts3 <= pt + 240) >= 2L)
      if (pre120 && !has_c) next
      p3 <- c(p3, pt)
    }
  }
  t_lv3 <- min(t_lv1, if (length(p3)) min(p3) else Inf)

  out_e[[i]] <- data.table(
    patientunitstayid = sid0,
    reint_lv1_72h = as.integer(t_lv1 > 0 & t_lv1 <= 4320.0),
    reint_lv3_72h = as.integer(t_lv3 > 0 & t_lv3 <= 4320.0),
    death_72h     = death_72h,
    fail_lv1_72h  = as.integer((t_lv1 > 0 & t_lv1 <= 4320.0) | death_72h == 1L),
    fail_lv3_72h  = as.integer((t_lv3 > 0 & t_lv3 <= 4320.0) | death_72h == 1L),
    hosp_mort     = as.integer(hosp_exp)
  )
}
out_e_dt <- rbindlist(out_e)
de    <- merge(de,    out_e_dt, by = "patientunitstayid")[order(patientunitstayid)]
de_bi <- merge(de_bi, out_e_dt, by = "patientunitstayid")[order(patientunitstayid)]

build_eicu_X <- function(dt_in) {
  d <- copy(dt_in)
  d[, `:=`(log_imv_h = log1p(dur_h), is_surg = as.integer(adm_cat != "1_Medical"),
           gcs_f = factor(gcs_cat, levels = c("1_GCS_15","2_GCS_13_14","3_GCS_8_12","4_Unrecorded")),
           sf_m = as.integer(is.na(sf_pre_min)),
           sf_c = fifelse(!is.na(sf_pre_min), sf_pre_min - mean(sf_pre_min, na.rm = TRUE), 0.0),
           fi3_m = as.integer(is.na(fi3_max)),
           fi3_c = fifelse(!is.na(fi3_max), fi3_max - mean(fi3_max, na.rm = TRUE), 0.0),
           pco2_c = fifelse(!is.na(pco2_art), pco2_art - mean(pco2_art, na.rm = TRUE), 0.0),
           ph_c = fifelse(!is.na(ph_art), ph_art - mean(ph_art, na.rm = TRUE), 0.0),
           hco3_c = fifelse(!is.na(hco3_pre), hco3_pre - mean(hco3_pre, na.rm = TRUE), 0.0))]
  for (cc in c("bmi","rr_init_last","rr_pre_max","spo2_init_last","spo2_pre_min","hr_pre_max","map_min","cr_pre","hb_pre","temp_pre_max","wbc_pre")) {
    mv <- median(d[[cc]], na.rm = TRUE); d[is.na(get(cc)), (cc) := mv]
  }
  d[, log_wbc := log1p(wbc_pre)]
  hc <- d[, .(n1 = sum(arm == "NIV"), n0 = sum(arm == "HFNC")), by = hosp_anon]
  big_h <- hc[n1 >= 4L & n0 >= 4L]$hosp_anon
  d[, hosp_grp := fifelse(hosp_anon %in% big_h, hosp_anon, "H_Pooled")]
  terms <- c("age","male","bmi", if (uniqueN(d$is_surg)>1) "is_surg", if (uniqueN(d$unit_cat)>1) "factor(unit_cat)",
             if (uniqueN(d$hosp_grp)>1) "factor(hosp_grp)", "log_imv_h","ns(hrs_E_to_C, df = 2)","is_night_C",
             "prior_copd","prior_chf","rr_init_last","rr_pre_max","spo2_init_last","spo2_pre_min","near2h_abn",
             "s3_mask","sf_m","sf_c","fi3_m","fi3_c", if (uniqueN(d$co2_3cat)>1) "factor(co2_3cat)",
             "pco2_c","ph_c","hco3_c","sofa_preC", if (uniqueN(d$gcs_f)>1) "gcs_f",
             "hr_pre_max","map_min","vaso_preC","temp_pre_max","log_wbc","cr_pre","hb_pre")
  X <- model.matrix(as.formula(paste("~", paste(terms, collapse = " + "))), data = d)
  q <- qr(X, tol = 1e-7); X[, q$pivot[seq_len(q$rank)], drop = FALSE]
}

E_OUTS <- c("fail_lv1_72h", "fail_lv3_72h", "reint_lv1_72h", "reint_lv3_72h", "death_72h", "hosp_mort")

run_eicu_boot <- function(dt_in, tag, lam = 0.005, B = 1000L, seed = 20261250L) {
  A <- as.integer(dt_in$arm == "NIV"); X <- build_eicu_X(dt_in)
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
  set.seed(seed); cl <- split(seq_len(nrow(dt_in)), dt_in$uniquepid); n_cl <- length(cl)
  brd <- matrix(NA_real_, B, K)
  for (b in seq_len(B)) {
    idx <- unlist(cl[sample.int(n_cl, n_cl, replace = TRUE)], use.names = FALSE)
    ab <- A[idx]; if (sum(ab==1) < 5L || sum(ab==0) < 5L) next
    fb <- try(fit_ridge_logit_v2(X[idx, , drop = FALSE], ab, lam = lam, support_scale = TRUE), silent = TRUE)
    if (inherits(fb, "try-error")) next
    wb <- ifelse(ab == 1L, 1.0 - fb$ps, fb$ps)
    brd[b, ] <- ev(ab, wb, Y[idx, , drop = FALSE])$rd
  }
  rbindlist(lapply(seq_len(K), function(k) {
    bv <- brd[, k]; bv <- bv[is.finite(bv)]; ci <- quantile(bv, c(0.025, 0.975), names = FALSE)
    pv <- 2 * pnorm(-abs(pt$rd[k] / sd(bv)))
    data.table(analysis = tag, outcome = E_OUTS[k], n = nrow(dt_in), n1 = sum(A==1), n0 = sum(A==0),
               ess1 = round(ess1, 1), ess0 = round(ess0, 1),
               crude_arm1 = round(cr$r1[k], 2), crude_arm0 = round(cr$r0[k], 2),
               ow_arm1 = round(pt$r1[k], 2), ow_arm0 = round(pt$r0[k], 2),
               rd_pp = round(pt$rd[k], 2), ci_lo = round(ci[1], 2), ci_hi = round(ci[2], 2), p_val = round(pv, 4))
  }))
}

e_res <- rbindlist(list(
  run_eicu_boot(de,                              "eICU_Total_NIV_All26Hosp",        lam = 0.005, B = 1000L, seed = 301L),
  run_eicu_boot(de_bi,                           "eICU_Strict_leT_BiPAP_vs_HFNC",   lam = 0.005, B = 1000L, seed = 302L),
  run_eicu_boot(de[is_dual == TRUE],             "eICU_Total_NIV_9DualHosp_Only",   lam = 0.005, B = 1000L, seed = 303L),
  run_eicu_boot(de[hosp_anon != "DualHosp_01"],  "eICU_Total_NIV_Excl_DualHosp01",  lam = 0.005, B = 1000L, seed = 304L),
  run_eicu_boot(de_bi[hosp_anon != "DualHosp_01"], "eICU_BiPAP_leT_Excl_DualHosp01", lam = 0.010, B = 1000L, seed = 305L)
))

cat("\n=== eICU-CRD v2.0 UNBLINDED MULTI-CENTER RESULTS (Cleaned v2.0 PS, B=1,000 Patient-Clustered Bootstrap) ===\n")
print(e_res[outcome %in% c("fail_lv1_72h", "fail_lv3_72h", "hosp_mort"),
            .(analysis, outcome, n, ess1, ess0, ow_arm1, ow_arm0, rd_pp, ci_lo, ci_hi, p_val)])

fwrite(e_res, file.path(V2_RES, "eicu_stage2_outcomes_v2.csv"))
write_json(e_res, file.path(V2_RES, "eicu_stage2_outcomes_v2.json"), auto_unbox = TRUE, pretty = TRUE)
saveRDS(list(de = de, de_bi = de_bi, e_res = e_res), file.path(V2_DATA, "eicu_stage2_unblinded_v2.rds"))

cat(sprintf("\neICU-CRD v2.0 Stage 2 unblinded analysis COMPLETE in %.1fs!\n", proc.time()[3] - t0))

step_done("Step_02_eicu_stage2_outcomes", .t_step_start, "outputs/analysis_v2.0/data/eicu_stage2_v2.rds")
