# ==============================================================================
# Step_11_extract_trach_t0：PostgreSQL 深度只读审计：9 例气切时序、2 例重编码敏感性与 T=0 同秒设备分层
#
# 【新手复现说明】
#   - 连接数据库 : PostgreSQL mimiciv（只读）+ 读 Step_04 + Step_07 数据
#   - 参考 SQL   : sql/04_mimic_trach_and_t0.sql
#   - 前置步骤   : Step_04 + Step_07
#   - 对应图表   : Table S1-S2, S4, S9 / Table A1e, A5e, A8c-e
#   - 预计耗时   : 约 1-2 分钟
#   - 成功标志   : 9/9 气切优先例具插管记录（7 插管在先 / 2 气切在先）；重编码 RD +1.16 pp；新增 83 例 = 26 (<T) + 57 (at T)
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
step_banner("Step_11_extract_trach_t0", "PostgreSQL 深度只读审计：9 例气切时序、2 例重编码敏感性与 T=0 同秒设备分层", "9/9 气切优先例具插管记录（7 插管在先 / 2 气切在先）；重编码 RD +1.16 pp；新增 83 例 = 26 (<T) + 57 (at T)")

# ==============================================================================
# 03c_extract_deep_pg_addenda_v26.R
# Strictly READ-ONLY empirical extractor against frozen analysis_v2.6 RDS +
# local read-only PostgreSQL MIMIC-IV v3.1 (SET default_transaction_read_only=on)
# to close all four deep reviewer resolution tests:
#   - R2-M1: Exact chronological order of reintubation vs tracheostomy (9 stays)
#            + explicit endotracheal reintubation-or-death B=2,000 sensitivity
#   - R1-M2: Split of 83 additional BiPAP stays (<T vs at T) with 0-6 h events
#            & time from T to first explicit airway event
#   - R2-M3: Mutually exclusive exact T=0 recording tiers for BiPAP & HFNC
#            (zero post-T filtering) with 72-h AC-IMV & fixed-weight shifts
#   - R1-M1: Exact interval from last qualifying physiological abnormality to T
#            stratified by near-2 h status (503 / 156+1 / 11)
# ==============================================================================

source(file.path(LIB_DIR, "00_common_v26.R"))
setDTthreads(4L)

MS_DIR <- MS_OUT_ROOT
s1     <- readRDS(file.path(V26_DATA, "mimic_stage1_v26.rds"))
s2     <- readRDS(file.path(V26_DATA, "mimic_stage2_v26.rds"))
d_bi   <- copy(as.data.table(s2$d_bi))
d_bi   <- d_bi[match(s1$d_bipap_primary$stay_id, stay_id)]
stopifnot(nrow(d_bi) == 671L, identical(d_bi$stay_id, s1$d_bipap_primary$stay_id))

con <- connect_pg_ro("mimic", enable_nestloop = TRUE)
on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)

hids_sql <- paste(unique(d_bi$hadm_id), collapse = ",")
sids_sql <- paste(unique(d_bi$stay_id), collapse = ",")

adm_dt <- as.data.table(dbGetQuery(con, sprintf("
  SELECT hadm_id, dischtime, deathtime FROM mimiciv_hosp.admissions WHERE hadm_id IN (%s)
", hids_sql)))
hadm_stays <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, hadm_id, intime, outtime FROM mimiciv_icu.icustays WHERE hadm_id IN (%s)
", hids_sql)))
hosp_sids_sql <- paste(unique(hadm_stays$stay_id), collapse = ",")

vent_all <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, starttime, endtime, ventilation_status
  FROM mimiciv_derived.ventilation
  WHERE stay_id IN (%s) AND ventilation_status IN ('InvasiveVent', 'Tracheostomy', 'NonInvasiveVent', 'HFNC')
", hosp_sids_sql)))
proc_all <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, starttime, endtime, itemid
  FROM mimiciv_icu.procedureevents
  WHERE stay_id IN (%s) AND itemid IN (224385, 225792, 225448, 226237)
", hosp_sids_sql)))
ce_t0_air <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, charttime, itemid, TRIM(value) AS val, valuenum
  FROM mimiciv_icu.chartevents
  WHERE stay_id IN (%s)
    AND itemid IN (226732, 220339, 223848, 223849, 224695, 224701, 227579, 227580, 223834)
", hosp_sids_sql)))
ce_vit_s3 <- as.data.table(dbGetQuery(con, sprintf("
  SELECT stay_id, charttime, itemid, valuenum
  FROM mimiciv_icu.chartevents
  WHERE stay_id IN (%s)
    AND itemid IN (220210, 224690, 220277)
    AND valuenum IS NOT NULL
", sids_sql)))
dbDisconnect(con)

# Helper: merge hadm_id onto hospital-level tables
vent_h <- merge(vent_all, hadm_stays[, .(stay_id, hadm_id)], by = "stay_id")
proc_h <- merge(proc_all, hadm_stays[, .(stay_id, hadm_id)], by = "stay_id")
ce_h   <- merge(ce_t0_air, hadm_stays[, .(stay_id, hadm_id)], by = "stay_id")

# ==============================================================================
# 1. R2-M1: Chronological order of the 9 new-tracheostomy stays + B=2,000 sens
# ==============================================================================
cat("[1/4] Auditing R2-M1 chronological order of the 9 new-tracheostomy stays...\n")
tr9 <- d_bi[trach_72h == 1L]
stopifnot(nrow(tr9) == 9L)

tr9_rows <- vector("list", nrow(tr9))
for (i in seq_len(nrow(tr9))) {
  r <- tr9[i]; hid <- r$hadm_id; T0 <- r$T_conf; T72 <- T0 + 72*3600
  ph <- proc_h[hadm_id == hid & starttime > T0 & starttime <= T72]
  vh <- vent_h[hadm_id == hid & endtime > T0 & starttime <= T72]
  ch <- ce_h[hadm_id == hid & charttime > T0 & charttime <= T72]

  # Tracheostomy timestamps (> T0, <= T0+72h)
  t_tr_proc <- ph[itemid %in% c(225448L, 226237L), starttime]
  t_tr_vent <- vh[ventilation_status == "Tracheostomy" & starttime > T0, starttime]
  t_tr_ce   <- ch[itemid == 226732L & val %in% c("Tracheostomy tube", "Trach mask"), charttime]
  t_tr_all  <- c(t_tr_proc, t_tr_vent, t_tr_ce)
  t_tr_min  <- if (length(t_tr_all)) min(t_tr_all) else as.POSIXct(NA, tz = attr(T0, "tzone"))

  # Explicit endotracheal reintubation signals (224385 intubation procedure OR ETT label 226732)
  t_224385  <- ph[itemid == 224385L, starttime]
  t_ett     <- ch[itemid == 226732L & val == "Endotracheal tube", charttime]
  t_int_exp <- c(t_224385, t_ett)
  t_int_min <- if (length(t_int_exp)) min(t_int_exp) else as.POSIXct(NA, tz = attr(T0, "tzone"))

  # Generic invasive ventilation procedure 225792 (cannot separate ETT vs ventilated trach alone)
  t_225792     <- ph[itemid == 225792L, starttime]
  t_225792_min <- if (length(t_225792)) min(t_225792) else as.POSIXct(NA, tz = attr(T0, "tzone"))

  hrs_tr   <- as.numeric(difftime(t_tr_min, T0, units = "hours"))
  hrs_int  <- if (!is.na(t_int_min)) as.numeric(difftime(t_int_min, T0, units = "hours")) else NA_real_
  hrs_92   <- if (!is.na(t_225792_min)) as.numeric(difftime(t_225792_min, T0, units = "hours")) else NA_real_

  seq_cat <- if (!is.na(hrs_int) && hrs_int < hrs_tr) {
    "1_Explicit_Reintub_Before_Trach"
  } else if (!is.na(hrs_int) && abs(hrs_int - hrs_tr) < 1e-6) {
    "3_SameTime_or_Ambiguous"
  } else if (is.na(hrs_int) && !is.na(hrs_92) && hrs_92 < hrs_tr) {
    "3_SameTime_or_Ambiguous"
  } else {
    "2_Trach_First_NoPriorExplicitIntub"
  }

  first_tr_val <- if (length(t_tr_proc) && min(t_tr_proc) == t_tr_min) "trach_proc"
                  else if (length(t_tr_vent) && min(t_tr_vent) == t_tr_min) "derived_trach"
                  else paste(unique(ch[itemid == 226732L & val %in% c("Tracheostomy tube", "Trach mask") & charttime == t_tr_min, val]), collapse = ";")

  tr9_rows[[i]] <- data.table(
    stay_id = r$stay_id, arm_detail = r$arm_detail, ow_v2 = r$ow_v2,
    death_72h = r$death_72h,
    has_224385 = length(t_224385) > 0L, has_ett = length(t_ett) > 0L,
    has_225792 = length(t_225792) > 0L, has_tr_proc = length(t_tr_proc) > 0L,
    first_tr_src = first_tr_val,
    hrs_tr = round(hrs_tr, 2), hrs_int = round(hrs_int, 2), hrs_225792 = round(hrs_92, 2),
    seq_cat = seq_cat
  )
}
tr9_dt <- rbindlist(tr9_rows)
print(tr9_dt[, .(arm_detail, has_224385, has_ett, has_tr_proc, first_tr_src, hrs_int, hrs_tr, seq_cat)])
tr9_sum <- tr9_dt[, .(bipap_n = sum(arm_detail == "BiPAP"), hfnc_n = sum(arm_detail == "HFNC"), total_n = .N), by = seq_cat][order(seq_cat)]
print(tr9_sum)

# Build explicit endotracheal reintubation indicators on ALL 671 stays with EXACT B=2,000 primary seed (20261220L)!
# 1) Strict: exclude the 2 stays where a trach-tagged record preceded explicit 224385/ETT (keeps all 7 reintub-first + 195 non-trach)
# 2) Any explicit 224385/ETT within 72h (note ALL 9/9 had explicit 224385 + ETT within 72h -> identical to primary!)
# 3) Also report dropping ALL 9 trach-priority stays purely as an extreme lower-bound arithmetic check (NOT a clean reintubation rate)
sids_reint_before_tr <- tr9_dt[seq_cat == "1_Explicit_Reintub_Before_Trach", stay_id]
sids_tr_first        <- tr9_dt[seq_cat == "2_Trach_First_NoPriorExplicitIntub", stay_id]
d_bi[, reint_before_tr_72h       := as.integer((reint_prim_72h == 1L & trach_72h == 0L) | (stay_id %in% sids_reint_before_tr))]
d_bi[, fail_reint_before_tr_72h  := as.integer(reint_before_tr_72h == 1L | death_72h == 1L)]
d_bi[, reint_nontrach_only_72h   := as.integer(reint_prim_72h == 1L & trach_72h == 0L)]
d_bi[, fail_nontrach_only_72h    := as.integer(reint_nontrach_only_72h == 1L | death_72h == 1L)]

X_bi <- s1$ps_bipap$X
A_bi <- as.integer(d_bi$arm == "NIV")
lam_bi <- s1$ps_bipap$chosen_lam
stopifnot(is.numeric(lam_bi) && length(lam_bi) == 1L)
ft0 <- fit_ridge_logit_v2(X_bi, A_bi, lam = lam_bi, support_scale = FALSE)
w0  <- ifelse(A_bi == 1L, 1.0 - ft0$ps, ft0$ps)
stopifnot(max(abs(w0 - d_bi$ow_v2)) < 1e-12)

# Run bit-exact B=2,000 (seed=20261220L) matching 05_unblind_mimic_outcomes_v26.R!
Y_cols <- c("fail_72h_prim", "reint_prim_72h", "fail_reint_before_tr_72h", "reint_before_tr_72h",
            "fail_nontrach_only_72h", "reint_nontrach_only_72h")
Y_mat <- as.matrix(d_bi[, ..Y_cols])
eval_mat <- function(a, w, ym) {
  r1 <- colSums(ym[a == 1L, , drop = FALSE] * w[a == 1L]) / sum(w[a == 1L])
  r0 <- colSums(ym[a == 0L, , drop = FALSE] * w[a == 0L]) / sum(w[a == 0L])
  list(r1 = 100 * r1, r0 = 100 * r0, rd = 100 * (r1 - r0))
}
pt_r2m1 <- eval_mat(A_bi, w0, Y_mat)
set.seed(20261220L)
cl_list <- split(seq_len(nrow(d_bi)), d_bi$subject_id); n_cl <- length(cl_list)
B <- 2000L
b_r1 <- b_r0 <- b_rd <- matrix(NA_real_, B, length(Y_cols))
for (b in seq_len(B)) {
  idx <- unlist(cl_list[sample.int(n_cl, n_cl, replace = TRUE)], use.names = FALSE)
  ab <- A_bi[idx]; if (sum(ab == 1L) < 5L || sum(ab == 0L) < 5L) next
  fb <- try(fit_ridge_logit_v2(X_bi[idx, , drop = FALSE], ab, lam = lam_bi, support_scale = FALSE), silent = TRUE)
  if (inherits(fb, "try-error")) next
  wb <- ifelse(ab == 1L, 1.0 - fb$ps, fb$ps)
  eb <- eval_mat(ab, wb, Y_mat[idx, , drop = FALSE])
  b_r1[b, ] <- eb$r1; b_r0[b, ] <- eb$r0; b_rd[b, ] <- eb$rd
}
# Verify bit-exact match with frozen res_bi_2000 on fail_72h_prim!
stopifnot(max(abs(b_rd[, 1] - 100 * s2$res_bi_2000$boot_rd[, 1]), na.rm = TRUE) < 1e-10)

r2m1_sens <- rbindlist(lapply(seq_along(Y_cols), function(k) {
  x <- b_rd[is.finite(b_rd[, k]), k]
  se <- sd(x); q <- quantile(x, c(0.025, 0.975), names = FALSE)
  q1 <- quantile(b_r1[is.finite(b_r1[, k]), k], c(0.025, 0.975), names = FALSE)
  q0 <- quantile(b_r0[is.finite(b_r0[, k]), k], c(0.025, 0.975), names = FALSE)
  data.table(
    endpoint = Y_cols[k],
    n1_ev = sum(Y_mat[A_bi == 1L, k]), n0_ev = sum(Y_mat[A_bi == 0L, k]),
    ow1 = round(pt_r2m1$r1[k], 2), ow1_lo = round(q1[1], 2), ow1_hi = round(q1[2], 2),
    ow0 = round(pt_r2m1$r0[k], 2), ow0_lo = round(q0[1], 2), ow0_hi = round(q0[2], 2),
    rd = round(pt_r2m1$rd[k], 2), ci_lo = round(q[1], 2), ci_hi = round(q[2], 2),
    p_wald = round(2 * pnorm(-abs(pt_r2m1$rd[k] / se)), 4)
  )
}))
print(r2m1_sens)

# ==============================================================================
# 2. R1-M2: Split of 83 additional BiPAP stays (26 < T vs 57 at T)
# ==============================================================================
cat("\n[2/4] Auditing R1-M2 split of 83 additional BiPAP stays (<T vs at T)...\n")
d_new83 <- d_bi[arm_detail == "BiPAP" & !in_v21_primary]
stopifnot(nrow(d_new83) == 83L)

iv_preT <- merge(
  vent_all[ventilation_status == "InvasiveVent"],
  d_new83[, .(stay_id, E_true, T_conf)],
  by = "stay_id"
)[starttime > (E_true + 15*60) & starttime <= T_conf]
iv_first <- iv_preT[, .(min_iv_start = min(starttime)), by = stay_id]
d_new83 <- merge(d_new83, iv_first, by = "stay_id", all.x = TRUE)
d_new83[, preT_class := fifelse(!is.na(min_iv_start) & min_iv_start < T_conf, "1_IV_Start_Before_T",
                        fifelse(!is.na(min_iv_start) & min_iv_start == T_conf, "2_IV_Start_At_T", "3_Other"))]
print(d_new83[, .N, by = preT_class])
stopifnot(sum(d_new83$preT_class == "1_IV_Start_Before_T") == 26L,
          sum(d_new83$preT_class == "2_IV_Start_At_T") == 57L)

tot_bi_ow <- sum(d_bi[arm_detail == "BiPAP", ow_v2])
mk_r1m2_row <- function(dt_sub, lbl) {
  f6  <- as.integer(dt_sub$hrs_fail_prim > 0 & dt_sub$hrs_fail_prim <= 6.0)
  a6  <- as.integer(dt_sub$hrs_reint_prim > 0 & dt_sub$hrs_reint_prim <= 6.0)
  p6  <- as.integer(dt_sub$hrs_step9_proc_only > 0 & dt_sub$hrs_step9_proc_only <= 6.0)
  hr_a <- dt_sub[reint_prim_72h == 1L, hrs_reint_prim]
  hr_p <- dt_sub[is.finite(hrs_step9_proc_only) & hrs_step9_proc_only > 0 & hrs_step9_proc_only <= 72.0, hrs_step9_proc_only]
  fmt_q <- function(v) if (length(v) == 0L) "-" else { q <- quantile(v, c(0.25, 0.5, 0.75), names=FALSE); sprintf("%.2f [%.2f, %.2f]", q[2], q[1], q[3]) }
  data.table(
    group = lbl, n = nrow(dt_sub),
    arm_ow_share_pct = round(100 * sum(dt_sub$ow_v2) / tot_bi_ow, 2),
    fail6_n = sum(f6), fail6_pct = round(100 * mean(f6), 1),
    fail6_norm_ow_pct = round(100 * weighted.mean(f6, dt_sub$ow_v2), 2),
    air6_n = sum(a6), proc4_6h_n = sum(p6),
    fail72_n = sum(dt_sub$fail_72h_prim), air72_n = sum(dt_sub$reint_prim_72h), proc4_72_n = length(hr_p),
    med_iqr_hrs_air72 = fmt_q(hr_a),
    med_iqr_hrs_proc4_72 = fmt_q(hr_p)
  )
}
r1m2_dt <- rbindlist(list(
  mk_r1m2_row(d_new83[preT_class == "1_IV_Start_Before_T"], "Add_BiPAP_IV_Before_T (n=26)"),
  mk_r1m2_row(d_new83[preT_class == "2_IV_Start_At_T"],     "Add_BiPAP_IV_At_T (n=57)"),
  mk_r1m2_row(d_new83,                                      "Add_BiPAP_Total (n=83)"),
  mk_r1m2_row(d_bi[arm_detail == "BiPAP" & in_v21_primary], "Shared_BiPAP (n=275)")
))
print(r1m2_dt)

# ==============================================================================
# 3. R2-M3: Mutually Exclusive Exact T=0 Recording Tiers (ZERO post-T filtering!)
# ==============================================================================
cat("\n[3/4] Auditing R2-M3 exact T=0 mutually exclusive recording strata...\n")
ce_by_h <- split(ce_h, ce_h$hadm_id)
setkey(adm_dt, hadm_id)

t0_rows <- vector("list", nrow(d_bi))
for (i in seq_len(nrow(d_bi))) {
  r <- d_bi[i]; hid <- r$hadm_id; hid_c <- as.character(hid); T0 <- r$T_conf
  ao <- adm_dt[J(hid)]
  hrs_disch <- if (!is.na(ao$dischtime[1L])) as.numeric(difftime(ao$dischtime[1L], T0, units = "hours")) else Inf
  ch <- ce_by_h[[hid_c]]
  unverif <- (!is.finite(hrs_disch) || hrs_disch <= 0)
  pair0 <- FALSE; sync0 <- FALSE; other_pos0 <- FALSE; hf_fl0 <- NA_real_
  if (!unverif && !is.null(ch) && nrow(ch) > 0L) {
    c0 <- ch[charttime == T0]
    if (nrow(c0) > 0L) {
      val1 <- function(it, lo, hi) {
        x <- unique(c0$valuenum[c0$itemid == it & !is.na(c0$valuenum) & c0$valuenum >= lo & c0$valuenum <= hi])
        if (length(x) == 1L) x else NA_real_
      }
      good <- function(it, hi) any(c0$itemid == it & !is.na(c0$valuenum) & c0$valuenum > 0 & c0$valuenum <= hi)
      txt  <- function(it) unique(c0$val[c0$itemid == it & !is.na(c0$val) & nzchar(c0$val)])
      dev <- txt(226732L); typ <- txt(223848L); mod <- txt(223849L)
      ip <- val1(227580L, 4, 40); ep <- val1(227579L, 2, 25); fl <- val1(223834L, 10, 80)
      bi <- (length(dev) == 1L && dev == "Bipap mask")
      hf <- (length(dev) == 1L && dev == "High flow nasal cannula")
      dr <- (length(typ) == 1L && grepl("Dr(a|ae|ä)ger", typ, ignore.case = TRUE))
      cp <- (length(mod) == 1L && mod == "CPAP/PSV")
      peep <- good(220339L, 30); psv <- good(224701L, 40); pip <- good(224695L, 80)
      pair0 <- (!is.na(ip) && !is.na(ep) && ip > ep)
      sync0 <- (bi && dr && cp && peep && psv)
      other_pos0 <- (!pair0 && !sync0 && (peep || psv || pip))
      if (hf && !is.na(fl)) hf_fl0 <- fl
    }
  }
  tier <- if (r$arm_detail == "BiPAP") {
    if (unverif)     "BiPAP_4_Unverifiable_AdminDischBeforeT"
    else if (pair0)  "BiPAP_1_PairedPressure_atT"
    else if (sync0)  "BiPAP_2_StrongSyncOnly_atT"
    else             "BiPAP_3_LabelOnly_NoPairedOrSync_atT"
  } else {
    if (unverif)                        "HFNC_4_Unverifiable_AdminDischBeforeT"
    else if (!is.na(hf_fl0) && hf_fl0 >= 30) "HFNC_1_Flow_ge30_atT"
    else if (!is.na(hf_fl0) && hf_fl0 <  30) "HFNC_2_Flow_lt30_atT"
    else                                     "HFNC_3_LabelOnly_NoFlow_atT"
  }
  t0_rows[[i]] <- data.table(
    stay_id = r$stay_id, arm_detail = r$arm_detail, submode = r$submode, ow_v2 = r$ow_v2,
    tier = tier, other_pos_atT = other_pos0,
    fail_72h_prim = r$fail_72h_prim, fail_72h_naive = r$fail_72h_naive,
    reint_prim_72h = r$reint_prim_72h, reint_72h_naive = r$reint_72h_naive
  )
}
t0_dt <- rbindlist(t0_rows)
t0_dt[, ow_arm_w := ow_v2 / sum(ow_v2), by = arm_detail]
t0_dt[, sign_arm := ifelse(arm_detail == "BiPAP", 1.0, -1.0)]

r2m3_dt <- t0_dt[, .(
  n = .N,
  arm_ow_share_pct = round(100 * sum(ow_arm_w), 1),
  other_pos_n = sum(other_pos_atT),
  acimv_72h_n = sum(fail_72h_prim),
  acimv_72h_unw_pct = round(100 * mean(fail_72h_prim), 1),
  acimv_72h_ow_pct  = round(100 * weighted.mean(fail_72h_prim, ow_v2), 1),
  air_disagree_n = sum(reint_72h_naive != reint_prim_72h),
  comp_change_n  = sum(fail_72h_naive != fail_72h_prim),
  signed_shift_pp = round(100 * sum(sign_arm * (fail_72h_naive - fail_72h_prim) * ow_arm_w), 3)
), by = .(arm_detail, tier)][order(tier)]
print(r2m3_dt)
cat(sprintf("  Verify R2-M3 exact sum of signed_shift_pp = %+.3f pp | BiPAP n=%d, HFNC n=%d\n",
            sum(r2m3_dt$signed_shift_pp), sum(r2m3_dt[arm_detail=="BiPAP", n]), sum(r2m3_dt[arm_detail=="HFNC", n])))
stopifnot(sum(r2m3_dt[arm_detail=="BiPAP", n]) == 358L,
          sum(r2m3_dt[arm_detail=="HFNC", n]) == 313L,
          abs(sum(r2m3_dt$signed_shift_pp) - 8.32) < 0.01)

# ==============================================================================
# 4. R1-M1: Exact interval from last qualifying abnormality (<C) to T
# ==============================================================================
cat("\n[4/4] Computing R1-M1 interval from last qualifying abnormality (<C) to T...\n")
ce_v <- merge(ce_vit_s3, d_bi[, .(stay_id, E_true, C_sym, T_conf, rr_init_last, spo2_init_last)], by = "stay_id")
ce_v <- ce_v[charttime > pmax(E_true + 7200, C_sym - 6*3600) & charttime < C_sym]

rr_abn <- ce_v[itemid %in% c(220210L, 224690L) & valuenum >= 4 & valuenum <= 70 & (
  (!is.na(rr_init_last) & rr_init_last < 22 & valuenum >= 22) |
  (!is.na(rr_init_last) & rr_init_last >= 22 & (valuenum - rr_init_last) >= 4) |
  (is.na(rr_init_last) & valuenum > 25)
), .(t_last_rr = max(charttime)), by = stay_id]

sp_abn <- ce_v[itemid == 220277L & valuenum >= 40 & valuenum <= 100 & (
  (!is.na(spo2_init_last) & spo2_init_last > 93 & valuenum <= 93) |
  (!is.na(spo2_init_last) & spo2_init_last <= 93 & (spo2_init_last - valuenum) >= 3) |
  (is.na(spo2_init_last) & valuenum <= 90)
), .(t_last_sp = max(charttime)), by = stay_id]

d_abn <- Reduce(function(x, y) merge(x, y, by = "stay_id", all.x = TRUE), list(
  d_bi[, .(stay_id, arm_detail, C_sym, T_conf, p1_rr, p2_sp, p3_o2, c3c_acid,
           t_s3_o2h, last_bg_time, near2h_abn, rr_2h_last, sp_2h_last)],
  rr_abn, sp_abn
))
# For P3 (O2 escalation) and P4 (hypercapnic acidemia), include their timestamps when that pathway was satisfied!
tz0 <- attr(d_abn$T_conf, "tzone")
t_o2_vec <- fifelse(d_abn$p3_o2 == TRUE & !is.na(d_abn$t_s3_o2h), d_abn$t_s3_o2h, as.POSIXct(NA, tz = tz0))
t_bg_vec <- fifelse(d_abn$c3c_acid == TRUE & !is.na(d_abn$last_bg_time), d_abn$last_bg_time, as.POSIXct(NA, tz = tz0))
# Latest qualifying abnormality timestamp across all satisfied pathways (< C)
t_mat <- cbind(as.numeric(d_abn$t_last_rr), as.numeric(d_abn$t_last_sp), as.numeric(t_o2_vec), as.numeric(t_bg_vec))
t_last_num <- apply(t_mat, 1L, function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE))
d_abn[, hrs_last_abn_to_T := (as.numeric(T_conf) - t_last_num) / 3600.0]
d_abn[, hrs_last_abn_to_C := (as.numeric(C_sym)  - t_last_num) / 3600.0]
d_abn[, near2h_grp := fifelse(near2h_abn == TRUE, "1_Near2h_Abnormal (n=503)",
                      fifelse(!is.na(rr_2h_last) | !is.na(sp_2h_last), "2_Remeasured_BelowThresh (n=157)",
                              "3_No_Near2h_Vital (n=11)"))]

fmt_int <- function(dt_s, lbl) {
  vT <- dt_s$hrs_last_abn_to_T; vT <- vT[is.finite(vT)]
  vC <- dt_s$hrs_last_abn_to_C; vC <- vC[is.finite(vC)]
  qT <- quantile(vT, c(0.25, 0.50, 0.75, 0.90), names = FALSE)
  qC <- quantile(vC, c(0.25, 0.50, 0.75, 0.90), names = FALSE)
  data.table(
    stratum = lbl, n = nrow(dt_s), n_valid = length(vT),
    abn_to_T_med_iqr_h = sprintf("%.2f [%.2f, %.2f]", qT[2], qT[1], qT[3]),
    abn_to_T_p90_h     = round(qT[4], 2),
    abn_to_C_med_iqr_h = sprintf("%.2f [%.2f, %.2f]", qC[2], qC[1], qC[3])
  )
}
r1m1_dt <- rbindlist(list(
  fmt_int(d_abn, "All_Primary (n=671)"),
  fmt_int(d_abn[arm_detail == "BiPAP"], "BiPAP (n=358)"),
  fmt_int(d_abn[arm_detail == "HFNC"],  "HFNC (n=313)"),
  fmt_int(d_abn[near2h_grp == "1_Near2h_Abnormal (n=503)"],       "Near2h_Abnormal (n=503)"),
  fmt_int(d_abn[near2h_grp == "2_Remeasured_BelowThresh (n=157)"], "Remeasured_BelowThresh (n=157)"),
  fmt_int(d_abn[near2h_grp == "3_No_Near2h_Vital (n=11)"],        "No_Near2h_Vital (n=11)")
))
print(r1m1_dt)

out_obj <- list(
  r2m1_trach9_seq = tr9_sum,
  r2m1_reint_sens = r2m1_sens,
  r1m2_add83_split = r1m2_dt,
  r2m3_t0_tiers   = r2m3_dt,
  r1m1_abn_to_T   = r1m1_dt
)
out_path <- file.path(MS_DIR, "deep_pg_addenda_v26.json")
write_json(out_obj, out_path, auto_unbox = TRUE, pretty = TRUE)
cat("Saved deep read-only PostgreSQL addenda ->", out_path, "\n")

step_done("Step_11_extract_trach_t0", .t_step_start, "outputs/manuscript_addenda/deep_pg_addenda_v26.json")
