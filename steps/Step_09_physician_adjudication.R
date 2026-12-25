# ==============================================================================
# Step_09_physician_adjudication：双医师人工复核与第三医师仲裁评分（Task C1 n=208 & Task C2 n=100）
#
# 【新手复现说明】
#   - 连接数据库 : 无（读 Step_07 数据 + inputs_adjudication/ 医师表；缺表自动建盲态包并跑自检）
#   - 参考 SQL   : 无
#   - 前置步骤   : Step_07
#   - 对应图表   : Main Table 3b-3d / Table S7 / Table S8 / Table A7（放齐医师表时产出真实表）
#   - 预计耗时   : < 5 秒
#   - 成功标志   : 放齐 6 份真实表：C1 kappa 0.938/0.922, 校正 RD +2.38 pp；未放表：显示 PASS End-to-end synthetic test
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
step_banner("Step_09_physician_adjudication", "双医师人工复核与第三医师仲裁评分（Task C1 n=208 & Task C2 n=100）", "放齐 6 份真实表：C1 kappa 0.938/0.922, 校正 RD +2.38 pp；未放表：显示 PASS End-to-end synthetic test")

# ==============================================================================
# 09_run_c1_c2_adjudication_v26.R — One-Click Dual-Physician C1/C2 Adjudication
#   Workspace Builder, Pre-Checker, Conflict Exporter & Official Scoring Runner
#
# GOVERNANCE & SAFETY:
#   - Wraps the audited official scripts/04_adjudication_engine_v26.R directly
#     (zero re-implementation or divergence from assess_adjudication()).
#   - Strictly enforces PhysioNet DUA isolation:
#       * Blinded clinician bundles (01_SEND_TO_READER_1 / 02_SEND_TO_READER_2)
#         NEVER contain SEALED_KEY files, arm flags, algorithmic labels, or 8-digit IDs.
#       * Case-level joined outputs are written ONLY under internal_physionet_only/.
#       * Public-safe outputs under results/adjudication_real/ are strictly aggregate
#         tables + Markdown report, asserted to contain ZERO 8-digit IDs or clinical notes.
#
# USAGE (Windows PowerShell / Command Prompt, from any directory):
#   1. Build/refresh blinded clinician starter kit & one-click .bat launchers:
#        Rscript --vanilla scripts/09_run_c1_c2_adjudication_v26.R --setup-workspace
#   2. Single-reader pre-check BEFORE submitting a filled CSV:
#        Rscript --vanilla scripts/09_run_c1_c2_adjudication_v26.R --precheck=<csv> --task=C1
#        Rscript --vanilla scripts/09_run_c1_c2_adjudication_v26.R --precheck=<csv> --task=C2
#   3. One-click dual-physician scoring (reads 03_DROP_COMPLETED_FORMS_HERE/):
#        Rscript --vanilla scripts/09_run_c1_c2_adjudication_v26.R
#        Rscript --vanilla scripts/09_run_c1_c2_adjudication_v26.R --task=C1
#        Rscript --vanilla scripts/09_run_c1_c2_adjudication_v26.R --task=C2
#   4. End-to-end synthetic self-test in tempdir() (writes nothing to results/):
#        Rscript --vanilla scripts/09_run_c1_c2_adjudication_v26.R --demo-test
# ==============================================================================

source(file.path(LIB_DIR, "00_common_v26.R"))
source(file.path(LIB_DIR, "04_adjudication_engine_v26.R"))

WS_DIR      <- file.path(V26_PRIV, "adjudication_workspace")
WS_R1_SEND  <- file.path(WS_DIR, "01_SEND_TO_READER_1")
WS_R2_SEND  <- file.path(WS_DIR, "02_SEND_TO_READER_2")
WS_DROP     <- file.path(WS_DIR, "03_DROP_COMPLETED_FORMS_HERE")
WS_CONF_R3  <- file.path(WS_DIR, "04_AUTO_CONFLICTS_FOR_READER_3")
WS_PRIV_OUT <- file.path(WS_DIR, "05_PRIVATE_CASE_LEVEL_OUTPUTS")
PUB_ADJ_DIR <- file.path(V26_RES, "adjudication_real")

# ------------------------------------------------------------------------------
# 1. Excel-Safe Reader CSV Loader (trims spaces, strips UTF-8 BOM, handles GBK
#    Chinese text in evidence, NEVER alters clinical codes)
# ------------------------------------------------------------------------------
clean_reader_csv <- function(path, task = c("C1", "C2")) {
  task <- match.arg(task)
  if (!file.exists(path)) stop(sprintf("File not found: %s", path))
  dt <- tryCatch(
    fread(path, colClasses = "character", encoding = "UTF-8", na.strings = c("", "NA", "N/A", "na", "NULL"), strip.white = TRUE),
    error = function(e) fread(path, colClasses = "character", na.strings = c("", "NA", "N/A", "na", "NULL"), strip.white = TRUE)
  )
  # Strip stray UTF-8 BOM from first column name if saved by Excel
  setnames(dt, names(dt), sub("^\ufeff", "", trimws(names(dt))))
  # Drop completely blank trailing rows Excel sometimes appends
  keep_row <- apply(dt, 1L, function(r) any(!is.na(r) & nzchar(trimws(r))))
  dt <- dt[keep_row]
  if ("airway_second" %in% names(dt)) {
    raw_s <- dt$airway_second
    num_s <- suppressWarnings(as.numeric(raw_s))
    bad_num <- !is.na(raw_s) & nzchar(raw_s) & is.na(num_s)
    if (any(bad_num)) {
      stop(sprintf("Non-numeric airway_second values in %s at case_id: %s",
                   basename(path), paste(dt$case_id[bad_num], collapse = ", ")))
    }
    dt[, airway_second := num_s]
  }
  dt
}

# ------------------------------------------------------------------------------
# 2. Detailed Row-by-Row Pre-Check Diagnostics (Chinese + English)
# ------------------------------------------------------------------------------
diagnose_reader_form <- function(dt, task = c("C1", "C2"), expected_ids = NULL, coverage = NULL, label = "reader") {
  task <- match.arg(task)
  errs <- character(0)
  add_err <- function(msg) errs <<- c(errs, msg)

  req_cols <- if (task == "C1") {
    c("case_id", "decision", "evidence", "airway_second", "late_to_index_discharge",
      "eligible_at_T", "airway_type", "exposure_support_verified")
  } else {
    c("case_id", "decision", "evidence", "episode_link")
  }
  miss_cols <- setdiff(req_cols, names(dt))
  if (length(miss_cols)) {
    add_err(sprintf("[%s] Missing required columns / 缺少必需列: %s", label, paste(miss_cols, collapse = ", ")))
    return(list(ok = FALSE, errors = errs))
  }

  if (anyNA(dt$case_id) || any(!nzchar(dt$case_id))) add_err(sprintf("[%s] Blank case_id detected / 存在空 case_id", label))
  dups <- dt$case_id[duplicated(dt$case_id)]
  if (length(dups)) add_err(sprintf("[%s] Duplicate case_id / 重复病例号: %s", label, paste(unique(dups), collapse = ", ")))

  if (!is.null(expected_ids)) {
    miss_ids  <- setdiff(expected_ids, dt$case_id)
    extra_ids <- setdiff(dt$case_id, expected_ids)
    if (length(miss_ids))  add_err(sprintf("[%s] Missing %d case_id(s) / 漏填病例 (%d例): %s", label, length(miss_ids), length(miss_ids), paste(head(miss_ids, 10), collapse = ", ")))
    if (length(extra_ids)) add_err(sprintf("[%s] Unexpected %d case_id(s) / 多余未知病例 (%d例): %s", label, length(extra_ids), length(extra_ids), paste(head(extra_ids, 10), collapse = ", ")))
  }

  ev_bad <- is.na(dt$evidence) | !nzchar(trimws(dt$evidence))
  if (any(ev_bad)) {
    add_err(sprintf("[%s] Empty evidence (%d rows) / 缺少证据理由 (%d行): %s",
                    label, sum(ev_bad), sum(ev_bad), paste(head(dt$case_id[ev_bad], 10), collapse = ", ")))
  }

  ynu <- c("Y", "N", "U")
  if (task == "C2") {
    b_dec <- !(dt$decision %in% c("acute", "routine", "mixed", "U"))
    if (any(b_dec)) add_err(sprintf("[%s] Invalid decision (must be acute/routine/mixed/U) / decision 非法 (%d行): %s",
                                    label, sum(b_dec), paste(head(sprintf("%s='%s'", dt$case_id[b_dec], dt$decision[b_dec]), 8), collapse = "; ")))
    b_lnk <- !(dt$episode_link %in% ynu)
    if (any(b_lnk)) add_err(sprintf("[%s] Invalid episode_link (must be Y/N/U) / episode_link 非法 (%d行): %s",
                                    label, sum(b_lnk), paste(head(sprintf("%s='%s'", dt$case_id[b_lnk], dt$episode_link[b_lnk]), 8), collapse = "; ")))
    b_rule <- !b_dec & !b_lnk & (dt$episode_link != "Y") & (dt$decision != "U")
    if (any(b_rule)) add_err(sprintf("[%s] episode_link != 'Y' MUST set decision = 'U' / 无法关联目标次支持时 decision 必须填 U (%d行): %s",
                                     label, sum(b_rule), paste(head(dt$case_id[b_rule], 10), collapse = ", ")))
  } else {
    cv <- as.data.table(coverage)
    end_sec <- cv$to_sec[match(dt$case_id, cv$case_id)]
    if (anyNA(end_sec)) add_err(sprintf("[%s] Some case_id not in coverage table / 病例不在覆盖表中", label))

    b_dec <- !(dt$decision %in% ynu)
    if (any(b_dec)) add_err(sprintf("[%s] Invalid decision (must be Y/N/U) / decision 非法 (%d行): %s",
                                    label, sum(b_dec), paste(head(sprintf("%s='%s'", dt$case_id[b_dec], dt$decision[b_dec]), 8), collapse = "; ")))
    b_el <- !(dt$eligible_at_T %in% ynu)
    if (any(b_el)) add_err(sprintf("[%s] Invalid eligible_at_T (must be Y/N/U) / eligible_at_T 非法 (%d行): %s",
                                   label, sum(b_el), paste(head(sprintf("%s='%s'", dt$case_id[b_el], dt$eligible_at_T[b_el]), 8), collapse = "; ")))
    exp_ok <- c("dedicated_niv", "icu_vent_niv", "hfnc_device_flow", "label_only", "transport_or_transition", "conflict", "indeterminate")
    b_exp <- !(dt$exposure_support_verified %in% exp_ok)
    if (any(b_exp)) add_err(sprintf("[%s] Invalid exposure_support_verified / 暴露支持分类非法 (%d行; 允许值: %s): %s",
                                    label, sum(b_exp), paste(exp_ok, collapse = "/"),
                                    paste(head(sprintf("%s='%s'", dt$case_id[b_exp], dt$exposure_support_verified[b_exp]), 6), collapse = "; ")))
    b_late_val <- !(dt$late_to_index_discharge %in% c(ynu, "not_applicable"))
    if (any(b_late_val)) add_err(sprintf("[%s] Invalid late_to_index_discharge (must be Y/N/U/not_applicable) / 晚期字段非法 (%d行): %s",
                                         label, sum(b_late_val), paste(head(sprintf("%s='%s'", dt$case_id[b_late_val], dt$late_to_index_discharge[b_late_val]), 8), collapse = "; ")))

    yes <- dt$decision == "Y"
    tm  <- dt$airway_second
    b_tm_y <- !b_dec & yes & (is.na(tm) | !is.finite(tm) | tm <= 0 | tm > pmin(end_sec, 72 * 3600))
    if (any(b_tm_y)) add_err(sprintf("[%s] decision=='Y' requires 0 < airway_second <= min(to_sec, 259200) / 判 Y 时必须填有效秒数 (%d行): %s",
                                     label, sum(b_tm_y), paste(head(sprintf("%s(sec=%s,max=%s)", dt$case_id[b_tm_y], tm[b_tm_y], pmin(end_sec[b_tm_y], 259200)), 6), collapse = "; ")))
    b_tm_n <- !b_dec & !yes & !is.na(tm)
    if (any(b_tm_n)) add_err(sprintf("[%s] decision!='Y' MUST leave airway_second blank/NA / 判 N 或 U 时 airway_second 必须留空 (%d行): %s",
                                     label, sum(b_tm_n), paste(head(dt$case_id[b_tm_n], 8), collapse = ", ")))

    b_at_y <- !b_dec & yes & !(dt$airway_type %in% c("intubation", "new_trach"))
    if (any(b_at_y)) add_err(sprintf("[%s] decision=='Y' requires airway_type in {intubation, new_trach} / 判 Y 时气道类型须为 intubation 或 new_trach (%d行): %s",
                                     label, sum(b_at_y), paste(head(sprintf("%s='%s'", dt$case_id[b_at_y], dt$airway_type[b_at_y]), 8), collapse = "; ")))
    b_at_n <- !b_dec & !yes & !(dt$airway_type %in% c("none", "preexisting_trach", "unknown"))
    if (any(b_at_n)) add_err(sprintf("[%s] decision!='Y' requires airway_type in {none, preexisting_trach, unknown} / 判 N/U 时气道类型须为 none/preexisting_trach/unknown (%d行): %s",
                                     label, sum(b_at_n), paste(head(sprintf("%s='%s'", dt$case_id[b_at_n], dt$airway_type[b_at_n]), 8), collapse = "; ")))

    must_na <- (end_sec <= 72 * 3600) | yes
    b_lna <- !b_dec & !b_late_val & (must_na != (dt$late_to_index_discharge == "not_applicable"))
    if (any(b_lna)) add_err(sprintf("[%s] late_to_index_discharge MUST be 'not_applicable' iff (to_sec <= 259200 OR decision == 'Y') / 晚期字段 not_applicable 规则冲突 (%d行): %s",
                                    label, sum(b_lna), paste(head(sprintf("%s(dec=%s,to_h=%.1f,late=%s)", dt$case_id[b_lna], dt$decision[b_lna], end_sec[b_lna]/3600, dt$late_to_index_discharge[b_lna]), 6), collapse = "; ")))
    b_uy <- !b_dec & !b_late_val & (dt$decision == "U" & dt$late_to_index_discharge == "Y")
    if (any(b_uy)) add_err(sprintf("[%s] decision=='U' CANNOT pair with late_to_index_discharge=='Y' / 72h判 U 时晚期不能判 Y (%d行): %s",
                                   label, sum(b_uy), paste(head(dt$case_id[b_uy], 8), collapse = ", ")))

    if ("airway_intent" %in% names(dt)) {
      int_ok <- c("unplanned_rescue", "planned_procedural", "other", "unknown", "not_applicable")
      b_int <- !is.na(dt$airway_intent) & nzchar(dt$airway_intent) & !(dt$airway_intent %in% int_ok)
      if (any(b_int)) add_err(sprintf("[%s] Optional airway_intent invalid (allowed: %s): %s",
                                      label, paste(int_ok, collapse = "/"), paste(head(dt$case_id[b_int], 8), collapse = ", ")))
    }
  }
  list(ok = (length(errs) == 0L), errors = errs)
}

# ------------------------------------------------------------------------------
# 3. Export Strictly Blinded Conflict Form for Physician 3 (Arbitrator)
# ------------------------------------------------------------------------------
export_blinded_reader3_conflicts <- function(conflicts_dt, task, out_path, coverage = NULL) {
  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  c_ids <- unique(conflicts_dt$case_id)
  f_blank <- blank_cases(c_ids, task = task)$reader1
  # Add non-unblinding helper column listing ONLY which field names disagreed (never reader answers or arms!)
  fld_map <- conflicts_dt[, .(fields_requiring_arbitration = paste(unique(field), collapse = "; ")), by = case_id]
  out_dt <- merge(f_blank, fld_map, by = "case_id", sort = FALSE)
  if (task == "C1" && !is.null(coverage)) {
    cv <- as.data.table(coverage)[, .(case_id, to_hours = round(to_sec / 3600, 2), late_must_be_NA = (to_sec <= 72 * 3600))]
    out_dt <- merge(out_dt, cv, by = "case_id", all.x = TRUE, sort = FALSE)
  }
  fwrite(out_dt, out_path, bom = TRUE)
  out_dt
}

# ------------------------------------------------------------------------------
# 4. C1 Supplementary Audits (Hypergeometric Zero-Error Upper Bounds & Eligibility)
# ------------------------------------------------------------------------------
hypergeom_upper_95 <- function(N, n, alpha = 0.05) {
  if (n >= N) return(0L)
  for (K in seq_len(N)) {
    if (K > (N - n)) return(as.integer(K))
    p0 <- exp(lchoose(N - K, n) - lchoose(N, n))
    if (p0 <= alpha) return(as.integer(K))
  }
  as.integer(N)
}

compute_c1_extras <- function(key, pop, final_dt, r1_raw = NULL, r2_raw = NULL, t3_raw = NULL) {
  k <- copy(as.data.table(key))
  if ("c1_stratum" %in% names(k)) setnames(k, "c1_stratum", "stratum")
  m <- merge(k, final_dt, by = "case_id", sort = FALSE)
  m[, ipw := stratum_N / stratum_n]
  m[, ow  := pop$ow_v2[match(hadm_id, pop$hadm_id)]]
  m[, algo_ac_disagree := (decision != "U") & ((decision == "Y") != (algo_reint_72h_acimv == 1L))]
  m[, algo_nv_disagree := (decision != "U") & ((decision == "Y") != (algo_reint_72h_naive == 1L))]

  # 1. Per-stratum disagreement count + exact hypergeometric 95% one-sided upper bound if 0 observed errors
  zb <- m[, {
    N_h <- stratum_N[1L]; n_h <- .N
    obs_ac <- sum(algo_ac_disagree); obs_nv <- sum(algo_nv_disagree); obs_u <- sum(decision == "U")
    .(arm_detail = paste(sort(unique(arm_detail)), collapse = "/"),
      stratum_N = N_h, sampled_n = n_h,
      obs_acimv_disagree_n = obs_ac, obs_naive_disagree_n = obs_nv, obs_U_n = obs_u,
      zero_err_95pct_upper_K = if (obs_ac == 0L && n_h < N_h) hypergeom_upper_95(N_h, n_h, 0.05) else NA_integer_,
      zero_err_95pct_upper_pct = if (obs_ac == 0L && n_h < N_h) round(100 * hypergeom_upper_95(N_h, n_h, 0.05) / N_h, 2) else NA_real_)
  }, by = stratum]

  # 2. Eligibility-at-T audit & sensitivity RD excluding adjudicated eligible_at_T == "N" (R2-M1)
  el_tab <- m[, .(n = .N, ipw_sum = round(sum(ipw), 2), ow_ipw_sum = round(sum(ipw * ow), 4)), by = .(arm_detail, eligible_at_T)]
  el_tab[, ipw_pct := round(100 * ipw_sum / sum(ipw_sum), 2), by = arm_detail]
  el_tab[, ow_ipw_pct := round(100 * ow_ipw_sum / sum(ow_ipw_sum), 2), by = arm_detail]

  m_el <- m[eligible_at_T != "N"]
  el_rd <- if (uniqueN(m_el$arm_detail) == 2L) {
    rk <- m_el[, .(
      n_kept = .N,
      lo = 100 * weighted.mean(decision == "Y" | death_72h == 1L, ipw * ow),
      hi = 100 * weighted.mean(decision != "N" | death_72h == 1L, ipw * ow)
    ), by = arm_detail]
    data.table(
      sensitivity = "Exclude_Adjudicated_Ineligible_at_T (Hajek IPW*OW)",
      n_excluded_N = sum(m$eligible_at_T == "N"),
      n_doubt_U = sum(m$eligible_at_T == "U"),
      bipap_lo = round(rk[arm_detail == "BiPAP", lo], 2), bipap_hi = round(rk[arm_detail == "BiPAP", hi], 2),
      hfnc_lo  = round(rk[arm_detail == "HFNC", lo], 2),  hfnc_hi  = round(rk[arm_detail == "HFNC", hi], 2),
      rd_low_pp  = round(rk[arm_detail == "BiPAP", lo] - rk[arm_detail == "HFNC", hi], 2),
      rd_high_pp = round(rk[arm_detail == "BiPAP", hi] - rk[arm_detail == "HFNC", lo], 2)
    )
  } else data.table()

  # 3. Optional airway_intent summary (if clinicians filled optional column in r1/r2)
  intent_opt <- NULL
  if (!is.null(r1_raw) && "airway_intent" %in% names(r1_raw) && any(!is.na(r1_raw$airway_intent) & nzchar(r1_raw$airway_intent))) {
    ai <- merge(m[, .(case_id, arm_detail, decision, ipw, ow)],
                r1_raw[, .(case_id, r1_intent = airway_intent)], by = "case_id", all.x = TRUE)
    if (!is.null(r2_raw) && "airway_intent" %in% names(r2_raw)) {
      ai <- merge(ai, r2_raw[, .(case_id, r2_intent = airway_intent)], by = "case_id", all.x = TRUE)
      ai[, resolved_intent := ifelse(r1_intent == r2_intent, r1_intent, "needs_arbitration")]
      if (!is.null(t3_raw) && "airway_intent" %in% names(t3_raw)) {
        ii <- match(t3_raw$case_id, ai$case_id)
        ok_i <- !is.na(ii) & !is.na(t3_raw$airway_intent) & nzchar(t3_raw$airway_intent)
        if (any(ok_i)) ai[ii[ok_i], resolved_intent := t3_raw$airway_intent[ok_i]]
      }
    } else ai[, resolved_intent := r1_intent]
    intent_opt <- ai[decision == "Y", .(n = .N, ow_ipw_wt = round(sum(ipw * ow), 4)), by = .(arm_detail, airway_intent = resolved_intent)]
    if (nrow(intent_opt)) intent_opt[, ow_share_pct := round(100 * ow_ipw_wt / sum(ow_ipw_wt), 2), by = arm_detail]
  }

  list(zero_bounds = zb, eligibility_dist = el_tab, eligibility_rd = el_rd, airway_intent_opt = intent_opt, resolved_case_level = m)
}

# ------------------------------------------------------------------------------
# 5. Offline Zero-Dependency Strictly Blinded HTML Timeline Viewer for C1
# ------------------------------------------------------------------------------
build_offline_c1_html_viewer <- function(timeline_csv, coverage_csv, out_html) {
  tl <- fread(timeline_csv)
  cv <- fread(coverage_csv)
  setorder(cv, case_id)
  # Ensure zero leaked columns
  stopifnot(setequal(names(tl), c("case_id", "relative_sec", "window", "kind", "value")),
            all(c("case_id", "from_sec", "to_sec", "has_any") %in% names(cv)))
  # Build compact JSON payload strictly from blinded columns
  tl[, rel_hr := round(relative_sec / 3600, 2)]
  cases_list <- lapply(cv$case_id, function(cid) {
    sub <- tl[case_id == cid, .(s = relative_sec, h = rel_hr, w = window, k = kind, v = value)]
    r <- cv[case_id == cid]
    list(id = cid, from_s = r$from_sec, to_s = r$to_sec,
         from_h = round(r$from_sec / 3600, 2), to_h = round(r$to_sec / 3600, 2),
         late_na = (r$to_sec <= 72 * 3600),
         ev = sub)
  })
  names(cases_list) <- cv$case_id
  payload <- jsonlite::toJSON(cases_list, auto_unbox = TRUE, dataframe = "rows")

  html_txt <- paste0(
'<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<title>C1 Blinded Structured Timeline Viewer (Offline / Internal PhysioNet Use Only)</title>
<style>
  body { font-family: -apple-system, Segoe UI, Arial, sans-serif; margin: 0; background: #f5f7fa; color: #1e293b; }
  header { background: #0f172a; color: #fff; padding: 12px 20px; display: flex; align-items: center; gap: 16px; flex-wrap: wrap; }
  header h1 { font-size: 16px; margin: 0; font-weight: 600; }
  .badge { padding: 3px 8px; border-radius: 4px; font-size: 12px; font-weight: 600; }
  .badge-warn { background: #b45309; color: #fff; }
  .badge-na { background: #dc2626; color: #fff; }
  .badge-ok { background: #047857; color: #fff; }
  .bar { background: #fff; padding: 10px 20px; border-bottom: 1px solid #e2e8f0; display: flex; gap: 12px; align-items: center; flex-wrap: wrap; position: sticky; top: 0; z-index: 10; }
  select, input, button { padding: 6px 10px; border: 1px solid #cbd5e1; border-radius: 6px; font-size: 13px; }
  button { background: #2563eb; color: #fff; border: none; cursor: pointer; }
  button:hover { background: #1d4ed8; }
  button.sec { background: #475569; }
  .meta { padding: 10px 20px; background: #eff6ff; border-bottom: 1px solid #bfdbfe; font-size: 13px; display: flex; gap: 20px; flex-wrap: wrap; }
  .wrap { padding: 12px 20px 40px; }
  table { width: 100%; border-collapse: collapse; background: #fff; font-size: 12.5px; box-shadow: 0 1px 2px rgba(0,0,0,.05); }
  th, td { padding: 6px 10px; border-bottom: 1px solid #e2e8f0; text-align: left; }
  th { background: #f8fafc; position: sticky; top: 53px; z-index: 5; font-weight: 600; }
  tr.hl-airway { background: #fef2f2; font-weight: 600; }
  tr.hl-mode { background: #fffbeb; }
  tr.hl-icu { background: #ecfdf5; font-weight: 600; }
  tr.hl-t0 { border-top: 2px solid #2563eb; }
  .copy-btn { padding: 2px 6px; font-size: 11px; background: #e2e8f0; color: #0f172a; margin-left: 6px; }
  .copy-btn:hover { background: #cbd5e1; }
</style>
</head>
<body>
<header>
  <h1>C1 Algorithm-Blinded Timeline Viewer (n=208)</h1>
  <span class="badge badge-warn">DO NOT DISTRIBUTE — PhysioNet Internal Only | Zero Arm/Algo Labels</span>
</header>
<div class="bar">
  <button class="sec" onclick="stepCase(-1)">&larr; Prev</button>
  <select id="caseSel" onchange="render()"></select>
  <button class="sec" onclick="stepCase(1)">Next &rarr;</button>
  <label>Window:
    <select id="winSel" onchange="render()">
      <option value="ALL">All Windows (E &rarr; Discharge)</option>
      <option value="E_to_T">E_to_T (&le; 0 h)</option>
      <option value="postT_through_72h">postT_through_72h (0 to 72 h)</option>
      <option value="after72h_to_exit">after72h_to_exit (&gt; 72 h)</option>
    </select>
  </label>
  <input id="qFilter" type="text" placeholder="Filter kind/value (e.g. Intub, Bipap, Tube, Trach)..." oninput="render()" style="width:270px;">
  <label><input type="checkbox" id="keyOnly" onchange="render()"> Key airway/device/procedure/ICU rows only</label>
</div>
<div class="meta" id="metaBar"></div>
<div class="wrap">
  <table>
    <thead><tr><th style="width:155px">relative_sec (click copy)</th><th style="width:85px">rel_hr</th><th style="width:145px">window</th><th style="width:190px">kind</th><th>value</th></tr></thead>
    <tbody id="tb"></tbody>
  </table>
</div>
<script>
const DATA = ', payload, ';
const KEYS = Object.keys(DATA).sort();
const sel = document.getElementById("caseSel");
KEYS.forEach((k, i) => {
  const o = document.createElement("option");
  o.value = k; o.textContent = (i+1) + "/" + KEYS.length + " — " + k + " (" + DATA[k].to_h + "h)";
  sel.appendChild(o);
});
function stepCase(d){ const i = sel.selectedIndex + d; if(i>=0 && i<KEYS.length){ sel.selectedIndex = i; render(); } }
function copySec(s){ navigator.clipboard && navigator.clipboard.writeText(String(s)); }
function isKeyRow(r){
  const s = (r.k + " " + r.v).toLowerCase();
  return /proc|intub|trach|ett|endotrach|226732|223849|223848|227580|227579|icu_stay|bipap|cpap|high flow/.test(s);
}
function rowClass(r){
  const s = (r.k + " " + r.v).toLowerCase();
  if (/icu_stay/.test(s)) return "hl-icu";
  if (/proc|intub|trach|endotrach|ett/.test(s)) return "hl-airway";
  if (/223849|226732|227580|227579|bipap|cpap|high flow/.test(s)) return "hl-mode";
  return "";
}
function render(){
  const c = DATA[sel.value];
  const win = document.getElementById("winSel").value;
  const q = document.getElementById("qFilter").value.trim().toLowerCase();
  const ko = document.getElementById("keyOnly").checked;
  document.getElementById("metaBar").innerHTML =
    "<span><b>Case:</b> " + c.id + "</span>" +
    "<span><b>E &rarr; T:</b> " + c.from_h + " h (" + c.from_s + " s)</span>" +
    "<span><b>T &rarr; Exit:</b> " + c.to_h + " h (" + c.to_s + " s)</span>" +
    (c.late_na ? "<span class=\\"badge badge-na\\">to_sec &le; 72h &rarr; late_to_index_discharge MUST = not_applicable</span>"
               : "<span class=\\"badge badge-ok\\">to_sec &gt; 72h &rarr; score late_to_index_discharge (or not_applicable if early decision=Y)</span>");
  const rows = c.ev.filter(r => {
    if (win !== "ALL" && r.w !== win) return false;
    if (ko && !isKeyRow(r)) return false;
    if (q && !(r.k.toLowerCase().includes(q) || String(r.v).toLowerCase().includes(q))) return false;
    return true;
  });
  let html = "";
  for (const r of rows) {
    html += "<tr class=\\"" + rowClass(r) + "\\"><td><b>" + r.s + "</b><button class=\\"copy-btn\\" onclick=\\"copySec(" + r.s + ")\\">copy</button></td>" +
            "<td>" + r.h + " h</td><td>" + r.w + "</td><td>" + r.k + "</td><td>" + String(r.v).replace(/</g,"&lt;") + "</td></tr>";
  }
  document.getElementById("tb").innerHTML = html || "<tr><td colspan=5>No matching events.</td></tr>";
}
render();
</script>
</body>
</html>')
  writeLines(enc2utf8(html_txt), out_html, useBytes = TRUE)
  invisible(out_html)
}

# ------------------------------------------------------------------------------
# 6. Workspace Setup Builder (--setup-workspace)
# ------------------------------------------------------------------------------
setup_adjudication_workspace <- function() {
  for (d in c(WS_DIR, WS_R1_SEND, WS_R2_SEND, WS_DROP, WS_CONF_R3, WS_PRIV_OUT)) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }

  # Source official blinded files (never modifying originals!)
  c1_r1_src   <- file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_adjudication_form_reader1_v2.6.csv")
  c1_r2_src   <- file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_adjudication_form_reader2_v2.6.csv")
  c1_cov_src  <- file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_coverage_v2.6.csv")
  c1_tl_src   <- file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_full_timeline_long_v2.6.csv")
  c1_md_src   <- file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_blinded_airway_review_sheet_v2.6.md")
  c2_r1_src   <- file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C2_adjudication_form_reader1_v2.6.csv")
  c2_r2_src   <- file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C2_adjudication_form_reader2_v2.6.csv")
  c2_md_src   <- file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C2_blinded_intent_review_sheet_v2.6.md")
  c2_key_src  <- file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C2_SEALED_KEY_v2.6.csv")
  stopifnot(all(file.exists(c(c1_r1_src, c1_r2_src, c1_cov_src, c1_tl_src, c1_md_src, c2_r1_src, c2_r2_src, c2_md_src, c2_key_src))))

  # Build human-friendly C1 coverage reference (adds hours + late_must_be_NA flag, zero unblinding)
  cov_ref <- fread(c1_cov_src)[, .(
    case_id,
    from_sec,
    to_sec,
    from_hours = round(from_sec / 3600, 2),
    to_hours   = round(to_sec / 3600, 2),
    late_must_be_NA = (to_sec <= 72 * 3600),
    has_any
  )]

  # Build blinded C2 relative E->T hours timing reference (R2-M2: ONLY case_id + hrs_extub_to_T; ZERO arm/ID/outcome!)
  s2 <- readRDS(file.path(V26_DATA, "mimic_stage2_v26.rds"))
  d_bi <- as.data.table(s2$d_bi)
  k2 <- fread(c2_key_src)
  c2_time_ref <- merge(k2[, .(case_id, hadm_id)],
                       d_bi[, .(hadm_id, hrs_extub_to_T = round(as.numeric(difftime(T_conf, E_true, units = "hours")), 2))],
                       by = "hadm_id", sort = FALSE)[, .(case_id, hrs_extub_to_T)]
  stopifnot(nrow(c2_time_ref) == nrow(k2), !anyNA(c2_time_ref$hrs_extub_to_T),
            identical(names(c2_time_ref), c("case_id", "hrs_extub_to_T")))

  # Build blinded offline HTML viewer for C1
  tmp_html <- file.path(WS_R1_SEND, "C1_OFFLINE_TIMELINE_VIEWER.html")
  build_offline_c1_html_viewer(c1_tl_src, c1_cov_src, tmp_html)

  # Clinician Scoring Handbook (CN + EN)
  guide_lines <- c(
    "# 双医师盲态判读操作手册（C1 气道事件 + C2 治疗目的）",
    "# Dual-Physician Algorithm-Blinded Adjudication Handbook (C1 & C2)",
    "",
    "> **数据安全提示（PhysioNet DUA）**：本文件夹内所有文件均已隐去分组与算法结论，但仍属 PhysioNet 授权内部数据，严禁上传公开网盘、邮箱公网转发或作为论文公开附件。",
    "> 两位医师须**完全独立判读**，禁止提前沟通；仅在两位医师全部提交后，由研究协调人运行一键脚本自动筛出分歧病例，交由第三位仲裁医师独立裁定。",
    "",
    "---",
    "",
    "## 一、任务 C1：气道事件与暴露支持判读（`n = 208` 例）",
    "",
    "- **看什么材料**：直接用浏览器双击打开 `C1_OFFLINE_TIMELINE_VIEWER.html`（完全离线、可按窗口/关键词筛选并一键复制精确 `relative_sec`），原始全量表见 `C1_full_timeline_long.csv`，各例观察窗口见 `C1_coverage_reference.csv`。",
    "- **填哪张表**：医师 1 填 `C1_reader1_form.csv`，医师 2 填 `C1_reader2_form.csv`（请保留 `case_id` 原顺序与列名，用 Excel 保存为 CSV UTF-8）。",
    "",
    "| 字段名 | 含义 | 唯一允许取值（严格区分大小写） | 逻辑铁律（脚本自动校验） |",
    "|---|---|---|---|",
    "| `decision` | 在 `(T, T+72h]`（即 `0 < relative_sec <= 259200`）内是否发生**首次新发有创气道事件**（再插管或新发气管切开） | `Y` / `N` / `U` | 证据不足时允许填 `U`，禁止把“未见记录”直接推成确定阴性 |",
    "| `airway_second` | 若 `decision == Y`，该首次事件相对 `T = 0` 的精确秒数 | 正实数（如 `7200`）或留空 | `decision == Y` 时**必填**且须满足 `0 < airway_second <= min(to_sec, 259200)`；`decision == N/U` 时**必须留空** |",
    "| `airway_type` | 气道事件类型 | `intubation` / `new_trach` / `none` / `preexisting_trach` / `unknown` | `decision == Y` 时仅允许 `intubation` 或 `new_trach`；`decision == N/U` 时仅允许 `none` / `preexisting_trach` / `unknown` |",
    "| `late_to_index_discharge` | 在 `(T+72h, index discharge]` 期间是否发生**首次**新发有创气道事件 | `Y` / `N` / `U` / `not_applicable` | **铁律 1**：凡 `to_sec <= 259200`（见 `late_must_be_NA = TRUE`）**或** `decision == Y`，必须填 `not_applicable`；反之绝不能填 `not_applicable`。<br>**铁律 2**：`decision == U` 时**禁止**填 `Y`（只能填 `N` 或 `U`）。 |",
    "| `eligible_at_T` | 在 `T = 0` 当时是否符合入组资格（仍存活、在 ICU、此前无持续有创通气/未先发生气道事件） | `Y` / `N` / `U` | 如发现跨 `T` 持续插管、既往气切未拔管或 `T` 前已死亡，判 `N` |",
    "| `exposure_support_verified` | `T` 前后观察到的实际无创支持证据强度 | `dedicated_niv` / `icu_vent_niv` / `hfnc_device_flow` / `label_only` / `transport_or_transition` / `conflict` / `indeterminate` | 专用双水平机配对 IPAP/EPAP 选 `dedicated_niv`；ICU 呼吸机面罩+CPAP/PSV+PEEP/PSV 选 `icu_vent_niv`；高流量设备+流量选 `hfnc_device_flow`；仅设备标签无参数选 `label_only` |",
    "| `evidence` | 简短判读依据（中英文均可，不能为空） | 非空文本 | 建议注明关键时间戳或证据词；如需记录是否属计划性围操作期插管，可注明 `planned_procedural` 或 `unplanned_rescue`（也可自行新增可选列 `airway_intent`，取值 `unplanned_rescue`/`planned_procedural`/`other`/`unknown`/`not_applicable`） |",
    "",
    "---",
    "",
    "## 二、任务 C2：治疗目的判读（`n = 100` 例）",
    "",
    "- **看什么材料**：阅读 `C2_blinded_intent_review_sheet.md` 中完整脱敏的 Brief Hospital Course 文本，结合 `C2_blinded_E_to_T_timing_reference.csv` 提供的盲态拔管至确认支持间隔 `hrs_extub_to_T`（小时）辅助定位目标次支持片段。",
    "- **填哪张表**：医师 1 填 `C2_reader1_form.csv`，医师 2 填 `C2_reader2_form.csv`。",
    "",
    "| 字段名 | 含义 | 唯一允许取值 | 逻辑铁律（脚本自动校验） |",
    "|---|---|---|---|",
    "| `episode_link` | 病程文本中描述的呼吸支持是否能明确关联到本次拔管后（约 `hrs_extub_to_T` h）的**首次确认支持** | `Y` / `N` / `U` | 若住院期间有多次上机或文本仅泛泛提及“曾用 BiPAP/HFNC”而无法对应目标次，必须填 `N` 或 `U` |",
    "| `decision` | 该目标次支持的主要治疗目的 | `acute` / `routine` / `mixed` / `U` | **铁律**：凡 `episode_link != Y`，`decision` **必须填 `U`**！`acute` = 明确因新发呼吸窘迫/低氧/高碳酸血症/肺水肿抢救升级；`routine` = 明确仅因既往 OSA/睡眠打鼾/常规夜间维持；`mixed` = 急性呼吸恶化与睡眠/常规维持并存；`U` = 无法判断 |",
    "| `evidence` | 简短病程依据（中英文均可，不能为空） | 非空文本 | 摘录触发判断的关键短语与相对时间线索 |",
    "| `reason` | 可选补充说明 | 任意文本或留空 | 可用于记录疑难情况说明 |",
    "",
    "---",
    "",
    "## 三、交卷前 2 秒自检 & 完成后一键出结果",
    "",
    "1. **每位医师提交前自检（可选）**：把填好的表拖到或传给上层目录的 `PRECHECK_SINGLE_READER.bat`，立即逐行检查格式、拼写与逻辑规则。",
    "2. **收齐双医师表格后**：将两位医师完成的文件重命名为以下固定名称并放入 `03_DROP_COMPLETED_FORMS_HERE/`：",
    "   - `C1_reader1.csv`、`C1_reader2.csv`（如有仲裁再放入 `C1_reader3.csv`）",
    "   - `C2_reader1.csv`、`C2_reader2.csv`（如有仲裁再放入 `C2_reader3.csv`）",
    "3. **双击运行 `RUN_ADJUDICATION_ONE_CLICK.bat`**：",
    "   - 若两位医师存在任何字段分歧：脚本**绝不提前揭盲**，自动在 `04_AUTO_CONFLICTS_FOR_READER_3/` 生成仅含分歧病例的盲态 `C1_reader3_conflicts.csv` / `C2_reader3_conflicts.csv`，交第三位医师独立填完后改名为 `C1_reader3.csv` / `C2_reader3.csv` 放入 `03_DROP_COMPLETED_FORMS_HERE/` 再次双击即可。",
    "   - 若无分歧或仲裁完成：脚本自动调用官方 `scripts/04_adjudication_engine_v26.R` 的 `assess_adjudication()`，在 `analysis_v2.6/results/adjudication_real/` 生成可直接写入稿件的汇总表与 Markdown 报告（不含任何个体 ID 或病程原文）。"
  )

  # Populate Reader 1 & Reader 2 blinded folders (ZERO SEALED_KEY files!)
  for (rd_info in list(list(dir = WS_R1_SEND, c1 = c1_r1_src, c2 = c2_r1_src, tag = "reader1"),
                       list(dir = WS_R2_SEND, c1 = c1_r2_src, c2 = c2_r2_src, tag = "reader2"))) {
    file.copy(rd_info$c1, file.path(rd_info$dir, sprintf("C1_%s_form.csv", rd_info$tag)), overwrite = TRUE)
    file.copy(rd_info$c2, file.path(rd_info$dir, sprintf("C2_%s_form.csv", rd_info$tag)), overwrite = TRUE)
    file.copy(c1_md_src,  file.path(rd_info$dir, "C1_blinded_airway_review_sheet.md"), overwrite = TRUE)
    file.copy(c1_tl_src,  file.path(rd_info$dir, "C1_full_timeline_long.csv"), overwrite = TRUE)
    file.copy(c2_md_src,  file.path(rd_info$dir, "C2_blinded_intent_review_sheet.md"), overwrite = TRUE)
    fwrite(cov_ref,     file.path(rd_info$dir, "C1_coverage_reference.csv"), bom = TRUE)
    fwrite(c2_time_ref, file.path(rd_info$dir, "C2_blinded_E_to_T_timing_reference.csv"), bom = TRUE)
    if (rd_info$dir != WS_R1_SEND) file.copy(tmp_html, file.path(rd_info$dir, "C1_OFFLINE_TIMELINE_VIEWER.html"), overwrite = TRUE)
    writeLines(enc2utf8(guide_lines), file.path(rd_info$dir, "CLINICIAN_SCORING_GUIDE_CN_EN.md"), useBytes = TRUE)
    # Hard safety assertion: NEVER any SEALED_KEY inside SEND folders!
    stopifnot(length(list.files(rd_info$dir, pattern = "SEALED_KEY", ignore.case = TRUE)) == 0L)
  }

  # Drop folder readme
  writeLines(enc2utf8(c(
    "请将两位独立医师填写完成的 CSV 复制到此目录，并按如下固定文件名命名：",
    "  C1 任务（208例）：C1_reader1.csv 、 C1_reader2.csv （如需第三位医师仲裁，再放入 C1_reader3.csv）",
    "  C2 任务（100例）：C2_reader1.csv 、 C2_reader2.csv （如需第三位医师仲裁，再放入 C2_reader3.csv）",
    "",
    "支持只先放 C1 或只先放 C2；放好后返回上一级目录双击 RUN_ADJUDICATION_ONE_CLICK.bat 即可一键运行！"
  )), file.path(WS_DROP, "README_DROP_HERE.txt"), useBytes = TRUE)

  # Relative-path Windows one-click .bat launchers (dynamically resolved Rscript, zero hardcoded project paths!)
  rscript_bin <- normalizePath(file.path(R.home("bin"), "Rscript.exe"), winslash = "\\", mustWork = FALSE)
  bat_run <- c(
    "@echo off",
    "chcp 65001 >nul",
    "setlocal",
    sprintf("set \"RSCRIPT=%s\"", rscript_bin),
    "if not exist \"%RSCRIPT%\" set \"RSCRIPT=Rscript\"",
    "pushd \"%~dp0..\\..\"",
    "echo ========================================================================",
    "echo  v2.6 ONE-CLICK DUAL-PHYSICIAN C1/C2 ADJUDICATION RUNNER",
    "echo ========================================================================",
    "\"%RSCRIPT%\" --vanilla \"scripts\\09_run_c1_c2_adjudication_v26.R\" %*",
    "echo.",
    "popd",
    "pause"
  )
  writeLines(bat_run, file.path(WS_DIR, "RUN_ADJUDICATION_ONE_CLICK.bat"))

  bat_pre <- c(
    "@echo off",
    "chcp 65001 >nul",
    "setlocal",
    sprintf("set \"RSCRIPT=%s\"", rscript_bin),
    "if not exist \"%RSCRIPT%\" set \"RSCRIPT=Rscript\"",
    "if \"%~1\"==\"\" (",
    "  echo Usage: Drag and drop a filled C1 or C2 CSV file onto this .bat icon,",
    "  echo        OR run: PRECHECK_SINGLE_READER.bat ^<path_to_csv^> [C1^|C2]",
    "  pause",
    "  exit /b 1",
    ")",
    "set \"TASK=%~2\"",
    "if \"%TASK%\"==\"\" (",
    "  echo %~nx1 | findstr /i \"C2\" >nul && set \"TASK=C2\" || set \"TASK=C1\"",
    ")",
    "pushd \"%~dp0..\\..\"",
    "\"%RSCRIPT%\" --vanilla \"scripts\\09_run_c1_c2_adjudication_v26.R\" --precheck=\"%~1\" --task=%TASK%",
    "echo.",
    "popd",
    "pause"
  )
  writeLines(bat_pre, file.path(WS_DIR, "PRECHECK_SINGLE_READER.bat"))

  cat("Workspace ready at: internal_physionet_only/adjudication_workspace/\n")
  cat("  - 01_SEND_TO_READER_1/ (blinded C1+C2 forms, offline HTML viewer, E->T ref, CN/EN handbook; 0 SEALED_KEY)\n")
  cat("  - 02_SEND_TO_READER_2/ (identical blinded bundle for Physician 2; 0 SEALED_KEY)\n")
  cat("  - 03_DROP_COMPLETED_FORMS_HERE/\n")
  cat("  - 04_AUTO_CONFLICTS_FOR_READER_3/\n")
  cat("  - 05_PRIVATE_CASE_LEVEL_OUTPUTS/\n")
  cat("  - RUN_ADJUDICATION_ONE_CLICK.bat & PRECHECK_SINGLE_READER.bat\n")
}

# ------------------------------------------------------------------------------
# 7. Markdown Table Helper (strictly aggregate)
# ------------------------------------------------------------------------------
fmt_md_tbl <- function(dt) {
  if (is.null(dt) || nrow(dt) == 0L) return("_No rows._")
  d <- copy(as.data.table(dt))
  for (j in names(d)) {
    if (is.numeric(d[[j]])) d[, (j) := ifelse(is.na(get(j)), "NA", formatC(get(j), digits = 4, format = "fg"))]
    else d[, (j) := ifelse(is.na(get(j)), "NA", gsub("\\|", "/", as.character(get(j))))]
  }
  hdr <- paste0("| ", paste(names(d), collapse = " | "), " |")
  sep <- paste0("|", paste(rep("---", ncol(d)), collapse = "|"), "|")
  rows <- apply(d, 1L, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
  c(hdr, sep, rows)
}

# ------------------------------------------------------------------------------
# 8. Execute One-Click Dual-Physician Adjudication (C1 and/or C2)
# ------------------------------------------------------------------------------
run_one_task <- function(task, r1_path, r2_path, r3_path, out_pub_dir, out_priv_dir, conflict_dir, d_bi) {
  cat(sprintf("\n==================== TASK %s ====================\n", task))
  if (!file.exists(r1_path) || !file.exists(r2_path)) {
    cat(sprintf("[SKIP %s] Waiting for both completed files:\n  - %s (%s)\n  - %s (%s)\n",
                task, basename(r1_path), ifelse(file.exists(r1_path), "FOUND", "MISSING"),
                basename(r2_path), ifelse(file.exists(r2_path), "FOUND", "MISSING")))
    return(list(status = "SKIPPED"))
  }

  key_path <- file.path(V26_PRIV, sprintf("DO_NOT_DISTRIBUTE_%s_SEALED_KEY_v2.6.csv", task))
  cov_path <- file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_coverage_v2.6.csv")
  key_dt   <- fread(key_path)
  cov_dt   <- if (task == "C1") fread(cov_path) else NULL

  r1_dt <- clean_reader_csv(r1_path, task = task)
  r2_dt <- clean_reader_csv(r2_path, task = task)
  r3_dt <- if (file.exists(r3_path)) clean_reader_csv(r3_path, task = task) else NULL

  # Detailed pre-validation before engine call
  d1 <- diagnose_reader_form(r1_dt, task, expected_ids = key_dt$case_id, coverage = cov_dt, label = paste0(task, "_reader1"))
  d2 <- diagnose_reader_form(r2_dt, task, expected_ids = key_dt$case_id, coverage = cov_dt, label = paste0(task, "_reader2"))
  if (!d1$ok || !d2$ok) {
    cat(sprintf("[FORMAT ERROR %s] Please fix the following issues before scoring:\n", task))
    for (e in c(d1$errors, d2$errors)) cat("  * ", e, "\n", sep = "")
    return(list(status = "FORMAT_ERROR", errors = c(d1$errors, d2$errors)))
  }
  cat(sprintf("[%s] Reader 1 & Reader 2 passed 100%% of format & logic rules (%d cases).\n", task, nrow(key_dt)))

  # Check conflicts first (never release unblinded estimates if ANY required field disagrees without Reader 3)
  rg_check <- review_guard(r1_dt, r2_dt, task = task, third = NULL, coverage = cov_dt)
  if (!isTRUE(rg_check$ready) && is.null(r3_dt)) {
    c_out <- file.path(conflict_dir, sprintf("%s_reader3_conflicts.csv", task))
    c_tbl <- export_blinded_reader3_conflicts(rg_check$conflicts, task = task, out_path = c_out, coverage = cov_dt)
    cat(sprintf("[NEEDS ARBITRATION %s] %d field-level disagreements across %d cases.\n",
                task, nrow(rg_check$conflicts), nrow(c_tbl)))
    cat(sprintf("  -> Blinded Reader 3 form automatically generated:\n     %s\n", c_out))
    cat(sprintf("  -> Have Physician 3 fill ONLY those %d cases, save as '%s_reader3.csv' in 03_DROP_COMPLETED_FORMS_HERE/, and re-run.\n",
                nrow(c_tbl), task))
    return(list(status = "NEEDS_ARBITRATION", n_conflict_cases = nrow(c_tbl), conflict_file = c_out))
  }

  if (!is.null(r3_dt)) {
    exp_r3 <- unique(rg_check$conflicts$case_id)
    if (length(exp_r3) == 0L) {
      cat(sprintf("[%s] Zero disagreements between Reader 1 and Reader 2; ignoring unused Reader 3 file.\n", task))
      r3_dt <- NULL
    } else {
      d3 <- diagnose_reader_form(r3_dt, task, expected_ids = exp_r3, coverage = cov_dt, label = paste0(task, "_reader3"))
      if (!d3$ok) {
        cat(sprintf("[FORMAT ERROR %s Reader 3] Please fix:\n", task))
        for (e in d3$errors) cat("  * ", e, "\n", sep = "")
        return(list(status = "FORMAT_ERROR", errors = d3$errors))
      }
      cat(sprintf("[%s] Reader 3 arbitration passed format rules (%d conflict cases).\n", task, length(exp_r3)))
    }
  }

  # Call the OFFICIAL audited assess_adjudication() engine in 04_adjudication_engine_v26.R!
  if (task == "C1") {
    ans <- assess_adjudication(key = key_dt, reader1 = r1_dt, reader2 = r2_dt, task = "C1",
                               third = r3_dt, coverage = cov_dt, population = d_bi)
    stopifnot(isTRUE(ans$ready))
    rg_fin <- review_guard(r1_dt, r2_dt, task = "C1", third = r3_dt, coverage = cov_dt)
    extras <- compute_c1_extras(key_dt, d_bi, rg_fin$final, r1_raw = r1_dt, r2_raw = r2_dt, t3_raw = r3_dt)

    dir.create(out_pub_dir, recursive = TRUE, showWarnings = FALSE)
    dir.create(out_priv_dir, recursive = TRUE, showWarnings = FALSE)
    fwrite(ans$pre_arbitration,                   file.path(out_pub_dir, "C1_adjudication_agreement_kappa_v26.csv"))
    fwrite(ans$fields,                            file.path(out_pub_dir, "C1_adjudication_field_summary_v26.csv"))
    fwrite(ans$adjudication$sample_ipw_ow$diagnostics, file.path(out_pub_dir, "C1_adjudication_algo_diagnostics_v26.csv"))
    fwrite(ans$fixed_cohort_audit,                file.path(out_pub_dir, "C1_adjudication_fixed_cohort_rd_v26.csv"))
    fwrite(extras$zero_bounds,                    file.path(out_pub_dir, "C1_adjudication_zero_error_bounds_v26.csv"))
    fwrite(extras$eligibility_dist,               file.path(out_pub_dir, "C1_adjudication_eligibility_dist_v26.csv"))
    if (nrow(extras$eligibility_rd)) fwrite(extras$eligibility_rd, file.path(out_pub_dir, "C1_adjudication_eligibility_sensitivity_v26.csv"))
    if (!is.null(extras$airway_intent_opt) && nrow(extras$airway_intent_opt)) {
      fwrite(extras$airway_intent_opt, file.path(out_pub_dir, "C1_adjudication_airway_intent_optional_v26.csv"))
    }
    fwrite(extras$resolved_case_level, file.path(out_priv_dir, "DO_NOT_DISTRIBUTE_C1_resolved_case_level_v26.csv"))

    cat("[SCORED C1] Fixed-cohort OW RD adjustment (official 04_adjudication_engine_v26.R):\n")
    print(ans$fixed_cohort_audit)
    return(list(status = "SCORED", ans = ans, extras = extras))
  } else {
    pop_read <- d_bi[has_note_text == TRUE]
    ans <- assess_adjudication(key = key_dt, reader1 = r1_dt, reader2 = r2_dt, task = "C2",
                               third = r3_dt, population = pop_read, full_population = d_bi)
    stopifnot(isTRUE(ans$ready), !is.null(ans$intent_scenarios))
    rg_fin <- review_guard(r1_dt, r2_dt, task = "C2", third = r3_dt)
    res_cl <- merge(key_dt, rg_fin$final, by = "case_id", sort = FALSE)

    dir.create(out_pub_dir, recursive = TRUE, showWarnings = FALSE)
    dir.create(out_priv_dir, recursive = TRUE, showWarnings = FALSE)
    fwrite(ans$pre_arbitration,              file.path(out_pub_dir, "C2_adjudication_agreement_kappa_v26.csv"))
    fwrite(ans$fields,                       file.path(out_pub_dir, "C2_adjudication_field_summary_v26.csv"))
    fwrite(ans$adjudication$sample_ipw_ow$intent, file.path(out_pub_dir, "C2_adjudication_readable_frame_ow_v26.csv"))
    fwrite(ans$intent_scenarios,             file.path(out_pub_dir, "C2_adjudication_full_cohort_scenarios_v26.csv"))
    fwrite(res_cl,                           file.path(out_priv_dir, "DO_NOT_DISTRIBUTE_C2_resolved_case_level_v26.csv"))

    cat("[SCORED C2] Full-cohort two-population intent scenarios (official 04_adjudication_engine_v26.R):\n")
    print(ans$intent_scenarios)
    return(list(status = "SCORED", ans = ans, resolved_case_level = res_cl))
  }
}

write_aggregate_report <- function(res_c1, res_c2, out_md, is_synthetic = FALSE) {
  lines <- c(
    sprintf("# Dual-Physician C1 & C2 Adjudication Results Report (`v2.6`%s)", if (is_synthetic) " — SYNTHETIC DEMO ONLY" else ""),
    "",
    sprintf("- **Engine**: Official `scripts/04_adjudication_engine_v26.R` (`assess_adjudication()`), run via `scripts/09_run_c1_c2_adjudication_v26.R`."),
    sprintf("- **Timestamp**: `%s`", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    "- **DUA Safety**: Strictly aggregate tables only (zero patient/stay/hadm IDs; zero clinical note excerpts).",
    ""
  )
  if (!is.null(res_c1) && identical(res_c1$status, "SCORED")) {
    a1 <- res_c1$ans; ex1 <- res_c1$extras
    lines <- c(lines,
      "## 1. C1 Airway-Event & Exposure-Support Adjudication (`n = 208` / Target `n = 671`)",
      "",
      sprintf("- **Timing agreement on both-positive cases**: `both_positive = %d`, `median_abs_seconds = %s`.",
              a1$time$both_positive, ifelse(is.na(a1$time$median_abs_seconds), "NA", sprintf("%.1f", a1$time$median_abs_seconds))),
      "", "### 1.1 Fixed-Cohort Overlap-Weighted RD Adjustment & Finite-Population Sampling SE",
      "", fmt_md_tbl(a1$fixed_cohort_audit), "",
      "### 1.2 Algorithm Performance vs Adjudicated Airway Truth (IPW × OW Weighted)",
      "", fmt_md_tbl(a1$adjudication$sample_ipw_ow$diagnostics), "",
      "### 1.3 Pre-Arbitration Inter-Rater Agreement & Cohen's Kappa",
      "", fmt_md_tbl(a1$pre_arbitration), "",
      "### 1.4 Adjudicated Field Distributions (IPW & IPW × OW)",
      "", fmt_md_tbl(a1$fields), "",
      "### 1.5 Per-Stratum Disagreements & Exact Hypergeometric 95% Zero-Error Upper Bounds",
      "", fmt_md_tbl(ex1$zero_bounds), "",
      "### 1.6 Eligibility at `T` Breakdown & Sensitivity Excluding Adjudicated Ineligible (`R2-M1`)",
      "", fmt_md_tbl(ex1$eligibility_dist), "",
      if (nrow(ex1$eligibility_rd)) c(fmt_md_tbl(ex1$eligibility_rd), "") else character(0),
      if (!is.null(ex1$airway_intent_opt) && nrow(ex1$airway_intent_opt)) c("### 1.7 Optional Airway Intent Breakdown Among Adjudicated Positive Events", "", fmt_md_tbl(ex1$airway_intent_opt), "") else character(0)
    )
  }
  if (!is.null(res_c2) && identical(res_c2$status, "SCORED")) {
    a2 <- res_c2$ans
    lines <- c(lines,
      "## 2. C2 Treatment-Intent Adjudication (`n = 100` / Readable `461` / Full Cohort `671`)",
      "",
      "### 2.1 Two-Population Full-Cohort Coverage Bounds & First-Order Linearized Stratified-SRS SE (`AUD-04`)",
      "", fmt_md_tbl(a2$intent_scenarios), "",
      "### 2.2 Pre-Arbitration Inter-Rater Agreement & Cohen's Kappa",
      "", fmt_md_tbl(a2$pre_arbitration), "",
      "### 2.3 Adjudicated Field Distributions Within Readable Frame (`n = 461`)",
      "", fmt_md_tbl(a2$fields), ""
    )
  }
  # Assert ZERO 8-digit MIMIC IDs leaked into aggregate report!
  stopifnot(!any(grepl("\\b[123][0-9]{7}\\b", lines)))
  writeLines(enc2utf8(lines), out_md, useBytes = TRUE)
  invisible(out_md)
}

# ------------------------------------------------------------------------------
# 9. Full End-to-End Synthetic Demo Test in tempdir() (--demo-test)
# ------------------------------------------------------------------------------
run_synthetic_demo_test <- function() {
  cat("\n========================================================================\n")
  cat("SYNTHETIC END-TO-END ONE-CLICK DEMO TEST (tempdir ONLY; ZERO REAL RESULTS)\n")
  cat("========================================================================\n")
  td <- file.path(tempdir(), paste0("c1_c2_demo_", as.integer(Sys.time())))
  d_in <- file.path(td, "drop"); d_pub <- file.path(td, "pub"); d_priv <- file.path(td, "priv"); d_conf <- file.path(td, "conf")
  for (p in c(d_in, d_pub, d_priv, d_conf)) dir.create(p, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  s2 <- readRDS(file.path(V26_DATA, "mimic_stage2_v26.rds"))
  d_bi <- as.data.table(s2$d_bi)
  cov1 <- fread(file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_coverage_v2.6.csv"))
  k1   <- fread(file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_SEALED_KEY_v2.6.csv"))
  k2   <- fread(file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C2_SEALED_KEY_v2.6.csv"))

  # Build valid synthetic C1 reader1 & reader2 with 2 deliberate conflicts
  mk_c1 <- function() {
    x <- data.table(case_id = cov1$case_id)
    yes_mask <- seq_len(nrow(x)) %% 5L == 0L & cov1$to_sec > 3600
    x[, decision := ifelse(yes_mask, "Y", "N")]
    x[, evidence := "synthetic_demo_only"]
    x[, airway_second := ifelse(yes_mask, 1800, NA_real_)]
    x[, late_to_index_discharge := ifelse(cov1$to_sec <= 72 * 3600 | yes_mask, "not_applicable", "N")]
    x[, eligible_at_T := "Y"]
    x[, airway_type := ifelse(yes_mask, "intubation", "none")]
    x[, exposure_support_verified := "label_only"]
    x
  }
  c1_r1 <- mk_c1(); c1_r2 <- copy(c1_r1)
  c1_r2[1L, exposure_support_verified := "icu_vent_niv"]
  c1_r2[2L, eligible_at_T := "U"]

  # Deliberate invalid test for precheck catcher
  c1_bad <- copy(c1_r1); c1_bad[1L, late_to_index_discharge := "Y"]; c1_bad[1L, decision := "U"]; c1_bad[1L, airway_second := NA_real_]; c1_bad[1L, airway_type := "none"]
  stopifnot(!diagnose_reader_form(c1_bad, "C1", k1$case_id, cov1, "bad_test")$ok)

  # Build valid synthetic C2 reader1 & reader2 with 2 deliberate conflicts
  c2_r1 <- data.table(case_id = k2$case_id,
                      decision = rep(c("acute", "routine", "mixed", "U"), length.out = nrow(k2)),
                      evidence = "synthetic_demo_only",
                      episode_link = rep(c("Y", "Y", "Y", "N"), length.out = nrow(k2)),
                      reason = "")
  c2_r2 <- copy(c2_r1)
  c2_r2[1L, decision := "mixed"]
  c2_r2[2L, decision := "acute"]

  fwrite(c1_r1, file.path(d_in, "C1_reader1.csv"), bom = TRUE)
  fwrite(c1_r2, file.path(d_in, "C1_reader2.csv"), bom = TRUE)
  fwrite(c2_r1, file.path(d_in, "C2_reader1.csv"), bom = TRUE)
  fwrite(c2_r2, file.path(d_in, "C2_reader2.csv"), bom = TRUE)

  # Pass 1: without Reader 3 -> MUST block and emit blinded Reader 3 conflict CSVs!
  p1_c1 <- run_one_task("C1", file.path(d_in, "C1_reader1.csv"), file.path(d_in, "C1_reader2.csv"), file.path(d_in, "C1_reader3.csv"), d_pub, d_priv, d_conf, d_bi)
  p1_c2 <- run_one_task("C2", file.path(d_in, "C2_reader1.csv"), file.path(d_in, "C2_reader2.csv"), file.path(d_in, "C2_reader3.csv"), d_pub, d_priv, d_conf, d_bi)
  stopifnot(p1_c1$status == "NEEDS_ARBITRATION", p1_c1$n_conflict_cases == 2L, file.exists(p1_c1$conflict_file),
            p1_c2$status == "NEEDS_ARBITRATION", p1_c2$n_conflict_cases == 2L, file.exists(p1_c2$conflict_file))

  # Pass 2: supply Reader 3 resolutions -> MUST score both C1 (671) & C2 (461 + 671) cleanly!
  fwrite(c1_r1[1:2], file.path(d_in, "C1_reader3.csv"), bom = TRUE)
  fwrite(c2_r1[1:2], file.path(d_in, "C2_reader3.csv"), bom = TRUE)
  p2_c1 <- run_one_task("C1", file.path(d_in, "C1_reader1.csv"), file.path(d_in, "C1_reader2.csv"), file.path(d_in, "C1_reader3.csv"), d_pub, d_priv, d_conf, d_bi)
  p2_c2 <- run_one_task("C2", file.path(d_in, "C2_reader1.csv"), file.path(d_in, "C2_reader2.csv"), file.path(d_in, "C2_reader3.csv"), d_pub, d_priv, d_conf, d_bi)
  stopifnot(p2_c1$status == "SCORED", p2_c2$status == "SCORED", nrow(p2_c2$ans$intent_scenarios) == 8L)

  md_demo <- file.path(d_pub, "Adjudication_Synthetic_Demo_Report.md")
  write_aggregate_report(p2_c1, p2_c2, md_demo, is_synthetic = TRUE)
  stopifnot(file.exists(md_demo))
  cat("\nPASS: End-to-end synthetic one-click C1+C2 test succeeded (precheck -> conflict export -> Reader 3 -> assess_adjudication -> aggregate report, 0 leaked IDs). Temp cleaned.\n")
}

# ------------------------------------------------------------------------------
# 10. CLI Dispatch
# ------------------------------------------------------------------------------
cli <- commandArgs(trailingOnly = TRUE)
get_arg <- function(prefix, default = NULL) {
  hit <- grep(paste0("^", prefix, "="), cli, value = TRUE)
  if (length(hit)) sub(paste0("^", prefix, "="), "", hit[1L]) else default
}

if ("--setup-workspace" %in% cli) {
  setup_adjudication_workspace()
} else if ("--demo-test" %in% cli) {
  run_synthetic_demo_test()
} else if (any(grepl("^--precheck=", cli))) {
  p_csv <- get_arg("--precheck")
  tsk   <- toupper(get_arg("--task", "C1"))
  stopifnot(tsk %in% c("C1", "C2"))
  key_dt <- fread(file.path(V26_PRIV, sprintf("DO_NOT_DISTRIBUTE_%s_SEALED_KEY_v2.6.csv", tsk)))
  cov_dt <- if (tsk == "C1") fread(file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C1_coverage_v2.6.csv")) else NULL
  dt_in  <- clean_reader_csv(p_csv, task = tsk)
  res    <- diagnose_reader_form(dt_in, tsk, expected_ids = key_dt$case_id, coverage = cov_dt, label = basename(p_csv))
  if (res$ok) {
    cat(sprintf("[PRECHECK PASS] %s (%s, %d rows): 100%% valid and ready for dual-physician scoring!\n", basename(p_csv), tsk, nrow(dt_in)))
  } else {
    cat(sprintf("[PRECHECK FAILED] %s (%s): found %d error group(s):\n", basename(p_csv), tsk, length(res$errors)))
    for (e in res$errors) cat("  * ", e, "\n", sep = "")
    quit(status = 1L)
  }
} else {
  tsk <- toupper(get_arg("--task", "ALL"))
  stopifnot(tsk %in% c("C1", "C2", "ALL"))
  req4_c1 <- c("C1_reader1.csv", "C1_reader2.csv")
  req4_c2 <- c("C2_reader1.csv", "C2_reader2.csv")
  # 优先检测 inputs_adjudication/，其次检测工作台内的 03_DROP_COMPLETED_FORMS_HERE/
  has_in_local <- all(file.exists(file.path(ADJ_REAL_FORMS_DIR, req4_c1))) ||
                  all(file.exists(file.path(ADJ_REAL_FORMS_DIR, req4_c2)))
  has_in_ws    <- all(file.exists(file.path(WS_DROP, req4_c1))) ||
                  all(file.exists(file.path(WS_DROP, req4_c2)))
  use_drop_dir <- if (has_in_local) ADJ_REAL_FORMS_DIR else WS_DROP
  has_any_pair <- has_in_local || has_in_ws

  if (identical(ADJ_MODE, "demo") || (identical(ADJ_MODE, "auto") && !has_any_pair)) {
    cat("[正常提示] inputs_adjudication/ 中尚未放入真实的双医师判读 CSV（公开代码包依 PhysioNet DUA 默认不含个人临床判读表）。\n")
    cat("           本步正在自动完成两件事：\n")
    cat("             (1) 基于您的 MIMIC-IV 数据构建全套盲态医师判读包（outputs/analysis_v2.6/internal_physionet_only/adjudication_workspace/）；\n")
    cat("             (2) 在临时目录运行官方评分引擎端到端自检（--demo-test），验证算法与汇总代码零误差。\n\n")
    setup_adjudication_workspace()
    run_synthetic_demo_test()
  } else {
    cat(sprintf("[真实医师判读模式] 已在 %s 检测到医师完成表，正在运行官方双医师评分与仲裁流程...\n", use_drop_dir))
    s2 <- readRDS(file.path(V26_DATA, "mimic_stage2_v26.rds"))
    d_bi <- as.data.table(s2$d_bi)
    res_c1 <- if (tsk %in% c("C1", "ALL") && all(file.exists(file.path(use_drop_dir, req4_c1)))) {
      run_one_task("C1", file.path(use_drop_dir, "C1_reader1.csv"), file.path(use_drop_dir, "C1_reader2.csv"), file.path(use_drop_dir, "C1_reader3.csv"), PUB_ADJ_DIR, WS_PRIV_OUT, WS_CONF_R3, d_bi)
    } else NULL
    res_c2 <- if (tsk %in% c("C2", "ALL") && all(file.exists(file.path(use_drop_dir, req4_c2)))) {
      run_one_task("C2", file.path(use_drop_dir, "C2_reader1.csv"), file.path(use_drop_dir, "C2_reader2.csv"), file.path(use_drop_dir, "C2_reader3.csv"), PUB_ADJ_DIR, WS_PRIV_OUT, WS_CONF_R3, d_bi)
    } else NULL
    if (identical(res_c1$status, "SCORED") || identical(res_c2$status, "SCORED")) {
      out_md <- file.path(PUB_ADJ_DIR, "Adjudication_Real_Results_Report_v2.6.md")
      write_aggregate_report(res_c1, res_c2, out_md, is_synthetic = FALSE)
      saveRDS(list(timestamp = Sys.time(), C1 = res_c1, C2 = res_c2),
              file.path(WS_PRIV_OUT, "DO_NOT_DISTRIBUTE_adjudication_full_rds_v26.rds"))
      cat("\n[OK] 真实双医师评分已完成！全部汇总表已写入：\n  ", PUB_ADJ_DIR, "\n")
    } else {
      cat("\n[提示] 检测到两位医师存在少量分歧病例，系统已在上方路径导出了仅含分歧病例的盲态表。\n")
      cat("       请由第三位医师填完 C1_reader3.csv / C2_reader3.csv 并放入 inputs_adjudication/ 后再次运行 Step_09。\n")
    }
  }
}

step_done("Step_09_physician_adjudication", .t_step_start, "outputs/analysis_v2.6/results/adjudication_real/（或盲态任务包）")
