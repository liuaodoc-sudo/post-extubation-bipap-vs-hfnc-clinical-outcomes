# ==============================================================================
# Step_14_posthoc_timing_and_sensitivity_audits：终稿事后敏感性与时间窗/判读核验脚本
#
# 【复现说明】
#   - 连接数据库 : MIMIC-IV（严格只读，仅用于确认同秒参数证据与 224385/225792 拆分）
#   - 前置步骤   : Step_03 + Step_06（如本地放有真实医师判读表，另需 Step_08）
#   - 隐私保护   : 仅输出脱敏汇总 CSV，不写出任何病例 ID、自由文本、密钥或原始判读表
#   - 复现内容   :
#       1. 排除 2 例行政出院早于确认 T 的 ICU 死亡住院敏感性分析（n = 669, B = 2,000）
#       2. 早期 588 例队列按当前血气与气道定义重拟合（n = 588, B = 2,000, seed = 20261234）
#       3. 确认同秒压力/流量证据限制子集分析（n = 451, B = 2,000, seed = 20261220）及补集计数
#       4. 224385（Intubation）与 225792（Invasive Ventilation）及气管导管标签拆分（72 h & 6 h）
#       5. 主模型追加 >=2 生理异常路径指标事后核查（n = 671, B = 2,000）与 6 h 科别/路径计数
#       6. 82/671 (12.2%) 与 82/226 (36.3%) 的 10,000 次患者聚类描述性 95% 区间（seed = 670226）
#       7. 若本地存在真实医师 C1/C2 判读表与密封键：6 h 判读时间窗核验（38/169/1，固定队列 +7.08 pp）、
#          仲裁前 Y/N/U 三分类交叉表与 kappa、S7B 与主表 3 分母核对及 C2 71+5=76 拆分
#   - 预计耗时   : 约 1-2 分钟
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
step_banner("Step_14_posthoc_timing_and_sensitivity_audits",
            "终稿事后敏感性与时间窗/判读核验（n=669、n=588、n=451、224385/225792、6 h 描述区间与判读核验）",
            "outputs/analysis_v2.6/results/mimic_posthoc_*_v30.csv")

source(file.path(LIB_DIR, "00_common_v26.R"))
suppressPackageStartupMessages({
  library(data.table)
  library(DBI)
  library(RPostgres)
  library(splines)
})

V26_DATA <- file.path(V26_OUT_ROOT, "data")
V26_RES  <- file.path(V26_OUT_ROOT, "results")
OUT_SUPP <- file.path(TABLE_OUT_DIR, "02_Supp_Tables_S1_to_S8")
dir.create(V26_RES, recursive = TRUE, showWarnings = FALSE)
dir.create(OUT_SUPP, recursive = TRUE, showWarnings = FALSE)

s1 <- readRDS(file.path(V26_DATA, "mimic_stage1_v26.rds"))
s2 <- readRDS(file.path(V26_DATA, "mimic_stage2_v26.rds"))
d  <- copy(s2$d_bi)
stopifnot(identical(s1$d_bipap_primary$stay_id, d$stay_id), nrow(d) == 671L)

ess_fn <- function(w) sum(w)^2 / sum(w^2)

# Helper: refit standardized ridge OW on subset with fixed design basis across patient-clustered draws
run_subset_ow_boot <- function(dt_sub, y_mat, seed_val, B = 2000L, lam_use = 0.005) {
  A <- as.integer(dt_sub$arm_detail == "BiPAP")
  X <- build_mimic_X_v26(dt_sub, mode = "full")
  fit_idx <- function(ii) {
    a_i <- A[ii]
    p_i <- fit_ridge_logit_v2(X[ii, , drop = FALSE], a_i, lam = lam_use, support_scale = FALSE)$ps
    abs(a_i - p_i)
  }
  rd_idx <- function(ii, w) {
    a_i <- A[ii]
    100 * drop(crossprod(w * (a_i / sum(w * a_i) - (1 - a_i) / sum(w * (1 - a_i))), y_mat[ii, , drop = FALSE]))
  }
  ii_all <- seq_len(nrow(dt_sub))
  w0     <- fit_idx(ii_all)
  sm     <- max(abs(apply(X[, -1, drop = FALSE], 2, calc_smd_unw, a = A, w = w0)), na.rm = TRUE)
  pt     <- rd_idx(ii_all, w0)
  bi_pct <- 100 * drop(crossprod(w0 * A, y_mat)) / sum(w0 * A)
  hf_pct <- 100 * drop(crossprod(w0 * (1 - A), y_mat)) / sum(w0 * (1 - A))

  groups <- split(ii_all, dt_sub$subject_id)
  set.seed(seed_val)
  reps <- replicate(B, {
    ix <- unlist(groups[sample.int(length(groups), replace = TRUE)], use.names = FALSE)
    rd_idx(ix, fit_idx(ix))
  })
  if (is.null(dim(reps))) reps <- matrix(reps, nrow = 1L)
  stopifnot(all(is.finite(reps)))
  data.table(
    endpoint     = colnames(y_mat),
    n            = nrow(dt_sub),
    patients     = uniqueN(dt_sub$subject_id),
    n_bipap      = sum(A == 1L),
    n_hfnc       = sum(A == 0L),
    ess_bipap    = round(ess_fn(w0[A == 1L]), 2),
    ess_hfnc     = round(ess_fn(w0[A == 0L]), 2),
    p_cols       = ncol(X) - 1L,
    max_smd      = round(sm, 4),
    bipap_events = colSums(y_mat[A == 1L, , drop = FALSE]),
    hfnc_events  = colSums(y_mat[A == 0L, , drop = FALSE]),
    bipap_ow_pct = round(bi_pct, 2),
    hfnc_ow_pct  = round(hf_pct, 2),
    rd_pp        = round(pt, 2),
    ci_lo        = round(apply(reps, 1, quantile, probs = 0.025, names = FALSE), 2),
    ci_hi        = round(apply(reps, 1, quantile, probs = 0.975, names = FALSE), 2),
    B            = B
  )
}

# ==============================================================================
# 1. Earlier 588-hospitalization cohort using current blood-gas & airway rules
# ==============================================================================
cat("[1/7] Running earlier 588-hospitalization cohort refit (B = 2,000)...\n")
z588 <- d[in_v21_primary == TRUE]
stopifnot(nrow(z588) == 588L)
y588 <- cbind(
  six_h      = as.integer(z588$hrs_fail_prim <= 6),
  fail_72h   = as.integer(z588$fail_72h_prim),
  death_28d  = as.integer(z588$death_28d),
  paired_72h = as.numeric(z588$fail_72h_naive) - as.numeric(z588$fail_72h_prim)
)
res_588 <- run_subset_ow_boot(z588, y588, seed_val = 20261234L, B = 2000L, lam_use = 0.005)
fwrite(res_588, file.path(V26_RES, "mimic_posthoc_earlier588_cohort_v30.csv"))
print(res_588[, .(endpoint, n, n_bipap, n_hfnc, max_smd, rd_pp, ci_lo, ci_hi)])

# ==============================================================================
# 2. Descriptive 10,000 patient-clustered bootstrap CIs for 82/671 and 82/226
# ==============================================================================
cat("\n[2/7] Computing 10,000 patient-clustered bootstrap descriptive CIs for 82/671 & 82/226...\n")
grp671 <- split(seq_len(nrow(d)), d$subject_id)
f6_vec  <- as.integer(d$hrs_fail_prim <= 6)
f72_vec <- as.integer(d$fail_72h_prim)
stopifnot(sum(f6_vec) == 82L, sum(f72_vec) == 226L)
set.seed(670226L)
b10k <- replicate(10000L, {
  ix <- unlist(grp671[sample.int(length(grp671), replace = TRUE)], use.names = FALSE)
  c(abs6 = 100 * mean(f6_vec[ix]), share = 100 * sum(f6_vec[ix]) / sum(f72_vec[ix]))
})
res_desc_ci <- data.table(
  metric = c("Unweighted 6-h composite / all 671 hospitalizations",
             "Unweighted 6-h composite / 226 72-h composite events"),
  num    = c(sum(f6_vec), sum(f6_vec)),
  denom  = c(nrow(d), sum(f72_vec)),
  pct    = round(c(100 * mean(f6_vec), 100 * sum(f6_vec) / sum(f72_vec)), 2),
  ci_lo  = round(c(quantile(b10k["abs6", ], 0.025), quantile(b10k["share", ], 0.025)), 2),
  ci_hi  = round(c(quantile(b10k["abs6", ], 0.975), quantile(b10k["share", ], 0.975)), 2),
  B      = 10000L
)
fwrite(res_desc_ci, file.path(V26_RES, "mimic_posthoc_6h_descriptive_ci_v30.csv"))
print(res_desc_ci)

# ==============================================================================
# 3. Post-hoc addition of >=2 physiological criteria to primary 66-col OW model
#    + 6-h service & pathway crude counts (sum = 82)
# ==============================================================================
cat("\n[3/7] Running post-hoc >=2 physiological criteria added-column OW check & 6-h breakdowns...\n")
A671  <- as.integer(d$arm_detail == "BiPAP")
multi <- as.integer(d$n_paths >= 2L)
air6  <- as.integer(d$hrs_reint_prim <= 6)
y_mp  <- cbind(H6 = f6_vec, H72 = f72_vec)

sumset <- function(lab, idx) {
  data.table(group = lab, n = sum(idx), air6 = sum(air6[idx]), death_only6 = sum(f6_vec[idx] - air6[idx]),
             composite6 = sum(f6_vec[idx]), composite72 = sum(f72_vec[idx]),
             airway72 = sum(d$reint_prim_72h[idx]), ow_sum = round(sum(d$ow_v2[idx]), 4))
}
sub_cnts <- rbindlist(list(
  sumset("Service: Medical", d$adm_cat == "1_Medical"),
  sumset("Service: Elective Surgical", d$adm_cat == "2_Surgical_Elective"),
  sumset("Service: Non-Elective/Urgent Surgical (Proxy)", d$adm_cat == "3_Surgical_Urgent"),
  sumset("Pathways: Single pathway (1 criterion)", multi == 0L),
  sumset("Pathways: Multi-pathway (>=2 criteria)", multi == 1L),
  sumset("Earlier 588 cohort", d$in_v21_primary == TRUE),
  sumset("Newly retained 83 BiPAP hospitalizations", d$in_v21_primary == FALSE)
))
fwrite(sub_cnts, file.path(V26_RES, "mimic_posthoc_6h_subgroup_counts_v30.csv"))

X_base <- s1$ps_bipap$X[, -1, drop = FALSE]
X_plus <- cbind(1, scale(cbind(X_base, multi = multi)))
Z2 <- X_plus^2
fit_mult_vec <- function(m_vec) {
  f_w <- m_vec / sum(m_vec)
  vv  <- drop(crossprod(f_w, Z2)) - drop(crossprod(f_w, X_plus))^2
  vv[vv < 1e-12] <- 1; vv[1] <- 0
  P <- 0.005 * vv
  b <- numeric(ncol(X_plus))
  for (it in 1:60) {
    e <- plogis(drop(X_plus %*% b))
    g <- drop(crossprod(X_plus, f_w * (A671 - e))) - P * b
    if (max(abs(g)) < 1e-11) break
    H <- crossprod(X_plus, X_plus * (f_w * e * (1 - e)))
    diag(H) <- diag(H) + P
    U <- chol(H)
    b <- b + backsolve(U, forwardsolve(t(U), g))
  }
  m_vec * abs(A671 - e)
}
rd_mp_fn <- function(w) 100 * drop(crossprod(w * (A671 / sum(w * A671) - (1 - A671) / sum(w * (1 - A671))), y_mp))
w_mp0 <- fit_mult_vec(rep(1, nrow(d)))
pt_mp <- rd_mp_fn(w_mp0)
pat_id <- match(d$subject_id, sort(unique(d$subject_id)))
n_pat  <- max(pat_id)
set.seed(20261220L)
reps_mp <- replicate(2000L, rd_mp_fn(fit_mult_vec(tabulate(sample.int(n_pat, n_pat, replace = TRUE), nbins = n_pat)[pat_id])))
res_mp <- data.table(
  model     = "primary_plus_multi_pathway",
  endpoint  = c("6h_composite", "72h_composite"),
  multi_smd = round(calc_smd_unw(multi, A671, w_mp0), 4),
  ess_bipap = round(ess_fn(w_mp0[A671 == 1L]), 2),
  ess_hfnc  = round(ess_fn(w_mp0[A671 == 0L]), 2),
  rd_pp     = round(pt_mp, 2),
  ci_lo     = round(apply(reps_mp, 1, quantile, probs = 0.025, names = FALSE), 2),
  ci_hi     = round(apply(reps_mp, 1, quantile, probs = 0.975, names = FALSE), 2),
  B         = 2000L
)
fwrite(res_mp, file.path(V26_RES, "mimic_posthoc_plus_multipath_ow_v30.csv"))
print(res_mp)

# ==============================================================================
# 4 & 5. Read-only MIMIC-IV PostgreSQL checks:
#        - n = 669 excluding 2 administrative dischtime < T decedents
#        - n = 451 same-second confirmation pressure/flow evidence restriction
#        - 224385 vs 225792 vs Endotracheal tube breakdown (72 h & 6 h)
# ==============================================================================
cat("\n[4-5/7] Querying local read-only MIMIC-IV for T=0 pressure/flow tiers, dischtime<T & 224385/225792...\n")
con <- connect_pg_ro("mimic", enable_nestloop = TRUE)
on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)
stopifnot(dbGetQuery(con, "SHOW transaction_read_only")[[1L]] == "on")

hids_str <- paste(as.integer(d$hadm_id), collapse = ",")
hs  <- as.data.table(dbGetQuery(con, sprintf("SELECT hadm_id, stay_id FROM mimiciv_icu.icustays WHERE hadm_id IN (%s)", hids_str)))
adm <- as.data.table(dbGetQuery(con, sprintf("SELECT hadm_id, dischtime FROM mimiciv_hosp.admissions WHERE hadm_id IN (%s)", hids_str)))
sids_str <- paste(as.integer(hs$stay_id), collapse = ",")
pr  <- as.data.table(dbGetQuery(con, sprintf("SELECT stay_id, starttime, itemid FROM mimiciv_icu.procedureevents WHERE stay_id IN (%s) AND itemid IN (224385, 225792, 225448, 226237)", sids_str)))
ch  <- as.data.table(dbGetQuery(con, sprintf("SELECT stay_id, charttime, itemid, CASE WHEN itemid IN (226732, 223848, 223849) THEN TRIM(value) END AS val, valuenum FROM mimiciv_icu.chartevents WHERE stay_id IN (%s) AND itemid IN (226732, 220339, 223848, 223849, 224701, 227579, 227580, 223834)", sids_str)))
dbDisconnect(con)

pr <- merge(hs, pr, by = "stay_id"); setkey(pr, hadm_id)
ch <- merge(hs, ch, by = "stay_id"); setkey(ch, hadm_id)

t0_tier <- integer(nrow(d))
air_mat <- matrix(FALSE, nrow = nrow(d), ncol = 6L)
for (i in seq_len(nrow(d))) {
  hid <- d$hadm_id[i]
  T0  <- d$T_conf[i]
  end_t <- adm$dischtime[match(hid, adm$hadm_id)]
  ch_i  <- ch[J(hid), nomatch = 0L]
  pr_i  <- pr[J(hid), nomatch = 0L]
  chk_win <- function(hrs) {
    pc <- pr_i[starttime > T0 & starttime <= T0 + 3600 * hrs, itemid]
    c(224385L %in% pc, 225792L %in% pc,
      any(ch_i$charttime > T0 & ch_i$charttime <= T0 + 3600 * hrs & ch_i$itemid == 226732L & ch_i$val == "Endotracheal tube", na.rm = TRUE))
  }
  air_mat[i, ] <- c(chk_win(6), chk_win(72))
  if (is.na(end_t) || end_t <= T0) { t0_tier[i] <- 4L; next }
  co <- ch_i[charttime == T0]
  val1 <- function(it, lo, hi) {
    v <- unique(co$valuenum[co$itemid == it & !is.na(co$valuenum) & co$valuenum >= lo & co$valuenum <= hi])
    if (length(v) == 1L) v else NA_real_
  }
  txt  <- function(it) unique(co$val[co$itemid == it & !is.na(co$val) & nzchar(co$val)])
  good <- function(it, hi) any(co$itemid == it & !is.na(co$valuenum) & co$valuenum > 0 & co$valuenum <= hi)
  dev <- txt(226732L); typ <- txt(223848L); mod <- txt(223849L)
  ip  <- val1(227580L, 4, 40); ep <- val1(227579L, 2, 25); fl <- val1(223834L, 10, 80)
  if (d$arm_detail[i] == "BiPAP") {
    paired <- isTRUE(ip > ep)
    sync   <- identical(dev, "Bipap mask") && length(typ) == 1L && grepl("Dr(a|ae|ä)ger", typ, ignore.case = TRUE) &&
              identical(mod, "CPAP/PSV") && good(220339L, 30) && good(224701L, 40)
    t0_tier[i] <- if (paired) 1L else if (sync) 2L else 3L
  } else {
    t0_tier[i] <- if (!identical(dev, "High flow nasal cannula") || is.na(fl)) 3L else if (fl >= 30) 1L else 2L
  }
}
rm(pr, ch, hs, adm)
tier_tab <- table(d$arm_detail, t0_tier)
stopifnot(all(tier_tab["BiPAP", ] == c(120, 72, 165, 1)), all(tier_tab["HFNC", ] == c(196, 63, 53, 1)))

# 4a. 224385 / 225792 / ETT breakdown
proc_rows <- rbindlist(lapply(c(6L, 72L), function(w_h) {
  j <- if (w_h == 6L) 1L else 4L
  tgt <- d$hrs_reint_prim <= w_h
  if (w_h == 72L) tgt <- tgt & d$trach_72h == 0L
  grp_lbl <- ifelse(air_mat[, j], ifelse(air_mat[, j + 1L], "both_224385_and_225792", "224385_only"),
                    ifelse(air_mat[, j + 1L], "225792_only", "neither"))
  rbindlist(lapply(c("both_224385_and_225792", "224385_only", "225792_only", "neither"), function(gl) {
    ii <- tgt & grp_lbl == gl
    data.table(window_h = w_h, code_group = gl, n = sum(ii), with_ett_label = sum(ii & air_mat[, j + 2L]))
  }))
}))
stopifnot(sum(proc_rows[window_h == 72L & code_group != "neither"]$n) == 177L,
          sum(proc_rows[window_h == 6L]$n) == 77L)
fwrite(proc_rows, file.path(V26_RES, "mimic_posthoc_224385_225792_ett_v30.csv"))
print(proc_rows)

# 4b. n = 669 excluding 2 administrative dischtime < T ICU decedents
z669 <- d[t0_tier != 4L]
stopifnot(nrow(z669) == 669L)
y669 <- cbind(
  six_h      = as.integer(z669$hrs_fail_prim <= 6),
  fail_72h   = as.integer(z669$fail_72h_prim),
  paired_72h = as.numeric(z669$fail_72h_naive) - as.numeric(z669$fail_72h_prim)
)
res_669 <- run_subset_ow_boot(z669, y669, seed_val = 20261220L, B = 2000L, lam_use = 0.005)
fwrite(res_669, file.path(V26_RES, "mimic_posthoc_excl2_dischtime_669_v30.csv"))
print(res_669[, .(endpoint, n, n_bipap, n_hfnc, max_smd, rd_pp, ci_lo, ci_hi)])

# 5. n = 451 same-second confirmation pressure/flow restriction + complement summary
z451 <- d[t0_tier <= 2L]
stopifnot(nrow(z451) == 451L)
y451 <- cbind(
  six_h    = as.integer(z451$hrs_fail_prim <= 6),
  fail_72h = as.integer(z451$fail_72h_prim),
  death_28d = as.integer(z451$death_28d)
)
res_451 <- run_subset_ow_boot(z451, y451, seed_val = 20261220L, B = 2000L, lam_use = 0.005)
excl_comp <- data.table(
  arm = c("BiPAP", "HFNC"),
  excluded_n = c(sum(d$arm_detail == "BiPAP" & t0_tier > 2L), sum(d$arm_detail == "HFNC" & t0_tier > 2L)),
  excluded_6h_events = c(sum(d$arm_detail == "BiPAP" & t0_tier > 2L & f6_vec == 1L),
                         sum(d$arm_detail == "HFNC"  & t0_tier > 2L & f6_vec == 1L))
)
excl_comp[, excluded_6h_pct := round(100 * excluded_6h_events / excluded_n, 1)]
fwrite(res_451,   file.path(V26_RES, "mimic_posthoc_same_second_t0_451_v30.csv"))
fwrite(excl_comp, file.path(V26_RES, "mimic_posthoc_same_second_t0_excluded_complement_v30.csv"))
print(res_451[, .(endpoint, n, n_bipap, n_hfnc, ess_bipap, ess_hfnc, max_smd, bipap_ow_pct, hfnc_ow_pct, rd_pp, ci_lo, ci_hi)])
print(excl_comp)

# ==============================================================================
# 6 & 7. Conditional Task C1 / C2 real-adjudication timing, 3x3 kappa & denominator audit
#        (runs automatically only when local restricted C1/C2 forms + sealed keys exist)
# ==============================================================================
priv_dir <- file.path(V26_OUT_ROOT, "internal_physionet_only")
c1_key_p <- file.path(priv_dir, "DO_NOT_DISTRIBUTE_C1_SEALED_KEY_v2.6.csv")
c1_r_ps  <- file.path(ADJ_REAL_FORMS_DIR, paste0("C1_reader", 1:3, ".csv"))
if (!all(file.exists(c1_r_ps))) {
  alt_dir <- file.path(priv_dir, "adjudication_workspace", "03_DROP_COMPLETED_FORMS_HERE")
  if (all(file.exists(file.path(alt_dir, paste0("C1_reader", 1:3, ".csv"))))) {
    c1_r_ps <- file.path(alt_dir, paste0("C1_reader", 1:3, ".csv"))
  }
}

if (file.exists(c1_key_p) && all(file.exists(c1_r_ps))) {
  cat("\n[6-7/7] Real Task C1 forms detected locally — computing 6-h timing audit, 3x3 Y/N/U kappa & S7B/Table 3 denominators...\n")
  ck <- fread(c1_key_p)
  rr <- lapply(c1_r_ps, fread)
  idx_d <- match(ck$hadm_id, d$hadm_id)
  stopifnot(!anyNA(idx_d), nrow(ck) == 208L)

  # Pre-arbitration 3-category Y/N/U confusion matrices & kappa
  r1_dec <- trimws(rr[[1]]$decision[match(ck$case_id, rr[[1]]$case_id)])
  r2_dec <- trimws(rr[[2]]$decision[match(ck$case_id, rr[[2]]$case_id)])
  r3_dec <- trimws(rr[[3]]$decision[match(ck$case_id, rr[[3]]$case_id)])
  fin_dec <- ifelse(r1_dec == r2_dec, r1_dec, r3_dec)

  kap_rows <- rbindlist(lapply(c("BiPAP", "HFNC"), function(arm_g) {
    sel <- ck$arm_detail == arm_g
    tb  <- table(factor(r1_dec[sel], levels = c("Y", "N", "U")),
                 factor(r2_dec[sel], levels = c("Y", "N", "U")))
    po  <- sum(diag(tb)) / sum(tb)
    pe  <- sum(rowSums(tb) * colSums(tb)) / (sum(tb)^2)
    kap <- (po - pe) / (1 - pe)
    data.table(arm = arm_g, n = sum(tb), agree = sum(diag(tb)),
               agree_pct = round(100 * po, 2), kappa_3cat = round(kap, 4),
               Y_row = paste(tb["Y", ], collapse = ","),
               N_row = paste(tb["N", ], collapse = ","),
               U_row = paste(tb["U", ], collapse = ","))
  }))
  fwrite(kap_rows, file.path(V26_RES, "mimic_posthoc_c1_3x3_kappa_v30.csv"))
  print(kap_rows)

  # 6-hour timing audit + S7B vs Table 3 denominators
  parse_t <- function(x) suppressWarnings(as.POSIXct(trimws(as.character(x)), format = "%Y-%m-%d %H:%M:%S", tz = "UTC"))
  t_fin <- ifelse(r1_dec == r2_dec,
                  as.character(rr[[1]]$event_time[match(ck$case_id, rr[[1]]$case_id)]),
                  as.character(rr[[3]]$event_time[match(ck$case_id, rr[[3]]$case_id)]))
  hrs_adj <- as.numeric(difftime(parse_t(t_fin), d$T_conf[idx_d], units = "hours"))
  adj_6h  <- (fin_dec == "Y") & !is.na(hrs_adj) & hrs_adj > 0 & hrs_adj <= 6
  alg_6h  <- d$hrs_reint_prim[idx_d] <= 6
  samp_w  <- ck$stratum_N / ck$stratum_n
  ow_sub  <- d$ow_v2[idx_d]

  # Fixed-cohort review-adjusted 6-h composite RD
  death6_sub <- as.integer(!is.na(d$hrs_death[idx_d]) & d$hrs_death[idx_d] > 0 & d$hrs_death[idx_d] <= 6)
  comp6_alg  <- as.integer(alg_6h | death6_sub == 1L)
  comp6_adj  <- as.integer(adj_6h | death6_sub == 1L)
  ow_arm_tot <- tapply(d$ow_v2, d$arm_detail, sum)
  sgn        <- ifelse(ck$arm_detail == "BiPAP", 100, -100)
  delta_i    <- sgn * (ow_sub / ow_arm_tot[ck$arm_detail]) * (comp6_adj - comp6_alg)
  shift_6h   <- sum(samp_w * delta_i)
  alg_rd6    <- 100 * (sum(d$ow_v2[A671 == 1L] * f6_vec[A671 == 1L]) / sum(d$ow_v2[A671 == 1L]) -
                       sum(d$ow_v2[A671 == 0L] * f6_vec[A671 == 0L]) / sum(d$ow_v2[A671 == 0L]))

  denom_rows <- rbindlist(lapply(c("BiPAP", "HFNC"), function(arm_g) {
    q  <- ck$arm_detail == arm_g
    ii <- d$arm_detail == arm_g
    w_rev <- ow_sub[q] * samp_w[q]
    disc_num <- sum(w_rev[d$reint_72h_naive[idx_d][q] != (fin_dec[q] == "Y")])
    data.table(
      arm = arm_g,
      reviewed_ipw_ow_sum = round(sum(w_rev), 4),
      cohort_ow_sum       = round(sum(d$ow_v2[ii]), 4),
      discordant_num      = round(disc_num, 4),
      s7b_disag_pct       = round(100 * disc_num / sum(w_rev), 2),
      table3_comp_shift_pp = round(100 * sum(d$ow_v2[ii] * (d$fail_72h_naive[ii] - d$fail_72h_prim[ii])) / sum(d$ow_v2[ii]), 2)
    )
  }))
  c1_6h_sum <- data.table(
    both_pos_6h = sum(alg_6h & adj_6h),
    both_neg_6h = sum(!alg_6h & !adj_6h),
    alg_only_6h = sum(alg_6h & !adj_6h),
    adj_only_6h = sum(!alg_6h & adj_6h),
    algo_rd6_pp = round(alg_rd6, 2),
    adj_rd6_pp  = round(alg_rd6 + shift_6h, 2)
  )
  fwrite(c1_6h_sum,  file.path(V26_RES, "mimic_posthoc_c1_6h_timing_audit_v30.csv"))
  fwrite(denom_rows, file.path(V26_RES, "mimic_posthoc_s7b_vs_table3_denominators_v30.csv"))
  print(c1_6h_sum)
  print(denom_rows)
} else {
  cat("\n[6-7/7] Skipping real Task C1 timing/kappa audit (restricted physician forms not present in public repo; expected under PhysioNet DUA).\n")
}

# Mirror aggregate CSVs to paper_tables/02_Supp_Tables_S1_to_S8 for Excel convenience
for (fn in c(
  "mimic_posthoc_same_second_t0_451_v30.csv",
  "mimic_posthoc_plus_multipath_ow_v30.csv",
  "mimic_posthoc_earlier588_cohort_v30.csv",
  "mimic_posthoc_excl2_dischtime_669_v30.csv",
  "mimic_posthoc_224385_225792_ett_v30.csv",
  "mimic_posthoc_6h_descriptive_ci_v30.csv",
  "mimic_posthoc_6h_subgroup_counts_v30.csv"
)) {
  fp <- file.path(V26_RES, fn)
  if (file.exists(fp)) fwrite(fread(fp), file.path(OUT_SUPP, fn), bom = TRUE)
}

step_done("Step_14_posthoc_timing_and_sensitivity_audits", .t_step_start,
          "outputs/analysis_v2.6/results/mimic_posthoc_*_v30.csv")
