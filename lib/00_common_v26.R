# ==============================================================================
# 00_common_v26.R — Portable Self-Contained Common Utilities for analysis_v2.6
#
# PORTABILITY & GOVERNANCE:
#   - Root path resolved via env var RESCUE_v26_ROOT or script-relative path
#     (no hardcoded external personal directory dependencies).
#   - PostgreSQL connection uses standard env vars / ~/.pgpass or %APPDATA%/postgresql/pgpass.conf
#     and asserts SET default_transaction_read_only = on on EVERY session.
#   - Provides unified unweighted-SD SMD, wKS, L2 ridge logistic regression,
#     out-of-fold calibration diagnostics, subgroup-balanced OW, and 2-df Wald tests.
# ==============================================================================

suppressPackageStartupMessages({
  library(DBI)
  library(RPostgres)
  library(data.table)
  library(splines)
  library(jsonlite)
  library(digest)
})

resolve_V26_root <- function() {
  env_r <- Sys.getenv("RESCUE_v26_ROOT", unset = "")
  if (nzchar(env_r) && dir.exists(env_r)) return(normalizePath(env_r, winslash = "/", mustWork = FALSE))
  # Try --file= argument from Rscript
  args <- commandArgs(trailingOnly = FALSE)
  farg <- grep("^--file=", args, value = TRUE)
  if (length(farg) > 0L) {
    sp <- normalizePath(sub("^--file=", "", farg[1L]), winslash = "/", mustWork = FALSE)
    cand <- dirname(dirname(sp))
    if (basename(dirname(sp)) == "scripts") return(cand)
  }
  # Fallback to current working directory if already in analysis_v2.6
  wd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (dir.exists(file.path(wd, "scripts")) && grepl("analysis_v2\\.6$", wd)) return(wd)
  file.path(wd, "rescue_niv_hfnc_study", "analysis_v2.6")
}

V26_ROOT <- resolve_V26_root()
V26_SCR  <- { .es <- Sys.getenv("RESCUE_V26_SCR", unset = ""); if (nzchar(.es) && dir.exists(.es)) normalizePath(.es, winslash = "/", mustWork = FALSE) else file.path(V26_ROOT, "scripts") }
V26_DATA <- file.path(V26_ROOT, "data")
V26_RES  <- file.path(V26_ROOT, "results")
V26_REP  <- file.path(V26_ROOT, "reports")
V26_FIG  <- file.path(V26_ROOT, "figures")
V26_PRIV <- file.path(V26_ROOT, "internal_physionet_only")
for (d in c(V26_SCR, V26_DATA, V26_RES, V26_REP, V26_FIG, V26_PRIV)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# Self-contained strictly read-only PostgreSQL connector (env vars / pgpass.conf, zero hardcoded secrets)
connect_pg_ro <- function(db_key, enable_nestloop = TRUE) {
  db_map <- list(
    mimic = list(dbname = Sys.getenv("PGDB_MIMIC", "mimiciv"),
                 host   = Sys.getenv("PGHOST_MIMIC", Sys.getenv("PGHOST", "localhost")),
                 port   = as.integer(Sys.getenv("PGPORT_MIMIC", "5432"))),
    eicu  = list(dbname = Sys.getenv("PGDB_EICU", "eicu"),
                 host   = Sys.getenv("PGHOST_EICU", Sys.getenv("PGHOST", "localhost")),
                 port   = as.integer(Sys.getenv("PGPORT_EICU", "5434"))),
    sicdb = list(dbname = Sys.getenv("PGDB_SICDB", "sicdb"),
                 host   = Sys.getenv("PGHOST_SICDB", Sys.getenv("PGHOST", "localhost")),
                 port   = as.integer(Sys.getenv("PGPORT_SICDB", "5433")))
  )
  if (!db_key %in% names(db_map)) stop(sprintf("Unknown db_key '%s'", db_key))
  cfg <- db_map[[db_key]]
  user <- Sys.getenv("PGUSER", "postgres")
  pass <- Sys.getenv("PGPASSWORD", unset = "")
  con <- if (nzchar(pass)) {
    DBI::dbConnect(RPostgres::Postgres(), dbname = cfg$dbname, host = cfg$host, port = cfg$port, user = user, password = pass)
  } else {
    DBI::dbConnect(RPostgres::Postgres(), dbname = cfg$dbname, host = cfg$host, port = cfg$port, user = user)
  }
  DBI::dbExecute(con, "SET default_transaction_read_only = on;")
  ro_val <- DBI::dbGetQuery(con, "SHOW default_transaction_read_only;")[[1L]]
  if (!identical(ro_val, "on")) {
    try(DBI::dbDisconnect(con), silent = TRUE)
    stop(sprintf("CRITICAL: default_transaction_read_only is '%s', expected 'on'!", ro_val))
  }
  DBI::dbExecute(con, if (isTRUE(enable_nestloop)) "SET enable_nestloop = on;" else "SET enable_nestloop = off;")
  con
}

# Airway-Corroborated Invasive Mechanical Ventilation (AC-IMV) Mode Regex
# Unified across Stage 1 candidate screening (01) and Stage 2 outcome ascertainment (05).
# Modes matching this pattern are spontaneous/non-invasive pressure-support or standby modes
# (explicitly including SPONT per C02/V03 audit) that mimiciv_derived.ventilation falsely
# labels 'InvasiveVent' when delivered via BiPAP/CPAP mask or spontaneous breathing.
NON_CTRL_VENT_MODE_REGEX <- "(?i)CPAP|PSV|PPS|NIV|Standby|SPN|SPONT"

is_controlled_invasive_mode <- function(mode_vec) {
  !is.na(mode_vec) & nzchar(mode_vec) & !grepl(NON_CTRL_VENT_MODE_REGEX, mode_vec, perl = TRUE)
}

# Conventional O2 tiering & time-paired SpO2/FiO2 (MIMIC-IV, strictly on noETT rows)
NC_DEVS    <- c("Nasal cannula", "Oxymizer")
HUMID_MASK <- c("Face tent", "Aerosol-cool")
VENTI_MED  <- c("Venti mask", "Medium conc mask")
TIER2_MASK <- c("Non-rebreather", "High flow neb")

calc_seg_o2_and_sf <- function(sub_dt, is_seg2 = TRUE) {
  o2_rows <- sub_dt[itemid %in% c(226732L, 223834L, 223835L)]
  if (nrow(o2_rows) == 0L) {
    return(list(o2_sum = data.table(stay_id = integer(0)),
                sf_sum = data.table(stay_id = integer(0), sf_val = numeric(0))))
  }
  o2_ts <- o2_rows[, .(
    dev = { v <- val[itemid == 226732L & !is.na(val)]; if (length(v)) last(v) else NA_character_ },
    flw = { v <- valuenum[itemid == 223834L & valuenum >= 0 & valuenum <= 60]; if (length(v)) max(v) else NA_real_ },
    fio = { v <- valuenum[itemid == 223835L & valuenum >= 21 & valuenum <= 100]; if (length(v)) max(v) / 100 else NA_real_ }
  ), by = .(stay_id, charttime)]
  setorder(o2_ts, stay_id, charttime)
  o2_ts[, `:=`(dev_locf = dev, fio_locf = fio)]
  o2_ts[, dev_locf := {
    ans <- dev_locf; cur <- NA_character_; cur_t <- as.POSIXct(NA)
    for (i in seq_along(ans)) {
      if (!is.na(ans[i])) { cur <- ans[i]; cur_t <- charttime[i] }
      else if (!is.na(cur) && as.numeric(difftime(charttime[i], cur_t, units = "mins")) <= 120) ans[i] <- cur
    }
    ans
  }, by = stay_id]
  o2_ts[, fio_locf := {
    ans <- fio_locf; cur <- NA_real_; cur_t <- as.POSIXct(NA)
    for (i in seq_along(ans)) {
      if (!is.na(ans[i])) { cur <- ans[i]; cur_t <- charttime[i] }
      else if (!is.na(cur) && as.numeric(difftime(charttime[i], cur_t, units = "mins")) <= 120) ans[i] <- cur
    }
    ans
  }, by = stay_id]
  o2_ts[, tier_ts := fifelse(!is.na(dev) & dev %in% TIER2_MASK, 3L,
                     fifelse(!is.na(dev) & (dev %in% VENTI_MED | (dev %in% HUMID_MASK & (is.na(fio_locf) | fio_locf > 0.28))), 2L,
                     fifelse((!is.na(dev) & (dev %in% NC_DEVS | (dev %in% HUMID_MASK & !is.na(fio_locf) & fio_locf <= 0.28))) |
                             (is.na(dev) & !is.na(flw) & flw > 0), 1L,
                     fifelse(!is.na(dev) & dev == "None" & (is.na(flw) | flw == 0), 0L, NA_integer_))))]
  o2_ts[, fi_cmp := fifelse(!is.na(fio), fio,
                    fifelse(!is.na(dev_locf) & dev_locf == "None", 0.21,
                    fifelse((is.na(dev_locf) | dev_locf %in% NC_DEVS) & !is.na(flw) & flw <= 6, 0.21 + 0.03 * flw, NA_real_)))]
  o2_sum <- o2_ts[, .(
    dev_last      = { v <- dev[!is.na(dev)]; if (length(v)) last(v) else NA_character_ },
    tier_last     = { v <- tier_ts[!is.na(tier_ts)]; if (length(v)) last(v) else NA_integer_ },
    tier_max      = { v <- tier_ts[!is.na(tier_ts)]; if (length(v)) max(v) else NA_integer_ },
    any_elev_mask = any(!is.na(tier_ts) & tier_ts >= 2L),
    o2_last       = { v <- flw[!is.na(flw)]; if (length(v)) last(v) else NA_real_ },
    o2_max        = { v <- flw[!is.na(flw)]; if (length(v)) max(v) else NA_real_ },
    fi_last       = { v <- fio[!is.na(fio)]; if (length(v)) last(v) else NA_real_ },
    fi_max        = { v <- fio[!is.na(fio)]; if (length(v)) max(v) else NA_real_ },
    t_o2_high     = { t <- charttime[(!is.na(tier_ts) & tier_ts >= 2L) | (!is.na(flw) & flw >= 4) | (!is.na(fio) & fio >= 0.35)]; if (length(t)) min(t) else as.POSIXct(NA) }
  ), by = stay_id]
  fi_valid <- o2_ts[!is.na(fi_cmp), .(stay_id, o2_t = charttime, fi_cmp)]
  sp_rows  <- sub_dt[itemid == 220277L & !is.na(valuenum) & valuenum >= 40 & valuenum <= 97,
                     .(sp = min(valuenum)), by = .(stay_id, sp_t = charttime)]
  if (nrow(fi_valid) == 0L || nrow(sp_rows) == 0L) {
    sf_sum <- data.table(stay_id = integer(0), sf_val = numeric(0))
  } else {
    setkey(fi_valid, stay_id, o2_t); setkey(sp_rows, stay_id, sp_t)
    paired <- fi_valid[sp_rows, roll = 120 * 60][!is.na(fi_cmp)]
    paired[, sf := sp / fi_cmp]
    sf_sum <- if (is_seg2) paired[, .(sf_val = last(sf)), by = stay_id] else paired[, .(sf_val = min(sf)), by = stay_id]
  }
  list(o2_sum = o2_sum, sf_sum = sf_sum)
}

# UNIFIED unweighted pooled-SD Standardized Mean Difference (Austin 2009 / Li et al. 2018)
# R3-m2 guard: when pooled SD is 0, return 0 ONLY if weighted means match; otherwise return NA_real_ (unestimable separation).
calc_smd_unw <- function(x, a, w = rep(1.0, length(x))) {
  ok <- !is.na(x) & !is.na(a) & !is.na(w) & w > 0
  x1 <- as.numeric(x[ok & a == 1L]); w1 <- as.numeric(w[ok & a == 1L])
  x0 <- as.numeric(x[ok & a == 0L]); w0 <- as.numeric(w[ok & a == 0L])
  if (length(x1) < 2L || length(x0) < 2L) return(NA_real_)
  sp <- sqrt(0.5 * (var(x1) + var(x0)))
  diff_m <- weighted.mean(x1, w1) - weighted.mean(x0, w0)
  if (!is.finite(sp) || sp < 1e-12) return(if (abs(diff_m) < 1e-12) 0.0 else NA_real_)
  diff_m / sp
}

# Weighted two-sample Kolmogorov-Smirnov statistic (wKS)
calc_wks <- function(x, a, w) {
  ok <- !is.na(x) & !is.na(a) & !is.na(w) & w > 0
  if (sum(ok & a == 1L) < 2L || sum(ok & a == 0L) < 2L) return(NA_real_)
  xs <- sort(unique(as.numeric(x[ok])))
  x1 <- as.numeric(x[ok & a == 1L]); w1 <- as.numeric(w[ok & a == 1L]); w1 <- w1 / sum(w1)
  x0 <- as.numeric(x[ok & a == 0L]); w0 <- as.numeric(w[ok & a == 0L]); w0 <- w0 / sum(w0)
  max(vapply(xs, function(v) abs(sum(w1[x1 <= v]) - sum(w0[x0 <= v])), numeric(1L)))
}

# Weighted quantile
w_quantile <- function(x, w, probs = c(0.25, 0.5, 0.75)) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (!any(ok)) return(rep(NA_real_, length(probs)))
  xv <- as.numeric(x[ok]); wv <- as.numeric(w[ok])
  ord <- order(xv); xv <- xv[ord]; wv <- wv[ord]
  cw <- cumsum(wv) / sum(wv)
  vapply(probs, function(p) xv[which(cw >= p)[1L]], numeric(1L))
}

fmt_med_iqr <- function(x, digits = 1L) {
  x <- x[!is.na(x)]
  if (length(x) == 0L) return("NA")
  qs <- quantile(x, c(0.5, 0.25, 0.75), names = FALSE)
  sprintf(paste0("%.", digits, "f [%.", digits, "f, %.", digits, "f]"), qs[1], qs[2], qs[3])
}

fmt_w_med_iqr <- function(x, w, digits = 1L) {
  qs <- w_quantile(x, w, c(0.5, 0.25, 0.75))
  if (any(is.na(qs))) return("NA")
  sprintf(paste0("%.", digits, "f [%.", digits, "f, %.", digits, "f]"), qs[1], qs[2], qs[3])
}

fmt_n_pct <- function(x_bin) {
  ok <- !is.na(x_bin)
  if (!any(ok)) return("0 (0.0%)")
  n1 <- sum(x_bin[ok] == 1L | x_bin[ok] == TRUE)
  sprintf("%d (%.1f%%)", n1, 100 * n1 / sum(ok))
}

fmt_w_pct <- function(x_bin, w) {
  ok <- !is.na(x_bin) & !is.na(w) & w > 0
  if (!any(ok)) return("NA")
  sprintf("%.1f%%", 100 * weighted.mean(as.numeric(x_bin[ok]), w[ok]))
}

# Disciplined L2-penalized ridge logistic regression with backtracking Newton-Raphson
fit_ridge_logit_v2 <- function(X, y, lam = 0.005, support_scale = FALSE) {
  n <- nrow(X); p <- ncol(X)
  X_sub <- X[, -1, drop = FALSE]
  mu <- colMeans(X_sub)
  sdv <- sqrt(colMeans(sweep(X_sub, 2, mu, "-")^2))
  sdv[sdv < 1e-12] <- 1.0
  Z <- cbind(1.0, sweep(sweep(X_sub, 2, mu, "-"), 2, sdv, "/"))
  if (isTRUE(support_scale)) {
    sf <- pmax(apply(X_sub, 2, function(col) mean(abs(col) > 1e-12)), 0.15)
    pen <- c(0.0, lam * sf)
  } else {
    pen <- c(0.0, rep(lam, p - 1L))
  }
  obj_fn <- function(b) {
    eta <- as.vector(Z %*% b)
    mean(pmax(eta, 0) - y * eta + log1p(exp(-abs(eta)))) + 0.5 * sum(pen * (b^2))
  }
  beta <- rep(0.0, p)
  beta[1L] <- qlogis(pmin(pmax(mean(y), 1e-4), 1 - 1e-4))
  cur_obj <- obj_fn(beta)
  for (it in 1:150) {
    eta <- as.vector(Z %*% beta)
    pr  <- plogis(pmin(pmax(eta, -30), 30))
    wv  <- pmax(pr * (1 - pr), 1e-10)
    grad <- as.vector(crossprod(Z, pr - y)) / n + pen * beta
    if (max(abs(grad)) < 1e-9) break
    H <- crossprod(Z, Z * wv) / n + diag(pen, p)
    step <- solve(H, grad)
    al <- 1.0
    for (ls in 1:15) {
      cb <- beta - al * step
      co <- obj_fn(cb)
      if (is.finite(co) && co <= cur_obj + 1e-12) { beta <- cb; cur_obj <- co; break }
      al <- al * 0.5
    }
    if (max(abs(al * step)) < 1e-10) break
  }
  ps <- as.vector(plogis(Z %*% beta))
  list(ps = ps, beta = beta, col_names = colnames(X),
       mu = c(0.0, mu), sd = c(1.0, sdv), pen = pen, p_non_int = p - 1L, lam = lam)
}

predict_ridge_logit_v2 <- function(f_obj, Xn) {
  Xs <- Xn[, -1, drop = FALSE]
  Z  <- cbind(1.0, sweep(sweep(Xs, 2, f_obj$mu[-1], "-"), 2, f_obj$sd[-1], "/"))
  as.vector(plogis(Z %*% f_obj$beta))
}

# Patient-clustered 5-fold out-of-fold calibration diagnostics (Brier score, AUC, calibration slope & intercept)
# If cluster_id is supplied, splits strictly at patient (subject_id) level so no patient spans train & test folds.
# If dt_in + x_mode are supplied, fits ALL imputation/centering/splines strictly inside each training fold!
cv_calib_ridge <- function(X = NULL, y, lam = 0.05, K = 5L, seed = 20261299L,
                           cluster_id = NULL, dt_in = NULL, x_mode = "full") {
  set.seed(seed)
  n <- length(y)
  if (!is.null(cluster_id)) {
    u_cl <- unique(cluster_id)
    cl_folds <- sample(rep(seq_len(K), length.out = length(u_cl)))
    folds <- cl_folds[match(cluster_id, u_cl)]
  } else {
    folds <- sample(rep(seq_len(K), length.out = n))
  }
  oof <- rep(NA_real_, n)
  for (k in seq_len(K)) {
    tr <- which(folds != k); te <- which(folds == k)
    if (length(unique(y[tr])) < 2L) { oof[te] <- mean(y[tr]); next }
    if (!is.null(dt_in)) {
      fx_tr <- fit_mimic_X_transform_v26(dt_in[tr], mode = x_mode)
      X_tr  <- fx_tr$X
      X_te  <- apply_mimic_X_transform_v26(fx_tr, dt_in[te])
      ft <- fit_ridge_logit_v2(X_tr, y[tr], lam = lam)
      oof[te] <- predict_ridge_logit_v2(ft, X_te)
    } else {
      ft <- fit_ridge_logit_v2(X[tr, , drop = FALSE], y[tr], lam = lam)
      oof[te] <- predict_ridge_logit_v2(ft, X[te, , drop = FALSE])
    }
  }
  oof_c <- pmin(pmax(oof, 1e-5), 1 - 1e-5)
  brier <- mean((y - oof)^2)
  r1 <- oof[y == 1]; r0 <- oof[y == 0]
  auc <- if (length(r1) > 0L && length(r0) > 0L) {
    rk <- rank(c(r1, r0))
    (sum(rk[seq_along(r1)]) - length(r1) * (length(r1) + 1) / 2) / (length(r1) * length(r0))
  } else NA_real_
  cf <- tryCatch(coef(glm(y ~ qlogis(oof_c), family = binomial())), error = function(e) c(NA_real_, NA_real_))
  list(n = n, events = sum(y == 1), lam = lam,
       clustered = !is.null(cluster_id), in_fold_preproc = !is.null(dt_in),
       brier = round(brier, 4), auc = round(auc, 3),
       cal_intercept = round(unname(cf[1]), 3), cal_slope = round(unname(cf[2]), 3))
}

# VanderWeele & Ding (2017) E-value for RR (point, CI limit, and optional shifted null target rr_null)
calc_evalue <- function(rr_pt, rr_lo, rr_hi) {
  ev_fn <- function(r) {
    if (!is.finite(r) || r <= 0) return(NA_real_)
    rr_ge1 <- if (r < 1) 1 / r else r
    rr_ge1 + sqrt(rr_ge1 * (rr_ge1 - 1))
  }
  ev_pt <- ev_fn(rr_pt)
  ev_ci <- if (is.finite(rr_lo) && is.finite(rr_hi) && rr_lo <= 1.0 && rr_hi >= 1.0) 1.0 else ev_fn(if (rr_pt >= 1) rr_lo else rr_hi)
  # Also compute E-value needed to shift CI lower bound across 1.0 (if null included) or point to RR=0.85
  ev_shift_to_sig_harm <- if (is.finite(rr_lo) && rr_lo < 1.0) ev_fn(1.0 / rr_lo) else 1.0
  ev_shift_to_rr085    <- if (is.finite(rr_pt) && rr_pt > 0.85) ev_fn(rr_pt / 0.85) else 1.0
  list(ev_point = round(ev_pt, 2), ev_ci = round(ev_ci, 2),
       ev_to_cross_sig_harm = round(ev_shift_to_sig_harm, 2),
       ev_to_rr085_benefit  = round(ev_shift_to_rr085, 2))
}

# Unified MIMIC-IV design matrix builder supporting:
#   - mode="full": exact v2.0 66-col specification
#   - mode="parsimonious": <= 24 core clinical covariates for small sensitivity subsets (p / min_arm <= 0.25!)
#   - mode="spline_wks": full + natural cubic splines on high-wKS vars (sf_init_last, fi3_max, ph_art) + E_src + multi_path_ge2
build_mimic_X_v26 <- function(dt_in, mode = c("full", "parsimonious", "spline_wks"),
                              add_cxr = FALSE, add_cxr_miss = FALSE,
                              add_miss_ind = FALSE,
                              subgrp_interact = NULL) {
  mode <- match.arg(mode)
  d <- copy(dt_in)
  d[, log_imv_h := log1p(dur_h)]
  d[, gcs_f := factor(gcs_cat, levels = c("1_GCS_15", "2_GCS_13_14", "3_GCS_8_12", "4_Unrecorded"))]
  d[, sf_c      := fifelse(!is.na(sf_pre_min), sf_pre_min - mean(sf_pre_min, na.rm = TRUE), 0.0)]
  d[, sf_low    := fifelse(!is.na(sf_pre_min), pmax(0, 260 - sf_pre_min), 0.0)]
  d[, sf_s2_m   := as.integer(is.na(sf_init_last))]
  d[, sf_s2_c   := fifelse(!is.na(sf_init_last), sf_init_last - mean(sf_init_last, na.rm = TRUE), 0.0)]
  d[, fi3_m     := as.integer(is.na(fi3_max))]
  d[, fi3_c     := fifelse(!is.na(fi3_max), fi3_max - mean(fi3_max, na.rm = TRUE), 0.0)]
  d[, fi3_hi    := fifelse(!is.na(fi3_max), pmax(0, fi3_max - 0.40), 0.0)]
  d[, pf_m      := as.integer(is.na(pf_art))]
  d[, pf_c      := fifelse(!is.na(pf_art), log(pmin(pmax(pf_art, 40), 600)) - mean(log(pmin(pmax(pf_art, 40), 600)), na.rm = TRUE), 0.0)]
  d[, pco2_c    := fifelse(!is.na(pco2_art), pco2_art - mean(pco2_art, na.rm = TRUE), 0.0)]
  d[, pco2_hi45 := fifelse(!is.na(pco2_art), pmax(0, pco2_art - 45), 0.0)]
  d[, pco2_hi55 := fifelse(!is.na(pco2_art), pmax(0, pco2_art - 55), 0.0)]
  d[, ph_c      := fifelse(!is.na(ph_art), ph_art - mean(ph_art, na.rm = TRUE), 0.0)]
  d[, ph_low    := fifelse(!is.na(ph_art), pmax(0, 7.35 - ph_art), 0.0)]
  d[, hco3_c    := fifelse(!is.na(hco3_pre), hco3_pre - mean(hco3_pre, na.rm = TRUE), 0.0)]
  d[, lac_m     := as.integer(is.na(lac_pre))]
  d[, lac_c     := fifelse(!is.na(lac_pre), log1p(lac_pre) - mean(log1p(lac_pre), na.rm = TRUE), 0.0)]
  d[, bmi_m     := as.integer(is.na(bmi))]
  # Capture baseline missingness indicators BEFORE median imputation (for S12_Add_Missingness_Indicators)
  d[, `:=`(
    miss_s2_o2_last   = as.integer(is.na(s2_o2_last)),
    miss_wbc_pre      = as.integer(is.na(wbc_pre)),
    miss_cr_pre       = as.integer(is.na(cr_pre)),
    miss_hb_pre       = as.integer(is.na(hb_pre)),
    miss_spo2_pre_min = as.integer(is.na(spo2_pre_min))
  )]
  for (cc in c("bmi", "rr_init_last", "rr_pre_max", "spo2_init_last", "spo2_pre_min",
               "hr_pre_max", "map_min", "cr_pre", "hb_pre", "temp_pre_max", "wbc_pre")) {
    mv <- median(d[[cc]], na.rm = TRUE); d[is.na(get(cc)), (cc) := mv]
  }
  d[, log_wbc := log1p(wbc_pre)]
  d[, is_surg_bin := as.integer(adm_cat != "1_Medical")]
  d[, is_1B := as.integer(E_src == "1B_ETT_to_NonETT_Transition")]
  d[, multi_path := as.integer(n_paths >= 2L)]

  if (mode == "parsimonious") {
    # Compact <=25-col core confounder set ensuring p / min_arm <= 0.25 in subsets down to n_min ~ 100
    terms <- c("age", "male", "bmi",
               if (uniqueN(d$adm_cat) > 1L) "factor(adm_cat)",
               if (uniqueN(d$anchor_year_group) > 1L) "as.integer(anchor_year_group == '2020 - 2022')",
               "log_imv_h", "hrs_E_to_C",
               if (uniqueN(d$is_night_C) > 1L) "is_night_C",
               "prior_copd", "prior_chf", "prior_osa",
               "rr_pre_max", "spo2_pre_min", "s3_mask",
               "sf_c", "fi3_m", "fi3_c",
               if (uniqueN(d$co2_3cat) > 1L) "factor(co2_3cat)",
               "pco2_c", "ph_c", "sofa_preC", "vaso_preC", "log_wbc")
  } else {
    terms <- c("age", "I(age^2)", "male", "bmi", "bmi_m",
               if (uniqueN(d$adm_cat) > 1L) "factor(adm_cat)",
               if (uniqueN(d$unit_cat) > 1L) "factor(unit_cat)",
               if (uniqueN(d$anchor_year_group) > 1L) "factor(anchor_year_group)",
               "log_imv_h", "ns(hrs_E_to_C, df = 3)",
               if (uniqueN(d$is_night_C) > 1L) "is_night_C",
               "has_prior_hosp", "prior_copd", "prior_chf", "prior_osa", "prior_chr_niv",
               "s2_elev", "sf_s2_m", "sf_s2_c", "rr_init_last", "rr_pre_max", "spo2_init_last", "spo2_pre_min",
               if (uniqueN(d$near2h_abn) > 1L) "near2h_abn",
               "s3_mask", if (uniqueN(d$sf_cat) > 1L) "factor(sf_cat)",
               "sf_c", "sf_low", "fi3_m", "fi3_c", "fi3_hi", "pf_m", "pf_c",
               if (uniqueN(d$co2_3cat) > 1L) "factor(co2_3cat)",
               if (uniqueN(d$c3c_acid) > 1L) "as.integer(c3c_acid)",
               "pco2_c", "pco2_hi45", "pco2_hi55", "ph_c", "ph_low", "hco3_c",
               "sofa_preC", if (uniqueN(d$gcs_f) > 1L) "gcs_f",
               "hr_pre_max", "map_min", "vaso_preC", "temp_pre_max", "log_wbc", "cr_pre", "hb_pre",
               "lac_m", "lac_c", if (uniqueN(d$code_cat) > 1L) "factor(code_cat)")
    if (mode == "spline_wks") {
      # Add non-linear higher-order moments on the 3 wKS > 0.10 variables + E_src + multi_path_ge2
      d[, `:=`(sf_s2_sq = sf_s2_c^2, sf_s2_cu = sf_s2_c^3,
               fi3_sq   = fi3_c^2,   fi3_cu   = fi3_c^3,
               ph_sq    = ph_c^2,    ph_cu    = ph_c^3)]
      terms <- c(terms, "sf_s2_sq", "sf_s2_cu", "fi3_sq", "fi3_cu", "ph_sq", "ph_cu",
                 if (uniqueN(d$is_1B) > 1L) "is_1B",
                 if (uniqueN(d$multi_path) > 1L) "multi_path")
    }
  }
  if (isTRUE(add_cxr)) {
    terms <- c(terms, "as.integer(cxr_edema)", "as.integer(cxr_effusion)", "as.integer(cxr_atelectasis)", "as.integer(cxr_pna_opac)")
  }
  if (isTRUE(add_cxr_miss)) {
    terms <- c(terms, "as.integer(has_preC_cxr)")
  }
  if (isTRUE(add_miss_ind)) {
    for (mc in c("miss_s2_o2_last", "miss_wbc_pre", "miss_cr_pre", "miss_hb_pre", "miss_spo2_pre_min")) {
      if (uniqueN(d[[mc]]) > 1L) terms <- c(terms, mc)
    }
  }
  # Subgroup-Balanced Overlap Weighting interactions (Yang, Lorenzi, Papadogeorgou, Wojdyla, Li & Thomas 2021)
  # Interacts subgroup factor with core clinical confounders so OW achieves within-subgroup balance!
  if (!is.null(subgrp_interact) && subgrp_interact %in% names(d) && uniqueN(d[[subgrp_interact]]) > 1L) {
    sg_f <- paste0("factor(", subgrp_interact, ")")
    core_int <- c("age", "male", "log_imv_h", "hrs_E_to_C", "rr_pre_max", "spo2_pre_min",
                  "sf_c", "fi3_c", "pco2_c", "ph_c", "sofa_preC", "hr_pre_max", "map_min",
                  "vaso_preC", "log_wbc", "cr_pre", "hb_pre")
    if (subgrp_interact != "adm_cat" && subgrp_interact != "adm_bin") core_int <- c(core_int, "is_surg_bin")
    terms <- c(terms, paste0(sg_f, ":", core_int))
  }
  fml <- as.formula(paste("~", paste(terms, collapse = " + ")))
  X <- model.matrix(fml, data = d)
  q <- qr(X, tol = 1e-7)
  X[, q$pivot[seq_len(q$rank)], drop = FALSE]
}

# Frozen design-matrix transformer: learns exact training medians, means, factor levels,
# natural spline knots, and QR column subset on train_dt, and applies them verbatim to new_dt
# (used for C07 exact primary-model CPAP ATO support AND R1-m4/R3-m2 in-fold CV preprocessing!).
fit_mimic_X_transform_v26 <- function(train_dt, mode = "full") {
  d <- copy(train_dt)
  d[, log_imv_h := log1p(dur_h)]
  d[, gcs_f := factor(gcs_cat, levels = c("1_GCS_15", "2_GCS_13_14", "3_GCS_8_12", "4_Unrecorded"))]
  means <- list(
    sf_pre_min   = mean(d$sf_pre_min, na.rm = TRUE),
    sf_init_last = mean(d$sf_init_last, na.rm = TRUE),
    fi3_max      = mean(d$fi3_max, na.rm = TRUE),
    log_pf       = mean(log(pmin(pmax(d$pf_art, 40), 600)), na.rm = TRUE),
    pco2_art     = mean(d$pco2_art, na.rm = TRUE),
    ph_art       = mean(d$ph_art, na.rm = TRUE),
    hco3_pre     = mean(d$hco3_pre, na.rm = TRUE),
    log_lac      = mean(log1p(d$lac_pre), na.rm = TRUE)
  )
  imp_cols <- c("bmi", "rr_init_last", "rr_pre_max", "spo2_init_last", "spo2_pre_min",
                "hr_pre_max", "map_min", "cr_pre", "hb_pre", "temp_pre_max", "wbc_pre")
  meds <- vapply(imp_cols, function(cc) median(d[[cc]], na.rm = TRUE), numeric(1L))
  ns_hrs <- splines::ns(d$hrs_E_to_C, df = 3L)
  fac_cols <- c("adm_cat", "unit_cat", "anchor_year_group", "sf_cat", "co2_3cat", "code_cat")
  fac_lvls <- lapply(fac_cols, function(fc) sort(unique(as.character(d[[fc]][!is.na(d[[fc]])]))))
  names(fac_lvls) <- fac_cols

  prep <- function(dt_raw) {
    u <- copy(dt_raw)
    u[, log_imv_h := log1p(dur_h)]
    u[, gcs_f     := factor(gcs_cat, levels = c("1_GCS_15", "2_GCS_13_14", "3_GCS_8_12", "4_Unrecorded"))]
    u[, sf_c      := fifelse(!is.na(sf_pre_min), sf_pre_min - means$sf_pre_min, 0.0)]
    u[, sf_low    := fifelse(!is.na(sf_pre_min), pmax(0, 260 - sf_pre_min), 0.0)]
    u[, sf_s2_m   := as.integer(is.na(sf_init_last))]
    u[, sf_s2_c   := fifelse(!is.na(sf_init_last), sf_init_last - means$sf_init_last, 0.0)]
    u[, fi3_m     := as.integer(is.na(fi3_max))]
    u[, fi3_c     := fifelse(!is.na(fi3_max), fi3_max - means$fi3_max, 0.0)]
    u[, fi3_hi    := fifelse(!is.na(fi3_max), pmax(0, fi3_max - 0.40), 0.0)]
    u[, pf_m      := as.integer(is.na(pf_art))]
    u[, pf_c      := fifelse(!is.na(pf_art), log(pmin(pmax(pf_art, 40), 600)) - means$log_pf, 0.0)]
    u[, pco2_c    := fifelse(!is.na(pco2_art), pco2_art - means$pco2_art, 0.0)]
    u[, pco2_hi45 := fifelse(!is.na(pco2_art), pmax(0, pco2_art - 45), 0.0)]
    u[, pco2_hi55 := fifelse(!is.na(pco2_art), pmax(0, pco2_art - 55), 0.0)]
    u[, ph_c      := fifelse(!is.na(ph_art), ph_art - means$ph_art, 0.0)]
    u[, ph_low    := fifelse(!is.na(ph_art), pmax(0, 7.35 - ph_art), 0.0)]
    u[, hco3_c    := fifelse(!is.na(hco3_pre), hco3_pre - means$hco3_pre, 0.0)]
    u[, lac_m     := as.integer(is.na(lac_pre))]
    u[, lac_c     := fifelse(!is.na(lac_pre), log1p(lac_pre) - means$log_lac, 0.0)]
    u[, bmi_m     := as.integer(is.na(bmi))]
    for (cc in imp_cols) u[is.na(get(cc)), (cc) := meds[[cc]]]
    u[, log_wbc := log1p(wbc_pre)]
    B <- predict(ns_hrs, u$hrs_E_to_C)
    u[, `:=`(ns_hrs1 = B[, 1L], ns_hrs2 = B[, 2L], ns_hrs3 = B[, 3L])]
    for (fc in fac_cols) {
      lv <- fac_lvls[[fc]]
      vv <- as.character(u[[fc]])
      vv[is.na(vv) | !vv %in% lv] <- lv[1L]
      u[, (fc) := factor(vv, levels = lv)]
    }
    u[, c3c_int := as.integer(c3c_acid)]
    u
  }
  ut <- prep(train_dt)
  terms <- c("age", "I(age^2)", "male", "bmi", "bmi_m",
             if (length(fac_lvls$adm_cat) > 1L) "adm_cat",
             if (length(fac_lvls$unit_cat) > 1L) "unit_cat",
             if (length(fac_lvls$anchor_year_group) > 1L) "anchor_year_group",
             "log_imv_h", "ns_hrs1", "ns_hrs2", "ns_hrs3",
             if (uniqueN(ut$is_night_C) > 1L) "is_night_C",
             "has_prior_hosp", "prior_copd", "prior_chf", "prior_osa", "prior_chr_niv",
             "s2_elev", "sf_s2_m", "sf_s2_c", "rr_init_last", "rr_pre_max", "spo2_init_last", "spo2_pre_min",
             if (uniqueN(ut$near2h_abn) > 1L) "near2h_abn",
             "s3_mask", if (length(fac_lvls$sf_cat) > 1L) "sf_cat",
             "sf_c", "sf_low", "fi3_m", "fi3_c", "fi3_hi", "pf_m", "pf_c",
             if (length(fac_lvls$co2_3cat) > 1L) "co2_3cat",
             if (uniqueN(ut$c3c_int) > 1L) "c3c_int",
             "pco2_c", "pco2_hi45", "pco2_hi55", "ph_c", "ph_low", "hco3_c",
             "sofa_preC", if (uniqueN(ut$gcs_f) > 1L) "gcs_f",
             "hr_pre_max", "map_min", "vaso_preC", "temp_pre_max", "log_wbc", "cr_pre", "hb_pre",
             "lac_m", "lac_c", if (length(fac_lvls$code_cat) > 1L) "code_cat")
  fml <- as.formula(paste("~", paste(terms, collapse = " + ")))
  X_raw <- model.matrix(fml, data = ut)
  q <- qr(X_raw, tol = 1e-7)
  keep <- q$pivot[seq_len(q$rank)]
  list(X = X_raw[, keep, drop = FALSE], keep = keep, fml = fml, prep = prep,
       col_names = colnames(X_raw)[keep])
}

apply_mimic_X_transform_v26 <- function(fx_obj, new_dt) {
  un <- fx_obj$prep(new_dt)
  X_new <- model.matrix(fx_obj$fml, data = un)
  X_new[, fx_obj$keep, drop = FALSE]
}

# Multi-df Wald chi-square interaction test from bootstrap draws (for K >= 3 subgroup levels)
calc_joint_wald_boot <- function(pt_vec, boot_mat) {
  # Test H0: pt_vec[2] - pt_vec[1] = 0, ..., pt_vec[K] - pt_vec[1] = 0
  K <- length(pt_vec)
  if (K < 2L) return(list(df = 0L, stat = NA_real_, p_val = NA_real_))
  d_pt <- pt_vec[-1L] - pt_vec[1L]
  d_bm <- sweep(boot_mat[, -1L, drop = FALSE], 1L, boot_mat[, 1L], "-")
  ok   <- apply(d_bm, 1L, function(r) all(is.finite(r)))
  d_bm <- d_bm[ok, , drop = FALSE]
  if (nrow(d_bm) < 20L) return(list(df = K - 1L, stat = NA_real_, p_val = NA_real_))
  V <- cov(d_bm)
  stat <- tryCatch(as.numeric(t(d_pt) %*% solve(V, d_pt)), error = function(e) NA_real_)
  pv   <- if (is.finite(stat)) pchisq(stat, df = K - 1L, lower.tail = FALSE) else NA_real_
  list(df = K - 1L, stat = round(stat, 3), p_val = round(pv, 4), n_boot = nrow(d_bm))
}
