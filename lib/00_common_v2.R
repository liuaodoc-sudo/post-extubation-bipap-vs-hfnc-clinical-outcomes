# ==============================================================================
# 00_common_v2.R — Self-Contained Common Utilities for analysis_v2.0
# Read-only PostgreSQL helpers, O2/SF pairing, unified unweighted-SD SMD,
# weighted KS (wKS), and disciplined L2-penalized overlap weighting fitter.
# ==============================================================================

suppressPackageStartupMessages({
  library(DBI)
  library(RPostgres)
  library(data.table)
  library(splines)
  library(jsonlite)
})

V2_ROOT <- Sys.getenv("RESCUE_V20_ROOT", unset = file.path(getwd(), "outputs", "analysis_v2.0"))
V2_DATA <- file.path(V2_ROOT, "data")
V2_RES  <- file.path(V2_ROOT, "results")
V2_REP  <- file.path(V2_ROOT, "reports")
V2_FIG  <- file.path(V2_ROOT, "figures")
for (d in c(V2_DATA, V2_RES, V2_REP, V2_FIG)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# Self-contained strictly read-only PostgreSQL connector (self-contained; uses standard env vars / .Renviron / pgpass)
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
  cfg  <- db_map[[db_key]]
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

# UNIFIED unweighted pooled-SD Standardized Mean Difference (standard causal balance metric)
calc_smd_unw <- function(x, a, w = rep(1.0, length(x))) {
  ok <- !is.na(x) & !is.na(a) & !is.na(w) & w > 0
  x1 <- as.numeric(x[ok & a == 1L]); w1 <- as.numeric(w[ok & a == 1L])
  x0 <- as.numeric(x[ok & a == 0L]); w0 <- as.numeric(w[ok & a == 0L])
  if (length(x1) < 2L || length(x0) < 2L) return(NA_real_)
  sp <- sqrt(0.5 * (var(x1) + var(x0)))
  if (!is.finite(sp) || sp < 1e-12) return(0.0)
  (weighted.mean(x1, w1) - weighted.mean(x0, w0)) / sp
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

# Weighted quantile (for weighted Table 1 medians & IQRs)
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
