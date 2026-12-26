# ==============================================================================
# Step_11_render_supp_figures_S1_and_S2：绘制 2 张补充材料图（Figure S1 与 Figure S2，300 DPI）
#
# 【复现说明】
#   - 连接数据库 : 无（纯读取 Step_03 / 04 / 06 结果表）
#   - 前置步骤   : Step_03 + Step_04 + Step_06
#   - 对应图表   : Additional File 1 — Figure S1（倾向评分重叠 + Love 平衡 + wKS）
#                  Additional File 1 — Figure S2（分段气道事件风险差 + QBA 偏倚曲面，HFD +1.1 d）
#   - 预计耗时   : 约 15 秒
#   - 成功标志   : outputs/figures/ 中生成 Figure_S1 与 Figure_S2（300-DPI PNG）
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
step_banner("Step_11_render_supp_figures_S1_and_S2", "绘制 2 张补充材料图（Figure S1 与 Figure S2，300 DPI）", "outputs/figures/ 中生成 Figure_S1 与 Figure_S2")

source(file.path(LIB_DIR, "00_common_v26.R"))
V26_DATA <- file.path(V26_OUT_ROOT, "data")
V26_RES  <- file.path(V26_OUT_ROOT, "results")
V26_FIG  <- FIG_OUT_DIR
dir.create(V26_FIG, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
  library(ragg)
})

s1_m    <- readRDS(file.path(V26_DATA, "mimic_stage1_v26.rds"))
t1_bi   <- fread(file.path(V26_RES, "mimic_table1_bipap_primary_v26.csv"))
nt_ow   <- fread(file.path(V26_RES, "mimic_note_cue_ow_balance_v26.csv"))
cxr_bal <- fread(file.path(V26_RES, "mimic_preC_cxr_balance_v26.csv"))
bi_out  <- fread(file.path(V26_RES, "mimic_primary_bipap_outcomes_v26.csv"))
cif_dt  <- fread(file.path(V26_RES, "mimic_bipap_ow_168h_curves_ci_v26.csv"))
pw_dt   <- fread(file.path(V26_RES, "mimic_bipap_piecewise_windows_v26.csv"))
qba_cf  <- fread(file.path(V26_RES, "mimic_qba_unmeasured_confounding_v26.csv"))
lp      <- fread(file.path(V26_RES, "mimic_late_72_168h_person_time_v26.csv"))

# ==============================================================================
# FIGURE S1: Propensity Score Overlap + Love Plot + wKS Distributional Balance
# ==============================================================================
d_bi <- copy(s1_m$d_bipap_primary)
sel_row <- s1_m$ps_bipap$grid[lam == s1_m$ps_bipap$chosen_lam]
ess1_ex <- s1_m$ps_bipap$ess1_exact
ess0_ex <- s1_m$ps_bipap$ess0_exact
arm_lbl1 <- sprintf("BiPAP (n=%d, ESS=%.1f)", sum(d_bi$arm == "NIV"), ess1_ex)
arm_lbl0 <- sprintf("HFNC (n=%d, ESS=%.1f)",  sum(d_bi$arm == "HFNC"), ess0_ex)

calc_refl_dens <- function(x, bw = 0.06, grid = seq(0, 1, length.out = 201)) {
  xr <- c(-x, x, 2 - x)
  d  <- density(xr, bw = bw, from = 0, to = 1, n = length(grid))
  data.table(x = d$x, y = 3 * d$y)
}
dens_dt <- rbindlist(list(
  calc_refl_dens(d_bi[arm == "NIV"]$ps_v2)[,  Arm := arm_lbl1],
  calc_refl_dens(d_bi[arm == "HFNC"]$ps_v2)[, Arm := arm_lbl0]
))
d_bi[, Arm := fifelse(arm == "NIV", arm_lbl1, arm_lbl0)]

pS1A <- ggplot() +
  geom_histogram(data = d_bi, aes(x = ps_v2, y = after_stat(density), fill = Arm),
                 bins = 25, position = "identity", alpha = 0.22, color = NA) +
  geom_line(data = dens_dt, aes(x = x, y = y, color = Arm), linewidth = 1.05) +
  geom_vline(xintercept = c(0.05, 0.95), linetype = "dashed", color = "grey40", linewidth = 0.55) +
  annotate("text", x = 0.058, y = 4.12, label = "0.05\n(IPTW sens.\nonly)", hjust = 0, vjust = 1, size = 2.40, color = "grey30", fontface = "bold", lineheight = 0.92) +
  annotate("text", x = 0.942, y = 4.12, label = "0.95\n(IPTW sens.\nonly)", hjust = 1, vjust = 1, size = 2.40, color = "grey30", fontface = "bold", lineheight = 0.92) +
  scale_fill_manual(values = setNames(c("#1F5A99", "#D95F02"), c(arm_lbl1, arm_lbl0))) +
  scale_color_manual(values = setNames(c("#1F5A99", "#D95F02"), c(arm_lbl1, arm_lbl0))) +
  scale_x_continuous(breaks = seq(0, 1, 0.2), expand = c(0.01, 0.01)) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 4.25)) +
  labs(
    title = "A. Propensity Score Overlap (Boundary-Reflected Density & Histogram)",
    subtitle = sprintf("MIMIC-IV BiPAP vs HFNC: Primary OW retains all n=%d (%d vs %d), p=%d, lam=%.3f | Dashed [0.05, 0.95]: IPTW sens. only (%.1f%%, n=%d)",
                       nrow(d_bi), sum(d_bi$arm == "NIV"), sum(d_bi$arm == "HFNC"),
                       sel_row$p_cols, sel_row$lam, sel_row$cs_05_95_pct,
                       sum(d_bi$ps_v2 >= 0.05 & d_bi$ps_v2 <= 0.95)),
    x = "Estimated Propensity Score P(BiPAP | X)", y = "Density", fill = NULL, color = NULL
  ) +
  theme_classic(base_size = 10.2) +
  theme(legend.position = "inside", legend.position.inside = c(0.50, 0.88),
        legend.background = element_rect(fill = alpha("white", 0.88), color = NA),
        plot.title = element_text(face = "bold", size = 11.0), plot.subtitle = element_text(size = 8.4, color = "grey30"))

love_specs <- list(
  list(pat = "Arterial PaCO2 (mmHg)",                                  lbl = "Arterial PaCO2"),
  list(pat = "CO2 stratum 1: Hypercapnia",                             lbl = "CO2 Stratum: Hypercapnia"),
  list(pat = "Arterial pH",                                            lbl = "Arterial pH"),
  list(pat = "S3 min time-paired SpO2/FiO2",                           lbl = "S3 Min Paired SpO2/FiO2"),
  list(pat = "S3 max comparable FiO2 (0-1)",                           lbl = "S3 Max Comparable FiO2"),
  list(pat = "S2 baseline paired SpO2/FiO2",                           lbl = "S2 Baseline Paired SpO2/FiO2"),
  list(pat = "Hybrid-Source Arterial PaO2/FiO2 Proxy (mmHg)",          lbl = "Hybrid-Source PaO2/FiO2 Proxy"),
  list(pat = "Admission type: Non-elective/urgent surgical service",   lbl = "Non-Elective/Urgent Surgical (Proxy)"),
  list(pat = "Admission type: Medical",                                lbl = "Admission Type: Medical"),
  list(pat = "BMI (kg/m2)",                                            lbl = "Body Mass Index (BMI)"),
  list(pat = "Prior OSA / OHS",                                        lbl = "Prior OSA / OHS"),
  list(pat = "Prior COPD",                                             lbl = "Prior COPD"),
  list(pat = "Prior CHF",                                              lbl = "Prior CHF"),
  list(pat = "Interval E_true to C_sym (h)",                           lbl = "Extubation-to-Escalation Interval"),
  list(pat = "Simplified pre-C SOFA proxy",                            lbl = "Pre-Escalation SOFA Proxy"),
  list(pat = "Pre-C 24h log1p(WBC) [modeled]",                         lbl = "Pre-C 24h log1p(WBC) [Modeled]"),
  list(pat = "Pre-C 24h WBC raw (10^9/L)",                             lbl = "Pre-C 24h WBC Raw [Display]*"),
  list(pat = "Nighttime first cue C (21:00-05:59)",                    lbl = "Nighttime first cue C (21:00-05:59)"),
  list(pat = "Symmetric early-cue shift",                              lbl = "Early-Cue Shift (C_sym < T_conf)*"),
  list(pat = "Multi-pathway deterioration",                            lbl = "Multi-Pathway (>=2) Deterioration*"),
  list(pat = "MIMIC-IV-Note v2.2 discharge summary available",         lbl = "MIMIC-IV-Note v2.2 Disch. Note*")
)
matched_vars <- character(0)
love_rows <- rbindlist(lapply(love_specs, function(sp) {
  hit <- t1_bi[grepl(sp$pat, Variable, fixed = TRUE)][1L]
  if (nrow(hit) == 0L || is.na(hit$Variable)) return(NULL)
  matched_vars <<- c(matched_vars, hit$Variable)
  n_str <- if (grepl("\\(n=[0-9]+", hit$Variable)) sub(".*(\\(n=[0-9]+).*", "\\1)", hit$Variable) else sprintf("(n=%d)", nrow(d_bi))
  grp <- if (hit$Role != "PS_Modeled") "Display / Unmodeled Audit*" else "Modeled Structured Baseline"
  data.table(Source_Variable = hit$Variable, Label = paste(sp$lbl, n_str), Group = grp, Unw = abs(hit$SMD_Unw), OW = abs(hit$SMD_OW))
}))
extra_gt05 <- t1_bi[!is.na(SMD_OW) & abs(SMD_OW) > 0.05 & !(Variable %in% matched_vars)]
if (nrow(extra_gt05) > 0L) {
  extra_rows <- rbindlist(lapply(seq_len(nrow(extra_gt05)), function(k) {
    hit <- extra_gt05[k]
    n_str <- if (grepl("\\(n=[0-9]+", hit$Variable)) sub(".*(\\(n=[0-9]+).*", "\\1)", hit$Variable) else sprintf("(n=%d)", nrow(d_bi))
    base_lbl <- sub("\\s*\\(n=.*$", "", hit$Variable)
    is_disp <- (hit$Role != "PS_Modeled")
    lbl_use <- if (is_disp) paste0(base_lbl, "* ", n_str) else paste(base_lbl, n_str)
    data.table(Source_Variable = hit$Variable, Label = lbl_use,
               Group = if (is_disp) "Display / Unmodeled Audit*" else "Modeled Structured Baseline",
               Unw = abs(hit$SMD_Unw), OW = abs(hit$SMD_OW))
  }))
  love_rows <- rbindlist(list(love_rows, extra_rows))
}
fwrite(love_rows[, .(Source_Variable, Label, Group, Unw, OW)], file.path(MS_OUT_ROOT, "figure_s1b_plotted_vars_v26.csv"))

extract_n <- function(dn) sub("^(n=[0-9]+).*", "(\\1)", dn)
love_unmod <- data.table(
  Source_Variable = c("Note_Sleep", "Note_SleepOnly", "Note_Acute", "CXR_Edema", "CXR_PNA"),
  Label = c(
    paste("Note: Sleep/Home-PAP Mention*", extract_n(nt_ow[Cue == "Sleep Apnea / Home-PAP / Nocturnal Mention"]$Denom)),
    paste("Note: Sleep-Only (No Acute Cue)*", extract_n(nt_ow[Cue == "Sleep-Only Without Acute Cue"]$Denom)),
    paste("Note: Acute Respiratory Cue*", extract_n(nt_ow[Cue == "Acute Respiratory Deterioration Cue"]$Denom)),
    paste("Pre-C CXR: Pulmonary Edema*", extract_n(cxr_bal[Finding == "CXR: Pulmonary Edema / Fluid Overload"]$Denom)),
    paste("Pre-C CXR: Pneumonia/Opacity*", extract_n(cxr_bal[Finding == "CXR: Pneumonia / Consolidation / Opacity"]$Denom))
  ),
  Group = "Display / Unmodeled Audit*",
  Unw = c(abs(nt_ow[Cue == "Sleep Apnea / Home-PAP / Nocturnal Mention"]$SMD_Unw),
          abs(nt_ow[Cue == "Sleep-Only Without Acute Cue"]$SMD_Unw),
          abs(nt_ow[Cue == "Acute Respiratory Deterioration Cue"]$SMD_Unw),
          abs(cxr_bal[Finding == "CXR: Pulmonary Edema / Fluid Overload"]$SMD_Unw),
          abs(cxr_bal[Finding == "CXR: Pneumonia / Consolidation / Opacity"]$SMD_Unw)),
  OW  = c(abs(nt_ow[Cue == "Sleep Apnea / Home-PAP / Nocturnal Mention"]$SMD_OW),
          abs(nt_ow[Cue == "Sleep-Only Without Acute Cue"]$SMD_OW),
          abs(nt_ow[Cue == "Acute Respiratory Deterioration Cue"]$SMD_OW),
          abs(cxr_bal[Finding == "CXR: Pulmonary Edema / Fluid Overload"]$SMD_OW),
          abs(cxr_bal[Finding == "CXR: Pneumonia / Consolidation / Opacity"]$SMD_OW))
)
love_dt <- rbindlist(list(love_rows, love_unmod))[, .(Label, Group, Unw, OW)]
love_dt[, Group := factor(Group, levels = c("Modeled Structured Baseline", "Display / Unmodeled Audit*"))]
love_dt <- love_dt[order(Group, -OW, -Unw)]
love_dt[, Label := factor(Label, levels = rev(Label))]
love_long <- melt(love_dt, id.vars = c("Label", "Group"), variable.name = "Weighting", value.name = "Abs_SMD")
love_long[, Weighting := fifelse(Weighting == "Unw", "Unweighted", "Overlap-Weighted (ATO)")]

pS1B <- ggplot(love_long, aes(x = Abs_SMD, y = Label, color = Weighting, shape = Weighting)) +
  geom_vline(xintercept = 0.05, linetype = "dotted", color = "grey45", linewidth = 0.55) +
  geom_vline(xintercept = 0.10, linetype = "dashed", color = "#B2182B", linewidth = 0.6) +
  geom_point(size = 2.3, alpha = 0.92) +
  facet_grid(Group ~ ., scales = "free_y", space = "free_y") +
  scale_color_manual(values = c("Unweighted" = "#888888", "Overlap-Weighted (ATO)" = "#1F5A99")) +
  scale_shape_manual(values = c("Unweighted" = 17, "Overlap-Weighted (ATO)" = 16)) +
  labs(
    title = "B. Covariate Balance Love Plot (100% of Table 1 |SMD_OW| > 0.05 Included)",
    subtitle = "Dotted grey = 0.05; Dashed red = 0.10. E = extubation anchor; C = qualifying cue; T = modality confirm.",
    x = "Absolute Unified-SD |SMD|", y = NULL, color = NULL, shape = NULL
  ) +
  theme_classic(base_size = 9.4) +
  theme(legend.position = "bottom", strip.background = element_rect(fill = "grey94", color = NA),
        strip.text = element_text(face = "bold", size = 8.2),
        axis.text.y = element_text(size = 7.6),
        plot.title = element_text(face = "bold", size = 10.4), plot.subtitle = element_text(size = 7.9, color = "grey30"))

wks_dt <- data.table(var = names(s1_m$ps_bipap$raw_wks), wks = as.numeric(s1_m$ps_bipap$raw_wks))
wks_lbl_map <- c(
  sf_init_last = "S2 Paired SpO2/FiO2", fi3_max = "S3 Max FiO2", ph_art = "Arterial pH",
  map_min = "Pre-C Min MAP", pf_art = "Hybrid PaO2/FiO2 Proxy", sf_pre_min = "S3 Min SpO2/FiO2",
  dur_h = "First IMV Duration", rr_init_last = "S2 Last Resp. Rate", wbc_pre = "Pre-C 24h WBC",
  spo2_pre_min = "S3 Min SpO2", pco2_art = "Arterial PaCO2", hco3_pre = "Serum HCO3-",
  lac_pre = "Pre-C Lactate", cr_pre = "Pre-C Creatinine", hb_pre = "Pre-C Hemoglobin",
  hr_pre_max = "Pre-C Max HR", temp_pre_max = "Pre-C Max Temp", hrs_E_to_C = "Extub-to-Esc Interval",
  rr_pre_max = "S3 Max Resp. Rate", spo2_init_last = "S2 Last SpO2", age = "Age", bmi = "BMI", sofa_preC = "Pre-C SOFA Proxy"
)
wks_dt[, Label := ifelse(var %in% names(wks_lbl_map), wks_lbl_map[var], var)]
wks_dt[, Flag := ifelse(wks > 0.10, "wKS > 0.10", "wKS <= 0.10")]
wks_dt <- wks_dt[order(-wks)]
wks_dt[, Label := factor(Label, levels = rev(Label))]

pS1C <- ggplot(wks_dt, aes(x = wks, y = Label, color = Flag)) +
  geom_vline(xintercept = 0.10, linetype = "dashed", color = "#B2182B", linewidth = 0.6) +
  geom_segment(aes(x = 0, xend = wks, yend = Label), linewidth = 0.55, alpha = 0.6) +
  geom_point(size = 2.4) +
  scale_color_manual(values = c("wKS <= 0.10" = "#1F5A99", "wKS > 0.10" = "#B2182B")) +
  scale_x_continuous(limits = c(0, max(0.135, max(wks_dt$wks) * 1.12)), breaks = seq(0, 0.14, 0.02)) +
  labs(
    title = "C. Distributional Balance (23 Raw Vars)",
    subtitle = "Weighted Kolmogorov-Smirnov (wKS) under ATO; red dashed = 0.10",
    x = "Weighted KS Statistic (wKS)", y = NULL, color = NULL
  ) +
  theme_classic(base_size = 9.6) +
  theme(legend.position = "bottom", axis.text.y = element_text(size = 7.9),
        plot.title = element_text(face = "bold", size = 10.6), plot.subtitle = element_text(size = 8.0, color = "grey30"))

fig_s1 <- pS1A / (pS1B | pS1C) + plot_layout(heights = c(0.85, 1.85), widths = c(1.25, 0.95))
agg_png(file.path(V26_FIG, "Figure_S1_Propensity_Overlap_and_Balance.png"), width = 12.8, height = 10.8, units = "in", res = 300)
print(fig_s1)
dev.off()

# ==============================================================================
# FIGURE S2: Exploratory Interval Airway-Event RD + Deterministic QBA Surface
#            (half-away-from-zero rounding -> exact HFD +1.1 d)
# ==============================================================================
r_f72    <- bi_out[outcome_col == "fail_72h_prim"][1L]
r_r72    <- bi_out[outcome_col == "reint_prim_72h"][1L]
r_r7d    <- bi_out[outcome_col == "reint_7d"][1L]
r_r72168 <- bi_out[outcome_col == "reint_72_168h"][1L]
r_ra72   <- bi_out[outcome_col == "reint_after72h"][1L]
r_re     <- bi_out[outcome_col == "reint_ever"][1L]
r_hfd    <- bi_out[outcome_col == "hfd_28"][1L]
r_ifd    <- bi_out[outcome_col == "ifd_28"][1L]
r_vfd    <- bi_out[outcome_col == "vfd_28"][1L]
r_vfdnt  <- bi_out[outcome_col == "vfd_28_no_trach"][1L]
c6_re    <- cif_dt[hour == 6L]$rd_reint_pct
cxr_n    <- sub("^(n=[0-9]+).*", "\\1", cxr_bal[Finding == "CXR: Pulmonary Edema / Fluid Overload"]$Denom)

fmt_half_up1 <- function(x) {
  vapply(x, function(v) {
    if (!is.finite(v)) return("NA")
    r <- sign(v) * floor(abs(v) * 10 + 0.5000001) / 10
    if (abs(r) < 1e-9) "0.0" else sprintf("%+.1f", r)
  }, character(1L))
}

pw_dt[, win_f := factor(window, levels = rev(window))]
pw_dt[, dir_col := ifelse(reint_inc_rd >= 0, "Higher in BiPAP (>0)", "Higher in HFNC (<0)")]
pw_dt[, lbl_txt := sprintf("%s pp (%s, %s)", fmt_half_up1(reint_inc_rd), fmt_half_up1(reint_lo), fmt_half_up1(reint_hi))]

pS2A <- ggplot(pw_dt, aes(x = reint_inc_rd, y = win_f, color = dir_col)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey30", linewidth = 0.65) +
  geom_errorbar(aes(xmin = reint_lo, xmax = reint_hi), orientation = "y", width = 0.24, linewidth = 0.85) +
  geom_point(size = 3.2) +
  annotate("label", x = 0.65, y = "72-168 h", hjust = 0, vjust = 0.5, size = 2.25,
           fill = alpha("white", 0.92), color = "grey20", linewidth = 0.25,
           label = sprintf("72-168 h OW ICU obs:\nBiPAP %.1f vs HFNC %.1f h/adm\n(initial OW denom.; not\nconditional 72-h risk)",
                           lp[arm_detail == "BiPAP"]$ow_icu_hr_per_adm,
                           lp[arm_detail == "HFNC"]$ow_icu_hr_per_adm)) +
  geom_text(aes(label = lbl_txt), vjust = -1.05, size = 2.70, color = "grey15", fontface = "bold") +
  scale_color_manual(values = c("Higher in BiPAP (>0)" = "#B2182B", "Higher in HFNC (<0)" = "#1F5A99")) +
  scale_x_continuous(limits = c(min(pw_dt$reint_lo) - 3, max(pw_dt$reint_hi) + 3), breaks = seq(-15, 15, 5)) +
  labs(
    title = "A. Exploratory Interval AC-IMV Airway-Event RD Across Time",
    subtitle = sprintf("7-d identity: 0-72h (%+.2f) + 72-168h (%+.2f) = 7-d (%+.2f pp) | Hosp: 0-72h (%+.2f) + >72h (%+.2f) = %+.2f pp\n0-6h cum. %s pp | Day-28 Free-Days MD: VFD %s d (excl. 'Tracheostomy' spans %s) | IFD %s d | HFD %s d",
                       r_r72$rd_or_md, r_r72168$rd_or_md, r_r7d$rd_or_md,
                       r_r72$rd_or_md, r_ra72$rd_or_md, r_re$rd_or_md,
                       fmt_half_up1(c6_re), fmt_half_up1(r_vfd$rd_or_md), fmt_half_up1(r_vfdnt$rd_or_md),
                       fmt_half_up1(r_ifd$rd_or_md), fmt_half_up1(r_hfd$rd_or_md)),
    x = "Interval Incremental AC-IMV Event RD: BiPAP minus HFNC (pp, 95% CI; Unconditional Initial Denom.)",
    y = "Post-Confirmation (T) Time Window", color = NULL
  ) +
  theme_classic(base_size = 9.6) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 10.4),
        plot.subtitle = element_text(size = 7.6, color = "grey25"), plot.margin = margin(8, 12, 8, 8))

cxr_ed_diff <- as.numeric(sub("%", "", cxr_bal[Finding == "CXR: Pulmonary Edema / Fluid Overload"]$BiPAP_OW)) -
               as.numeric(sub("%", "", cxr_bal[Finding == "CXR: Pulmonary Edema / Fluid Overload"]$HFNC_OW))
cxr_pn_diff <- as.numeric(sub("%", "", cxr_bal[Finding == "CXR: Pneumonia / Consolidation / Opacity"]$BiPAP_OW)) -
               as.numeric(sub("%", "", cxr_bal[Finding == "CXR: Pneumonia / Consolidation / Opacity"]$HFNC_OW))

qba_tile <- rbindlist(list(
  qba_cf[, .(delta_U_pct, effect_U_pp, bias_adjusted_rd_pp)],
  data.table(delta_U_pct = sort(unique(qba_cf$delta_U_pct)), effect_U_pp = 0, bias_adjusted_rd_pp = r_f72$rd_or_md)
))
qba_smooth <- CJ(delta_U_pct = seq(-30, 30, by = 1), effect_U_pp = seq(-40, 40, by = 1))
qba_smooth[, `:=`(
  rd_adj    = r_f72$rd_or_md - (delta_U_pct / 100) * effect_U_pp,
  ci_lo_adj = r_f72$ci_lo    - (delta_U_pct / 100) * effect_U_pp
)]

pS2B <- ggplot() +
  geom_tile(data = qba_tile, aes(x = delta_U_pct, y = effect_U_pp, fill = bias_adjusted_rd_pp),
            color = "white", linewidth = 0.45, width = 5, height = 10) +
  geom_text(data = qba_tile, aes(x = delta_U_pct, y = effect_U_pp, label = sprintf("%+.1f", bias_adjusted_rd_pp)),
            size = 2.25, color = "grey15") +
  geom_hline(yintercept = 0, color = "grey45", linewidth = 0.35, alpha = 0.5) +
  geom_vline(xintercept = 0, color = "grey45", linewidth = 0.35, alpha = 0.5) +
  geom_contour(data = qba_smooth, aes(x = delta_U_pct, y = effect_U_pp, z = rd_adj),
               breaks = 0, color = "#111111", linewidth = 0.90, alpha = 0.85) +
  geom_contour(data = qba_smooth, aes(x = delta_U_pct, y = effect_U_pp, z = ci_lo_adj),
               breaks = 0, color = "#6A3D9A", linetype = "dashed", linewidth = 0.85, alpha = 0.90) +
  geom_vline(xintercept = cxr_ed_diff, linetype = "dotted", color = "#1F5A99", linewidth = 0.85) +
  geom_vline(xintercept = cxr_pn_diff, linetype = "dotted", color = "#D95F02", linewidth = 0.85) +
  scale_fill_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0,
                       limits = c(-15, 15), oob = scales::squish, name = "Bias-Adj\nRD (pp)") +
  scale_x_continuous(breaks = seq(-30, 30, 10), expand = c(0.01, 0.01)) +
  scale_y_continuous(breaks = seq(-40, 40, 10), expand = c(0.01, 0.01)) +
  labs(
    title = "B. Hypothetical Signed QBA Surface (Fixed Additive Bias on RD Scale)",
    subtitle = sprintf("Contours (RD scale): Black = RD_adj=0; Dashed purple = CI_lo_adj=0 | Separate RR-scale E-values: E_point=%.2f, E_CI=%.2f\n2008-2019 CXR subsample (%s) prevalence refs only: Edema %+.1f pp (blue), PNA %+.1f pp (orange)",
                       r_f72$evalue_pt, r_f72$evalue_ci, cxr_n, cxr_ed_diff, cxr_pn_diff),
    x = "Unmeasured Confounder Prevalence Diff Delta_U: P(U|BiPAP) - P(U|HFNC) (pp)",
    y = "Signed Effect of U on 72-h Failure Beta_U (pp)"
  ) +
  theme_classic(base_size = 9.8) +
  theme(plot.title = element_text(face = "bold", size = 10.6),
        plot.subtitle = element_text(size = 7.9, color = "grey25"),
        plot.margin = margin(8, 10, 8, 12))

fig_s2 <- pS2A + pS2B + plot_layout(widths = c(1.0, 1.32))
agg_png(file.path(V26_FIG, "Figure_S2_Interval_Airway_and_QBA.png"), width = 14.2, height = 5.9, units = "in", res = 300)
print(fig_s2)
dev.off()

cat("Generated Supplementary Figures S1 and S2 (300 DPI) successfully!\n")
step_done("Step_11_render_supp_figures_S1_and_S2", .t_step_start, "outputs/figures/Figure_S1*.png 与 Figure_S2*.png")
