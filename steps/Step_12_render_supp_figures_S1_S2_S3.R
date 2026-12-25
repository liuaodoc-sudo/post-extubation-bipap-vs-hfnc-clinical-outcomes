# ==============================================================================
# Step_12_render_supp_figures_S1_S2_S3：绘制 3 张论文补充图（Figure S1、Figure S2、Figure S3，300 DPI 高清 PNG）
#
# 【新手复现说明】
#   - 连接数据库 : 无（纯读取 Step_04 / 05 / 07 / 08 结果表）
#   - 参考 SQL   : 无
#   - 前置步骤   : Step_04 + Step_05 + Step_07 + Step_08
#   - 对应图表   : Supplementary Figure S1, Figure S2, Figure S3（直接写入 outputs/figures/）
#   - 预计耗时   : 约 15-30 秒
#   - 成功标志   : outputs/figures/ 中生成 Figure_S1、Figure_S2、Figure_S3 三张 300-DPI 高清图片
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
step_banner("Step_12_render_supp_figures_S1_S2_S3", "绘制 3 张论文补充图（Figure S1、Figure S2、Figure S3，300 DPI 高清 PNG）", "outputs/figures/ 中生成 Figure_S1、Figure_S2、Figure_S3 三张 300-DPI 高清图片")

source(file.path(LIB_DIR, "00_common_v26.R"))
V26_ROOT <- V26_OUT_ROOT
V26_DATA <- file.path(V26_ROOT, "data")
V26_RES  <- file.path(V26_ROOT, "results")
V26_FIG  <- FIG_OUT_DIR
dir.create(V26_FIG, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
  library(ragg)
})

s1_m    <- readRDS(file.path(V26_DATA, "mimic_stage1_v26.rds"))
diag_m  <- fromJSON(file.path(V26_RES, "mimic_ps_balance_diagnostics_v26.json"), simplifyVector = TRUE)
t1_bi   <- fread(file.path(V26_RES, "mimic_table1_bipap_primary_v26.csv"))
nt_ow   <- fread(file.path(V26_RES, "mimic_note_cue_ow_balance_v26.csv"))
cxr_bal <- fread(file.path(V26_RES, "mimic_preC_cxr_balance_v26.csv"))
bi_out  <- fread(file.path(V26_RES, "mimic_primary_bipap_outcomes_v26.csv"))
cif_dt  <- fread(file.path(V26_RES, "mimic_bipap_ow_168h_curves_ci_v26.csv"))
pw_dt   <- fread(file.path(V26_RES, "mimic_bipap_piecewise_windows_v26.csv"))
sens_dt <- fread(file.path(V26_RES, "mimic_sensitivity_matrix_v26.csv"))
sub_dt  <- fread(file.path(V26_RES, "mimic_subgroups_v26.csv"))
e_res   <- fread(file.path(V26_RES, "eicu_stage2_outcomes_v26.csv"))
qba_cf  <- fread(file.path(V26_RES, "mimic_qba_unmeasured_confounding_v26.csv"))
s2_json <- fromJSON(file.path(V26_RES, "mimic_stage2_summary_v26.json"), simplifyVector = TRUE)

# ==============================================================================
# FIGURE S1: Boundary-Reflected PS Overlap + Dynamic 100% |SMD_OW|>0.05 Love Plot + wKS Panel
# ==============================================================================
d_bi <- copy(s1_m$d_bipap_primary)
sel_row <- s1_m$ps_bipap$grid[lam == s1_m$ps_bipap$chosen_lam]
ess1_ex <- s1_m$ps_bipap$ess1_exact
ess0_ex <- s1_m$ps_bipap$ess0_exact
arm_lbl1 <- sprintf("BiPAP (n=%d, ESS=%.1f)", sum(d_bi$arm=="NIV"), ess1_ex)
arm_lbl0 <- sprintf("HFNC (n=%d, ESS=%.1f)",  sum(d_bi$arm=="HFNC"), ess0_ex)

# Boundary-reflected kernel density on [0, 1] (eliminates Gaussian boundary truncation artifact, R3-m4!)
calc_refl_dens <- function(x, bw = 0.06, grid = seq(0, 1, length.out = 201)) {
  xr <- c(-x, x, 2 - x)
  d  <- density(xr, bw = bw, from = 0, to = 1, n = length(grid))
  data.table(x = d$x, y = 3 * d$y)
}
dens_dt <- rbindlist(list(
  calc_refl_dens(d_bi[arm=="NIV"]$ps_v2)[,  Arm := arm_lbl1],
  calc_refl_dens(d_bi[arm=="HFNC"]$ps_v2)[, Arm := arm_lbl0]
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
                       nrow(d_bi), sum(d_bi$arm=="NIV"), sum(d_bi$arm=="HFNC"),
                       sel_row$p_cols, sel_row$lam, sel_row$cs_05_95_pct,
                       sum(d_bi$ps_v2 >= 0.05 & d_bi$ps_v2 <= 0.95)),
    x = "Estimated Propensity Score P(BiPAP | X)", y = "Density", fill = NULL, color = NULL
  ) +
  theme_classic(base_size = 10.2) +
  theme(legend.position = "inside", legend.position.inside = c(0.50, 0.88),
        legend.background = element_rect(fill = alpha("white", 0.88), color = NA),
        plot.title = element_text(face = "bold", size = 11.0), plot.subtitle = element_text(size = 8.4, color = "grey30"))

# AUD-11 FIX: Dynamically guarantee 100% of t1_bi rows with |SMD_OW| > 0.05 are plotted!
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
# Automatically append ANY remaining t1_bi row with |SMD_OW| > 0.05 not already in love_specs!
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

# Append Note & CXR unmodeled rows with exact denominators
extract_n <- function(dn) sub("^(n=[0-9]+).*", "(\\1)", dn)
love_unmod <- data.table(
  Source_Variable = c("Note_Sleep", "Note_SleepOnly", "Note_Acute", "CXR_Edema", "CXR_PNA"),
  Label = c(
    paste("Note: Sleep/Home-PAP Mention*", extract_n(nt_ow[Cue=="Sleep Apnea / Home-PAP / Nocturnal Mention"]$Denom)),
    paste("Note: Sleep-Only (No Acute Cue)*", extract_n(nt_ow[Cue=="Sleep-Only Without Acute Cue"]$Denom)),
    paste("Note: Acute Respiratory Cue*", extract_n(nt_ow[Cue=="Acute Respiratory Deterioration Cue"]$Denom)),
    paste("Pre-C CXR: Pulmonary Edema*", extract_n(cxr_bal[Finding=="CXR: Pulmonary Edema / Fluid Overload"]$Denom)),
    paste("Pre-C CXR: Pneumonia/Opacity*", extract_n(cxr_bal[Finding=="CXR: Pneumonia / Consolidation / Opacity"]$Denom))
  ),
  Group = "Display / Unmodeled Audit*",
  Unw = c(abs(nt_ow[Cue=="Sleep Apnea / Home-PAP / Nocturnal Mention"]$SMD_Unw),
          abs(nt_ow[Cue=="Sleep-Only Without Acute Cue"]$SMD_Unw),
          abs(nt_ow[Cue=="Acute Respiratory Deterioration Cue"]$SMD_Unw),
          abs(cxr_bal[Finding=="CXR: Pulmonary Edema / Fluid Overload"]$SMD_Unw),
          abs(cxr_bal[Finding=="CXR: Pneumonia / Consolidation / Opacity"]$SMD_Unw)),
  OW  = c(abs(nt_ow[Cue=="Sleep Apnea / Home-PAP / Nocturnal Mention"]$SMD_OW),
          abs(nt_ow[Cue=="Sleep-Only Without Acute Cue"]$SMD_OW),
          abs(nt_ow[Cue=="Acute Respiratory Deterioration Cue"]$SMD_OW),
          abs(cxr_bal[Finding=="CXR: Pulmonary Edema / Fluid Overload"]$SMD_OW),
          abs(cxr_bal[Finding=="CXR: Pneumonia / Consolidation / Opacity"]$SMD_OW))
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

# Panel C: wKS distributional balance across all 23 raw continuous clinical variables!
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
# FIGURE 1: 0-168 h (7-Day) OW Curves + Dual Observation-State Table + Endpoints
# ==============================================================================
r_f72  <- bi_out[outcome_col == "fail_72h_prim"]
r_r72  <- bi_out[outcome_col == "reint_prim_72h"]
r_r7d  <- bi_out[outcome_col == "reint_7d"]
r_r72168 <- bi_out[outcome_col == "reint_72_168h"]
r_ra72 <- bi_out[outcome_col == "reint_after72h"]
r_re   <- bi_out[outcome_col == "reint_ever"]
pc_dt  <- fread(file.path(V26_RES, "mimic_paired_coding_diff_v26.csv"))
pc_f72 <- pc_dt[grepl("Composite Failure", endpoint)][1L]

c_fail <- rbindlist(list(
  cif_dt[, .(hour, pct = bipap_fail_pct, lo = bipap_fail_lo, hi = bipap_fail_hi, Arm = "BiPAP")],
  cif_dt[, .(hour, pct = hfnc_fail_pct,  lo = hfnc_fail_lo,  hi = hfnc_fail_hi,  Arm = "HFNC")]
))
c_reint <- rbindlist(list(
  cif_dt[, .(hour, pct = bipap_reint_pct, Arm = "BiPAP")],
  cif_dt[, .(hour, pct = hfnc_reint_pct,  Arm = "HFNC")]
))

sim_dt <- fread(file.path(V26_RES, "mimic_bipap_ow_168h_simband_v26.csv"))
sim6   <- sim_dt[hour == 6L]
ann_1A <- sprintf(
  "72-h Composite Failure (AC-IMV Rule):\n  %.1f%% vs %.1f%% | RD %+.1f pp (%+.1f, %+.1f; p=%.3f)\n72-h AC-IMV Airway Event:\n  %.1f%% vs %.1f%% | RD %+.1f pp (%+.1f, %+.1f; p=%.3f)\n7-Day (168-h) AC-IMV Airway Event:\n  %.1f%% vs %.1f%% | RD %+.1f pp (%+.1f, %+.1f; p=%.3f)\nPaired Rule Diff (Uncorrob. - AC-IMV): %+.1f pp (%+.1f, %+.1f)\n15-Pt Sim. Band (crit=2.692): all 15 pts span 0 (6h %+.1f, %+.1f)",
  r_f72$ow_arm1, r_f72$ow_arm0, r_f72$rd_or_md, r_f72$ci_lo, r_f72$ci_hi, r_f72$p_val,
  r_r72$ow_arm1, r_r72$ow_arm0, r_r72$rd_or_md, r_r72$ci_lo, r_r72$ci_hi, r_r72$p_val,
  r_r7d$ow_arm1, r_r7d$ow_arm0, r_r7d$rd_or_md, r_r7d$ci_lo, r_r7d$ci_hi, r_r7d$p_val,
  pc_f72$paired_diff_naive_minus_acimv_pp, pc_f72$paired_ci_lo, pc_f72$paired_ci_hi,
  sim6$sim_lo, sim6$sim_hi
)

# (Superseded v2.6 Figure 1 skipped here; final Main Figure 1 & Figure 2 are rendered in Step_13.)

# ==============================================================================
# FIGURE 2: Unified B=2,000 Forest Plot (AOW, S11, Full AUD-03, Fixed-Model eICU 19-Hosp/PartialFE)
# ==============================================================================
s_f72 <- sens_dt[outcome_col == "fail_72h_prim"]
aow_f <- s2_json$aow_augmented_ow$fail_72h

mk_s <- function(grp, ana, lbl, hi_lit = FALSE) {
  r <- s_f72[analysis == ana][1L]
  data.table(Group = grp, Label = lbl,
             n_txt = sprintf("%d (%d/%d)", r$n_nz, r$n_nz1, r$n_nz0),
             ess_txt = sprintf("%.0f/%.0f", r$ess1, r$ess0),
             rd = r$rd_or_md, lo = r$ci_lo, hi = r$ci_hi, extra = sprintf("p=%.3f", r$p_val), hi_lit = hi_lit)
}

# Subgroup interaction p-value + residual 66-col max|SMD| labels (R1-M5 / R3-m2!)
sub_rows <- rbindlist(list(
  sub_dt[subgroup_var == "co2_3cat", .(
    Group = "4. Exploratory Subgroups (Subgroup-Bal. OW)",
    Label = fifelse(level=="1_Hypercap",    "CO2: Hypercapnia (Exploratory)",
            fifelse(level=="2_NonHypercap", "CO2: Non-Hypercapnia", "CO2: Blood Gas Unmeasured")),
    n_txt = sprintf("%d (%d/%d)", n, n1, n0), ess_txt = sprintf("%.0f/%.0f", ess1, ess0),
    rd = fail72_rd, lo = fail72_lo, hi = fail72_hi,
    extra = fifelse(level=="1_Hypercap", sprintf("SMD=%.2f p2=%.3f", within_max_smd_design66, joint_int_p_fail72),
                    sprintf("SMD=%.2f", within_max_smd_design66)), hi_lit = FALSE
  )],
  sub_dt[subgroup_var == "adm_cat", .(
    Group = "4. Exploratory Subgroups (Subgroup-Bal. OW)",
    Label = fifelse(level=="1_Medical",           "Admission: Medical Service",
            fifelse(level=="2_Surgical_Elective", "Admission: Elective Surgical Service", "Admission: Non-Elective/Urgent Surgical (Proxy)")),
    n_txt = sprintf("%d (%d/%d)", n, n1, n0), ess_txt = sprintf("%.0f/%.0f", ess1, ess0),
    rd = fail72_rd, lo = fail72_lo, hi = fail72_hi,
    extra = fifelse(level=="1_Medical", sprintf("SMD=%.2f p2=%.3f", within_max_smd_design66, joint_int_p_fail72),
                    sprintf("SMD=%.2f", within_max_smd_design66)), hi_lit = FALSE
  )],
  sub_dt[subgroup_var == "night_lbl", .(
    Group = "4. Exploratory Subgroups (Subgroup-Bal. OW)",
    Label = fifelse(level=="1_Night_21_05h", "First cue C, Nighttime (21:00-05:59)", "First cue C, Daytime (06:00-20:59)"),
    n_txt = sprintf("%d (%d/%d)", n, n1, n0), ess_txt = sprintf("%.0f/%.0f", ess1, ess0),
    rd = fail72_rd, lo = fail72_lo, hi = fail72_hi,
    extra = fifelse(level=="1_Night_21_05h", sprintf("SMD=%.2f pi=%.3f", within_max_smd_design66, joint_int_p_fail72),
                    sprintf("SMD=%.2f", within_max_smd_design66)), hi_lit = FALSE
  )]
))

mk_e <- function(ana, oc, lbl) {
  r <- e_res[analysis == ana & outcome == oc][1L]
  data.table(Group = "5. External eICU-CRD Context (OW, Hosp CI)", Label = lbl,
             n_txt = sprintf("%d (%d/%d)", r$n, r$n1, r$n0), ess_txt = sprintf("%.0f/%.0f", r$ess1, r$ess0),
             rd = r$rd_pp, lo = r$hosp_ci_lo, hi = r$hosp_ci_hi, extra = sprintf("p_h=%.2f", r$hosp_p_val), hi_lit = FALSE)
}

s0a_name  <- s_f72[grepl("^S0a_Primary", analysis)]$analysis[1L]
s0b_name  <- s_f72[grepl("^S0b_", analysis)]$analysis[1L]
s0e_name  <- s_f72[grepl("^S0e_", analysis)]$analysis[1L]
s10a_name <- s_f72[grepl("^S10a_", analysis)]$analysis[1L]
s15a_name <- s_f72[grepl("^S15a_", analysis)]$analysis[1L]
s15b_name <- s_f72[grepl("^S15b_", analysis)]$analysis[1L]
lam_s0a   <- s_f72[analysis == s0a_name]$lam_used[1L]
lam_s0b   <- s_f72[analysis == s0b_name]$lam_used[1L]

f_rows <- rbindlist(list(
  mk_s("1. Clinical Estimators & Cohorts (MIMIC)", s0a_name, sprintf("Primary: First Doc. BiPAP (excl. CPAP) vs HFNC (OW, lam=%.3f)", lam_s0a), TRUE),
  data.table(Group = "1. Clinical Estimators & Cohorts (MIMIC)", Label = "Augmented Overlap-Weighting (AOW Sensitivity)",
             n_txt = sprintf("%d (%d/%d)", r_f72$n, r_f72$n1, r_f72$n0), ess_txt = sprintf("%.0f/%.0f", ess1_ex, ess0_ex),
             rd = aow_f$rd, lo = aow_f$ci_lo, hi = aow_f$ci_hi, extra = sprintf("p=%.3f", aow_f$p_val), hi_lit = FALSE),
  mk_s("1. Clinical Estimators & Cohorts (MIMIC)", s0b_name, sprintf("Alternative Ridge Penalty (OW, lam=%.3f)", lam_s0b)),
  mk_s("1. Clinical Estimators & Cohorts (MIMIC)", s0e_name, "Rebuilt In-Boot Preproc (OW, lam=0.005)"),
  mk_s("1. Clinical Estimators & Cohorts (MIMIC)", "S0c_TrimmedIPTW_ATE [0.05,0.95]",              "Trimmed Stabilized IPTW [0.05,0.95] (ATE, kept n)"),
  mk_s("1. Clinical Estimators & Cohorts (MIMIC)", "S0d_Poly_HighWKS_plus_Esrc_MultiPath",         "Polynomial High-wKS + E_src + Multi-Path (OW)"),
  mk_s("1. Clinical Estimators & Cohorts (MIMIC)", "S1a_Secondary_Total_NIV_vs_HFNC",              "Secondary: Total NIV (BiPAP+CPAP) vs HFNC (OW)"),

  mk_s("2. Entry, Timing, Missingness & BG (OW)", "S13_Paired_Change_Required (Audit)",             "Require Paired Baseline-to-S3 Change"),
  mk_s("2. Entry, Timing, Missingness & BG (OW)", "S13b_Strict_CeqT_and_PairedChange (Audit)",      "Strict C=T & Paired Baseline-to-S3 Change"),
  mk_s("2. Entry, Timing, Missingness & BG (OW)", "S12_Add_Missingness_Indicators (Audit)",         "Add Baseline Missingness Indicators"),
  mk_s("2. Entry, Timing, Missingness & BG (OW)", s15a_name,                                        "Blood Gas: Strict Peripheral ^VEN Only (n=670)"),
  mk_s("2. Entry, Timing, Missingness & BG (OW)", s15b_name,                                        "Blood Gas: Broad Non-ART Dictionary (n=672)"),
  mk_s("2. Entry, Timing, Missingness & BG (OW)", "S11_SameSpecimen_PF_Only_RebuildSOFA (Audit)",   "Same-Specimen ABG P/F Only + Rebuilt SOFA"),
  mk_s("2. Entry, Timing, Missingness & BG (OW)", "S4a_Strict_NoEarlyCue_C_eq_T",                   "Strict C_sym = T_conf (No Early-Cue Shift)"),
  mk_s("2. Entry, Timing, Missingness & BG (OW)", "S4c_Incl_Unconf_ModeUnknown_Cues_Csym",          "Incl. Unconfirmed Mode-Unknown Cues (Mixed Origin)"),
  mk_s("2. Entry, Timing, Missingness & BG (OW)", "S4e_Landmark_gt2h (Excl 0-2h Fail)",             "Landmark >2 h (Excl. 0-2 h Events)"),
  mk_s("2. Entry, Timing, Missingness & BG (OW)", "S4f_Landmark_gt6h (Excl 0-6h Fail)",             "Landmark >6 h (Excl. 0-6 h Events)"),
  mk_s("2. Entry, Timing, Missingness & BG (OW)", "S5b_Full_Delayed_BiPAP_NoDetFilter",             "Full Delayed BiPAP vs HFNC (No Det. Filter)"),
  mk_s("2. Entry, Timing, Missingness & BG (OW)", "S7b_FIXED_2008_2019_Excl_SleepOnly",             "2008-2019 Excl. Text-Flagged Sleep-Only"),
  mk_s("2. Entry, Timing, Missingness & BG (OW)", "S7c_FIXED_2008_2019_CXR_FullEra_MissInd",        "2008-2019 Pre-C CXR-Adj + Miss Ind."),

  mk_s("3a. Coding-Rule Between-Group RDs (OW)", s10a_name, "Primary (n=671): Tested Uncorroborated Rule RD"),
  mk_s("3a. Coding-Rule Between-Group RDs (OW)", "S10b3_v21_Locked588_CurrentBG (lam=0.005, Audit)", "Earlier-Rule Subset (n=588): AC-IMV RD"),
  { pr_c <- fread(file.path(V26_RES, "mimic_postreview_paired_checks_v26.csv"));
    rn588 <- pr_c[cohort=="legacy588_current_gas" & endpoint=="naive"];
    pd588 <- pr_c[cohort=="legacy588_current_gas" & endpoint=="paired_naive_minus_ac"];
    rbindlist(list(
      data.table(Group="3a. Coding-Rule Between-Group RDs (OW)", Label="Earlier-Rule Subset (n=588): Tested Uncorroborated RD",
                 n_txt=sprintf("%d (%d/%d)", rn588$n, rn588$n1, rn588$n0), ess_txt=sprintf("%.0f/%.0f", rn588$ess1, rn588$ess0),
                 rd=rn588$rd_pp, lo=rn588$ci_lo, hi=rn588$ci_hi, extra="Uncorr.", hi_lit=FALSE),
      data.table(Group="3b. Within-Stay Paired Rule Shift (Uncorrob. - AC-IMV)", Label="Primary (n=671): Paired Rule Shift (+10.75 - [+2.43])",
                 n_txt=sprintf("%d (%d/%d)", r_f72$n, r_f72$n1, r_f72$n0), ess_txt=sprintf("%.0f/%.0f", ess1_ex, ess0_ex),
                 rd=pc_f72$paired_diff_naive_minus_acimv_pp, lo=pc_f72$paired_ci_lo, hi=pc_f72$paired_ci_hi, extra="p<0.001", hi_lit=TRUE),
      data.table(Group="3b. Within-Stay Paired Rule Shift (Uncorrob. - AC-IMV)", Label="Earlier-Rule Subset (n=588): Paired Rule Shift",
                 n_txt=sprintf("%d (%d/%d)", pd588$n, pd588$n1, pd588$n0), ess_txt=sprintf("%.0f/%.0f", pd588$ess1, pd588$ess0),
                 rd=pd588$rd_pp, lo=pd588$ci_lo, hi=pd588$ci_hi, extra="Paired", hi_lit=FALSE)
    )) },

  sub_rows,

  mk_e("eICU_Total_NIV_All26Hosp_Pars20",               "fail_lv1_72h", "eICU Total NIV 26 Hosp (Lv1, 20-col OW)"),
  mk_e("eICU_Total_NIV_All26Hosp_Pars20",               "fail_lv3_72h", "eICU Total NIV 26 Hosp (Lv3, 20-col OW)"),
  mk_e("eICU_Strict_leT_BiPAP_19ContribHosp_Pars20",    "fail_lv1_72h", "eICU Strict BiPAP 19 Hosp (Lv1, 20-col OW)"),
  mk_e("eICU_Total_NIV_9DualHosp_PartialFE_3SmallPool", "fail_lv1_72h", "eICU 9 Dual Hosp Partial FE (Lv1, OW)"),
  mk_e("eICU_Total_NIV_All26Hosp_Fixed9Col",            "fail_lv1_72h", "eICU Total NIV 26 Hosp (Lv1, Fixed 9-col OW)"),
  mk_e("eICU_Total_NIV_Excl_DualHosp01_Fixed9Col",      "fail_lv1_72h", "eICU Excl. DualHosp_01 (Lv1, Fixed 9-col OW)")
))

f_rows[, Label := factor(Label, levels = rev(Label))]
fmt_f1 <- function(x) vapply(x, function(v) if (abs(round(v, 1)) < 1e-9) "  0.0" else sprintf("%+5.1f", v), character(1L))
f_rows[, stats_txt := sprintf("n=%-11s ESS=%-7s %s (%+5.1f,%+5.1f) %s", n_txt, ess_txt, fmt_f1(rd), lo, hi, extra)]

xmin_f <- min(f_rows$lo, -25, na.rm = TRUE) - 2
xmax_f <- max(f_rows$hi,  38, na.rm = TRUE) + 2

grp_order <- c(
  "1. Clinical Estimators & Cohorts (MIMIC)",
  "2. Entry, Timing, Missingness & BG (OW)",
  "3a. Coding-Rule Between-Group RDs (OW)",
  "3b. Within-Stay Paired Rule Shift (Uncorrob. - AC-IMV)",
  "4. Exploratory Subgroups (Subgroup-Bal. OW)",
  "5. External eICU-CRD Context (OW, Hosp CI)"
)
f_rows[, Group := factor(Group, levels = grp_order)]
f_rows[, estimand_kind := ifelse(Group == "3b. Within-Stay Paired Rule Shift (Uncorrob. - AC-IMV)", "PairedShift", "BetweenRD")]
vline_prim_df <- data.table(Group = factor(grp_order[grp_order != "3b. Within-Stay Paired Rule Shift (Uncorrob. - AC-IMV)"], levels = grp_order), xint = r_f72$rd_or_md)
p2 <- ggplot(f_rows, aes(x = rd, y = Label, color = Group)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey30", linewidth = 0.65) +
  geom_vline(data = vline_prim_df, aes(xintercept = xint), linetype = "dotted", color = "#1F5A99", linewidth = 0.60) +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0.28, linewidth = 0.65) +
  geom_point(aes(size = hi_lit, shape = estimand_kind)) +
  geom_text(aes(x = xmax_f + 3.0, label = stats_txt), hjust = 0, size = 2.50, color = "#000000", family = "mono") +
  facet_grid(Group ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_size_manual(values = c("FALSE" = 2.1, "TRUE" = 3.4), guide = "none") +
  scale_shape_manual(
    values = c("BetweenRD" = 16, "PairedShift" = 18),
    labels = c(
      "BetweenRD"   = sprintf("Circle: Between-group RD (BiPAP/NIV minus HFNC, pp; dotted blue line = primary AC-IMV RD %+.2f pp)", r_f72$rd_or_md),
      "PairedShift" = "Diamond (3b): Within-stay paired rule shift (Tested uncorroborated minus AC-IMV, pp; ref = 0; >0 = wider RD under uncorroborated rule)"
    ),
    name = NULL
  ) +
  scale_color_manual(values = c("#1F5A99", "#2E7D32", "#B2182B", "#7A0177", "#5E4FA2", "#D95F02"), guide = "none") +
  scale_x_continuous(limits = c(xmin_f, xmax_f + 96), breaks = seq(-30, 40, 10)) +
  coord_cartesian(clip = "off") +
  labs(
    title = "72-Hour Composite Failure Risk Difference Across Estimators, Coding Rules, Subgroups & eICU (B=2,000)",
    subtitle = sprintf("Primary coding-rule identity: %+.2f (tested uncorroborated rule) - (%+.2f, AC-IMV) = %+.2f pp paired shift. Subgroups (Section 4) are exploratory (66-col residual max|SMD| up to %.3f).", s_f72[analysis == s10a_name]$rd_or_md[1L], r_f72$rd_or_md, pc_f72$paired_diff_naive_minus_acimv_pp, max(sub_dt$within_max_smd_design66, na.rm = TRUE)),
    x = "Percentage Points (pp; 95% Cluster Bootstrap CI) — Sections 1, 2, 3a, 4, 5: Between-Group RD | Section 3b: Within-Stay Paired Rule Shift", y = NULL
  ) +
  guides(shape = guide_legend(ncol = 1, override.aes = list(size = 3.0, color = c("#1F5A99", "#7A0177")))) +
  theme_classic(base_size = 9.2) +
  theme(
    legend.position = "bottom", legend.justification = "left",
    legend.text = element_text(size = 7.7, color = "grey15"),
    plot.title.position = "plot", plot.margin = margin(8, 20, 8, 8),
    strip.placement = "outside",
    strip.text.y.left = element_text(angle = 0, face = "bold", hjust = 0, size = 7.5, color = "grey15"),
    strip.background = element_rect(fill = "grey94", color = NA),
    axis.text.y = element_text(size = 7.6, color = "grey10"),
    plot.title = element_text(face = "bold", size = 10.4),
    plot.subtitle = element_text(size = 7.8, color = "grey25"),
    panel.spacing = unit(0.42, "lines")
  )

agg_png(file.path(V26_FIG, "Figure_S2_Sensitivity_Subgroup_and_eICU_Forest.png"), width = 16.4, height = 16.2, units = "in", res = 300)
print(p2)
dev.off()

# ==============================================================================
# FIGURE 3: Exploratory Interval Airway-Event Dynamics (Exact 7-d vs Hosp Identities) + Expanded Signed QBA
# ==============================================================================
pw_dt[, win_f := factor(window, levels = rev(window))]
pw_dt[, dir_col := ifelse(reint_inc_rd >= 0, "Higher in BiPAP (>0)", "Higher in HFNC (<0)")]
fmt_s1 <- function(x) {
  vapply(x, function(v) {
    if (!is.finite(v)) return("NA")
    if (v < 0 && abs(round(v, 1)) < 1e-9) sprintf("%.2f", v)
    else if (abs(v) < 0.005) "0.0"
    else sprintf("%+.1f", v)
  }, character(1L))
}
pw_dt[, lbl_txt := sprintf("%s pp (%s, %s)", fmt_s1(reint_inc_rd), fmt_s1(reint_lo), fmt_s1(reint_hi))]

r_hfd   <- bi_out[outcome_col == "hfd_28"]
r_ifd   <- bi_out[outcome_col == "ifd_28"]
r_vfd   <- bi_out[outcome_col == "vfd_28"]
r_vfdnt <- bi_out[outcome_col == "vfd_28_no_trach"]
c6_re   <- cif_dt[hour == 6L]$rd_reint_pct
cxr_n   <- sub("^(n=[0-9]+).*", "\\1", cxr_bal[Finding == "CXR: Pulmonary Edema / Fluid Overload"]$Denom)

p3A <- ggplot(pw_dt, aes(x = reint_inc_rd, y = win_f, color = dir_col)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey30", linewidth = 0.65) +
  geom_errorbar(aes(xmin = reint_lo, xmax = reint_hi), orientation = "y", width = 0.24, linewidth = 0.85) +
  geom_point(size = 3.2) +
  annotate("label", x = 0.65, y = "72-168 h", hjust = 0, vjust = 0.5, size = 2.25, fill = alpha("white", 0.92), color = "grey20", linewidth = 0.25,
           label = { lp <- fread(file.path(V26_RES, "mimic_late_72_168h_person_time_v26.csv")); sprintf("72-168 h OW ICU obs:\nBiPAP %.1f vs HFNC %.1f h/adm\n(initial OW denom.; not\nconditional 72-h risk)", lp[arm_detail=="BiPAP"]$ow_icu_hr_per_adm, lp[arm_detail=="HFNC"]$ow_icu_hr_per_adm) }) +
  geom_text(aes(label = lbl_txt),
            vjust = -1.05, size = 2.70, color = "grey15", fontface = "bold") +
  scale_color_manual(values = c("Higher in BiPAP (>0)" = "#B2182B", "Higher in HFNC (<0)" = "#1F5A99")) +
  scale_x_continuous(limits = c(min(pw_dt$reint_lo) - 3, max(pw_dt$reint_hi) + 3), breaks = seq(-15, 15, 5)) +
  labs(
    title = "A. Exploratory Interval AC-IMV Airway-Event RD Across Time",
    subtitle = sprintf("7-d identity: 0-72h (%+.2f) + 72-168h (%+.2f) = 7-d (%+.2f pp) | Hosp: 0-72h (%+.2f) + >72h (%+.2f) = %+.2f pp\n0-6h cum. %+.1f pp | Day-28 Free-Days MD: VFD %+.1f d (excl. 'Tracheostomy' spans %+.1f) | IFD %+.1f d | HFD %+.1f d",
                       r_r72$rd_or_md, r_r72168$rd_or_md, r_r7d$rd_or_md,
                       r_r72$rd_or_md, r_ra72$rd_or_md, r_re$rd_or_md,
                       c6_re, r_vfd$rd_or_md, r_vfdnt$rd_or_md, r_ifd$rd_or_md, r_hfd$rd_or_md),
    x = "Interval Incremental AC-IMV Event RD: BiPAP minus HFNC (pp, 95% CI; Unconditional Initial Denom.)",
    y = "Post-Confirmation (T) Time Window", color = NULL
  ) +
  theme_classic(base_size = 9.6) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 10.4),
        plot.subtitle = element_text(size = 7.6, color = "grey25"), plot.margin = margin(8, 12, 8, 8))

# Panel B: Continuous Expanded Signed QBA Bias Surface (incl. Beta_U = 0 row -> zero blank gap!)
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

p3B <- ggplot() +
  geom_tile(data = qba_tile, aes(x = delta_U_pct, y = effect_U_pp, fill = bias_adjusted_rd_pp), color = "white", linewidth = 0.45, width = 5, height = 10) +
  geom_text(data = qba_tile, aes(x = delta_U_pct, y = effect_U_pp, label = sprintf("%+.1f", bias_adjusted_rd_pp)), size = 2.25, color = "grey15") +
  geom_hline(yintercept = 0, color = "grey45", linewidth = 0.35, alpha = 0.5) +
  geom_vline(xintercept = 0, color = "grey45", linewidth = 0.35, alpha = 0.5) +
  geom_contour(data = qba_smooth, aes(x = delta_U_pct, y = effect_U_pp, z = rd_adj), breaks = 0, color = "#111111", linewidth = 0.90, alpha = 0.85) +
  geom_contour(data = qba_smooth, aes(x = delta_U_pct, y = effect_U_pp, z = ci_lo_adj), breaks = 0, color = "#6A3D9A", linetype = "dashed", linewidth = 0.85, alpha = 0.90) +
  geom_vline(xintercept = cxr_ed_diff, linetype = "dotted", color = "#1F5A99", linewidth = 0.85) +
  geom_vline(xintercept = cxr_pn_diff, linetype = "dotted", color = "#D95F02", linewidth = 0.85) +
  scale_fill_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0, limits = c(-15, 15), oob = scales::squish, name = "Bias-Adj\nRD (pp)") +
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
  theme(plot.title = element_text(face = "bold", size = 10.6), plot.subtitle = element_text(size = 7.9, color = "grey25"),
        plot.margin = margin(8, 10, 8, 12))

fig3 <- p3A + p3B + plot_layout(widths = c(1.0, 1.32))
agg_png(file.path(V26_FIG, "Figure_S3_Interval_Airway_and_QBA.png"), width = 14.2, height = 5.9, units = "in", res = 300)
print(fig3)
dev.off()

cat("Generated Supplementary Figures S1, S2, and S3 (300 DPI) successfully!\n")


step_done("Step_12_render_supp_figures_S1_S2_S3", .t_step_start, "outputs/figures/Figure_S1..S3_*.png")
