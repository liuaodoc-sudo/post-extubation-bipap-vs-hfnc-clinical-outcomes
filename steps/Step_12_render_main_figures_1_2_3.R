# ==============================================================================
# Step_12_render_main_figures_1_2_3：绘制 3 张正文主图（Figure 1、Figure 2、Figure 3）
#
# 【复现说明】
#   - 连接数据库 : 无（纯读取 Step_06 + Step_07 结果表）
#   - 前置步骤   : Step_06 + Step_07
#   - 对应图表   : Main Figure 1（流程图与临床时间轴）
#                  Main Figure 2（0-168 h 累积风险曲线、15 时点同时置信带与在室状态条）
#                  Main Figure 3（22 行临床敏感性、气道编码对比、探索性亚组与 eICU 森林图）
#   - 输出格式   : 300-DPI PNG / SVG / PDF（Figure 1 & 2 另含 600-DPI TIFF）
#   - 预计耗时   : 约 15-25 秒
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
step_banner("Step_12_render_main_figures_1_2_3", "绘制 3 张正文主图（Figure 1、Figure 2、Figure 3）", "outputs/figures/ 中生成 Figure_1、Figure_2、Figure_3 全套投稿级文件")

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(patchwork)
  library(ragg)
  library(svglite)
  library(jsonlite)
  library(grid)
})

res_dir <- file.path(V26_OUT_ROOT, "results")
fig_dir <- FIG_OUT_DIR
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

COL_BIPAP <- "#1F5A99"
COL_HFNC  <- "#D95F02"
COL_BAND  <- "#7A4988"
COL_BOX   <- "#F4F7FA"
COL_BORD  <- "#3B5B7C"
COL_EXCL  <- "#FFF7F3"
COL_EXBD  <- "#B85C38"
COL_ZONE1 <- "#EEF2F6"
COL_ZONE2 <- "#FEF4E8"
COL_ZONE3 <- "#EDF6F0"
COL_TEXT  <- "#1B2430"
COL_MUTED <- "#4B5563"

# ==============================================================================
# MAIN FIGURE 1: Cohort Selection Flow (Panel a) + Clinical Timeline (Panel b)
# ==============================================================================
main_boxes <- data.table(
  id   = c("s1", "s2", "s3", "s4", "s5", "s6"),
  xmin = rep(0.15, 6),
  xmax = rep(5.75, 6),
  ymin = c(9.10, 7.60, 6.10, 4.60, 3.10, 1.65),
  ymax = c(10.10, 8.60, 7.10, 5.60, 4.10, 2.60),
  fill = c("#EAF0F6", COL_BOX, COL_BOX, COL_BOX, COL_BOX, "#E8F1FA"),
  bord = c("#2C4A6E", COL_BORD, COL_BORD, COL_BORD, COL_BORD, COL_BIPAP),
  lbl  = c(
    "34,148 adult ICU stays\nAny invasive ventilation in MIMIC-IV (2008-2022)",
    "23,302 deduplicated hospitalizations\nFirst continuous IMV >=12 h (unit changes to hospitalizations)",
    "14,394 hospitalizations alive in ICU >2 h\nIdentifiable extubation; no early NIV/HFNC or tracheostomy",
    "1,276 delayed support cues (>2 to 72 h)\nFirst qualifying BiPAP, CPAP, or HFNC cue after extubation",
    "1,077 clinically eligible confirmed hospitalizations\nConfirmed support without pre-confirmation hard exit",
    "862 hospitalizations with respiratory abnormalities\nSecondary total-NIV cohort (549 NIV; 313 HFNC)"
  )
)

v_arrows <- data.table(
  x    = rep(2.95, 5),
  y    = c(9.10, 7.60, 6.10, 4.60, 3.10),
  yend = c(8.62, 7.12, 5.62, 4.12, 2.62)
)

excl_boxes <- data.table(
  xmin = rep(6.35, 5),
  xmax = rep(11.85, 5),
  ymid = c(7.35, 5.85, 4.35, 2.85, 1.44),
  half = c(0.56, 0.36, 0.54, 0.36, 0.42),
  lbl  = c(
    "Excluded (n = 8,908): 4,601 died/exited/reintubated <=2 h;\n1,575 prior tracheostomy; 853 early NIV/HFNC <=2 h;\n1,879 unconfirmed ventilator-segment endings only",
    "No delayed (>2 to 72 h) noninvasive support cue\n(n = 13,118 hospitalizations)",
    "Excluded (n = 199): 113 unconfirmed/conflict cues;\n53 unplanned/prior extubation; 3 hard exit <=T;\n1 airway contamination; 29 clinical exclusions",
    "No documented pre-cue respiratory abnormality\n(n = 215 hospitalizations)",
    "Excluded initial CPAP (n = 191 hospitalizations)\nIncluded in secondary total-NIV cohort"
  )
)
excl_boxes[, `:=`(ymin = ymid - half, ymax = ymid + half)]

arm_boxes <- data.table(
  xmin = c(0.15, 3.05),
  xmax = c(2.85, 5.75),
  ymin = c(0.28, 0.28),
  ymax = c(1.06, 1.06),
  fill = c("#E8F0FA", "#FEF1E6"),
  bord = c(COL_BIPAP, COL_HFNC),
  col  = c(COL_BIPAP, "#A64300"),
  lbl  = c(
    "BiPAP: n = 358\nhospitalizations",
    "HFNC: n = 313\nhospitalizations"
  )
)

p1_flow <- ggplot() +
  annotate("rect", xmin = 6.35, xmax = 11.85, ymin = 8.32, ymax = 9.38,
           fill = "#F3F0FA", color = COL_BAND, linewidth = 0.45) +
  annotate("text", x = 9.10, y = 8.85,
           label = "Unit changes from ICU stays (34,148) to deduplicated\nhospitalizations (23,302; earliest stay >=12 h IMV).\nPrimary cohort: 671 hospitalizations in 665 adults.",
           size = 2.02, color = COL_TEXT, lineheight = 1.15, family = "sans") +
  annotate("segment", x = 2.95, xend = 6.33, y = 8.85, yend = 8.85,
           color = COL_BAND, linewidth = 0.45, linetype = "dashed") +
  geom_rect(data = main_boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill, color = bord),
            linewidth = 0.55) +
  scale_fill_identity() +
  scale_color_identity() +
  geom_text(data = main_boxes, aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = lbl),
            size = 2.02, color = COL_TEXT, lineheight = 1.15, family = "sans") +
  geom_rect(data = excl_boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = COL_EXCL, color = COL_EXBD, linewidth = 0.45) +
  geom_text(data = excl_boxes, aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = lbl),
            size = 1.98, color = COL_TEXT, lineheight = 1.13, family = "sans") +
  geom_rect(data = arm_boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill, color = bord),
            linewidth = 0.70) +
  geom_text(data = arm_boxes, aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = lbl, color = col),
            size = 2.15, fontface = "bold", lineheight = 1.15, family = "sans") +
  geom_segment(data = v_arrows, aes(x = x, xend = x, y = y, yend = yend),
               color = COL_BORD, linewidth = 0.52,
               arrow = arrow(length = unit(1.5, "mm"), type = "closed")) +
  annotate("segment", x = 2.95, xend = 2.95, y = 1.65, yend = 1.22, color = COL_BIPAP, linewidth = 0.52) +
  annotate("segment", x = 1.50, xend = 4.40, y = 1.22, yend = 1.22, color = COL_BIPAP, linewidth = 0.52) +
  annotate("segment", x = 1.50, xend = 1.50, y = 1.22, yend = 1.08, color = COL_BIPAP, linewidth = 0.52,
           arrow = arrow(length = unit(1.5, "mm"), type = "closed")) +
  annotate("segment", x = 4.40, xend = 4.40, y = 1.22, yend = 1.08, color = COL_HFNC, linewidth = 0.52,
           arrow = arrow(length = unit(1.5, "mm"), type = "closed")) +
  geom_segment(data = excl_boxes, aes(x = 2.95, xend = 6.33, y = ymid, yend = ymid),
               color = COL_EXBD, linewidth = 0.46,
               arrow = arrow(length = unit(1.4, "mm"), type = "closed")) +
  coord_cartesian(xlim = c(0, 12), ylim = c(0.10, 10.35), expand = FALSE, clip = "off") +
  labs(title = "a   Cohort selection from MIMIC-IV v3.1 (2008-2022)") +
  theme_void(base_size = 7.5, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 8.4, color = COL_TEXT, hjust = 0, margin = margin(b = 3, l = 4)),
    plot.margin = margin(4, 4, 2, 4)
  )

zones <- data.table(
  xmin = c(0.45, 2.55, 6.55),
  xmax = c(2.55, 6.55, 11.55),
  ymin = c(1.60, 1.60, 1.60),
  ymax = c(3.45, 3.45, 3.45),
  fill = c(COL_ZONE1, COL_ZONE2, COL_ZONE3),
  bord = c("#9AA8B8", "#D99B52", "#4B8B6B")
)

milestones <- data.table(
  x = c(0.45, 2.55, 5.15, 6.55, 7.80, 9.05, 10.30, 11.55),
  top_lbl = c(
    "Extubation\n(E)",
    "2 h after\nextubation",
    "First support\ncue (C)",
    "Confirmation\n(T = Time Zero)",
    "6 h\npost-T",
    "72 h\npost-T",
    "7 days\n(168 h)",
    "Day 28\npost-T"
  ),
  is_t0 = c(FALSE, FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE)
)

p1_time <- ggplot() +
  geom_rect(data = zones, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill, color = bord),
            linewidth = 0.45) +
  scale_fill_identity() +
  scale_color_identity() +
  annotate("text", x = 1.50, y = 3.12, label = "0-2 h washout", fontface = "bold",
           size = 2.15, color = COL_TEXT, family = "sans") +
  annotate("text", x = 1.50, y = 2.28,
           label = "No recorded NIV/HFNC\nBaseline vitals & O2\n(not assumed stable)",
           size = 1.95, color = COL_MUTED, lineheight = 1.15, family = "sans") +
  annotate("text", x = 4.55, y = 3.12, label = "Delayed window (>2 to 72 h post-extubation)",
           fontface = "bold", size = 2.15, color = "#8A4B08", family = "sans") +
  annotate("text", x = 4.55, y = 2.28,
           label = "Respiratory abnormalities measured strictly < C\nHard exits screened through <= T\nCue C may coincide with or precede confirmation T",
           size = 1.95, color = COL_TEXT, lineheight = 1.15, family = "sans") +
  annotate("text", x = 9.05, y = 3.12, label = "Outcome follow-up strictly after confirmation (> T)",
           fontface = "bold", size = 2.15, color = "#1F5E3B", family = "sans") +
  annotate("text", x = 9.05, y = 2.28,
           label = "6 h: Exploratory early-timing milestone; 72 h: Primary composite\n7 d: Cumulative risk & ICU location; Day 28: Linked death & VFD",
           size = 1.95, color = COL_TEXT, lineheight = 1.15, family = "sans") +
  annotate("segment", x = 0.35, xend = 11.78, y = 1.22, yend = 1.22,
           color = COL_TEXT, linewidth = 0.72,
           arrow = arrow(length = unit(1.9, "mm"), type = "closed")) +
  geom_segment(data = milestones, aes(x = x, xend = x, y = 1.60, yend = 1.22),
               color = ifelse(milestones$is_t0, COL_BIPAP, "#64748B"),
               linewidth = ifelse(milestones$is_t0, 0.70, 0.40),
               linetype = ifelse(milestones$is_t0, "solid", "dotted")) +
  geom_point(data = milestones, aes(x = x, y = 1.22),
             size = ifelse(milestones$is_t0, 2.7, 1.9),
             color = ifelse(milestones$is_t0, COL_BIPAP, COL_TEXT)) +
  geom_text(data = milestones, aes(x = x, y = 0.64, label = top_lbl),
            size = 2.02,
            fontface = ifelse(milestones$is_t0, "bold", "plain"),
            color = ifelse(milestones$is_t0, COL_BIPAP, COL_TEXT),
            lineheight = 1.10, family = "sans") +
  coord_cartesian(xlim = c(0, 12), ylim = c(0.05, 3.65), expand = FALSE, clip = "off") +
  labs(title = "b   Clinical timeline separating pre-cue eligibility assessment from post-confirmation follow-up") +
  theme_void(base_size = 7.5, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 8.4, color = COL_TEXT, hjust = 0, margin = margin(b = 3, l = 4)),
    plot.margin = margin(4, 4, 4, 4)
  )

fig1 <- p1_flow / p1_time + plot_layout(heights = c(2.48, 1.05))
w1_in <- 183 / 25.4
h1_in <- 162 / 25.4
f1_base <- file.path(fig_dir, "Figure_1_Cohort_Flow_and_Timeline")
svglite(paste0(f1_base, ".svg"), width = w1_in, height = h1_in); print(fig1); dev.off()
grDevices::cairo_pdf(paste0(f1_base, ".pdf"), width = w1_in, height = h1_in, family = "Arial"); print(fig1); dev.off()
agg_tiff(paste0(f1_base, ".tiff"), width = w1_in, height = h1_in, units = "in", res = 600); print(fig1); dev.off()
agg_png(paste0(f1_base, ".png"), width = w1_in, height = h1_in, units = "in", res = 300); print(fig1); dev.off()

# ==============================================================================
# MAIN FIGURE 2: 0-168 h Cumulative Risk + Simultaneous Band + ICU Strip
# ==============================================================================
cif_dt <- fread(file.path(res_dir, "mimic_bipap_ow_168h_curves_ci_v26.csv"))
sim_dt <- fread(file.path(res_dir, "mimic_bipap_ow_168h_simband_v26.csv"))
bi_out <- fread(file.path(res_dir, "mimic_primary_bipap_outcomes_v26.csv"))

r_f72 <- bi_out[outcome_col == "fail_72h_prim"][1L]
r_6h  <- cif_dt[hour == 6L]
r_72h <- cif_dt[hour == 72L]
r_168 <- cif_dt[hour == 168L]
s_6h  <- sim_dt[hour == 6L]
s_72h <- sim_dt[hour == 72L]

c_fail <- rbindlist(list(
  cif_dt[, .(hour, pct = bipap_fail_pct, lo = bipap_fail_lo, hi = bipap_fail_hi, Arm = "BiPAP (n = 358)")],
  cif_dt[, .(hour, pct = hfnc_fail_pct,  lo = hfnc_fail_lo,  hi = hfnc_fail_hi,  Arm = "HFNC (n = 313)")]
))
c_fail[, Arm := factor(Arm, levels = c("BiPAP (n = 358)", "HFNC (n = 313)"))]

x_breaks <- c(0, 6, 24, 48, 72, 120, 168)
x_expand <- expansion(mult = c(0.03, 0.04))

p2_curves <- ggplot(c_fail, aes(x = hour, y = pct, color = Arm, fill = Arm)) +
  geom_vline(xintercept = 6,  linetype = "dotted", color = "#7C8794", linewidth = 0.45) +
  geom_vline(xintercept = 72, linetype = "dashed", color = "#374151", linewidth = 0.55) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.16, color = NA) +
  geom_line(linewidth = 0.95) +
  geom_point(data = c_fail[hour %in% c(6, 72, 168)], size = 1.9, stroke = 0.4) +
  annotate("text", x = 8.5, y = 57.0,
           label = sprintf("6 h: %.1f%% vs %.1f%%\n(82/226 [36.3%%] of 72-h events)", r_6h$bipap_fail_pct, r_6h$hfnc_fail_pct),
           hjust = 0, vjust = 1, size = 2.15, color = COL_TEXT, lineheight = 1.15, family = "sans") +
  annotate("text", x = 74.5, y = 57.0,
           label = sprintf("72 h primary outcome: %.1f%% vs %.1f%%\nWeighted RD %+.2f pp (95%% CI %+.2f to %+.2f)",
                           r_72h$bipap_fail_pct, r_72h$hfnc_fail_pct, r_f72$rd_or_md, r_f72$ci_lo, r_f72$ci_hi),
           hjust = 0, vjust = 1, size = 2.15, fontface = "bold", color = COL_TEXT, lineheight = 1.15, family = "sans") +
  annotate("text", x = 166, y = 11.0,
           label = sprintf("7-day cumulative:\nHFNC %.1f%% vs BiPAP %.1f%%\n(late ICU observation differed)",
                           r_168$hfnc_fail_pct, r_168$bipap_fail_pct),
           hjust = 1, vjust = 0, size = 2.08, color = COL_MUTED, lineheight = 1.15, family = "sans") +
  scale_color_manual(values = c("BiPAP (n = 358)" = COL_BIPAP, "HFNC (n = 313)" = COL_HFNC)) +
  scale_fill_manual(values  = c("BiPAP (n = 358)" = COL_BIPAP, "HFNC (n = 313)" = COL_HFNC), guide = "none") +
  scale_x_continuous(limits = c(0, 168), breaks = x_breaks, expand = x_expand) +
  scale_y_continuous(limits = c(0, 59.5), breaks = seq(0, 50, 10), expand = expansion(mult = c(0, 0.02))) +
  labs(title = "a   Overlap-weighted cumulative risk of corroborated airway event or linkable death",
       x = NULL, y = "Cumulative risk (%)", color = NULL) +
  theme_classic(base_size = 7.5, base_family = "sans") +
  theme(
    axis.line = element_line(linewidth = 0.38, color = COL_TEXT),
    axis.ticks = element_line(linewidth = 0.35, color = COL_TEXT),
    axis.text = element_text(size = 6.8, color = COL_TEXT),
    axis.title.y = element_text(size = 7.4, color = COL_TEXT, margin = margin(r = 4)),
    legend.position = "top", legend.justification = "left",
    legend.text = element_text(size = 7.2, face = "bold", color = COL_TEXT),
    legend.margin = margin(0, 0, -2, 0), legend.key.width = unit(16, "pt"),
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", size = 8.2, color = COL_TEXT, margin = margin(b = 3)),
    plot.margin = margin(4, 8, 8.6, 6)
  )

p2_rd <- ggplot(sim_dt, aes(x = hour, y = rd_pp)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#374151", linewidth = 0.45) +
  geom_vline(xintercept = 6,  linetype = "dotted", color = "#7C8794", linewidth = 0.45) +
  geom_vline(xintercept = 72, linetype = "dashed", color = "#374151", linewidth = 0.55) +
  geom_ribbon(aes(ymin = sim_lo, ymax = sim_hi, fill = "15-time-point simultaneous 95% band"), alpha = 0.20) +
  geom_errorbar(aes(ymin = pt_lo, ymax = pt_hi), width = 2.0, linewidth = 0.45, color = COL_BIPAP) +
  geom_line(color = COL_BIPAP, linewidth = 0.72) +
  geom_point(size = 1.55, color = COL_BIPAP) +
  annotate("text", x = 166, y = 18.4,
           label = sprintf("Simultaneous 95%% band spans 0 at all 15 time points\n6 h: %+.1f to %+.1f pp; 72 h: %+.1f to %+.1f pp",
                           s_6h$sim_lo, s_6h$sim_hi, s_72h$sim_lo, s_72h$sim_hi),
           hjust = 1, vjust = 1, size = 2.10, color = COL_TEXT, lineheight = 1.15, family = "sans") +
  scale_fill_manual(values = c("15-time-point simultaneous 95% band" = COL_BAND)) +
  scale_x_continuous(limits = c(0, 168), breaks = x_breaks, expand = x_expand) +
  scale_y_continuous(limits = c(-18, 19.8), breaks = c(-15, -10, -5, 0, 5, 10, 15)) +
  labs(title = "b   Risk difference (BiPAP minus HFNC): pointwise 95% CIs (bars) and simultaneous band (shaded)",
       x = "Hours after first documented modality confirmation (T)", y = "Risk difference (pp)", fill = NULL) +
  theme_classic(base_size = 7.5, base_family = "sans") +
  theme(
    axis.line = element_line(linewidth = 0.38, color = COL_TEXT),
    axis.ticks = element_line(linewidth = 0.35, color = COL_TEXT),
    axis.text = element_text(size = 6.8, color = COL_TEXT),
    axis.title.x = element_text(size = 7.4, color = COL_TEXT, margin = margin(t = 3)),
    axis.title.y = element_text(size = 7.4, color = COL_TEXT, margin = margin(r = 4)),
    legend.position = "none",
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", size = 8.2, color = COL_TEXT, margin = margin(b = 3)),
    plot.margin = margin(4, 8, 3, 6)
  )

obs_breaks <- c(0, 24, 48, 72, 120, 168)
obs_sub <- cif_dt[hour %in% obs_breaks]
obs_sub[, `:=`(out_icu_n1 = atrisk_n1 - in_any_icu_n1, out_icu_n0 = atrisk_n0 - in_any_icu_n0)]
obs_long <- rbindlist(list(
  obs_sub[, .(hour, Row = "BiPAP in ICU (n)",     Arm = "BiPAP", lbl = as.character(in_any_icu_n1))],
  obs_sub[, .(hour, Row = "BiPAP out of ICU (n)", Arm = "BiPAP", lbl = as.character(out_icu_n1))],
  obs_sub[, .(hour, Row = "HFNC in ICU (n)",      Arm = "HFNC",  lbl = as.character(in_any_icu_n0))],
  obs_sub[, .(hour, Row = "HFNC out of ICU (n)",  Arm = "HFNC",  lbl = as.character(out_icu_n0))]
))
obs_long[, Row := factor(Row, levels = c("HFNC out of ICU (n)", "HFNC in ICU (n)", "BiPAP out of ICU (n)", "BiPAP in ICU (n)"))]

p2_obs <- ggplot(obs_long, aes(x = hour, y = Row, label = lbl, color = Arm)) +
  geom_text(size = 2.25, fontface = "bold", family = "sans") +
  scale_color_manual(values = c("BiPAP" = COL_BIPAP, "HFNC" = COL_HFNC), guide = "none") +
  scale_x_continuous(limits = c(0, 168), breaks = obs_breaks, expand = x_expand) +
  coord_cartesian(clip = "off") +
  labs(title = "c   Event-free hospitalizations by location (leaving ICU lowers airway surveillance; not automatically event-free)",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 7.2, base_family = "sans") +
  theme(panel.grid = element_blank(), axis.text.x = element_blank(), axis.ticks = element_blank(),
        axis.text.y = element_text(size = 6.5, face = "bold", color = COL_TEXT),
        plot.title.position = "plot", plot.title = element_text(face = "bold", size = 7.2, color = COL_MUTED, margin = margin(b = 2)),
        plot.margin = margin(2, 8, 4, 6))

fig2 <- p2_curves / p2_rd / p2_obs + plot_layout(heights = c(2.70, 1.95, 1.00))
w2_in <- 183 / 25.4
h2_in <- 158 / 25.4
f2_base <- file.path(fig_dir, "Figure_2_Cumulative_Risk_and_Simultaneous_Band")
svglite(paste0(f2_base, ".svg"), width = w2_in, height = h2_in); print(fig2); dev.off()
grDevices::cairo_pdf(paste0(f2_base, ".pdf"), width = w2_in, height = h2_in, family = "Arial"); print(fig2); dev.off()
agg_tiff(paste0(f2_base, ".tiff"), width = w2_in, height = h2_in, units = "in", res = 600); print(fig2); dev.off()
agg_png(paste0(f2_base, ".png"), width = w2_in, height = h2_in, units = "in", res = 300); print(fig2); dev.off()

# ==============================================================================
# MAIN FIGURE 3: 22-Row Forest Plot — Core Sensitivities, Airway-Coding Contrast,
#                Exploratory Subgroups & External eICU-CRD Context
# ==============================================================================
sens_dt <- fread(file.path(res_dir, "mimic_sensitivity_matrix_v26.csv"))
sub_dt  <- fread(file.path(res_dir, "mimic_subgroups_v26.csv"))
e_res   <- fread(file.path(res_dir, "eicu_stage2_outcomes_v26.csv"))
pc_dt   <- fread(file.path(res_dir, "mimic_paired_coding_diff_v26.csv"))
s2_json <- fromJSON(file.path(res_dir, "mimic_stage2_summary_v26.json"), simplifyVector = TRUE)

pc_f72 <- pc_dt[grepl("Composite Failure", endpoint)][1L]
s_f72  <- sens_dt[outcome_col == "fail_72h_prim"]
aow_f  <- s2_json$aow_augmented_ow$fail_72h

g1_lbl <- "1. Primary & Core\nClinical Sensitivities\n(MIMIC-IV)"
g2_lbl <- "2. Airway-Coding\nSensitivity\n(MIMIC-IV)"
g3_lbl <- "3. Exploratory\nSubgroups\n(Subgrp-Bal. OW)"
g4_lbl <- "4. External\nMulti-Center\n(eICU-CRD)"

mk_s <- function(grp, ana, lbl, hi_lit = FALSE) {
  r <- s_f72[analysis == ana][1L]
  data.table(Group = grp, Label = lbl, n = r$n_nz, rd = r$rd_or_md, lo = r$ci_lo, hi = r$ci_hi, hi_lit = hi_lit)
}

sub_rows <- rbindlist(list(
  sub_dt[subgroup_var == "co2_3cat", .(
    Group = g3_lbl,
    Label = fifelse(level == "1_Hypercap",    "Baseline CO2: Hypercapnia (PaCO2 >= 45 / PvCO2 >= 50)",
            fifelse(level == "2_NonHypercap", "Baseline CO2: Non-Hypercapnia", "Baseline CO2: Blood Gas Unmeasured")),
    n = n, rd = fail72_rd, lo = fail72_lo, hi = fail72_hi, hi_lit = FALSE
  )],
  sub_dt[subgroup_var == "adm_cat", .(
    Group = g3_lbl,
    Label = fifelse(level == "1_Medical",           "Admission Service: Medical",
            fifelse(level == "2_Surgical_Elective", "Admission Service: Elective Surgical", "Admission Service: Non-Elective/Urgent Surgical (Proxy)")),
    n = n, rd = fail72_rd, lo = fail72_lo, hi = fail72_hi, hi_lit = FALSE
  )],
  sub_dt[subgroup_var == "night_lbl", .(
    Group = g3_lbl,
    Label = fifelse(level == "1_Night_21_05h", "Onset Timing: Nighttime (21:00-05:59)", "Onset Timing: Daytime (06:00-20:59)"),
    n = n, rd = fail72_rd, lo = fail72_lo, hi = fail72_hi, hi_lit = FALSE
  )]
))

mk_e <- function(ana, oc, lbl) {
  r <- e_res[analysis == ana & outcome == oc][1L]
  data.table(Group = g4_lbl, Label = lbl, n = r$n, rd = r$rd_pp, lo = r$hosp_ci_lo, hi = r$hosp_ci_hi, hi_lit = FALSE)
}

s0a_name  <- s_f72[grepl("^S0a_Primary", analysis)]$analysis[1L]
s10a_name <- s_f72[grepl("^S10a_", analysis)]$analysis[1L]

f_rows <- rbindlist(list(
  mk_s(g1_lbl, s0a_name, "Primary: BiPAP (excl. CPAP) vs HFNC (Overlap Weighting)", TRUE),
  data.table(Group = g1_lbl, Label = "Estimator: Augmented Overlap Weighting (AOW)",
             n = r_f72$n, rd = aow_f$rd, lo = aow_f$ci_lo, hi = aow_f$ci_hi, hi_lit = FALSE),
  mk_s(g1_lbl, "S0c_TrimmedIPTW_ATE [0.05,0.95]",         "Estimator: Trimmed Stabilized IPTW [0.05, 0.95] (ATE)"),
  mk_s(g1_lbl, "S1a_Secondary_Total_NIV_vs_HFNC",         "Cohort: Secondary Total NIV (BiPAP + CPAP) vs HFNC"),
  mk_s(g1_lbl, "S2a_Explicit_1A_227194_Only",             "Extubation Anchor: Explicit Procedure Only (227194)"),
  mk_s(g1_lbl, "S4a_Strict_NoEarlyCue_C_eq_T",            "Timing: Simultaneous Cue and Confirmation (C = T)"),
  mk_s(g1_lbl, "S5c_MultiPath_ge2_HighSpec (Pars)",       "Severity: At Least Two Physiological Entry Criteria"),
  mk_s(g1_lbl, "S8_BiPAP_Label_Only_NoPairedParam (Pars)","Exposure: Explicit BiPAP Mask Label Only"),
  mk_s(g1_lbl, "S7c_FIXED_2008_2019_CXR_FullEra_MissInd", "Imaging: 2008-2019 Era Adjusted for Pre-Cue CXR"),
  mk_s(g2_lbl, s10a_name, "Uncorroborated Derived-Segment Rule (Between-Group RD)"),
  data.table(Group = g2_lbl,
             Label = "Within-Stay Paired Coding Shift (Uncorroborated minus Corroborated)",
             n = r_f72$n, rd = pc_f72$paired_diff_naive_minus_acimv_pp, lo = pc_f72$paired_ci_lo, hi = pc_f72$paired_ci_hi,
             hi_lit = TRUE),
  sub_rows,
  mk_e("eICU_Total_NIV_All26Hosp_Pars20",            "fail_lv1_72h", "eICU-CRD Total NIV, 26 Hospitals (Strict Level-1 Outcome)"),
  mk_e("eICU_Total_NIV_All26Hosp_Pars20",            "fail_lv3_72h", "eICU-CRD Total NIV, 26 Hospitals (Guarded Level-3 Outcome)"),
  mk_e("eICU_Strict_leT_BiPAP_19ContribHosp_Pars20", "fail_lv1_72h", "eICU-CRD Strict BiPAP, 19 Hospitals (Strict Level-1 Outcome)")
))

f_rows[, Label := factor(Label, levels = rev(Label))]
fmt_f1 <- function(x) {
  vapply(x, function(v) {
    r <- sign(v) * floor(abs(v) * 10 + 0.5000001) / 10
    if (abs(r) < 1e-9) "  0.0" else sprintf("%+5.1f", r)
  }, character(1L))
}
f_rows[, stats_txt := sprintf("n=%-3d  %s (%s to %s)", n, fmt_f1(rd), fmt_f1(lo), fmt_f1(hi))]

xmin_f <- min(f_rows$lo, -24, na.rm = TRUE) - 2
xmax_f <- max(f_rows$hi,  35, na.rm = TRUE) + 2
f_rows[, Group := factor(Group, levels = c(g1_lbl, g2_lbl, g3_lbl, g4_lbl))]
f_rows[, estimand_kind := ifelse(grepl("^Within-Stay Paired", as.character(Label)), "PairedShift", "BetweenRD")]

p3 <- ggplot(f_rows, aes(x = rd, y = Label, color = Group)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey30", linewidth = 0.65) +
  geom_vline(xintercept = r_f72$rd_or_md, linetype = "dotted", color = "#1F5A99", linewidth = 0.62) +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0.28, linewidth = 0.72) +
  geom_point(aes(size = hi_lit, shape = estimand_kind)) +
  geom_text(aes(x = xmax_f + 2.5, label = stats_txt), hjust = 0, size = 3.15, color = "#111111", family = "mono") +
  facet_grid(Group ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_size_manual(values = c("FALSE" = 2.4, "TRUE" = 3.6), guide = "none") +
  scale_shape_manual(
    values = c("BetweenRD" = 16, "PairedShift" = 18),
    labels = c(
      "BetweenRD"   = sprintf("Circles compare initial support groups (BiPAP/NIV minus HFNC, pp; dotted blue line = primary %+.2f pp)", r_f72$rd_or_md),
      "PairedShift" = "Diamond quantifies the within-hospitalization change in risk difference when the airway rule changes (reference = 0)"
    ),
    name = NULL
  ) +
  guides(shape = guide_legend(ncol = 1)) +
  scale_color_manual(values = c("#1F5A99", "#980043", "#5E4FA2", "#D95F02"), guide = "none") +
  scale_x_continuous(limits = c(xmin_f, xmax_f + 46), breaks = seq(-20, 30, 10), expand = c(0.01, 0.01)) +
  coord_cartesian(clip = "off") +
  labs(
    title = "Core Clinical Sensitivity Analyses, Airway-Coding Contrast, Exploratory Subgroups, and eICU-CRD Context",
    subtitle = "72-hour composite risk difference or paired coding shift (pp) with 95% cluster-bootstrap CIs (B = 2,000); Table S6B reports subgroup ESS, residual |SMD|, and interaction P values; Table S8 presents external results",
    x = "72-Hour Risk Difference or Paired Change in Risk Difference (Percentage Points)",
    y = NULL
  ) +
  theme_classic(base_size = 10.2) +
  theme(
    strip.placement = "outside",
    strip.background = element_rect(fill = "#F0F4F8", color = NA),
    strip.text.y.left = element_text(angle = 0, face = "bold", size = 8.8, hjust = 0, lineheight = 1.12),
    axis.text.y = element_text(size = 8.9, color = "grey15"),
    legend.position = "bottom", legend.location = "plot", legend.justification = "left",
    legend.text = element_text(size = 8.8),
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", size = 11.4, hjust = 0),
    plot.subtitle = element_text(size = 8.5, color = "grey30", hjust = 0),
    plot.margin = margin(10, 14, 10, 10)
  )

f3_base <- file.path(fig_dir, "Figure_3_Sensitivity_Subgroup_and_eICU_Forest")
svglite(paste0(f3_base, ".svg"), width = 13.4, height = 9.8); print(p3); dev.off()
grDevices::cairo_pdf(paste0(f3_base, ".pdf"), width = 13.4, height = 9.8, family = "Arial"); print(p3); dev.off()
agg_png(paste0(f3_base, ".png"), width = 13.4, height = 9.8, units = "in", res = 300); print(p3); dev.off()

cat("Successfully rendered Main Figures 1, 2, and 3!\n")
step_done("Step_12_render_main_figures_1_2_3", .t_step_start, "outputs/figures/Figure_1*, Figure_2*, Figure_3*")
