# ==============================================================================
# Step_13_render_main_figures_1_and_2：绘制 2 张正文主图（Figure 1 流程图与时间轴 + Figure 2 0-168 h 累积风险与同时置信带）
#
# 【新手复现说明】
#   - 连接数据库 : 无（纯读取 Step_07 结果表）
#   - 参考 SQL   : 无
#   - 前置步骤   : Step_07
#   - 对应图表   : Main Figure 1 & Main Figure 2（PNG 300-DPI / SVG / PDF / TIFF 600-DPI）
#   - 预计耗时   : 约 10-20 秒
#   - 成功标志   : outputs/figures/ 中生成 Figure_1 和 Figure_2 的 PNG / SVG / PDF / TIFF 全套投稿级文件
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
step_banner("Step_13_render_main_figures_1_and_2", "绘制 2 张正文主图（Figure 1 流程图与时间轴 + Figure 2 0-168 h 累积风险与同时置信带）", "outputs/figures/ 中生成 Figure_1 和 Figure_2 的 PNG / SVG / PDF / TIFF 全套投稿级文件")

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

# Restrained colorblind-safe clinical palette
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
# FIGURE 1: Cohort Selection Flow (Panel a) + Clinical Study Timeline (Panel b)
# ==============================================================================
# 6 main boxes along left trunk x in [0.15, 5.75] (center = 2.95)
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

# Vertical down arrows strictly between main boxes (trunk at x = 2.95)
v_arrows <- data.table(
  x    = rep(2.95, 5),
  y    = c(9.10, 7.60, 6.10, 4.60, 3.10),
  yend = c(8.62, 7.12, 5.62, 4.12, 2.62)
)

# Horizontal branch y positions = exact midpoints of vertical stems between boxes!
# Stem 1-2: 8.85 (unit-shift callout)
# Stem 2-3: 7.35 (excl 8,908)
# Stem 3-4: 5.85 (excl 13,118)
# Stem 4-5: 4.35 (excl 199)
# Stem 5-6: 2.85 (excl 215)
# Stem 6-arms: 1.32 (excl 191 CPAP)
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
    "Excluded initial CPAP (n = 191 hospitalizations)\nDistinct clinical phenotype; poor covariate overlap"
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
  # Unit transition callout strictly horizontal from stem 1-2 (y = 8.85)
  annotate("rect", xmin = 6.35, xmax = 11.85, ymin = 8.32, ymax = 9.38,
           fill = "#F3F0FA", color = COL_BAND, linewidth = 0.45) +
  annotate("text", x = 9.10, y = 8.85,
           label = "Unit changes from ICU stays (34,148) to deduplicated\nhospitalizations (23,302; earliest stay >=12 h IMV).\nPrimary cohort: 671 hospitalizations in 665 adults.",
           size = 2.02, color = COL_TEXT, lineheight = 1.15, family = "sans") +
  annotate("segment", x = 2.95, xend = 6.33, y = 8.85, yend = 8.85,
           color = COL_BAND, linewidth = 0.45, linetype = "dashed") +
  # Main boxes
  geom_rect(data = main_boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill, color = bord),
            linewidth = 0.55) +
  scale_fill_identity() +
  scale_color_identity() +
  geom_text(data = main_boxes, aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = lbl),
            size = 2.02, color = COL_TEXT, lineheight = 1.15, family = "sans") +
  # Exclusion boxes
  geom_rect(data = excl_boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = COL_EXCL, color = COL_EXBD, linewidth = 0.45) +
  geom_text(data = excl_boxes, aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = lbl),
            size = 1.98, color = COL_TEXT, lineheight = 1.13, family = "sans") +
  # Primary arm boxes
  geom_rect(data = arm_boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill, color = bord),
            linewidth = 0.70) +
  geom_text(data = arm_boxes, aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = lbl, color = col),
            size = 2.15, fontface = "bold", lineheight = 1.15, family = "sans") +
  # Clean footer caption under primary arm boxes
  annotate("text", x = 2.95, y = 0.05,
           label = "Primary analysis cohort: 671 hospitalizations in 665 adults (overlap ESS: 214.8 vs 200.8)",
           size = 1.95, fontface = "italic", color = COL_MUTED, family = "sans") +
  # Vertical arrows down main trunk
  geom_segment(data = v_arrows, aes(x = x, xend = x, y = y, yend = yend),
               color = COL_BORD, linewidth = 0.52,
               arrow = arrow(length = unit(1.5, "mm"), type = "closed")) +
  # Split connector from box 6 (y = 1.65) -> y = 1.22 -> arms (y = 1.08), cleanly below CPAP branch (y = 1.44)
  annotate("segment", x = 2.95, xend = 2.95, y = 1.65, yend = 1.22, color = COL_BIPAP, linewidth = 0.52) +
  annotate("segment", x = 1.50, xend = 4.40, y = 1.22, yend = 1.22, color = COL_BIPAP, linewidth = 0.52) +
  annotate("segment", x = 1.50, xend = 1.50, y = 1.22, yend = 1.08, color = COL_BIPAP, linewidth = 0.52,
           arrow = arrow(length = unit(1.5, "mm"), type = "closed")) +
  annotate("segment", x = 4.40, xend = 4.40, y = 1.22, yend = 1.08, color = COL_HFNC, linewidth = 0.52,
           arrow = arrow(length = unit(1.5, "mm"), type = "closed")) +
  # Strictly horizontal branch arrows to exclusions from exact stem midpoints
  geom_segment(data = excl_boxes, aes(x = 2.95, xend = 6.33, y = ymid, yend = ymid),
               color = COL_EXBD, linewidth = 0.46,
               arrow = arrow(length = unit(1.4, "mm"), type = "closed")) +
  coord_cartesian(xlim = c(0, 12), ylim = c(-0.18, 10.35), expand = FALSE, clip = "off") +
  labs(title = "a   Cohort selection from MIMIC-IV v3.1 (2008-2022)") +
  theme_void(base_size = 7.5, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 8.4, color = COL_TEXT, hjust = 0, margin = margin(b = 3, l = 4)),
    plot.margin = margin(4, 4, 2, 4)
  )

# Panel b: Clinical timeline schematic with generously padded zones and zero header overlap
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
    "First support\nclue (C)",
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
  # Zone headers comfortably inside each box
  annotate("text", x = 1.50, y = 3.12, label = "0-2 h washout", fontface = "bold",
           size = 2.15, color = COL_TEXT, family = "sans") +
  annotate("text", x = 1.50, y = 2.28,
           label = "No recorded NIV/HFNC\nBaseline vitals & O2\n(not assumed stable)",
           size = 1.95, color = COL_MUTED, lineheight = 1.15, family = "sans") +
  annotate("text", x = 4.55, y = 3.12, label = "Delayed window (>2 to 72 h post-extubation)",
           fontface = "bold", size = 2.15, color = "#8A4B08", family = "sans") +
  annotate("text", x = 4.55, y = 2.28,
           label = "Respiratory abnormalities measured strictly < C\nHard exits screened through <= T\nC = T in 593/671 (88.4%); C < T in 78/671",
           size = 1.95, color = COL_TEXT, lineheight = 1.15, family = "sans") +
  annotate("text", x = 9.05, y = 3.12, label = "Outcome follow-up strictly after confirmation (> T)",
           fontface = "bold", size = 2.15, color = "#1F5E3B", family = "sans") +
  annotate("text", x = 9.05, y = 2.28,
           label = "6 h: 82/226 (36.3%) of 72-h events; 72 h: Primary composite\n7 d: Cumulative risk & ICU location; Day 28: Linked death & VFD",
           size = 1.95, color = COL_TEXT, lineheight = 1.15, family = "sans") +
  # Main timeline axis arrow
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
  labs(title = "b   Clinical timeline separating pre-clue eligibility assessment from post-confirmation follow-up") +
  theme_void(base_size = 7.5, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 8.4, color = COL_TEXT, hjust = 0, margin = margin(b = 3, l = 4)),
    plot.margin = margin(4, 4, 4, 4)
  )

fig1 <- p1_flow / p1_time + plot_layout(heights = c(2.55, 1.05))

width_mm <- 183
h1_mm <- 166
w1_in <- width_mm / 25.4
h1_in <- h1_mm / 25.4


f1_base <- file.path(fig_dir, "Figure_1_Cohort_Flow_and_Timeline_v2.9_Clinical")
svglite(paste0(f1_base, ".svg"), width = w1_in, height = h1_in)
print(fig1)
dev.off()
grDevices::cairo_pdf(paste0(f1_base, ".pdf"), width = w1_in, height = h1_in, family = "Arial")
print(fig1)
dev.off()
agg_tiff(paste0(f1_base, ".tiff"), width = w1_in, height = h1_in, units = "in", res = 600)
print(fig1)
dev.off()
agg_png(paste0(f1_base, ".png"), width = w1_in, height = h1_in, units = "in", res = 300)
print(fig1)
dev.off()

# ==============================================================================
# FIGURE 2: Simplified 0-168 h Cumulative Composite Risk + 15-pt Simultaneous Band
#           + Compact ICU vs Outside-ICU Event-Free Observation Strip
# ==============================================================================
cif_dt <- fread(file.path(res_dir, "mimic_bipap_ow_168h_curves_ci_v26.csv"))
sim_dt <- fread(file.path(res_dir, "mimic_bipap_ow_168h_simband_v26.csv"))
bi_out <- fread(file.path(res_dir, "mimic_primary_bipap_outcomes_v26.csv"))

r_f72 <- bi_out[outcome_col == "fail_72h_prim"]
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
  labs(
    title = "a   Overlap-weighted cumulative risk of corroborated airway event or linkable death",
    x = NULL,
    y = "Cumulative risk (%)",
    color = NULL
  ) +
  theme_classic(base_size = 7.5, base_family = "sans") +
  theme(
    axis.line = element_line(linewidth = 0.38, color = COL_TEXT),
    axis.ticks = element_line(linewidth = 0.35, color = COL_TEXT),
    axis.text = element_text(size = 6.8, color = COL_TEXT),
    axis.title.y = element_text(size = 7.4, color = COL_TEXT, margin = margin(r = 4)),
    legend.position = "top",
    legend.justification = "left",
    legend.text = element_text(size = 7.2, face = "bold", color = COL_TEXT),
    legend.margin = margin(0, 0, -2, 0),
    legend.key.width = unit(16, "pt"),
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
  labs(
    title = "b   Risk difference (BiPAP minus HFNC): pointwise 95% CIs (bars) and simultaneous band (shaded)",
    x = "Hours after first documented modality confirmation (T)",
    y = "Risk difference (pp)",
    fill = NULL
  ) +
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
obs_sub[, `:=`(
  out_icu_n1 = atrisk_n1 - in_any_icu_n1,
  out_icu_n0 = atrisk_n0 - in_any_icu_n0
)]
obs_long <- rbindlist(list(
  obs_sub[, .(hour, Row = "BiPAP in ICU (n)",      Arm = "BiPAP", lbl = as.character(in_any_icu_n1))],
  obs_sub[, .(hour, Row = "BiPAP out of ICU (n)",  Arm = "BiPAP", lbl = as.character(out_icu_n1))],
  obs_sub[, .(hour, Row = "HFNC in ICU (n)",       Arm = "HFNC",  lbl = as.character(in_any_icu_n0))],
  obs_sub[, .(hour, Row = "HFNC out of ICU (n)",   Arm = "HFNC",  lbl = as.character(out_icu_n0))]
))
obs_long[, Row := factor(Row, levels = c(
  "HFNC out of ICU (n)",
  "HFNC in ICU (n)",
  "BiPAP out of ICU (n)",
  "BiPAP in ICU (n)"
))]

p2_obs <- ggplot(obs_long, aes(x = hour, y = Row, label = lbl, color = Arm)) +
  geom_text(size = 2.25, fontface = "bold", family = "sans") +
  scale_color_manual(values = c("BiPAP" = COL_BIPAP, "HFNC" = COL_HFNC), guide = "none") +
  scale_x_continuous(limits = c(0, 168), breaks = obs_breaks, expand = x_expand) +
  coord_cartesian(clip = "off") +
  labs(
    title = "c   Event-free hospitalizations by location (leaving ICU lowers airway surveillance; not automatically event-free)",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 7.2, base_family = "sans") +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_blank(),
    axis.ticks = element_blank(),
    axis.text.y = element_text(size = 6.5, face = "bold", color = COL_TEXT),
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", size = 7.2, color = COL_MUTED, margin = margin(b = 2)),
    plot.margin = margin(2, 8, 4, 6)
  )

fig2 <- p2_curves / p2_rd / p2_obs + plot_layout(heights = c(2.70, 1.95, 1.00))

h2_mm <- 158
w2_in <- width_mm / 25.4
h2_in <- h2_mm / 25.4


f2_base <- file.path(fig_dir, "Figure_2_Cumulative_Risk_and_Simultaneous_Band_v2.9_Clinical")
svglite(paste0(f2_base, ".svg"), width = w2_in, height = h2_in)
print(fig2)
dev.off()
grDevices::cairo_pdf(paste0(f2_base, ".pdf"), width = w2_in, height = h2_in, family = "Arial")
print(fig2)
dev.off()
agg_tiff(paste0(f2_base, ".tiff"), width = w2_in, height = h2_in, units = "in", res = 600)
print(fig2)
dev.off()
agg_png(paste0(f2_base, ".png"), width = w2_in, height = h2_in, units = "in", res = 300)
print(fig2)
dev.off()

cat("Successfully rendered Main Figure 1 and Main Figure 2 (PNG/SVG/PDF/TIFF)!\n")

step_done("Step_13_render_main_figures_1_and_2", .t_step_start, "outputs/figures/Figure_1* 与 Figure_2*")
