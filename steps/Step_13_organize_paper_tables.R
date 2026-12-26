# ==============================================================================
# Step_13_organize_paper_tables：按投稿终稿编号一键整理全部表格为 Excel 友好 CSV 并生成总索引表
#
# 【复现说明】
#   - 连接数据库 : 无（纯整理前序步骤输出）
#   - 前置步骤   : Step_03 ~ Step_12（及可选 Step_14 事后审计）
#   - 对应图表   : 正文 Figure 1-3, Table 1-3；Additional File 1 Figure S1-S2, Table S1-S8
#   - 预计耗时   : < 5 秒
#   - 成功标志   : outputs/paper_tables/ 下生成全部 UTF-8-BOM CSV 及 00_ALL_TABLES_AND_FIGURES_INDEX.csv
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
step_banner("Step_13_organize_paper_tables", "按投稿终稿编号一键整理全部表格与 5 张图片总索引", "outputs/paper_tables/00_ALL_TABLES_AND_FIGURES_INDEX.csv")

source(file.path(LIB_DIR, "00_common_v26.R"))

V26_RES <- file.path(V26_OUT_ROOT, "results")
ADJ_DIR <- file.path(V26_RES, "adjudication_real")
MS_DIR  <- MS_OUT_ROOT

DIR_MAIN <- file.path(TABLE_OUT_DIR, "01_Main_Tables")
DIR_SUPP <- file.path(TABLE_OUT_DIR, "02_Supp_Tables_S1_to_S8")
for (d in c(DIR_MAIN, DIR_SUPP)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

idx_rows <- list()
add_idx <- function(paper_id, desc_cn, category, out_path, status, n_rows = NA_integer_, note = "") {
  idx_rows[[length(idx_rows) + 1L]] <<- data.table(
    Paper_ID       = paper_id,
    Category       = category,
    Description_CN = desc_cn,
    Status         = status,
    Rows           = as.integer(n_rows),
    Relative_File  = if (!is.na(out_path) && nzchar(out_path)) sub(paste0("^", gsub("\\\\", "/", OUT_ROOT), "/?"), "outputs/", gsub("\\\\", "/", out_path)) else "",
    Note           = note
  )
}

export_csv_copy <- function(paper_id, desc_cn, category, src_path, dst_dir, dst_name, optional_note = "") {
  out_path <- file.path(dst_dir, dst_name)
  if (!file.exists(src_path)) {
    add_idx(paper_id, desc_cn, category, "", "MISSING", NA_integer_,
            if (nzchar(optional_note)) optional_note else paste("缺少源文件:", basename(src_path)))
    return(invisible(FALSE))
  }
  dt <- fread(src_path)
  fwrite(dt, out_path, bom = TRUE)
  add_idx(paper_id, desc_cn, category, out_path, "OK", nrow(dt), optional_note)
  invisible(TRUE)
}

export_dt <- function(paper_id, desc_cn, category, dt_obj, dst_dir, dst_name, note = "") {
  out_path <- file.path(dst_dir, dst_name)
  if (is.null(dt_obj) || nrow(dt_obj) == 0L) {
    add_idx(paper_id, desc_cn, category, "", "MISSING", NA_integer_, note)
    return(invisible(FALSE))
  }
  fwrite(as.data.table(dt_obj), out_path, bom = TRUE)
  add_idx(paper_id, desc_cn, category, out_path, "OK", nrow(dt_obj), note)
  invisible(TRUE)
}

rev_j  <- if (file.exists(file.path(MS_DIR, "review_addenda_v26.json"))) fromJSON(file.path(MS_DIR, "review_addenda_v26.json"), simplifyVector = TRUE) else NULL
deep_j <- if (file.exists(file.path(MS_DIR, "deep_pg_addenda_v26.json"))) fromJSON(file.path(MS_DIR, "deep_pg_addenda_v26.json"), simplifyVector = TRUE) else NULL
es_j   <- if (file.exists(file.path(V26_RES, "eicu_sicdb_stage1_diagnostics_v26.json"))) fromJSON(file.path(V26_RES, "eicu_sicdb_stage1_diagnostics_v26.json"), simplifyVector = TRUE) else NULL
adj_note <- "需将 6 份真实医师判读 CSV 放入 inputs_adjudication/ 后重跑 Step_08"
s14_note <- "请先运行 Step_14_posthoc_timing_and_sensitivity_audits.R"

# ==============================================================================
# 一、正文 3 张主表（01_Main_Tables/）
# ==============================================================================
export_csv_copy("Main Table 1", "主队列基线特征与重叠加权平衡（n=671）", "Main Table",
                file.path(V26_RES, "mimic_table1_bipap_primary_v26.csv"), DIR_MAIN, "Table_1_Baseline_Characteristics_and_Balance.csv")
export_csv_copy("Main Table 2a", "主队列主次临床结局（BiPAP vs HFNC，含 72h 互斥死亡拆解）", "Main Table",
                file.path(V26_RES, "mimic_primary_bipap_outcomes_v26.csv"), DIR_MAIN, "Table_2a_Primary_Clinical_Outcomes.csv")
export_dt("Main Table 2b", "主结局各组原始例数与组内 95% 置信区间", "Main Table",
          if (!is.null(rev_j)) as.data.table(rev_j$arm_cis_primary) else NULL, DIR_MAIN, "Table_2b_Arm_Specific_95CI_and_Counts.csv",
          if (is.null(rev_j)) "请先运行 Step_09" else "")
export_csv_copy("Main Table 3a", "气道事件核验递进敏感性与 33 例配对偏移", "Main Table",
                file.path(V26_RES, "mimic_acimv_stepwise_audit_v26.csv"), DIR_MAIN, "Table_3a_Airway_Corroboration_Stepwise_Audit.csv")
export_csv_copy("Main Table 3b", "双医师判读 Task C1 算法诊断效能（PPV/NPV/FPR/FNR）", "Main Table",
                file.path(ADJ_DIR, "C1_adjudication_algo_diagnostics_v26.csv"), DIR_MAIN, "Table_3b_Physician_C1_Algorithm_Diagnostics.csv", adj_note)
export_csv_copy("Main Table 3c", "双医师判读 Task C1 固定队列校正 72h 风险差", "Main Table",
                file.path(ADJ_DIR, "C1_adjudication_fixed_cohort_rd_v26.csv"), DIR_MAIN, "Table_3c_Physician_C1_Fixed_Cohort_RD.csv", adj_note)
export_csv_copy("Main Table 3d", "双医师判读 Task C2 全队列急性挽救意图情景边界", "Main Table",
                file.path(ADJ_DIR, "C2_adjudication_full_cohort_scenarios_v26.csv"), DIR_MAIN, "Table_3d_Physician_C2_Acute_Intent_Bounds.csv", adj_note)

# ==============================================================================
# 二、单一补充材料 Additional File 1 附表（严格对应论文 Table S1 - Table S8 顺序）
# ==============================================================================
# Table S1: Screening flow & cue-to-confirmation timing
export_csv_copy("Table S1a", "MIMIC-IV 闭环人群筛选瀑布流", "Supp Table",
                file.path(V26_RES, "mimic_waterfall_v26.csv"), DIR_SUPP, "Table_S1a_Screening_Waterfall.csv")
export_csv_copy("Table S1b", "首次线索 C 至确诊时间 T 的延迟分布", "Supp Table",
                file.path(V26_RES, "mimic_confirmed_lag_v26.csv"), DIR_SUPP, "Table_S1b_Cue_to_Confirmation_Lag.csv")

# Table S2: Extended baseline, missingness, T=0 tiers & n=669 administrative discharge check
export_csv_copy("Table S2a", "基线协变量缺失率汇总", "Supp Table",
                file.path(V26_RES, "mimic_baseline_missingness_v26.csv"), DIR_SUPP, "Table_S2a_Baseline_Missingness.csv")
export_dt("Table S2b", "T=0 同秒设备确认分层与配对偏移", "Supp Table",
          if (!is.null(deep_j)) as.data.table(deep_j$r2m3_t0_tiers) else NULL, DIR_SUPP, "Table_S2b_T0_SameSecond_Support_Tiers.csv",
          if (is.null(deep_j)) "请先运行 Step_10" else "")
export_csv_copy("Table S2c", "事件前严格呼吸支持记录一致性（[T, T+h]）", "Supp Table",
                file.path(V26_RES, "mimic_strict_delivered_support_v26.csv"), DIR_SUPP, "Table_S2c_Strict_PreEvent_Concordance.csv")
export_csv_copy("Table S2d", "支助前胸片（CXR）影像特征平衡", "Supp Table",
                file.path(V26_RES, "mimic_preC_cxr_balance_v26.csv"), DIR_SUPP, "Table_S2d_PreCue_CXR_Balance.csv")
export_csv_copy("Table S2e", "排除 2 例行政出院早于 T 住院的事后核查（n=669）", "Supp Table",
                file.path(V26_RES, "mimic_posthoc_excl2_dischtime_669_v30.csv"), DIR_SUPP, "Table_S2e_Excl2_Dischtime_669_Audit.csv", s14_note)

# Table S3: 204 airway-event subtypes, 224385/225792 breakdown, 9 tracheostomy chronology & 33 discordant modes
export_dt("Table S3a", "204 例 72h 确证气道事件亚型拆解", "Supp Table",
          if (!is.null(rev_j)) as.data.table(rev_j$airway_204_breakdown) else NULL, DIR_SUPP, "Table_S3a_204_Airway_Event_Subtypes.csv",
          if (is.null(rev_j)) "请先运行 Step_09" else "")
export_csv_copy("Table S3b", "224385 vs 225792 与气管导管标签明细（72 h & 6 h）", "Supp Table",
                file.path(V26_RES, "mimic_posthoc_224385_225792_ett_v30.csv"), DIR_SUPP, "Table_S3b_224385_225792_ETT_Breakdown.csv", s14_note)
export_dt("Table S3c", "9 例气切优先患者插管与气切先后时序核查", "Supp Table",
          if (!is.null(deep_j)) as.data.table(deep_j$r2m1_trach9_seq) else NULL, DIR_SUPP, "Table_S3c_Trach9_Chronological_Order.csv",
          if (is.null(deep_j)) "请先运行 Step_10" else "")
export_dt("Table S3d", "2 例气切先于插管改判敏感性（B=2,000）", "Supp Table",
          if (!is.null(deep_j)) as.data.table(deep_j$r2m1_reint_sens) else NULL, DIR_SUPP, "Table_S3d_Trach2_Recoding_Sens.csv",
          if (is.null(deep_j)) "请先运行 Step_10" else "")
export_csv_copy("Table S3e", "33 例分歧病例呼吸机模式与面罩记录明细", "Supp Table",
                file.path(V26_RES, "mimic_discordant_modes_v26.csv"), DIR_SUPP, "Table_S3e_Discordant_Ventilator_Modes.csv")

# Table S4: 0-168 h trajectory, simultaneous 95% band, ICU location & 6-h breakdowns
export_csv_copy("Table S4a", "0-168 h 15 时点累积风险与同时 95% 置信带", "Supp Table",
                file.path(V26_RES, "mimic_bipap_ow_168h_simband_v26.csv"), DIR_SUPP, "Table_S4a_168h_Simultaneous_Band.csv")
export_csv_copy("Table S4b", "0-168 h ICU 在室与转出病房观察状态分布", "Supp Table",
                file.path(V26_RES, "mimic_observation_state_table_v26.csv"), DIR_SUPP, "Table_S4b_Observation_State_ICU_vs_Ward.csv")
export_csv_copy("Table S4c", "72-168 h ICU 与非 ICU 人时及晚期气道事件分布", "Supp Table",
                file.path(V26_RES, "mimic_late_72_168h_person_time_v26.csv"), DIR_SUPP, "Table_S4c_Late_72_168h_PersonTime.csv")
export_csv_copy("Table S4d", "82 例 6 h 事件的科别与生理路径计数及 10,000 次描述区间", "Supp Table",
                file.path(V26_RES, "mimic_posthoc_6h_subgroup_counts_v30.csv"), DIR_SUPP, "Table_S4d_6h_Service_Pathway_Counts.csv", s14_note)

# Table S5: Modality crossover, recovery/LOS & secondary total-NIV cohort (n=862)
export_csv_copy("Table S5a", "72h 复合事件前的呼吸支持模式交叉转换", "Supp Table",
                file.path(V26_RES, "mimic_crossover_breakdown_v26.csv"), DIR_SUPP, "Table_S5a_Modality_Crossover_Breakdown.csv")
export_csv_copy("Table S5b", "存活者与死亡者住院及 ICU 住院时长", "Supp Table",
                file.path(V26_RES, "mimic_survivor_decedent_los_v26.csv"), DIR_SUPP, "Table_S5b_Survivor_Decedent_LOS.csv")
export_csv_copy("Table S5c", "次要总 NIV 队列（n=862，含 CPAP）临床结局", "Supp Table",
                file.path(V26_RES, "mimic_secondary_niv_outcomes_v26.csv"), DIR_SUPP, "Table_S5c_Secondary_Total_NIV_Outcomes.csv")
export_dt("Table S5d", "次要总 NIV 队列各组原始例数与 95% CI", "Supp Table",
          if (!is.null(rev_j)) as.data.table(rev_j$arm_cis_secondary) else NULL, DIR_SUPP, "Table_S5d_Secondary_Total_NIV_Arm_95CI.csv",
          if (is.null(rev_j)) "请先运行 Step_09" else "")

# Table S6: Core & post-hoc clinical sensitivity analyses + exploratory subgroups
export_csv_copy("Table S6a", "核心临床敏感性分析矩阵（含 AOW/气切改判）", "Supp Table",
                file.path(V26_RES, "mimic_sensitivity_matrix_v26.csv"), DIR_SUPP, "Table_S6a_Core_Sensitivity_Matrix.csv")
export_csv_copy("Table S6b", "探索性亚组重叠加权与联合 Wald 交互检验", "Supp Table",
                file.path(V26_RES, "mimic_subgroups_v26.csv"), DIR_SUPP, "Table_S6b_Exploratory_Subgroups_OW.csv")
export_csv_copy("Table S6c", "无时钟死亡日期（dod）精度情景边界", "Supp Table",
                file.path(V26_RES, "mimic_dod_precision_bounds_v26.csv"), DIR_SUPP, "Table_S6c_DOD_DateOnly_Bounds.csv")
export_csv_copy("Table S6d", "未测量混杂定量偏倚分析（QBA）网格", "Supp Table",
                file.path(V26_RES, "mimic_qba_unmeasured_confounding_v26.csv"), DIR_SUPP, "Table_S6d_QBA_Unmeasured_Confounding.csv")
export_csv_copy("Table S6e", "事后限制：确认同秒压力/流量证据子集（n=451, B=2,000）", "Supp Table",
                file.path(V26_RES, "mimic_posthoc_same_second_t0_451_v30.csv"), DIR_SUPP, "Table_S6e_Posthoc_SameSecond_451.csv", s14_note)
export_csv_copy("Table S6f", "事后核查：主模型追加 >=2 生理路径指标（n=671, B=2,000）", "Supp Table",
                file.path(V26_RES, "mimic_posthoc_plus_multipath_ow_v30.csv"), DIR_SUPP, "Table_S6f_Posthoc_Plus_MultiPathway.csv", s14_note)

# Table S7: Blinded dual-physician adjudication (Task C1 n=208 & Task C2 n=100) + earlier 588 cohort
export_csv_copy("Table S7a", "Task C1 分层差异计数与单侧 5% 零差错拒绝阈值 K", "Supp Table",
                file.path(ADJ_DIR, "C1_adjudication_zero_error_bounds_v26.csv"), DIR_SUPP, "Table_S7a_C1_Zero_Error_Thresholds.csv", adj_note)
export_csv_copy("Table S7b", "Task C1 仲裁前双医师一致性与三分类 Y/N/U kappa", "Supp Table",
                file.path(ADJ_DIR, "C1_adjudication_agreement_kappa_v26.csv"), DIR_SUPP, "Table_S7b_C1_Agreement_Kappa.csv", adj_note)
export_csv_copy("Table S7c", "Task C1 判读字段分布汇总", "Supp Table",
                file.path(ADJ_DIR, "C1_adjudication_field_summary_v26.csv"), DIR_SUPP, "Table_S7c_C1_Field_Summary.csv", adj_note)
export_csv_copy("Table S7d", "Task C2 仲裁前双医师一致性与 kappa", "Supp Table",
                file.path(ADJ_DIR, "C2_adjudication_agreement_kappa_v26.csv"), DIR_SUPP, "Table_S7d_C2_Agreement_Kappa.csv", adj_note)
export_csv_copy("Table S7e", "Task C2 可读病历框重叠加权急性意图比例", "Supp Table",
                file.path(ADJ_DIR, "C2_adjudication_readable_frame_ow_v26.csv"), DIR_SUPP, "Table_S7e_C2_Readable_Frame_OW.csv", adj_note)
export_csv_copy("Table S7f", "MIMIC-IV-Note 出院小结文本覆盖度（n=671）", "Supp Table",
                file.path(V26_RES, "mimic_note_text_coverage_v26.csv"), DIR_SUPP, "Table_S7f_Note_Text_Coverage.csv")
export_csv_copy("Table S7g", "早期 588 例队列按当前定义重拟合（B=2,000）", "Supp Table",
                file.path(V26_RES, "mimic_posthoc_earlier588_cohort_v30.csv"), DIR_SUPP, "Table_S7g_Earlier588_Cohort_Refit.csv", s14_note)
export_csv_copy("Table S7h", "82/671 与 82/226 的 10,000 次患者聚类描述性 95% 区间", "Supp Table",
                file.path(V26_RES, "mimic_posthoc_6h_descriptive_ci_v30.csv"), DIR_SUPP, "Table_S7h_6h_Descriptive_Bootstrap_CI.csv", s14_note)

# Table S8: External cohorts (eICU-CRD v2.0 & SICdb v1.0.8)
export_csv_copy("Table S8a", "外部队列 eICU-CRD v2.0 基线特征（n=441）", "Supp Table",
                file.path(V26_RES, "eicu_table1_v26.csv"), DIR_SUPP, "Table_S8a_eICU_Table1.csv")
export_csv_copy("Table S8b", "eICU-CRD 26 家医院整群自助法与留一医院结果", "Supp Table",
                file.path(V26_RES, "eicu_stage2_outcomes_v26.csv"), DIR_SUPP, "Table_S8b_eICU_Stage2_Outcomes.csv")
export_csv_copy("Table S8c", "外部队列 SICdb v1.0.8 动脉血气高碳酸血症基准（n=401）", "Supp Table",
                file.path(V26_RES, "sicdb_abg_physiology_v26.csv"), DIR_SUPP, "Table_S8c_SICdb_ABG_Physiology.csv")
if (!is.null(es_j) && !is.null(es_j$sicdb_benchmark)) {
  sb <- es_j$sicdb_benchmark
  sc_rows <- lapply(c("scheme_A_ge1", "scheme_A_ge2", "scheme_C_ge1", "scheme_C_ge2", "scheme_B_ge1", "scheme_B_ge2"), function(nm) {
    x <- sb[[nm]]; if (is.null(x)) return(NULL)
    data.table(Scheme = nm, n_waveform = sb$n_waveform, n_ref_pos = sb$n_ref_pos, n_ref_neg = sb$n_ref_neg,
               TP = x$tp, FP = x$fp, FN = x$fn, TN = x$tn,
               Sensitivity_pct = x$sens_pct, Specificity_pct = x$spec_pct, PPV_pct = x$ppv_pct)
  })
  export_dt("Table S8d", "SICdb 1 分钟波形参考 vs 小时级抽样诊断性能（n=389）", "Supp Table",
            rbindlist(Filter(Negate(is.null), sc_rows)), DIR_SUPP, "Table_S8d_SICdb_1min_Downsampling.csv")
}

# ==============================================================================
# 三、核验全部 5 张论文图片（3 主图 + 2 附图）并生成总索引表
# ==============================================================================
fig_checks <- list(
  list(id = "Main Figure 1", desc = "MIMIC-IV 队列筛选流程图与临床时间轴（PNG/SVG/PDF/TIFF）",
       fn = "Figure_1_Cohort_Flow_and_Timeline.png"),
  list(id = "Main Figure 2", desc = "0-168 h 重叠加权累积风险曲线、15 时点同时置信带与在室状态条",
       fn = "Figure_2_Cumulative_Risk_and_Simultaneous_Band.png"),
  list(id = "Main Figure 3", desc = "22 行临床敏感性、气道编码对比、探索性亚组与 eICU 森林图",
       fn = "Figure_3_Sensitivity_Subgroup_and_eICU_Forest.png"),
  list(id = "Supp Figure S1", desc = "倾向评分重叠图、Love 平衡图与连续分布 wKS 面板",
       fn = "Figure_S1_Propensity_Overlap_and_Balance.png"),
  list(id = "Supp Figure S2", desc = "分段气道事件风险差与未测量混杂定量偏倚曲面图（HFD +1.1 d）",
       fn = "Figure_S2_Interval_Airway_and_QBA.png")
)
for (fc in fig_checks) {
  fp <- file.path(FIG_OUT_DIR, fc$fn)
  ok <- file.exists(fp)
  add_idx(fc$id, fc$desc, "Figure", if (ok) fp else "", if (ok) "OK" else "MISSING",
          if (ok) as.integer(file.info(fp)$size) else NA_integer_,
          if (ok) sprintf("文件大小 %.1f KB", file.info(fp)$size / 1024) else "请先运行 Step_11 / Step_12")
}

idx_dt <- rbindlist(idx_rows)
idx_path <- file.path(TABLE_OUT_DIR, "00_ALL_TABLES_AND_FIGURES_INDEX.csv")
fwrite(idx_dt, idx_path, bom = TRUE)

cat(sprintf("汇总完成：总计 %d 项图表产出，已就绪 %d 项，待补充 %d 项。\n", nrow(idx_dt), sum(idx_dt$Status == "OK"), sum(idx_dt$Status != "OK")))
if (any(idx_dt$Status != "OK")) {
  cat("\n以下项目暂未生成（若为 Task C1/C2 真实双医师表，属公开包正常现象）：\n")
  print(idx_dt[Status != "OK", .(Paper_ID, Description_CN, Note)])
}
cat("\n请用 Excel 直接打开总索引表查看全部图表位置：\n  ", idx_path, "\n")

step_done("Step_13_organize_paper_tables", .t_step_start, "outputs/paper_tables/ 与 outputs/figures/")
