# ==============================================================================
# Step_14_organize_paper_tables：按论文最终编号一键整理全部表格为 Excel 友好 CSV 并生成总索引表
#
# 【新手复现说明】
#   - 连接数据库 : 无（纯整理前序步骤输出）
#   - 参考 SQL   : 无
#   - 前置步骤   : Step_04 ~ Step_13
#   - 对应图表   : 全部 Main Table 1-3、Table S1-S10、Table A1-A10 及总索引表 00_ALL_TABLES_AND_FIGURES_INDEX.csv
#   - 预计耗时   : < 5 秒
#   - 成功标志   : outputs/paper_tables/ 下按 01/02/03 分类生成全部 CSV（含 UTF-8 BOM，Excel 打开绝不乱码）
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
step_banner("Step_14_organize_paper_tables", "按论文最终编号一键整理全部表格为 Excel 友好 CSV 并生成总索引表", "outputs/paper_tables/ 下按 01/02/03 分类生成全部 CSV（含 UTF-8 BOM，Excel 打开绝不乱码）")

# ==============================================================================
# 将分散在 outputs/analysis_v2.6/results/ 与 outputs/manuscript_addenda/ 的全部表格
# 与 JSON 数据块，按论文最终顺序（Table 1-3、Table S1-S10、Table A1-A10）自动整理为
# Excel 双击直接不乱码打开的 UTF-8-BOM CSV 文件，并生成一张总验收清单！
# ==============================================================================
source(file.path(LIB_DIR, "00_common_v26.R"))

V26_RES <- file.path(V26_OUT_ROOT, "results")
V26_DAT <- file.path(V26_OUT_ROOT, "data")
ADJ_DIR <- file.path(V26_RES, "adjudication_real")
MS_DIR  <- MS_OUT_ROOT

DIR_MAIN <- file.path(TABLE_OUT_DIR, "01_Main_Tables")
DIR_SUPP <- file.path(TABLE_OUT_DIR, "02_Supp_Tables_S1_to_S10")
DIR_AUD  <- file.path(TABLE_OUT_DIR, "03_Audit_Tables_A1_to_A10")
for (d in c(DIR_MAIN, DIR_SUPP, DIR_AUD)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# 记录每一张论文图表与导出文件的对应状态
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

# 读取 JSON 增补文件（由 Step_10 / Step_11 / Step_06 生成）
rev_j  <- if (file.exists(file.path(MS_DIR, "review_addenda_v26.json"))) fromJSON(file.path(MS_DIR, "review_addenda_v26.json"), simplifyVector = TRUE) else NULL
deep_j <- if (file.exists(file.path(MS_DIR, "deep_pg_addenda_v26.json"))) fromJSON(file.path(MS_DIR, "deep_pg_addenda_v26.json"), simplifyVector = TRUE) else NULL
es_j   <- if (file.exists(file.path(V26_RES, "eicu_sicdb_stage1_diagnostics_v26.json"))) fromJSON(file.path(V26_RES, "eicu_sicdb_stage1_diagnostics_v26.json"), simplifyVector = TRUE) else NULL

# ==============================================================================
# 一、正文 3 张主表（01_Main_Tables/）
# ==============================================================================
export_csv_copy("Main Table 1", "主队列基线特征与重叠加权平衡（n=671）", "Main Table",
                file.path(V26_RES, "mimic_table1_bipap_primary_v26.csv"), DIR_MAIN, "Table_1_Baseline_Characteristics_and_Balance.csv")

export_csv_copy("Main Table 2", "主队列全部主次临床结局（BiPAP vs HFNC）", "Main Table",
                file.path(V26_RES, "mimic_primary_bipap_outcomes_v26.csv"), DIR_MAIN, "Table_2a_Primary_Clinical_Outcomes.csv")

if (!is.null(rev_j) && !is.null(rev_j$arm_cis_primary)) {
  export_dt("Main Table 2 (Arm 95% CI)", "主结局各组原始例数与组内 95% 置信区间", "Main Table",
            as.data.table(rev_j$arm_cis_primary), DIR_MAIN, "Table_2b_Arm_Specific_95CI_and_Counts.csv")
} else {
  add_idx("Main Table 2 (Arm 95% CI)", "主结局各组原始例数与组内 95% 置信区间", "Main Table", "", "MISSING", NA_integer_, "请先运行 Step_10")
}

export_csv_copy("Main Table 3a", "9 步气道事件核验递进敏感性（33 例差异来源）", "Main Table",
                file.path(V26_RES, "mimic_acimv_stepwise_audit_v26.csv"), DIR_MAIN, "Table_3a_Airway_Corroboration_Stepwise_Audit.csv")

adj_note <- "需将 6 份真实医师判读 CSV 放入 inputs_adjudication/ 后重跑 Step_09"
export_csv_copy("Main Table 3b", "双医师判读 Task C1 算法诊断效能（PPV/敏感度）", "Main Table",
                file.path(ADJ_DIR, "C1_adjudication_algo_diagnostics_v26.csv"), DIR_MAIN, "Table_3b_Physician_C1_Algorithm_Diagnostics.csv", adj_note)
export_csv_copy("Main Table 3c", "双医师判读 Task C1 校正后 72h 风险差（固定队列）", "Main Table",
                file.path(ADJ_DIR, "C1_adjudication_fixed_cohort_rd_v26.csv"), DIR_MAIN, "Table_3c_Physician_C1_Fixed_Cohort_RD.csv", adj_note)
export_csv_copy("Main Table 3d", "双医师判读 Task C2 全队列急性挽救意图情景边界", "Main Table",
                file.path(ADJ_DIR, "C2_adjudication_full_cohort_scenarios_v26.csv"), DIR_MAIN, "Table_3d_Physician_C2_Acute_Intent_Bounds.csv", adj_note)

# ==============================================================================
# 二、补充材料 10 组核心附表（02_Supp_Tables_S1_to_S10/）
# ==============================================================================
export_csv_copy("Table S1a", "MIMIC-IV 闭环人群筛选瀑布流", "Supp Table",
                file.path(V26_RES, "mimic_waterfall_v26.csv"), DIR_SUPP, "Table_S1a_Screening_Waterfall.csv")
export_csv_copy("Table S1b", "首次线索 C 至确诊时间 T 的延迟分布", "Supp Table",
                file.path(V26_RES, "mimic_confirmed_lag_v26.csv"), DIR_SUPP, "Table_S1b_Cue_to_Confirmation_Lag.csv")
export_dt("Table S1c", "线索前生理异常至 T 的间隔时间分布", "Supp Table",
          if (!is.null(deep_j)) as.data.table(deep_j$r1m1_abn_to_T) else NULL, DIR_SUPP, "Table_S1c_PreCue_Abnormality_to_T_Timing.csv",
          if (is.null(deep_j)) "请先运行 Step_11" else "")

export_dt("Table S2a", "T=0 同秒无创通气/氧疗确认分层与配对偏移", "Supp Table",
          if (!is.null(deep_j)) as.data.table(deep_j$r2m3_t0_tiers) else NULL, DIR_SUPP, "Table_S2a_T0_SameSecond_Support_Tiers.csv",
          if (is.null(deep_j)) "请先运行 Step_11" else "")
export_csv_copy("Table S2b", "事件前严格呼吸支持记录一致性（[T, T+h]）", "Supp Table",
                file.path(V26_RES, "mimic_strict_delivered_support_v26.csv"), DIR_SUPP, "Table_S2b_Strict_PreEvent_Concordance.csv")
export_csv_copy("Table S2c", "BiPAP 呼吸机亚型基线对比", "Supp Table",
                file.path(V26_RES, "mimic_bipap_submode_baseline_v26.csv"), DIR_SUPP, "Table_S2c_BiPAP_Submode_Baseline.csv")

export_csv_copy("Table S3a", "基线协变量缺失率汇总", "Supp Table",
                file.path(V26_RES, "mimic_baseline_missingness_v26.csv"), DIR_SUPP, "Table_S3a_Baseline_Missingness.csv")
export_csv_copy("Table S3b", "病历文本关键词加权平衡审计", "Supp Table",
                file.path(V26_RES, "mimic_note_cue_ow_balance_v26.csv"), DIR_SUPP, "Table_S3b_Note_Cue_OW_Balance.csv")
export_csv_copy("Table S3c", "支助前胸片（CXR）影像特征平衡", "Supp Table",
                file.path(V26_RES, "mimic_preC_cxr_balance_v26.csv"), DIR_SUPP, "Table_S3c_PreCue_CXR_Balance.csv")

export_dt("Table S4a", "204 例 72h 确证气道事件亚型拆解", "Supp Table",
          if (!is.null(rev_j)) as.data.table(rev_j$airway_204_breakdown) else NULL, DIR_SUPP, "Table_S4a_204_Airway_Event_Subtypes.csv",
          if (is.null(rev_j)) "请先运行 Step_10" else "")
export_dt("Table S4b", "9 例气切优先患者的插管与气切先后时序核查", "Supp Table",
          if (!is.null(deep_j)) as.data.table(deep_j$r2m1_trach9_seq) else NULL, DIR_SUPP, "Table_S4b_Trach9_Chronological_Order.csv",
          if (is.null(deep_j)) "请先运行 Step_11" else "")
export_dt("Table S4c", "气管插管重编码敏感性（B=2,000）", "Supp Table",
          if (!is.null(deep_j)) as.data.table(deep_j$r2m1_reint_sens) else NULL, DIR_SUPP, "Table_S4c_Explicit_Reintubation_Recoding_Sens.csv",
          if (is.null(deep_j)) "请先运行 Step_11" else "")
export_csv_copy("Table S4d", "33 例分歧病例呼吸机模式与面罩记录明细", "Supp Table",
                file.path(V26_RES, "mimic_discordant_modes_v26.csv"), DIR_SUPP, "Table_S4d_Discordant_Ventilator_Modes.csv")

export_csv_copy("Table S5a", "0-168 h 15 个时间点累积风险与同时 95% 置信带", "Supp Table",
                file.path(V26_RES, "mimic_bipap_ow_168h_simband_v26.csv"), DIR_SUPP, "Table_S5a_168h_Simultaneous_Band.csv")
export_dt("Table S5b", "0-6 h 早期事件与 28 天死亡率严格子集敏感性", "Supp Table",
          if (!is.null(rev_j)) as.data.table(rev_j$early6h_subsets) else NULL, DIR_SUPP, "Table_S5b_Early_0_6h_Subsets.csv",
          if (is.null(rev_j)) "请先运行 Step_10" else "")
export_csv_copy("Table S5c", "0-168 h ICU 在室与转出病房观察状态分布", "Supp Table",
                file.path(V26_RES, "mimic_observation_state_table_v26.csv"), DIR_SUPP, "Table_S5c_Observation_State_ICU_vs_Ward.csv")
export_csv_copy("Table S5d", "72-168 h ICU 与非 ICU 人时及晚期气道事件分布", "Supp Table",
                file.path(V26_RES, "mimic_late_72_168h_person_time_v26.csv"), DIR_SUPP, "Table_S5d_Late_72_168h_PersonTime.csv")

export_csv_copy("Table S6a", "72h 复合事件前的呼吸支持模式交叉转换", "Supp Table",
                file.path(V26_RES, "mimic_crossover_breakdown_v26.csv"), DIR_SUPP, "Table_S6a_Modality_Crossover_Breakdown.csv")
export_csv_copy("Table S6b", "存活者与死亡者住院及 ICU 住院时长", "Supp Table",
                file.path(V26_RES, "mimic_survivor_decedent_los_v26.csv"), DIR_SUPP, "Table_S6b_Survivor_Decedent_LOS.csv")
export_csv_copy("Table S6c", "次要总 NIV 队列（n=862，含 CPAP）临床结局", "Supp Table",
                file.path(V26_RES, "mimic_secondary_niv_outcomes_v26.csv"), DIR_SUPP, "Table_S6c_Secondary_Total_NIV_Outcomes.csv")
export_dt("Table S6d", "次要总 NIV 队列各组原始例数与 95% CI", "Supp Table",
          if (!is.null(rev_j)) as.data.table(rev_j$arm_cis_secondary) else NULL, DIR_SUPP, "Table_S6d_Secondary_Total_NIV_Arm_95CI.csv",
          if (is.null(rev_j)) "请先运行 Step_10" else "")

export_csv_copy("Table S7a", "Task C1 仲裁前双医师一致性与 Cohen's kappa", "Supp Table",
                file.path(ADJ_DIR, "C1_adjudication_agreement_kappa_v26.csv"), DIR_SUPP, "Table_S7a_C1_Agreement_Kappa.csv", adj_note)
export_csv_copy("Table S7b", "Task C1 分层差异计数与超几何零误差上限", "Supp Table",
                file.path(ADJ_DIR, "C1_adjudication_zero_error_bounds_v26.csv"), DIR_SUPP, "Table_S7b_C1_Zero_Error_Bounds.csv", adj_note)
export_csv_copy("Table S7c", "Task C1 判读字段分布汇总（暴露核实与晚期事件）", "Supp Table",
                file.path(ADJ_DIR, "C1_adjudication_field_summary_v26.csv"), DIR_SUPP, "Table_S7c_C1_Field_Summary.csv", adj_note)

export_csv_copy("Table S8a", "Task C2 仲裁前双医师一致性与 kappa", "Supp Table",
                file.path(ADJ_DIR, "C2_adjudication_agreement_kappa_v26.csv"), DIR_SUPP, "Table_S8a_C2_Agreement_Kappa.csv", adj_note)
export_csv_copy("Table S8b", "Task C2 判读字段汇总", "Supp Table",
                file.path(ADJ_DIR, "C2_adjudication_field_summary_v26.csv"), DIR_SUPP, "Table_S8b_C2_Field_Summary.csv", adj_note)
export_csv_copy("Table S8c", "Task C2 可读病历框重叠加权急性意图比例", "Supp Table",
                file.path(ADJ_DIR, "C2_adjudication_readable_frame_ow_v26.csv"), DIR_SUPP, "Table_S8c_C2_Readable_Frame_OW.csv", adj_note)
export_csv_copy("Table S8d", "MIMIC-IV-Note 出院小结文本覆盖度（n=671）", "Supp Table",
                file.path(V26_RES, "mimic_note_text_coverage_v26.csv"), DIR_SUPP, "Table_S8d_Note_Text_Coverage.csv")

export_csv_copy("Table S9a", "完整 39 行敏感性分析矩阵（72h 结局与 28 天死亡）", "Supp Table",
                file.path(V26_RES, "mimic_sensitivity_matrix_v26.csv"), DIR_SUPP, "Table_S9a_Sensitivity_Matrix_39Rows.csv")
export_csv_copy("Table S9b", "探索性亚组重叠加权与交互检验", "Supp Table",
                file.path(V26_RES, "mimic_subgroups_v26.csv"), DIR_SUPP, "Table_S9b_Subgroups_OW.csv")
export_csv_copy("Table S9c", "无时钟死亡日期（dod）精度情景边界", "Supp Table",
                file.path(V26_RES, "mimic_dod_precision_bounds_v26.csv"), DIR_SUPP, "Table_S9c_DOD_DateOnly_Precision_Bounds.csv")
export_csv_copy("Table S9d", "未测量混杂定量偏倚分析（QBA）网格", "Supp Table",
                file.path(V26_RES, "mimic_qba_unmeasured_confounding_v26.csv"), DIR_SUPP, "Table_S9d_QBA_Unmeasured_Confounding.csv")

export_csv_copy("Table S10a", "外部验证库 eICU-CRD v2.0 基线特征（n=441）", "Supp Table",
                file.path(V26_RES, "eicu_table1_v26.csv"), DIR_SUPP, "Table_S10a_eICU_Table1.csv")
export_csv_copy("Table S10b", "eICU-CRD 26 家医院 24 行完整临床结局表", "Supp Table",
                file.path(V26_RES, "eicu_stage2_outcomes_v26.csv"), DIR_SUPP, "Table_S10b_eICU_Stage2_Outcomes_24Rows.csv")
export_csv_copy("Table S10c", "eICU-CRD 9 家双臂医院留一法（LOHO）敏感性", "Supp Table",
                file.path(V26_RES, "eicu_loho_jackknife_v26.csv"), DIR_SUPP, "Table_S10c_eICU_LOHO_Jackknife.csv")
export_csv_copy("Table S10d", "外部验证库 SICdb v1.0.8 动脉血气高碳酸血症基准（n=401）", "Supp Table",
                file.path(V26_RES, "sicdb_abg_physiology_v26.csv"), DIR_SUPP, "Table_S10d_SICdb_ABG_Physiology.csv")

# 扁平化 SICdb 1 分钟波形下采样诊断表（Table A10d / S10e）
if (!is.null(es_j) && !is.null(es_j$sicdb_benchmark)) {
  sb <- es_j$sicdb_benchmark
  sc_names <- c("scheme_A_ge1", "scheme_A_ge2", "scheme_C_ge1", "scheme_C_ge2", "scheme_B_ge1", "scheme_B_ge2")
  sc_rows <- lapply(sc_names, function(nm) {
    x <- sb[[nm]]
    if (is.null(x)) return(NULL)
    data.table(Scheme = nm, n_waveform = sb$n_waveform, n_ref_pos = sb$n_ref_pos, n_ref_neg = sb$n_ref_neg,
               TP = x$tp, FP = x$fp, FN = x$fn, TN = x$tn,
               Sensitivity_pct = x$sens_pct, Specificity_pct = x$spec_pct, PPV_pct = x$ppv_pct)
  })
  sc_dt <- rbindlist(Filter(Negate(is.null), sc_rows))
  export_dt("Table S10e / A10d", "SICdb 1 分钟波形参考 vs 小时级抽样诊断性能（n=389）", "Supp Table",
            sc_dt, DIR_SUPP, "Table_S10e_SICdb_1min_Downsampling.csv")
}

# ==============================================================================
# 三、Additional File 2 技术审计全表（03_Audit_Tables_A1_to_A10/）
# ==============================================================================
export_csv_copy("Table A1b", "最早期不区分组别线索 C0 vs 分析线索 C 审计", "Audit Table",
                file.path(V26_RES, "mimic_c0_vs_csym_audit_v26.csv"), DIR_AUD, "Table_A1b_C0_vs_Csym_Audit.csv")
export_csv_copy("Table A1f", "MIMIC-IV 血气标本字典（itemid 52033, 933 份标本）", "Audit Table",
                file.path(V26_RES, "mimic_gas_source_dictionary_v26.csv"), DIR_AUD, "Table_A1f_BloodGas_Specimen_Dictionary.csv")

# Table A3: 从 mimic_stage1_v26.rds 直接计算 66 列倾向评分设计矩阵平衡表
s1_rds <- file.path(V26_DAT, "mimic_stage1_v26.rds")
if (file.exists(s1_rds)) {
  s1_obj <- readRDS(s1_rds)
  X_bi <- s1_obj$ps_bipap$X
  d_bi <- s1_obj$d_bipap_primary
  A_bi <- as.integer(d_bi$arm == "NIV")
  w_bi <- d_bi$w_ow
  cols_use <- which(colnames(X_bi) != "(Intercept)")
  a3_dt <- rbindlist(lapply(seq_along(cols_use), function(idx_k) {
    j <- cols_use[idx_k]
    xj <- as.numeric(X_bi[, j])
    data.table(
      Column_Index   = idx_k,
      Design_Column  = colnames(X_bi)[j],
      Mean_BiPAP_Unw = round(mean(xj[A_bi == 1L]), 4),
      Mean_HFNC_Unw  = round(mean(xj[A_bi == 0L]), 4),
      SMD_Unw        = round(calc_smd_unw(xj, A_bi), 4),
      SMD_OW         = round(calc_smd_unw(xj, A_bi, w_bi), 4)
    )
  }))
  export_dt("Table A3", "66 列倾向评分设计矩阵统一标准差平衡表（lambda=0.005）", "Audit Table",
            a3_dt, DIR_AUD, "Table_A3_PS_Design_Matrix_66Cols_Balance.csv")
} else {
  add_idx("Table A3", "66 列倾向评分设计矩阵统一标准差平衡表", "Audit Table", "", "MISSING", NA_integer_, "缺少 mimic_stage1_v26.rds")
}

export_csv_copy("Table A5b", "72h 配对偏移与 6h 风险差按年代分期拆解", "Audit Table",
                file.path(V26_RES, "mimic_rule_diff_decomposition_era_v26.csv"), DIR_AUD, "Table_A5b_Era_Decomposition.csv")
export_csv_copy("Table A5d", "204 例确证气道事件多源结构化证据共现审计", "Audit Table",
                file.path(V26_RES, "mimic_p1_corroboration_audit_v26.csv"), DIR_AUD, "Table_A5d_Structured_Cooccurrence_Audit.csv")
export_csv_copy("Table A6a", "0-168 h 完整累积风险曲线逐时点置信区间", "Audit Table",
                file.path(V26_RES, "mimic_bipap_ow_168h_curves_ci_v26.csv"), DIR_AUD, "Table_A6a_168h_Full_Curves_CI.csv")
export_csv_copy("Table A6d", "分段窗口探索性气道事件增量风险差（Figure S3A 数据）", "Audit Table",
                file.path(V26_RES, "mimic_bipap_piecewise_windows_v26.csv"), DIR_AUD, "Table_A6d_Piecewise_Interval_Airway_RD.csv")

export_dt("Table A8c", "新增 83 例 BiPAP (<T vs at T) 与共享 275 例的 0-6 h 对比", "Audit Table",
          if (!is.null(deep_j)) as.data.table(deep_j$r1m2_add83_split) else NULL, DIR_AUD, "Table_A8c_Added83_vs_Shared275_6h.csv",
          if (is.null(deep_j)) "请先运行 Step_11" else "")
export_dt("Table A8d", "0-6 h 复合终点风险差按入院类别贡献拆解", "Audit Table",
          if (!is.null(deep_j)) as.data.table(deep_j$r1m3_adm6_contrib) else NULL, DIR_AUD, "Table_A8d_Admission_Category_6h_Contrib.csv",
          if (is.null(deep_j)) "请先运行 Step_11" else "")
export_dt("Table A8e", "798 例延迟支助住院中具生理异常 vs 无生理异常的 6h/72h 计数", "Audit Table",
          if (!is.null(deep_j)) as.data.table(deep_j$r3m2_det_798_cmp) else NULL, DIR_AUD, "Table_A8e_798_Clean_Delayed_Det_Comparison.csv",
          if (is.null(deep_j)) "请先运行 Step_11" else "")

export_csv_copy("Table A9b-1", "入院外科类别代理亚组分解", "Audit Table",
                file.path(V26_RES, "mimic_adm_cat_proxy_breakdown_v26.csv"), DIR_AUD, "Table_A9b1_AdmCat_Proxy_Breakdown.csv")
export_csv_copy("Table A9b-2", "急诊外科亚组残余不平衡协变量排序", "Audit Table",
                file.path(V26_RES, "mimic_adm_cat_urgent_top_imbalance_v26.csv"), DIR_AUD, "Table_A9b2_UrgentSurg_Top_Imbalance.csv")
export_csv_copy("Table A9c", "固定目标人群标准化（纳入初始 CPAP 至主 ATO 目标）", "Audit Table",
                file.path(V26_RES, "mimic_fixed_target_standardization_v26.csv"), DIR_AUD, "Table_A9c_Fixed_Target_Standardization_CPAP.csv")
export_csv_copy("Table A10-bal", "eICU-CRD 倾向评分平衡明细", "Audit Table",
                file.path(V26_RES, "eicu_balance_v26.csv"), DIR_AUD, "Table_A10_eICU_PS_Balance.csv")
export_csv_copy("Table A2-NIV", "次要总 NIV 队列（n=862）完整基线特征表", "Audit Table",
                file.path(V26_RES, "mimic_table1_niv_secondary_v26.csv"), DIR_AUD, "Table_A2_Secondary_Total_NIV_Table1.csv")

# ==============================================================================
# 四、核验全部 5 张论文图片并写入总索引表
# ==============================================================================
fig_checks <- list(
  list(id = "Main Figure 1", desc = "MIMIC-IV 队列筛选流程图与临床时间轴（PNG/SVG/PDF/TIFF）",
       fn = "Figure_1_Cohort_Flow_and_Timeline_v2.9_Clinical.png"),
  list(id = "Main Figure 2", desc = "0-168 h 重叠加权累积风险曲线、15 时点同时置信带与在室状态条",
       fn = "Figure_2_Cumulative_Risk_and_Simultaneous_Band_v2.9_Clinical.png"),
  list(id = "Supp Figure S1", desc = "倾向评分重叠图、动态 Love 图与连续分布 wKS 面板",
       fn = "Figure_S1_Propensity_Overlap_and_Balance.png"),
  list(id = "Supp Figure S2", desc = "敏感性分析、气道编码对比、亚组与 eICU 森林图",
       fn = "Figure_S2_Sensitivity_Subgroup_and_eICU_Forest.png"),
  list(id = "Supp Figure S3", desc = "分段气道事件风险差与未测量混杂定量偏倚曲面图",
       fn = "Figure_S3_Interval_Airway_and_QBA.png")
)
for (fc in fig_checks) {
  fp <- file.path(FIG_OUT_DIR, fc$fn)
  ok <- file.exists(fp)
  add_idx(fc$id, fc$desc, "Figure", if (ok) fp else "", if (ok) "OK" else "MISSING",
          if (ok) as.integer(file.info(fp)$size) else NA_integer_,
          if (ok) sprintf("文件大小 %.1f KB", file.info(fp)$size / 1024) else "请先运行 Step_12 / Step_13")
}

idx_dt <- rbindlist(idx_rows)
idx_path <- file.path(TABLE_OUT_DIR, "00_ALL_TABLES_AND_FIGURES_INDEX.csv")
fwrite(idx_dt, idx_path, bom = TRUE)

n_ok   <- sum(idx_dt$Status == "OK")
n_miss <- sum(idx_dt$Status != "OK")
cat(sprintf("汇总完成：总计 %d 项图表产出，已就绪 %d 项，待补充 %d 项。\n", nrow(idx_dt), n_ok, n_miss))
if (n_miss > 0L) {
  cat("\n以下项目暂未生成（若为 Task C1/C2 真实双医师表，属公开包正常现象）：\n")
  print(idx_dt[Status != "OK", .(Paper_ID, Description_CN, Note)])
}
cat("\n请用 Excel 直接打开以下总索引表查看全部图表位置：\n  ", idx_path, "\n")

step_done("Step_14_organize_paper_tables", .t_step_start, "outputs/paper_tables/ 与 outputs/figures/")
