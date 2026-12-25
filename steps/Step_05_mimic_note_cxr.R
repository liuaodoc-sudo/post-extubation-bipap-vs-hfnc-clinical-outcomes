# ==============================================================================
# Step_05_mimic_note_cxr：审计 MIMIC-IV-Note v2.2 出院小结覆盖度与支助前胸片（CXR）组间平衡
#
# 【新手复现说明】
#   - 连接数据库 : PostgreSQL mimiciv (mimiciv_note)（只读）+ 读 Step_04 数据
#   - 参考 SQL   : sql/02_mimic_note_and_cxr.sql
#   - 前置步骤   : Step_04
#   - 对应图表   : Figure S1B / Figure S3B 胸片参考线 / Table S3 / Table S8 / Table A7g
#   - 预计耗时   : 约 1-2 分钟
#   - 成功标志   : 671 例中 461 例（68.7%）有出院小结病程记录；2008-2019 胸片覆盖 287 例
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
step_banner("Step_05_mimic_note_cxr", "审计 MIMIC-IV-Note v2.2 出院小结覆盖度与支助前胸片（CXR）组间平衡", "671 例中 461 例（68.7%）有出院小结病程记录；2008-2019 胸片覆盖 287 例")

# ==============================================================================
# 02_blinded_note_intent_audit_v26.R
# Formal v2.6 Stage 1 Clinical Text & Pre-C Chest Radiology Audit (MIMIC-IV-Note v2.2)
#
# UPGRADES IN v2.6 (Addressing C2, AUD-10):
#   1. Restores accurate PhysioNet dataset version string "MIMIC-IV-Note v2.2".
#   2. Hardened outcome redaction regex intercepting terminal extubation, repeat/failed
#      extubation, floor/ward transfers, comfort/palliative extubation, AND truncating
#      Transitional/Active/Inactive/Chronic Issues sections (0/all & 0/100 regex hits).
#   3. Tracks BOTH literal "Brief Hospital Course:" AND "Hospital Course:" fallback
#      separately from discharge-summary availability AND explicitly exports
#      results/mimic_note_text_coverage_v26.csv isolating stays with NO parsable text.
#   4. Rebuilds algorithm-blinded, randomized-ID C2 clinician intent review packet
#      (internal_physionet_only/DO_NOT_DISTRIBUTE_C2_blinded_intent_review_sheet_v2.6.md)
#      containing the FULL outcome-redacted Brief Hospital Course text (not a 520-char
#      keyword snippet) with ZERO algorithmic verdict/arm hint columns, paired blank
#      reader1/reader2 CSV forms compatible with 04_adjudication_engine_v26.R, plus a
#      separate sealed key (DO_NOT_DISTRIBUTE_C2_SEALED_KEY_v2.6.csv) with exact IPW.
#   5. ZERO raw patient/stay/hadm/note IDs exported in public results/.
# ==============================================================================

.scr_dir <- LIB_DIR
source(file.path(LIB_DIR, "00_common_v26.R"))
setDTthreads(4L)
t0 <- proc.time()[3]

cat("========================================================================\n")
cat("v2.6 STAGE 1 — MIMIC-IV-NOTE HARDENED REDACTION & PRE-C CXR AUDIT\n")
cat("========================================================================\n\n")

s1 <- readRDS(file.path(V26_DATA, "mimic_stage1_v26.rds"))
stopifnot(isTRUE(s1$outcome_isolated))
d_niv <- copy(s1$d_niv_secondary)
d_bi  <- copy(s1$d_bipap_primary)

con <- connect_pg_ro("mimic", enable_nestloop = TRUE)
on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)

hids_sql <- paste(unique(d_niv$hadm_id), collapse = ",")
cat("[1/4] Querying discharge summaries & pre-C_sym chest radiology reports...\n")
disch_dt <- as.data.table(dbGetQuery(con, sprintf("
  SELECT hadm_id, text FROM mimiciv_note.discharge WHERE hadm_id IN (%s)
", hids_sql)))[, .(raw_text = paste(text, collapse = "\n")), by = hadm_id]

rad_dt <- as.data.table(dbGetQuery(con, sprintf("
  SELECT hadm_id, charttime, text FROM mimiciv_note.radiology WHERE hadm_id IN (%s)
", hids_sql)))
dbDisconnect(con)

rad_pre <- merge(rad_dt, d_niv[, .(stay_id, hadm_id, E_true, C_sym)], by = "hadm_id", allow.cartesian = TRUE)[
  charttime >= (E_true - 24 * 3600) & charttime < C_sym
]
rad_chest <- rad_pre[grepl("CHEST|PORTABLE AP|PA AND LAT|CXR|THORAX|PULMONARY|LUNG", text, ignore.case = TRUE)]
cat(sprintf("  Discharge notes=%d/%d stays | Pre-C chest radiology=%d rows (%d stays) (%.1fs)\n",
            nrow(disch_dt), nrow(d_niv), nrow(rad_chest), uniqueN(rad_chest$stay_id), proc.time()[3] - t0))

cat("\n[2/4] Applying hardened outcome redaction & extracting clinical intent cues...\n")
redact_discharge_v26 <- function(txt) {
  if (is.na(txt) || !nzchar(txt)) return(list(clean = "", header_type = "0_No_Note"))
  # Match "Brief Hospital Course:" first, then broader "Hospital Course:" fallback
  bhc_m <- regexpr("(?i)(Brief\\s+)?Hospital\\s+Course\\s*:", txt, perl = TRUE)
  if (bhc_m[1L] > 0L) {
    matched <- substr(txt, bhc_m[1L], bhc_m[1L] + attr(bhc_m, "match.length") - 1L)
    htype <- if (grepl("brief", matched, ignore.case = TRUE)) "1_Brief_Hospital_Course" else "2_Hospital_Course_Fallback"
    txt <- substr(txt, bhc_m[1L] + attr(bhc_m, "match.length"), nchar(txt))
  } else {
    return(list(clean = "", header_type = "3_DischNote_No_CourseHeader"))
  }
  # Hardened post-course section truncation (adds Transitional / Active / Inactive / Chronic Issues!)
  cut_pat <- paste0(
    "(?i)(?:\\n|^)\\s*(",
    "Medications on Admission|Discharge Medications|Discharge Disposition|Discharge Diagnosis|",
    "Discharge Condition|Discharge Instructions|Followup Instructions|Follow-up Instructions|",
    "Transitional Issues|Active Issues|Inactive Issues|Chronic Issues|Pertinent Results",
    ")\\s*:"
  )
  m <- regexpr(cut_pat, txt, perl = TRUE)
  if (m[1L] > 0L) txt <- substr(txt, 1L, m[1L] - 1L)
  # Also strip inline "TRANSITIONAL ISSUES" even without leading newline or colon
  m2 <- regexpr("(?i)\\bTRANSITIONAL\\s+ISSUES\\b", txt, perl = TRUE)
  if (m2[1L] > 0L) txt <- substr(txt, 1L, m2[1L] - 1L)

  # Hardened sentence-level outcome/disposition stripping (AUD-06 remediation)
  out_pat <- paste0(
    "(?i)(",
    "re-?intub\\w*|reintub\\w*|",
    "\\b(died|death|expired|deceased|passed away|autopsy|morgue|",
    "comfort measures|comfort care|\\bcmo\\b|hospice|palliative|withdrew care|withdrawal of care|",
    "tracheostom\\w*|trach\\b|discharged to|discharged home|snf|rehab facility|long-term acute)\\b|",
    "terminal(ly)?\\s+extub\\w*|palliative\\s+extub\\w*|",
    "intubated\\s+(a\\s+)?(second|third|2nd|3rd)\\s+time|",
    "(failure|failed|failing)\\s+(of\\s+)?extub\\w*|repeat\\s+(intub|extub)\\w*|",
    "extubated\\s+(twice|two\\s+times|multiple\\s+times|x\\s*[2-9])|",
    "(transferred|transfer|sent|called out|moved|stepped down)\\s+(out\\s+)?to\\s+(the\\s+)?(medicine\\s+)?(floor|medicine|medical\\s+ward|ward|step-?down|regular\\s+floor)|",
    "TRANSITIONAL\\s+ISSUES",
    ")"
  )
  # Normalize all soft wraps & repeated whitespace BEFORE sentence splitting so multi-space/wrapped phrases cannot escape regex!
  txt <- gsub("(?<=[^.!?:\\n])\\n(?=[^\\n])", " ", txt, perl = TRUE)
  txt <- gsub("[ \\t]+", " ", txt, perl = TRUE)
  sents <- unlist(strsplit(txt, "(?<=[.!?])\\s+|\\n+", perl = TRUE))
  sents_clean <- sents[!grepl(out_pat, sents, perl = TRUE)]
  # Second-pass guard on whitespace-normalized joined string for any cross-boundary phrase
  joined <- gsub("\\s+", " ", paste(sents_clean, collapse = " "))
  if (grepl(out_pat, joined, perl = TRUE)) {
    sents2 <- unlist(strsplit(joined, "(?<=[.!?;])\\s+", perl = TRUE))
    joined <- gsub("\\s+", " ", paste(sents2[!grepl(out_pat, sents2, perl = TRUE)], collapse = " "))
  }
  # Final safety redaction of any residual regex match even inside malformed punctuation-free blocks
  leak_guard <- "(?i)(terminal(ly)?\\s+extub\\w*|intubated\\s+a\\s+second\\s+time|failure\\s+of\\s+extubation|failed\\s+extub\\w*|repeat\\s+(intub|extub)\\w*|transferred\\s+to\\s+(the\\s+)?(medicine\\s+)?(floor|medicine|ward|step-?down)|sent\\s+to\\s+the\\s+floor|TRANSITIONAL\\s+ISSUES|re-?intub\\w*|comfort\\s+measures|hospice)"
  if (grepl(leak_guard, joined, perl = TRUE)) {
    joined <- gsub(leak_guard, "[REDACTED]", joined, perl = TRUE)
  }
  list(clean = trimws(joined), header_type = htype)
}

red_res <- lapply(disch_dt$raw_text, redact_discharge_v26)
disch_dt[, `:=`(
  clean_text  = vapply(red_res, `[[`, character(1L), "clean"),
  header_type = vapply(red_res, `[[`, character(1L), "header_type")
)]
disch_dt[, raw_text := NULL]
cat("  Discharge note header parsing breakdown:\n")
print(disch_dt[, .N, by = header_type])

score_note_cues <- function(ct) {
  has_txt <- !is.na(ct) & nzchar(ct)
  extub_mention <- has_txt & grepl("(?i)\\b(extubat\\w*|weaned off (the )?vent|liberated from (the )?vent|off (the )?ventilator)\\b", ct, perl = TRUE)
  bipap_mention <- has_txt & grepl("(?i)\\b(bi-?pap|bilevel|nppv|niv|non-?invasive (positive pressure )?vent)\\b", ct, perl = TRUE)
  cpap_mention  <- has_txt & grepl("(?i)\\b(cpap)\\b", ct, perl = TRUE)
  hfnc_mention  <- has_txt & grepl("(?i)\\b(hfnc|high[- ]flow nasal|high[- ]flow o2|high[- ]flow oxygen|optiflow|vapotherm|airvo)\\b", ct, perl = TRUE)
  sleep_home_pap <- has_txt & grepl(
    "(?i)(home\\s+(c|bi)pap|nocturnal\\s+(c|bi)pap|overnight\\s+(c|bi)pap|(c|bi)pap\\s+(at\\s+night|qhs|overnight|for\\s+osa|for\\s+sleep)|sleep\\s+apnea.{0,40}(c|bi)pap|(c|bi)pap.{0,40}sleep\\s+apnea|osa\\s+settings|home\\s+settings)",
    ct, perl = TRUE
  )
  acute_resp_cue <- has_txt & grepl(
    "(?i)\\b(respiratory distress|respiratory failure|hypox[ea]mi\\w*|hypoxi\\w*|desaturat\\w*|hypercapni\\w*|hypercarbi\\w*|respiratory acidosis|tachypne\\w*|increased work of breathing|\\bwob\\b|dyspne\\w*|shortness of breath|pulmonary edema|flash pulmonary|volume overload|fluid overload|mucus plug\\w*|atelectasis|stridor|aspiration|pneumonia|increased oxygen requirement|oxygen requirement|escalat\\w*|worsening (oxygen|respiratory|hypox))\\b",
    ct, perl = TRUE
  )
  device_rescue_ctx <- has_txt & grepl(
    "(?i)((bi-?pap|cpap|hfnc|high[- ]flow|optiflow|niv|nppv).{0,120}(distress|hypox|desat|hypercap|acidosis|tachypn|edema|overload|atelectas|failure|wob|extubat|wean)|(distress|hypox|desat|hypercap|acidosis|tachypn|edema|overload|atelectas|failure|wob|extubat).{0,120}(bi-?pap|cpap|hfnc|high[- ]flow|optiflow|niv|nppv))",
    ct, perl = TRUE
  )
  intent_cat <- fifelse(!has_txt, "0_No_Parsed_Course_Text",
                fifelse(acute_resp_cue & !sleep_home_pap, "1_Acute_Rescue_Signal_Only",
                fifelse(acute_resp_cue &  sleep_home_pap, "2_Mixed_Acute_and_OSA_HomePAP",
                fifelse(!acute_resp_cue & sleep_home_pap, "3_Sleep_HomePAP_Only_NoAcuteCue",
                        "4_No_Explicit_Resp_or_PAP_Cue"))))
  data.table(has_note_text = has_txt, extub_mention = extub_mention, bipap_mention = bipap_mention,
             cpap_mention = cpap_mention, hfnc_mention = hfnc_mention, sleep_home_pap = sleep_home_pap,
             acute_resp_cue = acute_resp_cue, device_rescue_ctx = device_rescue_ctx, intent_cat = intent_cat)
}

note_scored <- cbind(disch_dt[, .(hadm_id, header_type)], score_note_cues(disch_dt$clean_text))

cat("[3/4] Scoring strictly pre-C_sym chest radiology findings (negation-guarded)...\n")
score_cxr <- function(txt_vec) {
  t_all <- paste(txt_vec, collapse = " ")
  has_pos <- function(pos_pat) {
    sents <- unlist(strsplit(t_all, "(?<=[.!?])\\s+|\\n+", perl = TRUE))
    hits <- sents[grepl(pos_pat, sents, perl = TRUE)]
    if (length(hits) == 0L) return(FALSE)
    any(!grepl(paste0("(?i)\\b(no|without|absent|resolved|clear of|free of|negative for|ruled out)\\b.{0,35}(", pos_pat, ")"),
               hits, perl = TRUE))
  }
  ed <- has_pos("(?i)(pulmonary edema|vascular congestion|interstitial edema|fluid overload|volume overload|cephalization)")
  ef <- has_pos("(?i)(pleural effusion|effusions)")
  at <- has_pos("(?i)(atelectasis|atelectatic)")
  pn <- has_pos("(?i)(pneumonia|consolidation|infiltrate|multifocal opacit|airspace opacit)")
  list(has_preC_cxr = TRUE, cxr_edema = ed, cxr_effusion = ef, cxr_atelectasis = at,
       cxr_pna_opac = pn, cxr_any_abn = (ed || ef || at || pn))
}
cxr_agg <- rad_chest[, score_cxr(text), by = stay_id]

m_all <- merge(d_niv[, .(stay_id, hadm_id, arm, arm_detail, E_src, anchor_year_group, is_night_C, prior_osa, co2_3cat, has_discharge, ow_v2)],
               note_scored, by = "hadm_id", all.x = TRUE)
m_all <- merge(m_all, cxr_agg, by = "stay_id", all.x = TRUE)
for (cc in c("has_note_text","extub_mention","bipap_mention","cpap_mention","hfnc_mention",
             "sleep_home_pap","acute_resp_cue","device_rescue_ctx",
             "has_preC_cxr","cxr_edema","cxr_effusion","cxr_atelectasis","cxr_pna_opac","cxr_any_abn")) {
  m_all[is.na(get(cc)), (cc) := FALSE]
}
m_all[is.na(intent_cat), intent_cat := "0_No_Parsed_Course_Text"]
m_all[is.na(header_type), header_type := "0_No_Note"]

note_sum_arm <- m_all[has_note_text == TRUE, .(
  n_with_course_txt   = .N,
  extub_mention_pct   = round(100 * mean(extub_mention), 1),
  assigned_dev_pct    = round(100 * mean(if (.BY$arm_detail == "BiPAP") bipap_mention else if (.BY$arm_detail == "CPAP") cpap_mention else hfnc_mention), 1),
  acute_resp_cue_pct  = round(100 * mean(acute_resp_cue), 1),
  device_rescue_pct   = round(100 * mean(device_rescue_ctx), 1),
  sleep_home_pap_pct  = round(100 * mean(sleep_home_pap), 1),
  cat1_acute_only_pct = round(100 * mean(intent_cat == "1_Acute_Rescue_Signal_Only"), 1),
  cat2_mixed_osa_pct  = round(100 * mean(intent_cat == "2_Mixed_Acute_and_OSA_HomePAP"), 1),
  cat3_sleep_only_n   = sum(intent_cat == "3_Sleep_HomePAP_Only_NoAcuteCue"),
  cat3_sleep_only_pct = round(100 * mean(intent_cat == "3_Sleep_HomePAP_Only_NoAcuteCue"), 1),
  cat4_unment_pct     = round(100 * mean(intent_cat == "4_No_Explicit_Resp_or_PAP_Cue"), 1)
), by = arm_detail][order(arm_detail)]
print(note_sum_arm)

extub_by_esrc <- m_all[arm_detail %in% c("BiPAP", "HFNC") & has_note_text == TRUE, .(
  n_with_course_txt = .N, extub_mention_n = sum(extub_mention),
  extub_mention_pct = round(100 * mean(extub_mention), 1),
  acute_resp_cue_pct = round(100 * mean(acute_resp_cue), 1)
), by = .(E_src, arm_detail)][order(E_src, arm_detail)]

# Pre-C CXR & Note availability balance on Primary BiPAP vs HFNC
m_bi <- merge(d_bi[, .(stay_id, hadm_id, arm, arm_detail, E_src, anchor_year_group, is_night_C, has_discharge, ow_v2)],
              note_scored, by = "hadm_id", all.x = TRUE)
m_bi <- merge(m_bi, cxr_agg, by = "stay_id", all.x = TRUE)
for (cc in c("has_note_text","extub_mention","bipap_mention","cpap_mention","hfnc_mention",
             "sleep_home_pap","acute_resp_cue","device_rescue_ctx",
             "has_preC_cxr","cxr_edema","cxr_effusion","cxr_atelectasis","cxr_pna_opac","cxr_any_abn")) {
  m_bi[is.na(get(cc)), (cc) := FALSE]
}
m_bi[is.na(intent_cat), intent_cat := "0_No_Parsed_Course_Text"]
m_bi[is.na(header_type), header_type := "0_No_Note"]

cxr_vars <- c("has_preC_cxr", "cxr_edema", "cxr_effusion", "cxr_atelectasis", "cxr_pna_opac", "cxr_any_abn")
cxr_lbls <- c("Pre-C Chest Radiology Available (2008-2019)", "CXR: Pulmonary Edema / Fluid Overload",
              "CXR: Pleural Effusion", "CXR: Atelectasis", "CXR: Pneumonia / Consolidation / Opacity",
              "CXR: Any Acute Thoracic Abnormality")
cxr_bal <- rbindlist(lapply(seq_along(cxr_vars), function(i) {
  cv <- cxr_vars[i]
  sub <- if (cv == "has_preC_cxr") m_bi[anchor_year_group != "2020 - 2022"] else m_bi[has_preC_cxr == TRUE]
  a_s <- as.integer(sub$arm == "NIV"); w_s <- sub$ow_v2; v_s <- as.integer(sub[[cv]])
  data.table(Finding = cxr_lbls[i], Denom = sprintf("n=%d (%d/%d)", nrow(sub), sum(a_s==1), sum(a_s==0)),
             BiPAP_Unw = fmt_n_pct(v_s[a_s==1]), HFNC_Unw = fmt_n_pct(v_s[a_s==0]), SMD_Unw = round(calc_smd_unw(v_s, a_s), 3),
             BiPAP_OW = fmt_w_pct(v_s[a_s==1], w_s[a_s==1]), HFNC_OW = fmt_w_pct(v_s[a_s==0], w_s[a_s==0]),
             SMD_OW = round(calc_smd_unw(v_s, a_s, w_s), 3))
}))

sub_nt <- m_bi[has_note_text == TRUE]
a_nt <- as.integer(sub_nt$arm == "NIV"); w_nt <- sub_nt$ow_v2
note_ow_bal <- data.table(
  Cue = c("Explicit Extubation Mention", "Acute Respiratory Deterioration Cue",
          "Sleep Apnea / Home-PAP / Nocturnal Mention", "Sleep-Only Without Acute Cue"),
  Denom = rep(sprintf("n=%d (%d/%d)", nrow(sub_nt), sum(a_nt==1), sum(a_nt==0)), 4L),
  BiPAP_Unw = c(fmt_n_pct(sub_nt$extub_mention[a_nt==1]), fmt_n_pct(sub_nt$acute_resp_cue[a_nt==1]),
                fmt_n_pct(sub_nt$sleep_home_pap[a_nt==1]), fmt_n_pct(sub_nt$intent_cat[a_nt==1]=="3_Sleep_HomePAP_Only_NoAcuteCue")),
  HFNC_Unw  = c(fmt_n_pct(sub_nt$extub_mention[a_nt==0]), fmt_n_pct(sub_nt$acute_resp_cue[a_nt==0]),
                fmt_n_pct(sub_nt$sleep_home_pap[a_nt==0]), fmt_n_pct(sub_nt$intent_cat[a_nt==0]=="3_Sleep_HomePAP_Only_NoAcuteCue")),
  SMD_Unw   = round(c(calc_smd_unw(sub_nt$extub_mention, a_nt), calc_smd_unw(sub_nt$acute_resp_cue, a_nt),
                      calc_smd_unw(sub_nt$sleep_home_pap, a_nt), calc_smd_unw(sub_nt$intent_cat=="3_Sleep_HomePAP_Only_NoAcuteCue", a_nt)), 3),
  BiPAP_OW  = c(fmt_w_pct(sub_nt$extub_mention[a_nt==1], w_nt[a_nt==1]), fmt_w_pct(sub_nt$acute_resp_cue[a_nt==1], w_nt[a_nt==1]),
                fmt_w_pct(sub_nt$sleep_home_pap[a_nt==1], w_nt[a_nt==1]), fmt_w_pct(sub_nt$intent_cat[a_nt==1]=="3_Sleep_HomePAP_Only_NoAcuteCue", w_nt[a_nt==1])),
  HFNC_OW   = c(fmt_w_pct(sub_nt$extub_mention[a_nt==0], w_nt[a_nt==0]), fmt_w_pct(sub_nt$acute_resp_cue[a_nt==0], w_nt[a_nt==0]),
                fmt_w_pct(sub_nt$sleep_home_pap[a_nt==0], w_nt[a_nt==0]), fmt_w_pct(sub_nt$intent_cat[a_nt==0]=="3_Sleep_HomePAP_Only_NoAcuteCue", w_nt[a_nt==0])),
  SMD_OW    = round(c(calc_smd_unw(sub_nt$extub_mention, a_nt, w_nt), calc_smd_unw(sub_nt$acute_resp_cue, a_nt, w_nt),
                      calc_smd_unw(sub_nt$sleep_home_pap, a_nt, w_nt), calc_smd_unw(sub_nt$intent_cat=="3_Sleep_HomePAP_Only_NoAcuteCue", a_nt, w_nt)), 3)
)

# Export explicit note text coverage & no-parsable-text denominator breakdown (C2 / C05: explicitly counts post-redaction empty!)
note_cov_dt <- rbindlist(list(
  m_all[, .(
    cohort = "Secondary_Total_NIV_and_HFNC",
    n_total = .N,
    has_disch_note_n = sum(has_discharge),
    has_disch_note_pct = round(100 * mean(has_discharge), 1),
    parsed_brief_hc_hdr_n = sum(header_type == "1_Brief_Hospital_Course"),
    parsed_fallback_hc_hdr_n = sum(header_type == "2_Hospital_Course_Fallback"),
    empty_after_redaction_n = sum(header_type %in% c("1_Brief_Hospital_Course", "2_Hospital_Course_Fallback") & !has_note_text),
    parsed_course_total_n = sum(has_note_text),
    parsed_course_total_pct = round(100 * mean(has_note_text), 1),
    disch_no_course_hdr_n = sum(header_type == "3_DischNote_No_CourseHeader"),
    no_disch_note_n = sum(header_type == "0_No_Note"),
    no_parsable_text_total_n = sum(!has_note_text),
    no_parsable_text_total_pct = round(100 * mean(!has_note_text), 1),
    ow_unreadable_pct = round(100 * weighted.mean(!has_note_text, ow_v2), 2)
  ), by = arm_detail][order(arm_detail)],
  m_bi[, .(
    cohort = "Primary_BiPAP_vs_HFNC",
    n_total = .N,
    has_disch_note_n = sum(has_discharge),
    has_disch_note_pct = round(100 * mean(has_discharge), 1),
    parsed_brief_hc_hdr_n = sum(header_type == "1_Brief_Hospital_Course"),
    parsed_fallback_hc_hdr_n = sum(header_type == "2_Hospital_Course_Fallback"),
    empty_after_redaction_n = sum(header_type %in% c("1_Brief_Hospital_Course", "2_Hospital_Course_Fallback") & !has_note_text),
    parsed_course_total_n = sum(has_note_text),
    parsed_course_total_pct = round(100 * mean(has_note_text), 1),
    disch_no_course_hdr_n = sum(header_type == "3_DischNote_No_CourseHeader"),
    no_disch_note_n = sum(header_type == "0_No_Note"),
    no_parsable_text_total_n = sum(!has_note_text),
    no_parsable_text_total_pct = round(100 * mean(!has_note_text), 1),
    ow_unreadable_pct = round(100 * weighted.mean(!has_note_text, ow_v2), 2)
  ), by = arm_detail][order(arm_detail)]
))
# Verify exact arithmetic closure: parsed_brief_hc_hdr_n + parsed_fallback_hc_hdr_n - empty_after_redaction_n == parsed_course_total_n
stopifnot(all(note_cov_dt$parsed_brief_hc_hdr_n + note_cov_dt$parsed_fallback_hc_hdr_n - note_cov_dt$empty_after_redaction_n == note_cov_dt$parsed_course_total_n))
stopifnot(all(note_cov_dt$parsed_course_total_n + note_cov_dt$no_parsable_text_total_n == note_cov_dt$n_total))
cat("  Explicit Note Text Coverage & Post-Redaction Empty-Text Reconciliation (C05):\n")
print(note_cov_dt)

cat("\n[4/4] Generating algorithm-blinded FULL-TEXT C2 clinician intent review packet + blank reader forms + sealed key (DUA-isolated)...\n")
source(file.path(.scr_dir, "04_adjudication_engine_v26.R"))
set.seed(20261221L)
m_bi_txt <- merge(m_bi[has_note_text == TRUE], disch_dt[, .(hadm_id, clean_text)], by = "hadm_id")
strat_sample_50 <- function(dt_arm) {
  dt_arm[, strat := paste0(arm_detail, "_", E_src, "_N", is_night_C)]
  tab <- dt_arm[, .N, by = strat][order(strat)]
  tab[, alloc := pmax(1L, round(50 * N / sum(N)))]
  diff_n <- 50L - sum(tab$alloc)
  if (diff_n != 0L) tab$alloc[which.max(tab$N)] <- tab$alloc[which.max(tab$N)] + diff_n
  rbindlist(lapply(seq_len(nrow(tab)), function(i) {
    sub <- dt_arm[strat == tab$strat[i]]
    n_take <- min(nrow(sub), tab$alloc[i])
    picked <- sub[sample.int(nrow(sub), n_take)]
    picked[, `:=`(stratum_N = nrow(sub), stratum_n = n_take, inv_prob_wt = round(nrow(sub) / n_take, 4))]
    picked
  }))
}
samp_bi <- strat_sample_50(copy(m_bi_txt[arm_detail == "BiPAP"]))
samp_hf <- strat_sample_50(copy(m_bi_txt[arm_detail == "HFNC"]))
samp_100 <- rbindlist(list(samp_bi, samp_hf))
# Randomly permute row order across BOTH arms so case numbering conveys ZERO arm/stratum signal!
set.seed(20261231L)
samp_100 <- samp_100[sample.int(nrow(samp_100))]
samp_100[, case_id := sprintf("INTENT_%03d", .I)]

# C05 UPGRADE: Provide FULL outcome-redacted Brief Hospital Course text (no 520-char truncation!)
samp_100[, full_redacted_text := vapply(clean_text, function(ct) {
  if (is.na(ct) || !nzchar(ct)) return("[Empty after redaction]")
  gsub("\\s+", " ", ct)
}, character(1L))]

# HARD ZERO-LEAKAGE SELF-ASSERTION on specified outcome-redaction regex across ALL cleaned notes & n=100 FULL texts!
leak_pat <- "(?i)(terminal(ly)?\\s+extub|intubated a second time|failure of extubation|failed extub|repeat (intub|extub)|transferred to (the )?(medicine )?(floor|medicine|ward|step-?down)|sent to the floor|TRANSITIONAL ISSUES|re-?intub|comfort measures|hospice)"
n_leaks_all <- sum(grepl(leak_pat, disch_dt$clean_text, perl = TRUE))
n_leaks <- sum(grepl(leak_pat, samp_100$full_redacted_text, perl = TRUE))
cat(sprintf("  Outcome-redaction regex self-check: ALL notes=%d hits | n=100 FULL texts=%d hits\n", n_leaks_all, n_leaks))
stopifnot(n_leaks_all == 0L, n_leaks == 0L)

# Write algorithm-blinded FULL-TEXT review dossier ONLY to internal_physionet_only/ (NEVER public!)
pkt_lines <- c(
  "# C2 TREATMENT-INTENT ALGORITHM-BLINDED CLINICIAN ADJUDICATION PACKET — INTERNAL PHYSIONET USE ONLY",
  "",
  "> **DATA GOVERNANCE WARNING (PhysioNet MIMIC-IV-Note v2.2 DUA)**:",
  "> This file contains **full outcome-redacted Brief Hospital Course texts** for **independent dual-physician**",
  "> treatment-intent adjudication ONLY. Per PhysioNet DUA requirements, clinical free-text MUST NOT be attached",
  "> to journal supplementary appendices or uploaded to public repositories.",
  ">",
  "> **BLINDING & ADJUDICATION SPECIFICATION (C05)**:",
  "> - Case IDs (`INTENT_001`..`INTENT_100`) are **randomly shuffled across arms and strata**.",
  "> - **Algorithmic verdicts and arm flags are hidden** (no `Arm`, `E_src`, `Night`, `Intent_Cat`, `Acute_Cue`, or `Sleep_PAP` columns).",
  "> - **Realistic Blinding Disclosure**: Clinical prose naturally mentions respiratory devices (e.g., BiPAP, HFNC, CPAP) and",
  ">   contextual timing; redaction strips algorithmic fields and specified post-T outcome/disposition phrases, NOT organic device",
  ">   mentions in clinical narratives. Full redacted Brief Hospital Course text is supplied (replacing truncated snippets).",
  "> - Record independent ratings in the paired blank forms (`DO_NOT_DISTRIBUTE_C2_adjudication_form_reader1_v2.6.csv` / `reader2`)",
  ">   using `decision` in `{acute, routine, mixed, U}`, `episode_link` in `{Y, N, U}`, and mandatory `evidence`.",
  ">   Per `review_guard(..., task='C2')` in `scripts/04_adjudication_engine_v26.R`, any stay with `episode_link != 'Y'` MUST score `decision = 'U'`.",
  "> - Post-adjudication multi-field validation (`review_guard()`), pre-arbitration Cohen's kappa, readable-frame estimates (`population = readable_461`), and full-cohort coverage-adjusted bounds + linearized finite-population SE (`full_population = primary_671`, returning `$intent_scenarios`) are computed via `assess_adjudication(..., task='C2')` in `scripts/04_adjudication_engine_v26.R`",
  ">   using the sealed key (`DO_NOT_DISTRIBUTE_C2_SEALED_KEY_v2.6.csv`). When multiple support episodes occur, score `episode_link = 'Y'` ONLY when the text links intent to the target post-extubation first confirmed support; otherwise score `episode_link != 'Y'` and `decision = 'U'`.",
  ""
)
for (i in seq_len(nrow(samp_100))) {
  pkt_lines <- c(pkt_lines,
                 sprintf("## %s", samp_100$case_id[i]),
                 "",
                 samp_100$full_redacted_text[i],
                 "")
}
writeLines(enc2utf8(pkt_lines), file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C2_blinded_intent_review_sheet_v2.6.md"), useBytes = TRUE)

# Export blank independent reader1 & reader2 CSV forms compatible with 04_adjudication_engine_v26.R!
c2_forms <- blank_cases(samp_100$case_id, task = "C2")
fwrite(c2_forms$reader1, file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C2_adjudication_form_reader1_v2.6.csv"))
fwrite(c2_forms$reader2, file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C2_adjudication_form_reader2_v2.6.csv"))

# Write separate SEALED KEY strictly inside internal_physionet_only/ (for post-adjudication unblinding & IPW weighting!)
sealed_key_c2 <- samp_100[, .(
  case_id, stay_id, hadm_id, arm_detail, E_src, is_night_C,
  stratum = strat, stratum_N, stratum_n, inv_prob_wt,
  algo_intent_cat = intent_cat, algo_acute_cue = acute_resp_cue, algo_sleep_pap = sleep_home_pap
)]
fwrite(sealed_key_c2, file.path(V26_PRIV, "DO_NOT_DISTRIBUTE_C2_SEALED_KEY_v2.6.csv"))

# Export ONLY de-identified aggregate tables to results/
fwrite(note_cov_dt,   file.path(V26_RES, "mimic_note_text_coverage_v26.csv"))
fwrite(note_sum_arm,  file.path(V26_RES, "mimic_note_intent_summary_by_arm_v26.csv"))
fwrite(extub_by_esrc, file.path(V26_RES, "mimic_note_extub_by_esrc_v26.csv"))
fwrite(cxr_bal,       file.path(V26_RES, "mimic_preC_cxr_balance_v26.csv"))
fwrite(note_ow_bal,   file.path(V26_RES, "mimic_note_cue_ow_balance_v26.csv"))

saveRDS(m_all[, .(stay_id, hadm_id, arm_detail, header_type, has_note_text, extub_mention, bipap_mention, cpap_mention, hfnc_mention,
                  sleep_home_pap, acute_resp_cue, device_rescue_ctx, intent_cat,
                  has_preC_cxr, cxr_edema, cxr_effusion, cxr_atelectasis, cxr_pna_opac, cxr_any_abn)],
        file.path(V26_DATA, "mimic_note_flags_v26.rds"))

cat(sprintf("\nMIMIC-IV-Note v2.2 hardened audit & FULL-TEXT algorithm-blinded C2 packet COMPLETE in %.1fs (0 regex leaks; DUA-isolated)!\n", proc.time()[3] - t0))

step_done("Step_05_mimic_note_cxr", .t_step_start, "outputs/analysis_v2.6/results/mimic_preC_cxr_balance_v26.csv 等")
