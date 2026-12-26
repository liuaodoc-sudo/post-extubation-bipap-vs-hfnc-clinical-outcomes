-- ============================================================================
-- sql/02_mimic_note_and_cxr.sql
-- 【数据库：mimiciv｜对应 R 脚本：steps/Step_04_mimic_note_cxr.R】
-- 说明：全部为标准可执行只读 PostgreSQL SQL（无占位符）。
--       Step_05 会在内存中对主/次级队列精确过滤并执行 Brief Hospital Course 强化脱敏。
-- ============================================================================
SET default_transaction_read_only = on;

-- [2.01] 出院小结文本（MIMIC-IV-Note v2.2）
WITH adult_iv AS MATERIALIZED (
  SELECT DISTINCT i.stay_id, i.subject_id, i.hadm_id
  FROM mimiciv_icu.icustays i
  JOIN mimiciv_derived.age ag ON i.hadm_id = ag.hadm_id
  JOIN mimiciv_derived.ventilation v ON i.stay_id = v.stay_id
  WHERE ag.age >= 18
    AND v.ventilation_status = 'InvasiveVent'
),
nrs_ids AS MATERIALIZED (
  SELECT DISTINCT stay_id
  FROM mimiciv_derived.ventilation
  WHERE ventilation_status IN ('NonInvasiveVent', 'HFNC')
  UNION
  SELECT DISTINCT stay_id
  FROM mimiciv_icu.procedureevents
  WHERE itemid = 225794
  UNION
  SELECT DISTINCT stay_id
  FROM mimiciv_icu.chartevents
  WHERE itemid = 226732
    AND TRIM(value) IN ('Bipap mask', 'CPAP mask', 'High flow nasal cannula')
  UNION
  SELECT DISTINCT stay_id
  FROM mimiciv_icu.chartevents
  WHERE itemid IN (227579, 227580)
    AND valuenum IS NOT NULL AND valuenum > 0
),
nrs_cand AS MATERIALIZED (
  SELECT a.stay_id, a.subject_id, a.hadm_id
  FROM adult_iv a
  JOIN nrs_ids n ON a.stay_id = n.stay_id
)
SELECT d.hadm_id, d.text
FROM mimiciv_note.discharge d
JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON d.hadm_id = h.hadm_id;

-- [2.02] 放射学报告文本（Step_05 严格过滤 charttime 在 [E_true - 24 h, C_sym) 内的胸片）
WITH adult_iv AS MATERIALIZED (
  SELECT DISTINCT i.stay_id, i.subject_id, i.hadm_id
  FROM mimiciv_icu.icustays i
  JOIN mimiciv_derived.age ag ON i.hadm_id = ag.hadm_id
  JOIN mimiciv_derived.ventilation v ON i.stay_id = v.stay_id
  WHERE ag.age >= 18
    AND v.ventilation_status = 'InvasiveVent'
),
nrs_ids AS MATERIALIZED (
  SELECT DISTINCT stay_id
  FROM mimiciv_derived.ventilation
  WHERE ventilation_status IN ('NonInvasiveVent', 'HFNC')
  UNION
  SELECT DISTINCT stay_id
  FROM mimiciv_icu.procedureevents
  WHERE itemid = 225794
  UNION
  SELECT DISTINCT stay_id
  FROM mimiciv_icu.chartevents
  WHERE itemid = 226732
    AND TRIM(value) IN ('Bipap mask', 'CPAP mask', 'High flow nasal cannula')
  UNION
  SELECT DISTINCT stay_id
  FROM mimiciv_icu.chartevents
  WHERE itemid IN (227579, 227580)
    AND valuenum IS NOT NULL AND valuenum > 0
),
nrs_cand AS MATERIALIZED (
  SELECT a.stay_id, a.subject_id, a.hadm_id
  FROM adult_iv a
  JOIN nrs_ids n ON a.stay_id = n.stay_id
)
SELECT r.hadm_id, r.charttime, r.text
FROM mimiciv_note.radiology r
JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON r.hadm_id = h.hadm_id;
