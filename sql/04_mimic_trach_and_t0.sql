-- ============================================================================
-- sql/04_mimic_deep_trach_and_t0.sql
-- 【数据库：mimiciv｜对应 R 脚本：steps/Step_11_extract_trach_t0.R】
-- 说明：全部 6 条查询均为标准可执行只读 PostgreSQL SQL（无占位符），
--       用于核验 9 例气切优先住院精确时序、T = 0 同秒分层及近 2 h 异常生命体征。
-- ============================================================================
SET default_transaction_read_only = on;

-- [4.01] 出院与死亡时间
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
SELECT a.hadm_id, a.dischtime, a.deathtime
FROM mimiciv_hosp.admissions a
JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON a.hadm_id = h.hadm_id;

-- [4.02] 全住院 ICU stays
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
SELECT ic.stay_id, ic.hadm_id, ic.intime, ic.outtime
FROM mimiciv_icu.icustays ic
JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON ic.hadm_id = h.hadm_id;

-- [4.03] 全住院派生通气片段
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
),
cand_hosp_stays AS MATERIALIZED (
  SELECT DISTINCT ic.stay_id, ic.hadm_id
  FROM mimiciv_icu.icustays ic
  JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON ic.hadm_id = h.hadm_id
)
SELECT v.stay_id, v.starttime, v.endtime, v.ventilation_status
FROM mimiciv_derived.ventilation v
JOIN cand_hosp_stays hs ON v.stay_id = hs.stay_id
WHERE v.ventilation_status IN ('InvasiveVent', 'Tracheostomy', 'NonInvasiveVent', 'HFNC');

-- [4.04] 全住院插管/通气/气切操作码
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
),
cand_hosp_stays AS MATERIALIZED (
  SELECT DISTINCT ic.stay_id, ic.hadm_id
  FROM mimiciv_icu.icustays ic
  JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON ic.hadm_id = h.hadm_id
)
SELECT pe.stay_id, pe.starttime, pe.endtime, pe.itemid
FROM mimiciv_icu.procedureevents pe
JOIN cand_hosp_stays hs ON pe.stay_id = hs.stay_id
WHERE pe.itemid IN (224385, 225792, 225448, 226237);

-- [4.05] T = 0 同秒支持分层与气道佐证参数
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
),
cand_hosp_stays AS MATERIALIZED (
  SELECT DISTINCT ic.stay_id, ic.hadm_id
  FROM mimiciv_icu.icustays ic
  JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON ic.hadm_id = h.hadm_id
)
SELECT ce.stay_id, ce.charttime, ce.itemid, TRIM(ce.value) AS val, ce.valuenum
FROM mimiciv_icu.chartevents ce
JOIN cand_hosp_stays hs ON ce.stay_id = hs.stay_id
WHERE ce.itemid IN (226732, 220339, 223848, 223849, 224695, 224701, 227579, 227580, 223834);

-- [4.06] 近 2 h 异常呼吸频率（220210/224690）与 SpO2（220277）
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
SELECT ce.stay_id, ce.charttime, ce.itemid, ce.valuenum
FROM mimiciv_icu.chartevents ce
JOIN nrs_cand c ON ce.stay_id = c.stay_id
WHERE ce.itemid IN (220210, 224690, 220277)
  AND ce.valuenum IS NOT NULL;
