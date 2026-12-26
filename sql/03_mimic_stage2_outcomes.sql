-- ============================================================================
-- sql/03_mimic_stage2_outcomes_and_rsi.sql
-- 【数据库：mimiciv｜对应 R 脚本：steps/Step_06_mimic_stage2_outcomes.R】
-- 说明：全部 8 条查询均为标准可执行只读 PostgreSQL SQL（无占位符）。
--       按 hadm_id 覆盖本次住院的全部 ICU stay（cand_hosp_stays CTE）；
--       R 端严格在 > T_conf 判定结局、跨 T 截断与生成盲态 C1 时间线。
-- ============================================================================
SET default_transaction_read_only = on;

-- [3.01] 出院时间、院内死亡时间与社会保障可链接死亡日期（patients.dod）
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
SELECT a.hadm_id, a.dischtime, a.deathtime, a.hospital_expire_flag, p.dod
FROM mimiciv_hosp.admissions a
JOIN mimiciv_hosp.patients p ON a.subject_id = p.subject_id
JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON a.hadm_id = h.hadm_id;

-- [3.02] 本次住院全部 ICU stay（用于 0–168 h 四状态定位与精确 ICU 观察人时）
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

-- [3.03] 全住院派生通气片段（AC-IMV 跨 T 截断、未佐证规则对比与 28 天 VFD）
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

-- [3.04] 全住院气道与通气操作事件（224385 插管, 225792 有创通气, 225448/226237 气切, 225794 NIV）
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
WHERE pe.itemid IN (224385, 225792, 225448, 226237, 225794);

-- [3.05] 全住院气道界面、呼吸机模式/参数、双水平压力与氧疗流量（佐证规则 + 跨模式转换 + C1 时间线）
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
WHERE ce.itemid IN (226732, 220339, 223848, 223849, 224684, 224685, 224695, 224701,
                    227579, 227580, 227582, 223834, 223835);

-- [3.06] ICU 输注表插管诱导/肌松药（RSI 审计与 C1 时间线辅助信息）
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
SELECT inp.stay_id, inp.starttime, inp.itemid
FROM mimiciv_icu.inputevents inp
JOIN cand_hosp_stays hs ON inp.stay_id = hs.stay_id
WHERE inp.itemid IN (221555, 221712, 222062, 222168, 229233);

-- [3.07] EMAR 给药记录插管诱导/肌松药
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
SELECT e.hadm_id, e.charttime, TRIM(e.medication) AS med
FROM mimiciv_hosp.emar e
JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON e.hadm_id = h.hadm_id
WHERE e.medication ~* 'etomidate|succinylcholine|rocuronium|vecuronium|cisatracurium|atracurium|ketamine|propofol';

-- [3.08] 出院小结文本（用于 204 例结构化关键词共现审计）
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
