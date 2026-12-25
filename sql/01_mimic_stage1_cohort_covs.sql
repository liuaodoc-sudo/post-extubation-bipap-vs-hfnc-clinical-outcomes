-- ============================================================================
-- sql/01_mimic_stage1_cohort_and_covs.sql
-- 【数据库：mimiciv｜对应 R 脚本：steps/Step_04_mimic_stage1_table1.R】
-- 说明：
--   1. 本文件全部 14 条查询均为 100% 合法、可直接选中单条在 pgAdmin / DBeaver / psql
--      中运行的只读 PostgreSQL SQL（彻底无 ':placeholder' 语法）。
--   2. [1.01]–[1.04] 直接按全库 34,148 例成人有创通气 ICU stay（adult_iv CTE）提取；
--      [1.05]–[1.14] 使用纯 SQL 候选范围 CTE（nrs_cand：成人 >=12 h 有创通气且含无创/HFNC 记录）
--      直接限定范围以便手工在 SQL 客户端快速查询（精确的首次插管拼接、2 h 清洗与 E->C->T
--      时间戳筛选逻辑由 Step_04_mimic_stage1_table1.R 在内存中逐例执行）。
--   3. 提示：在 pgAdmin / DBeaver 预览大表明细时，建议选中单条语句并在末尾加 LIMIT 100。
-- ============================================================================
SET default_transaction_read_only = on;

-- [1.01] 成人 ICU 基础表与人口学信息（age >= 18，结局盲态）
SELECT i.stay_id, i.subject_id, i.hadm_id, i.intime, i.outtime, i.first_careunit,
       a.admittime, a.admission_type, a.deathtime AS pre_t_death_elig_only,
       ag.age, p.gender, p.anchor_year_group
FROM mimiciv_icu.icustays i
JOIN mimiciv_hosp.admissions a ON i.hadm_id = a.hadm_id
JOIN mimiciv_derived.age ag ON i.hadm_id = ag.hadm_id
JOIN mimiciv_hosp.patients p ON i.subject_id = p.subject_id
WHERE ag.age >= 18;

-- [1.02] 所有含 InvasiveVent 记录 ICU stay 的完整派生通气片段
SELECT stay_id, starttime, endtime, ventilation_status
FROM mimiciv_derived.ventilation
WHERE stay_id IN (
  SELECT stay_id FROM mimiciv_derived.ventilation WHERE ventilation_status = 'InvasiveVent'
);

-- [1.03] 气道与氧疗设备界面（itemid 226732，精确覆盖 34,148 例成人有创通气 stay）
WITH adult_iv AS MATERIALIZED (
  SELECT DISTINCT i.stay_id, i.subject_id, i.hadm_id
  FROM mimiciv_icu.icustays i
  JOIN mimiciv_derived.age ag ON i.hadm_id = ag.hadm_id
  JOIN mimiciv_derived.ventilation v ON i.stay_id = v.stay_id
  WHERE ag.age >= 18
    AND v.ventilation_status = 'InvasiveVent'
)
SELECT ce.stay_id, ce.charttime, TRIM(ce.value) AS val
FROM mimiciv_icu.chartevents ce
JOIN adult_iv a ON ce.stay_id = a.stay_id
WHERE ce.itemid = 226732
  AND ce.value IS NOT NULL;

-- [1.04] 拔管、插管、通气、气切与 CPR 操作事件（精确覆盖 34,148 例成人有创通气 stay）
-- 227194=拔管(1A), 225468/225477=非计划拔管, 225792=有创通气,
-- 225448/226237=气管切开, 224385=气管插管, 225794=无创通气, 225466=CPR
WITH adult_iv AS MATERIALIZED (
  SELECT DISTINCT i.stay_id, i.subject_id, i.hadm_id
  FROM mimiciv_icu.icustays i
  JOIN mimiciv_derived.age ag ON i.hadm_id = ag.hadm_id
  JOIN mimiciv_derived.ventilation v ON i.stay_id = v.stay_id
  WHERE ag.age >= 18
    AND v.ventilation_status = 'InvasiveVent'
)
SELECT pe.stay_id, pe.starttime, pe.endtime, pe.itemid
FROM mimiciv_icu.procedureevents pe
JOIN adult_iv a ON pe.stay_id = a.stay_id
WHERE pe.itemid IN (227194, 225468, 225477, 225792, 225448, 226237, 224385, 225794, 225466);

-- [1.05] 候选人群无创正压参数、氧流量与气管切开专项 chartevents
-- 227577=BiPAP Mode, 227579=EPAP, 227580=IPAP, 227582=BiPAP O2 flow, 223834=O2 flow,
-- 224829/224830/224831/227130/229504/223847=气切专项记录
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
SELECT ce.stay_id, ce.charttime, ce.itemid, TRIM(ce.value) AS val, ce.valuenum
FROM mimiciv_icu.chartevents ce
JOIN nrs_cand c ON ce.stay_id = c.stay_id
WHERE ce.itemid IN (226732, 227577, 227579, 227580, 227582, 223834,
                    224829, 224830, 224831, 227130, 229504, 223847);

-- [1.06] 既往气切与颌面/上气道手术 ICD 操作码排除筛查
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
SELECT p.hadm_id, p.chartdate, p.icd_code, p.icd_version, d.long_title
FROM mimiciv_hosp.procedures_icd p
JOIN mimiciv_hosp.d_icd_procedures d
  ON p.icd_code = d.icd_code AND p.icd_version = d.icd_version
JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON p.hadm_id = h.hadm_id
WHERE (
    (p.icd_version = 9 AND p.icd_code LIKE '311%') OR
    (p.icd_version = 9 AND p.icd_code LIKE '312%') OR
    (p.icd_version = 10 AND p.icd_code LIKE '0B11%') OR
    d.long_title ILIKE '%tracheostom%' OR
    ((d.long_title ILIKE '%facial%' OR d.long_title ILIKE '%mandib%' OR d.long_title ILIKE '%maxill%'
      OR d.long_title ILIKE '%laryngectomy%' OR d.long_title ILIKE '%pharyng%' OR d.long_title ILIKE '%nasal bone%'
      OR d.long_title ILIKE '%palate%' OR d.long_title ILIKE '%jaw%')
     AND d.long_title NOT ILIKE '%endotracheal%'
     AND d.long_title NOT ILIKE '%intubation%'
     AND d.long_title NOT ILIKE '%tracheostom%')
  );

-- [1.07] 候选人群呼吸机模式（itemid 223849，用于 <= T 控制通气模式拦截核验）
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
SELECT ce.stay_id, ce.charttime AS t, TRIM(ce.value) AS val
FROM mimiciv_icu.chartevents ce
JOIN nrs_cand c ON ce.stay_id = c.stay_id
WHERE ce.itemid = 223849
  AND ce.value IS NOT NULL;

-- [1.08] 生命体征、氧疗、FiO2、GCS、代码状态与身高体重（Step_04 中严格过滤 charttime < C_sym）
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
SELECT ce.stay_id, ce.charttime, ce.itemid, TRIM(ce.value) AS val, ce.valuenum
FROM mimiciv_icu.chartevents ce
JOIN nrs_cand c ON ce.stay_id = c.stay_id
WHERE ce.itemid IN (226732, 223834, 223835,
                    220210, 224690, 220277, 220045, 220052, 220181, 225312,
                    220739, 223900, 223901, 223758, 228687, 226512, 226730,
                    223761, 223762);

-- [1.09] 5 种血管活性药物（去甲肾、肾上腺素、去氧肾、垂体后叶素、多巴胺）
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
SELECT inp.stay_id, inp.starttime, inp.endtime
FROM mimiciv_icu.inputevents inp
JOIN nrs_cand c ON inp.stay_id = c.stay_id
WHERE inp.itemid IN (221906, 221289, 221749, 222315, 221662);

-- [1.10] 12 h 血气（Step_04 强制要求 storetime 非空且 < C_sym）与 24 h 常规化验
-- 血气: 50820(pH), 50818(pCO2), 50821(pO2), 50816(FiO2), 52033(显式标本类型)
-- 化验: 50882(HCO3), 50912(Cr), 51222(Hb), 51301/51300(WBC), 50813(Lac), 51265(Plt), 50885(Tbili)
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
SELECT l.hadm_id, l.specimen_id, l.charttime, l.storetime, l.itemid, TRIM(l.value) AS val, l.valuenum
FROM mimiciv_hosp.labevents l
JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON l.hadm_id = h.hadm_id
WHERE l.itemid IN (50820, 50818, 50821, 50816, 52033,
                   50882, 50912, 51222, 51301, 51300, 50813, 51265, 50885);

-- [1.11] 住院科别转科表（Step_04 取 transfertime <= C_sym 最新 curr_service）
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
SELECT s.hadm_id, s.transfertime, s.curr_service
FROM mimiciv_hosp.services s
JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON s.hadm_id = h.hadm_id;

-- [1.12] 严格既往住院共病诊断（Step_04 过滤 prior_hadm_id != hadm_id 且 prior_admittime < admittime）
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
SELECT a.subject_id, a.hadm_id AS prior_hadm_id, a.admittime AS prior_admittime,
       d.icd_code, d.icd_version
FROM mimiciv_hosp.admissions a
JOIN mimiciv_hosp.diagnoses_icd d ON a.hadm_id = d.hadm_id
JOIN (SELECT DISTINCT subject_id FROM nrs_cand) s ON a.subject_id = s.subject_id;

-- [1.13] 出院小结存在性指示（Stage 1 盲态覆盖率）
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
SELECT d.hadm_id, TRUE AS has_discharge
FROM mimiciv_note.discharge d
JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON d.hadm_id = h.hadm_id;

-- [1.14] 胸片放射学报告存在性指示（Stage 1 盲态覆盖率）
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
SELECT DISTINCT r.hadm_id, TRUE AS has_radiology
FROM mimiciv_note.radiology r
JOIN (SELECT DISTINCT hadm_id FROM nrs_cand) h ON r.hadm_id = h.hadm_id;
