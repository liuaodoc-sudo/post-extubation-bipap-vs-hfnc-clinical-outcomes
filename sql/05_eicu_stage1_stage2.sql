-- ============================================================================
-- sql/05_eicu_stage1_and_stage2.sql
-- 【数据库：eicu｜对应 R 脚本：Step_01_eicu_sicdb_stage1.R & Step_02_eicu_stage2_outcomes.R】
-- 说明：全部 21 条查询均为 100% 合法、可直接选中单条在 pgAdmin / DBeaver / psql
--       中执行的只读 PostgreSQL SQL（覆盖 eICU-CRD v2.0 全部 14 张表，零占位符）。
-- ============================================================================
SET default_transaction_read_only = on;

-- [5.01] 成人有创机械通气 >= 12 h (720 min) 住院初筛
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
)
SELECT p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid,
       p.unittype, p.gender, p.apacheadmissiondx, p.unitadmittime24,
       p.hospitaladmitoffset, p.unitdischargeoffset,
       CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END AS age,
       CASE WHEN p.admissionweight > 25 AND p.admissionweight < 300 THEN p.admissionweight END AS wt,
       CASE WHEN p.admissionheight > 120 AND p.admissionheight < 230 THEN p.admissionheight END AS ht
FROM span12 s
JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
  AND p.unitdischargeoffset > s.min_off + 14 * 60;

-- [5.02] 曾有 NIV 或 HFNC 记录的候选 ICU stay
SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
   OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
       AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
UNION
SELECT DISTINCT patientunitstayid FROM public.nursecharting
WHERE nursingchartcelltypevalname = 'O2 Admin Device'
  AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
  AND nursingchartvalue !~* 'mask';

-- [5.03] 候选队列 careplangeneral（Airway 与 Care Limitation）
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT g.patientunitstayid, g.cplitemoffset AS off_min, g.cplgroup, TRIM(g.cplitemvalue) AS val
FROM public.careplangeneral g
JOIN cand_eicu c ON g.patientunitstayid = c.patientunitstayid
WHERE g.cplgroup IN ('Airway', 'Care Limitation');

-- [5.04] 候选队列 respiratorycharting（呼吸机、氧疗设备与 BiPAP/CPAP/HFNC 参数）
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT r.patientunitstayid, r.respchartoffset AS off_min, r.respchartvaluelabel AS lbl, TRIM(r.respchartvalue) AS val
FROM public.respiratorycharting r
JOIN cand_eicu c ON r.patientunitstayid = c.patientunitstayid
WHERE r.respchartoffset >= -1440
  AND (r.respchartvaluelabel IN ('Vent Rate', 'Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)',
                                 'Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked',
                                 'Mechanical Ventilator Mode', 'O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device',
                                 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode', 'Bipap Delivery Mode',
                                 'IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'EPAP', 'B2: EPAP', 'NIV Setting EPAP',
                                 'PS above PEEP', 'Pressure Support', 'PEEP', 'PEEP/CPAP', 'FiO2', 'FIO2 (%)', 'Set Fraction of Inspired Oxygen (FIO2)')
       OR r.respchartvalue ~* 'trach|bi-?pap|^cpap$|hfnc|high flow|optiflow|vapotherm|nppv|ventilator|endotrach|ett|nasal can|room air|mask|non-rebreather');

-- [5.05] 候选队列 nursecharting O2 Admin Device
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT n.patientunitstayid, n.nursingchartoffset AS off_min, 'NC_O2_Device' AS lbl, TRIM(n.nursingchartvalue) AS val
FROM public.nursecharting n
JOIN cand_eicu c ON n.patientunitstayid = c.patientunitstayid
WHERE n.nursingchartcelltypevalname = 'O2 Admin Device'
  AND n.nursingchartoffset >= -1440;

-- [5.06] 候选队列 nursecharting 生命体征、氧疗与 GCS
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT n.patientunitstayid, n.nursingchartoffset AS off_min,
       n.nursingchartcelltypevallabel AS vlabel, n.nursingchartcelltypevalname AS lbl, TRIM(n.nursingchartvalue) AS val
FROM public.nursecharting n
JOIN cand_eicu c ON n.patientunitstayid = c.patientunitstayid
WHERE (n.nursingchartcelltypevalname IN ('Respiratory Rate', 'O2 Saturation', 'O2 L/%',
                                         'Heart Rate', 'Non-Invasive BP Mean', 'Invasive BP Mean',
                                         'Temperature (C)', 'Temperature (F)', 'GCS Total')
       OR n.nursingchartcelltypevallabel IN ('Glasgow coma score', 'Score (Glasgow Coma Scale)'));

-- [5.07] 候选队列 physicalexam GCS 回退
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT pe.patientunitstayid, pe.physicalexamoffset AS off_min, pe.physicalexampath AS path, TRIM(pe.physicalexamvalue) AS val
FROM public.physicalexam pe
JOIN cand_eicu c ON pe.patientunitstayid = c.patientunitstayid
WHERE pe.physicalexampath ~* 'Neurologic/GCS';

-- [5.08] 候选队列 diagnosis
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT d.patientunitstayid, d.diagnosisoffset AS off_min, d.diagnosisstring, d.icd9code
FROM public.diagnosis d
JOIN cand_eicu c ON d.patientunitstayid = c.patientunitstayid;

-- [5.09] 候选队列 vitalperiodic
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT v.patientunitstayid, v.observationoffset AS off_min, v.respiration AS rr, v.sao2 AS spo2,
       v.heartrate AS hr, v.systemicmean AS ibp_map, v.temperature AS temp_c
FROM public.vitalperiodic v
JOIN cand_eicu c ON v.patientunitstayid = c.patientunitstayid;

-- [5.10] 候选队列 vitalaperiodic（无创平均动脉压）
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT v.patientunitstayid, v.observationoffset AS off_min, v.noninvasivemean AS nibp_map
FROM public.vitalaperiodic v
JOIN cand_eicu c ON v.patientunitstayid = c.patientunitstayid
WHERE v.noninvasivemean IS NOT NULL;

-- [5.11] 候选队列 infusiondrug 血管活性药物
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT d.patientunitstayid, d.infusionoffset AS off_min, d.drugname
FROM public.infusiondrug d
JOIN cand_eicu c ON d.patientunitstayid = c.patientunitstayid
WHERE d.drugname ~* 'norepinephrine|levophed|epinephrine|vasopressin|phenylephrine|neosynephrine|dopamine'
  AND (d.drugrate ~ '^[0-9]+(\.[0-9]+)?$' AND d.drugrate::numeric > 0);

-- [5.12] 候选队列 treatment（CPR 与颌面/上气道手术排除）
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT t.patientunitstayid, t.treatmentoffset AS off_min, t.treatmentstring
FROM public.treatment t
JOIN cand_eicu c ON t.patientunitstayid = c.patientunitstayid
WHERE t.treatmentstring ~* 'cardiopulmonary resuscitation|CPR|esophag|gastrect|laryngect|pharyng|craniotom|transsphenoid';

-- [5.13] 候选队列 apachepredvar 择期手术标志
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT a.patientunitstayid, a.electivesurgery
FROM public.apachepredvar a
JOIN cand_eicu c ON a.patientunitstayid = c.patientunitstayid;

-- [5.14] 候选队列 pasthistory 既往共病
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT p.patientunitstayid, p.pasthistoryoffset AS off_min, p.pasthistorypath
FROM public.pasthistory p
JOIN cand_eicu c ON p.patientunitstayid = c.patientunitstayid;

-- [5.15] 候选队列 admissiondx 入院诊断路径
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT a.patientunitstayid, a.admitdxenteredoffset AS off_min, a.admitdxpath
FROM public.admissiondx a
JOIN cand_eicu c ON a.patientunitstayid = c.patientunitstayid;

-- [5.16] 候选队列 lab 12 h 血气与 24 h 化验
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT l.patientunitstayid, l.labresultoffset AS off_min, l.labresultrevisedoffset AS rev_off_min, l.labname, l.labresult AS val
FROM public.lab l
JOIN cand_eicu c ON l.patientunitstayid = c.patientunitstayid
WHERE l.labresult IS NOT NULL
  AND l.labname IN ('pH', 'paCO2', 'paO2', 'FiO2', 'HCO3', 'bicarbonate', 'Total CO2',
                    'creatinine', 'Hgb', 'WBC x 1000', 'lactate', 'platelets x 1000', 'total bilirubin');

-- [5.17] Stage 2 结局：本次住院全部 ICU stay 与院内/ICU 死亡偏移（Step_02）
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
)
SELECT p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid,
       p.hospitaladmitoffset, p.unitdischargeoffset, TRIM(p.unitdischargestatus) AS unitdischargestatus,
       p.hospitaldischargeoffset, TRIM(p.hospitaldischargestatus) AS hospitaldischargestatus
FROM public.patient p
JOIN (SELECT DISTINCT patienthealthsystemstayid FROM cand_eicu) h
  ON p.patienthealthsystemstayid = h.patienthealthsystemstayid;

-- [5.18] Stage 2 结局：全住院 careplangeneral Airway
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
),
cand_hosp_units AS MATERIALIZED (
  SELECT DISTINCT p.patientunitstayid, p.patienthealthsystemstayid
  FROM public.patient p
  JOIN (SELECT DISTINCT patienthealthsystemstayid FROM cand_eicu) h
    ON p.patienthealthsystemstayid = h.patienthealthsystemstayid
)
SELECT g.patientunitstayid, g.cplitemoffset AS off_min, 'CPL_Airway' AS lbl, TRIM(g.cplitemvalue) AS val
FROM public.careplangeneral g
JOIN cand_hosp_units u ON g.patientunitstayid = u.patientunitstayid
WHERE g.cplgroup = 'Airway';

-- [5.19] Stage 2 结局：全住院 respiratorycharting
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
),
cand_hosp_units AS MATERIALIZED (
  SELECT DISTINCT p.patientunitstayid, p.patienthealthsystemstayid
  FROM public.patient p
  JOIN (SELECT DISTINCT patienthealthsystemstayid FROM cand_eicu) h
    ON p.patienthealthsystemstayid = h.patienthealthsystemstayid
)
SELECT r.patientunitstayid, r.respchartoffset AS off_min, r.respchartvaluelabel AS lbl, TRIM(r.respchartvalue) AS val
FROM public.respiratorycharting r
JOIN cand_hosp_units u ON r.patientunitstayid = u.patientunitstayid
WHERE (r.respchartvaluelabel IN ('Vent Rate', 'Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)',
                                 'Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked',
                                 'Mechanical Ventilator Mode', 'O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device',
                                 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode', 'Bipap Delivery Mode',
                                 'IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'EPAP', 'B2: EPAP', 'NIV Setting EPAP',
                                 'PS above PEEP', 'Pressure Support', 'PEEP', 'PEEP/CPAP')
       OR r.respchartvalue ~* 'trach|bi-?pap|^cpap$|hfnc|high flow|optiflow|vapotherm|nppv|ventilator|endotrach|ett');

-- [5.20] Stage 2 结局：全住院 nursecharting O2 Admin Device
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
),
cand_hosp_units AS MATERIALIZED (
  SELECT DISTINCT p.patientunitstayid, p.patienthealthsystemstayid
  FROM public.patient p
  JOIN (SELECT DISTINCT patienthealthsystemstayid FROM cand_eicu) h
    ON p.patienthealthsystemstayid = h.patienthealthsystemstayid
)
SELECT n.patientunitstayid, n.nursingchartoffset AS off_min, 'NC_O2_Device' AS lbl, TRIM(n.nursingchartvalue) AS val
FROM public.nursecharting n
JOIN cand_hosp_units u ON n.patientunitstayid = u.patientunitstayid
WHERE n.nursingchartcelltypevalname = 'O2 Admin Device';

-- [5.21] Stage 2 结局：全住院 treatment 插管/气切/机械通气记录
WITH inv_cpl AS MATERIALIZED (
  SELECT patientunitstayid, cplitemoffset AS off_min
  FROM public.careplangeneral
  WHERE cplgroup = 'Airway' AND cplitemvalue ~* '^Intubated/(oral|nasal) ETT'
),
inv_rc AS MATERIALIZED (
  SELECT patientunitstayid, respchartoffset AS off_min
  FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('Endotracheal Tube Placement', 'Endotracheal Position at Lip', 'Endotracheal Tube Placement Checked')
     OR (respchartvaluelabel IN ('Tidal Volume (set)', 'Adult Con Setting Set Vt', 'Set Vt (Servo,LTV)')
         AND respchartvalue ~ '^[0-9]+(\.[0-9]+)?$' AND respchartvalue::numeric BETWEEN 150 AND 1500)
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device')
         AND respchartvalue ~* '^(ventilator|mechanical ventilator|ett|endotrach|et tube)$')
),
inv_nc AS MATERIALIZED (
  SELECT patientunitstayid, nursingchartoffset AS off_min
  FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* '^(ventilator|vent|vented|ett|endotrach)$'
),
inv_u AS MATERIALIZED (
  SELECT patientunitstayid, off_min FROM inv_cpl
  UNION ALL SELECT patientunitstayid, off_min FROM inv_rc
  UNION ALL SELECT patientunitstayid, off_min FROM inv_nc
),
span12 AS MATERIALIZED (
  SELECT patientunitstayid, MIN(off_min) AS min_off, MAX(off_min) AS max_off, COUNT(*) AS n_pts
  FROM inv_u WHERE off_min >= -1440
  GROUP BY patientunitstayid
  HAVING (MAX(off_min) - MIN(off_min)) >= 720 AND COUNT(*) >= 2
),
imv_uniq_hosp AS MATERIALIZED (
  SELECT DISTINCT ON (p.patienthealthsystemstayid)
         p.patientunitstayid, p.patienthealthsystemstayid, p.uniquepid, p.hospitalid
  FROM span12 s
  JOIN public.patient p ON s.patientunitstayid = p.patientunitstayid
  WHERE (CASE WHEN p.age = '> 89' THEN 90.0 WHEN p.age ~ '^[0-9]+$' THEN p.age::numeric END) >= 18
    AND p.unitdischargeoffset > s.min_off + 14 * 60
  ORDER BY p.patienthealthsystemstayid, p.hospitaladmitoffset DESC, p.patientunitstayid ASC
),
ni_ids AS MATERIALIZED (
  SELECT DISTINCT patientunitstayid FROM public.respiratorycharting
  WHERE respchartvaluelabel IN ('IPAP', 'B1: IPAP', 'NIV Setting IPAP', 'Bipap Delivery Mode')
     OR (respchartvaluelabel IN ('O2 Device', 'Oxygen Delivery Method', 'RETIRED O2 Device', 'Adult Con O2 Delivery Device', 'Non-invasive Ventilation Mode')
         AND respchartvalue ~* 'bi-?pap|^cpap$|hfnc|high flow nasal|heated high flow|optiflow|vapotherm|airvo|^s/t$|nppv|non-?invasive')
  UNION
  SELECT DISTINCT patientunitstayid FROM public.nursecharting
  WHERE nursingchartcelltypevalname = 'O2 Admin Device'
    AND nursingchartvalue ~* 'bi-?pap|^cpap$|hfnc|hhfnc|^niv$|high flow|hiflow|hi flow|hi-flow|^nch|^nchh'
    AND nursingchartvalue !~* 'mask'
),
cand_eicu AS MATERIALIZED (
  SELECT u.patientunitstayid, u.patienthealthsystemstayid, u.uniquepid, u.hospitalid
  FROM imv_uniq_hosp u
  JOIN ni_ids n ON u.patientunitstayid = n.patientunitstayid
),
cand_hosp_units AS MATERIALIZED (
  SELECT DISTINCT p.patientunitstayid, p.patienthealthsystemstayid
  FROM public.patient p
  JOIN (SELECT DISTINCT patienthealthsystemstayid FROM cand_eicu) h
    ON p.patienthealthsystemstayid = h.patienthealthsystemstayid
)
SELECT t.patientunitstayid, t.treatmentoffset AS off_min, TRIM(t.treatmentstring) AS val
FROM public.treatment t
JOIN cand_hosp_units u ON t.patientunitstayid = u.patientunitstayid
WHERE t.treatmentstring ~* 'endotracheal|intubation|reintubation|tracheostom|tracheotom|mechanical ventilation';
