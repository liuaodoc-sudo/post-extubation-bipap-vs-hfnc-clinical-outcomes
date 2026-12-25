-- ============================================================================
-- sql/00_check_mimic_derived_snapshot.sql
-- 【数据库：mimiciv｜全部语句均为标准可执行 PostgreSQL 只读 SQL，零占位符】
-- 用途：复现前核对 PostgreSQL 版本、mimiciv_derived.ventilation 快照规模、
--       mimiciv_derived.age 与 MIMIC-IV-Note v2.2 表完整性。
-- 论文冻结快照核对值：
--   mimiciv_derived.ventilation -> n_rows = 144,812 | n_stays = 70,802
-- ============================================================================
SET default_transaction_read_only = on;
SHOW default_transaction_read_only;

SELECT version();

SELECT COUNT(*) AS n_rows,
       COUNT(DISTINCT stay_id) AS n_stays,
       MIN(starttime)::text AS min_st,
       MAX(endtime)::text AS max_en
FROM mimiciv_derived.ventilation;

SELECT ventilation_status,
       COUNT(*) AS n_rows,
       COUNT(DISTINCT stay_id) AS n_stays
FROM mimiciv_derived.ventilation
GROUP BY ventilation_status
ORDER BY n_rows DESC;

SELECT COUNT(*) AS n_hadm, MIN(age) AS min_age, MAX(age) AS max_age
FROM mimiciv_derived.age;

SELECT COUNT(*) AS n_discharge_notes FROM mimiciv_note.discharge;
SELECT COUNT(*) AS n_radiology_notes FROM mimiciv_note.radiology;
