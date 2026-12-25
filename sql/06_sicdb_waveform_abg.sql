-- ============================================================================
-- sql/06_sicdb_elig_waveform_and_abg.sql
-- 【数据库：sicdb｜对应 R 脚本：Step_01（1 分钟波形降采样 n=389）& Step_06（血气基准 n=401）】
-- 说明：全部 3 条 SQL 均为 100% 标准可执行只读 PostgreSQL SQL（无占位符）。
-- ============================================================================
SET default_transaction_read_only = on;

-- [6.01] 成人首次 ETT >= 12 h 且拔管后存活 > 2 h 基础人群（预期 n = 2,054）
WITH ett_seq AS MATERIALIZED (
  SELECT "CaseID" AS caseid, "Offset" AS ett_start, "OffsetEnd" AS ett_end,
         ROW_NUMBER() OVER (PARTITION BY "CaseID" ORDER BY "Offset" ASC) AS rn,
         LEAD("Offset") OVER (PARTITION BY "CaseID" ORDER BY "Offset" ASC) AS next_ett_start
  FROM public.data_range WHERE "DataID" = 720
),
trach AS MATERIALIZED (
  SELECT "CaseID" AS caseid, MIN("Offset") AS first_trach
  FROM public.data_range WHERE "DataID" = 3041 GROUP BY "CaseID"
),
elig AS MATERIALIZED (
  SELECT e.caseid, e.ett_end,
         LEAST(e.ett_end + 72 * 3600, c."TimeOfStay",
               COALESCE(e.next_ett_start, e.ett_end + 72 * 3600),
               COALESCE(t.first_trach, e.ett_end + 72 * 3600),
               COALESCE(c."OffsetOfDeath", e.ett_end + 72 * 3600)) AS elig_horizon_sec
  FROM ett_seq e JOIN public.cases c ON e.caseid = c."CaseID"
  LEFT JOIN trach t ON e.caseid = t.caseid
  WHERE e.rn = 1 AND c."AgeOnAdmission" >= 18 AND (e.ett_end - e.ett_start) >= 12 * 3600
    AND (c."TimeOfStay" - e.ett_end) > 2 * 3600
    AND (c."OffsetOfDeath" IS NULL OR c."OffsetOfDeath" > e.ett_end + 2 * 3600)
    AND (t.first_trach IS NULL OR t.first_trach > e.ett_end + 2 * 3600)
    AND (e.next_ett_start IS NULL OR e.next_ett_start > e.ett_end + 2 * 3600)
)
SELECT * FROM elig ORDER BY caseid;

-- [6.02] 每小时 482 字节 IEEE-754 float32 二进制波形（710=SpO2, 719/2274=RR, 2278/2284/3040=NIV, 3142/3143=HFNC, 3123=RASS）
WITH ett_seq AS MATERIALIZED (
  SELECT "CaseID" AS caseid, "Offset" AS ett_start, "OffsetEnd" AS ett_end,
         ROW_NUMBER() OVER (PARTITION BY "CaseID" ORDER BY "Offset" ASC) AS rn,
         LEAD("Offset") OVER (PARTITION BY "CaseID" ORDER BY "Offset" ASC) AS next_ett_start
  FROM public.data_range WHERE "DataID" = 720
),
trach AS MATERIALIZED (
  SELECT "CaseID" AS caseid, MIN("Offset") AS first_trach
  FROM public.data_range WHERE "DataID" = 3041 GROUP BY "CaseID"
),
elig AS MATERIALIZED (
  SELECT e.caseid, e.ett_end,
         LEAST(e.ett_end + 72 * 3600, c."TimeOfStay",
               COALESCE(e.next_ett_start, e.ett_end + 72 * 3600),
               COALESCE(t.first_trach, e.ett_end + 72 * 3600),
               COALESCE(c."OffsetOfDeath", e.ett_end + 72 * 3600)) AS elig_horizon_sec
  FROM ett_seq e JOIN public.cases c ON e.caseid = c."CaseID"
  LEFT JOIN trach t ON e.caseid = t.caseid
  WHERE e.rn = 1 AND c."AgeOnAdmission" >= 18 AND (e.ett_end - e.ett_start) >= 12 * 3600
    AND (c."TimeOfStay" - e.ett_end) > 2 * 3600
    AND (c."OffsetOfDeath" IS NULL OR c."OffsetOfDeath" > e.ett_end + 2 * 3600)
    AND (t.first_trach IS NULL OR t.first_trach > e.ett_end + 2 * 3600)
    AND (e.next_ett_start IS NULL OR e.next_ett_start > e.ett_end + 2 * 3600)
)
SELECT f."CaseID" AS caseid, f."DataID" AS dataid, f."Offset" AS hr_off, f."Val" AS val,
       CASE WHEN LENGTH(f.rawdata) = 482 THEN f.rawdata ELSE NULL END AS raw_hex
FROM elig w
JOIN public.data_float_h f
  ON f."CaseID" = w.caseid
 AND f."Offset" >= (w.ett_end / 3600) * 3600
 AND f."Offset" <= w.elig_horizon_sec
WHERE f."DataID" IN (710, 719, 2274, 2280, 2278, 2284, 3040, 2283, 3140, 3141, 3142, 3143, 3144, 3123)
ORDER BY f."CaseID", f."DataID", f."Offset";

-- [6.03] 拔管后动脉血气检验（LaboratoryID 688, 663, 687, 665, 666, 697, 698, 456）
WITH ett_seq AS MATERIALIZED (
  SELECT "CaseID" AS caseid, "Offset" AS ett_start, "OffsetEnd" AS ett_end,
         ROW_NUMBER() OVER (PARTITION BY "CaseID" ORDER BY "Offset" ASC) AS rn,
         LEAD("Offset") OVER (PARTITION BY "CaseID" ORDER BY "Offset" ASC) AS next_ett_start
  FROM public.data_range WHERE "DataID" = 720
),
trach AS MATERIALIZED (
  SELECT "CaseID" AS caseid, MIN("Offset") AS first_trach
  FROM public.data_range WHERE "DataID" = 3041 GROUP BY "CaseID"
),
elig AS MATERIALIZED (
  SELECT e.caseid, e.ett_end,
         LEAST(e.ett_end + 72 * 3600, c."TimeOfStay",
               COALESCE(e.next_ett_start, e.ett_end + 72 * 3600),
               COALESCE(t.first_trach, e.ett_end + 72 * 3600),
               COALESCE(c."OffsetOfDeath", e.ett_end + 72 * 3600)) AS elig_horizon_sec
  FROM ett_seq e JOIN public.cases c ON e.caseid = c."CaseID"
  LEFT JOIN trach t ON e.caseid = t.caseid
  WHERE e.rn = 1 AND c."AgeOnAdmission" >= 18 AND (e.ett_end - e.ett_start) >= 12 * 3600
    AND (c."TimeOfStay" - e.ett_end) > 2 * 3600
    AND (c."OffsetOfDeath" IS NULL OR c."OffsetOfDeath" > e.ett_end + 2 * 3600)
    AND (t.first_trach IS NULL OR t.first_trach > e.ett_end + 2 * 3600)
    AND (e.next_ett_start IS NULL OR e.next_ett_start > e.ett_end + 2 * 3600)
)
SELECT l."CaseID" AS caseid, l."LaboratoryID" AS labid, l."Offset" AS lab_off, l."LaboratoryValue" AS val
FROM elig w
JOIN public.laboratory l
  ON l."CaseID" = w.caseid
 AND l."Offset" >= w.ett_end - 24 * 3600
 AND l."Offset" <= w.elig_horizon_sec
WHERE l."LaboratoryID" IN (688, 663, 687, 665, 666, 697, 698, 456)
ORDER BY l."CaseID", l."Offset";
