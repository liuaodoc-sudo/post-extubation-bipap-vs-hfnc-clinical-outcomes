# Delayed BiPAP and High-Flow Nasal Cannula After Extubation in Adults With Respiratory Abnormalities: A Multi-Database Retrospective Cohort Study

**Analysis & Reproducibility Code Repository**  
For a beginner-friendly Chinese step-by-step guide, see [`00_START_HERE_零基础复现全部图表指南.md`](00_START_HERE_零基础复现全部图表指南.md).

---

## Overview

This repository contains the complete, de-identified R and SQL pipeline reproducing all main figures (**Figures 1–3**), main tables (**Tables 1–3**), supplementary figures (**Additional File 1, Figures S1–S2**), supplementary tables (**Additional File 1, Tables S1–S8**), and post-hoc verification audits reported in the manuscript.

- **Primary database:** MIMIC-IV v3.1 linked to MIMIC-IV-Note v2.2 (Beth Israel Deaconess Medical Center, Boston, MA; 2008–2022)
- **External contextual databases:** eICU-CRD v2.0 (26 hospitals; 2014–2015) and SICdb v1.0.8 (Salzburg Intensive Care Database; 1-minute physiological waveforms & ABG benchmarks)
- **Software:** R 4.5.1+ with read-only PostgreSQL access (`SHOW transaction_read_only = on`)

> **Data Governance & Privacy Notice:** In compliance with PhysioNet Data Use Agreements (DUAs), this repository contains **no patient-level data, no database credentials, no clinical free text, no linkage keys, and no raw physician adjudication forms**. All `.Renviron`, `outputs/`, and `inputs_adjudication/*.csv` files are excluded via `.gitignore`.

---

## Derived Ventilation Table Snapshot Note

Cohort screening and airway-definition audits in MIMIC-IV v3.1 used a locally materialized `mimiciv_derived.ventilation` table with the following snapshot fingerprint (verified automatically by `Step_00_check_env_and_db.R` and `sql/00_check_mimic_snapshot.sql`):

- **Table:** `mimiciv_derived.ventilation`
- **Row count:** `144,812` rows across `70,802` ICU stays

Because the original `mimic-code` SQL commit hash used to build this derived table was not separately archived, exact end-to-end reconstruction from a different `mimic-code` build cannot be guaranteed.

---

## Quick Start

1. **Install prerequisites:** R 4.5.1+ and credentialed local PostgreSQL instances of MIMIC-IV v3.1 (+ MIMIC-IV-Note v2.2), eICU-CRD v2.0, and SICdb v1.0.8.
2. **Configure credentials:** Copy `.Renviron.example` to `.Renviron` and enter your local PostgreSQL connection settings (never commit `.Renviron`).
3. **Run pipeline:**
   - **Windows interactive menu:** Double-click `RUN_MENU.bat` (select `0` to install packages & verify read-only DB connections, then `A` to run all steps).
   - **Command line (Windows / macOS / Linux):** Run scripts sequentially from repository root via `Rscript --vanilla steps/<script>.R`.

---

## Complete Script-to-Manuscript Mapping

| Step | Script Path | Command | Required Local Restricted Inputs | Key Outputs & Manuscript Targets |
| :--- | :--- | :--- | :--- | :--- |
| **00** | `steps/Step_00_check_env_and_db.R` | `Rscript --vanilla steps/Step_00_check_env_and_db.R` | Local read-only PostgreSQL (`.Renviron`) | Verifies R packages, read-only connections, and `mimiciv_derived.ventilation` snapshot (`144,812` rows / `70,802` stays) |
| **01** | `steps/Step_01_eicu_sicdb_stage1.R` | `Rscript --vanilla steps/Step_01_eicu_sicdb_stage1.R` | eICU-CRD v2.0 & SICdb v1.0.8 DBs | `outputs/analysis_v2.0/data/eicu_sicdb_stage1_v2.rds` (eICU `n=441`, SICdb `n=401`, waveform `n=389`; Table S8 base) |
| **02** | `steps/Step_02_eicu_stage2_outcomes.R` | `Rscript --vanilla steps/Step_02_eicu_stage2_outcomes.R` | Step 01 output + eICU-CRD DB | `outputs/analysis_v2.0/data/eicu_stage2_v2.rds` (Table S8 base) |
| **03** | `steps/Step_03_mimic_stage1_table1.R` | `Rscript --vanilla steps/Step_03_mimic_stage1_table1.R` | MIMIC-IV v3.1 DB (`lib/00_common_v26.R`) | `mimic_stage1_v26.rds`, `mimic_table1_bipap_primary_v26.csv`, `mimic_waterfall_v26.csv`, `mimic_ps_balance_diagnostics_v26.json` (**Main Table 1**, **Fig. 1**, **Fig. S1**, **Tables S1–S2**; implements `build_mimic_X_v26`, `fit_ridge_logit_v2`, `CONT_23`, and cue/confirmation rules) |
| **04** | `steps/Step_04_mimic_note_cxr.R` | `Rscript --vanilla steps/Step_04_mimic_note_cxr.R` | Step 03 output + MIMIC-IV-Note v2.2 DB | `mimic_note_text_coverage_v26.csv`, `mimic_preC_cxr_balance_v26.csv` (**Tables S2, S6, S7**, **Figs. S1–S2**) |
| **05** | `steps/Step_05_eicu_ps_sicdb_abg.R` | `Rscript --vanilla steps/Step_05_eicu_ps_sicdb_abg.R` | Steps 01–02 outputs + eICU/SICdb DBs | `eicu_table1_v26.csv`, `sicdb_abg_physiology_v26.csv` (**Table S8**) |
| **06** | `steps/Step_06_mimic_stage2_outcomes.R` | `Rscript --vanilla steps/Step_06_mimic_stage2_outcomes.R` | Steps 03–04 outputs + MIMIC-IV DB | `mimic_stage2_v26.rds`, `mimic_primary_bipap_outcomes_v26.csv`, `mimic_bipap_ow_168h_simband_v26.csv`, `mimic_paired_coding_diff_v26.csv`, `mimic_sensitivity_matrix_v26.csv`, `mimic_subgroups_v26.csv`, `mimic_qba_unmeasured_confounding_v26.csv` (**Main Tables 2–3a**, **Figs. 2–3**, **Fig. S2**, **Tables S3–S6**) |
| **07** | `steps/Step_07_eicu_boot_loho.R` | `Rscript --vanilla steps/Step_07_eicu_boot_loho.R` | Steps 01–02, 05 outputs | `eicu_stage2_outcomes_v26.csv` (26-hospital clustered bootstrap & 9 dual-arm LOHO; **Fig. 3**, **Table S8**) |
| **08** | `steps/Step_08_physician_adjudication.R` | `Rscript --vanilla steps/Step_08_physician_adjudication.R` | Step 06 output (`inputs_adjudication/*.csv` if real forms exist locally; otherwise runs synthetic validation) | `C1_adjudication_*_v26.csv`, `C2_adjudication_*_v26.csv` (**Main Table 3b–3d**, **Table S7**) |
| **09** | `steps/Step_09_extract_ci_subtypes.R` | `Rscript --vanilla steps/Step_09_extract_ci_subtypes.R` | Step 06 output | `review_addenda_v26.json` (arm-specific 95% CIs, 204 airway subtypes, CO2 1-df test; **Table 2**, **Tables S3–S5**) |
| **10** | `steps/Step_10_extract_trach_t0.R` | `Rscript --vanilla steps/Step_10_extract_trach_t0.R` | Step 06 output + MIMIC-IV DB | `deep_pg_addenda_v26.json` (9 tracheostomy chronology, 2-stay recoding `+1.16 pp`, T=0 tiers; **Tables S2, S3, S6**) |
| **11** | `steps/Step_11_render_supp_figures_S1_and_S2.R` | `Rscript --vanilla steps/Step_11_render_supp_figures_S1_and_S2.R` | Steps 03, 04, 06 outputs | `outputs/figures/Figure_S1_Propensity_Overlap_and_Balance.png`, `Figure_S2_Interval_Airway_and_QBA.png` (300 DPI) |
| **12** | `steps/Step_12_render_main_figures_1_2_3.R` | `Rscript --vanilla steps/Step_12_render_main_figures_1_2_3.R` | Steps 06, 07 outputs | `outputs/figures/Figure_1*`, `Figure_2*`, `Figure_3*` (300-DPI PNG, SVG, PDF; 600-DPI TIFF for Figs. 1–2) |
| **14** | `steps/Step_14_posthoc_timing_and_sensitivity_audits.R` | `Rscript --vanilla steps/Step_14_posthoc_timing_and_sensitivity_audits.R` | Steps 03 & 06 outputs + MIMIC-IV DB (optional local C1 forms & sealed key) | Reproduces all post-hoc & preflight audits: `n=451` same-second confirmation restriction (`32.4% vs 35.1%`, 72-h RD `-2.71 pp`, 6-h RD `+2.36 pp`), `n=588` earlier cohort (`-0.40 pp`, paired `+7.35 pp`), `n=669` excluding 2 `dischtime < T` decedents, `224385/225792/ETT` breakdown (`177 = 150 + 2 + 25`; `77/77` 6-h ETT), `+>=2 criteria` OW sensitivity (`+2.88 pp`), 10,000-bootstrap descriptive CIs (`82/671`: `9.8%–14.7%`; `82/226`: `30.1%–42.5%`), and (when local C1 forms exist) 6-h adjudication timing audit (`+7.08 pp`), pre-arbitration 3-category `Y/N/U` kappa tables, and S7B/Table 3 denominator reconciliation (**Tables S2, S3, S4, S6, S7**) |
| **13** | `steps/Step_13_organize_paper_tables.R` | `Rscript --vanilla steps/Step_13_organize_paper_tables.R` | Steps 03–12 & 14 outputs | Organizes UTF-8-BOM CSVs under `outputs/paper_tables/` (`01_Main_Tables/`, `02_Supp_Tables_S1_to_S8/`) and writes `00_ALL_TABLES_AND_FIGURES_INDEX.csv` |

### Reference SQL & Libraries

- `sql/00_check_mimic_snapshot.sql` through `sql/06_sicdb_waveform_abg.sql`: standalone, placeholder-free PostgreSQL queries mirroring the read-only extractions run by the R scripts.
- `lib/00_common_v26.R`: propensity design-matrix builder (`build_mimic_X_v26`), standardized ridge logistic estimator (`fit_ridge_logit_v2`), overlap-weighting helpers, and read-only PostgreSQL connectors.
- `lib/04_adjudication_engine_v26.R`: blinded packet generation, three-physician arbitration, kappa, weighted diagnostic accuracy, hypergeometric one-sided 5% rejection thresholds, and fixed-cohort risk-difference correction.
