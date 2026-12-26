# 从 0 开始复现本论文全部图表：零基础保姆级操作指南（投稿终稿版 v3.0）

> **写给完全不懂 R 语言、也完全不懂 SQL 的读者（临床医生 / 审稿人 / 合作研究者）：**  
> 本代码包**严格对应投稿终稿的全部 5 张图（正文 3 张主图 + 补充材料 2 张附图）与全部表格（正文 Table 1–3 + Additional File 1 Table S1–S8，含全部事后敏感性与时间窗审计）**。您无需学会编程，按本指南操作即可在本地数据库上完整重现论文里的每一张图和每一张表。英文仓库总览与脚本映射请参见 [`README.md`](README.md)。

---

## 先看全景：本代码包复现哪些图表？

| 论文位置 | 复现范围 | 完成后在哪里打开 |
|---|---|---|
| **正文主图（3 张）** | `Figure 1`（队列筛选流程图与时间轴）、`Figure 2`（0–168 h 累积风险、15 时点同时置信带与 ICU 在室状态条）、`Figure 3`（22 行临床敏感性、气道编码对比、探索性亚组与 eICU 森林图） | `outputs/figures/`（含 300-DPI PNG、SVG、PDF；Fig 1 & 2 另含 600-DPI TIFF） |
| **补充材料图（2 张）** | `Figure S1`（倾向评分重叠 + Love 平衡图 + wKS）、`Figure S2`（分段气道事件风险差 + QBA 偏倚曲面，HFD +1.1 d） | `outputs/figures/`（300-DPI PNG） |
| **正文主表（3 张）** | `Table 1`（基线特征与重叠加权平衡）、`Table 2`（主次临床结局，含 72 h 互斥死亡拆解）、`Table 3`（气道编码配对敏感性与双医师盲态复核汇总） | `outputs/paper_tables/01_Main_Tables/`（Excel 直接双击打开） |
| **Additional File 1 附表（8 组）** | `Table S1`（筛选与 C–T 延迟）、`Table S2`（拓展基线、缺失、T=0 与 n=669 核查）、`Table S3`（204 例亚型、224385/225792 拆分、9 例气切与 33 例分歧模式）、`Table S4`（168 h 轨迹、ICU 监测与 82 例 6 h 明细）、`Table S5`（模式切换、住院时长与次要总 NIV n=862）、**`Table S6`（核心与事后临床敏感性含 n=451 与探索性亚组）**、**`Table S7`（双医师盲态判读 C1/C2 与早期 588 队列重拟合）**、`Table S8`（外部队列 eICU-CRD & SICdb） | `outputs/paper_tables/02_Supp_Tables_S1_to_S8/` |
| **总验收目录** | 汇总列出全部 5 张图与各分表的生成状态 | `outputs/paper_tables/00_ALL_TABLES_AND_FIGURES_INDEX.csv` |

---

## 本文件夹里每个东西是干什么的？

```text
Post-Extubation BiPAP vs HFNC Clinical Outcomes/
├── README.md                                <-- 英文/国际审稿人仓库总览与脚本映射表
├── 00_START_HERE_零基础复现全部图表指南.md   <-- 您正在看的中文保姆级手册
├── RUN_MENU.bat                             <-- 【核心入口】Windows 双击打开交互式菜单
├── .Renviron.example                        <-- 【第 2 章要改的文件】数据库密码模板
├── 00_config.R                              <-- 总配置文件（一般不用改）
├── .gitignore                               <-- 安全保护（防止密码、受保护数据与原始判读表上传）
├── inputs_adjudication/                     <-- 放真实医师判读 CSV 的目录（公开包默认不含病例表）
├── steps/                                   <-- 15 个按顺序编号的独立 R 脚本（Step_00 到 Step_14）
├── sql/                                     <-- 7 份独立可执行的参考 SQL（零占位符）
├── lib/                                     <-- 3 个内部公共算法工具箱（无需手动点开）
└── outputs/                                 <-- 运行后自动在这里生成全部图片和表格
```

---

## 第 1 章：准备软件与三个 PhysioNet 数据库

1. **R 语言（推荐 R 4.5.1+）**：<https://cran.r-project.org/bin/windows/base/>（`Step_00` 自动安装全部 R 包）。
2. **PostgreSQL（推荐 16 或 17）**：<https://www.enterprisedb.com/downloads/postgres-postgresql-downloads>。
3. **三个 PhysioNet 数据库**（均需按相应数据使用协议申请授权，SICdb 另需贡献者审批）：
   - **MIMIC-IV v3.1 + MIMIC-IV-Note v2.2 + `mimiciv_derived`**（本地派生表 `mimiciv_derived.ventilation` 快照指纹：`144,812` 行、`70,802` 次 ICU 住院；原 `mimic-code` SQL 提交号未单独归档，详见 `README.md`）。
   - **eICU-CRD v2.0**（`eicu_crd` 模式）。
   - **SICdb v1.0.8**（`sicdb` 模式）。

---

## 第 2 章：填好 `.Renviron` 数据库配置

复制 `.Renviron.example` 并重命名为 `.Renviron`，填入本地 PostgreSQL 密码与端口（三库同实例时端口均填 `5432`）。`.gitignore` 已屏蔽 `.Renviron`，绝不上传密码。

---

## 第 3 章：两种零门槛运行方式

- **方式 1（推荐）**：双击 `RUN_MENU.bat` → 先运行 `0` 检查环境 → 再逐个运行 `1–14` 或输入 `A` 一键全跑（全程约 **25–35 分钟**）。
- **方式 2（RStudio / 命令行）**：依次运行 `Rscript --vanilla steps/Step_00_check_env_and_db.R` 至 `Step_14_posthoc_timing_and_sensitivity_audits.R`，最后运行 `Step_13_organize_paper_tables.R` 刷新总索引。

---

## 第 4 章：15 步逐步骤说明与验收标准

| 步骤 | 脚本 | 功能概要 | 对应论文图表 | 预计耗时 | 关键验收指标 |
|---|---|---|---|---|---|
| **0** | `Step_00_check_env_and_db.R` | 自动装包 + 三库只读连通与快照核查 | 环境检查 | 首次 1–3 分，此后 <5 秒 | 10 包全 `[OK]`；只读 `on`；`144,812 行 / 70,802 次` |
| **1** | `Step_01_eicu_sicdb_stage1.R` | 提取 eICU 与 SICdb 延迟队列及 1-min 波形 | `Table S8` 基础数据 | 3–6 分钟 | `eICU n=441 (26 院)`；`SICdb n=401`，波形 `n=389` |
| **2** | `Step_02_eicu_stage2_outcomes.R` | 提取 eICU 临床结局 | `Table S8` 基础数据 | 30–60 秒 | `[成功 Step_02]` |
| **3** | `Step_03_mimic_stage1_table1.R` | **主队列一期**：筛选 `n=671`（665 人），66 列重叠加权 | **`Main Table 1`**、**`Figure 1`**、**`Figure S1`**、`Table S1–S2` | 5–10 分钟 | `n=671`（358 vs 313），总 NIV `n=862`；`ESS=214.8/200.8`；设计列 `max |SMD|=0.0304`（原始 WBC `0.0520`） |
| **4** | `Step_04_mimic_note_cxr.R` | 出院小结覆盖率与支助前胸片（CXR）平衡 | `Figure S1/S2`、`Table S2/S6/S7` | 1–2 分钟 | 可读出院小结 `461/671`；胸片 `482/600` |
| **5** | `Step_05_eicu_ps_sicdb_abg.R` | eICU 平衡与 SICdb 动脉血气高碳酸血症基准 | `Table S8` | 1–2 分钟 | eICU `max |SMD|=0.008`；SICdb 12 h ABG `398/401` |
| **6** | `Step_06_mimic_stage2_outcomes.R` | **主队列二期**：主次结局、168 h 曲线与同时带、核心敏感性、亚组与 QBA | **`Main Table 2–3a`**、**`Figure 2–3`**、**`Figure S2`**、`Table S3–S6` | 5–8 分钟 | 72 h RD **`+2.43 pp` (-5.93 至 +11.13)**；28 天死亡 **`-0.71 pp`**；配对编码偏移 **`+8.32 pp` (P<0.001)** |
| **7** | `Step_07_eicu_boot_loho.R` | eICU 26 家医院整群自助法与留一医院验证 | `Figure 3` 底部、`Table S8` | 1–2 分钟 | 26 院 Level-1 RD `+0.56 pp (-12.84 至 +23.92)` |
| **8** | `Step_08_physician_adjudication.R` | 双盲医师判读评分（DC/XL 独立判读、LX 仲裁；无真实表时自动自检） | `Main Table 3b–3d`、`Table S7` | < 5 秒 | 放齐本地 6 表得 `C1 kappa 0.938/0.922, 校正 RD +2.38 pp` |
| **9** | `Step_09_extract_ci_subtypes.R` | 提取各组 95% CI、204 例气道亚型与 CO2 1-df 交互 | `Table 2` 组内 CI、`Table S3–S5` | 1–2 分钟 | 复算误差 `= 0`；CO2 1-df `-8.79 pp (P=0.457)` |
| **10** | `Step_10_extract_trach_t0.R` | 9 例气切时序、2 例改判敏感性与 `T=0` 同秒分层 | `Table S2–S3, S6` | 1–2 分钟 | 7 例插管在先 / 2 例气切面罩在先；改判 RD `+1.16 pp` |
| **11** | `Step_11_render_supp_figures_S1_and_S2.R` | 绘制 2 张补充图（300-DPI PNG） | **`Figure S1`、`Figure S2`** | 15 秒 | 生成 `Figure_S1` 与 `Figure_S2`（`HFD +1.1 d`） |
| **12** | `Step_12_render_main_figures_1_2_3.R` | 绘制 3 张正文主图（PNG/SVG/PDF/TIFF） | **`Figure 1`、`Figure 2`、`Figure 3`** | 20 秒 | 生成 `Figure_1*`、`Figure_2*`、`Figure_3*`（`-0.7`） |
| **14** | `Step_14_posthoc_timing_and_sensitivity_audits.R` | **终稿事后审计合集**：`n=451` 同秒参数限制、`n=588` 早期队列、`n=669` 排除 2 例、`224385/225792` 拆分、追加多路径指标、10,000 次描述区间及本地 C1 6 h/三分类 kappa/双分母核对 | `Table S2/S3/S4/S6/S7` 事后核查项 | 1–2 分钟 | `n=451` 72 h RD `-2.71 pp` (`32.4% vs 35.1%`)、6 h `+2.36 pp`；`n=588` `-0.40 pp`；`82/671` `9.8%–14.7%`、`82/226` `30.1%–42.5%` |
| **13** | `Step_13_organize_paper_tables.R` | 按终稿编号整理全部表格并刷新总索引表 | 全部图表总验收清单 | < 5 秒 | 生成 `outputs/paper_tables/00_ALL_TABLES_AND_FIGURES_INDEX.csv` |

---

## 第 5 章：常见问题 FAQ

1. **`Step_08` / `Step_14` 提示未检测到真实医师判读表**：依 PhysioNet DUA，公开仓库不包含任何受试者 ID 或原始判读表，属完全正常现象；`Step_14` 其余 6 项不依赖医师表的事后审计仍会自动完整执行。
2. **只安装了 MIMIC-IV（未装 eICU / SICdb）**：跳过 `Step_01`、`Step_02`、`Step_05`、`Step_07`，顺序运行其余步骤即可复现全部 MIMIC-IV 主结果、表格与图表。
