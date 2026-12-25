# 从 0 开始复现本论文全部图表：零基础保姆级操作指南

> **写给完全不懂 R 语言、也完全不懂 SQL 的读者（临床医生 / 审稿人 / 合作研究者）：**  
> 本代码包**只包含复现论文全部图片与表格所必需的代码**（不含论文文字排版与无关脚本）。您不需要学会写代码，也不需要敲复杂命令——只要按本指南**一步一步点鼠标**，就能从本地数据库完整重现论文里的每一张图和每一张表。

---

## 先看全景：这套代码包能复现哪些图表？

全部完成后，您将在本文件夹的 `outputs/` 里得到论文中**全部 5 张高清图**和**全部 3 大类 Excel 表格**：

| 论文位置 | 复现范围 | 完成后在哪里打开 |
|---|---|---|
| **正文主图（2 张）** | `Figure 1`（人群筛选流程图与时间轴）、`Figure 2`（0–168 h 累积风险、同时置信带与 ICU 在室状态条） | `outputs/figures/`（含 300-DPI PNG、SVG、PDF、600-DPI TIFF） |
| **补充材料图（3 张）** | `Figure S1`（倾向评分重叠 + Love 图 + wKS）、`Figure S2`（敏感性/亚组/eICU 森林图）、`Figure S3`（分段气道风险差 + 偏倚曲面） | `outputs/figures/`（300-DPI PNG） |
| **正文主表（3 张）** | `Table 1`（基线特征与平衡）、`Table 2`（主次临床结局）、`Table 3`（气道事件核验与医师复核） | `outputs/paper_tables/01_Main_Tables/`（Excel 直接双击打开） |
| **Additional File 1 附表（10 组）** | `Table S1` 至 `Table S10` | `outputs/paper_tables/02_Supp_Tables_S1_to_S10/` |
| **Additional File 2 技术审计表（10 组）** | `Table A1` 至 `Table A10` | `outputs/paper_tables/03_Audit_Tables_A1_to_A10/` |
| **总验收目录** | 一张表列出所有图片和表格是否全部生成、各有多少行 | `outputs/paper_tables/00_ALL_TABLES_AND_FIGURES_INDEX.csv` |

---

## 本文件夹里每个东西是干什么的？

```text
上传代码/
├── 00_START_HERE_零基础复现全部图表指南.md   <-- 您正在看的保姆级手册
├── RUN_MENU.bat                             <-- 【核心入口】Windows 双击打开交互式中文菜单
├── .Renviron.example                        <-- 【第 2 章要改的文件】数据库密码模板
├── 00_config.R                              <-- 总配置文件（一般不用改，高级用户可调端口）
├── .gitignore                               <-- 安全保护（防止把密码和数据误上传到 GitHub）
├── inputs_adjudication/                     <-- 放真实双医师复核 CSV 的文件夹（公开包默认为空，属正常）
├── steps/                                   <-- 15 个按顺序编号的独立 R 脚本（Step_00 到 Step_14）
├── sql/                                     <-- 7 份可直接在数据库软件里运行的独立参考 SQL（零占位符）
├── lib/                                     <-- 内部公共算法工具箱（无需手动点开）
└── outputs/                                 <-- 运行后自动在这里生成全部图片和表格
```

**常见问题提前回答：**
- **问：需要我手动去跑 `sql/` 里面的 SQL 文件吗？**  
  **答：不需要！** `steps/` 里的 R 脚本会自动以**严格只读模式**连接数据库并执行全部查询。`sql/` 里的 7 份独立 `.sql` 文件（共 68 条完整标准 PostgreSQL 语句，无任何占位符）是为您准备的**透明参考脚本**——如果您想用 DBeaver 或 pgAdmin 单独查验某一步的数据提取逻辑，可以直接打开任意一份 `.sql` 点击运行，绝不会修改数据库里任何原始数据。
- **问：为什么要把 `steps/` 拆成 00 到 14 一共 15 个独立文件？**  
  **答：方便您一步步复现和核对！** 每一步跑完都会在屏幕上用中文告诉您“这一步成功了、耗时几秒、关键核对数字是多少”。万一中途关机，下次直接从中断的那一步继续跑就行，不用从头重来。

---

## 第 1 章：从 0 开始准备软件和数据库（从未装过软件必看）

### 1.1 电脑配置要求
- **操作系统**：Windows 10 / 11（64 位，推荐，可直接双击 `RUN_MENU.bat`）；也兼容 macOS / Linux（使用 RStudio 或终端运行）。
- **内存（RAM）**：建议 **16 GB 及以上**（`Step_04` 与 `Step_07` 会读取大量监护数据并执行 `B = 2,000` 次自助法抽样）。
- **硬盘空间**：安装完 3 个重症数据库（MIMIC-IV + eICU + SICdb）共需约 **180–250 GB** 空间；代码本身与生成的所有图表合计不到 **500 MB**。

### 1.2 安装必备免费软件（全部点“下一步”默认安装即可）
1. **安装 R 语言（必须，推荐 R 4.5.x）**
   - 打开浏览器访问 CRAN 官网：<https://cran.r-project.org/bin/windows/base/>
   - 点击页面顶部大字 `Download R 4.5.x for Windows`，下载安装包后双击，**一路点“下一步”保持默认安装路径**（通常是 `C:\Program Files\R\R-4.5.x\`）。
   - *注：您不需要自己手动装 R 扩展包！第 3 章运行 `Step_00` 时会自动帮您把全部 10 个 R 包下载安装好。*
2. **安装 RStudio（可选，强烈推荐给想逐文件点击查看的新手）**
   - 官网：<https://posit.co/download/rstudio-desktop/>
   - 下载免费版 `RStudio Desktop` 安装即可。如果您只用 `RUN_MENU.bat` 一键菜单，甚至可以不装 RStudio。
3. **安装 PostgreSQL 数据库（必须，推荐 PostgreSQL 16 或 17）**
   - 官网：<https://www.enterprisedb.com/downloads/postgres-postgresql-downloads>
   - 安装过程中会请您设置一个超级用户 `postgres` 的**密码**——**请务必用纸笔或记事本记下这个密码**，第 2 章要填！
   - 端口号保持默认的 `5432` 即可。
4. **安装 DBeaver 或 pgAdmin（可选，仅当您想手动运行 `sql/` 文件夹里的 SQL 时才需要）**
   - 安装 PostgreSQL 时已经自带了 `pgAdmin 4`；如果您觉得 pgAdmin 复杂，也可以免费下载 `DBeaver Community`（<https://dbeaver.io/download/>）。

### 1.3 申请并导入三个 PhysioNet 重症数据库
本论文使用了 3 个受控访问的公开医学数据库（所有数据均在 PhysioNet 平台免费申请，需完成 CITI 伦理培训并签署 DUA 数据使用协议）：

| 数据库 | 论文使用版本 | 官方申请与建库指引 | 本代码默认库名与端口 |
|---|---|---|---|
| **MIMIC-IV + Note（主队列）** | MIMIC-IV **v3.1** + MIMIC-IV-Note **v2.2** + 官方派生表 `mimiciv_derived` | 数据：<https://physionet.org/content/mimiciv/3.1/> 与 <https://physionet.org/content/mimic-iv-note/2.2/><br>官方 PostgreSQL 建库与派生表脚本：<https://github.com/MIT-LCP/mimic-code>（必须按顺序构建 `mimiciv_hosp`、`mimiciv_icu`、`mimiciv_note` 与 `mimiciv_derived`） | 库名 `mimiciv`<br>端口 `5432` |
| **eICU-CRD（外部多中心）** | eICU-CRD **v2.0** | 数据：<https://physionet.org/content/eicu-crd/2.0/><br>官方建库脚本：<https://github.com/MIT-LCP/eicu-code>（包含 `eicu_crd` 模式） | 库名 `eicu`<br>端口 `5434`（如装在同一实例则改 `5432`） |
| **SICdb（外部 1 分钟监测）** | SICdb **v1.0.8** | 数据与官方 PostgreSQL 建库脚本：<https://physionet.org/content/sicdb/1.0.8/>（包含 `sicdb` 模式） | 库名 `sicdb`<br>端口 `5433`（如装在同一实例则改 `5432`） |

> **关键版本提示（影响精确比特级一致）：**  
> 本论文基于 `mimiciv_derived.ventilation` 快照共 **144,812 行 / 70,802 次 ICU 住院** 构建。运行 `Step_00` 时程序会自动帮您检查您的本地快照是不是这个数字。

---

## 第 2 章：3 分钟完成数据库密码配置（唯一需要改的文件）

为了保护您的隐私，**本代码包绝对不要求您把密码写进 R 代码里**。只需操作下面 3 步：

1. 打开本代码文件夹，找到文件 **`.Renviron.example`**。
2. 右键点击它 → 复制 → 在当前文件夹粘贴，然后把副本**重命名为 `.Renviron`**。
   - **Windows 新手防踩坑提示**：
     - 如果看不到文件扩展名，请先在文件夹顶部菜单点 **查看 → 显示 → 勾选“文件扩展名”**。
     - Windows 资源管理器改名时若提示“必须键入文件名”，请把文件名输入成 **`.Renviron.`**（末尾多打一个点，按回车后 Windows 会自动去掉末尾的点，变成标准的 `.Renviron`！）。
3. 右键 `.Renviron` → **打开方式 → 记事本**，把里面的内容改成您自己的数据库信息，例如：

```ini
PGUSER=postgres
PGPASSWORD=您自己安装PostgreSQL时设置的密码
PGHOST=localhost

PGDB_MIMIC=mimiciv
PGPORT_MIMIC=5432

PGDB_EICU=eicu
PGPORT_EICU=5432

PGDB_SICDB=sicdb
PGPORT_SICDB=5432
```

> **端口号怎么填？**  
> - 如果您把 3 个数据库都导入了**同一个** PostgreSQL 服务里（90% 的用户都是这样），那么上面的 `PGPORT_MIMIC`、`PGPORT_EICU`、`PGPORT_SICDB` **全部填 `5432`** 即可。  
> - 如果您分别开了 3 个不同的 PostgreSQL 端口（例如 `5432 / 5434 / 5433`），就按实际端口号填写。

4. 按 `Ctrl + S` 保存并关闭记事本。配置全部完成！

---

## 第 3 章：两种零门槛运行方式（任选其一）

### 方式 1：双击 `RUN_MENU.bat` 交互式菜单（最推荐，完全不用装 RStudio）
1. 在文件夹中直接**双击 `RUN_MENU.bat`**。
2. 会弹出一个黑色窗口，显示从 `[0]` 到 `[14]` 的中文菜单：
   - **想一步一步亲手复现并核对（推荐新手）**：先输入 `0` 按回车 → 看屏幕上显示成功 → 按任意键回菜单 → 再输入 `1` 按回车 → 依次跑完 `2, 3, ..., 14`。
   - **想挂机全自动跑完**：先输入 `0` 确认环境全绿，然后输入 `A` 按回车，程序会自动按顺序从 `Step_00` 跑到 `Step_14`（全程约 35–55 分钟，任何一步出错会自动暂停，不会乱跑）。
   - 跑完后直接输入 `F` 打开图片文件夹，输入 `T` 打开表格文件夹！

### 方式 2：在 RStudio 里用鼠标逐个点 `Source`（适合 macOS / Linux 或想边看代码边跑的读者）
1. 打开 RStudio，点击左上角 `File → Open File...`，打开 `steps/Step_00_check_env_and_db.R`。
2. 点击代码编辑区右上角的 **`Source`** 按钮（快捷键 `Ctrl + Shift + Enter`）。
3. 等下方 `Console` 控制台出现 `[成功 Step_00_check_env_and_db]` 后，再依次打开 `Step_01` 到 `Step_14` 点击 `Source` 即可。

---

## 第 4 章：15 步逐步骤保姆级拆解与实时核对标准

下表把每一步拆解成大白话，您每跑完一步，只需瞄一眼屏幕最后几行是不是对得上“成功标志”：

| 步骤编号 | 脚本文件 | 用大白话讲清“这一步在干什么” | 对应论文哪些图表 | 预计耗时 | 屏幕出现什么数字说明成功 |
|---|---|---|---|---|---|
| **0** | `Step_00_check_env_and_db.R` | 检查 R 版本，**自动联网装齐 10 个 R 包**，以只读方式测试 3 个数据库能不能连上，核对 MIMIC 派生表快照。 | 环境检查（不产图表） | 首次 1–3 分钟，此后 < 5 秒 | 10 个包全 `[OK]`；3 个库 `只读保护=on`；`144812 行 / 70802 次` |
| **1** | `Step_01_eicu_sicdb_stage1.R` | 从 eICU 和 SICdb 筛选拔管后延迟无创支持患者，计算 SICdb 1 分钟波形下采样诊断精度。 | `Table S10`、`Table A10d` 基础数据 | 3–6 分钟 | `eICU n=441 (26 家医院)`；`SICdb n=401`，1 分钟波形 `n=389` |
| **2** | `Step_02_eicu_stage2_outcomes.R` | 从 eICU 提取 72 小时再插管/死亡等临床结局（供第 8 步使用）。 | `Table S10`、`Table A10a` 基础数据 | 30–60 秒 | 屏幕打印 `[成功 Step_02_eicu_stage2_outcomes]` |
| **3** | `Step_03_mimic_legacy588.R` | 在 MIMIC-IV 中构建旧版 588 例基线对照队列（仅用于敏感性对比 S22 和新增 83 例溯源）。 | `Table S9 / A8a (S22)`、`Table A8c` | 3–5 分钟 | `BiPAP=275, HFNC=313 (n=588)` |
| **4** | `Step_04_mimic_stage1_table1.R` | **主队列核心步骤（一期盲态）**：从 MIMIC-IV 筛出最终 671 次住院（358 BiPAP vs 313 HFNC），拟合 66 列倾向评分重叠加权（OW）并生成 Table 1。 | **`Main Table 1`**、**`Figure 1` 筛选数**、**`Figure S1`**、`Table S1–S3`、`Table A1–A3` | 5–10 分钟 | 主队列 `n=671`（`665` 人），总 NIV `n=862`；有效样本量 `ESS = 214.8 vs 200.8`；`max |SMD_OW| = 0.072` |
| **5** | `Step_05_mimic_note_cxr.R` | 统计出院小结文本覆盖率，以及支助前胸片（CXR）肺水肿/肺炎等影像征象的组间平衡。 | `Figure S1B / S3B`、`Table S3`、`Table S8`、`Table A7g` | 1–2 分钟 | 出院小结覆盖 `461/671 (68.7%)`；胸片覆盖 `287` 例 |
| **6** | `Step_06_eicu_ps_sicdb_abg.R` | 计算 eICU 倾向评分加权基线表，以及 SICdb 拔管后动脉血气（ABG）高碳酸血症比例。 | `Table S10`、`Table A10c–d` | 1–2 分钟 | eICU `max |SMD_OW| = 0.008`；SICdb ABG `398/401 (99.3%)`，高碳酸血症 `26.6%` |
| **7** | `Step_07_mimic_stage2_outcomes.R` | **全流程最核心的大步（二期解盲）**：计算全部主次临床结局、0–168 h 累积风险与同时置信带、39 行敏感性分析、亚组分析与定量偏倚曲面（QBA）。 | **`Main Table 2`**、**`Table 3a`**、**`Figure 2` 数据**、**`Figure S2–S3` 数据**、`Table S4–S6, S9`、`Table A4–A6, A8–A9` | **12–25 分钟**（耐心等待勿关窗口） | 72h 复合终点 OW RD **`+2.07 pp` (-5.31 至 +9.45, P=0.583)**；28 天死亡 RD **`+2.54 pp`**；气道核验配对偏移 **`+8.32 pp` (P<0.001)** |
| **8** | `Step_08_eicu_boot_loho.R` | 对 eICU 26 家医院做医院整群自助法（`B=2,000`）和 9 家双臂医院留一法（LOHO）。 | **`Figure S2` 底部面板**、`Table S10`、`Table A10a–b` | 1–2 分钟 | 26 家医院 72h RD `+0.64 pp (-11.15 至 +12.43)`；9 家双臂医院 `-5.36 pp` |
| **9** | `Step_09_physician_adjudication.R` | 双医师病例复核评分引擎（Task C1 n=208 & Task C2 n=100）。**公开包默认无受保护医师表时，会自动构建全新盲态复核包并跑一次引擎自检，不会报错！** | `Main Table 3b–3d`、`Table S7`、`Table S8`、`Table A7`（放齐 6 份真实医师表时产出） | < 5 秒 | 未放表时打印 `PASS: End-to-end synthetic one-click C1+C2 test succeeded`；放齐 6 表时打印 `C1 kappa 0.938/0.922, 校正 RD +2.38 pp` |
| **10** | `Step_10_extract_ci_subtypes.R` | 只读提取各组内 95% 置信区间、204 例确证气道事件亚型、CO2 1-df 交互和 0–6 h 严格子集拆解。 | `Main Table 2` 组内 95% CI、`Table S4–S6`、`Table A4a, A8b` | 2–4 分钟 | 比特级复算误差 `= 0`；CO2 1-df `-8.79 pp (P=0.457)` |
| **11** | `Step_11_extract_trach_t0.R` | 深度只读查库审计：核实 9 例气切优先患者的插管先后顺序、2 例重编码敏感性及 `T=0` 同秒设备分层。 | `Table S1–S2, S4, S9`、`Table A1e, A5e, A8c–e` | 1–2 分钟 | 9/9 例均具插管记录（7 插管在先 / 2 气切在先）；重编码 RD `+1.16 pp` |
| **12** | `Step_12_render_supp_figures_S1_S2_S3.R` | 绘制全部 **3 张补充材料高清图**（300 DPI PNG）。 | **`Figure S1`**、**`Figure S2`**、**`Figure S3`** | 15–30 秒 | `outputs/figures/` 新增 3 张 `Figure_S1..S3_*.png` |
| **13** | `Step_13_render_main_figures_1_and_2.R` | 绘制全部 **2 张正文投稿级主图**（同时导出 PNG、SVG、PDF、600-DPI TIFF）。 | **`Figure 1`**、**`Figure 2`** | 10–20 秒 | `outputs/figures/` 新增 `Figure_1_*` 与 `Figure_2_*` 全套文件 |
| **14** | `Step_14_organize_paper_tables.R` | **一键收尾整理**：把前面所有 CSV 和 JSON 数据按论文最终编号重新命名整理，全部加上 UTF-8 BOM 防乱码，并生成一张总索引表！ | **全部主表 + 附表 + 审计表** + 总索引表 | < 5 秒 | 生成 `outputs/paper_tables/00_ALL_TABLES_AND_FIGURES_INDEX.csv` |

---

## 第 5 章：结果验收地图（跑完后怎么逐一核对论文图表）

全部跑完后，您完全不需要再碰 R 或数据库，直接像平时看照片和表格一样验收即可：

### 5.1 核对全部 5 张论文图片（打开 `outputs/figures/`）
1. **`Figure_1_Cohort_Flow_and_Timeline_v2.9_Clinical.png`**（同时提供 `.svg` / `.pdf` / `.tiff`）：核对顶部 `34,148` ICU stays → `23,302` hospitalizations → `14,394` → `1,276` → `1,077` → `862` → 底部主队列 `BiPAP n = 358` 与 `HFNC n = 313`。
2. **`Figure_2_Cumulative_Risk_and_Simultaneous_Band_v2.9_Clinical.png`**：核对 72 h 累积风险（`34.2%` vs `32.1%`，RD `+2.1 pp`）、15 时点紫色同时置信带在全时段均跨过 0 线、以及底部 ICU 在室与转出病房人数条。
3. **`Figure_S1_Propensity_Overlap_and_Balance.png`**：核对 Panel A 倾向评分重合度（ESS `214.8` vs `200.8`）、Panel B Love 图全部协变量均低于 `0.10`、Panel C wKS 分布平衡。
4. **`Figure_S2_Sensitivity_Subgroup_and_eICU_Forest.png`**：核对主估计、各类敏感性、气道编码对比（Naive `+10.39 pp` vs AC-IMV `+2.07 pp`）、各探索性亚组与底部 eICU 26 家医院森林图。
5. **`Figure_S3_Interval_Airway_and_QBA.png`**：核对 Panel A 分段窗口增量风险差（`0–6 h` 早期偏高、随后回落）与 Panel B 定量偏倚热图及胸片参考虚线。

### 5.2 用 Excel 核对全部论文表格（打开 `outputs/paper_tables/`）
- 先双击 **`00_ALL_TABLES_AND_FIGURES_INDEX.csv`**，一目了然看到全部图表状态（`OK` 表示已生成）。
- **`01_Main_Tables/`**：
  - `Table_1_Baseline_Characteristics_and_Balance.csv` → 对应论文 **Table 1**
  - `Table_2a_Primary_Clinical_Outcomes.csv` + `Table_2b_Arm_Specific_95CI_and_Counts.csv` → 对应论文 **Table 2**（核心数字：72 h 复合终点 `34.2%` vs `32.1%`，RD `+2.07 pp`，`P = 0.583`；28 天全因死亡 `19.4%` vs `16.9%`，RD `+2.54 pp`，`P = 0.440`）
  - `Table_3a_Airway_Corroboration_Stepwise_Audit.csv` → 对应论文 **Table 3** 上半部分（9 步核验如何消除 33 例 BiPAP 呼吸机误标）；若放入了 6 份真实医师表，`Table_3b/3c/3d` 即对应 Table 3 下半部分。
- **`02_Supp_Tables_S1_to_S10/`**：按 `Table_S1a` 至 `Table_S10e` 顺序一一对应 **Additional File 1** 的 10 组附表。
- **`03_Audit_Tables_A1_to_A10/`**：按 `Table_A1b` 至 `Table_A10` 顺序一一对应 **Additional File 2** 的完整技术审计表（含 66 列倾向评分设计矩阵平衡表 `Table_A3`）。

---

## 第 6 章：新手常见问题与排错指南（FAQ）

1. **Q1：双击 `RUN_MENU.bat` 提示“未找到 Rscript.exe”？**  
   - 说明您的电脑还没有安装 R，或者把 R 装在了非默认盘符（比如 `D:\R\R-4.5.1\`）。  
   - 解决：把 R 装在默认路径 `C:\Program Files\R\`，或者在 Windows “编辑系统环境变量 → Path” 里加上您的 `R\bin` 路径，或者直接用 RStudio 打开 `steps/` 里的文件点 `Source`。

2. **Q2：`Step_00` 报错 `password authentication failed` 或 `fe_sendauth: no password supplied`？**  
   - 说明 `.Renviron` 文件还没建好、文件名后面多带了 `.txt`（变成了 `.Renviron.txt`）、或者密码填错了。  
   - 解决：确认文件夹里能看到文件扩展名，确保文件名严格是 `.Renviron`，用记事本核对 `PGPASSWORD=` 等号后面没有多余空格，保存后重跑 `Step_00`。

3. **Q3：`Step_00` 报错 `could not connect to server: Connection refused`？**  
   - 两个最常见原因：(1) PostgreSQL 服务没开机启动（按 `Win + R` 输入 `services.msc` 回车，找到 `postgresql-x64-...` 右键启动）；(2) 您把三个库都装在默认端口 `5432`，但忘了把 `.Renviron` 里的 `PGPORT_EICU` 和 `PGPORT_SICDB` 从 `5434/5433` 改成 `5432`。

4. **Q4：我只装了 MIMIC-IV 数据库，还没装 eICU 和 SICdb，能复现主论文图表吗？**  
   - **完全可以复现所有 MIMIC-IV 主表与主图！** 跳过 `Step_01`、`Step_02`、`Step_06`、`Step_08`，按顺序运行 `Step_03 → Step_04 → Step_05 → Step_07 → Step_09 → Step_10 → Step_11 → Step_13 → Step_14`，就能得到完整的 **`Figure 1`、`Figure 2`、`Table 1`、`Table 2`、`Table 3a`、`Table S1–S9`、`Table A1–A9`**（仅 `Figure S2` 底部 eICU 面板和 `Table S10 / A10` 需要 eICU 与 SICdb）。

5. **Q5：`Step_07` 跑了十几分钟屏幕好像不动了，是不是死机了？**  
   - 不是死机！`Step_07` 包含 39 行敏感性分析、亚组分析、15 个时间点同时置信带以及多轮 `B = 2,000` 次自助法重抽样，正常就需要 **12–25 分钟**。只要窗口没报红色错误，请耐心等待不要关闭。

6. **Q6：为什么 `Step_09` 跑完后 `00_ALL_TABLES_AND_FIGURES_INDEX.csv` 里有几张 C1/C2 医师复核表显示 `MISSING`？**  
   - 完全正常！根据 PhysioNet 数据使用协议（DUA），本公开代码包不能直接分发包含受试者病程的原始医师判读记录。如果您只需要验证算法正确性，`Step_09` 已经自动运行了官方引擎全流程沙箱测试（`PASS`）；如果您的团队基于 `Step_09` 自动生成的盲态复核包完成了自己的双医师判读，只需把填好的 `C1_reader1/2/3.csv` 和 `C2_reader1/2/3.csv` 放进 `inputs_adjudication/`，再重新运行 `Step_09` 和 `Step_14` 即可生成完整的 `Table 3b–3d / S7 / S8`。

7. **Q7：如果想把 `sql/` 文件夹里的 SQL 放进 DBeaver / pgAdmin 手动查看数据，怎么操作？**  
   - 打开 DBeaver 或 pgAdmin → 连接到对应数据库（`00`–`04` 连 `mimiciv`、`05` 连 `eicu`、`06` 连 `sicdb`）→ 新建 SQL 编辑器 → 拖入对应 `.sql` 文件 → 全选运行即可。这 7 份 SQL 均已实测通过（68/68 条纯标准只读 PostgreSQL，零占位符、绝不改动原库数据）。

8. **Q8：我要把本文件夹上传到 GitHub / 期刊补充材料，有哪些安全注意事项？**  
   - 上传前请务必确认：(1) 文件夹里**没有**您自己建的 `.Renviron` 密码文件；(2) `outputs/` 里**只有 `.gitkeep`**，没有跑出来的受试者中间数据；(3) `inputs_adjudication/` 里**没有**真实医师 CSV。只要保留本文件夹自带的 `.gitignore`，用 Git 提交时会自动帮您拦住上述全部敏感文件。
