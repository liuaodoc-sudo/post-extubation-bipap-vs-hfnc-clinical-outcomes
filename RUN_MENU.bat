@echo off
chcp 65001 >nul
setlocal enabledelayedexpansion
pushd "%~dp0" >nul 2>&1

set "RSCRIPT="
for /f "delims=" %%i in ('where Rscript.exe 2^>nul') do if not defined RSCRIPT set "RSCRIPT=%%i"
if not defined RSCRIPT for /d %%d in ("C:\Program Files\R\R-*") do if exist "%%~fd\bin\Rscript.exe" set "RSCRIPT=%%~fd\bin\Rscript.exe"
if not defined RSCRIPT for /d %%d in ("C:\Program Files\R\R-*") do if exist "%%~fd\bin\x64\Rscript.exe" set "RSCRIPT=%%~fd\bin\x64\Rscript.exe"
if not defined RSCRIPT goto NO_R
goto MENU

:NO_R
echo ============================================================================
echo [错误] 未在您的电脑上找到 R 语言环境 (Rscript.exe)!
echo.
echo 请先查看 00_START_HERE_零基础复现全部图表指南.md 第 1 章安装 R 4.5+:
echo   官网下载: https://cran.r-project.org/bin/windows/base/
echo 安装时全部保持默认下一步即可, 装好后重新双击本菜单.
echo ============================================================================
pause
goto END

:MENU
if not defined REPRO_BATCH_TEST cls
echo ============================================================================
echo   论文全部图表一键分步复现菜单 (投稿终稿版 v3.0: 15 步 / 3 主图 2 附图 / 11 表)
echo ============================================================================
echo   检测到 R 引擎 : %RSCRIPT%
echo   当前代码目录  : %CD%
echo ----------------------------------------------------------------------------
echo   [0]  Step_00 : 环境自检 + 自动装包 + 三库只读连通测试       (约 5 秒)
echo   [1]  Step_01 : 提取外部库 eICU + SICdb 一期与 1-min 波形    (约 3-6 分钟)
echo   [2]  Step_02 : 提取外部库 eICU 临床结局                     (约 1 分钟)
echo   [3]  Step_03 : 构建 MIMIC 主队列 n=671, 倾向评分与 Table 1  (约 5-10 分钟)
echo   [4]  Step_04 : MIMIC 出院小结覆盖度与支助前胸片 (CXR) 审计  (约 1-2 分钟)
echo   [5]  Step_05 : eICU 倾向评分平衡 + SICdb 动脉血气 (ABG) 基准(约 1-2 分钟)
echo   [6]  Step_06 : MIMIC 结局, 168h 曲线, 核心敏感性, 亚组与 QBA(约 5-8 分钟)
echo   [7]  Step_07 : eICU 26 医院整群自助法与留一医院 (LOHO) 验证 (约 1-2 分钟)
echo   [8]  Step_08 : 双医师病例判读评分 (无真实表时自动建包+自检) (约 5 秒)
echo   [9]  Step_09 : 提取各组 95%% CI, 204 气道亚型与 0-6h 拆解   (约 1-2 分钟)
echo   [10] Step_10 : PostgreSQL 深度审计 (9 例气切时序与 T=0)     (约 1-2 分钟)
echo   [11] Step_11 : 绘制 2 张补充图 (Figure S1 与 Figure S2)     (约 15 秒)
echo   [12] Step_12 : 绘制 3 张正文主图 (Figure 1, 2, 3)           (约 20 秒)
echo   [14] Step_14 : 事后审计与敏感性 (n=451/588/669, 224385, 6h) (约 1-2 分钟)
echo   [13] Step_13 : 一键按投稿编号整理全部 Excel 表格与总索引    (约 5 秒)
echo ----------------------------------------------------------------------------
echo   [A]  按顺序自动全跑 Step_00 到 Step_14 并生成总索引         (约 25-35 分钟)
echo   [F]  打开图片输出文件夹 (outputs\figures)
echo   [T]  打开表格输出文件夹 (outputs\paper_tables)
echo   [Q]  退出菜单
echo ============================================================================
set "CHOICE="
set /p "CHOICE=请输入数字或字母 (0-14 / A / F / T / Q) 后按回车键: "

if /i "%CHOICE%"=="Q" goto END
if /i "%CHOICE%"=="F" goto OPEN_FIG
if /i "%CHOICE%"=="T" goto OPEN_TAB
if /i "%CHOICE%"=="A" goto RUN_ALL

if "%CHOICE%"=="0"  set "STEP_FILE=steps\Step_00_check_env_and_db.R" & goto DO_SINGLE
if "%CHOICE%"=="1"  set "STEP_FILE=steps\Step_01_eicu_sicdb_stage1.R" & goto DO_SINGLE
if "%CHOICE%"=="2"  set "STEP_FILE=steps\Step_02_eicu_stage2_outcomes.R" & goto DO_SINGLE
if "%CHOICE%"=="3"  set "STEP_FILE=steps\Step_03_mimic_stage1_table1.R" & goto DO_SINGLE
if "%CHOICE%"=="4"  set "STEP_FILE=steps\Step_04_mimic_note_cxr.R" & goto DO_SINGLE
if "%CHOICE%"=="5"  set "STEP_FILE=steps\Step_05_eicu_ps_sicdb_abg.R" & goto DO_SINGLE
if "%CHOICE%"=="6"  set "STEP_FILE=steps\Step_06_mimic_stage2_outcomes.R" & goto DO_SINGLE
if "%CHOICE%"=="7"  set "STEP_FILE=steps\Step_07_eicu_boot_loho.R" & goto DO_SINGLE
if "%CHOICE%"=="8"  set "STEP_FILE=steps\Step_08_physician_adjudication.R" & goto DO_SINGLE
if "%CHOICE%"=="9"  set "STEP_FILE=steps\Step_09_extract_ci_subtypes.R" & goto DO_SINGLE
if "%CHOICE%"=="10" set "STEP_FILE=steps\Step_10_extract_trach_t0.R" & goto DO_SINGLE
if "%CHOICE%"=="11" set "STEP_FILE=steps\Step_11_render_supp_figures_S1_and_S2.R" & goto DO_SINGLE
if "%CHOICE%"=="12" set "STEP_FILE=steps\Step_12_render_main_figures_1_2_3.R" & goto DO_SINGLE
if "%CHOICE%"=="13" set "STEP_FILE=steps\Step_13_organize_paper_tables.R" & goto DO_SINGLE
if "%CHOICE%"=="14" set "STEP_FILE=steps\Step_14_posthoc_timing_and_sensitivity_audits.R" & goto DO_SINGLE

echo.
echo [提示] 无法识别的输入 "%CHOICE%", 请输入 0-14, A, F, T 或 Q.
if not defined REPRO_BATCH_TEST pause
if defined REPRO_BATCH_TEST goto END
goto MENU

:OPEN_FIG
if not exist "outputs\figures" mkdir "outputs\figures"
explorer "outputs\figures"
goto MENU

:OPEN_TAB
if not exist "outputs\paper_tables" mkdir "outputs\paper_tables"
explorer "outputs\paper_tables"
goto MENU

:DO_SINGLE
call :RUN_ONE "%STEP_FILE%"
echo.
if not defined REPRO_BATCH_TEST pause
if defined REPRO_BATCH_TEST goto END
goto MENU

:RUN_ALL
echo.
echo ============================================================================
echo   开始按顺序全自动复现全部 15 步 (全程约 25-35 分钟, 请勿关闭窗口)
echo ============================================================================
for %%S in (
  steps\Step_00_check_env_and_db.R
  steps\Step_01_eicu_sicdb_stage1.R
  steps\Step_02_eicu_stage2_outcomes.R
  steps\Step_03_mimic_stage1_table1.R
  steps\Step_04_mimic_note_cxr.R
  steps\Step_05_eicu_ps_sicdb_abg.R
  steps\Step_06_mimic_stage2_outcomes.R
  steps\Step_07_eicu_boot_loho.R
  steps\Step_08_physician_adjudication.R
  steps\Step_09_extract_ci_subtypes.R
  steps\Step_10_extract_trach_t0.R
  steps\Step_11_render_supp_figures_S1_and_S2.R
  steps\Step_12_render_main_figures_1_2_3.R
  steps\Step_14_posthoc_timing_and_sensitivity_audits.R
  steps\Step_13_organize_paper_tables.R
) do (
  call :RUN_ONE "%%S"
  if errorlevel 1 goto ALL_FAILED
)
echo.
echo ============================================================================
echo   [全部完成] Step_00 至 Step_14 均已顺利通过!
echo   - 全部 5 张论文图片 : outputs\figures\ (Main Fig 1-3 + Supp Fig S1-S2)
echo   - 全部整理好的表格  : outputs\paper_tables\
echo   - 总验收清单 (Excel): outputs\paper_tables\00_ALL_TABLES_AND_FIGURES_INDEX.csv
echo ============================================================================
pause
goto MENU

:ALL_FAILED
echo.
echo [已中断] 上述步骤运行出错, 后续步骤已暂停. 请查阅上方中文提示!
pause
goto MENU

:RUN_ONE
echo.
echo ^>^>^> 正在运行 %~1 ...
echo.
"%RSCRIPT%" --vanilla "%~1"
set "RC=!ERRORLEVEL!"
echo.
if "!RC!"=="0" echo [运行结果] %~1 成功完成.
if not "!RC!"=="0" echo [运行结果] %~1 执行失败 (退出码 !RC!), 请查看上方提示或指南第 6 章 FAQ.
exit /b !RC!

:END
popd >nul 2>&1
exit /b 0
