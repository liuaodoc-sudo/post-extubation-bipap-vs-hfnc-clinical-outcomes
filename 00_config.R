# ==============================================================================
# 00_config.R — 论文图表复现唯一配置文件（精简临床终稿版）
#
# 【使用说明】
#   1. 数据库密码请填写在同目录的 .Renviron 文件中（由 .Renviron.example 复制改名而来），
#      本文件会自动读取 .Renviron，绝不需要把密码写进代码里！
#   2. 如果您把 MIMIC-IV、eICU、SICdb 都装在同一个 PostgreSQL（默认端口 5432）里，
#      只需在 .Renviron 里把三个 PGPORT_* 都改成 5432 即可。
#   3. AUTO_INSTALL_PKGS <- TRUE 表示运行 Step_00 时会自动帮您下载安装缺少的 R 包。
#   4. 全部图表和表格都会安全输出到本文件夹下的 outputs/ 目录：
#        - 全部 5 张论文图片 : outputs/figures/
#        - 全部整理好的论文表 : outputs/paper_tables/ (01_Main_Tables 与 02_Supp_Tables_S1_to_S8)
# ==============================================================================

locate_repro_root <- function() {
  env_r <- Sys.getenv("REPRO_CODE_ROOT", unset = "")
  if (nzchar(env_r) && file.exists(file.path(env_r, "00_config.R"))) {
    return(normalizePath(env_r, winslash = "/", mustWork = FALSE))
  }
  wd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (file.exists(file.path(wd, "00_config.R"))) return(wd)
  if (file.exists(file.path(dirname(wd), "00_config.R"))) return(dirname(wd))
  args <- commandArgs(trailingOnly = FALSE)
  farg <- grep("^--file=", args, value = TRUE)
  if (length(farg) > 0L) {
    sp <- normalizePath(sub("^--file=", "", farg[1L]), winslash = "/", mustWork = FALSE)
    d1 <- dirname(sp)
    if (file.exists(file.path(d1, "00_config.R"))) return(d1)
    if (file.exists(file.path(dirname(d1), "00_config.R"))) return(dirname(d1))
  }
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    ap <- tryCatch(rstudioapi::getActiveDocumentContext()$path, error = function(e) "")
    if (nzchar(ap)) {
      d1 <- dirname(normalizePath(ap, winslash = "/", mustWork = FALSE))
      if (file.exists(file.path(d1, "00_config.R"))) return(d1)
      if (file.exists(file.path(dirname(d1), "00_config.R"))) return(dirname(d1))
    }
  }
  stop("无法找到 00_config.R！请确认您已进入本代码文件夹后再运行脚本。")
}

REPRO_ROOT <- locate_repro_root()
LIB_DIR    <- file.path(REPRO_ROOT, "lib")
STEPS_DIR  <- file.path(REPRO_ROOT, "steps")
SQL_DIR    <- file.path(REPRO_ROOT, "sql")

.out_env <- Sys.getenv("REPRO_OUT_ROOT", unset = "")
OUT_ROOT <- if (nzchar(.out_env)) normalizePath(.out_env, winslash = "/", mustWork = FALSE) else file.path(REPRO_ROOT, "outputs")

.renv_file <- file.path(REPRO_ROOT, ".Renviron")
if (file.exists(.renv_file)) {
  readRenviron(.renv_file)
}

AUTO_INSTALL_PKGS <- TRUE
CRAN_MIRROR <- Sys.getenv("REPRO_CRAN_MIRROR", unset = "https://cloud.r-project.org")

set_default_env <- function(name, value) {
  if (!nzchar(Sys.getenv(name, unset = ""))) {
    do.call(Sys.setenv, setNames(list(as.character(value)), name))
  }
}

set_default_env("PGHOST",       "localhost")
set_default_env("PGUSER",       "postgres")
set_default_env("PGDB_MIMIC",   "mimiciv")
set_default_env("PGPORT_MIMIC", "5432")
set_default_env("PGDB_EICU",    "eicu")
set_default_env("PGPORT_EICU",  "5434")
set_default_env("PGDB_SICDB",   "sicdb")
set_default_env("PGPORT_SICDB", "5433")

V20_OUT_ROOT  <- file.path(OUT_ROOT, "analysis_v2.0")
V26_OUT_ROOT  <- file.path(OUT_ROOT, "analysis_v2.6")
MS_OUT_ROOT   <- file.path(OUT_ROOT, "manuscript_addenda")
FIG_OUT_DIR   <- file.path(OUT_ROOT, "figures")
TABLE_OUT_DIR <- file.path(OUT_ROOT, "paper_tables")

Sys.setenv(
  RESCUE_V20_ROOT    = V20_OUT_ROOT,
  RESCUE_v26_ROOT    = V26_OUT_ROOT,
  RESCUE_V26_SCR     = LIB_DIR,
  RESCUE_MS_DIR      = MS_OUT_ROOT,
  RESCUE_V26_RES     = file.path(V26_OUT_ROOT, "results"),
  RESCUE_V29_FIG_OUT = FIG_OUT_DIR
)

for (d in c(
  file.path(V20_OUT_ROOT, c("data", "results", "reports", "figures")),
  file.path(V26_OUT_ROOT, c("data", "results", "reports", "figures", "internal_physionet_only")),
  MS_OUT_ROOT,
  FIG_OUT_DIR,
  file.path(TABLE_OUT_DIR, c("01_Main_Tables", "02_Supp_Tables_S1_to_S8"))
)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

ADJ_MODE <- Sys.getenv("REPRO_ADJ_MODE", unset = "auto")
ADJ_REAL_FORMS_DIR <- Sys.getenv("REPRO_ADJ_FORMS_DIR", unset = file.path(REPRO_ROOT, "inputs_adjudication"))

step_banner <- function(step_id, title_cn, expected_cn = NULL) {
  cat("\n========================================================================\n")
  cat(sprintf("[%s] %s\n", step_id, title_cn))
  cat(sprintf("  代码文件夹 : %s\n", REPRO_ROOT))
  cat(sprintf("  输出文件夹 : %s\n", OUT_ROOT))
  if (!is.null(expected_cn)) cat(sprintf("  预期核对值 : %s\n", expected_cn))
  cat("========================================================================\n\n")
}

step_done <- function(step_id, t_start, out_note) {
  elap <- proc.time()[3] - t_start
  cat("\n------------------------------------------------------------------------\n")
  cat(sprintf("[成功 %s] 本步骤已顺利完成！（耗时 %.1f 秒）\n", step_id, elap))
  cat(sprintf("  产出位置 : %s\n", out_note))
  cat("------------------------------------------------------------------------\n")
}
