# ==============================================================================
# Step_00_check_env_and_db：环境自检、自动安装缺失 R 包、三库只读连通测试与快照核验
#
# 【新手复现说明】
#   - 连接数据库 : PostgreSQL mimiciv + eicu + sicdb（只读）
#   - 参考 SQL   : sql/00_check_mimic_snapshot.sql
#   - 前置步骤   : 无（必须先运行本步）
#   - 对应图表   : 验证运行环境与数据库完好（不产出图表）
#   - 预计耗时   : 首次自动装包 1-3 分钟，此后 < 5 秒
#   - 成功标志   : 10 个 R 包全部 [OK]；三库只读保护=on；mimiciv_derived.ventilation = 144812 行 / 70802 次
#
# 【两种零门槛运行方式】
#   方式 1（最简单）：双击根目录 RUN_MENU.bat，在菜单里输入本步骤编号即可
#   方式 2（RStudio）：用 RStudio 打开本文件，点击右上角 "Source" 按钮
# ==============================================================================

.find_cfg <- function() {
  cands <- c(
    file.path(Sys.getenv("REPRO_CODE_ROOT", unset = ""), "00_config.R"),
    file.path(getwd(), "00_config.R"),
    file.path(dirname(getwd()), "00_config.R")
  )
  args <- commandArgs(trailingOnly = FALSE)
  farg <- grep("^--file=", args, value = TRUE)
  if (length(farg) > 0L) {
    sp <- normalizePath(sub("^--file=", "", farg[1L]), winslash = "/", mustWork = FALSE)
    cands <- c(file.path(dirname(dirname(sp)), "00_config.R"), cands)
  }
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    ap <- tryCatch(rstudioapi::getActiveDocumentContext()$path, error = function(e) "")
    if (nzchar(ap)) cands <- c(file.path(dirname(dirname(ap)), "00_config.R"), cands)
  }
  hit <- cands[file.exists(cands)]
  if (!length(hit)) stop("未找到 00_config.R！请确认您已进入本代码文件夹，或直接双击 RUN_MENU.bat 运行。")
  hit[1L]
}
source(.find_cfg())
.t_step_start <- proc.time()[3]
step_banner("Step_00_check_env_and_db", "环境自检、自动安装缺失 R 包、三库只读连通测试与快照核验", "10 个 R 包全部 [OK]；三库只读保护=on；mimiciv_derived.ventilation = 144812 行 / 70802 次")

cat("[1/4] 检查 R 版本与 10 个必需 R 扩展包...\n")
cat("  当前 R 版本:", R.version.string, "\n")
req_pkgs <- c("DBI", "RPostgres", "data.table", "splines", "jsonlite",
              "digest", "ggplot2", "patchwork", "ragg", "svglite")
miss <- req_pkgs[!vapply(req_pkgs, requireNamespace, logical(1L), quietly = TRUE)]

if (length(miss) > 0L) {
  cat(sprintf("  [提示] 检测到缺少 %d 个扩展包：%s\n", length(miss), paste(miss, collapse = ", ")))
  if (isTRUE(AUTO_INSTALL_PKGS)) {
    cat(sprintf("  [自动安装] 正在从 %s 自动安装缺失 R 包，请耐心等待 1-3 分钟...\n", CRAN_MIRROR))
    install.packages(miss, repos = CRAN_MIRROR, dependencies = TRUE)
    still_miss <- req_pkgs[!vapply(req_pkgs, requireNamespace, logical(1L), quietly = TRUE)]
    if (length(still_miss) > 0L) {
      stop(sprintf("以下 R 包自动安装失败：%s\n请检查网络，或在 RStudio 控制台手动运行：\n  install.packages(c(%s))",
                   paste(still_miss, collapse = ", "),
                   paste(sprintf('"%s"', still_miss), collapse = ", ")))
    }
  } else {
    stop(sprintf("缺少必需 R 包：%s\n请在 RStudio 控制台运行：\n  install.packages(c(%s))",
                 paste(miss, collapse = ", "),
                 paste(sprintf('"%s"', miss), collapse = ", ")))
  }
}
for (p in req_pkgs) cat(sprintf("  [OK] %-12s 版本 %s\n", p, as.character(packageVersion(p))))

source(file.path(LIB_DIR, "00_common_v26.R"))

cat("\n[2/4] 检查数据库配置与三套 PostgreSQL 只读连通性...\n")
if (!file.exists(file.path(REPRO_ROOT, ".Renviron")) && !nzchar(Sys.getenv("PGPASSWORD", unset = ""))) {
  cat("  [提示] 尚未发现 .Renviron 文件且未设置 PGPASSWORD（若您已配置 pgpass.conf 可忽略本提示）。\n")
  cat("         如连接提示密码失败，请复制 .Renviron.example 并重命名为 .Renviron 后填入密码。\n")
}
if (identical(Sys.getenv("PGPASSWORD", unset = ""), "YOUR_POSTGRES_PASSWORD")) {
  stop("检测到 .Renviron 中的 PGPASSWORD 仍是示例占位符 YOUR_POSTGRES_PASSWORD！请用记事本打开 .Renviron 改成您的真实 PostgreSQL 密码。")
}

diagnose_db_error <- function(key, msg) {
  cat(sprintf("  [FAIL] %-6s 连接失败：%s\n", key, msg))
  if (grepl("password|authentication|fe_sendauth", msg, ignore.case = TRUE)) {
    cat("         -> 排查建议：请打开同目录的 .Renviron，检查 PGUSER 和 PGPASSWORD 是否填写正确。\n")
  } else if (grepl("could not connect|Connection refused|Is the server running", msg, ignore.case = TRUE)) {
    cat("         -> 排查建议：请检查 PostgreSQL 服务是否已启动，以及 .Renviron 中对应端口号是否正确。\n")
  } else if (grepl("does not exist", msg, ignore.case = TRUE)) {
    cat("         -> 排查建议：数据库名称不匹配，请检查 .Renviron 中的 PGDB_MIMIC / PGDB_EICU / PGDB_SICDB。\n")
  }
}

check_one_db <- function(key) {
  con <- tryCatch(connect_pg_ro(key), error = function(e) e)
  if (inherits(con, "error")) {
    diagnose_db_error(key, conditionMessage(con))
    return(FALSE)
  }
  on.exit(try(DBI::dbDisconnect(con), silent = TRUE), add = TRUE)
  ver <- DBI::dbGetQuery(con, "SELECT version();")[[1L]]
  ro  <- DBI::dbGetQuery(con, "SHOW default_transaction_read_only;")[[1L]]
  cat(sprintf("  [OK]   %-6s 只读保护=%s | %s\n", key, ro, sub(",.*", "", ver)))

  if (key == "mimic") {
    vm <- tryCatch(
      DBI::dbGetQuery(con, "SELECT COUNT(*) AS n_rows, COUNT(DISTINCT stay_id) AS n_stays FROM mimiciv_derived.ventilation;"),
      error = function(e) e
    )
    if (inherits(vm, "error")) {
      cat("  [FAIL] mimiciv 缺少派生表 mimiciv_derived.ventilation！\n")
      cat("         -> 排查建议：请按指南第 1 章安装官方 mimic-code 的 mimiciv_derived 派生表。\n")
      return(FALSE)
    }
    ag <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n_hadm FROM mimiciv_derived.age;")
    dn <- tryCatch(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n_disch FROM mimiciv_note.discharge;"), error = function(e) NULL)
    cat(sprintf("         mimiciv_derived.ventilation : %s 行 / %s 次 ICU 住院（论文快照：144812 行 / 70802 次）\n", vm$n_rows, vm$n_stays))
    cat(sprintf("         mimiciv_derived.age         : %s 次住院\n", ag$n_hadm))
    if (!is.null(dn)) {
      cat(sprintf("         mimiciv_note.discharge      : %s 份出院小结\n", dn$n_disch))
    } else {
      cat("         [警告] 未检测到 mimiciv_note.discharge，Step_04 病历与胸片审计需要 MIMIC-IV-Note v2.2！\n")
    }
    if (as.integer(vm$n_rows) == 144812L && as.integer(vm$n_stays) == 70802L) {
      cat("         [精确匹配] 本地 MIMIC 派生表与论文冻结快照完全一致！\n")
    } else {
      cat("         [提示] 本地 mimiciv_derived 版本与论文快照略有差异，部分派生表对照数可能小幅浮动。\n")
    }
  }
  TRUE
}

ok_m <- check_one_db("mimic")
ok_e <- check_one_db("eicu")
ok_s <- check_one_db("sicdb")

cat("\n[3/4] 检查 Step_08 双医师判读表状态...\n")
req4 <- c("C1_reader1.csv", "C1_reader2.csv", "C2_reader1.csv", "C2_reader2.csv")
req6 <- c(req4, "C1_reader3.csv", "C2_reader3.csv")
n_found6 <- sum(file.exists(file.path(ADJ_REAL_FORMS_DIR, req6)))
cat(sprintf("  检测目录：%s（已检测到 %d/6 份医师判读表）\n", ADJ_REAL_FORMS_DIR, n_found6))
if (n_found6 == 6L) {
  cat("  [OK] 全部 6 份医师判读表就绪，Step_08 将计算真实三医师仲裁结果（Table 3 / Table S6）！\n")
} else if (all(file.exists(file.path(ADJ_REAL_FORMS_DIR, req4)))) {
  cat("  [提示] 已检测到两位医师完成表（缺医师 3 仲裁表），Step_08 将自动导出分歧病例表。\n")
} else {
  cat("  [正常] 公开代码包默认不含受保护的医师原始表。运行 Step_08 时会自动生成盲态任务包并执行引擎自检。\n")
}

cat("\n[4/4] 检查输出目录权限...\n")
stopifnot(dir.exists(OUT_ROOT), dir.exists(FIG_OUT_DIR), dir.exists(TABLE_OUT_DIR))
cat("  [OK] 图表将输出至：", FIG_OUT_DIR, "\n")
cat("  [OK] 表格将输出至：", TABLE_OUT_DIR, "\n")

if (!(ok_m && ok_e && ok_s)) {
  stop("至少有一个数据库连接失败！请按上方【排查建议】修正 .Renviron 后重新运行 Step_00。")
}

step_done("Step_00_check_env_and_db", .t_step_start, "环境检查全部通过，请继续运行 Step_01。")
