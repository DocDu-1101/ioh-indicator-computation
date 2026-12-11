# ============================================================
# 项目配置文件：只需要改第 1 处路径
# 其他脚本开头都会 source("config.R")，所以先运行它们之前不用单独运行本文件
# ============================================================

# 1) 改成你解压后 MOVER 数据所在的文件夹
#    - 用正斜杠 /，例如 "D:/mover"
#    - 路径里不要有中文和空格
#    - 这个文件夹及子文件夹里应能看到解压后的 .csv 文件
DATA_DIR <- "path/to/MOVER"   # 改成解压后 MOVER 数据所在的文件夹（用正斜杠 /）

# 2) 汇总输出文件夹：脚本只往这里写"汇总统计"（计数、比例、列名），
#    不含任何逐行患者记录，可以发给 Claude 和学长
OUT_DIR <- "output_safe"

# 3) 本地中间文件夹：存放筛选出的手术编号等，只留在本机，不要发给任何人
LOCAL_DIR <- "derived_local"

# 4) 小格子抑制：任何计数 < 11 的格子都显示为 "<11"
#    （医学数据的通行做法，防止通过极小人数反推出个人）
MIN_CELL <- 11

# 5) VitalDB（PhysioNet 版 1.0.0，CC BY 4.0）的临床信息文件夹，只有升级阶段的 U 系列脚本使用；
#    按 derived_local 同样规则处理：不读取、不打印逐行数据
VITALDB_DIR <- "path/to/VitalDB"   # 改成 VitalDB 临床数据所在的文件夹

# ------------------------------------------------------------
# 以下不用改
# ------------------------------------------------------------
# 2026-10-10：本机 R 启动加载 renv 时偶发瞬时错误，activate.R 会退回用户库继续运行（包版本不受 renv.lock 控制）。
# 这里检查 renv 项目库是否在 .libPaths() 首位；不是就停止，避免在错误的包版本下静默运行。
if (!grepl("renv/library", .libPaths()[1], fixed = TRUE))
  stop("renv 未激活（.libPaths()[1] = ", .libPaths()[1], "）。请重新运行；若反复出现，在项目文件夹运行 renv::status()。")
suppressPackageStartupMessages(library(data.table))

# 检查所需的包：缺包时报错停止，不自动安装（自动安装会绕过 renv.lock，装上更新的版本）。
# 本机 R 4.6.1 偶尔在加载包时出现「locked binding」瞬时错误，所以每个包最多试 3 次。
need_pkgs <- function(pk) {
  ok <- vapply(pk, function(p) any(vapply(1:3, function(i) requireNamespace(p, quietly = TRUE), logical(1))), logical(1))
  if (!all(ok)) stop("缺少 R 包：", paste(pk[!ok], collapse = ", "), "。请在项目文件夹运行 renv::restore()，不要自行 install.packages()。")
  invisible(TRUE)
}

if (!dir.exists(DATA_DIR)) {
  stop("找不到 DATA_DIR：", DATA_DIR, "\n请打开 config.R，把第 1 处改成你解压数据的文件夹路径。")
}
dir.create(OUT_DIR,   showWarnings = FALSE, recursive = TRUE)
dir.create(LOCAL_DIR, showWarnings = FALSE, recursive = TRUE)

NA_STRINGS <- c("", "NA", "NULL", "null", "NaN")

# 列出所有数据文件（排除身份对照表和校验/说明文件）
list_data_files <- function() {
  f <- list.files(DATA_DIR, pattern = "\\.(csv|txt)$", recursive = TRUE,
                  full.names = TRUE, ignore.case = TRUE)
  f <- f[!grepl("MRN_PAT_ID|md5|^size_|^list\\.txt$|^all_|ADDITIONAL|README",
                basename(f), ignore.case = TRUE)]
  # 排除本项目自己的输出文件夹（如果项目文件夹放在 DATA_DIR 里面）
  f[!grepl("output_safe|derived_local|mover_gi_project", f, ignore.case = TRUE)]
}

# 相对路径（输出时隐去你电脑上的完整路径）
rel_path <- function(f) substring(f, nchar(DATA_DIR) + 2)

# 按文件名关键词找 EPIC 数据文件（默认排除 SIS 旧系统）
find_file <- function(pattern, exclude = "sis", required = TRUE) {
  f <- list_data_files()
  hit <- f[grepl(pattern, basename(f), ignore.case = TRUE)]
  if (!is.null(exclude) && length(hit)) hit <- hit[!grepl(exclude, rel_path(hit), ignore.case = TRUE)]
  if (length(hit) == 0) {
    if (!required) return(NULL)
    stop("没找到文件名包含 '", pattern, "' 的数据文件。\n",
         "请先运行 01_explore_schema.R，把 output_safe/01_schema_summary.txt 发给 Claude。")
  }
  if (length(hit) > 1) message("注意：'", pattern, "' 匹配到多个文件，使用：", rel_path(hit[1]))
  hit[1]
}

# 按候选正则找列名；找不到时报错并列出现有列名（列名不是患者数据，可以发给 Claude）
pick_col <- function(x, patterns, what, required = TRUE) {
  nm <- if (is.character(x)) x else names(x)
  for (p in patterns) {
    h <- nm[grepl(p, nm, ignore.case = TRUE)]
    if (length(h)) return(h[1])
  }
  if (!required) return(NA_character_)
  stop("找不到列：", what, "\n现有列名：", paste(nm, collapse = ", "),
       "\n请把这段报错发给 Claude。")
}

# 计数格式化：小于 MIN_CELL 的显示为 "<11"
fmt_n <- function(n) ifelse(is.na(n), "NA",
                     ifelse(n < MIN_CELL, paste0("<", MIN_CELL), format(n, big.mark = ",")))

# 安全频数表：只保留 >= MIN_CELL 的类别，其余合并
safe_freq <- function(x, top = 60) {
  x <- x[!is.na(x) & x != ""]
  if (!length(x)) return(data.table(取值 = character(), 人次 = character(), 百分比 = numeric()))
  tb <- sort(table(x), decreasing = TRUE)
  big <- tb[tb >= MIN_CELL]
  out <- data.table(取值 = names(big), n = as.integer(big))
  shown <- head(out, top)
  rest <- length(x) - sum(shown$n)
  # 二次隐藏：若「其余类别合计」在 1-10 之间，可由总数减出，故把最小的显示类别并入，直到 ≥ MIN_CELL
  while (rest > 0 && rest < MIN_CELL && nrow(shown) > 0) {
    rest <- rest + shown$n[nrow(shown)]
    shown <- shown[-nrow(shown)]
  }
  shown[, 百分比 := fmt_pct(n, length(x))]
  shown[, 人次 := fmt_n(n)]
  res <- shown[, .(取值, 人次, 百分比)]
  if (rest > 0) res <- rbind(res, data.table(取值 = "(其余类别合计)", 人次 = fmt_n(rest),
                                             百分比 = fmt_pct(rest, length(x))))
  res
}

# 百分比格式化：计数 < MIN_CELL 时百分比也隐藏（否则可由百分比反推人数）
fmt_pct <- function(n, denom) ifelse(is.na(n) | n < MIN_CELL, "--", sprintf("%.1f", 100 * n / denom))

# 快速数行数（适用于 GB 级大文件，不把整个文件读进内存）
count_lines <- function(f, chunk = 5e7) {
  con <- file(f, "rb"); on.exit(close(con))
  n <- 0
  repeat {
    b <- readBin(con, "raw", chunk)
    if (!length(b)) break
    n <- n + sum(b == as.raw(10L))
  }
  n
}

# 把一个 data.table 打印成文本写入报告
table_text <- function(dt) paste(capture.output(print(dt, row.names = FALSE, nrows = 1000)), collapse = "\n")

# 模型登记（投稿前审查阶段 14）：设置环境变量 MODEL_LOG=<文件路径> 时，记录每次拟合的模型的项名、n 和事件数，
# 供 99_verify.R 从模型对象（而不是代码文本）检查是否含年份变量、n 与事件数是否与声明的样本一致。
# 只记录汇总（项名、n、事件数），不记录任何个人数据；相同组合只记一次并计数。
if (nzchar(Sys.getenv("MODEL_LOG")) && !exists(".model_reg", envir = .GlobalEnv)) {
  assign(".model_reg", new.env(), envir = .GlobalEnv)
  .script_name <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
  .reg_add <- function(fun, terms, n, events) {
    key <- paste(fun, paste(sort(terms), collapse = "+"), n, sep = "|")   # 事件数不进键（零分布模拟中每次不同）
    e <- get(".model_reg", envir = .GlobalEnv)
    if (is.null(e[[key]])) e[[key]] <- list(fun = fun, terms = paste(terms, collapse = " + "), n = n,
                                           events_first = events, events_min = events, events_max = events, count = 0L)
    r <- e[[key]]; r$count <- r$count + 1L
    if (!is.na(events)) { r$events_min <- min(r$events_min, events, na.rm = TRUE); r$events_max <- max(r$events_max, events, na.rm = TRUE) }
    e[[key]] <- r
  }
  .reg_obj <- function(fun, r) tryCatch({
    if (fun %in% c("glm", "lm")) .reg_add(fun, attr(terms(r), "term.labels"), nobs(r), if (!is.null(r$y) && all(r$y %in% 0:1)) sum(r$y) else NA)
    else if (fun == "glm.fit") .reg_add(fun, names(r$coefficients), length(r$y), if (all(r$y %in% 0:1)) sum(r$y) else NA)
    else if (fun == "lrm") .reg_add(fun, attr(terms(r), "term.labels"), unname(r$stats["Obs"]), if (!is.null(r$freq)) unname(r$freq[length(r$freq)]) else NA)
    else if (fun == "coxph") .reg_add(fun, attr(terms(r), "term.labels"), r$n, r$nevent)
    else if (fun == "crr") .reg_add(fun, names(r$coef), r$n, NA)
  }, error = function(e) NULL)
  # stats 的函数：命名空间内部调用（如 glm 调 glm.fit）和顶层调用（package:stats 导出）是两份绑定，两处都要替换
  for (fn in c("glm", "glm.fit", "lm")) {
    suppressMessages(trace(fn, exit = bquote(.reg_obj(.(fn), returnValue())), print = FALSE, where = asNamespace("stats")))
    tr <- get(fn, envir = asNamespace("stats"))
    pe <- as.environment("package:stats"); unlockBinding(fn, pe); assign(fn, tr, envir = pe); lockBinding(fn, pe)
  }
  for (pk in list(c("rms", "lrm"), c("survival", "coxph"), c("cmprsk", "crr"))) local({
    p <- pk[1]; f <- pk[2]
    hook <- function(...) suppressMessages(trace(f, exit = bquote(.reg_obj(.(f), returnValue())), print = FALSE, where = asNamespace(p)))
    if (isNamespaceLoaded(p)) hook() else setHook(packageEvent(p, "onLoad"), hook)
  })
  reg.finalizer(get(".model_reg", envir = .GlobalEnv), function(e) {
    L <- as.list(e); if (!length(L)) return(invisible())
    d <- data.table::rbindlist(lapply(L, data.table::as.data.table))
    d[, script := basename(.script_name)]
    data.table::fwrite(d, Sys.getenv("MODEL_LOG"), append = file.exists(Sys.getenv("MODEL_LOG")))
  }, onexit = TRUE)
}

# 作图开关：默认不作图；只有设置环境变量 MAKE_FIGURES=1 时，05、05c、07 才生成 PNG/PDF
# （投稿前审查：全部数值核查通过、用户确认后才作图）
MAKE_FIGURES <- identical(Sys.getenv("MAKE_FIGURES"), "1")

# 报告写入器：同时写到文件和屏幕
SCRIPT_VERSION <- "v8（2026-10-10，投稿前审查）"
open_report <- function(path) {
  con <- file(path, open = "wt", encoding = "UTF-8")
  cat("代码版本：", SCRIPT_VERSION, "\n", sep = "", file = con)
  list(
    w = function(...) { s <- paste0(...); cat(s, "\n", sep = "", file = con); cat(s, "\n", sep = "") },
    close = function() close(con)
  )
}

# 时间解析：自动识别格式，并要求年份落在 2000-2030（防止 "21" 被当成公元 21 年）
# 失败时只报告格式"形状"（数字替换成 9），不泄露真实时间
parse_dt <- function(x, what = "时间") {
  fmts <- c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%dT%H:%M:%OS", "%Y-%m-%d",
            "%m/%d/%y %H:%M:%OS", "%m/%d/%y %H:%M", "%m/%d/%y",
            "%m/%d/%Y %H:%M:%OS", "%m/%d/%Y %H:%M", "%m/%d/%Y")
  s <- head(x[!is.na(x) & x != ""], 3000)
  score <- vapply(fmts, function(f) {
    d <- as.POSIXct(s, format = f, tz = "UTC")
    y <- as.integer(format(d, "%Y"))
    mean(!is.na(d) & y >= 2000 & y <= 2030)
  }, numeric(1))
  if (!length(s) || max(score) < 0.5) {
    shape <- unique(head(gsub("[0-9]", "9", s), 5))
    stop("无法识别 ", what, " 的时间格式。格式形状：", paste(shape, collapse = " ; "),
         "\n请把这段报错发给 Claude。")
  }
  as.POSIXct(x, format = fmts[which.max(score)], tz = "UTC")
}
