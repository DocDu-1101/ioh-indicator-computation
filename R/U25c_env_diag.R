# ============================================================
# U25c 第 6 项：环境诊断（只读；不重装、不修改任何包或设置）→ output_safe/U25c_env_diag.md、output_safe/U25c_env_diag_runs.txt
#   1. logistf、data.table、arrow、ggplot2 各在新进程中载入 30 次（项目目录、renv 照常启动、不加任何环境变量），记录退出码、耗时与错误类型；
#      每次启动前记下同时在运行的 R 进程数（Rscript.exe、R.exe、Rterm.exe、rsession.exe）
#   2. renv 包库的完整性：每个包用 tools::checkMD5sums 对照包内 MD5 文件（只读）；包内 data/*.rda 用 tools::checkRdaFiles
#   3. 包库的位置与链接（renv 缓存的目录链接）、Windows Defender 实时保护的状态（只读查询）
#   运行：Rscript --vanilla R/U25c_env_diag.R（主进程只用 base R；子进程照常启动 renv）
# ============================================================
RS <- file.path(R.home("bin"), "Rscript.exe"); PKGS <- c("logistf", "data.table", "arrow", "ggplot2"); N <- 30L
LIB <- "C:/mover/mover_gi_project/renv/library/windows/R-4.6/x86_64-w64-mingw32"
nproc <- function() { x <- suppressWarnings(system2("tasklist", c("/FO", "CSV", "/NH"), stdout = TRUE, stderr = FALSE))
  sum(grepl('^"(Rscript|R|Rterm|rsession)\\.exe"', x, ignore.case = TRUE)) }
classify <- function(out, st) { o <- paste(out, collapse = "\n")
  if (grepl("^OK$", trimws(tail(out, 1))) && st == 0) return("成功")
  if (!nzchar(trimws(o))) return(sprintf("无输出即退出（退出码 %s）", st))
  for (p in c("locked binding", "lazy-load database", "R_decompress", "libdeflate", "file\\.info", "recursive default argument", "promise already under evaluation", "cannot open compressed file", "segfault|access violation"))
    if (grepl(p, o, ignore.case = TRUE)) return(sub("\\\\", "", p))
  "其他错误" }
RUNS <- list(); t_all <- Sys.time()
for (k in seq_len(N)) for (p in PKGS) {                                                   # 四个包交替进行，避免同一个包连续载入
  np <- nproc(); t0 <- Sys.time()
  out <- suppressWarnings(system2(RS, c("-e", shQuote(sprintf("suppressPackageStartupMessages(library(%s)); cat('OK')", p))), stdout = TRUE, stderr = TRUE))
  st <- attr(out, "status"); if (is.null(st)) st <- 0L
  RUNS[[length(RUNS) + 1]] <- data.frame(k = k, pkg = p, other_R = np - 1L, sec = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), status = st, type = classify(out, st),
                                         msg = substr(gsub("[\r\n]+", " ", paste(grep("Error|error|错误", out, value = TRUE), collapse = " ")), 1, 200), stringsAsFactors = FALSE) }
R <- do.call(rbind, RUNS)
write.table(R, file.path("output_safe", "U25c_env_diag_runs.txt"), sep = "\t", row.names = FALSE, quote = FALSE, fileEncoding = "UTF-8")
# ---------- 包库完整性 ----------
pk <- list.files(LIB, full.names = TRUE); pk <- pk[file.exists(file.path(pk, "DESCRIPTION"))]
md <- vapply(pk, function(d) { if (!file.exists(file.path(d, "MD5"))) return(NA); isTRUE(suppressWarnings(tools::checkMD5sums(basename(d), d))) }, NA)
rda <- unlist(lapply(pk, function(d) list.files(file.path(d, "data"), "\\.(rda|RData)$", full.names = TRUE, ignore.case = TRUE)))
rdc <- if (length(rda)) tools::checkRdaFiles(rda) else NULL
rda_bad <- if (!is.null(rdc)) sum(is.na(rdc$compress) | rdc$size <= 0) else 0L
lnk <- suppressWarnings(system2("cmd", c("/c", "dir", "/AL", shQuote(gsub("/", "\\\\", LIB))), stdout = TRUE, stderr = FALSE)); n_link <- sum(grepl("<JUNCTION>|<SYMLINKD>", lnk))
tgt <- unique(sub("^.*\\[(.*)\\][[:space:]]*$", "\\1", grep("<JUNCTION>|<SYMLINKD>", lnk, value = TRUE))); tgt_root <- unique(dirname(dirname(dirname(tgt))))
mp <- suppressWarnings(system2("powershell", c("-NoProfile", "-Command", shQuote("Get-MpComputerStatus | Select-Object AMRunningMode,RealTimeProtectionEnabled,OnAccessProtectionEnabled,IoavProtectionEnabled | Format-List")), stdout = TRUE, stderr = TRUE))
# ---------- 报告 ----------
tab <- do.call(rbind, lapply(PKGS, function(p) { r <- R[R$pkg == p, ]; data.frame(pkg = p, n = nrow(r), ok = sum(r$type == "成功"), fail = sum(r$type != "成功"),
  types = { t <- table(r$type[r$type != "成功"]); if (length(t)) paste(sprintf("%s %d", names(t), t), collapse = "；") else "—" }, sec = sprintf("%.1f（%.1f–%.1f）", median(r$sec), min(r$sec), max(r$sec)), stringsAsFactors = FALSE) }))
L <- c("# U25c 第 6 项：环境诊断（只读）", "",
  sprintf("生成时间：%s；载入试验共 %d 次，用时 %.0f 分钟。脚本 `R/U25c_env_diag.R`；没有重装或修改任何包与设置。", format(Sys.time(), "%Y-%m-%d %H:%M"), nrow(R), as.numeric(difftime(Sys.time(), t_all, units = "mins"))), "",
  "## 1. 新进程中载入包（各 30 次，四个包交替）", "", "| 包 | 次数 | 成功 | 失败 | 失败类型 | 每次耗时（秒，中位数与范围） |", "|---|---|---|---|---|---|",
  sprintf("| %s | %d | %d | %d | %s | %s |", tab$pkg, tab$n, tab$ok, tab$fail, tab$types, tab$sec), "",
  sprintf("- 每次启动时同时在运行的其他 R 进程：中位数 %d，范围 %d–%d；有其他 R 进程时的失败率 %s，没有时 %s。", as.integer(median(R$other_R)), min(R$other_R), max(R$other_R),
          if (any(R$other_R > 0)) sprintf("%d / %d", sum(R$type != "成功" & R$other_R > 0), sum(R$other_R > 0)) else "—", if (any(R$other_R == 0)) sprintf("%d / %d", sum(R$type != "成功" & R$other_R == 0), sum(R$other_R == 0)) else "—"),
  sprintf("- 失败的逐次记录（退出码、报错摘要）见 `output_safe/U25c_env_diag_runs.txt`；失败共 %d 次。", sum(R$type != "成功")), "",
  "## 2. 包库完整性（只读）", "",
  sprintf("- 包库：`%s`，共 %d 个包。", LIB, length(pk)),
  sprintf("- `tools::checkMD5sums`（对照包内 MD5 文件）：通过 %d 个，不通过 %d 个%s，没有 MD5 文件 %d 个。", sum(md %in% TRUE), sum(md %in% FALSE),
          if (any(md %in% FALSE)) paste0("（", paste(basename(pk)[md %in% FALSE], collapse = "、"), "）") else "", sum(is.na(md))),
  sprintf("- 包内数据文件（data/*.rda）%d 个，`tools::checkRdaFiles` 显示无法识别压缩格式或大小为 0 的 %d 个。", length(rda), rda_bad),
  sprintf("- 包库中是目录链接（renv 缓存）的包：%d 个；链接指向：%s。即所有使用这个 renv 缓存的 R 进程读的是同一批文件。", n_link, if (length(tgt_root)) paste(head(tgt_root, 3), collapse = "、") else "—"), "",
  "## 3. 杀毒软件（Windows Defender，只读查询）", "", "```", mp, "```", "")
writeLines(L, file.path("output_safe", "U25c_env_diag.md"), useBytes = TRUE)
cat("runs:", nrow(R), "; failures:", sum(R$type != "成功"), "\n")
