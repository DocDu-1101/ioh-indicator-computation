# ============================================================
# U25c 第 5 项：干净环境重现的比对 → output_safe/U25c_repro_check.md
#   克隆：C:\mover\repro_20261024（由 bundle 克隆，仓库外；保留不删）。驱动与日志在克隆的 _repro/ 下（不在主仓库中）
#   第一部分：克隆中 checkout v3-real-r1，按 U29 的顺序运行冻结的 M、M6、C1、L 一次（_repro/run_v3.sh），输出 _repro/v3-real-r1/
#             与主仓库 derived_local/U29_real/run1 的结果文件逐字节比较（只算 MD5，不读出内容）
#   第二部分（克隆中 checkout v4 tag 后运行 Table 1 与 Figure 1–4 的脚本）：若 _repro/v4/ 存在则比较，见脚本后半
#   另记：运行时间与尝试次数（_repro/status.txt）、环境差异（R 版本；克隆所用包库中的包版本与 renv.lock 是否相同）
#   运行：Rscript --vanilla R/U25c_repro_check.R（只用 base R）
# ============================================================
CL <- "C:/mover/repro_20261024"; RP <- file.path(CL, "_repro"); ORIG <- file.path("derived_local", "U29_real", "run1")
BUNDLE <- "C:/mover/backup/mover_gi_project_20261023_2319.bundle"
md5 <- function(f) unname(tools::md5sum(f))
lsf <- function(d) { f <- list.files(d, recursive = TRUE, all.files = TRUE, no.. = TRUE); f[!grepl("^logs/|^[.]done_|/[.]done_", f)] }
L <- c("# U25c 第 5 项：干净环境重现", "", sprintf("生成时间：%s。脚本 `R/U25c_repro_check.R`。只比较文件哈希与汇总信息，不读出任何逐例内容。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
       "## 1. 克隆", "",
       sprintf("- bundle：`%s`，MD5 `%s`（与 `C:/mover/backup/MD5SUMS_20261023_2319.txt` 相同：%s）", BUNDLE, md5(BUNDLE),
               if (any(grepl(md5(BUNDLE), readLines("C:/mover/backup/MD5SUMS_20261023_2319.txt", warn = FALSE), fixed = TRUE))) "是" else "否"),
       sprintf("- 克隆目录：`%s`（仓库外，保留）；第一部分 checkout `v3-real-r1`（%s）", CL, system2("git", c("-C", CL, "rev-parse", "--short", "v3-real-r1^{commit}"), stdout = TRUE)),
       "- 克隆中缺少、由本机补上的配置（都不改仓库中的代码）：",
       "  - `derived_local/` 与 `vitaldb_local/`（中间数据，不进仓库）：在克隆中建目录链接（junction），指向原项目的同名目录，只读取，不复制数据；输出写到克隆的 `_repro/` 下",
       "  - renv 包库（`renv/library` 不进仓库）：只在运行进程中设 `RENV_PATHS_LIBRARY=C:/mover/mover_gi_project/renv/library`，借用本机已有的包库；另设 `RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE`（同 U25b）",
       "  - 口令 `U_REAL_OUTCOME=YES_AFTER_OSF_V3` 与 `U28_MODE=real` 只在驱动脚本的进程中设置", "")
# ---------- 第一部分 ----------
O <- file.path(RP, "v3-real-r1"); fo <- lsf(ORIG); fr <- lsf(O)
cmpA <- data.frame(file = sort(union(fo, fr)), stringsAsFactors = FALSE)
cmpA$in_orig <- cmpA$file %in% fo; cmpA$in_repro <- cmpA$file %in% fr
cmpA$same <- with(cmpA, in_orig & in_repro & mapply(function(f, a, b) if (a && b) md5(file.path(ORIG, f)) == md5(file.path(O, f)) else FALSE, file, in_orig, in_repro))
st <- if (file.exists(file.path(RP, "status.txt"))) readLines(file.path(RP, "status.txt"), encoding = "UTF-8", warn = FALSE) else character()
L <- c(L, "## 2. 第一部分：v3-real-r1 的 C1、M、L", "",
       sprintf("- 原结果文件（`derived_local/U29_real/run1`，不含日志与完成标记）%d 个；重现 %d 个；两边都有且逐字节相同 %d 个；不同 %d 个；只在一边的 %d 个", length(fo), length(fr),
               sum(cmpA$same), sum(cmpA$in_orig & cmpA$in_repro & !cmpA$same), sum(xor(cmpA$in_orig, cmpA$in_repro))),
       sprintf("- 结论：%s", if (length(fo) == 63 && all(cmpA$same)) "**63 个结果文件全部逐字节相同**" else "**不完全相同**（见下表）"), "",
       "运行记录（`_repro/status.txt` 原文；秒为每次尝试的墙钟时间）：", "", "```", st, "```", "",
       "逐个文件：", "", "| 文件 | 原结果 | 重现 | 逐字节相同 |", "|---|---|---|---|",
       sprintf("| `%s` | %s | %s | %s |", cmpA$file, ifelse(cmpA$in_orig, "有", "无"), ifelse(cmpA$in_repro, "有", "无"), ifelse(cmpA$same, "是", "**否**")), "")
# ---------- 第二部分 ----------
V4 <- file.path(RP, "v4")
if (dir.exists(V4)) { src <- file.path(V4, "compare_input.txt"); L <- c(L, "## 3. 第二部分：v4 tag 的 Table 1 与 Figure 1–4", "", if (file.exists(src)) readLines(src, encoding = "UTF-8", warn = FALSE) else "（第二部分的比较结果文件缺失）", "")
} else L <- c(L, "## 3. 第二部分：v4 tag 的 Table 1 与 Figure 1–4", "", "（尚未运行）", "")
# ---------- 环境 ----------
lockf <- file.path(CL, "renv.lock"); lk <- paste(readLines(lockf, warn = FALSE), collapse = "\n")
pk <- regmatches(lk, gregexpr('"Package": "[^"]+",\\s*"Version": "[^"]+"', lk))[[1]]
lock <- data.frame(pkg = sub('^"Package": "([^"]+)".*$', "\\1", pk), ver = sub('^.*"Version": "([^"]+)"$', "\\1", pk), stringsAsFactors = FALSE)
lib <- list.files("C:/mover/mover_gi_project/renv/library/windows/R-4.6/x86_64-w64-mingw32", full.names = TRUE)
lib <- lib[file.exists(file.path(lib, "DESCRIPTION"))]
inst <- data.frame(pkg = basename(lib), ver = vapply(lib, function(p) { d <- read.dcf(file.path(p, "DESCRIPTION"), fields = "Version"); d[1, 1] }, "", USE.NAMES = FALSE), stringsAsFactors = FALSE)
m <- merge(lock, inst, by = "pkg", all = TRUE, suffixes = c("_lock", "_lib"))
diffv <- m[!is.na(m$ver_lock) & !is.na(m$ver_lib) & m$ver_lock != m$ver_lib, ]; only_lib <- m[is.na(m$ver_lock), ]; only_lock <- m[is.na(m$ver_lib), ]
rv <- grep('"Version"', strsplit(regmatches(lk, regexpr('"R": \\{[^}]*\\}', lk)), "\n")[[1]], value = TRUE)
L <- c(L, "## 4. 环境差异", "",
       sprintf("- R：renv.lock 记录 %s；运行用 %s", sub('^.*"Version": "([^"]+)".*$', "\\1", rv[1]), R.version.string),
       sprintf("- renv.lock 中的包 %d 个；所借用包库中的包 %d 个；版本相同 %d 个；版本不同 %d 个%s", nrow(lock), nrow(inst), sum(!is.na(m$ver_lock) & !is.na(m$ver_lib) & m$ver_lock == m$ver_lib), nrow(diffv),
               if (nrow(diffv)) paste0("（", paste(sprintf("%s %s → %s", diffv$pkg, diffv$ver_lock, diffv$ver_lib), collapse = "；"), "）") else ""),
       sprintf("- 包库中有、renv.lock 中没有的包 %d 个：%s", nrow(only_lib), paste(sort(only_lib$pkg), collapse = "、")),
       sprintf("- renv.lock 中有、包库中没有的包 %d 个%s", nrow(only_lock), if (nrow(only_lock)) paste0("：", paste(sort(only_lock$pkg), collapse = "、")) else ""),
       "- 含义：从零 `renv::restore()` 得不到 renv.lock 之外的包；其中 C1 用到 logistf（Firth），读图核对用到 pdftools。公开代码时 renv.lock 需补上这些包（renv.lock 是 R0 跟踪文件，按规则未改；记入待决定）。", "")
writeLines(L, file.path("output_safe", "U25c_repro_check.md"), useBytes = TRUE)
cat(sprintf("part 1: orig %d, repro %d, identical %d\n", length(fo), length(fr), sum(cmpA$same)))
