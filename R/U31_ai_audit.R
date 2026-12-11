# ============================================================
# U31 第二部分：AI 使用的事实核查（只读）→ output_safe/U31_ai_use_audit.md
#   1. 标识符扫描：本项目在本机的 Claude Code 会话记录（用户目录 .claude/projects/<本项目>/ 下的全部 *.jsonl；同一文件夹中的其他文本文件另列），以及 output_safe/、manuscript/ 两个文件夹
#      标识符的来源与 U25c 公开代码包的核对相同（R/U25c_release_scan.R）：MOVER patient_information 的 LOG_ID 与 MRN 全部取值（小写）；不用 EPIC_MRN_PAT_ID.csv
#      匹配：完整词匹配，即字母数字片段 [a-z0-9]+ 与取值完全相同（同 U25c）；长度少于 6 个字符的取值不参加比较
#        会话记录是 JSON 文本，换行等写成反斜杠转义（\n、\u…），会与后面的数字连成一个片段；所以切分前先把反斜杠转义换成空格（对其他文件同样处理，不影响结果）
#        docx 解压后扫描其中的 XML 文字；PDF 用 pdftools 取文字；图片（PNG 等）无法扫描，单独计数
#      输出：每个文件的命中次数与总数；不输出任何取值，也不输出命中位置附近的文字；命中的文件不打开、不删除、不修改（只计数）
#   2. VitalDB 数据来源：代码中实际用来取得数据的地址（文件:行），只读代码；许可文本只读首行
#   3. 技术上的访问限制：Claude Code 的权限设置、.renvignore、.gitignore 中与数据有关的条目、真实结局的守护机制（只写怎样工作；口令取值一律打码）
#   运行：Rscript R/U31_ai_audit.R
# ============================================================
source("config.R")
suppressPackageStartupMessages(library(pdftools))
OUTF <- file.path("output_safe", "U31_ai_use_audit.md")
# ---------- 1. 标识符 ----------
IDS <- local({ d <- fread(find_file("patient_information"), select = c("LOG_ID", "MRN"), colClasses = "character", showProgress = FALSE)
  v <- unique(tolower(c(d$LOG_ID, d$MRN))); v <- v[!is.na(v) & nzchar(v)]; v[nchar(v) >= 6] })
n_ids <- length(IDS)
hits_in <- function(x) { x <- gsub("\\\\(u[0-9a-fA-F]{4}|.)", " ", x, perl = TRUE)   # 反斜杠转义 → 空格
  tk <- unlist(regmatches(tolower(x), gregexpr("[a-z0-9]+", tolower(x)))); sum(tk %in% IDS) }
# 文本文件按字节读（标识符只含 ASCII 字母数字，与文件编码无关；按行读取时，非 UTF-8 字节会使 readLines 提前停止，漏扫后面的内容）：
#   反斜杠与其后的一个字符（\u 转义另加 4 位十六进制）换成空格，其余非字母数字的字节换成空格，再切成片段比较；块与块之间不切断片段
is_al <- function(b) (b >= as.raw(48) & b <= as.raw(57)) | (b >= as.raw(65) & b <= as.raw(90)) | (b >= as.raw(97) & b <= as.raw(122))
hits_raw <- function(b) { if (!length(b)) return(0)
  bs <- which(b == as.raw(92)); if (length(bs)) { u <- bs[bs < length(b) & b[pmin(bs + 1L, length(b))] == as.raw(117)]
    k <- unique(c(bs, bs + 1L, unlist(lapply(u, function(i) i + 2:5)))); b[k[k <= length(b)]] <- as.raw(32) }
  b[!is_al(b)] <- as.raw(32); tk <- strsplit(tolower(rawToChar(b)), " +")[[1]]; sum(tk %in% IDS) }
count_text <- function(f, gz = FALSE) {                                                    # 逐块读，只数命中次数（不保留任何片段）
  con <- if (gz) gzfile(f, "rb") else file(f, "rb"); on.exit(close(con)); n <- 0; lines <- 0; carry <- raw(0)
  repeat { b <- readBin(con, "raw", 8e6); if (!length(b)) break; lines <- lines + sum(b == as.raw(10)); b <- c(carry, b)
    cut <- max(c(0L, which(!is_al(b)))); if (cut > 0L && b[cut] == as.raw(92)) cut <- cut - 1L   # 块末尾的反斜杠留到下一块，保证转义完整
    carry <- if (cut < length(b)) b[(cut + 1L):length(b)] else raw(0); n <- n + hits_raw(b[seq_len(cut)]) }
  c(hits = n + hits_raw(carry), lines = lines) }
count_file <- function(f) { ext <- tolower(tools::file_ext(f))
  if (ext %in% c("docx", "xlsx", "pptx")) { td <- tempfile("ox_"); dir.create(td); on.exit(unlink(td, recursive = TRUE))
    utils::unzip(f, exdir = td); xs <- list.files(td, "[.]xml$", recursive = TRUE, full.names = TRUE)
    r <- vapply(xs, function(z) count_text(z), c(hits = 0, lines = 0)); return(c(hits = sum(r["hits", ]), lines = sum(r["lines", ]))) }
  if (ext == "pdf") { x <- unlist(strsplit(pdf_text(f), "\n")); return(c(hits = hits_in(x), lines = length(x))) }
  if (ext == "rds") return(count_text(f, gz = TRUE))                            # R 对象：解压后按字节扫描（字符串以原文存放；以数值存放的编号扫描不到）
  count_text(f) }
TXT_EXT <- c("jsonl", "json", "md", "txt", "csv", "tsv", "html", "r", "log", "ps1", "sh", "tex", "bib", "docx", "xlsx", "pptx", "pdf", "err", "done", "status", "diff", "py", "rds")
IMG_EXT <- c("png", "jpg", "jpeg", "gif", "svg", "tif", "tiff", "emf", "wmf")
proj_root <- file.path(Sys.getenv("USERPROFILE"), ".claude", "projects"); proj_sessions <- file.path(proj_root, "C--mover-mover-gi-project")
ALLSES <- list.files(proj_sessions, recursive = TRUE, full.names = TRUE)
SES_P <- ALLSES[tolower(tools::file_ext(ALLSES)) == "jsonl"]; SES_OTHER <- setdiff(ALLSES[tolower(tools::file_ext(ALLSES)) %in% TXT_EXT], SES_P)
# 其他文件夹（例如从用户目录启动的会话）中提到本项目路径（mover_gi_project）的 jsonl 也算本项目的会话记录
mentions <- function(f) { con <- file(f, "rb"); on.exit(close(con)); tail <- raw(0)
  repeat { b <- readBin(con, "raw", 8e6); if (!length(b)) return(FALSE); b <- c(tail, b); if (length(grepRaw("mover_gi_project", b, fixed = TRUE))) return(TRUE); tail <- b[max(1, length(b) - 31):length(b)] } }
OTHJ <- setdiff(list.files(proj_root, "[.]jsonl$", recursive = TRUE, full.names = TRUE), list.files(proj_sessions, "[.]jsonl$", recursive = TRUE, full.names = TRUE))
OTHJ_m <- if (length(OTHJ)) OTHJ[vapply(OTHJ, mentions, TRUE)] else character()
SES <- c(SES_P, OTHJ_m)
mt <- file.info(SES)$mtime
in_dir <- function(d) list.files(d, recursive = TRUE, full.names = TRUE)
OSa <- in_dir("output_safe"); MSa <- in_dir("manuscript")
pick <- function(f) f[tolower(tools::file_ext(f)) %in% TXT_EXT]
n_img <- function(f) sum(tolower(tools::file_ext(f)) %in% IMG_EXT)
n_oth <- function(f) sum(!(tolower(tools::file_ext(f)) %in% c(TXT_EXT, IMG_EXT)))
scan_set <- function(files, label, rel) { if (!length(files)) return(data.frame(set = label, file = character(), hits = numeric(), lines = numeric()))
  r <- vapply(files, count_file, c(hits = 0, lines = 0)); data.frame(set = label, file = rel(files), hits = r["hits", ], lines = r["lines", ], stringsAsFactors = FALSE, row.names = NULL) }
rel_ses <- function(f) sub(paste0("^", normalizePath(proj_root, winslash = "/"), "/?"), "<.claude/projects>/", normalizePath(f, winslash = "/"))
S1 <- scan_set(SES, "会话记录（jsonl）", rel_ses); S1b <- scan_set(SES_OTHER, "会话目录中的其他文本文件", rel_ses)
S2 <- scan_set(pick(OSa), "output_safe", function(f) f); S3 <- scan_set(pick(MSa), "manuscript", function(f) f)
ALL <- rbind(S1, S1b, S2, S3)
# ---------- 2. VitalDB 的数据来源（只读代码） ----------
code <- system2("git", c("ls-files", "*.R", "*.sh", "*.py", "*.ps1"), stdout = TRUE); code <- code[!grepl("^renv/", code) & code != "R/U31_ai_audit.R"]                  # 本脚本自身含查找用的正则，不算
pat <- "https?://[^\"' )]*(physionet|vitaldb)[^\"' )]*"
SRC <- do.call(rbind, lapply(code, function(f) { x <- readLines(f, encoding = "UTF-8", warn = FALSE); h <- grep(pat, x, perl = TRUE, ignore.case = TRUE)
  h <- h[!grepl("^\\s*#", x[h])]; if (!length(h)) return(NULL)                     # 注释行不算「实际使用」
  data.frame(file = f, line = h, url = vapply(h, function(i) regmatches(x[i], regexpr(pat, x[i], perl = TRUE, ignore.case = TRUE)), ""),
             how = vapply(h, function(i) if (grepl("download.file", x[i])) "download.file" else if (grepl("curlGetHeaders", x[i])) "curlGetHeaders（只取响应头）" else if (grepl("curl ", x[i])) "curl" else if (grepl("<-", x[i])) "地址变量（供 download.file 使用）" else "其他", ""),
             stringsAsFactors = FALSE) }))
lib_hits <- unlist(lapply(code, function(f) { x <- readLines(f, encoding = "UTF-8", warn = FALSE); h <- grep("library\\(vitaldb\\)|import vitaldb|vitaldb::|require\\(vitaldb\\)", x); if (length(h)) sprintf("%s:%d", f, h) }))
lic <- file.path(VITALDB_DIR, "LICENSE.txt"); lic1 <- if (file.exists(lic)) trimws(readLines(lic, n = 1L, warn = FALSE)) else "（文件不存在）"
# ---------- 3. 访问限制 ----------
mask <- function(x) gsub("YES_AFTER_OSF[A-Za-z0-9_]*", "***（口令，已打码）", x)
rdj <- function(f) if (file.exists(f)) readLines(f, warn = FALSE, encoding = "UTF-8") else character()
cs <- paste(rdj(file.path(".claude", "settings.json")), collapse = "\n")
deny <- regmatches(cs, gregexpr("\"[A-Za-z]+\\([^\"]*\\)\"", cs))[[1]]
csl <- paste(rdj(file.path(".claude", "settings.local.json")), collapse = "\n"); n_allow <- length(regmatches(csl, gregexpr("\"(PowerShell|Bash|Read|Edit|Write)\\(", csl))[[1]])
us <- rdj(file.path(Sys.getenv("USERPROFILE"), ".claude", "settings.json")); us_perm <- any(grepl("\"permissions\"", us))
gi <- rdj(".gitignore"); ri <- rdj(".renvignore")
data_pat <- "derived_local|vitaldb_local|output_safe|u28_masked|MOVER|EPIC|csv|parquet|tsv|txt|gz|zip|rds|RData|manuscript|bundle|backup"
gi_d <- gi[grepl(data_pat, gi, ignore.case = TRUE) & !grepl("^#", gi) & nzchar(gi)]; ri_d <- ri[!grepl("^#", ri) & nzchar(ri)]
g28 <- readLines("R/U28_data.R", encoding = "UTF-8", warn = FALSE); g28_lines <- grep("u28_mode <- function|U_REAL_OUTCOME|U28_MASKED", g28)
g10 <- if (file.exists("U10_outcome_guard.R")) readLines("U10_outcome_guard.R", encoding = "UTF-8", warn = FALSE) else character()
# ---------- 报告 ----------
fn <- function(v) format(v, big.mark = ",", trim = TRUE, scientific = FALSE)
sumrow <- function(s) { d <- ALL[ALL$set == s, ]; sprintf("| %s | %s | %s | %s | %d |", s, fn(nrow(d)), fn(sum(d$lines)), fn(sum(d$hits)), sum(d$hits > 0)) }
SETS <- c("会话记录（jsonl）", "会话目录中的其他文本文件", "output_safe", "manuscript")
tot_hits <- sum(ALL$hits)
L <- c("# U31 第二部分：AI 使用的事实核查（只读）", "",
  sprintf("生成时间：%s。脚本 `R/U31_ai_audit.R`。只输出计数与代码位置，不输出任何标识符取值或命中位置附近的文字。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  "## 1. 标识符扫描", "",
  sprintf("- **标识符：** MOVER `patient_information` 的 LOG_ID 与 MRN 的全部取值（与 U25c 公开代码包的核对相同；不使用 EPIC_MRN_PAT_ID.csv）中，长度不少于 6 个字符的 %s 个取值。", fn(n_ids)),
  "- **匹配：** 完整词匹配，即字母数字片段与取值完全相同（不区分大小写）。文本文件按字节读取（标识符只含 ASCII 字母数字，与文件编码无关；按行读取遇到非 UTF-8 字节会提前停止）。会话记录是 JSON 文本，切分之前先把反斜杠转义（如 `\\n`）换成空格，以免转义字母与后面的数字连成一个片段。docx 扫描其中的 XML 文字，PDF 扫描提取出的文字。",
  sprintf("- **会话记录：** 共 %d 个 jsonl 文件，最早修改时间 %s，最晚修改时间 %s（含正在进行的本次会话）。",
          length(SES), format(min(mt), "%Y-%m-%d %H:%M"), format(max(mt), "%Y-%m-%d %H:%M")),
  sprintf("  - 用户目录 `.claude/projects/` 下本项目的文件夹中 %d 个（含子文件夹）；", length(SES_P)),
  sprintf("  - 另有 %d 个在其他文件夹中（例如从用户目录启动的会话），内容提到本项目路径 `mover_gi_project`，也算作本项目的会话记录；`.claude/projects/` 下其余 %d 个 jsonl 没有提到本项目，不扫描。", length(OTHJ_m), length(OTHJ) - length(OTHJ_m)),
  sprintf("  - 本项目文件夹中另有 %d 个其他文本文件（如保存下来的工具输出、记忆文件），一并扫描，单独列出。", length(SES_OTHER)),
  sprintf("- **另扫描：** output_safe/（%d 个可扫描文件；另有 %d 个图片、%d 个其他文件未扫描）与 manuscript/（%d 个可扫描文件；另有 %d 个图片、%d 个其他文件未扫描）。这两个文件夹中的文件曾交给云端（claude.ai 与外部审阅工具）。",
          length(pick(OSa)), n_img(OSa), n_oth(OSa), length(pick(MSa)), n_img(MSa), n_oth(MSa)), "",
  "| 范围 | 文件数 | 总行数 | 命中次数合计 | 有命中的文件数 |", "|---|---|---|---|---|", vapply(SETS, sumrow, ""), "",
  if (any(ALL$hits > 0)) c("**有命中的文件**（只列文件名与次数；文件未打开、未删除、未修改；已记入 `manuscript/v4_input/U31_待决定.md`）：", "", "| 范围 | 文件 | 命中次数 |", "|---|---|---|",
                           sprintf("| %s | `%s` | %s |", ALL$set[ALL$hits > 0], ALL$file[ALL$hits > 0], fn(ALL$hits[ALL$hits > 0]))) else "**没有任何文件命中。**", "",
  "每个会话记录文件（jsonl）的命中次数：", "", "| 文件 | 行数 | 命中次数 |", "|---|---|---|", sprintf("| `%s` | %s | %s |", S1$file, fn(S1$lines), fn(S1$hits)), "",
  "**局限：**",
  "- 这项扫描只能说明这些文件中有没有与 LOG_ID、MRN 取值完全相同的片段；不能证明没有出现过其他逐行数值（例如血压值、日期、年龄）。",
  "- 图片（例如截图）中的文字没有扫描。",
  "- output_safe/ 中的 .rds（R 对象）解压后按字节扫描：以字符串存放的编号能查到，以数值存放的编号查不到。",
  "- 扫描范围不包括已删除的会话、其他电脑上的记录，以及云端（claude.ai、外部审阅工具）一侧保存的副本。", "",
  "## 2. VitalDB 的数据来源（只读代码）", "",
  "代码中实际用来取得 VitalDB 数据的地址（不含注释行）：", "",
  "| 文件:行 | 地址 | 方式 |", "|---|---|---|", if (!is.null(SRC)) sprintf("| `%s:%d` | `%s` | %s |", SRC$file, SRC$line, SRC$url, SRC$how) else "| （没有） | | |", "",
  sprintf("- VitalDB 的 R 或 Python 程序库：%s。", if (length(lib_hits)) paste(lib_hits, collapse = "、") else "代码中没有使用（数据用 download.file 或 curl 直接下载）"),
  sprintf("- 随临床表一起下载的许可文件 `LICENSE.txt` 的首行：%s。", lic1),
  "- **判断：** 两份条款各管一部分。",
  "  - 临床与化验表（`clinical_data.csv` 等）来自 PhysioNet 1.0.0 版，适用 CC BY 4.0（与下载的许可文件一致）。",
  "  - 血压信号（ART_MBP、NIBP_MBP 等通道）是从 VitalDB 开放 API（`api.vitaldb.net`）逐条下载的，不是 PhysioNet 的文件，适用 vitaldb.net 的数据使用条款。",
  "  - 稿件的数据可得性声明目前只写了「VitalDB is available from PhysioNet」，与实际来源不完全一致（已记入待决定）。", "",
  "## 3. 技术上的访问限制", "",
  sprintf("- **Claude Code 的权限设置**（本项目 `.claude/settings.json` 的 deny 规则）：%s。这些规则只针对 Claude Code 的 Read 工具；对 shell 命令（Bash、PowerShell）没有写成规则。", paste(gsub("\"", "`", deny), collapse = "、")),
  sprintf("- `.claude/settings.local.json`：%d 条一次性的 allow 规则，都是删除冒烟测试目录的命令，没有放宽数据读取。用户目录的 `.claude/settings.json`：%s。", n_allow, if (us_perm) "有 permissions 设置" else "没有权限规则"),
  "- **会话中的工作规则**（CLAUDE.md「数据安全铁律」，不是技术限制）：",
  "  - 不对原始 csv 与 derived_local/ 下的文件使用读取命令，不打印数据行；",
  "  - 只看汇总报告、脚本、列名、行数等元数据。",
  "  - 运行时另有命令级的权限确认：本次会话中，对 derived_local 使用 head、cat、ls，以及对 output_safe 的 CSV 使用 grep，都被拒绝过。",
  "  - 分析脚本本身由 Claude Code 在本机运行，会在本机内存中处理逐行数据；写到 output_safe/ 的只有汇总。",
  sprintf("- **`.gitignore` 中与数据有关的条目：** %s。", paste(sprintf("`%s`", gi_d), collapse = "、")),
  sprintf("- **`.renvignore` 中的条目：** %s。", paste(sprintf("`%s`", ri_d), collapse = "、")),
  "- **真实结局的守护机制**（只写怎样工作）：",
  sprintf("  - `R/U28_data.R` 的 `u28_mode()`（第 %s 行）。读取结局的分析脚本（模块 C1、L，以及之后用到结局的事后分析）在读取任何数据之前检查运行模式，只在两种情况下继续，否则停止：", paste(g28_lines, collapse = "、")),
  "    - 真实模式：在运行命令的进程中设置了真实模式，并设置了口令（口令取值已打码：***）；",
  "    - 遮蔽模式：结局在病人之间整体打乱，输出目录限于 u28_masked/。",
  "  - 口令在运行命令的进程中设置（例如 `R/U29_real.sh` 在它启动的进程中设置），不写入配置文件（`.Renviron`、`.Rprofile`、`config.R`）。",
  sprintf("  - 口令取值本身写在守护代码中（`u28_mode()` 用它作比较），也出现在运行脚本、测试、实施说明与登记的方案中：%s。按 U25d 的决定列为「已知、允许」，因为它是流程开关，不是密钥。",
          local({ x <- if (file.exists(file.path("output_safe", "U29d_release_scan.md"))) readLines(file.path("output_safe", "U29d_release_scan.md"), encoding = "UTF-8", warn = FALSE) else character()
            m <- regmatches(x, regexpr("^- 口令取值（[0-9]+ 个）", x)); if (length(m)) sprintf("上一次公开代码包扫描（`output_safe/U29d_release_scan.md`，`R/U25c_release_scan.R`）在 %s 个候选文件中找到", gsub("[^0-9]", "", m[1])) else "上一次公开代码包扫描的报告不存在" })),
  if (length(g10)) "  - 较早阶段的 `U10_outcome_guard.R` （方案 v2 的模块 E）用同样的思路：只允许结局置换、模拟，或设置了口令的真实模式。" else NULL, "",
  "## 4. 事实陈述（英文，供稿件 AI 声明使用）", "",
  paste0("Analysis code was written and run with Claude (Anthropic) through Claude Code on the author's computer; the scripts processed the data locally and wrote only aggregate outputs to the folder that was inspected. ",
         "The project's Claude Code settings denied the tool's file-reading function access to CSV, Parquet and tar.gz files and to the derived-data folder; shell commands were governed by working rules (no display of row-level records) and per-command permission prompts rather than by a configured rule. ",
         sprintf("A scripted whole-word search of the %d Claude Code session records of this project, and of the text, Word, PDF and R data files in the two folders shared with cloud tools, for the %s MOVER case and patient identifier values of at least six characters found %s. ",
                 length(SES), fn(n_ids), if (tot_hits == 0) "no match" else sprintf("%s matches (in %d files)", fn(tot_hits), sum(ALL$hits > 0))),
         "This search cannot show that no other row-level values (such as blood-pressure readings or dates) were displayed, and it did not cover images. ",
         "VitalDB clinical tables were obtained from PhysioNet (version 1.0.0, CC BY 4.0) and blood-pressure tracks from the VitalDB open API (api.vitaldb.net)."))
writeLines(mask(L), OUTF, useBytes = TRUE)
cat(sprintf("jsonl %d; other %d; hits: jsonl %s, other %s, output_safe %s, manuscript %s\n", length(SES), length(SES_OTHER), fn(sum(S1$hits)), fn(sum(S1b$hits)), fn(sum(S2$hits)), fn(sum(S3$hits))))
