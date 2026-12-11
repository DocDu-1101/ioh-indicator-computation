# ============================================================
# U33 第 4 节：检查公开材料中有没有 VitalDB 的逐例信息（只读；只输出计数与文件名，不输出任何 caseid）→ output_safe/U33_vitaldb_caseid_scan.md
#   对象：(1) OSF v3.0 登记附件，即冻结代码包（本机副本 protocol/registration/v3_frozen_analysis_code.zip，先核对 SHA-256 以 c2e036a6 开头）；
#         (2) 本机的公开代码包草稿 C:/mover/public_release_draft/（其中的 zip 解开逐个扫描）；(3) 补充材料 v5 与在线档案 v5（md、docx 及 for_review 中带日期的 docx 副本）
#   标识符：VitalDB 全部 caseid（clinical_data.csv，6,388 个）；匹配同 U31 的标识符扫描：整词（字母数字片段）匹配，反斜杠转义先换成空格
#   指令规则（会大量误中，因为 caseid 是 1–6388 的小整数）：只统计「同一行中有 3 个及以上 caseid」或「含 caseid 列名（整词）」的文件
#   在此之上另分三类（Claude Code 的细分，供判断；规则写在报告中）：
#     A 表头含 caseid：csv/tsv/txt 的第一行，或 md 表格的表头行，有 caseid 这一列 → 视为逐例表
#     B 像 caseid 列表的行：同一行至少 10 个片段，其中至少 80% 是 caseid
#     C 其余命中（数字表格中的小整数、代码中提到 caseid 列名等）→ 不是逐例信息
#   docx 用 pandoc 转成纯文字后逐行扫描；PDF 用 pdftools 取文字；图片等二进制文件不扫描，计数
#   运行：Rscript R/U33_vdb_scan.R
# ============================================================
source("config.R"); suppressPackageStartupMessages(library(pdftools))
CID <- as.character(fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = "caseid")$caseid); stopifnot(length(CID) == 6388, !anyDuplicated(CID))
PANDOC <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools/pandoc.exe"; stopifnot(file.exists(PANDOC))
TXT <- c("r", "md", "txt", "csv", "tsv", "json", "lock", "ps1", "sh", "html", "css", "rprofile", "gitignore", "renvignore", "md5", "")
sha256 <- function(f) { x <- system2("certutil", c("-hashfile", shQuote(normalizePath(f)), "SHA256"), stdout = TRUE); tolower(gsub(" ", "", x[2])) }
read_lines_ascii <- function(f) { b <- readBin(f, "raw", file.size(f)); b[b > as.raw(127) | b == as.raw(0)] <- as.raw(32)   # 非 ASCII 字节换成空格（caseid 与列名只含 ASCII）
  strsplit(rawToChar(b), "\r?\n")[[1]] }
lines_of <- function(f) { ext <- tolower(tools::file_ext(f)); bn <- tolower(basename(f))
  if (ext == "docx") return(system2(PANDOC, c(shQuote(normalizePath(f, winslash = "/")), "-t", "plain", "--wrap=none"), stdout = TRUE))
  if (ext == "pdf") return(unlist(strsplit(pdf_text(f), "\n")))
  if (ext %in% TXT || bn %in% c(".rprofile", ".gitignore", ".renvignore", "license")) return(read_lines_ascii(f))
  NULL }
scan_lines <- function(x) {
  x <- gsub("\\\\(u[0-9a-fA-F]{4}|.)", " ", x, perl = TRUE)
  tk <- regmatches(tolower(x), gregexpr("[a-z0-9]+", tolower(x)))
  ntok <- lengths(tk); ncid <- vapply(tk, function(t) sum(t %in% CID), 0L); nm <- vapply(tk, function(t) "caseid" %in% t, TRUE)
  list(n = length(x), ge3 = sum(ncid >= 3), name = sum(nm), listlike = sum(ntok >= 10 & ncid >= 3 & ncid / pmax(ntok, 1) >= 0.8), x = x, tk = tk) }
hdrA <- function(f, x) { ext <- tolower(tools::file_ext(f)); if (!length(x)) return(FALSE)
  if (ext %in% c("csv", "tsv", "txt")) return(grepl("(^|[,\t;| \"])caseid([,\t;| \"]|$)", tolower(x[1])))
  if (ext == "md") { h <- which(grepl("^\\s*\\|\\s*:?-", x)) - 1L; h <- h[h >= 1]; return(any(grepl("\\|\\s*caseid\\s*\\|", tolower(x[h])))) }
  FALSE }
scan_dir <- function(root, label, files = NULL) {
  if (is.null(files)) files <- list.files(root, recursive = TRUE, all.files = TRUE, full.names = TRUE)
  out <- list(); skipped <- 0L
  one <- function(f, rel) { ext <- tolower(tools::file_ext(f))
    if (ext == "zip") { td <- tempfile("z_"); dir.create(td); utils::unzip(f, exdir = td); for (z in list.files(td, recursive = TRUE, all.files = TRUE, full.names = TRUE)) one(z, paste0(rel, "!/", sub(paste0("^", normalizePath(td, winslash = "/"), "/"), "", normalizePath(z, winslash = "/")))); unlink(td, recursive = TRUE); return(invisible()) }
    x <- lines_of(f); if (is.null(x)) { skipped <<- skipped + 1L; return(invisible()) }
    s <- scan_lines(x)
    out[[length(out) + 1]] <<- data.frame(set = label, file = rel, lines = s$n, ge3 = s$ge3, name = s$name, listlike = s$listlike, headerA = hdrA(f, x), stringsAsFactors = FALSE) }
  for (f in files) one(f, if (is.null(root)) f else sub(paste0("^", normalizePath(root, winslash = "/"), "/?"), "", normalizePath(f, winslash = "/")))
  r <- do.call(rbind, out); attr(r, "skipped") <- skipped; r }
# ---------- 三组对象 ----------
ZIP <- file.path("protocol", "registration", "v3_frozen_analysis_code.zip"); zsha <- sha256(ZIP)
S1 <- scan_dir(NULL, "OSF 冻结代码包（登记附件的本机副本）", ZIP)
DRAFT <- "C:/mover/public_release_draft"; S2 <- scan_dir(DRAFT, "公开代码包草稿")
MS <- c(file.path("manuscript", c("supplement_v5.md", "online_archive_v5.md", "supplement_v5.docx", "online_archive_v5.docx")),
        file.path("manuscript", "for_review", c("supplement_v5_20261024.docx", "online_archive_v5_20261024.docx")))
S3 <- scan_dir(NULL, "补充材料 v5 与在线档案 v5", MS[file.exists(MS)])
ALL <- rbind(S1, S2, S3); ALL$hit <- ALL$ge3 > 0 | ALL$name > 0
ALL$cls <- ifelse(ALL$headerA, "A 表头含 caseid（逐例表）", ifelse(ALL$listlike > 0, "B 有像 caseid 列表的行", ifelse(ALL$hit, "C 其余命中（不是逐例信息）", "")))
# ---------- 报告 ----------
fn <- function(v) format(v, big.mark = ",", trim = TRUE)
SETS <- unique(ALL$set); sk <- c(attr(S1, "skipped"), attr(S2, "skipped"), attr(S3, "skipped")); names(sk) <- SETS
L <- c("# U33 第 4 节：公开材料中的 VitalDB 逐例信息检查", "", sprintf("生成时间：%s。脚本 `R/U33_vdb_scan.R`。只输出计数与文件名，不输出任何 caseid。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  "## 方法", "",
  sprintf("- 标识符：VitalDB 全部 caseid（本机 `clinical_data.csv`，%s 个），整词匹配，规则同 U31 的标识符扫描。", fn(length(CID))),
  "- 指令规则：只统计「同一行中有 3 个及以上 caseid」或「含 caseid 列名」的文件。caseid 是 1–6388 的小整数，任何数字表格、版本号、日期都会大量误中，所以这一规则本身不能区分逐例信息与汇总数字。",
  "- 在此之上分三类：",
  "  - **A 表头含 caseid**：csv/tsv/txt 的第一行，或 md 表格的表头行，有 caseid 这一列，视为逐例表。",
  "  - **B 像 caseid 列表**：同一行至少 10 个片段，其中至少 80% 是 caseid。",
  "  - **C 其余命中**：数字表格中的小整数、代码与说明中提到 caseid 这个列名等，不是逐例信息。",
  "- docx 先用 pandoc 转成纯文字；PDF 取文字；zip 解开后逐个文件扫描；图片等二进制文件不扫描（下表单独计数）。",
  sprintf("- OSF 冻结代码包：本机副本 `%s` 的 SHA-256 为 `%s`，%s。", ZIP, zsha, if (startsWith(zsha, "c2e036a6")) "以 c2e036a6 开头，与登记附件一致" else "**与登记附件的 c2e036a6… 不同**"), "",
  "## 结果", "",
  "| 对象 | 扫描的文件 | 未扫描的二进制文件 | 符合指令规则的文件 | 其中 A | 其中 B | 其中 C |", "|---|---|---|---|---|---|---|",
  vapply(SETS, function(s) { d <- ALL[ALL$set == s, ]; sprintf("| %s | %s | %s | %d | %d | %d | %d |", s, fn(nrow(d)), fn(sk[[s]]), sum(d$hit), sum(grepl("^A", d$cls)), sum(grepl("^B", d$cls)), sum(grepl("^C", d$cls))) }, ""), "",
  "符合指令规则的文件（文件名、行数、≥3 个 caseid 的行数、含 caseid 列名的行数、像列表的行数、分类）：", "",
  "| 对象 | 文件 | 行数 | ≥3 个 caseid 的行 | 含 caseid 列名的行 | 像列表的行 | 分类 |", "|---|---|---|---|---|---|---|",
  { h <- ALL[ALL$hit, ]; if (nrow(h)) sprintf("| %s | `%s` | %s | %s | %s | %s | %s |", h$set, h$file, fn(h$lines), fn(h$ge3), fn(h$name), fn(h$listlike), h$cls) else "| （没有） | | | | | | |" }, "",
  "**局限：**",
  "- 只能找到以字母数字片段出现的 caseid。图片中的文字、以别的编号出现的病例（例如重新编号后的序号），都查不到。",
  "- A、B 两类是 Claude Code 为了区分而加的规则。C 类的判断依据是：这些文件是代码或汇总表格，命中来自小整数或列名。")
writeLines(L, file.path("output_safe", "U33_vitaldb_caseid_scan.md"), useBytes = TRUE)
write.csv(ALL[ALL$hit, c("set", "file", "lines", "ge3", "name", "listlike", "headerA", "cls")], file.path("output_safe", "U33_vitaldb_caseid_scan_files.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat(sprintf("%s: files %d, hits %d, A %d, B %d\n", SETS, vapply(SETS, function(s) sum(ALL$set == s), 0L), vapply(SETS, function(s) sum(ALL$set == s & ALL$hit), 0L),
            vapply(SETS, function(s) sum(ALL$set == s & grepl("^A", ALL$cls)), 0L), vapply(SETS, function(s) sum(ALL$set == s & grepl("^B", ALL$cls)), 0L)), sep = "")
