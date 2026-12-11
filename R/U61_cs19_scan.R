# ============================================================
# U61（R22b 补充 03）：外审包 review_pack_v13_CS19_20261104.zip（Claude 组装）的标识符扫描 → manuscript/for_review/review_pack_v13_CS19_20261104_scan.md
#   1. 解压到 manuscript/_v13_build/CS19_unpacked/（新目录；留着不删）；19 个文件逐个比对 MD5 与字节数，应与 review_pack_v13_CS19_20261104_files.md 的表相同
#   2. 扫描：U45 的规则，即 R/U25c_release_scan.R 的 release_scan（同 R/U49_review_pack.R：docx 取 word/document.xml 的正文文字，存为 .docx.md 扫描；pdf 由 release_scan 取文字；
#      png 是二进制文件，不扫描内容，照实记录）。标识符取值（MOVER patient_information 的 LOG_ID 与 MRN）只在内存中比对；不使用 EPIC_MRN_PAT_ID.csv
#   3. 报告：每个文件的原始字节数、扫描的文字字节数、命中数，合计；有命中时只写文件名、行号与命中类型，不写取值
#   只读；不分析，不读数据（标识符取值除外，只在内存中比对），不上传。运行：Rscript R/U61_cs19_scan.R（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
source("config.R"); source(file.path("R", "U25c_release_scan.R"))
md5 <- function(f) unname(tools::md5sum(f)); rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
FR <- file.path("manuscript", "for_review"); V4 <- file.path("manuscript", "v4_input")
ZP <- file.path(FR, "review_pack_v13_CS19_20261104.zip"); FM <- file.path(FR, "review_pack_v13_CS19_20261104_files.md")
stopifnot(md5(ZP) == "6ada11b7d5e3c54d0ceb6194aa5c73f2", md5(FM) == "ffab1600ed61aa5773764bb5da86f543", md5(file.path(V4, "R22b_补充_03_20261104.md")) == "602a12651936b53cf14a71f002ff36de",
  md5(file.path(V4, "给ClaudeScience的任务_第七批_v13全文审阅_20261104.md")) == "5a9249d276da72a92399c54554ab14da", !any(grepl("EPIC_MRN_PAT_ID", rd(file.path("R", "U25c_release_scan.R")))))
# ---------- 1. 解压与读回 ----------
UD <- file.path("manuscript", "_v13_build", "CS19_unpacked"); ZL <- utils::unzip(ZP, list = TRUE)
if (!dir.exists(UD)) { dir.create(UD); utils::unzip(ZP, exdir = UD) }                                  # 已解压过（同一个 zip）就不再解压，下面照样逐个比对 MD5
FL <- list.files(UD, recursive = TRUE, all.files = TRUE)
tb <- rd(FM); tb <- tb[grepl("^\\| [^|]+ \\| [^|]+ \\| [0-9,]+ \\| [0-9a-f]{32} \\|$", tb)]
T <- data.frame(name = sub("^\\| ([^|]+) \\| .*$", "\\1", tb), bytes = as.numeric(gsub(",", "", sub("^.*\\| ([0-9,]+) \\| [0-9a-f]{32} \\|$", "\\1", tb))), md5 = sub("^.*\\| ([0-9a-f]{32}) \\|$", "\\1", tb), stringsAsFactors = FALSE)
stopifnot(nrow(T) == 19, setequal(T$name, FL))
T$md5_ok <- md5(file.path(UD, T$name)) == T$md5; T$bytes_ok <- file.size(file.path(UD, T$name)) == T$bytes
# ---------- 2. 扫描（同 R/U49_review_pack.R） ----------
SC <- tempfile("u61_scan_"); dir.create(SC)
for (nm in T$name) { f <- file.path(UD, nm); dir.create(dirname(file.path(SC, nm)), recursive = TRUE, showWarnings = FALSE)
  if (grepl("[.]docx$", nm)) { td <- tempfile("docx_"); dir.create(td); utils::unzip(f, files = "word/document.xml", exdir = td)
    x <- paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = "")
    x <- gsub("</w:p>", "\n", x, fixed = TRUE); x <- gsub("<[^>]+>", "", x); x <- gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
    writeLines(strsplit(x, "\n", fixed = TRUE)[[1]], file.path(SC, paste0(nm, ".md")), useBytes = TRUE) }
  else stopifnot(file.copy(f, file.path(SC, nm))) }
S <- release_scan(SC); h <- S$hits
scan_name <- function(nm) if (grepl("[.]docx$", nm)) paste0(nm, ".md") else nm
T$scanned <- vapply(T$name, function(nm) { f <- file.path(SC, scan_name(nm)); if (grepl("[.]pdf$", nm)) sum(nchar(pdftools::pdf_text(f), type = "bytes")) else if (grepl("[.]png$", nm)) 0 else file.size(f) }, 0)
T$hits <- vapply(T$name, function(nm) sum(sub("!/.*$", "", h$file) == scan_name(nm)), 0L)
T$kind <- ifelse(grepl("[.]docx$", T$name), "docx 正文文字", ifelse(grepl("[.]pdf$", T$name), "pdf 文字", ifelse(grepl("[.]png$", T$name), "图片（二进制，未扫描内容）", "文本")))
ok <- all(T$md5_ok) && all(T$bytes_ok) && nrow(h) == 0
L <- c("# 外审包 review_pack_v13_CS19_20261104 的标识符扫描（R/U61_cs19_scan.R 自动生成；只输出计数，不输出任何取值）", "",
  sprintf("生成：%s。zip：`manuscript/for_review/review_pack_v13_CS19_20261104.zip`（MD5 %s，%d 个条目）；文件表 `review_pack_v13_CS19_20261104_files.md`（MD5 %s）。", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(ZP), nrow(ZL), md5(FM)), "",
  sprintf("**结论：%s**", if (nrow(h)) "有命中" else "所有文件都没有命中"), "",
  sprintf("- **解压与读回：** 解压到 `manuscript/_v13_build/CS19_unpacked/`（留着不删）。19 个文件与文件表比对：MD5 相同 %d 个、字节数相同 %d 个。", sum(T$md5_ok), sum(T$bytes_ok)),
  sprintf("- **扫描规则：** U45 的规则（`R/U25c_release_scan.R` 的 release_scan，同 `R/U49_review_pack.R`）：逐行数据、标识符取值、本机绝对路径、密钥口令四类，任何一类命中都算。docx 取正文文字，pdf 取文字。标识符取值 %s 个（MOVER patient_information 的 LOG_ID 与 MRN，小写）只在内存中比对；没有使用 EPIC_MRN_PAT_ID.csv。", format(S$n_ids, big.mark = ",")),
  sprintf("- **不能扫描的：** %d 个 png 图（二进制，图中的文字没有扫描）。它们与已扫描过的外审包 v11b 中的同名文件逐字节相同（文件表的「来源」一栏），本次照实记为未扫描内容；同名的 %d 个 pdf 图已取文字扫描。", sum(grepl("[.]png$", T$name)), sum(grepl("[.]pdf$", T$name))), "",
  "| 文件 | 类型 | 原始字节 | 扫描的文字字节 | 命中 |", "|---|---|---|---|---|",
  sprintf("| %s | %s | %s | %s | %d |", T$name, T$kind, format(T$bytes, big.mark = ","), format(T$scanned, big.mark = ","), T$hits),
  sprintf("| **合计** | 19 个文件 | %s | %s | **%d** |", format(sum(T$bytes), big.mark = ","), format(sum(T$scanned), big.mark = ","), sum(T$hits)), "",
  if (nrow(h)) c("**命中（只写文件、类型与行号，不写取值）：**", "", "| 文件 | 类 | 规则 | 行 |", "|---|---|---|---|", sprintf("| %s | %s | %s | %s |", sub("[.]docx[.]md", ".docx", h$file), h$cat, h$rule, h$line)) else "没有命中。",
  "", "**局限（同 A9）：** 扫描只能说明这些文件中没有与 LOG_ID、MRN 取值完全相同的片段、没有本机路径与密钥；不能证明没有出现过其他逐行取值。图片中的文字没有扫描。")
OUT <- file.path(FR, "review_pack_v13_CS19_20261104_scan.md"); writeLines(L, OUT, useBytes = TRUE)
cat(sprintf("CS19 scan: md5 ok %d/19, bytes ok %d/19, hits %d, ids %d\n", sum(T$md5_ok), sum(T$bytes_ok), nrow(h), S$n_ids))
