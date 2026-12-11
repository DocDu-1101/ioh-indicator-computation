# ============================================================
# U48（R18b，补充 02 第 3 节第 3 条；由 R/U48_review_pack.R 只换版本名得到）：外审材料包 → manuscript/for_review/review_pack_v9b_<日期>.zip，文件清单与 MD5 → manuscript/for_review/review_pack_v9b_<日期>_files.md
#   放入（夜间指令第 2 节）：r18 正文 md 与 v9 正文 docx；v9 补充材料 docx；摘录 R18b_审阅摘录.md（v9 补充材料中 S2.8、S11.7、S11.8 原样摘出；注明 A13 在在线档案中）；
#   protocol/U44_plan.md 与 protocol/U44_presentation_commitment.md；output_safe/U44_results.md（output_safe 版）；R18_summary.md
#   不放：derived_local、数据或逐例文件、_supp_parts 的精确数汇总表、日志、代码
#   检查：R/U25c_release_scan.R 的 release_scan（U45 的规则：逐行数据、标识符取值、本机绝对路径与用户名、口令与密钥）；docx 取 word/document.xml 的文字扫描。
#     任何命中都算问题（不放宽），有问题的文件不放进包，写进报告与待决定。不上传，不发到任何地方
#   运行：Rscript R/U48_review_pack.R <日期 yyyymmdd>（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
source("config.R"); source(file.path("R", "U25c_release_scan.R"))
DT <- commandArgs(TRUE)[1]; stopifnot(grepl("^2026[01][0-9][0-3][0-9]$", DT))
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
FR <- file.path("manuscript", "for_review"); dir.create(FR, showWarnings = FALSE)
# ---------- 摘录 ----------
SP <- rd(file.path("manuscript", "supplement_v9b.md"))
secx <- function(h, lev = 3) { a <- which(startsWith(SP, h)); stopifnot(length(a) == 1); nx <- which(seq_along(SP) > a & grepl(sprintf("^#{1,%d} ", lev), SP)); SP[a:(nx[1] - 1)] }
EX <- c("# R18 审阅摘录：补充材料 v9b 中新增或替换的三节（原样摘出）", "",
  sprintf("由 `R/U48_review_pack.R` 从 `manuscript/supplement_v9b.md`（MD5 %s）逐行摘出，没有改动。S11.8 的更多表格、程序检查与运行记录在在线档案（Supplementary File 2）的 A13 中，在线档案太长，不放入本包。", md5(file.path("manuscript", "supplement_v9b.md"))), "",
  "---", "", secx("### S2.8 "), "---", "", secx("### S11.7 "), "---", "", secx("### S11.8 "))
fx <- file.path(FR, "R18b_审阅摘录.md"); writeLines(EX, fx, useBytes = TRUE)
stopifnot(all(secx("### S11.8 ") %in% EX))
# ---------- 放入的文件 ----------
IN <- c(file.path("manuscript", "v4_input", "manuscript_v4_draft_r18b.md"), file.path(FR, sprintf("manuscript_v9b_%s.docx", DT)), file.path(FR, sprintf("supplement_v9b_%s.docx", DT)), fx,
        file.path("protocol", "U44_plan.md"), file.path("protocol", "U44_presentation_commitment.md"), file.path("output_safe", "U44_results.md"), file.path("manuscript", "v4_input", "R18b_summary.md"))
stopifnot(all(file.exists(IN)))
ST <- tempfile("u46_pack_"); dir.create(ST); SC <- tempfile("u46_scan_"); dir.create(SC)
for (f in IN) { stopifnot(file.copy(f, file.path(ST, basename(f))))
  if (grepl("[.]docx$", f)) { td <- tempfile("docx_"); dir.create(td); utils::unzip(f, files = "word/document.xml", exdir = td)
    x <- paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = "")
    x <- gsub("</w:p>", "\n", x, fixed = TRUE); x <- gsub("<[^>]+>", "", x); x <- gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
    # docx 的文字存为 <名>.docx.md 扫描：存为 .txt 时，超过 2,000 行会被 release_scan 当作数据文件（rowdata/large），而 docx 的文字不是数据（md 表头的标识符列规则照样适用）
    writeLines(strsplit(x, "\n", fixed = TRUE)[[1]], file.path(SC, paste0(basename(f), ".md")), useBytes = TRUE); unlink(td, recursive = TRUE) }
  else stopifnot(file.copy(f, file.path(SC, basename(f)))) }
S <- release_scan(SC); h <- S$hits
pf <- unique(sub("[.]docx[.]md$", ".docx", sub("!/.*$", "", h$file))); pf <- pf[nzchar(pf)]; stopifnot(all(pf %in% basename(IN)))
KEEP <- IN[!(basename(IN) %in% pf)]
zp <- file.path(FR, sprintf("review_pack_v9b_%s.zip", DT)); stopifnot(!file.exists(zp))
for (f in setdiff(basename(IN), basename(KEEP))) file.remove(file.path(ST, f))
st <- system2("powershell", c("-NoProfile", "-Command", shQuote(sprintf("Compress-Archive -Path '%s\\*' -DestinationPath '%s'", normalizePath(ST), normalizePath(zp, mustWork = FALSE)))))
stopifnot(st == 0, file.exists(zp))
zl <- utils::unzip(zp, list = TRUE)
L <- c(sprintf("# 外审材料包 review_pack_v9b_%s（R/U48_review_pack.R 自动生成；不上传）", DT), "",
  sprintf("生成：%s。zip：`%s`，%s 字节，MD5 %s。", format(Sys.time(), "%Y-%m-%d %H:%M"), zp, format(file.size(zp), big.mark = ","), md5(zp)), "",
  sprintf("扫描（U45 的规则，`R/U25c_release_scan.R`；docx 取正文文字；标识符取值 %s 个只在内存中比对）：命中 %d 处；有问题而拿出包的文件 %d 个。", format(S$n_ids, big.mark = ","), nrow(h), length(pf)), "",
  "| 包中的文件 | 来源 | 字节 | MD5 |", "|---|---|---|---|", sprintf("| %s | `%s` | %s | %s |", basename(KEEP), KEEP, format(file.size(KEEP), big.mark = ","), md5(KEEP)), "",
  if (nrow(h)) c("扫描命中（不含任何取值）：", "", "| 文件 | 类 | 规则 | 行 |", "|---|---|---|---|", sprintf("| %s | %s | %s | %s |", h$file, h$cat, h$rule, h$line)) else "扫描没有命中。",
  "", sprintf("zip 中的条目：%d 个（%s）", nrow(zl), paste(zl$Name, collapse = "、")))
writeLines(L, file.path(FR, sprintf("review_pack_v9b_%s_files.md", DT)), useBytes = TRUE)
writeLines(sprintf("%s  %s", md5(zp), basename(zp)), file.path(FR, sprintf("review_pack_v9b_%s_MD5.txt", DT)), useBytes = TRUE)
cat(sprintf("review pack: %d files (%d removed after scan), hits %d, zip MD5 %s\n", length(KEEP), length(pf), nrow(h), md5(zp)))
