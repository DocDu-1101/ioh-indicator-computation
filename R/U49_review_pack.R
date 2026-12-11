# ============================================================
# U49（R19 第 4 节；R20 沿用）：外审材料包 → manuscript/for_review/review_pack_<版本>_<日期>.zip，文件清单与 MD5 → manuscript/for_review/review_pack_<版本>_<日期>_files.md
#   由 R/U48_review_pack.R 改写：版本作参数（v10 = r19、R19_summary.md；v11 = r20、R20_summary.md），其余放入的文件同 v9b；这次另放 manuscript/figures_<版本>/ 的正文图
#   （Figure1–4 的 png、pdf、tif，放在包中与来源同名的文件夹下；R19 第 4 节）。v11 不改图（J4），补充材料仍引用 figures_v10，所以 v11 的包也取 figures_v10（R20 时补的这一处，v10 的结果不变）
#   不放：derived_local、数据或逐例文件、_supp_parts 的精确数汇总表、日志、代码
#   检查：R/U25c_release_scan.R 的 release_scan（U45 的规则）；docx 取 word/document.xml 的文字扫描，pdf 取文字。任何命中都算问题（不放宽），有问题的文件不放进包。不上传
#   运行：Rscript R/U49_review_pack.R <日期 yyyymmdd> <v10|v11>（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
source("config.R"); source(file.path("R", "U25c_release_scan.R"))
A <- commandArgs(TRUE); DT <- A[1]; V <- A[2]; stopifnot(grepl("^2026[01][0-9][0-3][0-9]$", DT), V %in% c("v10", "v11", "v11b"))
RV <- c(v10 = "r19", v11 = "r20", v11b = "r20")[[V]]; RN <- c(v10 = "R19", v11 = "R20", v11b = "R20b")[[V]]
SUMF <- c(v10 = "R19_summary.md", v11 = "R20_summary.md", v11b = "R20_summary.md")[[V]]   # v11b（R20b）：R20b_summary.md 要列出外审包的 MD5，打包之后才写，所以包中放 R20 的总结
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
FR <- file.path("manuscript", "for_review"); dir.create(FR, showWarnings = FALSE)
# ---------- 摘录 ----------
SF <- file.path("manuscript", sprintf("supplement_%s.md", V)); SP <- rd(SF)
secx <- function(h, lev = 3) { a <- which(startsWith(SP, h)); stopifnot(length(a) == 1); nx <- which(seq_along(SP) > a & grepl(sprintf("^#{1,%d} ", lev), SP)); SP[a:(nx[1] - 1)] }
EX <- c(sprintf("# %s 审阅摘录：补充材料 %s 中的 S2.8、S11.7、S11.8（原样摘出）", RN, V), "",
  sprintf("由 `R/U49_review_pack.R` 从 `%s`（MD5 %s）逐行摘出，没有改动。S11.8 的更多表格、程序检查与运行记录在在线档案（Supplementary File 2）的 A13 中，在线档案太长，不放入本包。", SF, md5(SF)), "",
  "---", "", secx("### S2.8 "), "---", "", secx("### S11.7 "), "---", "", secx("### S11.8 "))
fx <- file.path(FR, sprintf("%s_审阅摘录.md", RN)); writeLines(EX, fx, useBytes = TRUE); stopifnot(identical(rd(fx), EX), all(secx("### S11.8 ") %in% EX))
# ---------- 放入的文件（名 = 包中的路径） ----------
FG <- file.path("manuscript", c(v10 = "figures_v10", v11 = "figures_v10", v11b = "figures_v10")[[V]]); FD <- basename(FG); fg <- as.vector(outer(sprintf("Figure%d", 1:4), c("png", "pdf", "tif"), paste, sep = "."))
IN <- c(file.path("manuscript", "v4_input", sprintf("manuscript_v4_draft_%s.md", RV)), file.path(FR, sprintf("manuscript_%s_%s.docx", V, DT)), file.path(FR, sprintf("supplement_%s_%s.docx", V, DT)), fx,
        file.path("protocol", "U44_plan.md"), file.path("protocol", "U44_presentation_commitment.md"), file.path("output_safe", "U44_results.md"), file.path("manuscript", "v4_input", SUMF), file.path(FG, fg))
names(IN) <- c(basename(IN[1:8]), file.path(FD, fg))
stopifnot(all(file.exists(IN)), all(md5(file.path(FG, fg)) == md5(file.path("manuscript", "figures_v9", fg))))   # 正文图与 figures_v9 相同（不改图）
ST <- tempfile("u49_pack_"); dir.create(file.path(ST, FD), recursive = TRUE); SC <- tempfile("u49_scan_"); dir.create(file.path(SC, FD), recursive = TRUE)
for (k in seq_along(IN)) { f <- IN[[k]]; nm <- names(IN)[k]; stopifnot(file.copy(f, file.path(ST, nm)))
  if (grepl("[.]docx$", f)) { td <- tempfile("docx_"); dir.create(td); utils::unzip(f, files = "word/document.xml", exdir = td)
    x <- paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = "")
    x <- gsub("</w:p>", "\n", x, fixed = TRUE); x <- gsub("<[^>]+>", "", x); x <- gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
    writeLines(strsplit(x, "\n", fixed = TRUE)[[1]], file.path(SC, paste0(nm, ".md")), useBytes = TRUE); unlink(td, recursive = TRUE) }       # 同 U48：docx 的文字存为 .docx.md 扫描
  else stopifnot(file.copy(f, file.path(SC, nm))) }
S <- release_scan(SC); h <- S$hits
pf <- unique(sub("[.]docx[.]md$", ".docx", sub("!/.*$", "", h$file))); pf <- pf[nzchar(pf)]; stopifnot(all(pf %in% names(IN)))
KEEP <- IN[!(names(IN) %in% pf)]
zp <- file.path(FR, sprintf("review_pack_%s_%s.zip", V, DT)); stopifnot(!file.exists(zp))
for (f in setdiff(names(IN), names(KEEP))) file.remove(file.path(ST, f))
st <- system2("powershell", c("-NoProfile", "-Command", shQuote(sprintf("Compress-Archive -Path '%s\\*' -DestinationPath '%s'", normalizePath(ST), normalizePath(zp, mustWork = FALSE)))))
stopifnot(st == 0, file.exists(zp))
zl <- utils::unzip(zp, list = TRUE)
L <- c(sprintf("# 外审材料包 review_pack_%s_%s（R/U49_review_pack.R 自动生成；不上传）", V, DT), "",
  sprintf("生成：%s。zip：`%s`，%s 字节，MD5 %s。", format(Sys.time(), "%Y-%m-%d %H:%M"), zp, format(file.size(zp), big.mark = ","), md5(zp)), "",
  sprintf("扫描（U45 的规则，`R/U25c_release_scan.R`；docx 取正文文字，pdf 取文字；标识符取值 %s 个只在内存中比对）：命中 %d 处；有问题而拿出包的文件 %d 个。正文图 12 个文件与 figures_v9 的 MD5 相同。", format(S$n_ids, big.mark = ","), nrow(h), length(pf)), "",
  "| 包中的文件 | 来源 | 字节 | MD5 |", "|---|---|---|---|", sprintf("| %s | `%s` | %s | %s |", names(KEEP), KEEP, format(file.size(KEEP), big.mark = ","), md5(KEEP)), "",
  if (nrow(h)) c("扫描命中（不含任何取值）：", "", "| 文件 | 类 | 规则 | 行 |", "|---|---|---|---|", sprintf("| %s | %s | %s | %s |", h$file, h$cat, h$rule, h$line)) else "扫描没有命中。",
  "", sprintf("zip 中的条目：%d 个（%s）", nrow(zl), paste(zl$Name, collapse = "、")))
writeLines(L, file.path(FR, sprintf("review_pack_%s_%s_files.md", V, DT)), useBytes = TRUE)
writeLines(sprintf("%s  %s", md5(zp), basename(zp)), file.path(FR, sprintf("review_pack_%s_%s_MD5.txt", V, DT)), useBytes = TRUE)
cat(sprintf("review pack %s: %d files (%d removed after scan), hits %d, zip MD5 %s\n", V, length(KEEP), length(pf), nrow(h), md5(zp)))
