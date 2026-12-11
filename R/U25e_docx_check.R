# ============================================================
# U25e 第 5 项：Word 文档核对。读入 R/U25b_docx_check.R（不改），做 U25d 的段内换行替换，再按 v5 替换：文件名 v4 → v5、Word 报告 U25e_docx_word_*、
#   for_review 副本日期 20261024；补充材料的图 13 张（S3.7a–i、S4.6a–c、S10.5a）、节 S1–S12（v5 不再有编号对照表，它在在线档案 A1）；
#   另加两项：宽表（超过 6 列）全部在横向页中，且每一节都有行号（Word 报告）；表头与数字换行的单元格数只记录（逐表列在 Word 报告中）
#   报告 output_safe/U25b_docx_check.txt（99_verify 的 V12f 读它；仍为 6 个 MD5：正文与补充材料的 docx、for_review 副本、md）
#   在线档案另写 output_safe/U25e_docx_check_archive.txt（99_verify 新增的 V12g 读它）：表、全文词语与数字、格式、宽表、副本
#   运行：Rscript --vanilla R/U25e_docx_check.R（只用 base R）
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25b_docx_check.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, 'DT <- "20261023"', 'DT <- "20261024"')
src <- rep1(src, 'ptext <- function(s) { t <- regmatches(s,', 'ptext <- function(s) { s <- gsub("<w:br[^>]*/>", "<w:t> </w:t>", s, perl = TRUE); t <- regmatches(s,')
src <- gsub("manuscript_v4", "manuscript_v5", src, fixed = TRUE); src <- gsub("supplement_v4", "supplement_v5", src, fixed = TRUE); src <- gsub("figures_v4", "figures_v5", src, fixed = TRUE)
src <- gsub("U25b_docx_word_", "U25e_docx_word_", src, fixed = TRUE)
# v5 的 S7 表格单元格中有成对的斜体标记「*…*」（Word 中显示为斜体，没有星号）：md 一侧按构建时的同一规则（EMPH）去掉这对星号再比较
src <- rep1(src, 'md_plain <- function(s) { s <- gsub("<sup>([^<]+)</sup>", "\\\\1", s); s <- gsub("\\\\*\\\\*", "", s); s <- gsub("&nbsp;", " ", s, fixed = TRUE); s }',
            'md_plain <- function(s) { s <- gsub("<sup>([^<]+)</sup>", "\\\\1", s); s <- gsub("\\\\*\\\\*", "", s); s <- gsub("&nbsp;", " ", s, fixed = TRUE); m <- gregexpr(EMPH, s, perl = TRUE); regmatches(s, m) <- lapply(regmatches(s, m), function(v) substr(v, 2, nchar(v) - 1)); s }')
src <- rep1(src, 'ok("s.nimg", "补充材料：图片 12 张", sum(P$img) == 12 && length(caps) == 12,', 'ok("s.nimg", "补充材料：图片 13 张（S3.7a–i、S4.6a–c、S10.5a）", sum(P$img) == 13 && length(caps) == 13,')
src <- rep1(src, '每条图注之后紧接图片，图注与 md 逐字一致（Figure S4.8a–i、S5.6a–c）', '每条图注之后紧接图片，图注与 md 逐字一致（Figure S3.7a–i、S4.6a–c、S10.5a）')
src <- rep1(src, 'ok("s.sections", "补充材料：S1–S14 各节与新旧编号对照表都在", all(vapply(paste0("S", 1:14, ". "), function(s) sum(startsWith(hs, s)) == 1, TRUE)) && any(hs == "Numbering map: draft v3a to draft v4"))',
            'ok("s.sections", "补充材料：S1–S12 各节都在，各一个（编号对照表在在线档案 A1）", all(vapply(paste0("S", 1:12, ". "), function(s) sum(startsWith(hs, s)) == 1, TRUE)) && !any(startsWith(hs, "S13. ")))')
src <- rep1(src, '正文：两张表逐格与 md 相同（Table 1：表头与 42 行；Table 2：表头与 18 行）', '正文：两张表逐格与 md 相同（Table 1、Table 2）')
src <- rep1(src, '# 副本与汇总', paste(c('# U25e：宽表与每一节的行号（补充材料）',
  'wl <- grep("^wide tables: ", wr, value = TRUE); wn <- as.integer(regmatches(wl, gregexpr("[0-9]+", wl))[[1]])',
  'ok("s.wide", "补充材料：超过 6 列的表全部在横向页中，每一节都有行号与页码（Word 报告）；换行的表头与数字单元格只记录", length(wn) == 6 && wn[1] == wn[2] && any(grepl("line numbering in every section=True", wr, fixed = TRUE)),',
  '   if (length(wl)) paste(wl, grep("^sections=", wr, value = TRUE), sep = "；") else "缺少 Word 报告")',
  '# 副本与汇总'), collapse = "\n"))
src <- rep1(src, 'L <- c(sprintf("Word 文档核对（U25b，R15 的方法）    生成时间：%s", format(Sys.time(), "%Y-%m-%d %H:%M")), "")', 'L <- c(sprintf("Word 文档核对（U25e，稿件 v5；R15 的方法，经 R/U25e_docx_check.R）    生成时间：%s", format(Sys.time(), "%Y-%m-%d %H:%M")), "")')
eval(parse(text = src, encoding = "UTF-8"))
# ============================================================
# 在线档案（Supplementary File 2）
# ============================================================
RES <- logical(); L <- c(sprintf("在线档案 Word 文档核对（U25e；R/U25e_docx_check.R）    生成时间：%s", format(Sys.time(), "%Y-%m-%d %H:%M")), "")
AD <- "manuscript/online_archive_v5.docx"; AC <- file.path(FR, sprintf("online_archive_v5_%s.docx", DT)); AM <- "manuscript/online_archive_v5.md"
x <- xml_of(AD, "word/document.xml"); P <- paras(x); md <- readLines(AM, encoding = "UTF-8", warn = FALSE); HA <- heading_ids(AD); hs <- P$txt[P$sty %in% HA]
ok("a.sections", "在线档案：标题与 A1–A7 各节都在", any(hs == "Supplementary File 2: online archive") && all(vapply(paste0("A", 1:7, ". "), function(s) sum(startsWith(hs, s)) == 1, TRUE)))
TW <- tables(x); TM <- md_tables(md)
ok("a.tables", "在线档案：表数与 md 相同，每张表的行数与单元格文字与 md 相同", length(TW) == length(TM) && all(mapply(same_tab, TW, TM)), sprintf("Word 表 %d 张；md 表 %d 张", length(TW), length(TM)))
c3 <- cmp(md_toks(md), toks(paste(P$txt, collapse = "\n")))
ok("a.text", "在线档案：全文的数字与词语（多重集合）与 online_archive_v5.md 相同", c3$same, if (c3$same) sprintf("%d 个词语与数字", length(md_toks(md))) else c3$diff)
se <- star_expected(md); sd <- nstar(paste(P$txt, collapse = ""))
ok("a.star", "在线档案：字面星号都保留", se == sd, sprintf("md 应有 %d 个；docx %d 个", se, sd))
so <- style_ok(AD, "360"); wr <- word_rep("online_archive_v5")
ok("a.format", "在线档案：Times New Roman 12 pt、1.5 倍行距、行号、页码、标题黑色", all(so) && grepl("<w:lnNumType", x, fixed = TRUE) && foot_page(AD), paste(sprintf("%s=%s", names(so), so), collapse = "；"))
ok("a.word", "在线档案：Word 中测得 1.5 倍行距、行号、Times New Roman 12 pt、有页码，每一节都有行号；报告晚于 docx",
   length(wr) > 0 && any(grepl("line numbering=-1; body font=Times New Roman 12pt; line spacing=18pt (rule 1)", wr, fixed = TRUE)) && any(grepl("line numbering in every section=True", wr, fixed = TRUE)) &&
     file.info(file.path(OUT, "U25e_docx_word_online_archive_v5.txt"))$mtime >= file.info(AD)$mtime, paste(grep("pages=|sections=", wr, value = TRUE), collapse = " ｜ "))
wl <- grep("^wide tables: ", wr, value = TRUE); wn <- as.integer(regmatches(wl, gregexpr("[0-9]+", wl))[[1]])
ok("a.wide", "在线档案：超过 6 列的表全部在横向页中（换行的单元格只记录）", length(wn) == 6 && wn[1] == wn[2], if (length(wl)) wl else "缺少 Word 报告")
ok("a.copy", "for_review 中带日期的副本与 manuscript/ 中的 docx 逐字节相同", file.exists(AC) && md5(AC) == md5(AD), basename(AC))
pg <- { m <- regmatches(wr, regexpr("pages=[0-9]+", wr)); if (length(m)) sub("pages=", "", m[1]) else "?" }
L <- c(L, "", sprintf("页数（Word）：在线档案 %s 页", pg), sprintf("合计：%d 项；PASS %d；FAIL %d", length(RES), sum(RES), sum(!RES)), "",
       sprintf("结论：%s", if (all(RES)) "PASS" else "FAIL"), "", "被核对文件：", sprintf("MD5 %s %s", md5(c(AD, AC, AM)), c(AD, AC, AM)))
writeLines(enc2utf8(L), file.path(OUT, "U25e_docx_check_archive.txt"), useBytes = TRUE)
cat(sprintf("archive docx check: %d items, %d FAIL\n", length(RES), sum(!RES)))
