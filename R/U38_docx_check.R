# ============================================================
# U38a 第 1.3 节：Word 文档核对（稿件 v8c：manuscript_v8c.docx、supplement_v8c.docx、online_archive_v8c.docx）
#   读入 R/U37_docx_check.R 拼出的代码（都不改），只改：文件名 → v8c；三份的 Word 报告都用 U38_docx_word_*；
#   补充材料与在线档案也不加行号（第 1.2 节第 12 项）：s.format、s.word、s.wide、a.format、a.word 改为要求没有行号（document.xml 中没有 lnNumType；Word 中测得 line numbering=0）
#   报告仍写到 output_safe/U25b_docx_check.txt（V12f）与 output_safe/U25e_docx_check_archive.txt（V12g）
#   运行：Rscript --vanilla R/U38_docx_check.R（先把三份 docx 复制为 for_review 中带日期的副本 *_v8c_20261027.docx）
# ============================================================
u <- readLines("R/U37_docx_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = y", u[length(u)])); eval(parse(text = u[-length(u)], encoding = "UTF-8"))   # 得到 U37 的 y 与 U36X（不运行）
y <- s1(y, 'c(manuscript_v5 = "manuscript_v8", supplement_v5 = "supplement_v8b", online_archive_v5 = "online_archive_v8b")[[a]]', 'c(manuscript_v5 = "manuscript_v8c", supplement_v5 = "supplement_v8c", online_archive_v5 = "online_archive_v8c")[[a]]')
y <- s1(y, 'x <- gsub("U36_docx_word_online_archive_v8b.txt", "U37_docx_word_online_archive_v8b.txt", x, fixed = TRUE);', 'x <- gsub("U36_docx_word_online_archive_v8c.txt", "U38_docx_word_online_archive_v8c.txt", x, fixed = TRUE); x <- U38XA(x);')
y <- s1(y, "'（U37，稿件 v8b；R15 的方法，经 R/U37_docx_check.R、", "'（U38，稿件 v8c；R15 的方法，经 R/U38_docx_check.R、R/U37_docx_check.R、")
y <- s1(y, "'\"在线档案 Word 文档核对（U37，稿件 v8b；R/U37_docx_check.R）'", "'\"在线档案 Word 文档核对（U38，稿件 v8c；R/U38_docx_check.R）'")
k <- grep("U37_docx_word_%s.txt", U36X, fixed = TRUE); stopifnot(length(k) == 1)
U36X[k] <- "src <- gsub('sprintf(\"U36_docx_word_%s.txt\", nm)', 'sprintf(\"U38_docx_word_%s.txt\", nm)', src, fixed = TRUE)   # U38：三份的 Word 报告"
U36X <- c(U36X,
  "src <- rep1(src, '补充材料：Times New Roman 12 pt、1.5 倍行距（line 360）、连续行号、页码、标题黑色\", all(so) && grepl(\"<w:lnNumType\", x, fixed = TRUE)', '补充材料：Times New Roman 12 pt、1.5 倍行距（line 360）、无行号（A&A）、页码、标题黑色\", all(so) && !grepl(\"<w:lnNumType\", x, fixed = TRUE)')",
  "src <- rep1(src, '补充材料：Word 中测得 1.5 倍行距（18 pt）、行号开启、', '补充材料：Word 中测得 1.5 倍行距（18 pt）、无行号、')",
  "src <- rep1(src, 'any(grepl(\"line numbering=-1; body font=Times New Roman 12pt; line spacing=18pt (rule 1)\", wr, fixed = TRUE)) && any(grepl(\"page numbers=1\"', 'any(grepl(\"line numbering=0; body font=Times New Roman 12pt; line spacing=18pt (rule 1)\", wr, fixed = TRUE)) && any(grepl(\"page numbers=1\"')",
  "src <- rep1(src, '每一节都有行号与页码（Word 报告）', '没有行号（document.xml），有页码（Word 报告）')",
  "src <- rep1(src, 'wn[1] == wn[2] && any(grepl(\"line numbering in every section=True\", wr, fixed = TRUE)),', 'wn[1] == wn[2] && !grepl(\"<w:lnNumType\", x, fixed = TRUE),')")
k <- grep('word_rep("manuscript_v8")', U36X, fixed = TRUE); stopifnot(length(k) == 1); U36X[k] <- sub('word_rep("manuscript_v8")', 'word_rep("manuscript_v8c")', U36X[k], fixed = TRUE)
U38XA <- function(x) {                                                                # 在线档案部分（x 中 eval(src) 之后的代码）
  r <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
  x <- r(x, '"在线档案：Times New Roman 12 pt、1.5 倍行距、行号、页码、标题黑色", all(so) && grepl("<w:lnNumType", x, fixed = TRUE)', '"在线档案：Times New Roman 12 pt、1.5 倍行距、无行号（A&A）、页码、标题黑色", all(so) && !grepl("<w:lnNumType", x, fixed = TRUE)')
  x <- r(x, '"在线档案：Word 中测得 1.5 倍行距、行号、Times New Roman 12 pt、有页码，每一节都有行号；报告晚于 docx"', '"在线档案：Word 中测得 1.5 倍行距、无行号、Times New Roman 12 pt、有页码；报告晚于 docx"')
  x <- r(x, 'any(grepl("line numbering=-1; body font=Times New Roman 12pt; line spacing=18pt (rule 1)", wr, fixed = TRUE)) && any(grepl("line numbering in every section=True", wr, fixed = TRUE)) &&',
            'any(grepl("line numbering=0; body font=Times New Roman 12pt; line spacing=18pt (rule 1)", wr, fixed = TRUE)) &&')
  x }
eval(parse(text = y, encoding = "UTF-8"))
