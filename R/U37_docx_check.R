# ============================================================
# U37 第 4 项：Word 文档核对（稿件 v8b：正文 manuscript_v8.docx 不变；核心补充材料 supplement_v8b.docx；在线档案 online_archive_v8b.docx）
#   读入 R/U36_docx_check.R 拼出的代码（都不改），只改：文件名（补充材料与档案 v8 → v8b，正文仍为 v8）；补充材料与档案的 Word 报告用 U37_docx_word_*（正文仍用 U36 的）；
#   for_review 副本日期 20261027；核心补充材料的图 4 张（S10.5a、S11.1a、S11.6a、S12.1a；其余 12 张随原文移到档案 A12）；在线档案的节 A1–A12
#   报告仍写到 output_safe/U25b_docx_check.txt（V12f）与 output_safe/U25e_docx_check_archive.txt（V12g）
#   运行：Rscript --vanilla R/U37_docx_check.R（先把三份 docx 复制为 for_review 中带日期的副本）
# ============================================================
u <- readLines("R/U36_docx_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = y", u[length(u)])); eval(parse(text = u[-length(u)], encoding = "UTF-8"))   # 得到 U36 的 y 与 U36X（不运行）
y <- s1(y, 'x <- gsub(a, sub("5$", "8", a), x, fixed = TRUE)', 'x <- gsub(a, c(manuscript_v5 = "manuscript_v8", supplement_v5 = "supplement_v8b", online_archive_v5 = "online_archive_v8b")[[a]], x, fixed = TRUE)')
y <- s1(y, "'DT <- \\\"20261026\\\"')", "'DT <- \\\"20261027\\\"')")
y <- s1(y, 'all(vapply(paste0("A", 1:11, ". ")', 'all(vapply(paste0("A", 1:12, ". ")')
y <- s1(y, '"在线档案：标题与 A1–A11 各节都在"', '"在线档案：标题与 A1–A12 各节都在"')
y <- s1(y, "'（U36，稿件 v8；R15 的方法，经 R/U36_docx_check.R、", "'（U37，稿件 v8b；R15 的方法，经 R/U37_docx_check.R、R/U36_docx_check.R、")
y <- s1(y, "'\"在线档案 Word 文档核对（U36，稿件 v8；R/U36_docx_check.R）'", "'\"在线档案 Word 文档核对（U37，稿件 v8b；R/U37_docx_check.R）'")
y <- s1(y, 'x <- append(x, U36X, after = k36 - 1);', 'x <- append(x, U36X, after = k36 - 1); x <- gsub("U36_docx_word_online_archive_v8b.txt", "U37_docx_word_online_archive_v8b.txt", x, fixed = TRUE);')
k <- grep('ok("s.nimg"', U36X, fixed = TRUE); stopifnot(length(k) == 1)
U36X[k] <- sub("'ok(\"s.nimg\", \"补充材料：图片 16 张（S3.7a–i、S4.6a–c、S10.5a、S11.1a、S11.6a、S12.1a）\", sum(P$img) == 16 && length(caps) == 16,')",
               "'ok(\"s.nimg\", \"补充材料：图片 4 张（S10.5a、S11.1a、S11.6a、S12.1a；其余 12 张随原文移到在线档案 A12）\", sum(P$img) == 4 && length(caps) == 4,')", U36X[k], fixed = TRUE)
k <- grep("S10.5a、S11.1a、S11.6a、S12.1a）\")", U36X, fixed = TRUE); stopifnot(length(k) == 1)
U36X[k] <- sub('"图注与 md 逐字一致（Figure S3.7a–i、S4.6a–c、S10.5a、S11.1a、S11.6a、S12.1a）")', '"图注与 md 逐字一致（Figure S10.5a、S11.1a、S11.6a、S12.1a）")', U36X[k], fixed = TRUE)
stopifnot(sum(grepl("== 4 && length(caps) == 4", U36X, fixed = TRUE)) == 1, sum(grepl("（Figure S10.5a、S11.1a、S11.6a、S12.1a）", U36X, fixed = TRUE)) == 1)
U36X <- c(U36X, "src <- gsub('sprintf(\"U36_docx_word_%s.txt\", nm)', 'sprintf(if (grepl(\"v8b$\", nm)) \"U37_docx_word_%s.txt\" else \"U36_docx_word_%s.txt\", nm)', src, fixed = TRUE)   # U37：补充材料与档案的 Word 报告")
eval(parse(text = y, encoding = "UTF-8"))
