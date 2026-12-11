# ============================================================
# U46（R18 指令第 6 节第 2 项）：V8e、V8g 与 docx 核对按稿件 v9 重跑。读入 v8c 的核对脚本（R/U38_v8e_check.R、R/U38_consistency.R、R/U38_docx_check.R；都不改）
#   拼出的源代码，只换核对对象的文件名（*_v8c.md / *_v8c.docx → v9）与 Word 报告（U38_docx_word_* → U46_docx_word_*），检查内容与判断规则不变
#   报告照 v8c 写到原来的文件（99_verify 读它们）；v8c 的报告先另存为 *_v8c.*（只在还没有另存时）
#   运行：Rscript R/U46_check_wrap.R v8e | v8g | docx
# ============================================================
a <- commandArgs(TRUE); stopifnot(length(a) == 1, a %in% c("v8e", "v8g", "docx"))
CFG <- list(v8e = list(f = "R/U38_v8e_check.R", v = "src", out = "output_safe/U25b_v8e_check.txt"),
            v8g = list(f = "R/U38_consistency.R", v = "y", out = "output_safe/U25g_consistency.md"),
            docx = list(f = "R/U38_docx_check.R", v = "y", out = c("output_safe/U25b_docx_check.txt", "output_safe/U25e_docx_check_archive.txt")))[[a]]
for (o in CFG$out) { b <- sub("([.][a-z]+)$", "_v8c\\1", o); if (!file.exists(b) && file.exists(o)) stopifnot(file.copy(o, b)) }
u <- readLines(CFG$f, encoding = "UTF-8", warn = FALSE); k <- length(u); stopifnot(grepl(sprintf("^eval\\(parse\\(text = %s", CFG$v), u[k]))
SW <- c("manuscript_v8c.md" = "manuscript_v9.md", "supplement_v8c.md" = "supplement_v9.md", "online_archive_v8c.md" = "online_archive_v9.md",
        "manuscript_v8c.docx" = "manuscript_v9.docx", "supplement_v8c.docx" = "supplement_v9.docx", "online_archive_v8c.docx" = "online_archive_v9.docx",
        "_v8c_build" = "_v9_build", "U38_docx_word_" = "U46_docx_word_", "\"manuscript_v8c\"" = "\"manuscript_v9\"", "\"supplement_v8c\"" = "\"supplement_v9\"", "\"online_archive_v8c\"" = "\"online_archive_v9\"",
        "_v8c_20261027.docx" = "_v9_20261102.docx")
# docx：U37/U38 的代码分在 y 与 U36X 两处（U36X 在运行时插入），文件名、Word 报告名与 for_review 副本的日期也在转义的字符串中，所以两处都把 v8c 整体换成 v9、
#   U38_docx_word_ 换成 U46_docx_word_、副本日期 20261027 换成 20261102；报告标题中的「U38，稿件 v8c」相应写作「U46，稿件 v9」
if (a == "docx") SW <- c("U38，稿件 v8c" = "U46，稿件 v9", "v8c" = "v9", "U38_docx_word_" = "U46_docx_word_", "20261027" = "20261102")
u <- c(u[-k], if (a == "docx") "for (s in names(SW)) U36X <- gsub(s, SW[[s]], U36X, fixed = TRUE)",
  sprintf("N46 <- sapply(names(SW), function(s) sum(lengths(regmatches(%s, gregexpr(s, %s, fixed = TRUE))))); for (s in names(SW)) %s <- gsub(s, SW[[s]], %s, fixed = TRUE)", CFG$v, CFG$v, CFG$v, CFG$v),
  sprintf("writeLines(sprintf('%%d\\t%%s', N46, names(SW)), file.path('manuscript', '_v9_build', 'U46_check_wrap_%s_swaps.txt'), useBytes = TRUE)", a),
  sprintf("stopifnot(!any(grepl('(manuscript|supplement|online_archive)_v8c[.](md|docx)', %s)))", CFG$v), u[k])
eval(parse(text = u, encoding = "UTF-8"))
