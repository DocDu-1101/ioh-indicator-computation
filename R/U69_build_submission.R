# ============================================================
# U69（R26 指令第 3 步）：manuscript_v17.md → manuscript/manuscript_v17.docx（投稿格式）。照 R/U66_build_submission.R 另存：读入 R/U64_build_submission.R 的代码（不改），只做以下替换（每处断言恰好一次）：
#   1. 输入与输出名：_v15_build → _v17_build；manuscript_v15.md（MD5 断言换为 v17 的，取自 output_safe/U69_text.md）→ manuscript_v17.md；v15_for_docx.md、ref_v15.docx、manuscript_v15_pandoc.docx、manuscript_v15.docx → v17；记录与日志 U64_* → U69_*
#   2. 图 1 换成新图（manuscript/figures_v17/Figure1.png，R/U69_figure1.R）；图 3 照旧取 figures_v16（六个分面）；图 2、4 照旧取 figures_v10；图注在正文 md 的 Figure legends 中（r26b 的新图注 L1、L3），不另处理
#   表格版式、分段、页码、占位对照表都不变
#   运行：Rscript --vanilla R/U69_build_submission.R [输出目录，默认 manuscript]
# ============================================================
u <- readLines("R/U64_build_submission.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(u, "#")
s69 <- function(a, b) { n <- sum(lengths(regmatches(u[code], gregexpr(a, u[code], fixed = TRUE)))); stopifnot(n == 1); u[code] <<- gsub(a, b, u[code], fixed = TRUE); n }
F1N <- file.path("manuscript", "figures_v17", "Figure1.png"); F3N <- file.path("manuscript", "figures_v16", "Figure3.png"); stopifnot(file.exists(F1N), file.exists(F3N))
TR <- readLines(file.path("output_safe", "U69_text.md"), encoding = "UTF-8", warn = FALSE); M17 <- sub("^manuscript_v17.md MD5 ([0-9a-f]{32}).*$", "\\1", TR[startsWith(TR, "manuscript_v17.md MD5 ")])
stopifnot(length(M17) == 1, nchar(M17) == 32, unname(tools::md5sum(file.path("manuscript", "manuscript_v17.md"))) == M17)
invisible(c(s69('file.path(MS, "_v15_build")', 'file.path(MS, "_v17_build")'), s69('file.path(MS, "manuscript_v15.md")', 'file.path(MS, "manuscript_v17.md")'),
  s69('md5(SRC) == "13be7e7a6e37d1a084b5ac4c7ec752b5"', sprintf('md5(SRC) == "%s"', M17)), s69('"v15_for_docx.md"', '"v17_for_docx.md"'), s69('"ref_v15.docx"', '"ref_v17.docx"'),
  s69('"manuscript_v15_pandoc.docx"', '"manuscript_v17_pandoc.docx"'), s69('"manuscript_v15.docx"', '"manuscript_v17.docx"'),
  s69('"U64_build_submission_record.rds"', '"U69_build_submission_record.rds"'), s69('"U64_build_submission_log.txt"', '"U69_build_submission_log.txt"'), s69('"U64 投稿版 docx：%s', '"U69 投稿版 docx：%s'),
  s69('FIG <- normalizePath(file.path(MS, "figures_v10", sprintf("Figure%d.png", 1:4)), winslash = "/", mustWork = TRUE)',
      'FIG <- normalizePath(c(file.path(MS, "figures_v17", "Figure1.png"), file.path(MS, "figures_v10", "Figure2.png"), file.path(MS, "figures_v16", "Figure3.png"), file.path(MS, "figures_v10", "Figure4.png")), winslash = "/", mustWork = TRUE)')))
stopifnot(!any(grepl("_v15|v15_|U64_build", u[code])))
eval(parse(text = u, encoding = "UTF-8"))
