# ============================================================
# U66（R25 指令第 3 步）：manuscript_v16.md → manuscript/manuscript_v16.docx（投稿格式）。照 R/U64_build_submission.R 另存：读入它的代码（不改），只做以下替换（每处断言恰好一次）：
#   1. 输入与输出名：_v15_build → _v16_build；manuscript_v15.md（MD5 断言换为 v16 的）→ manuscript_v16.md；v15_for_docx.md、ref_v15.docx、manuscript_v15_pandoc.docx、manuscript_v15.docx → v16；记录与日志 U64_* → U66_*
#   2. 图 3 换成新图（manuscript/figures_v16/Figure3.png，R/U66_figure3.R；六个分面）；图 1、2、4 照旧取 figures_v10；图注在正文 md 的 Figure legends 中（r25b 的新图注 F3），不另处理
#   表格版式、分段、页码、占位对照表都不变（r25b 中的中文占位与 v15 相同：12 处，见 output_safe/U66_text.md）
#   运行：Rscript --vanilla R/U66_build_submission.R [输出目录，默认 manuscript]
# ============================================================
u <- readLines("R/U64_build_submission.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(u, "#")
s66 <- function(a, b) { n <- sum(lengths(regmatches(u[code], gregexpr(a, u[code], fixed = TRUE)))); stopifnot(n == 1); u[code] <<- gsub(a, b, u[code], fixed = TRUE); n }
F3N <- file.path("manuscript", "figures_v16", "Figure3.png"); stopifnot(file.exists(F3N))
invisible(c(s66('file.path(MS, "_v15_build")', 'file.path(MS, "_v16_build")'), s66('file.path(MS, "manuscript_v15.md")', 'file.path(MS, "manuscript_v16.md")'),
  s66('md5(SRC) == "13be7e7a6e37d1a084b5ac4c7ec752b5"', 'md5(SRC) == "bef3243b50b5cb85bc4dcd3b83eba9bd"'), s66('"v15_for_docx.md"', '"v16_for_docx.md"'), s66('"ref_v15.docx"', '"ref_v16.docx"'),
  s66('"manuscript_v15_pandoc.docx"', '"manuscript_v16_pandoc.docx"'), s66('"manuscript_v15.docx"', '"manuscript_v16.docx"'),
  s66('"U64_build_submission_record.rds"', '"U66_build_submission_record.rds"'), s66('"U64_build_submission_log.txt"', '"U66_build_submission_log.txt"'), s66('"U64 投稿版 docx：%s', '"U66 投稿版 docx：%s'),
  s66('FIG <- normalizePath(file.path(MS, "figures_v10", sprintf("Figure%d.png", 1:4)), winslash = "/", mustWork = TRUE)',
      'FIG <- normalizePath(c(file.path(MS, "figures_v10", sprintf("Figure%d.png", 1:2)), file.path(MS, "figures_v16", "Figure3.png"), file.path(MS, "figures_v10", "Figure4.png")), winslash = "/", mustWork = TRUE)')))
stopifnot(!any(grepl("_v15|v15_|U64_build", u[code])))
eval(parse(text = u, encoding = "UTF-8"))
