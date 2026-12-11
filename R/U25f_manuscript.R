# ============================================================
# U25f 第 1 项：正文 v6 → manuscript/manuscript_v6.md（manuscript_v4_draft_r8.md，MD5 断言）。读入 R/U25b_manuscript.R（不改），只填 [CC]：
#   Table 1（manuscript/tables_v6/Table1.md，含 U32 的两行与脚注）、字数与参考文献数（同 U25b 的算法）、补充材料清单（同 U25e：File 1 的 S1–S12 取自 supplement_v6.md 的节标题，File 2 为在线档案）
#   女性人数 r8 已写入正文：这里只核对与 Table 1 一致（不改正文）
#   字数（指令第 1 节）：正文约 3,000 词、不含伦理声明。伦理声明 = 「Ethics and registration」下的第一段（伦理判定占位、两个数据库的伦理批准与数据来源、报告规范）；
#     标题页的字数写不含伦理声明的数；含伦理声明的数一并写进 manuscript/_v6_build/wordcount.txt
#   正文的其余文字与数字不改。运行：Rscript R/U25f_manuscript.R（先运行 R/U25f_table1.R 与 R/U25f_supplement.R）
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25b_manuscript.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, 'x <- rd(src); md5 <- unname(tools::md5sum(src))',
            'stopifnot(basename(src) == "manuscript_v4_draft_r8.md"); x <- rd(src); md5 <- unname(tools::md5sum(src)); stopifnot(md5 == "7e666ac6d24bf67cec5c314723b19631")')
i <- grep('t1 <- rd(file.path("manuscript", "tables_v4", "Table1.md"))', src, fixed = TRUE); stopifnot(length(i) == 1); src[i] <- gsub('"tables_v4"', '"tables_v6"', src[i], fixed = TRUE)
src <- rep1(src, 'j <- grep("[CC: n (%)]", x, fixed = TRUE); stopifnot(length(j) == 1); x[j] <- sub("[CC: n (%)]", fem_txt, x[j], fixed = TRUE)',
            'j <- grep(paste0("of whom ", fem_txt, " were female"), x, fixed = TRUE); stopifnot(length(j) == 1)   # r8 已写入女性人数：只核对与 Table 1 一致')
src <- rep1(src, 'is_h <- grepl("^#+ ", body); n_main <- words(body[!is_h]); n_main_h <- words(body)', paste(c(
  'is_h <- grepl("^#+ ", body); n_main <- words(body[!is_h]); n_main_h <- words(body)',
  'e0 <- which(x == "### Ethics and registration"); stopifnot(length(e0) == 1); e1 <- e0 + 1; while (!nzchar(x[e1])) e1 <- e1 + 1   # 伦理声明段',
  'n_eth <- words(x[e1]); n_main_all <- n_main; n_main <- n_main_all - n_eth'), collapse = "\n"))
src <- rep1(src, 'x[k] <- sprintf("**Word count:** main text %s, abstract %d; tables and figures 6; references %d", format(n_main, big.mark = ","), n_abs, n_ref)',
            'x[k] <- sprintf("**Word count:** main text %s (excluding the ethics statement), abstract %d; tables and figures 6; references %d", format(n_main, big.mark = ","), n_abs, n_ref)')
src <- rep1(src, "# ---------- 写出 ----------", paste(c(
  "# ---------- U25f：补充材料清单（两部分，同 U25e） ----------",
  "sp <- rd(file.path(\"manuscript\", \"supplement_v6.md\")); spf <- cumsum(grepl(\"^```\", sp)) %% 2 == 1",
  "sh <- sp[!spf & grepl(\"^## S[0-9]+[.] \", sp)]; stopifnot(length(sh) == 12, identical(sub(\"^## (S[0-9]+)[.] .*$\", \"\\\\1\", sh), paste0(\"S\", 1:12)))",
  "slist <- sprintf(\"Supplementary Material %s: %s\", sub(\"^## (S[0-9]+)[.] .*$\", \"\\\\1\", sh), sub(\"^## S[0-9]+[.] \", \"\", sh))",
  "j <- grep(\"^\\\\[CC: list each supplementary section\", x); stopifnot(length(j) == 1)",
  "x <- c(x[seq_len(j - 1)], \"**Supplementary File 1** (Supplementary Material S1–S12)\", \"\", as.vector(rbind(slist, \"\")),",
  "       \"**Supplementary File 2** (online archive, for reviewers): full deviation log, verbatim historical text and internal reports\", x[(j + 1):length(x)])",
  "# ---------- 写出 ----------"), collapse = "\n"))
src <- rep1(src, 'writeLines(x, file.path("manuscript", "manuscript_v4.md"), useBytes = TRUE)', 'writeLines(x, file.path("manuscript", "manuscript_v6.md"), useBytes = TRUE)')
src <- rep1(src, 'od <- file.path("manuscript", "_v4_build"); dir.create(od, showWarnings = FALSE)', 'od <- file.path("manuscript", "_v6_build"); dir.create(od, showWarnings = FALSE)')
src <- rep1(src, 'sprintf("main text words including subheadings: %d", n_main_h),',
            'sprintf("main text words including subheadings: %d", n_main_h), sprintf("main text words including the ethics statement (first paragraph under Ethics and registration, %d words): %d", n_eth, n_main_all),')
src <- rep1(src, 'sprintf("main text words (Introduction to end of Discussion; no headings, no citation superscripts): %d (limit 3,000) %s"',
            'sprintf("main text words (Introduction to end of Discussion; no headings, no citation superscripts; excluding the ethics statement): %d (limit 3,000) %s"')
src <- rep1(src, 'message(sprintf("manuscript_v4.md written from %s;', 'message(sprintf("manuscript_v6.md written from %s;')
eval(parse(text = src, encoding = "UTF-8"))
