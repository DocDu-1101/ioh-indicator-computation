# ============================================================
# U25e 第 5 项：正文 v5 → manuscript/manuscript_v5.md（manuscript_v4_draft_r7.md，MD5 断言）。读入 R/U25b_manuscript.R（不改），只填 [CC]：
#   Table 1（manuscript/tables_v5/Table1.md）、女性人数、字数与参考文献数（同 U25b 的算法），以及补充材料清单——分两部分：
#   Supplementary File 1 = Supplementary Material S1–S12（标题取自 manuscript/supplement_v5.md 的节标题），Supplementary File 2 = 在线档案（补充决定 v3 第 2 项）
#   正文的其余文字与数字不改；字数结果写到 manuscript/_v5_build/wordcount.txt。运行：Rscript R/U25e_manuscript.R（先运行 R/U25e_table1.R 与 R/U25e_supplement.R）
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25b_manuscript.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, 'x <- rd(src); md5 <- unname(tools::md5sum(src))',
            'stopifnot(basename(src) == "manuscript_v4_draft_r7.md"); x <- rd(src); md5 <- unname(tools::md5sum(src)); stopifnot(md5 == "a2b2909c44d05409b29cb9d26b4be94e")')
i <- grep('t1 <- rd(file.path("manuscript", "tables_v4", "Table1.md"))', src, fixed = TRUE); stopifnot(length(i) == 1); src[i] <- gsub('"tables_v4"', '"tables_v5"', src[i], fixed = TRUE)
src <- rep1(src, "# ---------- 写出 ----------", paste(c(
  "# ---------- U25e：补充材料清单（两部分） ----------",
  "sp <- rd(file.path(\"manuscript\", \"supplement_v5.md\")); spf <- cumsum(grepl(\"^```\", sp)) %% 2 == 1",
  "sh <- sp[!spf & grepl(\"^## S[0-9]+[.] \", sp)]; stopifnot(length(sh) == 12, identical(sub(\"^## (S[0-9]+)[.] .*$\", \"\\\\1\", sh), paste0(\"S\", 1:12)))",
  "slist <- sprintf(\"Supplementary Material %s: %s\", sub(\"^## (S[0-9]+)[.] .*$\", \"\\\\1\", sh), sub(\"^## S[0-9]+[.] \", \"\", sh))",
  "j <- grep(\"^\\\\[CC: list each supplementary section\", x); stopifnot(length(j) == 1)",
  "x <- c(x[seq_len(j - 1)], \"**Supplementary File 1** (Supplementary Material S1–S12)\", \"\", as.vector(rbind(slist, \"\")),",
  "       \"**Supplementary File 2** (online archive, for reviewers): full deviation log, verbatim historical text and internal reports\", x[(j + 1):length(x)])",
  "# ---------- 写出 ----------"), collapse = "\n"))
src <- rep1(src, 'writeLines(x, file.path("manuscript", "manuscript_v4.md"), useBytes = TRUE)', paste(c(
  "# U32 第 1 项之 1（Claude 的决定）：r7 的「0.84 (0.59–1.15)」是舍入错误（结果文件中为 0.8348），只替换这一处为「0.83 (0.59–1.15)」",
  "j <- grep(\"0.84 (0.59–1.15)\", x, fixed = TRUE); stopifnot(length(j) == 1, lengths(regmatches(x[j], gregexpr(\"0.84 (0.59–1.15)\", x[j], fixed = TRUE))) == 1); x[j] <- sub(\"0.84 (0.59–1.15)\", \"0.83 (0.59–1.15)\", x[j], fixed = TRUE)",
  'writeLines(x, file.path("manuscript", "manuscript_v5.md"), useBytes = TRUE)'), collapse = "\n"))
src <- rep1(src, 'od <- file.path("manuscript", "_v4_build"); dir.create(od, showWarnings = FALSE)', 'od <- file.path("manuscript", "_v5_build"); dir.create(od, showWarnings = FALSE)')
src <- rep1(src, 'message(sprintf("manuscript_v4.md written from %s;', 'message(sprintf("manuscript_v5.md written from %s;')
eval(parse(text = src, encoding = "UTF-8"))
