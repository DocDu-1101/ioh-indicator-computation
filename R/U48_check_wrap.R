# ============================================================
# U48（R18b，补充 02 第 1 节第 1、7 条与第 2 节）：V8e、V8g 与 docx 核对按稿件 v9b 重跑。读入 v8c 的核对脚本（R/U38_v8e_check.R、R/U38_consistency.R、R/U38_docx_check.R；都不改）
#   拼出的源代码，换核对对象的文件名（*_v8c.* → v9b）、Word 报告（U38_docx_word_* → U48_docx_word_*）与清单位置（checklist_locations_v8.csv → _v9b.csv），另做：
#   v8e：E6 的解析——「Supplementary Material S7 and S8」「S3–S5」中每个编号都算一次引用（补充 02 第 1 节第 1 条）；r18 的预设与关键语句见 R/U48_v8e_exp.R
#   v8g：r18 改写的句子按 R/U48_consistency_fix.R 替换查找的文字（数字与定义不变的才换），逐处记录
#   报告照旧写到原来的文件（99_verify 读它们）；v9 的报告先另存为 *_v9.*（只在还没有另存时）
#   运行：Rscript R/U48_check_wrap.R v8e | v8g | docx [日期]
# ============================================================
a <- commandArgs(TRUE); stopifnot(length(a) >= 1, a[1] %in% c("v8e", "v8g", "docx")); DT <- if (length(a) >= 2) a[2] else format(Sys.Date(), "%Y%m%d"); a <- a[1]
CFG <- list(v8e = list(f = "R/U38_v8e_check.R", v = "src", out = "output_safe/U25b_v8e_check.txt"),
            v8g = list(f = "R/U38_consistency.R", v = "y", out = "output_safe/U25g_consistency.md"),
            docx = list(f = "R/U38_docx_check.R", v = "y", out = c("output_safe/U25b_docx_check.txt", "output_safe/U25e_docx_check_archive.txt")))[[a]]
for (o in CFG$out) { b <- sub("([.][a-z]+)$", "_v9\\1", o); if (!file.exists(b) && file.exists(o)) stopifnot(file.copy(o, b)) }
u <- readLines(CFG$f, encoding = "UTF-8", warn = FALSE); k <- length(u); stopifnot(grepl(sprintf("^eval\\(parse\\(text = %s", CFG$v), u[k]))
SW <- c("manuscript_v8c.md" = "manuscript_v9b.md", "supplement_v8c.md" = "supplement_v9b.md", "online_archive_v8c.md" = "online_archive_v9b.md",
        "checklist_locations_v8.csv" = "checklist_locations_v9b.csv", "_v8c_build" = "_v9b_build", "\"manuscript_v8c\"" = "\"manuscript_v9b\"", "\"supplement_v8c\"" = "\"supplement_v9b\"", "\"online_archive_v8c\"" = "\"online_archive_v9b\"")
if (a == "docx") SW <- c("U38，稿件 v8c" = "U48，稿件 v9b", "v8c" = "v9b", "U38_docx_word_" = "U48_docx_word_", "20261027" = DT)
EXTRA <- character()
if (a == "v8e") EXTRA <- c(
  r"---(src <- gsub('SPAN <- "Supplementary Material S[0-9]+(?:–S[0-9]+)?"', 'SPAN <- "Supplementary Material S[0-9]+(?:–S[0-9]+)?(?:(?:, and |, | and )S[0-9]+(?:–S[0-9]+)?)*"', src, fixed = TRUE))---",
  r"---(src <- gsub('r <- as.integer(regmatches(tk[q], gregexpr("[0-9]+", tk[q]))[[1]]); ss <- if (length(r) == 2) r[1]:r[2] else r', 'ss <- unlist(lapply(regmatches(tk[q], gregexpr("S[0-9]+(?:–S[0-9]+)?", tk[q], perl = TRUE))[[1]], function(w) { r <- as.integer(regmatches(w, gregexpr("[0-9]+", w))[[1]]); if (length(r) == 2) r[1]:r[2] else r }))', src, fixed = TRUE))---",
  r"---(stopifnot(sum(grepl("(?:(?:, and |, | and )S[0-9]+", src, fixed = TRUE)) == 1, sum(grepl("ss <- unlist(lapply(regmatches(tk[q]", src, fixed = TRUE)) == 1))---",
  r"---(if (file.exists("R/U48_v8e_exp.R")) src <- sub('source("R/U38_v8e_exp.R", local = TRUE, encoding = "UTF-8")', 'source("R/U38_v8e_exp.R", local = TRUE, encoding = "UTF-8"); source("R/U48_v8e_exp.R", local = TRUE, encoding = "UTF-8")', src, fixed = TRUE))---")
if (a == "v8g" && file.exists("R/U48_consistency_fix.R")) EXTRA <- "source('R/U48_consistency_fix.R', local = TRUE, encoding = 'UTF-8')"
u <- c(u[-k], if (a == "docx") "for (s in names(SW)) U36X <- gsub(s, SW[[s]], U36X, fixed = TRUE)",
  sprintf("N48 <- sapply(names(SW), function(s) sum(lengths(regmatches(%s, gregexpr(s, %s, fixed = TRUE))))); for (s in names(SW)) %s <- gsub(s, SW[[s]], %s, fixed = TRUE)", CFG$v, CFG$v, CFG$v, CFG$v),
  sprintf("writeLines(sprintf('%%d\\t%%s', N48, names(SW)), file.path('manuscript', '_v9b_build', 'U48_check_wrap_%s_swaps.txt'), useBytes = TRUE)", a), EXTRA,
  sprintf("stopifnot(!any(grepl('(manuscript|supplement|online_archive)_v8c[.](md|docx)', %s)))", CFG$v), u[k])
eval(parse(text = u, encoding = "UTF-8"))
