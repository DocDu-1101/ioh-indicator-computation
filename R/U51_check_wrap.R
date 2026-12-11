# ============================================================
# U51（R20b，补充 02 第 2 节）：V8e、V8g 与 docx 核对按稿件 v11b 重跑。由 R/U50_check_wrap.R 只换版本名得到：核对对象 *_v11b.*、Word 报告 U51_docx_word_*，清单位置改用 R/U51_checklists.R 新出的 checklist_locations_v11.csv
#   （其余同 U50：读入 v8c 的核对脚本，都不改；V8e 的预设与 V8g 的查找按 r20：R/U48、U49、U50 的增改，正文与 v11 相同，不另加）
#   报告照旧写到原来的文件（99_verify 读它们）；v11 的报告先另存为 *_v11.*（只在还没有另存时）
#   运行：Rscript R/U51_check_wrap.R v8e | v8g | docx [日期]
# ============================================================
a <- commandArgs(TRUE); stopifnot(length(a) >= 1, a[1] %in% c("v8e", "v8g", "docx")); DT <- if (length(a) >= 2) a[2] else format(Sys.Date(), "%Y%m%d"); a <- a[1]
CFG <- list(v8e = list(f = "R/U38_v8e_check.R", v = "src", out = "output_safe/U25b_v8e_check.txt"),
            v8g = list(f = "R/U38_consistency.R", v = "y", out = "output_safe/U25g_consistency.md"),
            docx = list(f = "R/U38_docx_check.R", v = "y", out = c("output_safe/U25b_docx_check.txt", "output_safe/U25e_docx_check_archive.txt")))[[a]]
for (o in CFG$out) { b <- sub("([.][a-z]+)$", "_v11\\1", o); if (!file.exists(b) && file.exists(o)) stopifnot(file.copy(o, b)) }
u <- readLines(CFG$f, encoding = "UTF-8", warn = FALSE); k <- length(u); stopifnot(grepl(sprintf("^eval\\(parse\\(text = %s", CFG$v), u[k]))
SW <- c("manuscript_v8c.md" = "manuscript_v11b.md", "supplement_v8c.md" = "supplement_v11b.md", "online_archive_v8c.md" = "online_archive_v11b.md",
        "checklist_locations_v8.csv" = "checklist_locations_v11.csv", "_v8c_build" = "_v11b_build", "\"manuscript_v8c\"" = "\"manuscript_v11b\"", "\"supplement_v8c\"" = "\"supplement_v11b\"", "\"online_archive_v8c\"" = "\"online_archive_v11b\"")
if (a == "docx") SW <- c("U38，稿件 v8c" = "U51，稿件 v11b", "v8c" = "v11b", "U38_docx_word_" = "U51_docx_word_", "20261027" = DT)
EXTRA <- character()
if (a == "v8e") EXTRA <- c(
  r"---(src <- gsub('SPAN <- "Supplementary Material S[0-9]+(?:–S[0-9]+)?"', 'SPAN <- "Supplementary Material S[0-9]+(?:–S[0-9]+)?(?:(?:, and |, | and )S[0-9]+(?:–S[0-9]+)?)*"', src, fixed = TRUE))---",
  r"---(src <- gsub('r <- as.integer(regmatches(tk[q], gregexpr("[0-9]+", tk[q]))[[1]]); ss <- if (length(r) == 2) r[1]:r[2] else r', 'ss <- unlist(lapply(regmatches(tk[q], gregexpr("S[0-9]+(?:–S[0-9]+)?", tk[q], perl = TRUE))[[1]], function(w) { r <- as.integer(regmatches(w, gregexpr("[0-9]+", w))[[1]]); if (length(r) == 2) r[1]:r[2] else r }))', src, fixed = TRUE))---",
  r"---(stopifnot(sum(grepl("(?:(?:, and |, | and )S[0-9]+", src, fixed = TRUE)) == 1, sum(grepl("ss <- unlist(lapply(regmatches(tk[q]", src, fixed = TRUE)) == 1))---",
  r"---(src <- sub('source("R/U38_v8e_exp.R", local = TRUE, encoding = "UTF-8")', paste0('source("R/U38_v8e_exp.R", local = TRUE, encoding = "UTF-8"); source("R/U48_v8e_exp.R", local = TRUE, encoding = "UTF-8"); source("R/U49_v8e_exp.R", local = TRUE, encoding = "UTF-8")', if (file.exists("R/U50_v8e_exp.R")) '; source("R/U50_v8e_exp.R", local = TRUE, encoding = "UTF-8")' else ''), src, fixed = TRUE))---")
if (a == "v8g") EXTRA <- c("source('R/U48_consistency_fix.R', local = TRUE, encoding = 'UTF-8')", "source('R/U49_consistency_fix.R', local = TRUE, encoding = 'UTF-8')", if (file.exists("R/U50_consistency_fix.R")) "source('R/U50_consistency_fix.R', local = TRUE, encoding = 'UTF-8')")
u <- c(u[-k], if (a == "docx") "for (s in names(SW)) U36X <- gsub(s, SW[[s]], U36X, fixed = TRUE)",
  sprintf("N50 <- sapply(names(SW), function(s) sum(lengths(regmatches(%s, gregexpr(s, %s, fixed = TRUE))))); for (s in names(SW)) %s <- gsub(s, SW[[s]], %s, fixed = TRUE)", CFG$v, CFG$v, CFG$v, CFG$v),
  sprintf("writeLines(sprintf('%%d\\t%%s', N50, names(SW)), file.path('manuscript', '_v11b_build', 'U51_check_wrap_%s_swaps.txt'), useBytes = TRUE)", a), EXTRA,
  sprintf("stopifnot(!any(grepl('(manuscript|supplement|online_archive)_v8c[.](md|docx)', %s)))", CFG$v), u[k])
eval(parse(text = u, encoding = "UTF-8"))
