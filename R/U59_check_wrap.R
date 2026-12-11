# ============================================================
# U59（R21 第 4 节）：V8e、V8g 与 docx 核对按稿件 v12 重跑。读入 R/U51_check_wrap.R（不改）的代码，只换版本名：核对对象 *_v12.*、中间目录 _v12_build、Word 报告 U59_docx_word_*、
#   清单位置 checklist_locations_v12.csv（R/U59_checklists.R 新出）；V8e 的预设另读 R/U59_v8e_exp.R、V8g 的查找另读 R/U59_consistency_fix.R（存在时；只为 r21 改写的句子换提示语或查找，规则不改）
#   报告照旧写到原来的文件（99_verify 读它们）；v11b 的报告先另存为 *_v11b.*（只在还没有另存时）
#   运行：Rscript R/U59_check_wrap.R v8e | v8g | docx [日期]
# ============================================================
w <- readLines("R/U51_check_wrap.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s59 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N59 <- c(s59("v11b", "v12"), s59(r"("_v11\\1")", r"("_v11b\\1")"),s59("U51_docx_word_", "U59_docx_word_"), s59("U51，稿件", "U59，稿件"), s59("'U51_check_wrap_%s_swaps.txt'", "'U59_check_wrap_%s_swaps.txt'"),
  s59("checklist_locations_v11.csv", "checklist_locations_v12.csv"),
  s59(r"---('; source("R/U50_v8e_exp.R", local = TRUE, encoding = "UTF-8")' else '')---", r"---('; source("R/U50_v8e_exp.R", local = TRUE, encoding = "UTF-8")' else '', if (file.exists("R/U59_v8e_exp.R")) '; source("R/U59_v8e_exp.R", local = TRUE, encoding = "UTF-8")' else '')---"),
  s59(r"---(if (file.exists("R/U50_consistency_fix.R")) "source('R/U50_consistency_fix.R', local = TRUE, encoding = 'UTF-8')")---", r"---(if (file.exists("R/U50_consistency_fix.R")) "source('R/U50_consistency_fix.R', local = TRUE, encoding = 'UTF-8')", if (file.exists("R/U59_consistency_fix.R")) "source('R/U59_consistency_fix.R', local = TRUE, encoding = 'UTF-8')")---"))
stopifnot(N59 == c(10, 1, 1, 1, 1, 1, 1, 1), sum(grepl(r"("_v11b\\1")", w[code], fixed = TRUE)) == 1)          # 先换版本名，再换另存的后缀（顺序反了会把 v11b 的报告另存为 *_v12.*：12:04 的第一次运行就是这样，见 R21_summary.md）
stopifnot(!any(grepl("U51_|_v11[.]csv", w[code])), sum(grepl("v11b", w[code], fixed = TRUE)) == 1)
eval(parse(text = w, encoding = "UTF-8"))
