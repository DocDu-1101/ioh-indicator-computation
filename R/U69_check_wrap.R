# ============================================================
# U69（R26 指令第 7 步）：V8e、V8g 按稿件 v17 重跑。由 R/U66_check_wrap.R 复制：读入 R/U51_check_wrap.R（不改）的代码，只换版本名：核对对象 *_v17.*、中间目录 _v17_build、Word 报告 U69_docx_word_*；
#   清单位置用 R/U69_checklists.R 新出的 checklist_locations_v17.csv；
#   V8e 的预设另读 R/U59、U60、U62_v8e_exp.R 与 R/U64、U66、U69_v8e_exp.R（存在时），V8g 的查找另读 R/U59、U60、U62_consistency_fix.R 与 R/U64、U66、U69_consistency_fix.R（存在时；只为改写的句子换提示语或查找，规则不改）
#   报告照旧写到原来的文件（99_verify 读它们）；另存的后缀照 U62 仍是 *_v13.*（已存在，所以不再另存，也不覆盖）；v16 的报告另有副本 U66_v8e_check.txt、U66_v8g_check.md
#   运行：Rscript R/U69_check_wrap.R v8e | v8g
# ============================================================
w <- readLines("R/U51_check_wrap.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s60 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N60 <- c(s60("v11b", "v17"), s60(r"("_v11\\1")", r"("_v13\\1")"), s60("U51_docx_word_", "U69_docx_word_"), s60("U51，稿件", "U69，稿件"), s60("'U51_check_wrap_%s_swaps.txt'", "'U69_check_wrap_%s_swaps.txt'"),
  s60("checklist_locations_v11.csv", "checklist_locations_v17.csv"),
  s60(r"---('; source("R/U50_v8e_exp.R", local = TRUE, encoding = "UTF-8")' else '')---", r"---('; source("R/U50_v8e_exp.R", local = TRUE, encoding = "UTF-8")' else '', '; source("R/U59_v8e_exp.R", local = TRUE, encoding = "UTF-8")', '; source("R/U60_v8e_exp.R", local = TRUE, encoding = "UTF-8")', '; source("R/U62_v8e_exp.R", local = TRUE, encoding = "UTF-8")', if (file.exists("R/U64_v8e_exp.R")) '; source("R/U64_v8e_exp.R", local = TRUE, encoding = "UTF-8")' else '', if (file.exists("R/U66_v8e_exp.R")) '; source("R/U66_v8e_exp.R", local = TRUE, encoding = "UTF-8")' else '', if (file.exists("R/U69_v8e_exp.R")) '; source("R/U69_v8e_exp.R", local = TRUE, encoding = "UTF-8")' else '')---"),
  s60(r"---(if (file.exists("R/U50_consistency_fix.R")) "source('R/U50_consistency_fix.R', local = TRUE, encoding = 'UTF-8')")---", r"---(if (file.exists("R/U50_consistency_fix.R")) "source('R/U50_consistency_fix.R', local = TRUE, encoding = 'UTF-8')", "source('R/U59_consistency_fix.R', local = TRUE, encoding = 'UTF-8')", "source('R/U60_consistency_fix.R', local = TRUE, encoding = 'UTF-8')", "source('R/U62_consistency_fix.R', local = TRUE, encoding = 'UTF-8')", if (file.exists("R/U64_consistency_fix.R")) "source('R/U64_consistency_fix.R', local = TRUE, encoding = 'UTF-8')", if (file.exists("R/U66_consistency_fix.R")) "source('R/U66_consistency_fix.R', local = TRUE, encoding = 'UTF-8')", if (file.exists("R/U69_consistency_fix.R")) "source('R/U69_consistency_fix.R', local = TRUE, encoding = 'UTF-8')")---"))
stopifnot(N60 == c(10, 1, 1, 1, 1, 1, 1, 1), sum(grepl(r"("_v13\\1")", w[code], fixed = TRUE)) == 1)          # 先换版本名，再换另存的后缀（同 U59）
stopifnot(!any(grepl("U51_|_v11[.]csv|v11b", w[code])), commandArgs(TRUE)[1] %in% c("v8e", "v8g"))
eval(parse(text = w, encoding = "UTF-8"))
