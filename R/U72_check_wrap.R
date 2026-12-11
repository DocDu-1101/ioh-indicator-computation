# ============================================================
# U72（v18 试组装第 8 步）：V8e、V8g 按稿件 v18-pre 重跑。读入 R/U69_check_wrap.R（不改）的代码，只换版本名（每处断言次数）：核对对象 *_v18pre.*、中间目录 _v18_build、Word 报告 U72_docx_word_*、
#   清单位置 checklist_locations_v18.csv（R/U72_checklists.R）、替换记录 U72_check_wrap_*_swaps.txt；V8e 的预设另读 R/U72_v8e_exp.R、V8g 的查找另读 R/U72_consistency_fix.R（存在时；只为 r30b 改写的句子换提示语或查找，规则不改）
#   报告照旧写到原来的文件（99_verify 读它们）；另存的后缀照 U62 仍是 *_v13.*（已存在，所以不再另存，也不覆盖）；v17 的报告另有副本 U69_v8e_check.txt、U69_v8g_check.md
#   运行：Rscript R/U72_check_wrap.R v8e | v8g（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
z <- readLines("R/U69_check_wrap.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(z, "#")
sz <- function(a, b) { k <- sum(lengths(regmatches(z[code], gregexpr(a, z[code], fixed = TRUE)))); if (k != 1) stop("不是恰好一次：", a); z[code] <<- gsub(a, b, z[code], fixed = TRUE) }
sz('s60("v11b", "v17")', 's60("v11b", "v18pre"), s60("_v18pre_build", "_v18_build")')
sz('stopifnot(N60 == c(10, 1, 1, 1, 1, 1, 1, 1)', 'stopifnot(N60 == c(10, 2, 1, 1, 1, 1, 1, 1, 1)')   # _v11b_build 在 U51 的代码中出现两次（替换记录与 Word 报告的路径）
sz('s60("U51_docx_word_", "U69_docx_word_")', 's60("U51_docx_word_", "U72_docx_word_")')
sz('s60("U51，稿件", "U69，稿件")', 's60("U51，稿件", "U72，稿件")')
sz("'U69_check_wrap_%s_swaps.txt'", "'U72_check_wrap_%s_swaps.txt'")
sz('"checklist_locations_v17.csv")', '"checklist_locations_v18.csv")')
sz(r"---(if (file.exists("R/U69_v8e_exp.R")) '; source("R/U69_v8e_exp.R", local = TRUE, encoding = "UTF-8")' else '')---",
   r"---(if (file.exists("R/U69_v8e_exp.R")) '; source("R/U69_v8e_exp.R", local = TRUE, encoding = "UTF-8")' else '', if (file.exists("R/U72_v8e_exp.R")) '; source("R/U72_v8e_exp.R", local = TRUE, encoding = "UTF-8")' else '')---")
sz(r"---(if (file.exists("R/U69_consistency_fix.R")) "source('R/U69_consistency_fix.R', local = TRUE, encoding = 'UTF-8')")---",
   r"---(if (file.exists("R/U69_consistency_fix.R")) "source('R/U69_consistency_fix.R', local = TRUE, encoding = 'UTF-8')", if (file.exists("R/U72_consistency_fix.R")) "source('R/U72_consistency_fix.R', local = TRUE, encoding = 'UTF-8')")---")
stopifnot(!any(grepl("U69_docx_word_|checklist_locations_v17|U69_check_wrap_", z[code])))
# V8e：改动稿 S-25 与 r30b 的名称（"Supplement S…"；参考文献后的小标题 "Supplementary Digital Content"，列表行为 "S1: …"）。只换名称，核对规则不变；接在 U51 的 V8e 增改之后（每处断言至少一次）
V8E72 <- c(
  r"---(stopifnot(sum(grepl('ms == "## Supplementary material"', src, fixed = TRUE)) == 1); src <- gsub('ms == "## Supplementary material"', 'ms == "## Supplementary Digital Content"', src, fixed = TRUE))---",
  r"---(stopifnot(sum(grepl('"^Supplementary Material S[0-9]+: "', src, fixed = TRUE)) == 1); src <- gsub('"^Supplementary Material S[0-9]+: "', '"^S[0-9]+: "', src, fixed = TRUE))---",
  r"---(stopifnot(sum(grepl('sprintf("Supplementary Material %s: %s"', src, fixed = TRUE)) == 1); src <- gsub('sprintf("Supplementary Material %s: %s"', 'sprintf("%s: %s"', src, fixed = TRUE))---",
  r"---(stopifnot(sum(grepl('sub("Supplementary Material ", "", r)', src, fixed = TRUE)) >= 1); src <- gsub('sub("Supplementary Material ", "", r)', 'sub("Supplements? ", "", r)', src, fixed = TRUE))---",
  r"---(stopifnot(sum(grepl('grepl("^Supplementary Material ", l)', src, fixed = TRUE)) >= 1); src <- gsub('grepl("^Supplementary Material ", l)', 'grepl("^Supplement ", l)', src, fixed = TRUE))---",
  r"---(stopifnot(sum(grepl('Supplementary Material S[0-9', src, fixed = TRUE)) >= 1); src <- gsub('Supplementary Material S[0-9', 'Supplements? S[0-9', src, fixed = TRUE))---",
  # E5：S-25 之后没有 "Supplementary File 1" 一行，补充材料以参考文献后的小标题 "Supplementary Digital Content" 标明（列表的其余规则不变）
  r"---(stopifnot(sum(grepl('Supplementary File 1', src, fixed = TRUE)) == 1); src <- sub('"[^"]*Supplementary File 1[^"]*", LS\\)', '"^## Supplementary Digital Content$", LS)', src))---",
  # E9：标题页按须知重排（通讯作者在前），文题是全文唯一的一级标题、在前 5 行之内；清单位置可指向补充材料中的图（如 Figure S10.2a，改动稿 S-12），按图注是否存在核对
  r"---(stopifnot(sum(grepl('if (l == "Title") return(grepl("^# ", ms[1]))', src, fixed = TRUE)) == 1); src <- gsub('if (l == "Title") return(grepl("^# ", ms[1]))', 'if (l == "Title") return(sum(grepl("^# ", ms)) == 1 && which(grepl("^# ", ms)) <= 5)', src, fixed = TRUE))---",
  r"---(k9 <- grep('if (grepl("^Fig[.] [0-9]$", l))', src, fixed = TRUE); stopifnot(length(k9) == 1); src <- append(src, '  if (grepl("^Figure S[0-9]+[.][0-9]+[a-z]$", l)) return(any(startsWith(sp, paste0("**", l, ".**"))))', after = k9 - 1))---")
kz <- which(startsWith(z, "eval(parse(text = w")); stopifnot(length(kz) == 1)
z <- append(z, r"---(kx <- which(startsWith(w, 'if (a == "v8g") EXTRA <- c(')); stopifnot(length(kx) == 1); w <- append(w, sprintf('if (a == "v8e") EXTRA <- c(EXTRA, %s)', paste(deparse(V8E72, width.cutoff = 500L), collapse = "")), after = kx - 1))---", after = kz - 1)
eval(parse(text = z, encoding = "UTF-8"))
