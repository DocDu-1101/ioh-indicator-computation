# ============================================================
# U59（R21 第 4 节）：U46 的核对（汉字、V44、文献、字数）按稿件 v12 重跑。读入 R/U51_reuse.R（不改）的代码，只换版本名：核对对象 *_v12.*、中间目录 _v12_build、Word 报告 U59_docx_word_*、
#   报告 U59_*；v11b 的汉字报告先另存为 _v11b（只在还没有另存时）。检查内容与判断规则不变（v44 的两处另加同 U51）
#   运行：Rscript --vanilla R/U59_reuse.R han | v44 | ref | wc
# ============================================================
w <- readLines("R/U51_reuse.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s59 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N59 <- c(s59("v11b", "v12"), s59("han_check_v11.txt", "han_check_v11b.txt"), s59("U51_docx_word_", "U59_docx_word_"), s59("U51_v44_check.md", "U59_v44_check.md"), s59("U51_ref_check.md", "U59_ref_check.md"),
  s59("U51_supp_record.rds", "U59_supp_record.rds"), s59('"U51 汉字核对"', '"U59 汉字核对"'), s59("R/U51_reuse.R han，包装 R/U46_han_check.R、", "R/U59_reuse.R han，包装 R/U51_reuse.R、R/U46_han_check.R、"))
stopifnot(N59 == c(7, 2, 1, 1, 1, 1, 1, 1))                                                       # 先换版本名，再换另存的后缀（同 R/U59_check_wrap.R）
k <- which(w == "N <- integer()"); stopifnot(length(k) == 1)                                       # 字数报告第 1 行的来源说明：U46 写的是 r18（v9 时的底稿），按版本名换成 r21（只改这一处说明文字）
w <- append(w, r"---(if (a == "wc") SW <- c(SW, "text of manuscript/v4_input/manuscript_v4_draft_r18.md" = "text of manuscript/v4_input/manuscript_v4_draft_r21.md"))---", after = k - 1); code <- !startsWith(w, "#")
stopifnot(!any(grepl("U51", gsub("包装 R/U51_reuse.R、", "", w[code], fixed = TRUE))),sum(grepl("han_check_v11b.txt", w[code], fixed = TRUE)) == 1)
eval(parse(text = w, encoding = "UTF-8"))
