# ============================================================
# U69（R26）：U46 的核对（汉字、V44、文献、字数）按稿件 v17 重跑。由 R/U66_reuse.R 复制：读入 R/U51_reuse.R（不改）的代码，只换版本名：核对对象 *_v17.*、中间目录 _v17_build、
#   Word 报告 U69_docx_word_*、报告 U69_*；v16 的汉字报告先另存为 _v16（只在还没有另存时）。检查内容与判断规则不变（v44 的两处另加同 U51；A13 范围止于 A14 之前，同 U60；S11.8 范围截到下一个同级或更高级标题之前，同 U66，补充 04 批准）
#   字数报告第 1 行的来源说明：v17 的底稿 r26b
#   运行：Rscript --vanilla R/U69_reuse.R han | v44 | ref | wc
# ============================================================
w <- readLines("R/U51_reuse.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s60 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N60 <- c(s60("v11b", "v17"), s60("han_check_v11.txt", "han_check_v16.txt"), s60("U51_docx_word_", "U69_docx_word_"), s60("U51_v44_check.md", "U69_v44_check.md"), s60("U51_ref_check.md", "U69_ref_check.md"),
  s60("U51_supp_record.rds", "U69_supp_record.rds"), s60('"U51 汉字核对"', '"U69 汉字核对"'), s60("R/U51_reuse.R han，包装 R/U46_han_check.R、", "R/U69_reuse.R han，包装 R/U51_reuse.R、R/U46_han_check.R、"))
stopifnot(N60 == c(7, 2, 1, 1, 1, 1, 1, 1))                                                       # 先换版本名，再换另存的后缀（同 U59）
k <- which(w == "N <- integer()"); stopifnot(length(k) == 1)
w <- append(w, r"---(if (a == "wc") SW <- c(SW, "text of manuscript/v4_input/manuscript_v4_draft_r18.md" = "text of manuscript/v4_input/manuscript_v4_draft_r26b_20261107.md"))---", after = k - 1); code <- !startsWith(w, "#")
stopifnot(!any(grepl("U51", gsub("包装 R/U51_reuse.R、", "", w[code], fixed = TRUE))), sum(grepl("han_check_v16.txt", w[code], fixed = TRUE)) == 1)
# R22b 补充 01：在线档案 v13 在 A13 之后加了 A14。V44 原先把「A13 到文件末尾」都当作 U44 的表（R/U46_v44_check.R 第 56 行），A14 的两张表因此被算进去；
#   只把 A13 的范围改为止于 A14 之前（判断规则与预期文字不变）。这个替换插在 U51 对 v44 的四处另加之前，使 U51「最后四处各恰好一次」的断言照旧只覆盖那四处；本替换另断言恰好一次
A13OLD <- 'x = ARC[one(ARC, startsWith(ARC, "## A13. ")):length(ARC)]'; A13NEW <- 'x = ARC[one(ARC, startsWith(ARC, "## A13. ")):(if (any(startsWith(ARC, "## A14. "))) one(ARC, startsWith(ARC, "## A14. ")) - 1L else length(ARC))]'
kv <- which(startsWith(w, 'if (a == "v44") SW <- c(SW,')); stopifnot(length(kv) == 1)
q60 <- function(s) encodeString(s, quote = "\"")                                               # 带转义的字符串字面量
w <- append(w, sprintf("if (a == \"v44\") SW <- c(SW, setNames(%s, %s))", q60(A13NEW), q60(A13OLD)), after = kv - 1)
kf <- which(startsWith(w, "for (s in names(SW)) {")); stopifnot(length(kf) == 1)
w <- append(w, sprintf("if (a == \"v44\") stopifnot(N[[%s]] == 1)", q60(A13OLD)), after = kf)
# R25（U66）：补充材料 v16 在 S11.8 之后插入了 S11.9（U65）。V44 原先把「S11.8 到 ## S12.」都当作 S11.8（R/U46_v44_check.R 第 33 行），S11.9 的 10 张表因此被算进 S11.8（第 1 次运行 16:36：表数 31 / 21，
#   报告另存为 manuscript/_v16_build/U66_v44_firstrun_without_s119_fix.md）。同 R22b 补充 01 对 A13 / A14 的处理：只把 S11.8 的范围改为止于 S11.9 之前（不存在 S11.9 时照旧到 ## S12.；判断规则与预期文字不变）。
#   V44 是已提交的检查：第 1 次运行后写进 R25_待决定.md，监督在 R25 补充 04 第 2 节批准，写法为「截到下一个同级或更高级标题（"### " 或 "## "）之前」（下面 S8NEW 即此写法）
S8OLD <- 's8 <- SUP[one(SUP, startsWith(SUP, "### S11.8 ")):(one(SUP, startsWith(SUP, "## S12. ")))]'
S8NEW <- 's8 <- SUP[one(SUP, startsWith(SUP, "### S11.8 ")):{ i8 <- one(SUP, startsWith(SUP, "### S11.8 ")); i8 + which(startsWith(SUP[-seq_len(i8)], "### ") | startsWith(SUP[-seq_len(i8)], "## "))[1] - 1L }]'
kv2 <- which(startsWith(w, 'if (a == "v44") SW <- c(SW, setNames(')); stopifnot(length(kv2) == 1)
w <- append(w, sprintf("if (a == \"v44\") SW <- c(SW, setNames(%s, %s))", q60(S8NEW), q60(S8OLD)), after = kv2)
kf2 <- which(startsWith(w, "for (s in names(SW)) {")); stopifnot(length(kf2) == 1)
w <- append(w, sprintf("if (a == \"v44\") stopifnot(N[[%s]] == 1)", q60(S8OLD)), after = kf2)
eval(parse(text = w, encoding = "UTF-8"))
