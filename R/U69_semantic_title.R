# ============================================================
# U69（R26 第 7 步）：语义核对的包装 —— 已提交的 R/U69_semantic.R 一字不改，这里读入它的代码，做下面一处固定字符串替换（断言恰好一次）后执行
#   原因：第一次运行（2026-11-08 00:34，生成链中）第 1 项不通过：T1（标题）与 T2（页眉）在 docx 中找到 0 次。
#     md 中的写法是 "# Computation rules …"（一级标题标记）与 "**Running head (<50 characters):** Computing a hypotension quality indicator"；
#     投稿版的组装脚本按投稿版式重排标题页（R/U60_build_submission.R 第 43 行起，U64、U69 沿用）：标题不带「# 」，页眉一行写作 "**Running head:** " 加取出的值。
#     docx 中实际是 "Computation rules and record coverage …" 与 "Running head: Computing a hypotension quality indicator"，新文都在、原文都不在。
#     原因在核对的定位（没有照组装脚本的标题页重排换写法），不在文稿。
#   改法：第 1 项中一般替换（MD、DD、W1 之外）的新句与旧句，比较之前再做两处与组装脚本相同的标题页换写：去掉行首的「# 」；
#     「Running head (<50 characters):」换成「Running head:」。只影响 T1、T2 两条（其余各条不以这两种写法开头）。
#     判断要求不变：新句须在 docx 中、旧句（新句之外）须不在。
#   报告：output_safe/U69_semantic.md（被包装脚本写出），本脚本在末尾另加一节「包装说明」
#   运行：Rscript --vanilla R/U69_semantic_title.R
# ============================================================
f <- "R/U69_semantic.R"; L <- readLines(f, encoding = "UTF-8", warn = FALSE); X <- paste(L, collapse = "\n")
stopifnot(length(L) == 126, length(system2("git", c("status", "--porcelain", "--", f), stdout = TRUE)) == 0)   # 与已提交的版本相同（工作区没有改动）
a <- "nw <- nz(tx(mdp(J$new[i]))); ol <- nz(tx(mdp(J$old[i])));"
b <- "tp <- function(s) { s <- sub(\"^#+ \", \"\", s); h <- \"Running head (<50 characters):\"; if (startsWith(s, h)) s <- paste0(\"Running head:\", substring(s, nchar(h) + 1)); s }; nw <- nz(tp(tx(mdp(J$new[i])))); ol <- nz(tp(tx(mdp(J$old[i]))));"
P <- strsplit(X, a, fixed = TRUE)[[1]]; stopifnot(length(P) == 2); X <- paste0(P[1], b, P[2])   # 原文恰好一次
# 第 2 处（2026-11-08 00:5x 加）：报告抬头把对象写成 manuscript_v16.docx、supplement_v16.docx（从 R/U66_semantic.R 复制时漏改；所记的 MD5 是 DM、DS 即 v17 文件的），
#   99_verify V70a 找「manuscript_v17.docx（MD5 …）」。只改抬头的文件名，核对内容不变
a2 <- "对象：manuscript_v16.docx（MD5 %s）、supplement_v16.docx（MD5 %s）"; b2 <- "对象：manuscript_v17.docx（MD5 %s）、supplement_v17.docx（MD5 %s）"
P <- strsplit(X, a2, fixed = TRUE)[[1]]; stopifnot(length(P) == 2); X <- paste0(P[1], b2, P[2])
stopifnot(grepl('DM <- file.path(MS, "manuscript_v17.docx"); DS <- file.path(MS, "supplement_v17.docx")', X, fixed = TRUE))   # 所记 MD5 的文件确是 v17
eval(parse(text = X, encoding = "UTF-8"), envir = globalenv())
R <- readLines(file.path("output_safe", "U69_semantic.md"), encoding = "UTF-8", warn = FALSE)
writeLines(c(R, "", "## 包装说明（R/U69_semantic_title.R）", "",
  "- 本报告由 `R/U69_semantic_title.R` 运行已提交的 `R/U69_semantic.R`（一字不改）写出。包装只做一处替换：第 1 项中一般替换的新句与旧句，比较之前照投稿版组装脚本的标题页重排（`R/U60_build_submission.R` 第 43 行起）去掉行首的「# 」，并把「Running head (<50 characters):」换成「Running head:」。只影响 T1、T2。",
  "- 第 2 处替换：报告抬头的「对象：manuscript_v16.docx（MD5 …）、supplement_v16.docx（MD5 …）」改为 v17 的文件名（从 U66 版复制时漏改；所记的 MD5 一直是 v17 文件的）。99_verify V70a 按「manuscript_v17.docx（MD5 …）」查找。",
  "- 原因：第一次运行（2026-11-08 00:34）第 1 项中 T1、T2 在 docx 中找到 0 次；docx 中实际是不带「# 」的标题与「Running head: Computing a hypotension quality indicator」。原因在核对的定位，不在文稿；判断要求没有放宽。第一次的报告另存为 `manuscript/_v17_build/U69_semantic_firstrun.md`。",
  "- 被包装的脚本与读它的 99_verify V70a 都在第一次运行之前随代码包 r7 提交（200c72e）。照 R23b 第 4 条，已提交的检查项不在可以自行修改之列，所以 R26 在提交之前停下，这个包装等 Claude 决定是否采用。"),
  file.path("output_safe", "U69_semantic.md"), useBytes = TRUE)
