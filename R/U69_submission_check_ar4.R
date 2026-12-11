# ============================================================
# U69（R26 第 3 步）：投稿版读回核对的包装 —— 已提交的 R/U69_submission_check.R 一字不改，这里读入它的代码，做下面三处固定字符串替换（每处断言恰好一次）后执行
#   第一次运行（2026-11-08 00:31，生成链中）在第 55 行的断言处停下，没有写出结果；包装之后诊断出 T3 另有两处定位问题。三处都在核对的定位或解析，不在文稿：
#   1. AR4 跨两段：替换表 v2 中 AR4 的原文是摘要 Results 段的末句加上下一段的开头（" Return to the operating room was too rare to test.\n\n**Conclusions.**"），
#      新文是 "\n\n**Conclusions.**"，即删去 Results 段的末句；为使原文在 md 中恰好一次，两者都带上了下一段开头的「**Conclusions.**」。
#      T3 逐段比较，假定每处替换都在一段之内。改法：只对 AR4，去掉原文与新文共同的尾部 "\n\n**Conclusions.**"（先断言两者都以它结尾，去掉后都不含换行），
#      使 AR4 成为 Results 段内删去一句（新文为空）。
#   2. T1（标题）、T2（页眉）：投稿版的组装脚本按投稿版式重排标题页（R/U60_build_submission.R 第 43 行起，U64、U69 沿用）：标题不带「# 」，
#      页眉一行写作 "Running head: " 加取出的值；md 中是 "# …" 与 "**Running head (<50 characters):** …"。
#      改法：一般替换（MD、DD、W1 之外）的原文与新文，比较之前照组装脚本去掉行首的「# 」，并把「Running head (<50 characters):」换成「Running head:」（只影响 T1、T2）。
#   3. DD（讨论整节）的原文与新文都以「## Discussion」一行开头，而 docx 中比较的是「Discussion」标题之后、「Declarations」之前的段落；
#      MD 的原文与新文以方法一节内的小标题开头，不受影响。改法：DD 按段比较时去掉开头的「Discussion」一段。
#   判断要求都不变：各处原文仍须在 v16 的段落中恰好一次，替换后与 v17 逐字相同；讨论的其余各段仍须与 DD 的原文 / 新文逐段相同；没有解释的段落仍算不通过。
#   报告：output_safe/U69_submission_check.md（被包装脚本写出），本脚本在末尾另加一节「包装说明」
#   运行：Rscript --vanilla R/U69_submission_check_ar4.R
# ============================================================
f <- "R/U69_submission_check.R"; L <- readLines(f, encoding = "UTF-8", warn = FALSE); X <- paste(L, collapse = "\n")
stopifnot(length(L) == 124, length(system2("git", c("status", "--porcelain", "--", f), stdout = TRUE)) == 0)   # 与已提交的版本相同（工作区没有改动）
rep1 <- function(X, a, b) { P <- strsplit(X, a, fixed = TRUE)[[1]]; stopifnot(length(P) == 2); paste0(P[1], b, P[2]) }   # 原文恰好一次；不用 sub()：替换文字中有反斜杠
# 1. AR4
X <- rep1(X, 'JW <- which(J$id == "W1");',
  'JA <- which(J$id == "AR4"); SUF <- "\\n\\n**Conclusions.**"; stopifnot(length(JA) == 1, endsWith(J$old[JA], SUF), endsWith(J$new[JA], SUF)); J$old[JA] <- substr(J$old[JA], 1, nchar(J$old[JA]) - nchar(SUF)); J$new[JA] <- substr(J$new[JA], 1, nchar(J$new[JA]) - nchar(SUF)); stopifnot(!grepl("\\n", J$old[JA], fixed = TRUE), !nzchar(J$new[JA])); JW <- which(J$id == "W1");')
# 2. T1、T2
X <- rep1(X, 'OLD <- vapply(J$old, tx, "", USE.NAMES = FALSE); NEW <- vapply(J$new, tx, "", USE.NAMES = FALSE);',
  'tp <- function(s) { s <- sub("^#+ ", "", s); h <- "Running head (<50 characters):"; if (startsWith(s, h)) s <- paste0("Running head:", substring(s, nchar(h) + 1)); s }; OLD <- vapply(J$old, function(s) tp(tx(s)), "", USE.NAMES = FALSE); NEW <- vapply(J$new, function(s) tp(tx(s)), "", USE.NAMES = FALSE);')
# 3. DD 的节标题
X <- rep1(X, 'sec_ok <- function(P, a, b, s) { z <- txp(s);', 'sec_ok <- function(P, a, b, s) { z <- txp(s); if (startsWith(s, "## Discussion")) { stopifnot(z[1] == "Discussion"); z <- z[-1] };')
eval(parse(text = X, encoding = "UTF-8"), envir = globalenv())
R <- readLines(file.path("output_safe", "U69_submission_check.md"), encoding = "UTF-8", warn = FALSE)
writeLines(c(R, "", "## 包装说明（R/U69_submission_check_ar4.R）", "",
  "- 本报告由 `R/U69_submission_check_ar4.R` 运行已提交的 `R/U69_submission_check.R`（一字不改）写出。包装做三处替换，都只改 T3 的定位，判断要求不变：",
  "  1. AR4：比较之前去掉原文与新文共同的尾部「段落分隔 + **Conclusions.**」，使 AR4 成为摘要 Results 段内删去末句（新文为空）；",
  "  2. T1、T2：照投稿版组装脚本的标题页重排（`R/U60_build_submission.R` 第 43 行起），原文与新文去掉行首的「# 」，「Running head (<50 characters):」换成「Running head:」；",
  "  3. DD：按段比较时去掉开头的「Discussion」标题一段（docx 中比较的是标题之后的段落）。",
  "- 原因：第一次运行（2026-11-08 00:31）在「替换的原文与新文都不含换行」的断言处停下，没有写出结果（AR4 跨两段）；只做第 1 处时，T3 仍因第 2、3 处不通过。三处都在核对的定位，不在文稿。",
  "- 被包装的脚本在第一次运行之前已随代码包 r7 提交（200c72e）。照 R23b 第 4 条，已提交的检查项不在可以自行修改之列，所以 R26 在提交之前停下，这个包装等 Claude 决定是否采用（R26_待决定）。"),
  file.path("output_safe", "U69_submission_check.md"), useBytes = TRUE)
