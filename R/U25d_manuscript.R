# ============================================================
# U25d 第 2 项：正文 v4 → manuscript/manuscript_v4.md（v4_input 中编号最大的正文，即 r4）。读入 R/U25b_manuscript.R（不改），在「写出」之前追加两步，其余原样执行：
#   1. [CC] 补充材料清单：由 manuscript/supplement_v4.md 的节标题（## S<n>. <title>，代码块外）生成「Supplementary Material S<n>: <title>」，每节一段，
#      放在 Declarations 之后的「Supplementary material」一节（字数只算 Introduction 至 Discussion，不含这一节）
#   2. 参考文献 21（Chen 2026）的 [CC]：2026-10-24 用内置浏览器只读查 PubMed（PMID 42772411，「2026 Sep 22:101913 … Online ahead of print」）
#      与期刊页面（ScienceDirect，「Available online 22 September 2026」），都还没有卷期页码，所以按指令删去方括号，保留「2026:101913」与 DOI
#   运行：Rscript R/U25d_manuscript.R（先运行 R/U25d_supplement.R 与 R/U25d_table1.R）
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25b_manuscript.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, "# ---------- 写出 ----------", paste(c(
  "# ---------- U25d：补充材料清单与参考文献 21 ----------",
  "sp <- rd(file.path(\"manuscript\", \"supplement_v4.md\")); spf <- cumsum(grepl(\"^```\", sp)) %% 2 == 1",
  "sh <- sp[!spf & grepl(\"^## S[0-9]+[.] \", sp)]; stopifnot(length(sh) == 14, identical(sub(\"^## (S[0-9]+)[.] .*$\", \"\\\\1\", sh), paste0(\"S\", 1:14)))",
  "slist <- sprintf(\"Supplementary Material %s: %s\", sub(\"^## (S[0-9]+)[.] .*$\", \"\\\\1\", sh), sub(\"^## S[0-9]+[.] \", \"\", sh))",
  "j <- grep(\"^\\\\[CC: list each supplementary section\", x); stopifnot(length(j) == 1)",
  "x <- c(x[seq_len(j - 1)], as.vector(rbind(slist, \"\"))[-2 * length(slist)], x[(j + 1):length(x)])",
  "j <- grep(\" [CC: volume and pages if assigned]\", x, fixed = TRUE); stopifnot(length(j) == 1, grepl(\"^21\\\\. Chen R\", x[j]))",
  "x[j] <- sub(\" [CC: volume and pages if assigned]\", \"\", x[j], fixed = TRUE)",
  "# ---------- 写出 ----------"), collapse = "\n"))
eval(parse(text = src, encoding = "UTF-8"))
