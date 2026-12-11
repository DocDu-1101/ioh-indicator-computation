# ============================================================
# U25g 第 5 项：manuscript_v7.md、supplement_v7.md、online_archive_v7.md → manuscript/manuscript_v7.docx、supplement_v7.docx、online_archive_v7.docx（pandoc）
#   读入 R/U25f_build_docx.R 拼出的源代码（U25b 原脚本 + U25e、U25f 的替换；都不改），把文件名与中间目录 v6 换成 v7（manuscript/_v7_build/），并改一处：
#   v7 的 md 已按 A&A 把表与图注放在参考文献之后，原脚本「参考文献移到 Table 1 之前」的一步改为断言这个顺序（BJA 时的做法，结果相同）
#   图不嵌入正文（图文件单独提交，仍用 figures_v5）。只改排版，不改任何文字与数字。字号、双倍行距与行号由 R/U25g_docx_format.ps1 处理
#   运行：Rscript --vanilla R/U25g_build_docx.R [manuscript_v7 supplement_v7 online_archive_v7]
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
w <- readLines("R/U25f_build_docx.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", w[length(w)])); ONLY7 <- commandArgs(TRUE)
w[grep("^stopifnot[(]grepl[(]\"\\^eval", w)] <- sub("ONLY6 <- commandArgs(TRUE)", "ONLY6 <- character()", w[grep("^stopifnot[(]grepl[(]\"\\^eval", w)], fixed = TRUE)
eval(parse(text = w[-length(w)], encoding = "UTF-8"))                               # 得到 U25f 替换之后的 src（不运行）
for (a in c("_v6_build", "manuscript_v6", "supplement_v6", "online_archive_v6")) src <- gsub(a, sub("6", "7", a), src, fixed = TRUE)
stopifnot(!any(grepl("(manuscript|supplement|online_archive)_v6|_v6_build", src)))
src <- rep1(src, 'r0 <- at("## References"); refs <- m[r0:length(m)]; m <- m[seq_len(r0 - 1)]', 'stopifnot(at("## References") < at("## Table 1"), at("## Table 1") < at("## Table 2"), at("## Table 2") < at("## Figure legends"))   # U25g：A&A 的顺序已在 md 中')
src <- rep1(src, 't1 <- at("## Table 1"); m <- c(m[seq_len(t1 - 1)], refs, "", m[t1:length(m)])', 'invisible(NULL)')
# U34 的表用「***…***」（粗斜体）作分节小标题：原脚本的 esc_star 先收起「**」，剩下的单个「*」被当成字面星号转义（docx 中多出 28 个星号）。
#   这里在 esc_star 的开头先把成对的「***X***」两端整体收起、结尾放回（单独的「***」，如粗体表题末尾接斜体的「…*if …***」，照原脚本处理），其余照旧（只影响排版，不改文字）
src <- rep1(src, 'esc_star <- function(s) { s <- gsub("**", "\\001", s, fixed = TRUE);', 'esc_star <- function(s) { s <- gsub("\\\\*\\\\*\\\\*([^*]+?)\\\\*\\\\*\\\\*", "\\003\\\\1\\003", s, perl = TRUE); s <- gsub("**", "\\001", s, fixed = TRUE);')
src <- rep1(src, 'gsub("\\001", "**", s, fixed = TRUE) }', 'gsub("\\003", "***", gsub("\\001", "**", s, fixed = TRUE), fixed = TRUE) }')
ONLY <- ONLY7
eval(parse(text = src, encoding = "UTF-8"))
