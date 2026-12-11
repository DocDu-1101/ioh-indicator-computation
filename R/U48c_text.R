# ============================================================
# U48c（R18 补充 03 第 1 条；仍属 R18b）：正文 r18b → manuscript/v4_input/manuscript_v4_draft_r18c.md；记录 → output_safe/U48c_text.md
#   摘要 Methods 一段：「…time without a valid reading were called indeterminate.」→「…time without a valid reading under the rules used were called indeterminate.」（补充 03 逐字）
#   字数行按改后的正文重算（算法同 R/U48_text.R）；改后读回核对。补充 03 规定这一步不另出 docx（并入 R19 的 v10）
#   运行：Rscript --vanilla R/U48c_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
F0 <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r18b.md"); stopifnot(md5(F0) == "e8c3ba3d92f64daecd98d5617d01d686")
x <- rd(F0); LOG <- character()
rep1 <- function(x, a, b, what) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(x[i], gregexpr(a, x[i], fixed = TRUE))) != 1) stop("定位不唯一：", a)
  LOG <<- c(LOG, sprintf("- %s：「%s」→「%s」", what, a, b)); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
x <- rep1(x, "Cases whose classification depended on time without a valid reading were called indeterminate.", "Cases whose classification depended on time without a valid reading under the rules used were called indeterminate.", "补充 03 第 1 条（摘要 Methods）")
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
drop_ph <- function(s) gsub("\\[待[^]]*\\]", "", s); one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }
cnt <- function(y) { para <- function(h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1] - 1; z <- y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  a <- one(y == "## Introduction"); b <- one(y == "## Declarations"); body <- y[a:(b - 1)]; body <- body[nzchar(body) & !grepl("^#+ |^---$", body)]
  ab <- y[one(grepl("^\\*\\*Background\\.\\*\\*", y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", y))]; ab <- ab[nzchar(ab)]
  c(abs = words(ab), intro = words(drop_ph(para("## Introduction"))), disc = words(drop_ph(para("## Discussion"))), body = words(drop_ph(body))) }
W <- cnt(x); kw <- one(grepl("^\\*\\*Word counts:\\*\\*", x))
old <- regmatches(x[kw], regexpr("abstract [0-9]+, introduction [0-9]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+", x[kw]))
new <- sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ","))
x <- rep1(x, old, new, "字数行（按改后的正文重算）")
stopifnot(W[["abs"]] <= 400, W[["body"]] <= 3950)
F1 <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r18c.md"); stopifnot(!file.exists(F1) || nzchar(Sys.getenv("U48C_OVERWRITE")))
writeLines(x, F1, useBytes = TRUE); stopifnot(identical(rd(F1), x))
writeLines(c("# U48c：正文 r18b → r18c（补充 03 第 1 条；R/U48c_text.R 自动生成）", "", sprintf("生成：%s。r18b MD5 %s；r18c MD5 %s", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F0), md5(F1)), "", LOG, "",
  sprintf("字数：摘要 %d、引言 %d、讨论 %d、正文主体 %d", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]]), "", "写出后读回，与内存中的内容逐行相同。"), file.path("output_safe", "U48c_text.md"), useBytes = TRUE)
cat(sprintf("r18c written; words %s\n", paste(names(W), W, collapse = " ")))
