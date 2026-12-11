# ============================================================
# U48（R18b，补充 02 第 1 节第 1、2 条）：正文 r18 → manuscript/v4_input/manuscript_v4_draft_r18b.md 与 manuscript/manuscript_v9b.md；记录 → output_safe/U48_text.md
#   1. E6：方法 Q1 末句「with 5- and 15-minute carry-forward<sup>21</sup> (Supplementary Material S11).」→「with 5- and 15-minute carry-forward.<sup>21</sup>」（S11 在结果中照常引用）
#   2. 字数行末尾的中文说明 → 补充 02 给出的英文
#   字数行的四个数按改后的正文重算（算法同 R/U25b_manuscript.R 与 R/U46_wordcount.R）。manuscript_v9b.md 取 r18b 自标题行起（同 v9）；两处之外与 manuscript_v9.md 逐行相同（断言）
#   运行：Rscript --vanilla R/U48_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
F18 <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r18.md"); stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v9-pre", "--", F18, "manuscript/manuscript_v9.md")) == 0)
x <- rd(F18); v9 <- rd(file.path("manuscript", "manuscript_v9.md"))
LOG <- character()
rep1 <- function(x, a, b, what) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(x[i], gregexpr(a, x[i], fixed = TRUE))) != 1) stop("定位不唯一：", a)
  LOG <<- c(LOG, sprintf("- %s：「%s」→「%s」", what, a, b)); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
x <- rep1(x, "with 5- and 15-minute carry-forward<sup>21</sup> (Supplementary Material S11).", "with 5- and 15-minute carry-forward.<sup>21</sup>", "补充 02 第 1 节第 1 条（E6）")
OLDN <- "[Claude 计数，不含尚未填写的伦理声明（约需 50 词）；最终以组装时的计数为准]"; NEWN <- "[counted by the assembly script; excludes the ethics statement still to be written (about 50 words)]"
x <- rep1(x, OLDN, NEWN, "补充 02 第 1 节第 2 条（字数行的说明）")
# 字数（同 R/U46_wordcount.R）
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
drop_ph <- function(s) gsub("\\[待[^]]*\\]", "", s); one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }
cnt <- function(y) { para <- function(h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1] - 1; z <- y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  a <- one(y == "## Introduction"); b <- one(y == "## Declarations"); body <- y[a:(b - 1)]; body <- body[nzchar(body) & !grepl("^#+ |^---$", body)]
  ab <- y[one(grepl("^\\*\\*Background\\.\\*\\*", y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", y))]; ab <- ab[nzchar(ab)]
  c(abs = words(ab), intro = words(drop_ph(para("## Introduction"))), disc = words(drop_ph(para("## Discussion"))), body = words(drop_ph(body))) }
W0 <- cnt(x); kw <- one(grepl("^\\*\\*Word counts:\\*\\*", x))
old <- regmatches(x[kw], regexpr("abstract [0-9]+, introduction [0-9]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+", x[kw]))
new <- sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W0[["abs"]], W0[["intro"]], format(W0[["disc"]], big.mark = ","), format(W0[["body"]], big.mark = ","))
x <- rep1(x, old, new, "字数行的四个数（按改后的正文重算）")
stopifnot(identical(cnt(x), W0), W0[["body"]] <= 3950, W0[["abs"]] <= 400, W0[["intro"]] <= 400, W0[["disc"]] <= 1000, !grepl("[一-龥]", x[kw]))
F18b <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r18b.md"); stopifnot(!file.exists(F18b) || nzchar(Sys.getenv("U48_OVERWRITE")))
writeLines(x, F18b, useBytes = TRUE)
t0 <- one(x == v9[1]); m <- x[t0:length(x)]; stopifnot(length(m) == length(v9), sum(m != v9) == 2)
writeLines(m, file.path("manuscript", "manuscript_v9b.md"), useBytes = TRUE)
stopifnot(identical(rd(F18b), x), identical(rd(file.path("manuscript", "manuscript_v9b.md")), m))     # 读回核对
writeLines(c("# U48：正文 r18 → r18b（R/U48_text.R 自动生成）", "", sprintf("生成：%s。r18 MD5 %s；r18b MD5 %s；manuscript_v9b.md MD5 %s（与 manuscript_v9.md 只差 %d 行）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F18), md5(F18b), md5(file.path("manuscript", "manuscript_v9b.md")), sum(m != v9)), "", LOG, "",
  sprintf("字数：摘要 %d、引言 %d、讨论 %d、正文主体 %d（r18：392、382、972、3,947）", W0[["abs"]], W0[["intro"]], W0[["disc"]], W0[["body"]]), "", "两份文件写出后都读回，与内存中的内容逐行相同。"),
  file.path("output_safe", "U48_text.md"), useBytes = TRUE)
cat(sprintf("r18b written; words %s\n", paste(names(W0), W0, collapse = " ")))
