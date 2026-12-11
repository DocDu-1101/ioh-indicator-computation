# ============================================================
# U49（R19 第 1 节）：正文 r18c → manuscript/v4_input/manuscript_v4_draft_r19.md 与 manuscript/manuscript_v10.md；记录 → output_safe/U49_text.md
#   P1–P6 逐字取自 R19 指令（R19_外审修订_给ClaudeCode的指令_20261103.md，MD5 6a6cd32815cf91497736f7867c52a30a）；每处原文在底稿中必须恰好出现一次
#   P2：r18 的方法末段是可选删减 3 之后的写法「re-implemented the specification; one error found …」，按指令只把「re-implemented the specification」改为「re-implemented the study's rules」
#   P4 的 [N]：S12.4（U29d 更正后，manuscript/_supp_parts/U42_rerun/J4/U29d_results_exact_d3fix.md）VitalDB 次要对比、「Flagged only under the reference rule」一组标准化风险的失败重抽样数；
#     与 r17「up to 37%」核对（N / 2,000 取整为 37%）
#   字数行按改后的正文重算（同 R/U48_text.R）；写出后读回核对
#   运行：Rscript --vanilla R/U49_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
F0 <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r18c.md"); x <- rd(F0); LOG <- character()
stopifnot(md5(file.path("manuscript", "v4_input", "R19_外审修订_给ClaudeCode的指令_20261103.md")) == "6a6cd32815cf91497736f7867c52a30a")
rep1 <- function(x, a, b, what) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(x[i], gregexpr(a, x[i], fixed = TRUE))) != 1) stop("原文不是恰好一次：", a)
  LOG <<- c(LOG, sprintf("- %s：「%s」→「%s」", what, a, b)); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
x <- rep1(x, "In a post hoc stress test using exposure data only, we applied cuff recording times from other MOVER patients to reconstructed arterial reference records and reran the specification algorithm on the arterial source alone with 5- and 15-minute carry-forward.<sup>21</sup>",
             "In a post hoc masking test using exposure data only, as in masking of intensive-care records,<sup>21</sup> we sampled reconstructed arterial records at the cuff recording times of other MOVER patients and compared 5- and 15-minute carry-forward.", "P1")
x <- rep1(x, "re-implemented the specification;", "re-implemented the study's rules;", "P2（r18 方法末段为可选删减 3 之后的写法）")
x <- rep1(x, "and the proportion of reference-flagged records classified as not flagged regardless by", "and classification as not flagged regardless among masked replicates of reference-flagged records by", "P3")
UD <- rd(file.path("manuscript", "_supp_parts", "U42_rerun", "J4", "U29d_results_exact_d3fix.md")); h <- which(UD == "**VitalDB, secondary contrast**"); stopifnot(length(h) == 1)
rr <- UD[h + which(startsWith(UD[(h + 1):length(UD)], "| Flagged only under the reference rule ("))[1]]
N <- as.integer(sub("^.*; ([0-9]+)$", "\\1", trimws(strsplit(rr, "|", fixed = TRUE)[[1]])[3])); stopifnot(!is.na(N), sprintf("%.0f", 100 * N / 2000) == "37")
x <- rep1(x, "Resampling that kept every patient moved these interval limits by at most 0.9 points (post hoc; Supplementary Material S12).",
             sprintf("%d of 2,000 resamples could not be fitted; resampling that kept every patient moved these limits by at most 0.9 points (post hoc; Supplementary Material S12).", N), sprintf("P4（[N] = %d，%s%%，与 r17 的 up to 37%% 一致）", N, sprintf("%.1f", 100 * N / 2000)))
x <- rep1(x, "whereas carried-forward values can hide or prolong hypotension", "whereas carry-forward can undercount or overcount hypotensive minutes", "P5")
x <- rep1(x, "Patients who lost the flag on aggregation had risk near that of flagged patients in the confirmation cohort but not in VitalDB (post hoc).",
             "Patients who lost the flag on aggregation had risk near that of flagged patients in the confirmation cohort; VitalDB estimates were imprecise (post hoc).", "P6")
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
drop_ph <- function(s) gsub("\\[待[^]]*\\]", "", s); one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }
cnt <- function(y) { para <- function(h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1] - 1; z <- y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  a <- one(y == "## Introduction"); b <- one(y == "## Declarations"); body <- y[a:(b - 1)]; body <- body[nzchar(body) & !grepl("^#+ |^---$", body)]
  ab <- y[one(grepl("^\\*\\*Background\\.\\*\\*", y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", y))]; ab <- ab[nzchar(ab)]
  c(abs = words(ab), intro = words(drop_ph(para("## Introduction"))), disc = words(drop_ph(para("## Discussion"))), body = words(drop_ph(body))) }
W <- cnt(x); kw <- one(grepl("^\\*\\*Word counts:\\*\\*", x))
old <- regmatches(x[kw], regexpr("abstract [0-9]+, introduction [0-9]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+", x[kw]))
x <- rep1(x, old, sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ",")), "字数行（按改后的正文重算）")
OVER <- W[["body"]] > 3950 || W[["abs"]] > 400 || W[["intro"]] > 400 || W[["disc"]] > 1000
F1 <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r19.md"); writeLines(x, F1, useBytes = TRUE); stopifnot(identical(rd(F1), x))
v9b <- rd(file.path("manuscript", "manuscript_v9b.md")); t0 <- one(x == v9b[1]); m <- x[t0:length(x)]
writeLines(m, file.path("manuscript", "manuscript_v10.md"), useBytes = TRUE); stopifnot(identical(rd(file.path("manuscript", "manuscript_v10.md")), m))
writeLines(c("# U49：正文 r18c → r19（R19 第 1 节；R/U49_text.R 自动生成）", "", sprintf("生成：%s。r18c MD5 %s；r19 MD5 %s；manuscript_v10.md MD5 %s", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F0), md5(F1), md5(file.path("manuscript", "manuscript_v10.md"))), "", LOG, "",
  sprintf("字数：摘要 %d、引言 %d、讨论 %d、正文主体 %d；%s", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], if (OVER) "**超出上限**" else "都不超过上限（正文主体 ≤3,950）"), "", "写出后读回，与内存中的内容逐行相同。"), file.path("output_safe", "U49_text.md"), useBytes = TRUE)
cat(sprintf("r19 written; words %s; over=%s; N=%d\n", paste(names(W), W, collapse = " "), OVER, N))
