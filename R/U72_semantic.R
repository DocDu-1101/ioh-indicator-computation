# ============================================================
# U72（v18 试组装第 8 步：语义核对按 r30b 重锚，规则同 R/U69_semantic.R）：对象是最终的 docx（投稿版 manuscript_v18pre.docx、supplement_v18pre.docx）与 md → output_safe/U72_semantic.md
#   docx 文字：word/document.xml 中每个段落（含表格的每一格）的 <w:t> 依次相连；比较前把弯引号与不换行空格换成直引号与空格；md 的句子去掉 <sup> 标记与 **
#   1. 本轮的改动（R18-1、R18-2）：新句在 docx 中、旧句不在；R18-1 之后保留的英文句恰好一次
#   2. 0.95 与 1.13：在结果 Q2 第 1 段（引擎对规格，三个队列）作为引擎标记的 OR；不在 Q2 第 2 段与图 3 的图注中；与补充材料 S12 的主要对比表相同
#   3. 把 indeterminate 与 not flagged 写成互斥的说法（「rather than not flagged」）：正文与补充材料（md 与 docx）中 0 处；
#      例外：类别名 "not flagged regardless"（如 S11.8i 表注 "were indeterminate rather than not flagged regardless"，改动稿 S-5b）是两个不同的分类，不属此类，单独计数并列出
#   4. U44 三句与讨论 "two directions" 一句：在 docx 中各恰好一次（与 r30b 逐字相同）
#   5. 标题页的字数行：docx 中的四个数与 R/U72_text.R 的计数相同，其后的 [v18：…] 保留
#   只读。运行：Rscript --vanilla R/U72_semantic.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"
rdx <- function(f) { x <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(x) <- "UTF-8"; x }
nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
unent <- function(t) { t <- gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", gsub("&quot;", "\"", gsub("&apos;", "'", t, fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE)
  m <- gregexpr("&#[0-9]+;", t); regmatches(t, m) <- lapply(regmatches(t, m), function(v) vapply(v, function(e) intToUtf8(as.integer(gsub("[&#;]", "", e))), "")); t }
nz <- function(s) chartr("’‘“” ", "''\"\" ", s)
paras <- function(f) { td <- tempfile("u72s_"); dir.create(td); utils::unzip(f, files = "word/document.xml", exdir = td); x <- rdx(file.path(td, "word", "document.xml"))
  st <- as.integer(gregexpr("<w:p(?:>| (?![^>]*/>))", x, perl = TRUE)[[1]]); en <- as.integer(gregexpr("</w:p>", x, fixed = TRUE)[[1]]) + 5L; stopifnot(length(st) == length(en))
  nz(vapply(substring(x, st, en), function(p) unent(paste(gsub("<[^>]+>", "", regmatches(p, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", p, perl = TRUE))[[1]]), collapse = "")), "", USE.NAMES = FALSE)) }
mdq <- function(s) nz(gsub("**", "", gsub("<sup>([^<]*)</sup>", "\\1", s), fixed = TRUE))
L <- character(); RES <- logical()
ok <- function(id, desc, pass, detail = "") { RES[id] <<- isTRUE(pass); L <<- c(L, sprintf("[%s] %s  %s%s", if (isTRUE(pass)) "PASS" else "FAIL", id, desc, if (nzchar(detail)) paste0(" —— ", detail) else "")) }
DM <- file.path(MS, "manuscript_v18pre.docx"); DS <- file.path(MS, "supplement_v18pre.docx"); PM <- paras(DM); PS <- paras(DS); TM <- paste(PM, collapse = "\n"); TS <- paste(PS, collapse = "\n")
M <- rd(file.path(MS, "manuscript_v18pre.md")); S <- rd(file.path(MS, "supplement_v18pre.md"))
# 1
o1 <- "[待确认：作者审阅并批准全部分析决定后保留此句：]"; k1 <- "The first author reviewed, after the analyses, each analytic decision made or proposed by the AI tool (Supplementary File 2, A14)."
o2 <- "(1,326 of 1,363 in C; 725 of 745 in F)."; n2 <- "(1,326 of 1,363 in C; 725 of 745 in F; Supplement S7)."
ok("1", "本轮的改动（R18-1、R18-2）：新句在 docx 中、旧句不在；R18-1 之后保留的英文句恰好一次", nocc(TM, o1) == 0 && nocc(TM, k1) == 1 && nocc(TM, n2) == 1 && nocc(TM, o2) == 0,
   sprintf("R18-1 占位 %d 处、保留句 %d 处；R18-2 新 %d 处、旧 %d 处", nocc(TM, o1), nocc(TM, k1), nocc(TM, n2), nocc(TM, o2)))
# 2
h2 <- which(PM == "Q2: do reclassified patients differ in outcome risk?"); h3 <- which(PM == "Q3: are the discovery associations confirmed?"); stopifnot(length(h2) == 1, length(h3) == 1)
q2 <- PM[(h2 + 1):(h3 - 1)]; q2 <- q2[nzchar(q2)]; leg3 <- PM[startsWith(PM, "Figure 3. ")]; stopifnot(length(q2) == 2, length(leg3) == 1)
pat <- "0.95 (0.63–1.45) and 1.13 (0.84–1.50)"; s12 <- S[which(startsWith(S, "### S12.0 ")):which(startsWith(S, "### S12.1 "))]
okq <- grepl("The OR for O1 with the engine flag was 1.54 (1.18–2.01), 0.95 (0.63–1.45) and 1.13 (0.84–1.50)", q2[1], fixed = TRUE) && !grepl("0.95", q2[2], fixed = TRUE) && !grepl("1.13", q2[2], fixed = TRUE) &&
  !grepl("0.95", leg3, fixed = TRUE) && !grepl("1.13", leg3, fixed = TRUE) && any(grepl("0.95 (0.63–1.45)", s12, fixed = TRUE)) && any(grepl("1.13 (0.84–1.50)", s12, fixed = TRUE))
ok("2", "0.95 与 1.13：在结果 Q2 第 1 段作为引擎标记的 OR；不在 Q2 第 2 段与图 3 图注；与补充材料 S12.0 的主要对比表相同", okq, sprintf("Q2 第 1 段含「%s」：%s", pat, if (grepl(pat, q2[1], fixed = TRUE)) "是" else "否"))
# 3
cnt <- function(x) c(all = nocc(x, "rather than not flagged"), cat = nocc(x, "rather than not flagged regardless"))
c3 <- rbind(md_main = cnt(paste(M, collapse = "\n")), docx_main = cnt(TM), md_supp = cnt(paste(S, collapse = "\n")), docx_supp = cnt(TS))
ok("3", "「rather than not flagged」（把 indeterminate 与 not flagged 写成互斥）：正文与补充材料中 0 处（类别名 not flagged regardless 除外，单独列出）", all(c3[, "all"] - c3[, "cat"] == 0),
   paste(sprintf("%s %d（其中类别名 %d）", rownames(c3), c3[, "all"], c3[, "cat"]), collapse = "；"))
# 4
FOUR <- mdq(c("In a post hoc masking stress test using exposure data only, as in masking of intensive-care records,<sup>21</sup> we sampled reconstructed arterial records at the cuff recording times of other MOVER patients and compared 5- and 15-minute arterial-only carry-forward.",
  "In the masking stress test (post hoc), with 5-minute carry-forward, 1.3% (95% CI, 0.8%–1.8%), 0.8% (0.1%–1.9%) and 1.9% (1.3%–2.6%) of masked replicates of reference-flagged arterial records were classified as not flagged regardless in the confirmation, discovery and VitalDB cohorts (127, 88 and 225 patients).",
  "Extending carry-forward to 15 minutes, which by construction can only resolve indeterminate classifications, changed the indeterminate proportion by −12.4, −12.8 and −14.7 percentage points among all eligible records and classification as not flagged regardless among masked replicates of reference-flagged records by 2.0, 1.0 and 2.8 points (paired 95% CIs, Supplement S11).",
  "The range from H to H + U can err in both directions: uncovered minutes count as possibly below 65 mmHg, even between normal readings, while carry-forward can undercount or overcount hypotensive minutes."))
n4 <- vapply(FOUR, function(s) nocc(TM, s), 0)
ok("4", "U44 三句与讨论 two directions 一句：在 docx 中各恰好一次（与 r30b 逐字相同）", all(n4 == 1), paste(n4, collapse = "/"))
# 5
TR <- rd(file.path("output_safe", "U72_text.md")); wcl <- PM[startsWith(PM, "Word counts: ")]; stopifnot(length(wcl) == 1)
want <- "abstract 397, introduction 393, discussion 952, body of text excluding abstract and references 3,950"; stopifnot(any(grepl(want, TR, fixed = TRUE)))
ok("5", "标题页的字数行：docx 中的四个数与 R/U72_text.R 的计数相同，其后的 [v18：…] 保留", grepl(want, wcl, fixed = TRUE) && grepl("[v18：", wcl, fixed = TRUE), substr(wcl, 1, 160))
okall <- all(RES)
writeLines(c("# U72：语义核对（R/U72_semantic.R 自动生成）", "", sprintf("生成：%s。manuscript_v18pre.docx（MD5 %s）；supplement_v18pre.docx（MD5 %s）", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(DM), md5(DS)), "",
  sprintf("结论：%s", if (okall) "PASS" else "FAIL"), "", L), file.path("output_safe", "U72_semantic.md"), useBytes = TRUE)
cat(sprintf("semantic %s: %s\n", if (okall) "PASS" else "FAIL", paste(names(RES), ifelse(RES, "ok", "FAIL"), collapse = " ")))
