# ============================================================
# U72（v18 试组装第 8 步）：逐行核对 → output_safe/U72_v8h_check.md（不用组装脚本的记录，独立地从输入文件判断）
#   1. 正文：r30b 做 R18-1、R18-2、R18-3（各恰好一次；R18-3 由补充 03 加入）之后与 manuscript_v18pre.md 逐行相同，且与 r30c 逐字节相同；四句各恰好一次；[待确认 10 处
#   2. 补充材料 v17 → v18-pre：v18 中新出现的每一行都能归到一个来源——导读；S1 的表（R/U72_checklists.R 的输出）；黄色标记；S2.2 的 tag 行（提交号读自 git）；
#      改动稿与补充 02（含所附 U68b 英文）的代码块或行内「新」文（按 S-21、S-25、S-28 的名称与拼写规整后，整行包含其中一段，或其中一段包含整行）；A14 合并稿 A14.0 的改写记录；图 S10.2a 的图片行；
#      v17 的某一行只换了名称或拼写（S-19、S-25、S-28）。v17 中不再出现的每一行也都能归到导读、S1、改名或改动稿的「原」文与被移动的 Box S1 一行
#   3. 在线档案 v17 → v18-pre：新行都来自 A14 合并稿（补充 02 的新版，A14 一节）、A11 的英文表（U70 v3 英文版的行）、A2 的 U68b 一行（补充 02 删去 R27、图 4 两行）、A8.7 一句、A9 第 5 节、编号说明一行或改名；旧行都在 v17 的 A14、A11 占位或改名中
#   4. deviations.md 与 HEAD 相同（本轮没有改偏离记录）
#   运行：Rscript --vanilla R/U72_v8h_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"
nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
L <- character(); RES <- logical()
ok <- function(id, desc, pass, detail = "") { RES[id] <<- isTRUE(pass); L <<- c(L, sprintf("[%s] %s  %s%s", if (isTRUE(pass)) "PASS" else "FAIL", id, desc, if (nzchar(detail)) paste0(" —— ", detail) else "")) }
# ---------- 1. 正文 ----------
R30 <- rd(file.path(MS, "v18_input", "main_text_r30b.md")); V <- rd(file.path(MS, "manuscript_v18pre.md")); stopifnot(md5(file.path(MS, "v18_input", "main_text_r30b.md")) == "5b05fe63cae6f931ecac36285edf76f6")
a1 <- "[待确认：作者审阅并批准全部分析决定后保留此句：] "; a2 <- "(1,326 of 1,363 in C; 725 of 745 in F)."; b2 <- "(1,326 of 1,363 in C; 725 of 745 in F; Supplement S7)."
a3 <- "Accessed November 8, 2026. https://measures.mpog.org/Spec/Public/34"; b3 <- paste0(a3, ". Sign-in required when checked on November 15, 2026.")   # 补充 03 第二节：R18-3（文献 5 末尾）
FC <- file.path(MS, "v18_input", "main_text_r30c_s03.md"); stopifnot(md5(FC) == "e77dcaa7449e1606d3ea0907a4c84432")
n1 <- nocc(R30, a1); n2 <- nocc(R30, a2); n3 <- nocc(R30, a3); X <- gsub(a1, "", R30, fixed = TRUE); X <- gsub(a2, b2, X, fixed = TRUE); X <- gsub(a3, b3, X, fixed = TRUE)
same_c <- identical(readBin(FC, "raw", file.size(FC)), readBin(file.path(MS, "manuscript_v18pre.md"), "raw", file.size(file.path(MS, "manuscript_v18pre.md"))))   # 与 r30c 逐字节相同
FOUR <- c("In a post hoc masking stress test using exposure data only, as in masking of intensive-care records,<sup>21</sup> we sampled reconstructed arterial records at the cuff recording times of other MOVER patients and compared 5- and 15-minute arterial-only carry-forward.",
  "In the masking stress test (post hoc), with 5-minute carry-forward, 1.3% (95% CI, 0.8%–1.8%), 0.8% (0.1%–1.9%) and 1.9% (1.3%–2.6%) of masked replicates of reference-flagged arterial records were classified as not flagged regardless in the confirmation, discovery and VitalDB cohorts (127, 88 and 225 patients).",
  "Extending carry-forward to 15 minutes, which by construction can only resolve indeterminate classifications, changed the indeterminate proportion by −12.4, −12.8 and −14.7 percentage points among all eligible records and classification as not flagged regardless among masked replicates of reference-flagged records by 2.0, 1.0 and 2.8 points (paired 95% CIs, Supplement S11).",
  "The range from H to H + U can err in both directions: uncovered minutes count as possibly below 65 mmHg, even between normal readings, while carry-forward can undercount or overcount hypotensive minutes.")
n4 <- vapply(FOUR, function(s) nocc(V, s), 0)
ok("1", "正文：r30b 做 R18-1、R18-2、R18-3 之后与 manuscript_v18pre.md 逐行相同，且与 r30c 逐字节相同；四句各恰好一次；[待确认 10 处", n1 == 1 && n2 == 1 && n3 == 1 && identical(X, V) && same_c && all(n4 == 1) && nocc(V, "[待确认") == 10,
   sprintf("R18-1 原文 %d 次、R18-2 原文 %d 次、R18-3 原文 %d 次；逐行相同：%s（%d 行）；与 r30c 逐字节相同：%s；四句 %s；[待确认 %d 处", n1, n2, n3, if (identical(X, V)) "是" else "否", length(V), if (same_c) "是" else "否", paste(n4, collapse = "/"), nocc(V, "[待确认")))
# ---------- 2. 补充材料 ----------
S17 <- rd(file.path(MS, "supplement_v17.md")); S18 <- rd(file.path(MS, "supplement_v18pre.md")); D <- rd(file.path(MS, "v18_input", "补充材料改动稿_S1-S31_20261115_s03.md"))   # 补充 03：S1-S31
stopifnot(md5(file.path(MS, "supplement_v17.md")) == "c6984539a82f719eb34a1cc89fd108d5", md5(file.path(MS, "v18_input", "补充材料改动稿_S1-S31_20261115_s03.md")) == "74430d7293b3d4a3bf4c1a456a6153c8")
NRM <- function(s) { s <- gsub("Supplementary Material S", "Supplement S", s, fixed = TRUE); s <- gsub("pre-specified", "prespecified", s, fixed = TRUE)
  s <- gsub("(added after peer review)", "(post hoc; added during pre-submission review)", s, fixed = TRUE); gsub("computed after peer review from these rows", "computed during pre-submission review from these rows", s, fixed = TRUE) }
fen <- which(grepl("^ *```", D)); stopifnot(length(fen) %% 2 == 0); CB <- unlist(lapply(seq(1, length(fen), 2), function(j) D[(fen[j] + 1):(fen[j + 1] - 1)])); CB <- NRM(trimws(CB[nzchar(trimws(CB))]))
dots <- function(s) trimws(sub("^…\\s*", "", sub("\\s*…$", "", s)))                                  # 改动稿中写在锚点两端的省略号
IN <- NRM(dots(gsub("`", "", unlist(regmatches(D, gregexpr("`[^`]{12,}`", D)))))); QT <- NRM(dots(gsub("\"", "", unlist(regmatches(D, gregexpr("\"[^\"]{12,}\"", D))))))   # 行内的「新」文：反引号或双引号
FR <- unique(c(CB, IN, QT, NRM(unlist(strsplit(CB, "(?<=[.;]) ", perl = TRUE))))); FR <- FR[nchar(FR) >= 12]
# 补充 02：新来源——所附 U68b 两段英文（代码块）与补充 02 本身的英文（代码块、行内反引号）；改动稿的「原」文另加补充 02 第四节的原句；A14 用新版合并稿
FU68 <- file.path(MS, "v18_input", "v18_U68b英文_S2.8与S7_20261115.md"); FB2 <- file.path(MS, "v18_input", "给ClaudeCode的指令_v18试组装_补充02_20261115.md"); FA2 <- file.path(MS, "v18_input", "A14_AI使用记录_合并稿_s04.md")   # 补充 04
stopifnot(md5(FU68) == "61f5b83a6c7521697a5d50a813114b7e", md5(FB2) == "3bd1048519fafc3f8788cca4215bf02f", md5(FA2) == "81745eda3dda2778838f02ab82d1248b")
cbx <- function(L) { f <- which(grepl("^ *```", L)); stopifnot(length(f) %% 2 == 0); z <- unlist(lapply(seq(1, length(f), 2), function(j) L[(f[j] + 1):(f[j + 1] - 1)])); trimws(z[nzchar(trimws(z))]) }
U68L <- rd(FU68); B2L <- rd(FB2); CB2 <- NRM(c(cbx(U68L), cbx(B2L))); IN2 <- NRM(dots(gsub("`", "", unlist(regmatches(B2L, gregexpr("`[^`]{12,}`", B2L))))))
FR <- unique(c(FR, CB2, IN2, NRM(unlist(strsplit(CB2, "(?<=[.;]) ", perl = TRUE))))); FR <- FR[nchar(FR) >= 12]; IN <- unique(c(IN, IN2))
A14 <- rd(FA2); REVS <-unlist(strsplit(A14[startsWith(A14, "The first author directed the study and wrote the manuscript text.")], "(?<=[.]) ", perl = TRUE))
S1X <- rd(file.path(MS, "_supp_parts", "U72_S1_checklist.md")); S1X[1] <- sub("exposure was analysed as", "exposure was analyzed as", S1X[1], fixed = TRUE)
g0 <- which(startsWith(S18, "## Guide to the Supplementary Digital Content")); g1 <- which(S18 == "## S1. STROBE and RECORD checklists"); GUIDE18 <- S18[g0:(g1 - 1)]
h0 <- which(startsWith(S17, "## Guide to the Supplementary Material")); h1 <- which(S17 == "## S1. STROBE and RECORD checklists"); GUIDE17 <- S17[h0:(h1 - 1)]; S1_17 <- S17[(h1 + 1):(which(startsWith(S17, "## S2. ")) - 1)]
TAGS <- system2("git", c("tag", "-l"), stdout = TRUE)
tagrow <- function(l) { m <- regmatches(l, regexec("^\\| `([^`]+)` \\| ([0-9a-f]{7}|this draft) \\| ([0-9-]{10}) \\|", l))[[1]]; if (length(m) != 4) return(FALSE)
  if (m[3] == "this draft") return(m[2] == "ms-draft-v18-pre"); m[2] %in% TAGS && system2("git", c("rev-parse", "--short", paste0(m[2], "^{commit}")), stdout = TRUE) == m[3] }
REN17 <- NRM(S17); REN17 <- gsub("Database-wide", "Case-pool", REN17, fixed = TRUE)
cls_new <- function(l) { if (!nzchar(l)) return("空行"); if (l %in% GUIDE18) return("导读"); if (l %in% S1X) return("S1 清单"); if (grepl("[待定：", l, fixed = TRUE)) return("黄色标记")
  if (l == "# Supplementary Digital Content" || startsWith(l, sprintf("Supplementary Digital Content, draft v18 (U72, "))) return("标题与版本行（S-11、S-25）")
  if (grepl("this draft is `ms-draft-v18-pre`.", l, fixed = TRUE) && sub("this draft is `ms-draft-v18-pre`.", "this draft is `ms-draft-v17-pre`.", l, fixed = TRUE) %in% S17) return("S2.2 的本稿一句")
  if (tagrow(l)) return("S2.2 tag 行"); if (l == "![](../manuscript/figures_v10/Figure4.png){width=6.3in}") return("图 S10.2a 的图片")
  if (l %in% REN17) return("只换名称或拼写"); if (any(vapply(FR, function(f) grepl(f, l, fixed = TRUE) || grepl(l, f, fixed = TRUE), TRUE))) return("改动稿的新文")
  if (sum(vapply(REVS, function(s) grepl(s, l, fixed = TRUE), TRUE)) >= 3) return("A14 合并稿 A14.0 的改写记录"); "**无来源**" }
new18 <- setdiff(S18, S17); old17 <- setdiff(S17, S18)
CN <- vapply(new18, cls_new, ""); OL <- unique(c(IN, QT)); OL <- OL[nchar(OL) >= 12]
cls_old <- function(l) { if (l %in% GUIDE17) return("导读（页码与名称）"); if (l %in% S1_17) return("S1 清单"); r <- NRM(l); r2 <- gsub("Database-wide", "Case-pool", r, fixed = TRUE)
  if (r %in% S18 || r2 %in% S18) return("改名后仍在"); if (any(vapply(OL, function(f) grepl(f, r, fixed = TRUE), TRUE))) return("改动稿的「原」文所在行")
  if (startsWith(l, "| Flagged proportions differ between databases or sites |")) return("Box S1 中移动并改写的一行（S-1 (a)）")
  if (l %in% c("# Supplementary Material", "## Guide to the Supplementary Material") || startsWith(l, "Supplementary File 1, draft v17")) return("标题与版本行（S-11、S-25）")
  if (grepl("this draft is `ms-draft-v17-pre`", l, fixed = TRUE) || startsWith(l, "| `ms-draft-v17-pre` | this draft |")) return("S2.2 的本稿一句与行")
  # 原文保留、只插入或附加了改动稿的新文（S-1 (d)、S-26、S-30 等）：旧行按句与表格格切开，四分之三以上的片段原样出现在同一新行中，且该新行含改动稿的新文
  sg <- seg(NRM(l)); if (length(sg) && length(NEWSRC)) { best <- max(vapply(NEWSRC, function(v) mean(vapply(sg, function(q) grepl(q, v, fixed = TRUE), TRUE)), 0)); if (best >= 0.75) return("原文保留，插入了改动稿的新文") }
  if (any(vapply(FR[nchar(FR) >= 40], function(f) grepl(substr(f, 1, 40), r, fixed = TRUE) && any(grepl(f, NEWSRC, fixed = TRUE)), TRUE))) return("改动稿锚点所在行（新文在同一位置）"); "**无来源**" }
seg <- function(s) { z <- trimws(unlist(strsplit(s, "(?<=[.;]) |\\s\\|\\s", perl = TRUE))); z[nchar(z) >= 15] }
NEWSRC <- new18[CN %in% c("改动稿的新文", "A14 合并稿 A14.0 的改写记录")]
CO <- vapply(old17, cls_old, "")
ok("2", "补充材料 v17 → v18-pre：新出现的行与不再出现的行都能归到来源（导读、S1、标记、tag 行、改动稿、A14 合并稿、改名）", !any(CN == "**无来源**") && !any(CO == "**无来源**"),
   sprintf("新行 %d（%s）；旧行 %d（%s）", length(new18), paste(sprintf("%s %d", names(table(CN)), as.integer(table(CN))), collapse = "、"), length(old17), paste(sprintf("%s %d", names(table(CO)), as.integer(table(CO))), collapse = "、")))
# ---------- 3. 在线档案 ----------
A17 <- rd(file.path(MS, "online_archive_v17.md")); A18 <- rd(file.path(MS, "online_archive_v18pre.md")); stopifnot(md5(file.path(MS, "online_archive_v17.md")) == "416505f490a5dfd3a541a5dfe0771802")
NRA <- function(s) { s <- gsub("the main text and Supplementary Material S1–S12 (Supplementary File 1) summarize", "the main text and the Supplementary Digital Content (S1–S12) summarize", s, fixed = TRUE)
  s <- gsub("Supplementary Material S", "Supplement S", s, fixed = TRUE); s <- gsub("Supplementary File 1", "Supplementary Digital Content (S1–S12)", s, fixed = TRUE); s }
E3 <- rd(file.path(MS, "v4_input", "U70_Claude_decisions_author_review_v3_en.md")); E3rows <- E3[grepl("^\\| [0-9]+ \\|", E3)]
pre12 <- function(r) sub("\\|( *\\|){5}$", "", r); E3pre <- NRA(vapply(E3rows, pre12, ""))                     # 在线档案中已按 S-25 改名
A14L <- A14[seq_len(which(A14 == "**组装备注｜不进入投稿稿件**") - 3)]; A14L <- A14L[nzchar(A14L)]; A14L <- sub("^# A14\\. ", "## A14. ", sub("^## A14\\.([0-6]) ", "### A14.\\1 ", A14L))   # 补充 02：新版合并稿有 A14.6
A14S <- unlist(strsplit(A14L, "(?<=[.]) ", perl = TRUE))
cls_a_new <- function(l) { if (!nzchar(l)) return("空行"); if (l %in% NRA(A17)) return("只换名称")
  if (l %in% A14L) return("A14 合并稿（原样）"); if (sum(vapply(A14S, function(s) grepl(s, l, fixed = TRUE), TRUE)) >= 2) return("A14 合并稿（加 S-22、S-23 的句子）")
  if (any(vapply(E3pre, function(p) startsWith(l, p), TRUE))) return("A11：U70 v3 英文版的行（填入复核）"); if (startsWith(l, "| 2026-11-08 | [U68b:")) return("A2 新加的 U68b 一行")   # 补充 02 第四节 5：R27、图 4 两行删去（再出现即无来源）
  if (startsWith(l, "\"Database-wide\" in the original title refers to the case pools")) return("A8.7 一句（S-19）"); if (grepl("[v18：", l, fixed = TRUE)) return("黄色标记")
  if (startsWith(l, "#### 5. Later identifier scans") || grepl("(U58), the same method was applied", l, fixed = TRUE) || grepl("for draft v18, the same method was applied", l, fixed = TRUE) || startsWith(l, "The limitations listed in section 1 apply to both scans")) return("A9 第 5 节（S-22）")
  if (startsWith(l, "This section reproduces the log of the decisions made or proposed by the AI tools") || l %in% E3 || l == "### Counts" || startsWith(l, "### Group ")) return("A11 的说明与表头")
  if (startsWith(l, "Section A14, added for draft v13") && grepl("draft v18", l, fixed = TRUE)) return("编号说明（目录行）"); "**无来源**" }
na <- setdiff(A18, A17); oa <- setdiff(A17, A18); CNA <- vapply(na, cls_a_new, "")
k16 <- which(A17 == "## A14. Record of AI tool use"); OLD14 <- A17[k16:length(A17)]
cls_a_old <- function(l) { if (l %in% OLD14) return("v17 的 A14"); if (startsWith(l, "[AUTHOR: the authors' review of the decisions")) return("A11 的占位"); if (NRA(l) %in% A18) return("改名后仍在")
  if (startsWith(l, "Section A14, added for draft v13") && grepl("draft v17", l, fixed = TRUE)) return("编号说明（目录行）"); "**无来源**" }
COA <- vapply(oa, cls_a_old, "")
ok("3", "在线档案 v17 → v18-pre：新行与旧行都能归到来源（A14 合并稿、A11、A2 的 U68b 一行、A8.7、A9 第 5 节、编号说明、改名）", !any(CNA == "**无来源**") && !any(COA == "**无来源**"),
   sprintf("新行 %d（%s）；旧行 %d（%s）", length(na), paste(sprintf("%s %d", names(table(CNA)), as.integer(table(CNA))), collapse = "、"), length(oa), paste(sprintf("%s %d", names(table(COA)), as.integer(table(COA))), collapse = "、")))
# ---------- 4. deviations.md ----------
ok("4", "deviations.md 与 HEAD 相同（本轮没有改偏离记录）", system2("git", c("diff", "--quiet", "HEAD", "--", "deviations.md")) == 0, md5("deviations.md"))
okall <- all(RES); esc <- function(s) gsub("|", "/", s, fixed = TRUE)
writeLines(c("# U72：逐行核对（R/U72_v8h_check.R 自动生成）", "", sprintf("生成：%s", format(Sys.time(), "%Y-%m-%d %H:%M")), "", sprintf("结论：%s", if (okall) "PASS" else "FAIL"), "", L, "",
  if (any(CN == "**无来源**")) c("补充材料中找不到来源的新行：", "", paste0("- ", esc(substr(new18[CN == "**无来源**"], 1, 200))), "") else character(),
  if (any(CO == "**无来源**")) c("补充材料中找不到来源的旧行：", "", paste0("- ", esc(substr(old17[CO == "**无来源**"], 1, 200))), "") else character(),
  if (any(CNA == "**无来源**")) c("在线档案中找不到来源的新行：", "", paste0("- ", esc(substr(na[CNA == "**无来源**"], 1, 200))), "") else character(),
  if (any(COA == "**无来源**")) c("在线档案中找不到来源的旧行：", "", paste0("- ", esc(substr(oa[COA == "**无来源**"], 1, 200))), "") else character()),
  file.path("output_safe", "U72_v8h_check.md"), useBytes = TRUE)
cat(sprintf("v8h %s: %s\n", if (okall) "PASS" else "FAIL", paste(names(RES), ifelse(RES, "ok", "FAIL"), collapse = " ")))
