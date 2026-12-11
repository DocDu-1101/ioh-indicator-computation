# ============================================================
# U69（R26）：v16 → r26b → v17、补充材料 v16 → v17、在线档案 v16 → v17、deviations.md 的逐行核对 → output_safe/U69_v8h_check.md（由 R/U66_v8h_check.R 改写）
#   0. 底稿：r26b（补充 01）第 1 行是 Claude 的稿件说明；r26b 去掉第 1–2 行与 manuscript_v17.md 逐行相同
#   1. 正文：从 manuscript_v16.md 出发，独立地（不用 R/U69_text.R 的记录）按 R26_replacements_v2.json 做 25 处替换（每处原文恰好一次），与 r26b 去掉第 1–2 行后逐行相同；
#      字数行的四个数与 R/U69_text.R 的计数相同、不超过上限；U44 三句、讨论 "two directions" 一句、方法中 AI 交叉核对一句与 v16 逐字相同
#   2. 补充材料：v16 中不再逐字出现的行，都在导读中或含有 R/U69_supplement.R 记录的原文；v17 中新出现的行，都在导读中、是 S2.2 表末的行、含有记录的新文，
#      或在插入的 S11.10 一节、S2.7 的 U67、U68 两条、S2.8 的新段与 Box S1 的两行中；S11.10 与 U67 精确数版做 E1–E4（本脚本独立地做一遍；E2 的人数另读 U67 的汇总输出）之后逐行相同；
#      S1 只有 1 行不同（draft v16 → v17）；以「*Note.* 」开头的段仍是 10 处；「rather than not flagged」「hand-calculated」0 处；R26 第 S7 节的 24 个字符串都在
#   3. 在线档案：v17 与 v16 相比只有三处差异：A14 整节（补充 01 第 6 节，独立读入原文比对）、编号说明一行（目录行）、A2 中 U65 一行之后的 U67、U68 两行
#   4. deviations.md：与 tag u68-r1 相同（R26 没有改偏离记录）
#   运行：Rscript --vanilla R/U69_v8h_check.R
# ============================================================
suppressPackageStartupMessages(library(data.table))
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"; V4 <- file.path(MS, "v4_input")
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
F26 <- file.path(V4, "manuscript_v4_draft_r26b_20261107.md"); FJ <- file.path(V4, "R26_replacements_v2.json"); FS1 <- file.path(V4, "R26_补充_01_20261107.md"); FR <- file.path(V4, "R26_补充材料与图的改动_20261107.md")
FU <- file.path(MS, "_supp_parts", "U67_results_exact.md")
stopifnot(md5(F26) == "391421e1f63082f071ce89cc4463f226", md5(FJ) == "66e2b759fed7ed325fdf6fd39fb8779d", md5(FS1) == "28aa010e2d2cc043b854006183d51558", md5(FR) == "948dbeefa53a895e760f3a3a54113b3b",
  md5(FU) == "33d3cff5f6730711376f4b94eec07b66", system2("git", c("diff", "--quiet", "ms-draft-v16-pre", "--", "manuscript/manuscript_v16.md", "manuscript/supplement_v16.md", "manuscript/online_archive_v16.md")) == 0)
B <- rd(F26); M17 <- rd(file.path(MS, "manuscript_v17.md")); V16 <- rd(file.path(MS, "manuscript_v16.md")); J <- jsonlite::fromJSON(FJ); T <- paste(V16, collapse = "\n")
# 0. 底稿
ok0 <- startsWith(B[1], "> **【Claude 稿件 r26b") && identical(B[-(1:2)], M17)
# 1. 正文
once <- vapply(J$old, function(a) nocc(T, a) == 1, TRUE)
for (i in seq_len(nrow(J))) { p <- regexpr(J$old[i], T, fixed = TRUE)[[1]]; T <- paste0(substr(T, 1, p - 1), J$new[i], substr(T, p + nchar(J$old[i]), nchar(T))) }
Z <- strsplit(T, "\n", fixed = TRUE)[[1]]; if (length(Z) < length(M17)) Z <- c(Z, rep("", length(M17) - length(Z)))
okR <- nrow(J) == 25 && all(once) && identical(Z, B[-(1:2)])
TR <- readRDS(file.path(MS, "_v17_build", "U69_text_record.rds")); W <- TR$W; kw <- which(startsWith(M17, "**Word counts:**")); stopifnot(length(kw) == 1)
okW <- grepl(sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ",")), M17[kw], fixed = TRUE) &&
  W[["abs"]] <= 400 && W[["intro"]] <= 400 && W[["disc"]] <= 1000 && W[["body"]] <= 3950
sent <- function(y, a, b) { s <- y[grepl(a, y, fixed = TRUE)]; stopifnot(length(s) == 1); t <- substring(s, regexpr(a, s, fixed = TRUE)); substr(t, 1, regexpr(b, t, fixed = TRUE) + nchar(b) - 1) }
U44 <- list(c("In a post hoc masking stress test using exposure data only, ", "compared 5- and 15-minute arterial-only carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
okU <- all(vapply(U44, function(u) identical(sent(V16, u[1], u[2]), sent(M17, u[1], u[2])), TRUE))
sents <- function(y) unlist(lapply(y[nzchar(y)], function(p) strsplit(p, "(?<=[.?!])\\s+(?=[A-Z(])", perl = TRUE)[[1]]))
sent_of <- function(y, ph) { s <- sents(y); k <- which(grepl(ph, s, fixed = TRUE)); if (length(k) != 1) NA_character_ else s[k] }
FIX <- c("The range from H to H + U can err in both directions", "AI implementations of the specification, developed without the original code or outputs", "AI-written synthetic cases")
meth <- function(y) { a <- which(y == "## Methods"); b <- which(y == "## Results"); stopifnot(length(a) == 1, length(b) == 1); y[a:b] }
okF <- { a <- sent_of(V16, FIX[1]); b <- sent_of(M17, FIX[1]); !is.na(a) && !is.na(b) && identical(a, b) } &&                  # 讨论 two directions 一句：整句逐字不变
  all(vapply(FIX[2:3], function(p) sum(nocc(meth(V16), p)) == 1 && sum(nocc(meth(M17), p)) == 1, TRUE))                         # 方法中的两处 AI 交叉核对措辞：短语逐字不变（v16、v17 的方法中各恰好一次；所在整句随 MD 改写）
# 2. 补充材料
REC <- readRDS(file.path(MS, "_v17_build", "U69_supp_record.rds"))
hit <- function(s, keys) any(vapply(keys, function(k) grepl(k, s, fixed = TRUE), TRUE))
C0 <- rd(file.path(MS, "supplement_v16.md")); C1 <- rd(file.path(MS, "supplement_v17.md"))
guide <- function(x) { a <- which(x == "## Guide to the Supplementary Material"); b <- which(grepl("^## S1[.] ", x)); a:(b - 1) }
g0 <- guide(C0); g1 <- guide(C1)
blk <- function(x, a, b) { i <- which(x == a); j <- which(startsWith(x, b)); stopifnot(length(i) == 1, length(j) == 1, j > i); i:(j - 1) }
b1110 <- blk(C1, "### S11.10 Cases excluded for inadequate blood-pressure data (post hoc)", "## S12. ")
tb <- function(x) { while (length(x) && !nzchar(x[length(x)])) x <- x[-length(x)]; x }
# S11.10：独立做 E1–E4（原文、新文取自 R26 第 S6 节的代码块；E2 的人数另读 U67 的汇总输出）
R26 <- rd(FR); a6 <- which(startsWith(R26, "## S6. ")); b6 <- which(startsWith(R26, "## S7. ")); fz <- which(startsWith(R26, "```") & seq_along(R26) > a6 & seq_along(R26) < b6); stopifnot(length(fz) == 8)
cb <- lapply(seq(1, 8, 2), function(j) R26[(fz[j] + 1):(fz[j + 1] - 1)])
UX <- rd(FU); e1 <- which(UX == cb[[1]][1]); okE1 <- length(e1) == 1 && identical(UX[e1:(e1 + 3)], cb[[1]]); if (okE1) UX[e1:(e1 + 3)] <- cb[[2]]
NN <- sapply(c("C", "R0", "VDB"), function(p) { a <- fread(file.path("derived_local", "U67", "run1", sprintf("U67_%s_A.csv", p)), encoding = "UTF-8"); vapply(c("window_min", "valid_readings", "coverage"), function(it) as.integer(a[kind == "describe" & item == it]$n), 0L) })
lab2 <- c(window_min = "| Window length, min, median (IQR) |", valid_readings = "| Valid readings in the window, n, median (IQR) |", coverage = "| Coverage, %, median (IQR) |")
for (it in names(lab2)) { k <- which(startsWith(UX, lab2[[it]])); stopifnot(length(k) == 1); cc <- strsplit(sub(" \\|$", "", UX[k]), " | ", fixed = TRUE)[[1]]; stopifnot(length(cc) == 4)
  cc[2:4] <- sprintf("%s; n = %s", cc[2:4], format(NN[it, ], big.mark = ",")); UX[k] <- paste0(paste(cc, collapse = " | "), " |") }
kn <- which(startsWith(UX, "*Not computable is not a classification result.")); stopifnot(length(kn) == 1); UX <- append(UX, c(cb[[3]], ""), after = kn - 1L)
ka <- which(startsWith(UX, "*Cases are operations (MOVER) or recordings (VitalDB);")); stopifnot(length(ka) == 1); UX[ka] <- sub("had been excluded before this step.*", paste0("had been excluded before this step.", cb[[4]], "*"), UX[ka], fixed = TRUE)
ok1110 <- okE1 && identical(unname(NN), unname(REC$NNM)) && identical(tb(C1[b1110]), tb(UX))
insL <- c(REC$U67S27, REC$U68S27, REC$P28, REC$B7[[5]])
ins <- c(b1110, which(C1 %in% insL))
keysO <- REC$LOG$old[REC$LOG$old != "—"]; keysN <- REC$LOG$new[REC$LOG$old != "—"]
gone <- which(nzchar(C0) & !(C0 %in% C1)); new <- which(nzchar(C1) & !(C1 %in% C0))
badG <- gone[!(gone %in% g0) & !vapply(C0[gone], hit, TRUE, keys = keysO)]
badN <- new[!(new %in% g1) & !(new %in% ins) & !(C1[new] %in% REC$ROWS) & !vapply(C1[new], hit, TRUE, keys = keysN)]
s1 <- function(x) { a <- which(grepl("^## S1[.] ", x)); b <- which(grepl("^## S2[.] ", x)); x[a:(b - 1)] }
S0 <- s1(C0); S1 <- s1(C1); dS <- which(S0 != S1)
okS1 <- length(S0) == length(S1) && length(dS) == 1 && identical(sub("draft v17 and to sections", "draft v16 and to sections", S1[dS], fixed = TRUE), S0[dS])
nn <- c(new = sum(startsWith(C1, "*Note.* ")), old = sum(nocc(C1, "[Note added in draft")))
okN <- nn[["new"]] == 10 && nn[["old"]] == 0
nr <- c(main = sum(nocc(M17, "rather than not flagged")), supp = sum(nocc(C1, "rather than not flagged")), arc = sum(nocc(rd(file.path(MS, "online_archive_v17.md")), "rather than not flagged")), hand = sum(nocc(C1, "hand-calculated")))
a7 <- which(startsWith(R26, "## S7. ")); b7 <- which(startsWith(R26, "## S8. ")); f7 <- which(startsWith(R26, "```") & seq_along(R26) > a7 & seq_along(R26) < b7); stopifnot(length(f7) == 2)
S7S <- R26[(f7[1] + 1):(f7[2] - 1)]; ok7 <- length(S7S) == 24 && all(vapply(S7S, function(s) sum(nocc(C1, s)) > 0, TRUE))
# 3. 在线档案：独立读入 A14 第 6 版，逐行比对
A16 <- rd(file.path(MS, "online_archive_v16.md")); A17 <- rd(file.path(MS, "online_archive_v17.md")); S <- rd(FS1)
k6 <- which(startsWith(S, "## 6. ")); k7 <- which(startsWith(S, "## 7. ")); sp <- which(S == "---" & seq_along(S) > k6 & seq_along(S) < k7); stopifnot(length(sp) == 2)
N6 <- S[(sp[1] + 1):(sp[2] - 1)]; N6 <- N6[min(which(nzchar(N6))):max(which(nzchar(N6)))]
h16 <- which(A16 == "## A14. Record of AI tool use"); h17 <- which(A17 == "## A14. Record of AI tool use")
L2o <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v16."
L2n <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v17."
ARC <- readRDS(file.path(MS, "_v17_build", "U69_archive_record.rds"))
okA <- FALSE; dA <- "定位失败"
if (length(h16) == 1 && length(h17) == 1 && h17 == h16 + 2L) {
  k65 <- which(startsWith(A16, "| 2026-11-07 | [U65: supplementary description of")); kn <- which(A16 == L2o)
  pre17 <- A17[seq_len(h17 - 1)]; u67 <- which(startsWith(pre17, "| 2026-11-07 | [U67: ")); u68 <- which(startsWith(pre17, "| 2026-11-07 | [U68: "))
  okA <- length(k65) == 1 && length(kn) == 1 && identical(u67, k65 + 1L) && identical(u68, k65 + 2L) && identical(pre17[c(u67, u68)], ARC$EN) && identical(pre17[-c(u67, u68)], replace(A16[seq_len(h16 - 1)], kn, L2n)) &&
    identical(A17[h17:length(A17)], N6) && startsWith(ARC$ZH[["U67"]], "| 2026-11-07 | 【U67：") && startsWith(ARC$ZH[["U68"]], "| 2026-11-07 | 【U68：")
  dA <- sprintf("A14 之前只差第 %d 行（编号说明）与 A2 中 U65 一行（第 %d 行）之后加的 U67、U68 两行（第 %s 行）；A14（第 %d–%d 行）与补充 01 第 6 节两条分隔线之间的英文逐行相同",
    kn, k65, paste(c(u67, u68), collapse = "、"), h17, length(A17))
}
# 4. deviations.md
T0 <- tempfile(fileext = ".md"); stopifnot(system2("git", c("show", "u68-r1:deviations.md"), stdout = T0) == 0); okD <- identical(rd(T0), rd("deviations.md"))
ok <- ok0 && okR && okW && okU && okF && okS1 && okN && okA && okD && ok1110 && ok7 && !length(badG) && !length(badN) && all(nr == 0)
yn <- function(b) if (b) "是" else "**否**"
writeLines(c("# V8h（v16 → r26b → v17；补充材料与在线档案 v16 → v17）：逐行核对（R/U69_v8h_check.R 自动生成）", "", sprintf("生成：%s。r26b MD5 %s；v17：manuscript_v17.md（MD5 %s）、supplement_v17.md（MD5 %s）、online_archive_v17.md（MD5 %s）；deviations.md（MD5 %s）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F26), md5(file.path(MS, "manuscript_v17.md")), md5(file.path(MS, "supplement_v17.md")), md5(file.path(MS, "online_archive_v17.md")), md5("deviations.md")), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
  sprintf("- 底稿 r26b 第 1 行是 Claude 的稿件说明；去掉第 1–2 行与 manuscript_v17.md 逐行相同：%s", yn(ok0)),
  sprintf("- 正文：25 条原文在 v16 中各恰好一次：%s；从 v16 独立做 25 处替换，与 r26b 去掉第 1–2 行逐行相同：%s", yn(all(once)), yn(okR)),
  sprintf("- 字数行的四个数为组装脚本的计数（%d、%d、%d、%d），不超过上限：%s", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], yn(okW)),
  sprintf("- U44 三句（方法 Q1 一句、结果 Q1 两句）与 v16 逐字相同：%s；讨论 two directions 一句与 v16 整句逐字相同、方法中两处 AI 交叉核对措辞（短语）在 v16、v17 的方法中各恰好一次：%s", yn(okU), yn(okF)),
  sprintf("- 补充材料 S11.10 与 U67 精确数版做 E1–E4（本脚本独立地做；E2 的人数 %s，读自 U67 的汇总输出）之后逐行相同：%s", paste(NN, collapse = "/"), yn(ok1110)),
  sprintf("- 补充材料 S1：只有 %d 行不同（说明，draft v16 → draft v17）：%s", length(dS), yn(okS1)),
  sprintf("- 补充材料的注：以「*Note.* 」开头的段 %d 处，「[Note added in draft」%d 处：%s", nn[["new"]], nn[["old"]], yn(okN)),
  sprintf("- 补充材料：v16 中不再逐字出现的行 %d 行（导读中 %d 行，含记录的原文 %d 行，不属于两者 %d 行）；v17 中新出现的行 %d 行（导读中 %d 行，插入的 S11.10、S2.7 两条、S2.8 新段与 Box S1 两行中 %d 行，S2.2 表末 %d 行，含记录的新文 %d 行，不属于以上 %d 行）",
    length(gone), sum(gone %in% g0), length(gone) - sum(gone %in% g0) - length(badG), length(badG),
    length(new), sum(new %in% g1), sum(new %in% ins & !(new %in% g1)), sum(C1[new] %in% REC$ROWS & !(new %in% g1) & !(new %in% ins)),
    length(new) - sum(new %in% g1) - sum(new %in% ins & !(new %in% g1)) - sum(C1[new] %in% REC$ROWS & !(new %in% g1) & !(new %in% ins)) - length(badN), length(badN)),
  if (length(badG)) paste0("  - 不属于的原行：", paste(substr(C0[badG], 1, 100), collapse = " ／ ")) else character(), if (length(badN)) paste0("  - 不属于的新行：", paste(substr(C1[badN], 1, 100), collapse = " ／ ")) else character(),
  sprintf("- 「rather than not flagged」：正文 %d 处、补充材料 %d 处、在线档案 %d 处；补充材料中「hand-calculated」%d 处（都应为 0）", nr[["main"]], nr[["supp"]], nr[["arc"]], nr[["hand"]]),
  sprintf("- R26 第 S7 节的 24 个字符串都在补充材料 v17 中：%s", yn(ok7)),
  sprintf("- 在线档案：v17 与 v16 相比只有 A14、编号说明（目录行）与 A2 的 U67、U68 两行三处差异：%s；%s", yn(okA), dA),
  sprintf("- deviations.md：与 tag u68-r1 相同：%s", yn(okD))), file.path("output_safe", "U69_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V8h(v16->r26b->v17) %s; supplement gone %d (bad %d), new %d (bad %d)\n", if (ok) "PASS" else "FAIL", length(gone), length(badG), length(new), length(badN)))
