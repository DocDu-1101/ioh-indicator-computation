# ============================================================
# U72（v18 试组装，指令 manuscript/v18_input/给ClaudeCode的指令_v18试组装_20261115.md 第 1 步）：正文 v18-pre
#   manuscript/manuscript_v18pre.md = r30b（manuscript/v18_input/main_text_r30b.md，MD5 5b05fe63…）只做三处改动（R18-3 由补充 03 加入；结果须与 r30c 逐字节相同）：
#     R18-1：删去「[待确认：作者审阅并批准全部分析决定后保留此句：] 」（含末尾一个空格）
#     R18-2（有条件）：S-26 的核对成立时，图 3 图注「(1,326 of 1,363 in C; 725 of 745 in F).」→「(1,326 of 1,363 in C; 725 of 745 in F; Supplement S7).」
#       S-26 的只读核对（v3-real-r1 的 U12_lib.R::pop_VDB 对 13 个变量取完整病例，模型 R/U28_l.R 只用 age、asa3、proc、mis、log_dur）成立：参数 S26=TRUE
#     标题页字数一行：四个数换成脚本算出的数（算法同 R/U46_wordcount.R：R/U25b_manuscript.R 的 clean()、words() 与 R/U50_text.R 的 cnt()），其后的方括号保留
#   核对（不符即停；写进 output_safe/U72_text.md）：去掉两处（与字数行）后与 r30b 逐字相同；字数应为 397、393、952、3,950，不超过上限且正文主体 ≤3,958；
#     另按空格分词计一次（去掉 <sup> 上标、标题行、分隔线与作者的「[待…]」占位；Claude 11-09 的确认）；首次引用顺序 1–38；四句逐字不变（各恰好一次）；「[待确认」恰好 10 处
#   写出：LF 行尾（同 r30b）。只读稿件，不读数据。运行：Rscript --vanilla R/U72_text.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
FB <- file.path("manuscript", "v18_input", "main_text_r30b.md"); stopifnot(md5(FB) == "5b05fe63cae6f931ecac36285edf76f6")
FO <- file.path("manuscript", "manuscript_v18pre.md"); S26 <- TRUE
# 补充 03 第二节：再加 R18-3（文献 5 末尾加一句）；写出的文件须与 r30c（v18_input/main_text_r30c_s03.md，MD5 e77dcaa7…）逐字节相同。原文、新文从补充 03 中取（「- 原：`…`」「- 新：`…`」）
FC <- file.path("manuscript", "v18_input", "main_text_r30c_s03.md"); FB3 <- file.path("manuscript", "v18_input", "给ClaudeCode的指令_v18试组装_补充03_20261115_s03.md")
stopifnot(md5(FC) == "e77dcaa7449e1606d3ea0907a4c84432", md5(FB3) == "036704bf7a55b9b1a498a879288c2d9f")
B3 <- rd(FB3); a3 <- one(B3 == "## 二、正文：R18-3"); b3 <- one(B3 == "### 2. 核对"); z3 <- B3[a3:b3]
R3o <- sub("`$", "", sub("^- 原：`", "", z3[startsWith(z3, "- 原：`")])); R3n <- sub("`$", "", sub("^- 新：`", "", z3[startsWith(z3, "- 新：`")]))
stopifnot(length(R3o) == 1, length(R3n) == 1, R3n == paste0(R3o, ". Sign-in required when checked on November 15, 2026."))
B <- rd(FB); T0 <- paste0(paste(B, collapse = "\n"), "\n")
R1 <- "[待确认：作者审阅并批准全部分析决定后保留此句：] "
R2o <- "(1,326 of 1,363 in C; 725 of 745 in F)."; R2n <- "(1,326 of 1,363 in C; 725 of 745 in F; Supplement S7)."
STOP <- character()
n1 <- nocc(T0, R1); n2 <- nocc(T0, R2o); if (n1 != 1) STOP <- c(STOP, sprintf("R18-1 的原文出现 %d 次", n1)); if (n2 != 1) STOP <- c(STOP, sprintf("R18-2 的原文出现 %d 次", n2))
n3 <- nocc(T0, R3o); if (n3 != 1) STOP <- c(STOP, sprintf("R18-3 的原文出现 %d 次", n3))
T1 <- sub(R1, "", T0, fixed = TRUE); if (S26) T1 <- sub(R2o, R2n, T1, fixed = TRUE); T1 <- sub(R3o, R3n, T1, fixed = TRUE)
Y <- strsplit(T1, "\n", fixed = TRUE)[[1]]
# ---------- 字数 ----------
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
u50 <- rd("R/U50_text.R"); a <- one(startsWith(u50, "drop_ph <- function")); b <- one(startsWith(u50, "over <- function")); stopifnot(b - a == 5); eval(parse(text = u50[a:b], encoding = "UTF-8"))
W <- cnt(Y); WE <- c(abs = 397, intro = 393, disc = 952, body = 3950)
para <- function(y, h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1] - 1; z <- y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
rngs <- function(y) { a <- one(y == "## Introduction"); b <- one(y == "## Declarations"); bd <- y[a:(b - 1)]; bd <- bd[nzchar(bd) & !grepl("^#+ |^---$", bd)]
  ab <- y[one(grepl("^\\*\\*Background\\.\\*\\*", y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", y))]; ab <- ab[nzchar(ab)]; list(abs = ab, intro = para(y, "## Introduction"), disc = para(y, "## Discussion"), body = bd) }
ws_n <- function(s) { s <- drop_ph(gsub("<sup>[^<]*</sup>", "", s)); tk <- unlist(strsplit(s, "[[:space:]]+")); sum(nzchar(tk)) }
WS <- vapply(rngs(Y), ws_n, 0L)
LIM <- c(abs = 400, intro = 400, disc = 1000, body = 4000)
if (any(unlist(W[names(LIM)]) > LIM)) STOP <- c(STOP, "字数超过上限")
if (W[["body"]] > 3958) STOP <- c(STOP, sprintf("正文主体 %d 超过 3,958（要为伦理一句与 U71 一句留 42 词）", W[["body"]]))
ok_wexp <- all(unlist(W[names(WE)]) == WE)
# 标题页字数一行
kw <- one(startsWith(Y, "**Word counts:**")); WRX <- "abstract [0-9]+, introduction [0-9]+, discussion [0-9,]+, body of text excluding abstract and references [0-9,]+"
oldw <- regmatches(Y[kw], regexpr(WRX, Y[kw])); stopifnot(length(oldw) == 1)
neww <- sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ","))
Y[kw] <- sub(oldw, neww, Y[kw], fixed = TRUE); stopifnot(grepl("[v18：", Y[kw], fixed = TRUE))
T2 <- paste0(paste(Y, collapse = "\n"), "\n")
# ---------- 与 r30b 的关系：撤回两处与字数行后应与 r30b 逐字相同 ----------
back <- sub(R3n, R3o, T2, fixed = TRUE); if (S26) back <- sub(R2n, R2o, back, fixed = TRUE)
BY <- strsplit(back, "\n", fixed = TRUE)[[1]]; BY[kw] <- B[kw]                          # 字数行恢复原文（它只换了四个数）
k79 <- which(B != BY | is.na(BY)); ok_rel <- length(BY) == length(B) && length(k79) == 1 && identical(sub(R1, "", B[k79], fixed = TRUE), BY[k79])
if (!ok_rel) STOP <- c(STOP, "去掉 R18-1、R18-2、R18-3 与字数行之后与 r30b 不逐字相同")
CR <- readBin(FC, "raw", file.size(FC)); ok_r30c <- identical(charToRaw(enc2utf8(T2)), CR); if (!ok_r30c) STOP <- c(STOP, "与 r30c 不逐字节相同")   # 补充 03 的停下条件
WMR <- c(methods = words(drop_ph(para(Y, "## Methods"))), results = words(drop_ph(para(Y, "## Results")))); ok_wmr <- identical(unname(WMR), c(1397L, 1208L)) || identical(unname(WMR), c(1397, 1208))
WSMR <- c(methods = ws_n(para(Y, "## Methods")), results = ws_n(para(Y, "## Results")))
# ---------- 引用、四句、占位 ----------
rng <- function(y) y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]
# 第 1 次运行只认连字符「-」；r30b 的范围用短横线「–」（如 11–14），解析为 NA。改为两者都认，判断要求不变（第 1 次的报告另存为 manuscript/_v18_build/U72_text_firstrun.md）
cites <- function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(trimws(u), "[-–]")[[1]]); stopifnot(!anyNA(r)); if (length(r) == 2) r[1]:r[2] else r }))
sup1 <- function(y) { b <- rng(y); s <- unlist(regmatches(b, gregexpr("<sup>[^<]+</sup>", b))); unique(unlist(lapply(gsub("</?sup>", "", s), cites))) }
ord <- sup1(Y); ok_ord <- identical(ord, 1:38); if (!ok_ord) STOP <- c(STOP, sprintf("首次引用顺序不是 1–38：%s", paste(ord, collapse = ",")))
r0 <- one(Y == "## References"); nref <- sum(grepl("^[0-9]+\\. ", Y[(r0 + 1):length(Y)]) & cumsum(grepl("^## ", Y[(r0 + 1):length(Y)])) == 0)
FOUR <- c(
  "In a post hoc masking stress test using exposure data only, as in masking of intensive-care records,<sup>21</sup> we sampled reconstructed arterial records at the cuff recording times of other MOVER patients and compared 5- and 15-minute arterial-only carry-forward.",
  "In the masking stress test (post hoc), with 5-minute carry-forward, 1.3% (95% CI, 0.8%–1.8%), 0.8% (0.1%–1.9%) and 1.9% (1.3%–2.6%) of masked replicates of reference-flagged arterial records were classified as not flagged regardless in the confirmation, discovery and VitalDB cohorts (127, 88 and 225 patients).",
  "Extending carry-forward to 15 minutes, which by construction can only resolve indeterminate classifications, changed the indeterminate proportion by −12.4, −12.8 and −14.7 percentage points among all eligible records and classification as not flagged regardless among masked replicates of reference-flagged records by 2.0, 1.0 and 2.8 points (paired 95% CIs, Supplement S11).",
  "The range from H to H + U can err in both directions: uncovered minutes count as possibly below 65 mmHg, even between normal readings, while carry-forward can undercount or overcount hypotensive minutes.")
n4 <- vapply(FOUR, function(s) nocc(T2, s), 0L, USE.NAMES = FALSE); ok_four <- all(n4 == 1); if (!ok_four) STOP <- c(STOP, sprintf("四句中有不是恰好一次的（%s）", paste(n4, collapse = "/")))
n17 <- vapply(FOUR, function(s) nocc(paste(rd(file.path("manuscript", "manuscript_v17.md")), collapse = "\n"), s), 0L, USE.NAMES = FALSE)
nph <- nocc(T2, "[待确认"); ok_ph <- nph == 10; if (!ok_ph) STOP <- c(STOP, sprintf("「[待确认」%d 处（应为 10）", nph))
nv18 <- nocc(T2, "[v18：")
# ---------- 写出 ----------
if (!length(STOP)) { con <- file(FO, "wb"); writeBin(charToRaw(enc2utf8(T2)), con); close(con); stopifnot(identical(paste0(paste(rd(FO), collapse = "\n"), "\n"), T2)) }
yn <- function(x) if (isTRUE(x)) "是" else "**否**"
L <- c("# U72：正文 v18-pre（v18 试组装第 1 步；R/U72_text.R 自动生成）", "",
  sprintf("生成：%s。底稿 r30b（`manuscript/v18_input/main_text_r30b.md`，MD5 %s）。%s", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(FB),
          if (length(STOP)) "**停下：**" else sprintf("`manuscript/manuscript_v18pre.md`（MD5 %s，LF 行尾）。", md5(FO))), "",
  if (length(STOP)) paste0("- ", STOP) else character(),
  sprintf("- R18-1：原文在 r30b 中 %d 次，已删去（含末尾空格）。", n1),
  sprintf("- R18-2：S-26 的核对%s；原文在 r30b 中 %d 次，%s。", if (S26) "成立" else "不成立", n2, if (S26) "已改为「…; Supplement S7).」" else "没有改"),
  sprintf("- R18-3（补充 03 第二节）：原文在 r30b 中 %d 次，文献 5 末尾已加「. Sign-in required when checked on November 15, 2026.」。", n3),
  sprintf("- 去掉 R18-1、R18-2、R18-3 与字数行的四个数之后，与 r30b 逐字相同：%s（%d 行）。", yn(ok_rel), length(B)),
  sprintf("- 与 r30c（`manuscript/v18_input/main_text_r30c_s03.md`，MD5 %s）逐字节相同：%s。", md5(FC), yn(ok_r30c)),
  sprintf("- 字数（组装脚本的算法）：摘要 %d、引言 %d、讨论 %d、正文主体 %s；指令 397、393、952、3,950，相同：%s；上限 400、400、1,000、4,000 与正文主体 ≤3,958：%s。",
          W[["abs"]], W[["intro"]], W[["disc"]], format(W[["body"]], big.mark = ","), yn(ok_wexp), yn(all(unlist(W[names(LIM)]) <= LIM) && W[["body"]] <= 3958)),
  sprintf("- 按空格分词（去掉 <sup> 上标、标题行、分隔线与作者的「[待…]」占位）：摘要 %d、引言 %d、讨论 %d、正文主体 %s。", WS[["abs"]], WS[["intro"]], WS[["disc"]], format(WS[["body"]], big.mark = ",")),
  sprintf("- 方法与结果（补充 03 第二节 2；算法同上）：项目脚本 方法 %s、结果 %s（补充 03：1,397、1,208，相同：%s）；按空格分词 方法 %s、结果 %s。", format(WMR[["methods"]], big.mark = ","), format(WMR[["results"]], big.mark = ","), yn(ok_wmr), format(WSMR[["methods"]], big.mark = ","), format(WSMR[["results"]], big.mark = ",")),
  sprintf("- 标题页字数一行：「%s」→「%s」，其后的方括号保留。", oldw, neww),
  sprintf("- 正文首次引用顺序为 1–38：%s；参考文献 %d 条。", yn(ok_ord), nref),
  sprintf("- 四句逐字不变（在 v18-pre 中各恰好一次）：%s（%s）；在 v17 中的次数（只记录）：%s。", yn(ok_four), paste(n4, collapse = "/"), paste(n17, collapse = "/")),
  sprintf("- 「[待确认」%d 处（应为 10）：%s；「[v18：」%d 处。", nph, yn(ok_ph), nv18))
writeLines(L, file.path("output_safe", "U72_text.md"), useBytes = TRUE)
saveRDS(list(W = W, WS = WS, WMR = WMR, WSMR = WSMR, ok_r30c = ok_r30c, n3 = n3, nref = nref, ord = ord, n4 = n4, nph = nph, nv18 = nv18, ok_rel = ok_rel, S26 = S26), file.path("manuscript", "_v18_build", "U72_text_record.rds"))
cat(sprintf("U72 text: %s; words %s; whitespace %s; refs %d; placeholders %d\n", if (length(STOP)) paste("STOP:", paste(STOP, collapse = " | ")) else "ok",
            paste(unlist(W[c("abs", "intro", "disc", "body")]), collapse = "/"), paste(WS, collapse = "/"), nref, nph))
if (length(STOP)) quit(status = 1)
