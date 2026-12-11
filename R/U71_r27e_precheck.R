# ============================================================
# U71 补充 02 第 2 节：R27c–R27e 预检（只核对，不改稿）→ output_safe/R27e_precheck.md（写法同 R/U71_r27b_precheck.R）
#   1. r27b 去头稿（行尾 LF，保留文件末尾的换行）依次应用 R27c、R27d、R27e 三份替换表：每项 old 在当时的文本中恰好出现一次；
#      每一步的结果分别与 r27c、r27d、r27e 去头稿（LF，含末尾换行）逐字相同；三份去头稿的 MD5 应为 9d482ac6…、c8b15457…、fe26fb75…
#   2. r27e 的字数（R/U25b_manuscript.R 的 clean()、words() 与 R/U50_text.R 的 cnt()）：应为摘要 399、引言 389、讨论 998、正文主体 3,947
#   3. 参考文献 38 条；正文（Abstract 至 Declarations 之前）首次引用顺序 1–38 连续
#   4. 不再出现「all adult anesthetics」「hospital-wide」「from the later of anesthesia and recording start」（报告全文与正文两个范围）；
#      U44 的方法一句、结果两句与讨论「two directions」一句与 v17 逐字相同
#   有对不上的：只报告，不改稿。只读稿件与草稿，不写任何稿件文件。运行：Rscript --vanilla R/U71_r27e_precheck.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
V4 <- file.path("manuscript", "v4_input"); F17 <- file.path("manuscript", "manuscript_v17.md")
FD <- c(b = "manuscript_v4_draft_r27b_20261108.md", c = "manuscript_v4_draft_r27c_20261108.md", d = "manuscript_v4_draft_r27d_20261108.md", e = "manuscript_v4_draft_r27e_20261109.md")
FJ <- c(c = "R27c_replacements.json", d = "R27d_replacements.json", e = "R27e_replacements.json")
MD_IN <- c(b = "4a2a3653a961498dc2687811e106b325", c = "93c8ce8e532f7204f7f6deaef3fedb3f", d = "ea370d2be4b7d6a4ce5dd91a96bb36ae", e = "46c62252d12c0717449f6caf928dc8f4",
           jc = "91a43d433a87ce189f00d0f4095f842e", jd = "ebf8969c4ff74300f39d06f8eeed432f", je = "25cdb2c174d03e3f18305879169fc1e0")
MD_HEADLESS <- c(b = "096a343c18cf88ab5800f209282f22f3", c = "9d482ac6e5e26fc6df86f410dba98d62", d = "c8b154570a9ad5cc8235a5a157ca9af5", e = "fe26fb75afc633acce51383345754515")
md_now <- c(vapply(FD, function(f) md5(file.path(V4, f)), ""), setNames(vapply(FJ, function(f) md5(file.path(V4, f)), ""), c("jc", "jd", "je")))
ok_in <- md_now[names(MD_IN)] == MD_IN
TAG <- c(b = "r27b", c = "r27c", d = "r27d", e = "r27e")
hl <- lapply(names(FD), function(k) { B <- rd(file.path(V4, FD[[k]])); stopifnot(startsWith(B[1], sprintf("> **【Claude 稿件 %s", TAG[[k]])), B[2] == ""); B[-(1:2)] }); names(hl) <- names(FD)
lf <- function(lines) paste0(paste(lines, collapse = "\n"), "\n")                  # 行尾 LF，保留末尾换行
lfmd5 <- function(txt) { tf <- tempfile(); con <- file(tf, "wb"); writeBin(charToRaw(enc2utf8(txt)), con); close(con); md5(tf) }
ok_hl <- vapply(names(FD), function(k) lfmd5(lf(hl[[k]])) == MD_HEADLESS[[k]], TRUE)
# ---------- 1. 依次应用三份替换表 ----------
T <- lf(hl$b); STEP <- list()
for (k in c("c", "d", "e")) { J <- jsonlite::fromJSON(file.path(V4, FJ[[k]]), simplifyVector = TRUE); stopifnot(is.data.frame(J), all(c("old", "new") %in% names(J)))
  T0 <- T; n0 <- integer(nrow(J)); n1 <- integer(nrow(J))
  for (i in seq_len(nrow(J))) { n0[i] <- nocc(T0, J$old[i]); n1[i] <- nocc(T, J$old[i]); if (n1[i] == 1) T <- sub(J$old[i], J$new[i], T, fixed = TRUE) }
  STEP[[k]] <- list(n = nrow(J), once = all(n0 == 1 & n1 == 1), bad = which(!(n0 == 1 & n1 == 1)), same = identical(T, lf(hl[[k]])),
                    nl = c(length(strsplit(T, "\n", fixed = TRUE)[[1]]), length(hl[[k]]))) }
ok_steps <- all(vapply(STEP, function(s) s$once && s$same, TRUE))
B <- c("", "", hl$e); B0 <- hl$e; X <- rd(F17)
# ---------- 2. 字数 ----------
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
u50 <- rd("R/U50_text.R"); a <- one(startsWith(u50, "drop_ph <- function")); b <- one(startsWith(u50, "over <- function")); stopifnot(b - a == 5); eval(parse(text = u50[a:b], encoding = "UTF-8"))
W <- cnt(B); WE <- c(abs = 399, intro = 389, disc = 998, body = 3947); ok_w <- all(unlist(W[names(WE)]) == WE)
# ---------- 3. 文献与首次引用顺序 ----------
rng <- function(y) y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]
cites <- function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))
sup1 <- function(y) { b <- rng(y); s <- unlist(regmatches(b, gregexpr("<sup>[^<]+</sup>", b))); unique(unlist(lapply(gsub("</?sup>", "", s), cites))) }
r0 <- one(B0 == "## References"); nref <- sum(grepl("^[0-9]+\\. ", B0[(r0 + 1):length(B0)]) & cumsum(grepl("^## ", B0[(r0 + 1):length(B0)])) == 0)
ord <- sup1(B0); ok_ref <- nref == 38; ok_ord <- identical(ord, 1:38)
# ---------- 4. 字串与逐字不变的句子 ----------
GONE <- c("all adult anesthetics", "hospital-wide", "from the later of anesthesia and recording start")
gone_all <- vapply(GONE, function(s) nocc(paste(B0, collapse = "\n"), s), 0L); gone_body <- vapply(GONE, function(s) nocc(paste(rng(B0), collapse = "\n"), s), 0L); ok_gone <- all(gone_all == 0)
sent <- function(y, start, end) { s <- y[one(grepl(start, y, fixed = TRUE))]; a <- regexpr(start, s, fixed = TRUE); t <- substring(s, a); substr(t, 1, regexpr(end, t, fixed = TRUE) + nchar(end) - 1) }
U44 <- rbind(c("In a post hoc masking stress test using exposure data only, ", "compared 5- and 15-minute arterial-only carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
s44 <- tryCatch({ a1 <- apply(U44, 1, function(r) sent(X, r[1], r[2])); b1 <- apply(U44, 1, function(r) sent(B0, r[1], r[2])); a1 == b1 }, error = function(e) rep(NA, 3)); ok_u44 <- isTRUE(all(s44))
sents <- function(y) unlist(lapply(y[nzchar(y)], function(p) strsplit(p, "(?<=[.?!])\\s+(?=[A-Z(])", perl = TRUE)[[1]]))
sent_of <- function(y, ph) { s <- sents(y); k <- which(grepl(ph, s, fixed = TRUE)); if (length(k) != 1) NA_character_ else s[k] }
TD <- "The range from H to H + U can err in both directions"; td17 <- sent_of(X, TD); tdB <- sent_of(B0, TD); ok_td <- !is.na(td17) && !is.na(tdB) && identical(td17, tdB)
# ---------- 报告 ----------
yn <- function(x) if (isTRUE(x)) "是" else "**否**"
RES <- c(输入MD5 = all(ok_in), 四份去头稿MD5 = all(ok_hl), R27c一步 = STEP$c$once && STEP$c$same, R27d一步 = STEP$d$once && STEP$d$same, R27e一步 = STEP$e$once && STEP$e$same,
         字数 = ok_w, 文献38条 = ok_ref, 引用顺序1到38 = ok_ord, 三个字串不再出现 = ok_gone, U44三句与v17相同 = ok_u44, two_directions一句相同 = ok_td)
L <- c("# R27c–R27e 预检（U71 补充 02 第 2 节；R/U71_r27e_precheck.R 自动生成）", "",
  sprintf("生成：%s。只核对，不改稿；有对不上的只报告。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  sprintf("结论：%s（%d 项中相符 %d 项）", if (all(RES)) "全部相符" else "**有对不上的项**", length(RES), sum(RES)), "",
  "| 项 | 结果 |", "|---|---|", sprintf("| %s | %s |", names(RES), vapply(RES, yn, "")), "",
  "## 1. 输入与三步替换", "",
  sprintf("- MD5：%s", paste(sprintf("%s %s（%s）", c(FD, FJ)[c(names(FD), names(FJ))], md_now[c(names(FD), "jc", "jd", "je")], vapply(ok_in[c(names(FD), "jc", "jd", "je")], yn, "")), collapse = "；")),
  sprintf("- 去掉开头两行（LF，含末尾换行）的 MD5 与预期相同：%s", paste(sprintf("%s %s", TAG, vapply(ok_hl, yn, "")), collapse = "；")),
  vapply(c("c", "d", "e"), function(k) { s <- STEP[[k]]; sprintf("- %s（%d 项）：每项 old 在当时的文本中恰好一次：%s%s；结果与 %s 去头稿逐字相同：%s（行数 %d / %d）", FJ[[k]], s$n, yn(s$once),
    if (s$once) "" else paste0("（不是一次的项：第 ", paste(s$bad, collapse = "、"), " 项）"), TAG[[k]], yn(s$same), s$nl[1], s$nl[2]) }, ""), "",
  "## 2. r27e 的字数（组装脚本的算法）", "",
  sprintf("- 摘要 %d、引言 %d、讨论 %d、正文主体 %s；指令：399、389、998、3,947。相同：%s", W[["abs"]], W[["intro"]], W[["disc"]], format(W[["body"]], big.mark = ","), yn(ok_w)), "",
  "## 3. 参考文献", "",
  sprintf("- 参考文献表 %d 条（应为 38）：%s；正文首次引用顺序为 1–38 连续：%s%s", nref, yn(ok_ref), yn(ok_ord), if (ok_ord) "" else paste0("（实际：", paste(ord, collapse = ","), "）")), "",
  "## 4. 字串与逐字不变的句子", "",
  sprintf("- 「%s」：全文 %d 处，正文（Abstract 至 Declarations 之前）%d 处", GONE, gone_all, gone_body),
  sprintf("- U44 三句（方法 Q1 一句、结果 Q1 两句）与 v17 逐字相同：%s", if (all(is.na(s44))) "**否**（定位失败）" else paste(vapply(s44, yn, ""), collapse = " / ")),
  sprintf("- 讨论「two directions」一句与 v17 逐字相同：%s", yn(ok_td)), "",
  "稿件文件都没有改：只读 manuscript_v17.md 与 r27b–r27e 草稿。")
writeLines(L, file.path("output_safe", "R27e_precheck.md"), useBytes = TRUE)
cat(sprintf("R27e precheck: %d/%d items match; words %s; refs %d\n", sum(RES), length(RES), paste(unlist(W[names(WE)]), collapse = "/"), nref))
