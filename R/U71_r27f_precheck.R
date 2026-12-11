# ============================================================
# U71 补充 03 第 3 节：R27f 预检（只核对，不改稿）→ output_safe/R27f_precheck.md（写法同 R/U71_r27e_precheck.R）
#   1. r27e 去头稿（LF，保留末尾换行；MD5 fe26fb75…）应用 R27f_replacements.json：每项 old 恰好出现一次；结果与 r27f 去头稿（5c00f050…）逐字相同
#   2. 字数，两种：
#      (i) 项目的字数脚本（R/U25b_manuscript.R 的 clean()、words() 与 R/U50_text.R 的 cnt()）：应为摘要 400、引言 389、讨论 997、正文主体 3,940
#      (ii) 按空格分词：同样的范围（摘要 = Background 至 Conclusions；讨论 = 该节段落；正文主体 = Introduction 至 Declarations 之前），去掉 <sup> 上标、标题行与分隔线，
#           按空白切分，计全部非空的词；应为摘要 400、讨论 998、正文主体 3,948。指令没有说作者的「[待…]」占位是否去掉，两种都算（保留 / 去掉），都写进报告
#   3. 不再出现「missed hypotension is possible」「differed in direction」「arterial-only rules of an earlier」「5.7%–6.3%」「Measurement is unlikely」（全文与正文两个范围）；
#      U44 的方法一句、结果两句与讨论「two directions」一句与 v17 逐字相同
#   有对不上的：只报告，不改稿。只读稿件与草稿。运行：Rscript --vanilla R/U71_r27f_precheck.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
V4 <- file.path("manuscript", "v4_input"); F17 <- file.path("manuscript", "manuscript_v17.md")
FE <- file.path(V4, "manuscript_v4_draft_r27e_20261109.md"); FF <- file.path(V4, "manuscript_v4_draft_r27f_20261109.md"); FJ <- file.path(V4, "R27f_replacements.json")
md_now <- c(r27e = md5(FE), r27f = md5(FF), json = md5(FJ))
ok_in <- md_now == c(r27e = "46c62252d12c0717449f6caf928dc8f4", r27f = "97cc55381c1e9b261e86f59ced4d86c3", json = "a9cc739b61d479846a8a05db090afd1a")
hl <- function(f, tag) { B <- rd(f); stopifnot(startsWith(B[1], sprintf("> **【Claude 稿件 %s", tag)), B[2] == ""); B[-(1:2)] }
E0 <- hl(FE, "r27e"); B0 <- hl(FF, "r27f"); X <- rd(F17)
lf <- function(lines) paste0(paste(lines, collapse = "\n"), "\n")
lfmd5 <- function(txt) { tf <- tempfile(); con <- file(tf, "wb"); writeBin(charToRaw(enc2utf8(txt)), con); close(con); md5(tf) }
ok_hl <- c(r27e = lfmd5(lf(E0)) == "fe26fb75afc633acce51383345754515", r27f = lfmd5(lf(B0)) == "5c00f050a0638749cddec22874f5537b")
# ---------- 1. 替换 ----------
J <- jsonlite::fromJSON(FJ, simplifyVector = TRUE); stopifnot(is.data.frame(J), all(c("old", "new") %in% names(J)))
T0 <- lf(E0); T <- T0; n0 <- integer(nrow(J)); n1 <- integer(nrow(J))
for (i in seq_len(nrow(J))) { n0[i] <- nocc(T0, J$old[i]); n1[i] <- nocc(T, J$old[i]); if (n1[i] == 1) T <- sub(J$old[i], J$new[i], T, fixed = TRUE) }
ok_once <- all(n0 == 1 & n1 == 1); ok_same <- identical(T, lf(B0)); nlT <- length(strsplit(T, "\n", fixed = TRUE)[[1]])
# ---------- 2. 字数 ----------
B <- c("", "", B0)
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
u50 <- rd("R/U50_text.R"); a <- one(startsWith(u50, "drop_ph <- function")); b <- one(startsWith(u50, "over <- function")); stopifnot(b - a == 5); eval(parse(text = u50[a:b], encoding = "UTF-8"))
W <- cnt(B); WE <- c(abs = 400, intro = 389, disc = 997, body = 3940); ok_w <- all(unlist(W[names(WE)]) == WE)
para <- function(y, h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1] - 1; z <- y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
rngs <- function(y) { a <- one(y == "## Introduction"); b <- one(y == "## Declarations"); bd <- y[a:(b - 1)]; bd <- bd[nzchar(bd) & !grepl("^#+ |^---$", bd)]
  ab <- y[one(grepl("^\\*\\*Background\\.\\*\\*", y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", y))]; ab <- ab[nzchar(ab)]; list(abs = ab, disc = para(y, "## Discussion"), body = bd) }
ws_n <- function(s, drop) { s <- gsub("<sup>[^<]*</sup>", "", s); if (drop) s <- drop_ph(s); tk <- unlist(strsplit(s, "[[:space:]]+")); sum(nzchar(tk)) }
RG <- rngs(B); WS_keep <- vapply(RG, ws_n, 0L, drop = FALSE); WS_drop <- vapply(RG, ws_n, 0L, drop = TRUE)
WSE <- c(abs = 400, disc = 998, body = 3948); ok_ws_keep <- all(WS_keep[names(WSE)] == WSE); ok_ws_drop <- all(WS_drop[names(WSE)] == WSE); ok_ws <- ok_ws_keep || ok_ws_drop
# ---------- 3. 字串与逐字不变的句子 ----------
rng <- function(y) y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]
GONE <- c("missed hypotension is possible", "differed in direction", "arterial-only rules of an earlier", "5.7%–6.3%", "Measurement is unlikely")
gone_all <- vapply(GONE, function(s) nocc(paste(B0, collapse = "\n"), s), 0L); gone_body <- vapply(GONE, function(s) nocc(paste(rng(B0), collapse = "\n"), s), 0L); ok_gone <- all(gone_all == 0)
sent <- function(y, start, end) { s <- y[one(grepl(start, y, fixed = TRUE))]; a <- regexpr(start, s, fixed = TRUE); t <- substring(s, a); substr(t, 1, regexpr(end, t, fixed = TRUE) + nchar(end) - 1) }
U44 <- rbind(c("In a post hoc masking stress test using exposure data only, ", "compared 5- and 15-minute arterial-only carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
s44 <- tryCatch({ a1 <- apply(U44, 1, function(r) sent(X, r[1], r[2])); b1 <- apply(U44, 1, function(r) sent(B0, r[1], r[2])); a1 == b1 }, error = function(e) rep(NA, 3)); ok_u44 <- isTRUE(all(s44))
sents <- function(y) unlist(lapply(y[nzchar(y)], function(p) strsplit(p, "(?<=[.?!])\\s+(?=[A-Z(])", perl = TRUE)[[1]]))
sent_of <- function(y, ph) { s <- sents(y); k <- which(grepl(ph, s, fixed = TRUE)); if (length(k) != 1) NA_character_ else s[k] }
TD <- "The range from H to H + U can err in both directions"; td17 <- sent_of(X, TD); tdB <- sent_of(B0, TD); ok_td <- !is.na(td17) && !is.na(tdB) && identical(td17, tdB)
# ---------- 报告 ----------
yn <- function(x) if (isTRUE(x)) "是" else "**否**"
RES <- c(输入MD5 = all(ok_in), 两份去头稿MD5 = all(ok_hl), 替换恰好一次 = ok_once, 结果与r27f去头稿相同 = ok_same, 字数_项目脚本 = ok_w, 字数_空格分词 = ok_ws,
         五个字串不再出现 = ok_gone, U44三句与v17相同 = ok_u44, two_directions一句相同 = ok_td)
L <- c("# R27f 预检（U71 补充 03 第 3 节；R/U71_r27f_precheck.R 自动生成）", "",
  sprintf("生成：%s。只核对，不改稿；有对不上的只报告。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  sprintf("结论：%s（%d 项中相符 %d 项）", if (all(RES)) "全部相符" else "**有对不上的项**", length(RES), sum(RES)), "",
  "| 项 | 结果 |", "|---|---|", sprintf("| %s | %s |", names(RES), vapply(RES, yn, "")), "",
  "## 1. 输入与替换", "",
  sprintf("- MD5：r27e 草稿 %s（%s）；r27f 草稿 %s（%s）；R27f_replacements.json %s（%s）", md_now[["r27e"]], yn(ok_in[["r27e"]]), md_now[["r27f"]], yn(ok_in[["r27f"]]), md_now[["json"]], yn(ok_in[["json"]])),
  sprintf("- 去掉开头两行（LF，含末尾换行）的 MD5 与预期相同：r27e（fe26fb75…）%s；r27f（5c00f050…）%s", yn(ok_hl[["r27e"]]), yn(ok_hl[["r27f"]])),
  sprintf("- R27f_replacements.json（%d 项）：每项 old 在 r27e 去头稿中恰好一次、做到这一项时也恰好一次：%s%s；结果与 r27f 去头稿逐字相同：%s（行数 %d / %d）", nrow(J), yn(ok_once),
          if (ok_once) "" else paste0("（不是一次的项：第 ", paste(which(!(n0 == 1 & n1 == 1)), collapse = "、"), " 项）"), yn(ok_same), nlT, length(B0)), "",
  "## 2. 字数（r27f）", "",
  sprintf("- (i) 项目的字数脚本：摘要 %d、引言 %d、讨论 %d、正文主体 %s；指令：400、389、997、3,940。相同：%s", W[["abs"]], W[["intro"]], W[["disc"]], format(W[["body"]], big.mark = ","), yn(ok_w)),
  sprintf("- (ii) 按空格分词（去掉 <sup> 上标、标题行与分隔线；计全部非空的词）：作者占位保留时摘要 %d、讨论 %d、正文主体 %s；占位去掉时摘要 %d、讨论 %d、正文主体 %s。指令：400、998、3,948。相同：保留占位 %s，去掉占位 %s",
          WS_keep[["abs"]], WS_keep[["disc"]], format(WS_keep[["body"]], big.mark = ","), WS_drop[["abs"]], WS_drop[["disc"]], format(WS_drop[["body"]], big.mark = ","), yn(ok_ws_keep), yn(ok_ws_drop)),
  "- 两种计法的差别：项目脚本只计含字母或数字的词，并去掉 `*`、`_`、反引号与作者的「[待…]」占位；按空格分词时，「–」「=」一类单独的符号也算一个词。", "",
  "## 3. 字串与逐字不变的句子", "",
  sprintf("- 「%s」：全文 %d 处，正文（Abstract 至 Declarations 之前）%d 处", GONE, gone_all, gone_body),
  sprintf("- U44 三句（方法 Q1 一句、结果 Q1 两句）与 v17 逐字相同：%s", if (all(is.na(s44))) "**否**（定位失败）" else paste(vapply(s44, yn, ""), collapse = " / ")),
  sprintf("- 讨论「two directions」一句与 v17 逐字相同：%s", yn(ok_td)), "",
  "稿件文件都没有改：只读 manuscript_v17.md 与 r27e、r27f 草稿。")
writeLines(L, file.path("output_safe", "R27f_precheck.md"), useBytes = TRUE)
cat(sprintf("R27f precheck: %d/%d items match; words %s; whitespace keep %s drop %s\n", sum(RES), length(RES), paste(unlist(W[names(WE)]), collapse = "/"),
            paste(WS_keep, collapse = "/"), paste(WS_drop, collapse = "/")))
