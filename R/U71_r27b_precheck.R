# ============================================================
# U71 指令（第 2 版）第 1 节「步骤 0」：R27b 预检（只核对，不改稿）→ output_safe/R27b_precheck.md
#   1. manuscript/manuscript_v17.md 行尾统一为 LF，用 R27b_replacements.json 独立做 27 处替换：每项 old 在 v17 中恰好出现一次（做到这一项时也恰好一次），
#      结果与 r27b 草稿去掉开头两行后逐字相同；另核对 r27b 去头稿按 LF 行尾的 MD5（指令：096a343c18cf88ab5800f209282f22f3）
#   2. 字数（算法同 R/U69_text.R：R/U25b_manuscript.R 的 clean()、words() 与 R/U50_text.R 的 cnt()）：应为摘要 399、引言 389、讨论 998、正文主体 3,938
#   3. 参考文献 38 条；正文（Abstract 至 Declarations 之前）首次引用顺序 1–38 连续（写法同 R/U69_text.R 的 sup1）
#   4. 不再出现「Fig. 4」「Figure 4」「setting-dependent」「reflecting record coverage」（报告全文与正文两个范围的次数）；方法末段有「three further synthetic cases」；
#      U44 的方法一句、结果两句与 v17 逐字相同（定位同 R/U69_text.R）；讨论「two directions」一句与 v17 逐字相同
#   有任何一项对不上：只报告，不改稿，不停下（指令第 1 节）。只读稿件与草稿，不写任何稿件文件
#   运行：Rscript --vanilla R/U71_r27b_precheck.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
V4 <- file.path("manuscript", "v4_input"); F17 <- file.path("manuscript", "manuscript_v17.md")
FB <- file.path(V4, "manuscript_v4_draft_r27b_20261108.md"); FJ <- file.path(V4, "R27b_replacements.json")
IN_MD5 <- c(v17 = md5(F17), r27b = md5(FB), json = md5(FJ))
ok_in <- c(v17 = IN_MD5[["v17"]] == "aa29049a33a7e34b76e123a8e46a6d60", r27b = IN_MD5[["r27b"]] == "4a2a3653a961498dc2687811e106b325", json = IN_MD5[["json"]] == "12975e991cf2122db3c34b83e3e13c97")
X <- rd(F17); B <- rd(FB); J <- jsonlite::fromJSON(FJ, simplifyVector = TRUE)
stopifnot(is.data.frame(J), setequal(names(J), c("old", "new")), startsWith(B[1], "> **【Claude 稿件 r27b"), B[2] == "")
B0 <- B[-(1:2)]
lfmd5 <- function(lines, trail) { tf <- tempfile(); con <- file(tf, "wb"); writeBin(charToRaw(enc2utf8(paste0(paste(lines, collapse = "\n"), if (trail) "\n" else ""))), con); close(con); md5(tf) }
mB0 <- c(with_final_newline = lfmd5(B0, TRUE), without = lfmd5(B0, FALSE)); ok_b0 <- "096a343c18cf88ab5800f209282f22f3" %in% mB0
# ---------- 1. 27 处替换（在 v17 上独立做） ----------
# 行尾统一为 LF 时保留文件末尾的换行（第 1 次运行没有保留，最后一项「删去图 4 图注」的原文以换行结尾，因而找不到；见 U71_summary）
T0 <- paste0(paste(X, collapse = "\n"), "\n"); T1 <- T0
REP <- data.frame(no = seq_len(nrow(J)), n_v17 = NA_integer_, n_at = NA_integer_)
for (i in seq_len(nrow(J))) { REP$n_v17[i] <- nocc(T0, J$old[i]); REP$n_at[i] <- nocc(T1, J$old[i]); if (REP$n_at[i] == 1) T1 <- sub(J$old[i], J$new[i], T1, fixed = TRUE) }
ok_once <- all(REP$n_v17 == 1 & REP$n_at == 1)
Y <- strsplit(T1, "\n", fixed = TRUE)[[1]]; Bc <- B0; while (length(Bc) && !nzchar(Bc[length(Bc)])) Bc <- Bc[-length(Bc)]; Yc <- Y; while (length(Yc) && !nzchar(Yc[length(Yc)])) Yc <- Yc[-length(Yc)]
ok_same <- identical(Yc, Bc) && identical(T1, paste0(paste(B0, collapse = "\n"), "\n")); ndiff <- if (length(Yc) == length(Bc)) sum(Yc != Bc) else NA_integer_   # 逐行与全文（含末尾换行）都须相同
# ---------- 2. 字数 ----------
ub <- rd("R/U25b_manuscript.R"); for (fn in c("^clean <- function", "^words <- function")) { k <- grep(fn, ub); stopifnot(length(k) == 1); eval(parse(text = ub[k])) }
u50 <- rd("R/U50_text.R"); a <- one(startsWith(u50, "drop_ph <- function")); b <- one(startsWith(u50, "over <- function")); stopifnot(b - a == 5); eval(parse(text = u50[a:b], encoding = "UTF-8"))
W <- cnt(B); WE <- c(abs = 399, intro = 389, disc = 998, body = 3938)
ok_w <- all(unlist(W[names(WE)]) == WE)
# ---------- 3. 文献与首次引用顺序 ----------
rng <- function(y) y[one(y == "## Abstract"):(one(y == "## Declarations") - 1)]
cites <- function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))
sup1 <- function(y) { b <- rng(y); s <- unlist(regmatches(b, gregexpr("<sup>[^<]+</sup>", b))); unique(unlist(lapply(gsub("</?sup>", "", s), cites))) }
r0 <- one(B0 == "## References"); nref <- sum(grepl("^[0-9]+\\. ", B0[(r0 + 1):length(B0)]) & cumsum(grepl("^## ", B0[(r0 + 1):length(B0)])) == 0)
ord <- sup1(B0); ok_ref <- nref == 38; ok_ord <- identical(ord, 1:38)
# ---------- 4. 字串与逐字不变的句子 ----------
GONE <- c("Fig. 4", "Figure 4", "setting-dependent", "reflecting record coverage")
gone_all <- vapply(GONE, function(s) nocc(paste(B0, collapse = "\n"), s), 0L); gone_body <- vapply(GONE, function(s) nocc(paste(rng(B0), collapse = "\n"), s), 0L)
ok_gone <- all(gone_all == 0)
mlast <- function(y) { a <- one(y == "## Methods"); b <- one(y == "## Results"); z <- y[(a + 1):(b - 1)]; z <- z[nzchar(z) & !grepl("^#+ |^---$", z)]; z[length(z)] }
ok_three <- grepl("three further synthetic cases", mlast(B0), fixed = TRUE)
sent <- function(y, start, end) { s <- y[one(grepl(start, y, fixed = TRUE))]; a <- regexpr(start, s, fixed = TRUE); t <- substring(s, a); substr(t, 1, regexpr(end, t, fixed = TRUE) + nchar(end) - 1) }
U44 <- rbind(c("In a post hoc masking stress test using exposure data only, ", "compared 5- and 15-minute arterial-only carry-forward."), c("In the masking stress test (post hoc), ", "patients)."), c("Extending carry-forward to 15 minutes, ", "Supplementary Material S11)."))
s44 <- tryCatch({ a1 <- apply(U44, 1, function(r) sent(X, r[1], r[2])); b1 <- apply(U44, 1, function(r) sent(B0, r[1], r[2])); a1 == b1 }, error = function(e) rep(NA, 3))
ok_u44 <- isTRUE(all(s44))
sents <- function(y) unlist(lapply(y[nzchar(y)], function(p) strsplit(p, "(?<=[.?!])\\s+(?=[A-Z(])", perl = TRUE)[[1]]))
sent_of <- function(y, ph) { s <- sents(y); k <- which(grepl(ph, s, fixed = TRUE)); if (length(k) != 1) NA_character_ else s[k] }
TD <- "The range from H to H + U can err in both directions"; td17 <- sent_of(X, TD); tdB <- sent_of(B0, TD)
ok_td <- !is.na(td17) && !is.na(tdB) && identical(td17, tdB)
# ---------- 报告 ----------
yn <- function(x) if (isTRUE(x)) "是" else "**否**"
RES <- c(输入MD5 = all(ok_in), 去头稿MD5 = ok_b0, 替换恰好一次 = ok_once, 结果与去头稿相同 = ok_same, 字数 = ok_w, 文献38条 = ok_ref, 引用顺序1到38 = ok_ord, 四个字串不再出现 = ok_gone,
         方法末段有three_further = ok_three, U44三句与v17相同 = ok_u44, two_directions一句相同 = ok_td)
L <- c("# R27b 预检（U71 指令第 2 版第 1 节；R/U71_r27b_precheck.R 自动生成）", "",
  sprintf("生成：%s。只核对，不改稿；有对不上的只报告。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  sprintf("结论：%s（%d 项中相符 %d 项）", if (all(RES)) "全部相符" else "**有对不上的项**", length(RES), sum(RES)), "",
  "| 项 | 结果 |", "|---|---|", sprintf("| %s | %s |", names(RES), vapply(RES, yn, "")), "",
  "## 1. 输入与替换", "",
  sprintf("- MD5：manuscript_v17.md %s（应为 aa29049a…：%s）；r27b %s（应为 4a2a3653…：%s）；R27b_replacements.json %s（应为 12975e99…：%s）",
          IN_MD5[["v17"]], yn(ok_in[["v17"]]), IN_MD5[["r27b"]], yn(ok_in[["r27b"]]), IN_MD5[["json"]], yn(ok_in[["json"]])),
  sprintf("- r27b 去掉开头两行（LF 行尾）的 MD5：末尾带换行 %s；不带 %s；与指令的 096a343c18cf88ab5800f209282f22f3 相同：%s", mB0[["with_final_newline"]], mB0[["without"]], yn(ok_b0)),
  sprintf("- 替换 %d 项：每项 old 在 v17 中恰好一次、做到这一项时也恰好一次：%s%s", nrow(J), yn(ok_once),
          if (ok_once) "" else paste0("（不是一次的项：", paste(sprintf("第 %d 项 %d/%d", REP$no, REP$n_v17, REP$n_at)[!(REP$n_v17 == 1 & REP$n_at == 1)], collapse = "；"), "）")),
  sprintf("- 在 v17（行尾统一为 LF，保留文件末尾的换行）上独立替换的结果与 r27b 去头稿逐行相同，且全文（含末尾换行）逐字相同：%s（行数 %d / %d；不同的行 %s）", yn(ok_same), length(Yc), length(Bc), if (is.na(ndiff)) "—" else ndiff),
  "- 第 1 次运行把 v17 拼成全文时没有保留文件末尾的换行，最后一项（删去图 4 图注，原文以换行开头、以换行结尾）因而找不到，结果差 2 行；改为保留末尾换行后重跑。第 1 次的报告另存为 `manuscript/_u71_build/R27b_precheck_firstrun.md`。", "",
  "## 2. 字数（组装脚本的算法）", "",
  sprintf("- 摘要 %d、引言 %d、讨论 %d、正文主体 %s；指令：399、389、998、3,938。相同：%s", W[["abs"]], W[["intro"]], W[["disc"]], format(W[["body"]], big.mark = ","), yn(ok_w)), "",
  "## 3. 参考文献", "",
  sprintf("- 参考文献表 %d 条（应为 38）：%s；正文首次引用顺序为 1–%d 连续：%s%s", nref, yn(ok_ref), 38, yn(ok_ord), if (ok_ord) "" else paste0("（实际：", paste(ord, collapse = ","), "）")), "",
  "## 4. 字串与逐字不变的句子", "",
  sprintf("- 「%s」：全文 %d 处，正文（Abstract 至 Declarations 之前）%d 处", GONE, gone_all, gone_body),
  sprintf("- 方法末段含「three further synthetic cases」：%s", yn(ok_three)),
  sprintf("- U44 三句（方法 Q1 一句、结果 Q1 两句）与 v17 逐字相同：%s", if (all(is.na(s44))) "**否**（定位失败）" else paste(vapply(s44, yn, ""), collapse = " / ")),
  sprintf("- 讨论「two directions」一句与 v17 逐字相同：%s", yn(ok_td)), "",
  "稿件文件都没有改：只读 manuscript_v17.md 与 r27b 草稿。")
writeLines(L, file.path("output_safe", "R27b_precheck.md"), useBytes = TRUE)
cat(sprintf("R27b precheck: %d/%d items match; words %s; refs %d\n", sum(RES), length(RES), paste(unlist(W[names(WE)]), collapse = "/"), nref))
