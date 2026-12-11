# ============================================================
# U69（R26 指令第 7 步：语义核对按 v17 重锚）：由 R/U66_semantic.R 复制，规则不变；对象是最终的 docx（投稿版 manuscript_v17.docx、supplement_v17.docx）→ output_safe/U69_semantic.md
#   v17 的改动：第 1 项的替换改为 R26_replacements_v2.json 的 25 处（MD、DD 为方法、讨论整节，按段核对；W1 比字数行的四个数）；第 3 项的定位句按 G1 与 Box S1 的新写法（48 (73.8%)）重锚；
#   第 2 项照 v16（结果 Q2 第 1 段与图 3 图注中引擎标记 OR 的写法在 r26b 中不变）；第 4 项照 v16（U44 三句在 r26b 中与 v16 逐字相同）；第 3、5 项读 v17 的文件
#   docx 文字：word/document.xml 中每个段落（含表格的每一格）的 <w:t> 依次相连；比较前把弯引号与不换行空格换成直引号与空格（pandoc 的 smart 排版；一个字符换一个字符，位置不变）
#   md 的新句、旧句比较前去掉 <sup> 标记与 **，空行合并为段落分隔，行首的「- 」（列表）去掉
#   1. 替换（v17：25 处）：新句都在 docx 中，旧句都不在（新句包含旧句时查新句之外；MD、DD 按段；W1 只比字数行中的四个数）
#   2. 0.95 与 1.13：在结果 Q2 第 1 段（引擎对规格，三个队列），写作 the engine's flag 的 OR；对应 S12 两张 primary contrast 表的 OR, reference flag；不在第 2 段与图 3 的图注中
#   3. 「rather than not flagged」等把 indeterminate 与 not flagged 写成互斥的说法：正文与补充材料（md 与 docx）中 0 处
#   4. U44：结果 Q1 两句与 r21 逐字相同，方法 Q1 一句只差 "masking stress test" 与 "arterial-only"（在 docx 中各恰好一次）；5. 标题页的字数行与组装脚本、字数报告的计数相同
#   只读稿件与 docx。运行：Rscript --vanilla R/U69_semantic.R
# ============================================================
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"; V4 <- file.path(MS, "v4_input")
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
dtext <- function(d) { td <- tempfile("dx_"); dir.create(td); utils::unzip(d, "word/document.xml", exdir = td)
  x <- paste(rd(file.path(td, "word", "document.xml")), collapse = ""); ch <- strsplit(x, "</w:p>", fixed = TRUE)[[1]]; ch <- ch[-length(ch)]
  p <- vapply(ch, function(s) paste(gsub("<[^>]+>", "", regmatches(s, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", s, perl = TRUE))[[1]]), collapse = ""), "", USE.NAMES = FALSE)
  E <- rbind(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&apos;", "'"), c("&amp;", "&")); for (k in seq_len(nrow(E))) p <- gsub(E[k, 1], E[k, 2], p, fixed = TRUE); p }
nz <- function(s) chartr("’‘“” ", "''\"\" ", s)
mdp <- function(s) { s <- gsub("<sup>([^<]*)</sup>", "\\1", s); s <- gsub("**", "", s, fixed = TRUE); s <- gsub("*", "", s, fixed = TRUE); s <- gsub("\n+", "\n", s); gsub("(^|\n)- ", "\\1", s) }
DM <- file.path(MS, "manuscript_v17.docx"); DS <- file.path(MS, "supplement_v17.docx")
PM <- dtext(DM); PS <- dtext(DS); JM <- paste(PM, collapse = "\n"); JMn <- nz(JM); PMn <- nz(PM); PSn <- nz(PS); JSn <- paste(PSn, collapse = "\n")
q <- function(s) gsub("\n", " ¶ ", s, fixed = TRUE)
OUT <- character(); RES <- logical()
item <- function(n, title, ok, body) { RES[n] <<- ok; OUT <<- c(OUT, sprintf("### %d. %s：%s", n, title, if (ok) "通过" else "**不通过**"), "", body, "") }
# ---------- 1. 25 处替换 ----------
stopifnot(md5(file.path(V4, "R26_replacements_v2.json")) == "66e2b759fed7ed325fdf6fd39fb8779d"); J <- jsonlite::fromJSON(file.path(V4, "R26_replacements_v2.json")); stopifnot(nrow(J) == 25)
PHT <- rbind(c("[待核对：2026-11-09 正式刊登后，改为 Fed Regist. 2026;91(期):起讫页]", "[Update to the Federal Register citation (volume, issue, pages) after publication on 9 November 2026]"))   # 同 R/U64_build_submission.R
tx <- function(s) { for (k in seq_len(nrow(PHT))) s <- gsub(PHT[k, 1], PHT[k, 2], s, fixed = TRUE); s <- sub("^[0-9]+[.] ", "", s); gsub("^[\\h\\v]+|[\\h\\v]+$", "", s, perl = TRUE) }
wn <- function(s) regmatches(s, regexec("abstract ([0-9]+), introduction ([0-9]+), discussion ([0-9]+), body of text excluding abstract and references ([0-9,]+)", s))[[1]][-1]
wl <- PM[startsWith(PMn, "Word counts:")]
PMt <- gsub("^[\\h\\v]+|[\\h\\v]+$", "", PMn, perl = TRUE)
# MD、DD（方法、讨论整节）：按行分段，小标题去掉 #；新文中每个非占位段落都是 docx 中的一个段落，原文中不在新文里的段落都不在 docx 中（中文占位段落在投稿版中换成英文黄色占位，只计数）
secp <- function(s) { z <- strsplit(s, "\n", fixed = TRUE)[[1]]; z <- z[nzchar(z) & z != "---"]; z <- sub("^#+ ", "", z); vapply(z, function(u) nz(tx(mdp(u))), "", USE.NAMES = FALSE) }
r1 <- lapply(seq_len(nrow(J)), function(i) { if (J$id[i] == "W1") { ok <- length(wl) == 1 && identical(wn(nz(wl)), wn(J$new[i])) && !identical(wn(J$old[i]), wn(J$new[i]))
    return(list(id = "W1", emp = FALSE, sec = FALSE, nn = as.integer(ok), no = 0L, oin = FALSE, txt = if (length(wl) == 1) wl else "")) }
  if (J$id[i] %in% c("MD", "DD")) { np <- secp(J$new[i]); op <- secp(J$old[i]); ph <- grepl("[待", np, fixed = TRUE); gone <- setdiff(op[!grepl("[待", op, fixed = TRUE)], np)
    return(list(id = J$id[i], emp = FALSE, sec = TRUE, nn = sum(np[!ph] %in% PMt), nt = sum(!ph), nph = sum(ph), no = sum(gone %in% PMt), ng = length(gone), oin = FALSE,
                txt = sprintf("%d 段（非占位 %d 段，占位 %d 段）；首段：%s", length(np), sum(!ph), sum(ph), substr(np[1], 1, 80)))) }
  nw <- nz(tx(mdp(J$new[i]))); ol <- nz(tx(mdp(J$old[i]))); emp <- !nzchar(nw)
  rest <- if (emp) JMn else gsub(nw, "\u0001", JMn, fixed = TRUE)                                    # 新句之外的文字（新句包含旧句时）
  p <- if (emp) -1L else regexpr(nw, JMn, fixed = TRUE)[[1]]
  list(id = J$id[i], emp = emp, sec = FALSE, nn = if (emp) NA_integer_ else nocc(JMn, nw), no = nocc(rest, ol), oin = !emp && grepl(ol, nw, fixed = TRUE), txt = if (p > 0) substr(JM, p, p + nchar(nw) - 1) else "") })
ok1 <- all(vapply(r1, function(r) if (r$sec) r$nn == r$nt && r$no == 0 else (r$emp || r$nn >= 1) && r$no == 0, TRUE)) && !any(vapply(r1, `[[`, TRUE, "emp"))
item(1, "R26 补充 01 的 25 处替换都在最终 docx 中正确落地", ok1, c("| id | docx 中新句出现次数 | docx 中（新句之外）旧句出现次数 | 说明 |", "|---|---|---|---|",
  vapply(r1, function(r) sprintf("| %s | %s | %d | %s |", r$id, if (r$sec) sprintf("%d / %d 段", r$nn, r$nt) else as.character(r$nn), r$no,
    if (r$sec) sprintf("整节：新文的非占位段落都在 docx 中；原文中不在新文里的 %d 段都不在 docx 中；占位段落 %d 段只计数", r$ng, r$nph) else if (r$oin) "新句包含旧句，查新句之外" else if (r$id == "W1") "标题页重排后比 Word counts: 之后的四个数（1 = 与新文相同）" else ""), ""), "",
  "docx 中的新句（段落分隔写作「¶」；MD、DD 只列段数与首段）：", "", vapply(r1, function(r) sprintf("- **%s：**%s", r$id, q(r$txt)), "")))
# ---------- 2. 0.95 与 1.13 ----------
h2 <- which(PMn == "Q2: do reclassified patients differ in outcome risk?"); h3 <- which(PMn == "Q3: are the discovery associations confirmed?")
q2 <- if (length(h2) == 1 && length(h3) == 1) PM[(h2 + 1):(h3 - 1)] else character(); q2 <- q2[nzchar(gsub("^[\\h\\v]+|[\\h\\v]+$", "", q2, perl = TRUE))]; q2n <- nz(q2)
ORS <- "The OR of O1 for the engine's flag was 1.54 (1.18–2.01), 0.95 (0.63–1.45) and 1.13 (0.84–1.50), respectively"
s_or <- if (length(q2n) >= 1) { a <- regexpr("The OR of O1 for the engine's flag was", q2n[1], fixed = TRUE)[[1]]; if (a > 0) { t <- substring(q2[1], a); substr(t, 1, regexpr("respectively.", t, fixed = TRUE)[[1]] + 12) } else "" } else ""
tokrx <- function(v) sprintf("(?<![0-9.])%s(?![0-9])", gsub(".", "[.]", v, fixed = TRUE))
hasv <- function(s) grepl(tokrx("0.95"), s, perl = TRUE) | grepl(tokrx("1.13"), s, perl = TRUE)
fig3 <- PMn[startsWith(PMn, "Figure 3.")]; where <- which(hasv(PMn))
ok2a <- length(q2) == 2 && startsWith(q2n[1], "These descriptive analyses were post hoc outside the confirmation cohort") && grepl(ORS, q2n[1], fixed = TRUE) && !hasv(q2n[2]) && length(fig3) == 1 && !hasv(fig3)
win <- function(h) { e <- h + which(grepl("(primary|secondary) contrast$", PSn[(h + 1):length(PSn)]))[1]; if (is.na(e)) e <- length(PSn) + 1; (h + 1):(e - 1) }
grp <- "^(Concordant not flagged|Concordant flagged|Flagged only under the reference rule|Flagged only under the comparison rule) \\(n = ([0-9,]+), events [0-9]+\\)$"
h124 <- which(PSn == "S12.4 Sensitivity of the bootstrap intervals (post hoc)"); stopifnot(length(h124) == 1)
s124 <- lapply(c(R0 = "Discovery cohort (R0), primary contrast", VDB = "VitalDB, primary contrast"), function(hd) { h <- which(PSn == hd & seq_along(PSn) > h124)[1]; if (is.na(h)) return(NULL); w <- win(h)
  g <- PSn[w][grepl(grp, PSn[w])]; n <- sum(as.integer(gsub(",", "", sub(grp, "\\2", g)))); i <- w[which(PSn[w] == "OR, reference flag")[1]]
  list(groups = length(g), n = n, or = if (is.na(i)) "" else PS[i + 1]) })
s123 <- lapply(c(R0 = "Discovery cohort R0 (n = 730): primary contrast", VDB = "VitalDB (n = 1,363): primary contrast"), function(hd) { h <- which(PSn == hd); if (length(h) != 1) return(NULL)
  i <- h + which(PSn[(h + 1):length(PSn)] == "OR, reference flag")[1]; if (is.na(i)) return(NULL); stopifnot(PSn[i + 9] == "bootstrap_failed"); as.numeric(PSn[i + 10:12]) })
refrule <- "Primary contrast: reference = engine combination (>15 minutes), comparison = specification combination"
pc <- which(PSn == "Primary (all complete cases)"); sc <- which(PSn == "Secondary (arterial-line complete cases)")
ok2b <- !is.null(s124$R0) && !is.null(s124$VDB) && s124$R0$groups == 4 && s124$VDB$groups == 4 && s124$R0$n == 730 && s124$VDB$n == 1326 &&
  startsWith(s124$R0$or, "0.95 (0.63–1.45)") && startsWith(s124$VDB$or, "1.13 (0.84–1.50)") && !is.null(s123$R0) && !is.null(s123$VDB) &&
  identical(sprintf("%.2f", s123$R0), c("0.95", "0.63", "1.45")) && identical(sprintf("%.2f", s123$VDB), c("1.13", "0.84", "1.50")) && sum(grepl(refrule, PSn, fixed = TRUE)) == 1 &&
  length(pc) == 1 && PSn[pc + 1] == "1,326" && length(sc) == 1 && PSn[sc + 1] == "725"
item(2, "Q2 中 0.95 与 1.13 两个 OR", ok2a && ok2b, c(
  sprintf("- 位置：结果 Q2 共 %d 段；第 1 段以「These descriptive analyses were post hoc outside the confirmation cohort」开头（引擎对规格，三个队列），含「%s」：%s", length(q2), ORS, if (ok2a) "是" else "**否**"),
  sprintf("- docx 中的原句（第 1 段）：%s", s_or),
  sprintf("- 第 2 段（聚合对比）含 0.95 或 1.13：%s；图 3 的图注含 0.95 或 1.13：%s；正文 docx 中含这两个数的段落：%d 段（%s）", if (length(q2) >= 2 && hasv(q2n[2])) "**是**" else "否", if (length(fig3) && hasv(fig3)) "**是**" else "否",
    length(where), paste(vapply(where, function(i) if (length(q2) && identical(PMn[i], q2n[1])) "结果 Q2 第 1 段" else substr(PM[i], 1, 60), ""), collapse = "；")),
  sprintf("- 参照规则（补充材料 S12 的说明句，docx）：「%s」：%s", refrule, if (sum(grepl(refrule, PSn, fixed = TRUE)) == 1) "在" else "**不在**"),
  sprintf("- S12.4「Discovery cohort (R0), primary contrast」：4 组人数之和 %s（应为 730）；OR, reference flag 一格：「%s」", if (is.null(s124$R0)) "—" else format(s124$R0$n, big.mark = ","), if (is.null(s124$R0)) "" else s124$R0$or),
  sprintf("- S12.4「VitalDB, primary contrast」：4 组人数之和 %s（应为 1,326，协变量完整者）；OR, reference flag 一格：「%s」", if (is.null(s124$VDB)) "—" else format(s124$VDB$n, big.mark = ","), if (is.null(s124$VDB)) "" else s124$VDB$or),
  sprintf("- S12.1 两张表（Discovery cohort R0 (n = 730)、VitalDB (n = 1,363) 的 primary contrast）的 OR, reference flag 与上下限：%s；%s（取两位小数为 0.95 (0.63–1.45)、1.13 (0.84–1.50)）",
    paste(s123$R0, collapse = " / "), paste(s123$VDB, collapse = " / ")),
  sprintf("- S12.2 的分析人群：「Primary (all complete cases)」%s；「Secondary (arterial-line complete cases)」%s——两个 OR 来自全部病人的 primary contrast，不是只限动脉线病例的 secondary contrast",
    if (length(pc) == 1) PS[pc + 1] else "—", if (length(sc) == 1) PS[sc + 1] else "—")))
# ---------- 3. 分类术语 ----------
M12 <- paste(rd(file.path(MS, "manuscript_v17.md")), collapse = "\n"); S12 <- paste(rd(file.path(MS, "supplement_v17.md")), collapse = "\n")   # 变量名沿用 U59；读的是 v17
RX <- "(rather than|instead of) (being )?(not flagged|unflagged)"
cnt3 <- c(md_main = nocc(M12, "rather than not flagged"), md_supp = nocc(S12, "rather than not flagged"), docx_main = nocc(JMn, "rather than not flagged"), docx_supp = nocc(JSn, "rather than not flagged"),
  rx_md = sum(lengths(regmatches(c(M12, S12), gregexpr(RX, c(M12, S12), perl = TRUE, ignore.case = TRUE)))), rx_docx = sum(lengths(regmatches(c(JMn, JSn), gregexpr(RX, c(JMn, JSn), perl = TRUE, ignore.case = TRUE)))))
q1b <- PM[grepl("48 (73.8%) were indeterminate", PMn, fixed = TRUE)]; box <- PS[grepl("48 (73.8%) became indeterminate", PSn, fixed = TRUE)]; bl <- which(PSn == "Indeterminate cases rise after aggregation")
legs <- c(PMn[grepl("^Figure [0-9]+[.]", PMn)], PSn[grepl("^Figure S[0-9]+", PSn)])
ok3 <- all(cnt3 == 0) && length(q1b) == 1 && length(box) == 1 && length(bl) == 1 && !any(grepl(RX, legs, perl = TRUE, ignore.case = TRUE))
sq1b <- if (length(q1b) == 1) { a <- regexpr("Of the 65 confirmation-cohort cases that lost the flag", q1b, fixed = TRUE)[[1]]; t <- substring(q1b, a); e <- regexpr("[.](\\s|$)", t)[[1]]; if (e > 0) substr(t, 1, e) else t } else ""
item(3, "分类术语同步（indeterminate 与 not flagged 不写成互斥）", ok3, c(
  sprintf("- 脚本搜索「rather than not flagged」：正文 md %d 处、补充材料 md %d 处、正文 docx %d 处、补充材料 docx %d 处", cnt3[["md_main"]], cnt3[["md_supp"]], cnt3[["docx_main"]], cnt3[["docx_supp"]]),
  sprintf("- 更宽的搜索（不分大小写）「%s」：md %d 处、docx %d 处；其中图注（正文图 1–4、补充材料的图）%d 处", RX, cnt3[["rx_md"]], cnt3[["rx_docx"]], sum(grepl(RX, legs, perl = TRUE, ignore.case = TRUE))),
  sprintf("- 正文 docx（结果 Q1）的原句：%s", sq1b),
  sprintf("- Box S1 docx 中「%s」一行的格：%s", if (length(bl) == 1) PS[bl] else "（找不到）", if (length(box) == 1) box else "（找不到）")))
# ---------- 4. U44 三句 ----------
X20 <- rd(file.path(V4, "manuscript_v4_draft_r21.md")); stopifnot(md5(file.path(V4, "manuscript_v4_draft_r21.md")) == "f5e6161244262ca5d70c8a4a89737aec"); Y21 <- rd(file.path(MS, "manuscript_v17.md"))   # 变量名沿用 U59：X20 = r21，Y21 = v17
sent <- function(y, a, b) { s <- y[grepl(a, y, fixed = TRUE)]; stopifnot(length(s) == 1); t <- substring(s, regexpr(a, s, fixed = TRUE)); substr(t, 1, regexpr(b, t, fixed = TRUE) + nchar(b) - 1) }
U44 <- list(list(a0 = "In a post hoc masking test using exposure data only, ", b0 = "compared 5- and 15-minute carry-forward.", a1 = "In a post hoc masking stress test using exposure data only, ", b1 = "compared 5- and 15-minute arterial-only carry-forward.",
                 f = function(s) sub("compared 5- and 15-minute carry-forward.", "compared 5- and 15-minute arterial-only carry-forward.", sub("In a post hoc masking test", "In a post hoc masking stress test", s, fixed = TRUE), fixed = TRUE)),
            list(a0 = "In the masking stress test (post hoc), ", b0 = "patients).", a1 = "In the masking stress test (post hoc), ", b1 = "patients).", f = identity),
            list(a0 = "Extending carry-forward to 15 minutes, ", b0 = "Supplementary Material S11).", a1 = "Extending carry-forward to 15 minutes, ", b1 = "Supplementary Material S11).", f = identity))
r4 <- lapply(U44, function(u) { s0 <- sent(X20, u$a0, u$b0); s1 <- sent(Y21, u$a1, u$b1); p <- nz(mdp(s1)); a <- regexpr(p, JMn, fixed = TRUE)[[1]]
  list(same = identical(u$f(s0), s1), n = nocc(JMn, p), txt = if (a > 0) substr(JM, a, a + nchar(p) - 1) else "") })
ok4 <- all(vapply(r4, function(r) r$same && r$n == 1, TRUE))
item(4, "U44：结果 Q1 两句与 r21（= r20）逐字相同，方法 Q1 一句只差记入偏离记录的两处", ok4, c(sprintf("- 方法 Q1 一句与 r21 只差 \"masking stress test\" 与 \"arterial-only\"：%s；结果 Q1 两句与 r21 逐字相同：%s；docx 中各出现 %s 次",
    if (r4[[1]]$same) "是" else "**否**", paste(ifelse(vapply(r4[-1], `[[`, TRUE, "same"), "是", "**否**"), collapse = "、"), paste(vapply(r4, `[[`, 0L, "n"), collapse = "、")),
  "- docx 中的原句（方法 Q1 一句；结果 Q1 第 2 段两句）：", vapply(r4, function(r) sprintf("  - %s", r$txt), "")))
# ---------- 5. 字数 ----------
TR <- readRDS(file.path(MS, "_v17_build", "U69_text_record.rds")); W <- TR$W; wc <- rd(file.path(MS, "_v17_build", "wordcount.txt"))
wv <- function(k) as.integer(sub("^.*: ([0-9,]+) \\(limit.*$", "\\1", wc[startsWith(wc, k)]))
WC <- c(abs = wv("abstract "), intro = wv("introduction "), disc = wv("discussion "), body = wv("body of text "))
exp5 <- sprintf("abstract %d, introduction %d, discussion %s, body of text excluding abstract and references %s", W[["abs"]], W[["intro"]], format(W[["disc"]], big.mark = ","), format(W[["body"]], big.mark = ","))
ok5 <- length(wl) == 1 && grepl(exp5, nz(wl), fixed = TRUE) && length(WC) == 4 && all(WC == unlist(W[c("abs", "intro", "disc", "body")])) && any(wc == "word-count line of the title page agrees with these counts: TRUE") &&
  W[["body"]] <= 3950 && W[["abs"]] <= 400 && W[["intro"]] <= 400 && W[["disc"]] <= 1000 && grepl("manuscript_v17.md", wc[1], fixed = TRUE)
item(5, "字数按组装脚本重算，写进标题页的字数行", ok5, c(
  sprintf("- 组装脚本（R/U69_text.R）：摘要 %d、引言 %d、讨论 %d、正文主体 %d；字数报告（manuscript/_v17_build/wordcount.txt，R/U69_reuse.R wc）：%s", W[["abs"]], W[["intro"]], W[["disc"]], W[["body"]], paste(WC, collapse = "、")),
  sprintf("- 都不超过上限（400、400、1,000，正文主体 3,950）：%s", if (W[["body"]] <= 3950 && W[["abs"]] <= 400 && W[["intro"]] <= 400 && W[["disc"]] <= 1000) "是" else "**否**"),
  sprintf("- docx 标题页的字数行：%s", if (length(wl) == 1) wl else "（找不到）")))
ok <- all(RES)
writeLines(c("# R26：v17 的语义核对（R/U69_semantic.R 自动生成；规则同 R21 补充 01 第 2 节）", "", sprintf("生成：%s。对象：manuscript_v16.docx（MD5 %s）、supplement_v16.docx（MD5 %s）", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(DM), md5(DS)), "",
  sprintf("结论：%s（%d 项中通过 %d 项）", if (ok) "PASS" else "FAIL", length(RES), sum(RES)), "", OUT), file.path("output_safe", "U69_semantic.md"), useBytes = TRUE)
cat(sprintf("semantic %s: %s\n", if (ok) "PASS" else "FAIL", paste(ifelse(RES, "通过", "不通过"), collapse = " ")))
