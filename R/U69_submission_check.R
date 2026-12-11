# ============================================================
# U69（R26 第 3 步与补充 01；由 R/U66_submission_check.R 复制，T1、T2、W、R 照旧，T3 与 F1 按指令改）：投稿版 manuscript_v17.docx 的读回核对 → output_safe/U69_submission_check.md
#   T1 文字：docx 全部段落（含表格各格）的词语与数字多重集合，与送进 pandoc 的 _v17_build/v17_for_docx.md 相同（同 U66）
#   T2 组装改动：manuscript_v17.md → v17_for_docx.md 的差别只有 build_v13.py 的几类（同 U66）
#   T3 与 v16 投稿版（manuscript_v16.docx，tag ms-draft-v16-pre）逐段比较（引号统一为直引号后）：只应有 25 处替换所在的段落（方法、讨论两节整节）、字数行和图 1 不同：
#      方法与讨论两节（MD、DD 整节替换）：v16 中这两节的段落与 MD、DD 的原文（按投稿版的写法）逐段相同，v17 中与新文逐段相同（中文占位行在投稿版中换成英文黄色占位，只核对段数与位置）；
#      其余段落：标题页至方法之前、结果一节、声明以后，三段各自段数相同；不同的段落都是其余替换所在的段落或字数行——把落在其中的替换依次做在 v16 的段落上，结果须与 v17 逐字相同；
#      每处原文（MD、DD、W1 之外）在 v16 的段落中恰好出现一次，且都落在不同的段落中；字数行：v16 与 v17 的四个数分别等于 W1 的原文与新文；图片段落没有文字，图的差别由 F1 核对
#   F1 版式：同 U66；图 4 张：图 1 与 figures_v17/Figure1.png（R/U69_figure1.R）逐字节相同，图 2、4 与 figures_v10 相同，图 3 与 figures_v16 相同；与 v16 投稿版相比只有图 1 不同
#   W  Word（R/U69_submission_word.ps1，只读打开）；R  两次生成逐部分相同（output_safe/U69_readback_submission.md）
#   运行：Rscript --vanilla R/U69_submission_check.R
# ============================================================
rd <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character(); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"; OB <- file.path(MS, "_v17_build")
rdx <- function(f) { x <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(x) <- "UTF-8"; x }
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
DOCX <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else file.path(MS, "manuscript_v17.docx"); SUP <- file.path(MS, "manuscript_v16.docx"); FMD <- file.path(OB, "v17_for_docx.md")   # SUP：对照用的 v16 投稿版
TR <- rd(file.path("output_safe", "U69_text.md")); M17 <- sub("^manuscript_v17.md MD5 ([0-9a-f]{32}).*$", "\\1", TR[startsWith(TR, "manuscript_v17.md MD5 ")])
stopifnot(md5(SUP) == "f4399a2e92fb17460fcb5f21600a8e42", length(M17) == 1, md5(file.path(MS, "manuscript_v17.md")) == M17, system2("git", c("diff", "--quiet", "ms-draft-v16-pre", "--", "manuscript/manuscript_v16.docx")) == 0)
L <- character(); RES <- logical()
ok <- function(id, desc, pass, detail = "") { RES[id] <<- isTRUE(pass); L <<- c(L, sprintf("[%s] %s  %s%s", if (isTRUE(pass)) "PASS" else "FAIL", id, desc, if (nzchar(detail)) paste0(" —— ", detail) else "")) }
part <- function(docx, p) { td <- tempfile("u69c_"); dir.create(td); utils::unzip(docx, files = p, exdir = td); rdx(file.path(td, p)) }
unent <- function(t) gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", gsub("&quot;", "\"", gsub("&apos;", "'", t, fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE)
ptext <- function(s) unent(paste(gsub("<[^>]+>", "", regmatches(s, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", s, perl = TRUE))[[1]]), collapse = ""))
paras <- function(x) vapply(regmatches(x, gregexpr("<w:p[ >].*?</w:p>|<w:p/>", x, perl = TRUE))[[1]], ptext, "", USE.NAMES = FALSE)
nz <- function(s) chartr("’‘“” ", "''\"\" ", s)
toks <- function(s) unlist(regmatches(s, gregexpr("[A-Za-z]+|[0-9]+(?:[.,][0-9]+)*|_", s, perl = TRUE)))
tdiff <- function(a, b) { k <- sort(union(a, b)); d <- vapply(k, function(v) sum(b == v) - sum(a == v), 0L); d[d != 0] }
X <- part(DOCX, "word/document.xml"); PD <- paras(X); PDn <- nz(PD)
# ---------- T1：docx 与送进 pandoc 的 md ----------
F <- rdx(FMD); F <- gsub("```\\{=openxml\\}\n.*?\n```", "", F, perl = TRUE)
FL <- strsplit(F, "\n", fixed = TRUE)[[1]]; FL <- FL[!startsWith(FL, ":::") & !startsWith(FL, "![](") & !grepl("^\\|[- |]+\\|$", FL)]
FL <- gsub("\\[\\\\\\[(.*?)\\\\\\]\\]\\{custom-style=\"Placeholder\"\\}", "[\\1]", FL, perl = TRUE)
FL <- gsub("\\^([^^]*)\\^", "\\1", FL); FL <- gsub("\\\\(.)", "\\1", FL, perl = TRUE); FL <- gsub("**", "", FL, fixed = TRUE)
FL <- sub("^[0-9]+[.] ", "", FL)
tm <- toks(nz(paste(FL, collapse = "\n"))); td <- toks(paste(PDn, collapse = "\n")); d1 <- tdiff(tm, td)
ok("T1", "文字：docx 全部段落（含表格）的词语与数字多重集合，与送进 pandoc 的 v17_for_docx.md 相同", !length(d1), if (length(d1)) paste(sprintf("%s %+d", names(d1), d1), collapse = "，") else sprintf("%d 个词语与数字", length(td)))
# ---------- T2：manuscript_v17.md → v17_for_docx.md 的组装改动 ----------
M <- rd(file.path(MS, "manuscript_v17.md")); tv <- toks(nz(paste(gsub("\\*\\*|<sup>|</sup>", "", M), collapse = "\n"))); d2 <- tdiff(tv, tm)
HANX <- paste0("[", intToUtf8(0x4E00), "-", intToUtf8(0x9FFF), "]")
blk <- function(y, a, b) { i <- which(y == a); j <- which(y == b); if (length(i) == 1 && length(j) == 1) y[i:j] else character() }
bodyM <- gsub("<sup>([^<]*)</sup>", "\\1", blk(M, "## Abstract", "## Declarations")); bodyM <- bodyM[nzchar(bodyM) & bodyM != "---" & bodyM != "[首次投稿不要求，修回稿必须放在摘要正下方；先备好]"]
bodyF <- gsub("\\^([^^]*)\\^", "\\1", gsub("\\\\ ", " ", blk(rd(FMD), "## Abstract", "## Declarations"))); bodyF <- bodyF[nzchar(bodyF) & !startsWith(bodyF, "```") & !startsWith(bodyF, "<w:p><w:r><w:br")]
dB <- if (length(bodyM) == length(bodyF)) which(bodyM != bodyF) else -1L
okb <- length(bodyM) == length(bodyF) && all(grepl("[待", bodyM[dB], fixed = TRUE)) && all(grepl("{custom-style=\"Placeholder\"}", bodyF[dB], fixed = TRUE))
ok("T2", "组装改动：摘要至讨论（含 Key Points 与方法）只改了上标写法、分页与 Key Points 的中文说明，不同的行都是中文占位换成英文黄色占位；全文其余改动在标题页、声明中的占位、Table 1/2 小标题与图标题（词语差别列在报告末）",
   okb, sprintf("摘要至讨论 %d 行；不同的 %d 行都是占位行：%s；全文词语与数字的差别 %d 种", length(bodyM), if (dB[1] == -1L) NA else length(dB), if (okb) "是" else "否", length(d2)))
# ---------- T3：与 v16 投稿版逐段比较 ----------
PS <- paras(part(SUP, "word/document.xml")); PSn <- nz(PS)
FJ <- file.path(MS, "v4_input", "R26_replacements_v2.json"); stopifnot(md5(FJ) == "66e2b759fed7ed325fdf6fd39fb8779d"); J <- jsonlite::fromJSON(FJ); stopifnot(nrow(J) == 25)
mdq <- function(s) { s <- gsub("<sup>([^<]*)</sup>", "\\1", s); s <- gsub("**", "", s, fixed = TRUE); s <- gsub("*", "", s, fixed = TRUE); gsub("(^|\n)- ", "\\1", s) }
PH8 <- c("[待核对：2026-11-09 正式刊登后，改为 Fed Regist. 2026;91(期):起讫页]", "[Update to the Federal Register citation (volume, issue, pages) after publication on 9 November 2026]")   # 同 R/U64_build_submission.R
tx <- function(s) nz(sub("^[0-9]+[.] ", "", gsub(PH8[1], PH8[2], mdq(s), fixed = TRUE)))
txp <- function(s) { z <- strsplit(s, "\n", fixed = TRUE)[[1]]; z <- z[nzchar(z) & z != "---"]; nz(gsub("^#+ ", "", vapply(z, function(u) tx(u), "", USE.NAMES = FALSE))) }   # 整节：按行分段，小标题去掉 #
JW <- which(J$id == "W1"); JS <- which(J$id %in% c("MD", "DD")); stopifnot(length(JW) == 1, length(JS) == 2); JR <- setdiff(seq_len(nrow(J)), c(JW, JS))
OLD <- vapply(J$old, tx, "", USE.NAMES = FALSE); NEW <- vapply(J$new, tx, "", USE.NAMES = FALSE); stopifnot(!any(grepl("\n", c(OLD[JR], NEW[JR]), fixed = TRUE)), all(nzchar(OLD[JR])))
wn <- function(s) regmatches(s, regexec("abstract ([0-9]+), introduction ([0-9]+), discussion ([0-9]+), body of text excluding abstract and references ([0-9,]+)", s))[[1]][-1]
pos <- function(P) { f <- function(h) { k <- which(P == h); if (length(k) == 1) k else NA_integer_ }; c(m = f("Methods"), r = f("Results"), d = f("Discussion"), e = f("Declarations")) }
p16 <- pos(PSn); p17 <- pos(PDn); okpos <- !anyNA(c(p16, p17)) && all(diff(p16) > 0) && all(diff(p17) > 0)
# 方法与讨论两节：整节与 MD、DD 的原文 / 新文逐段相同（占位行只核对位置）
sec_ok <- function(P, a, b, s) { z <- txp(s); seg <- P[(a + 1):(b - 1)]; seg <- seg[nzchar(seg)]; if (length(seg) != length(z)) return(c(FALSE, length(seg), length(z), NA))
  ph <- grepl("[待", z, fixed = TRUE); c(all(seg[!ph] == z[!ph]) && !any(grepl(HANX, seg)), length(seg), length(z), sum(ph)) }
SM <- if (okpos) rbind(m16 = sec_ok(PSn, p16[["m"]], p16[["r"]], J$old[J$id == "MD"]), m17 = sec_ok(PDn, p17[["m"]], p17[["r"]], J$new[J$id == "MD"]),
                       d16 = sec_ok(PSn, p16[["d"]], p16[["e"]], J$old[J$id == "DD"]), d17 = sec_ok(PDn, p17[["d"]], p17[["e"]], J$new[J$id == "DD"])) else NULL
ok_sec <- !is.null(SM) && all(SM[, 1] == 1)
# 其余段落：三段（方法之前、结果一节、声明以后）各自逐段比较
blk3 <- function(p, n) list(pre = seq_len(p[["m"]]), res = p[["r"]]:p[["d"]], post = p[["e"]]:n)
if (okpos) { B16 <- blk3(p16, length(PSn)); B17 <- blk3(p17, length(PDn)) }
same_n <- okpos && all(lengths(B16) == lengths(B17))
mp <- if (same_n) cbind(i16 = unlist(B16), i17 = unlist(B17)) else matrix(integer(), 0, 2)
dif <- if (same_n) which(PSn[mp[, 1]] != PDn[mp[, 2]]) else integer()
where <- lapply(JR, function(j) which(nocc(PSn, OLD[j]) >= 1)); once <- vapply(JR, function(j) sum(nocc(PSn, OLD[j])) == 1, TRUE)   # 每处原文在 v16 的段落中恰好一次
pin <- vapply(where, function(w) if (length(w) == 1) w else NA_integer_, 0L)
expl <- vapply(dif, function(i) { a <- mp[i, 1]; b <- mp[i, 2]; jj <- JR[!is.na(pin) & pin == a]; s <- PSn[a]
  if (startsWith(PSn[a], "Word counts:") && startsWith(PDn[b], "Word counts:") && !length(jj)) return(identical(wn(PSn[a]), wn(J$old[JW])) && identical(wn(PDn[b]), wn(J$new[JW])))
  if (!length(jj)) return(FALSE); for (j in jj) s <- sub(OLD[j], NEW[j], s, fixed = TRUE); identical(s, PDn[b]) }, TRUE)
inDif <- !is.na(pin) & pin %in% mp[dif, 1]
wcp <- vapply(dif, function(i) startsWith(PDn[mp[i, 2]], "Word counts:"), TRUE)
same3 <- ok_sec && same_n && length(dif) >= 1 && all(once) && all(inDif) && all(expl) && sum(wcp) == 1
ok("T3", "与 v16 投稿版（manuscript_v16.docx）逐段比较：方法、讨论两节与 MD、DD 的原文 / 新文逐段相同；其余三段（方法之前、结果、声明以后）段数相同，不同的段落都是其余 22 处替换所在的段落或字数行——把落在其中的替换依次做在 v16 的段落上，结果与 v17 逐字相同；每处原文在 v16 中恰好一次，且都在不同的段落中", same3,
   sprintf("段落 %d / %d；方法 %s / %s 段（v16 / v17，与原文 / 新文相同：%s / %s；占位行 %s / %s）；讨论 %s / %s 段（相同：%s / %s）；其余三段段数相同：%s；不同 %d 段（其中字数行 %d 段），都由替换解释：%s；22 处原文在 v16 中恰好一次：%s，都落在不同的段落中：%s",
     length(PDn), length(PSn), if (!is.null(SM)) SM["m16", 2] else "—", if (!is.null(SM)) SM["m17", 2] else "—", if (!is.null(SM)) ifelse(SM["m16", 1] == 1, "是", "否") else "—", if (!is.null(SM)) ifelse(SM["m17", 1] == 1, "是", "否") else "—",
     if (!is.null(SM)) SM["m16", 4] else "—", if (!is.null(SM)) SM["m17", 4] else "—", if (!is.null(SM)) SM["d16", 2] else "—", if (!is.null(SM)) SM["d17", 2] else "—", if (!is.null(SM)) ifelse(SM["d16", 1] == 1, "是", "否") else "—", if (!is.null(SM)) ifelse(SM["d17", 1] == 1, "是", "否") else "—",
     if (same_n) "是" else "否", length(dif), sum(wcp), if (length(expl) && all(expl)) "是" else "否", if (all(once)) "是" else paste0("否（", paste(J$id[JR][!once], collapse = "、"), "）"), if (all(inDif)) "是" else paste0("否（", paste(J$id[JR][!inDif], collapse = "、"), "）")))
# ---------- F1：版式与图 ----------
pg <- unique(regmatches(X, gregexpr("<w:pgMar [^>]*/>", X, perl = TRUE))[[1]])
ok_m <- length(pg) == 1 && all(vapply(c("top", "right", "bottom", "left"), function(a) grepl(sprintf("w:%s=\"1440\"", a), pg, fixed = TRUE), TRUE))
TB <- regmatches(X, gregexpr("<w:tbl>.*?</w:tbl>", X, perl = TRUE))[[1]]
tb_ok <- vapply(TB, function(t) { gc <- as.integer(sub(".*w:w=\"([0-9]+)\".*", "\\1", regmatches(t, gregexpr("<w:gridCol [^>]*/>", t, perl = TRUE))[[1]]))
  rows <- regmatches(t, gregexpr("<w:tr[ >].*?</w:tr>", t, perl = TRUE))[[1]]; ps <- regmatches(t, gregexpr("<w:p[ >].*?</w:p>", t, perl = TRUE))[[1]]
  identical(gc, c(4464L, 1656L, 1656L, 1584L)) && grepl("<w:tblLayout w:type=\"fixed\" />", t, fixed = TRUE) && all(grepl("<w:cantSplit />", rows, fixed = TRUE)) &&
    grepl("<w:tblHeader />", rows[1], fixed = TRUE) && !any(grepl("<w:tblHeader />", rows[-1], fixed = TRUE)) && all(grepl("<w:spacing w:before=\"0\" w:after=\"0\" w:line=\"480\" w:lineRule=\"exact\" />", ps, fixed = TRUE)) }, TRUE, USE.NAMES = FALSE)
cap_note <- vapply(1:2, function(j) { b <- regexpr(TB[j], X, fixed = TRUE)[[1]]; pre <- substr(X, 1, b - 1); cap <- tail(regmatches(pre, gregexpr("<w:p[ >].*?</w:p>", pre, perl = TRUE))[[1]], 1)
  post <- substring(X, b + nchar(TB[j])); note <- regmatches(post, regexpr("<w:p[ >].*?</w:p>", post, perl = TRUE)); sp <- "<w:spacing w:before=\"0\" w:after=\"0\" w:line=\"480\" w:lineRule=\"exact\" />"
  grepl(sp, cap, fixed = TRUE) && grepl("<w:keepNext />", cap, fixed = TRUE) && grepl(sp, note, fixed = TRUE) && startsWith(ptext(cap), sprintf("Table %d.", j)) }, TRUE)
FT <- utils::unzip(DOCX, list = TRUE)$Name; foot <- FT[grepl("^word/footer[0-9]+[.]xml$", FT)]; pagef <- any(vapply(foot, function(f) grepl("PAGE", part(DOCX, f), fixed = TRUE), TRUE))
mmd5 <- function(d) { n <- utils::unzip(d, list = TRUE)$Name; n <- n[startsWith(n, "word/media/")]; vapply(n, function(f) { td <- tempfile(); dir.create(td); utils::unzip(d, files = f, exdir = td); md5(file.path(td, f)) }, "") }
mm <- mmd5(DOCX); m16 <- mmd5(SUP)
FG <- c(file.path(MS, "figures_v17", "Figure1.png"), file.path(MS, "figures_v10", "Figure2.png"), file.path(MS, "figures_v16", "Figure3.png"), file.path(MS, "figures_v10", "Figure4.png")); fg <- unname(md5(FG))
fig_ok <- length(mm) == 4 && setequal(unname(mm), fg) && length(unique(fg)) == 4 && setequal(setdiff(unname(m16), unname(mm)), unname(md5(file.path(MS, "figures_v10", "Figure1.png")))) &&
  identical(setdiff(unname(mm), unname(m16)), fg[1])
nph <- nocc(X, "<w:rStyle w:val=\"Placeholder\" /><w:highlight w:val=\"yellow\" />")
ok("F1", "版式：四边页边距 1 英寸；两表固定列宽 4464/1656/1656/1584、每行不跨页、两表都重复表头；表内、表题、表注段前段后 0、固定 24 磅；表题与下一段同页；无行号；页脚有页码；黄色占位；无汉字；图 4 张：图 1 与 figures_v17 相同，图 2、4 与 figures_v10 相同，图 3 与 figures_v16 相同，与 v16 投稿版相比只换了图 1",
   ok_m && length(TB) == 2 && all(tb_ok) && all(cap_note) && !grepl("lnNumType", X, fixed = TRUE) && pagef && nph > 0 && !grepl(HANX, X) && fig_ok,
   sprintf("页边距 %s；表 %s；表题与表注 %s；行号 %s；页脚 PAGE %s；黄色占位 %d 段；汉字 %s；图 %d 张（图 1 = figures_v17，图 2、4 = figures_v10，图 3 = figures_v16，且与 v16 相比只换了图 1：%s）", if (ok_m) "1440×4" else paste(pg, collapse = " "), paste(ifelse(tb_ok, "是", "否"), collapse = "/"),
     paste(ifelse(cap_note, "是", "否"), collapse = "/"), if (grepl("lnNumType", X, fixed = TRUE)) "有" else "无", if (pagef) "有" else "无", nph, if (grepl(HANX, X)) "有" else "无", length(mm), if (fig_ok) "是" else "否"))
# ---------- W：Word ----------
WF <- file.path("output_safe", "U69_docx_word_manuscript_v17.txt"); WR <- rd(WF)
tp <- regmatches(WR, regexpr("pages with note=[0-9]+", WR)); tpn <- as.integer(sub("pages with note=", "", tp))
w_ok <- any(grepl("not well-formed=0", WR, fixed = TRUE)) && any(grepl("sections with line numbering=0;", WR, fixed = TRUE)) && !any(grepl("page-number fields=0;", WR, fixed = TRUE)) && length(tpn) == 2 &&
  file.info(WF)$mtime > file.info(DOCX)$mtime
ok("W", "Word（只读打开）：每个 XML 部分都格式良好；无行号、有页码；量得两表连同表注的页数（只记录）；报告晚于 docx", w_ok, paste(c(grep("^manuscript_v17: pages=", WR, value = TRUE), grep("^table [12]:", WR, value = TRUE)), collapse = "；"))
STOPW <- length(tpn) == 2 && (tpn[1] > 3 || tpn[2] > 2)
# ---------- R：两次生成 ----------
RB <- rd(file.path("output_safe", "U69_readback_submission.md")); ok("R", "两次生成逐部分相同（docProps 除外）", any(grepl("^结论：PASS", RB)), paste(grep("^结论", RB, value = TRUE), collapse = ""))
okall <- all(RES)
lab <- vapply(dif, function(i) { jj <- JR[!is.na(pin) & pin == mp[i, 1]]; if (length(jj)) paste(J$id[jj], collapse = "、") else if (startsWith(PDn[mp[i, 2]], "Word counts:")) "W1（字数行）" else "**无**" }, "")
writeLines(c("# U69：投稿版 manuscript_v17.docx 的读回核对（R/U69_submission_check.R 自动生成）", "", sprintf("生成：%s。manuscript_v17.docx（MD5 %s）；v17_for_docx.md（MD5 %s）；对照：v16 投稿版 manuscript_v16.docx（MD5 %s）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(DOCX), md5(FMD), md5(SUP)), "", sprintf("结论：%s", if (okall) "PASS" else "FAIL"), sprintf("Word 量得的表页数（只记录）：表 1 %s 页、表 2 %s 页；停下条件（表 1 >3 页或表 2 >2 页）：%s",
  if (length(tpn) == 2) tpn[1] else "—", if (length(tpn) == 2) tpn[2] else "—", if (STOPW) "**触发**" else "未触发"), "", L, "",
  "manuscript_v17.md → v17_for_docx.md 的词语与数字差别（组装改动；正数 = 送进 pandoc 的 md 多出）：", "", paste(sprintf("%s %+d", names(d2), d2), collapse = "，"), "",
  "方法、讨论两节之外与 v16 投稿版不同的段落（本稿的段号｜落在其中的替换｜做完替换后与 v17 逐字相同｜段落前 100 个字符）：", "",
  if (same_n) sprintf("- 第 %d 段｜%s｜%s｜%s", mp[dif, 2], lab, ifelse(expl, "是", "**否**"), substr(PD[mp[dif, 2]], 1, 100)) else "（段数不同）"),
  file.path("output_safe", "U69_submission_check.md"), useBytes = TRUE)
cat(sprintf("submission check %s: %s; table pages %s; stop %s\n", if (okall) "PASS" else "FAIL", paste(names(RES), ifelse(RES, "ok", "FAIL"), collapse = " "), paste(tpn, collapse = "/"), STOPW))
