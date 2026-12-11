# ============================================================
# U64（R24 第 2 步；由 R/U63_submission_check.R 复制，6 项照旧，T3 按指令改为与 v14b 投稿版逐段比较）：投稿版 manuscript_v15.docx 的读回核对 → output_safe/U64_submission_check.md
#   旧的 docx 核对（R/U38_docx_check.R → U25b_docx_check.txt）按流程格式写定（正文不嵌图、表前有「Table 1/2」小标题、文字与 md 逐词相同），不适用于投稿格式；这里另写，规则如下：
#   T1 文字：docx 全部段落（含表格各格）的词语与数字多重集合，与送进 pandoc 的 _v15_build/v15_for_docx.md 相同（去掉 md 标记后；同 R/U25b_docx_check.R 的 toks）
#   T2 组装改动：manuscript_v15.md → v15_for_docx.md 的差别只有 build_v13.py 的几类（标题页重排、中文占位改英文、Key Points 的中文说明、Table 1/2 小标题、图 1–4 的标题）
#   T3 与 v14b 投稿版（manuscript_v14b.docx，tag ms-draft-v14b-pre）逐段比较（引号统一为直引号后）：段数相同；不同的段落都是 R24 的 21 处替换所在的段落或字数行（新文按投稿版的写法：文献 8 的中文占位换成英文占位、去掉参考文献表的编号与 md 标记）；每处新文都在不同的段落中
#   F1 版式：四边页边距 1440；两表固定列宽 4464/1656/1656/1584、tblLayout fixed；每行 cantSplit；两表第 1 行都有 tblHeader；表内、表题、表注的段落都是段前段后 0、固定 24 磅（line 480 exact）；
#      分组标题行的段落有 keepNext；没有行号；页脚有 PAGE；黄色占位；没有汉字；图 4 张，与 figures_v10/Figure1–4.png 逐字节相同
#   W  Word（R/U64_submission_word.ps1，只读打开）：每个 XML 部分都格式良好；无行号、有页码；两表连同表注的页数（指令：只记录；表 1 超过 3 页或表 2 超过 2 页才停下）
#   R  两次生成逐部分相同（R/U48_readback.R 的报告 output_safe/U64_readback_submission.md）
#   运行：Rscript --vanilla R/U64_submission_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"; OB <- file.path(MS, "_v15_build")
rdx <- function(f) { x <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(x) <- "UTF-8"; x }
nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
DOCX <- file.path(MS, "manuscript_v15.docx"); SUP <- file.path(MS, "manuscript_v14b.docx"); FMD <- file.path(OB, "v15_for_docx.md")   # SUP：对照用的 v14b 投稿版
stopifnot(md5(SUP) == "9e28c12b15386773a22e956b99b1d4ed", md5(file.path(MS, "manuscript_v15.md")) == "13be7e7a6e37d1a084b5ac4c7ec752b5")
L <- character(); RES <- logical()
ok <- function(id, desc, pass, detail = "") { RES[id] <<- isTRUE(pass); L <<- c(L, sprintf("[%s] %s  %s%s", if (isTRUE(pass)) "PASS" else "FAIL", id, desc, if (nzchar(detail)) paste0(" —— ", detail) else "")) }
part <- function(docx, p) { td <- tempfile("u60c_"); dir.create(td); utils::unzip(docx, files = p, exdir = td); rdx(file.path(td, p)) }
unent <- function(t) gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", gsub("&quot;", "\"", gsub("&apos;", "'", t, fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE)
ptext <- function(s) unent(paste(gsub("<[^>]+>", "", regmatches(s, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", s, perl = TRUE))[[1]]), collapse = ""))
paras <- function(x) vapply(regmatches(x, gregexpr("<w:p[ >].*?</w:p>|<w:p/>", x, perl = TRUE))[[1]], ptext, "", USE.NAMES = FALSE)
nz <- function(s) chartr("’‘“” ", "''\"\" ", s)
toks <- function(s) unlist(regmatches(s, gregexpr("[A-Za-z]+|[0-9]+(?:[.,][0-9]+)*|_", s, perl = TRUE)))
tdiff <- function(a, b) { k <- sort(union(a, b)); d <- vapply(k, function(v) sum(b == v) - sum(a == v), 0L); d[d != 0] }
X <- part(DOCX, "word/document.xml"); PD <- paras(X); PDn <- nz(PD)
# ---------- T1：docx 与送进 pandoc 的 md ----------
F <- rdx(FMD); F <- gsub("```\\{=openxml\\}\n.*?\n```", "", F, perl = TRUE)          # 分页的原始 OpenXML
FL <- strsplit(F, "\n", fixed = TRUE)[[1]]; FL <- FL[!startsWith(FL, ":::") & !startsWith(FL, "![](") & !grepl("^\\|[- |]+\\|$", FL)]
FL <- gsub("\\[\\\\\\[(.*?)\\\\\\]\\]\\{custom-style=\"Placeholder\"\\}", "[\\1]", FL, perl = TRUE)   # 占位 [\[…\]]{custom-style="Placeholder"} → […]
FL <- gsub("\\^([^^]*)\\^", "\\1", FL); FL <- gsub("\\\\(.)", "\\1", FL, perl = TRUE); FL <- gsub("**", "", FL, fixed = TRUE)
FL <- sub("^[0-9]+[.] ", "", FL)                                                          # 有序列表（参考文献表）的编号由 Word 的自动编号显示，不在文字中（同 R/U25b_docx_check.R 的 md_toks）
tm <- toks(nz(paste(FL, collapse = "\n"))); td <- toks(paste(PDn, collapse = "\n")); d1 <- tdiff(tm, td)
ok("T1", "文字：docx 全部段落（含表格）的词语与数字多重集合，与送进 pandoc 的 v15_for_docx.md 相同", !length(d1), if (length(d1)) paste(sprintf("%s %+d", names(d1), d1), collapse = "，") else sprintf("%d 个词语与数字", length(td)))
# ---------- T2：manuscript_v15.md → v15_for_docx.md 的组装改动 ----------
M <- rd(file.path(MS, "manuscript_v15.md")); tv <- toks(nz(paste(gsub("\\*\\*|<sup>|</sup>", "", M), collapse = "\n"))); d2 <- tdiff(tv, tm)
HANX <- paste0("[", intToUtf8(0x4E00), "-", intToUtf8(0x9FFF), "]")
blk <- function(y, a, b) { i <- which(y == a); j <- which(y == b); if (length(i) == 1 && length(j) == 1) y[i:j] else character() }
# 摘要至讨论（含 Key Points 与方法）：去掉上标写法、分隔线 / 分页与 Key Points 的中文说明后逐行比较；不同的行只能是含中文占位的行（换成英文黄色占位）
bodyM <- gsub("<sup>([^<]*)</sup>", "\\1", blk(M, "## Abstract", "## Declarations")); bodyM <- bodyM[nzchar(bodyM) & bodyM != "---" & bodyM != "[首次投稿不要求，修回稿必须放在摘要正下方；先备好]"]
bodyF <- gsub("\\^([^^]*)\\^", "\\1", gsub("\\\\ ", " ", blk(rd(FMD), "## Abstract", "## Declarations"))); bodyF <- bodyF[nzchar(bodyF) & !startsWith(bodyF, "```") & !startsWith(bodyF, "<w:p><w:r><w:br")]
dB <- if (length(bodyM) == length(bodyF)) which(bodyM != bodyF) else -1L
okb <- length(bodyM) == length(bodyF) && all(grepl("[待", bodyM[dB], fixed = TRUE)) && all(grepl("{custom-style=\"Placeholder\"}", bodyF[dB], fixed = TRUE))
ok("T2", "组装改动：摘要至讨论（含 Key Points 与方法）只改了上标写法、分页与 Key Points 的中文说明，不同的行都是中文占位换成英文黄色占位；全文其余改动在标题页、声明中的占位、Table 1/2 小标题与图标题（词语差别列在报告末）",
   okb, sprintf("摘要至讨论 %d 行；不同的 %d 行都是占位行：%s；全文词语与数字的差别 %d 种", length(bodyM), if (dB[1] == -1L) NA else length(dB), if (okb) "是" else "否", length(d2)))
# ---------- T3：与 v14b 投稿版逐段比较（R24 第 2 步）：只应有 21 处替换所在的段落和字数行不同 ----------
PS <- paras(part(SUP, "word/document.xml")); PSn <- nz(PS)
J24 <- jsonlite::fromJSON(file.path(MS, "v4_input", "R24_replacements.json")); stopifnot(md5(file.path(MS, "v4_input", "R24_replacements.json")) == "0e5ef140f5c29a62c3a08b38eb24c11c", nrow(J24) == 21)
mdq <- function(s) { s <- gsub("<sup>([^<]*)</sup>", "\\1", s); s <- gsub("**", "", s, fixed = TRUE); s <- gsub("*", "", s, fixed = TRUE); gsub("(^|\n)- ", "\\1", s) }
PH8 <- c("[待核对：2026-11-09 正式刊登后，改为 Fed Regist. 2026;91(期):起讫页]", "[Update to the Federal Register citation (volume, issue, pages) after publication on 9 November 2026]")   # 同 R/U64_build_submission.R
tw <- function(s) gsub("^[\\h\\v]+|[\\h\\v]+$", "", s, perl = TRUE)
tx <- function(s, id) { s <- gsub(PH8[1], PH8[2], mdq(s), fixed = TRUE); s <- sub("^[0-9]+[.] ", "", s)                 # 参考文献表的编号由 Word 的自动编号显示，不在文字中
  if (id == "W1") s <- sub("^Word counts: ", "", s); nz(tw(s)) }                                                       # 字数行：标题页重排后以 "Word counts: " 开头，后接四个数
NW <- vapply(seq_len(nrow(J24)), function(i) tx(J24$new[i], J24$id[i]), ""); stopifnot(all(nzchar(NW)), !any(grepl("\n", NW, fixed = TRUE)))
dif <- if (length(PSn) == length(PDn)) which(PSn != PDn) else -1L
hitp <- if (dif[1] == -1L) list() else lapply(dif, function(i) which(vapply(NW, function(n) grepl(n, PDn[i], fixed = TRUE), TRUE)))
expl <- lengths(hitp) > 0
wcp <- if (dif[1] == -1L) logical() else startsWith(PDn[dif], "Word counts:")
found <- if (dif[1] == -1L) rep(FALSE, length(NW)) else vapply(NW, function(n) any(vapply(PDn[dif], function(p) grepl(n, p, fixed = TRUE), TRUE)), TRUE)
same3 <- length(PSn) == length(PDn) && length(dif) >= 1 && dif[1] != -1L && all(expl) && all(found) && sum(wcp) == 1
nd3 <- if (dif[1] == -1L) NA else length(dif)
ok("T3", "与 v14b 投稿版（manuscript_v14b.docx）逐段比较：段数相同；不同的段落都是 R24 的 21 处替换所在的段落或字数行；每处新文都在这些段落中", same3,
   sprintf("段落 %d / %d；不同 %s 段（其中字数行 %d 段），都含有替换的新文：%s；21 处新文都在不同的段落中：%s", length(PDn), length(PSn), if (is.na(nd3)) "（段数不同）" else nd3, sum(wcp),
     if (length(expl) && all(expl)) "是" else "否", if (all(found)) "是" else paste0("否（", paste(J24$id[!found], collapse = "、"), "）")))
# ---------- F1：版式 ----------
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
med <- FT[startsWith(FT, "word/media/")]; mm <- vapply(med, function(f) { td <- tempfile(); dir.create(td); utils::unzip(DOCX, files = f, exdir = td); md5(file.path(td, f)) }, "")
fig_ok <- length(med) == 4 && setequal(unname(mm), unname(md5(file.path(MS, "figures_v10", sprintf("Figure%d.png", 1:4)))))
nph <- nocc(X, "<w:rStyle w:val=\"Placeholder\" /><w:highlight w:val=\"yellow\" />")
ok("F1", "版式：四边页边距 1 英寸；两表固定列宽 4464/1656/1656/1584、每行不跨页、两表都重复表头；表内、表题、表注段前段后 0、固定 24 磅；表题与下一段同页；无行号；页脚有页码；黄色占位；无汉字；图 4 张与 figures_v10 相同",
   ok_m && length(TB) == 2 && all(tb_ok) && all(cap_note) && !grepl("lnNumType", X, fixed = TRUE) && pagef && nph > 0 && !grepl(HANX, X) && fig_ok,
   sprintf("页边距 %s；表 %s；表题与表注 %s；行号 %s；页脚 PAGE %s；黄色占位 %d 段；汉字 %s；图 %d 张（与 figures_v10 相同：%s）", if (ok_m) "1440×4" else paste(pg, collapse = " "), paste(ifelse(tb_ok, "是", "否"), collapse = "/"),
     paste(ifelse(cap_note, "是", "否"), collapse = "/"), if (grepl("lnNumType", X, fixed = TRUE)) "有" else "无", if (pagef) "有" else "无", nph, if (grepl(HANX, X)) "有" else "无", length(med), if (fig_ok) "是" else "否"))
# ---------- W：Word ----------
WR <- rd(file.path("output_safe", "U64_docx_word_manuscript_v15.txt"))
tp <- regmatches(WR, regexpr("pages with note=[0-9]+", WR)); tpn <- as.integer(sub("pages with note=", "", tp))
w_ok <- any(grepl("not well-formed=0", WR, fixed = TRUE)) && any(grepl("sections with line numbering=0;", WR, fixed = TRUE)) && !any(grepl("page-number fields=0;", WR, fixed = TRUE)) && length(tpn) == 2 &&
  file.info(file.path("output_safe", "U64_docx_word_manuscript_v15.txt"))$mtime > file.info(DOCX)$mtime
ok("W", "Word（只读打开）：每个 XML 部分都格式良好；无行号、有页码；量得两表连同表注的页数（只记录）；报告晚于 docx", w_ok, paste(c(grep("^manuscript_v15: pages=", WR, value = TRUE), grep("^table [12]:", WR, value = TRUE)), collapse = "；"))
STOPW <- length(tpn) == 2 && (tpn[1] > 3 || tpn[2] > 2)
# ---------- R：两次生成 ----------
RB <- rd(file.path("output_safe", "U64_readback_submission.md")); ok("R", "两次生成逐部分相同（docProps 除外）", any(grepl("^结论：PASS", RB)), paste(grep("^结论", RB, value = TRUE), collapse = ""))
okall <- all(RES)
writeLines(c("# U64：投稿版 manuscript_v15.docx 的读回核对（R/U64_submission_check.R 自动生成）", "", sprintf("生成：%s。manuscript_v15.docx（MD5 %s）；v15_for_docx.md（MD5 %s）；对照：v14b 投稿版 manuscript_v14b.docx（MD5 %s）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(DOCX), md5(FMD), md5(SUP)), "", sprintf("结论：%s", if (okall) "PASS" else "FAIL"), sprintf("Word 量得的表页数（只记录）：表 1 %s 页、表 2 %s 页；停下条件（表 1 >3 页或表 2 >2 页）：%s",
  if (length(tpn) == 2) tpn[1] else "—", if (length(tpn) == 2) tpn[2] else "—", if (STOPW) "**触发**" else "未触发"), "", L, "",
  "manuscript_v15.md → v15_for_docx.md 的词语与数字差别（组装改动；正数 = 送进 pandoc 的 md 多出）：", "", paste(sprintf("%s %+d", names(d2), d2), collapse = "，"), "",
  "与 v14b 投稿版不同的段落（本稿的段号｜所含新文的 id｜段落前 100 个字符）：", "",
  if (dif[1] != -1L) sprintf("- 第 %d 段｜%s｜%s", dif, vapply(hitp, function(h) if (length(h)) paste(J24$id[h], collapse = "、") else "**无**", ""), substr(PD[dif], 1, 100)) else "（段数不同）"),
  file.path("output_safe", "U64_submission_check.md"), useBytes = TRUE)
cat(sprintf("submission check %s: %s; table pages %s; stop %s\n", if (okall) "PASS" else "FAIL", paste(names(RES), ifelse(RES, "ok", "FAIL"), collapse = " "), paste(tpn, collapse = "/"), STOPW))
