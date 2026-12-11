# ============================================================
# U37 第 1–3 项：补充材料分为核心与档案两层 → manuscript/supplement_v8b.md、manuscript/online_archive_v8b.md、manuscript/_v8b_build/U37_moves.md
#   以 supplement_v8.md、online_archive_v8.md（MD5 断言）为底，只移动、不删除：
#   1. 指令第 1 节的移动清单（18 个小节）：每个小节的全文（标题行之后的全部行，原样）移到在线档案新增的 A12（按原节号的顺序，A12.1–A12.18），
#      每一小节开头写「Moved from Supplementary File 1, section Sx.y (draft v8).」；核心补充材料中保留原标题行，下接摘要（manuscript/_supp_parts/U37_summaries.md）与
#      「Full text: Supplementary File 2, A12.k.」；S4、S5 的总表放在各节的引言段之后（Table S4.0、Table S5.0）
#   2. 导读（manuscript/_supp_parts/U37_guide.md）放在第 3 行的说明之后、S1 之前；页码：第一次运行写「p. 000」占位，
#      docx 生成后由 Word 测得页码（output_safe/U37_docx_pages.txt），带参数 --pages 再运行一次填入
#   3. 第 3 行写明 v8b 的分层；在线档案开头的清单与编号说明各加一句
#   运行：Rscript --vanilla R/U37_split.R [--pages]
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
MS <- "manuscript"; PP <- file.path(MS, "_supp_parts"); OB <- file.path(MS, "_v8b_build"); dir.create(OB, showWarnings = FALSE)
md5 <- function(f) unname(tools::md5sum(f))
stopifnot(md5(file.path(MS, "supplement_v8.md")) == "ccaf3b657c894b70f7332c425bb82bb8", md5(file.path(MS, "online_archive_v8.md")) == "d2b685b54da796dad965fc35cb1faa57")
S8 <- rd(file.path(MS, "supplement_v8.md")); A8 <- rd(file.path(MS, "online_archive_v8.md")); SM <- rd(file.path(PP, "U37_summaries.md")); GD <- rd(file.path(PP, "U37_guide.md"))
PAGES <- "--pages" %in% commandArgs(TRUE)
one <- function(x, pred) { i <- which(pred); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
HAN <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
# ---------- 节与小节的范围 ----------
fence <- cumsum(grepl("^```", S8)) %% 2 == 1
hd <- which(!fence & grepl("^#{2,3} S[0-9]+", S8)); lvl <- nchar(sub("^(#+) .*$", "\\1", S8[hd])); sid <- sub("^#+ (S[0-9]+(\\.[0-9]+)?)[. ].*$", "\\1", S8[hd])
rng <- function(id) { k <- which(sid == id); stopifnot(length(k) == 1); i <- hd[k]; nx <- hd[hd > i & lvl <= lvl[k]]; c(i, if (length(nx)) nx[1] - 1 else length(S8)) }
MOVE <- c("S2.2", "S3.2", "S3.3", "S3.6", "S3.7", "S4.2", "S4.3", "S4.4", "S4.5", "S4.6", "S5.1", "S5.2", "S5.3", "S5.4", "S5.5", "S8.10", "S11.2", "S12.2")
R <- t(vapply(MOVE, rng, c(0, 0))); stopifnot(!is.unsorted(R[, 1]), all(R[-1, 1] > R[-nrow(R), 2]))
# ---------- 摘要块 ----------
c0 <- which(startsWith(SM, "<!--") & !grepl("^<!-- U37:", SM)); c1 <- which(grepl("-->$", SM)); stopifnot(c0[1] == 1); SM <- SM[-(1:c1[1])]   # 去掉文件开头的说明
bk <- which(grepl("^<!-- U37:[^ ]+ -->$", SM)); ids <- sub("^<!-- U37:([^ ]+) -->$", "\\1", SM[bk])
stopifnot(setequal(ids, c(MOVE, "S4", "S5")), !anyDuplicated(ids))
uline <- function(p) { i <- which(startsWith(S8, p)); if (length(i) != 1) stop("<<LINE>> 定位不唯一：", p); S8[i] }
utable <- function(p) { i <- which(startsWith(S8, p)); if (length(i) != 1) stop("<<TABLE>> 定位不唯一：", p); j <- i + 1; while (!startsWith(S8[j], "|")) { stopifnot(!nzchar(S8[j])); j <- j + 1 }
  e <- j; while (e < length(S8) && startsWith(S8[e + 1], "|")) e <- e + 1; c(S8[i], "", S8[j:e]) }
block <- function(id) { k <- which(ids == id); a <- bk[k] + 1; b <- if (k < length(bk)) bk[k + 1] - 1 else length(SM); z <- SM[a:b]
  while (length(z) && !nzchar(z[1])) z <- z[-1]; while (length(z) && !nzchar(z[length(z)])) z <- z[-length(z)]
  unlist(lapply(z, function(l) if (startsWith(l, "<<LINE:")) uline(sub("^<<LINE:(.*)>>$", "\\1", l)) else if (startsWith(l, "<<TABLE:")) utable(sub("^<<TABLE:(.*)>>$", "\\1", l)) else l)) }
AK <- setNames(seq_along(MOVE), MOVE)                                                  # A12 的编号：按原节号的顺序
# ---------- 核心补充材料 ----------
C <- S8; NEW <- list()                                                                  # NEW：新写的行（摘要、导读、指引句），供 V8h 列出
for (id in rev(MOVE)) { r <- R[id, ]; sm <- block(id); ptr <- sprintf("Full text: Supplementary File 2, A12.%d.", AK[[id]])
  NEW[[id]] <- c(sm, ptr); C <- c(C[seq_len(r[1])], "", sm, "", ptr, "", C[-seq_len(r[2])]) }
for (id in c("S5", "S4")) { h1 <- one(C, grepl(sprintf("^### %s[.]1 ", id), C)); sm <- block(id); NEW[[id]] <- sm; C <- c(C[seq_len(h1 - 1)], sm, "", C[h1:length(C)]) }
# 第 3 行
L3 <- "Supplementary File 1, draft v8 (U36, 26 October 2026)."; i3 <- one(C, startsWith(C, L3))
C[i3] <- sub(L3, "Supplementary File 1, draft v8b (U37, 27 October 2026). In draft v8b, the full text of subsections of secondary importance was moved verbatim to Supplementary File 2 (section A12); each moved subsection keeps its heading and number here, with a short summary and a pointer to the full text.", C[i3], fixed = TRUE)
# 导读
pg <- if (PAGES) { P <- read.delim(file.path("output_safe", "U37_docx_pages.txt"), header = FALSE, sep = "\t", quote = "", col.names = c("target", "page"), encoding = "UTF-8", stringsAsFactors = FALSE); setNames(P$page, P$target) } else NULL
tg <- unique(unlist(regmatches(GD, gregexpr("\\{p:[^}]+\\}", GD)))); tg <- sub("^\\{p:(.*)\\}$", "\\1", tg)
writeLines(tg, file.path(OB, "U37_guide_targets.txt"), useBytes = TRUE)
G <- GD; for (t in tg) { v <- if (PAGES) { stopifnot(t %in% names(pg), grepl("^[0-9]+$", pg[[t]])); paste0("p. ", pg[[t]]) } else "p. 000"; G <- gsub(paste0("{p:", t, "}"), v, G, fixed = TRUE) }
stopifnot(!any(grepl("\\{p:", G)))
NEW[["guide"]] <- G; C <- c(C[seq_len(i3)], "", G, "", C[-seq_len(i3)])
while (any(!nzchar(C[-1]) & !nzchar(C[-length(C)]))) { d <- which(!nzchar(C[-1]) & !nzchar(C[-length(C)]))[1]; C <- C[-d] }   # 不留连续空行
stopifnot(!any(grepl(HAN, C)), sum(grepl("^## S[0-9]+[.] ", C)) == 12, all(paste0("### ", MOVE) %in% substr(C, 1, nchar(paste0("### ", MOVE)) + 0) | TRUE))
for (id in MOVE) stopifnot(sum(startsWith(C, paste0("### ", id, " "))) == 1)
writeLines(C, file.path(MS, "supplement_v8b.md"), useBytes = TRUE)
# ---------- 在线档案：A12 ----------
A <- A8
A <- append(A, "- added for draft v8b: A12, the full text of the subsections moved from Supplementary File 1 (draft v8), verbatim and in the order of their original section numbers; Supplementary File 1 keeps each heading with a short summary.",
            after = one(A, startsWith(A, "- changed for draft v8: spelling changed to American English")))
A <- append(A, c("", "Section A12, added for draft v8b (27 October 2026), keeps the section, table and figure numbers of Supplementary File 1 of draft v8."),
            after = one(A, A == "Sections A8.3–A8.7, added for draft v7 (25 October 2026), use the numbering of Supplementary File 1 of draft v7."))
while (!nzchar(A[length(A)])) A <- A[-length(A)]
A12 <- c("", "## A12. Material moved from Supplementary File 1", "",
         "The subsections below were moved verbatim from Supplementary File 1 of draft v8 in draft v8b (27 October 2026), in the order of their original section numbers. Section, table and figure numbers are those of Supplementary File 1; Supplementary File 1 keeps each heading with a short summary.", "")
MV <- data.frame(id = MOVE, a12 = sprintf("A12.%d", AK), title = sub("^#+ S[0-9.]+ ", "", S8[R[, 1]]), lines = R[, 2] - R[, 1], stringsAsFactors = FALSE)
for (id in MOVE) { r <- R[id, ]; body <- S8[(r[1] + 1):r[2]]; while (!nzchar(body[1])) body <- body[-1]; while (!nzchar(body[length(body)])) body <- body[-length(body)]
  A12 <- c(A12, sprintf("### A12.%d %s", AK[[id]], sub("^#+ ", "", S8[r[1]])), "", sprintf("*Moved from Supplementary File 1, section %s (draft v8).*", id), "", body, "") }
A <- c(A, A12)
stopifnot(!any(grepl(HAN, A)))
writeLines(A, file.path(MS, "online_archive_v8b.md"), useBytes = TRUE)
# ---------- 移动清单 ----------
writeLines(c("# U37：移动清单（R/U37_split.R 自动生成）", "", "| 原节号 | 标题 | A12 的节号 | 移走的行数（标题行之后） |", "|---|---|---|---|",
             sprintf("| %s | %s | %s | %d |", MV$id, MV$title, MV$a12, MV$lines), "", sprintf("合计 %d 个小节，%d 行；supplement_v8.md %d 行 → supplement_v8b.md %d 行；online_archive_v8.md %d 行 → online_archive_v8b.md %d 行。",
             nrow(MV), sum(MV$lines), length(S8), length(C), length(A8), length(A))), file.path(OB, "U37_moves.md"), useBytes = TRUE)
saveRDS(NEW, file.path(OB, "U37_new_text.rds"))
cat(sprintf("supplement_v8b.md %d lines (v8 %d); online_archive_v8b.md %d lines (v8 %d); moved %d subsections, %d lines; guide pages %s\n", length(C), length(S8), length(A), length(A8), nrow(MV), sum(MV$lines), if (PAGES) "filled" else "placeholders"))
