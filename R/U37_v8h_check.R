# ============================================================
# U37 第 4 项：V8h 完整性检查 → output_safe/U37_v8h_check.md（99_verify 的 V8h 读这个文件）
#   1. supplement_v8.md 的每一行（空行除外）都逐字出现在 supplement_v8b.md 或 online_archive_v8b.md 的 A12 中；找不到的行逐行列出，只允许：编号或页码的变化（第 3 行的版本说明）
#   2. 移走的 18 个小节在 A12 中各成一块、与原文逐行相同、顺序与原节号一致，开头有「Moved from Supplementary File 1, section Sx.y (draft v8).」
#   3. 核心补充材料中不在 v8 的行：都属于新写的摘要、导读或指引句（R/U37_split.R 记录的 NEW）；在线档案中不在 v8 的行：只有 A12 的标题、Moved from 行、A12 的说明与开头的两句
#   4. 摘要中的数字：每个数字都能在对应的被移走原文中找到（S4、S5 的总表对应 S4.2–S4.6、S5.1–S5.5 的全文；S12.2 的 0.9 来自留在核心中的 S12.4，单独列出）；
#      每段摘要标明登记、事后、探索或描述（S2.2 与 S8.10 不是分析，除外）
#   运行：Rscript --vanilla R/U37_v8h_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
MS <- "manuscript"; OB <- file.path(MS, "_v8b_build"); md5 <- function(f) unname(tools::md5sum(f))
F8 <- file.path(MS, "supplement_v8.md"); FC <- file.path(MS, "supplement_v8b.md"); FA <- file.path(MS, "online_archive_v8b.md"); FA8 <- file.path(MS, "online_archive_v8.md")
stopifnot(md5(F8) == "ccaf3b657c894b70f7332c425bb82bb8", md5(FA8) == "d2b685b54da796dad965fc35cb1faa57")
S8 <- rd(F8); C <- rd(FC); A <- rd(FA); A8 <- rd(FA8); NEW <- readRDS(file.path(OB, "U37_new_text.rds"))
a0 <- which(A == "## A12. Material moved from Supplementary File 1"); stopifnot(length(a0) == 1); A12 <- A[a0:length(A)]
RES <- list(); ok <- function(id, what, pass, detail) RES[[length(RES) + 1]] <<- data.frame(id = id, what = what, res = if (pass) "PASS" else "FAIL", detail = detail, stringsAsFactors = FALSE)
# ---------- 1. 每一行 ----------
nz <- which(nzchar(S8)); miss <- nz[!(S8[nz] %in% C | S8[nz] %in% A12)]
allowed <- miss[startsWith(S8[miss], "Supplementary File 1, draft v8 (U36, 26 October 2026).")]
ok("V8h.1", "v8 补充材料的每一行（空行除外）逐字出现在核心补充材料或档案 A12 中；例外只限编号或页码的变化", length(setdiff(miss, allowed)) == 0,
   sprintf("非空行 %d 行；找不到 %d 行（允许的例外 %d 行：第 %s 行，版本说明改为 v8b）", length(nz), length(miss), length(allowed), paste(allowed, collapse = "、")))
# ---------- 2. 移走的块 ----------
fence <- cumsum(grepl("^```", S8)) %% 2 == 1; hd <- which(!fence & grepl("^#{2,3} S[0-9]+", S8)); lvl <- nchar(sub("^(#+) .*$", "\\1", S8[hd])); sid <- sub("^#+ (S[0-9]+(\\.[0-9]+)?)[. ].*$", "\\1", S8[hd])
rng <- function(id) { k <- which(sid == id); i <- hd[k]; nx <- hd[hd > i & lvl <= lvl[k]]; c(i, if (length(nx)) nx[1] - 1 else length(S8)) }
MOVE <- c("S2.2", "S3.2", "S3.3", "S3.6", "S3.7", "S4.2", "S4.3", "S4.4", "S4.5", "S4.6", "S5.1", "S5.2", "S5.3", "S5.4", "S5.5", "S8.10", "S11.2", "S12.2")
trimb <- function(z) { while (length(z) && !nzchar(z[1])) z <- z[-1]; while (length(z) && !nzchar(z[length(z)])) z <- z[-length(z)]; z }
blk_ok <- vapply(seq_along(MOVE), function(k) { id <- MOVE[k]; r <- rng(id); body <- trimb(S8[(r[1] + 1):r[2]])
  h <- which(A12 == sprintf("### A12.%d %s", k, sub("^#+ ", "", S8[r[1]]))); if (length(h) != 1) return(FALSE)
  nx <- which(seq_along(A12) > h & grepl("^### A12[.]", A12)); e <- if (length(nx)) nx[1] - 1 else length(A12); z <- trimb(A12[(h + 1):e])
  z[1] == sprintf("*Moved from Supplementary File 1, section %s (draft v8).*", id) && identical(trimb(z[-1]), body) }, TRUE)
ok("V8h.2", "移走的 18 个小节在 A12 中各成一块，与原文逐行相同，按原节号的顺序（A12.1–A12.18），开头写明「Moved from … (draft v8)」", all(blk_ok),
   if (all(blk_ok)) sprintf("%d 块，原文共 %d 行", length(MOVE), sum(vapply(MOVE, function(id) { r <- rng(id); length(trimb(S8[(r[1] + 1):r[2]])) }, 0))) else paste("不符：", paste(MOVE[!blk_ok], collapse = "、")))
# ---------- 3. 新写的行 ----------
nw <- unique(unlist(NEW)); cn <- C[nzchar(C) & !(C %in% S8)]; un <- setdiff(cn, nw)
ok("V8h.3", "核心补充材料中不在 v8 的行，都是新写的摘要、导读或指引句（除第 3 行的版本说明）", length(setdiff(un, C[3])) == 0,
   sprintf("不在 v8 的行 %d 行：摘要、表与指引句 %d 行，导读 %d 行，第 3 行 1 行%s", length(cn), sum(cn %in% unlist(NEW[setdiff(names(NEW), "guide")])), sum(cn %in% NEW$guide),
           if (length(setdiff(un, C[3]))) paste0("；其他：", paste(substr(setdiff(un, C[3]), 1, 60), collapse = " ｜ ")) else ""))
an <- A[nzchar(A) & !(A %in% A8) & !(A %in% S8)]
expA <- grepl("^## A12[.] |^### A12[.][0-9]+ |^\\*Moved from Supplementary File 1, section S[0-9.]+ \\(draft v8\\)[.]\\*$|^The subsections below were moved verbatim from Supplementary File 1|^- added for draft v8b: A12|^Section A12, added for draft v8b", an)
ok("V8h.4", "在线档案中新加的行只有 A12 的标题、Moved from 行、A12 的说明与开头的两句；v8 档案的每一行按原顺序保留", all(expA) && { j <- 0L; okk <- TRUE; for (l in A8) { k <- which(A == l); k <- k[k > j]; if (!length(k)) { okk <- FALSE; break }; j <- k[1] }; okk },
   sprintf("新加的行 %d 行%s", length(an), if (any(!expA)) paste0("；意外：", paste(substr(an[!expA], 1, 60), collapse = " ｜ ")) else ""))
# ---------- 4. 摘要中的数字 ----------
mask <- function(s) { s <- gsub("`[^`]*`", " ", s); s <- gsub("https?://[^ )|]+", " ", s); s <- gsub("\\b[0-9a-f]*[a-f][0-9a-f]*[0-9][0-9a-f]*\\b|\\b[0-9a-f]*[0-9][0-9a-f]*[a-f][0-9a-f]*\\b", " ", s, perl = TRUE)
  s <- gsub("\\b(Tables?|Figures?|Fig[.]|S|A|B|v|M|P|D|R|O|CH|U|H)[0-9]+([.][0-9]+)*[a-z]?(–[a-z])?\\b", " ", s, perl = TRUE); s <- gsub("\\b[A-Za-z]+[0-9]+[A-Za-z0-9.-]*", " ", s, perl = TRUE); s }
nums <- function(s) { s <- gsub("−", "-", mask(paste(s, collapse = "\n"))); unique(regmatches(s, gregexpr("(?<![0-9A-Za-z.,])[0-9]{1,3}(,[0-9]{3})*([.][0-9]+)?(?![0-9])", s, perl = TRUE))[[1]]) }
src_of <- function(id) { ids <- if (id == "S4") paste0("S4.", 2:6) else if (id == "S5") paste0("S5.", 1:5) else id; unlist(lapply(ids, function(i) { r <- rng(i); S8[(r[1] + 1):r[2]] })) }
SUMIDS <- c(MOVE, "S4", "S5"); EXTRA <- list(S12.2 = c("0.9"))                          # 摘要中引用留在核心的节的数字：S12.2 的 0.9 在 S12.4
NC <- do.call(rbind, lapply(SUMIDS, function(id) { sm <- NEW[[id]]; sm <- sm[!grepl("^Full text: Supplementary File 2, A12[.][0-9]+[.]$", sm)]
  n <- nums(sm); sn <- nums(src_of(id)); bad <- setdiff(n, c(sn, EXTRA[[id]])); data.frame(id = id, n = length(n), extra = paste(intersect(n, EXTRA[[id]]), collapse = ","), bad = paste(bad, collapse = ", "), stringsAsFactors = FALSE) }))
ok("V8h.5", "摘要中的每个数字都能在对应的被移走原文中找到（S4、S5 的总表对应各自移走的全部小节）", all(!nzchar(NC$bad)),
   paste(sprintf("%s %d 个%s%s", NC$id, NC$n, ifelse(nzchar(NC$extra), sprintf("（其中 %s 来自核心中的 S12.4）", NC$extra), ""), ifelse(nzchar(NC$bad), paste0("；找不到：", NC$bad), "")), collapse = "；"))
lab <- vapply(setdiff(SUMIDS, c("S2.2", "S8.10")), function(id) any(grepl("[Rr]egistered|[Pp]ost hoc|[Ee]xploratory|[Dd]escriptive|[Pp]re-specified|Discovery analysis", NEW[[id]])), TRUE)
ok("V8h.6", "每段摘要标明登记、事后、探索或描述（S2.2 与 S8.10 不是分析）", all(lab), if (all(lab)) sprintf("%d 段", length(lab)) else paste("缺：", paste(names(lab)[!lab], collapse = "、")))
# ---------- 报告 ----------
R <- do.call(rbind, RES); pass <- all(R$res == "PASS")
EXC <- if (length(miss)) sprintf("- 第 %d 行（%s）：%s", miss, ifelse(miss %in% allowed, "允许：版本说明改为 v8b", "**不允许**"), substr(S8[miss], 1, 160)) else "- 无"
L <- c("# U37：V8h 完整性检查（R/U37_v8h_check.R 自动生成）", "", sprintf("生成时间：%s。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
       "| 项 | 检查 | 结果 | 说明 |", "|---|---|---|---|", sprintf("| %s | %s | %s | %s |", R$id, R$what, R$res, gsub("\\|", "/", R$detail)), "",
       "## v8 中找不到的行（全部列出）", "", EXC, "",
       "## 新写的文字（全部例外：摘要、导读与指引句）", "", sprintf("- 核心补充材料中新写的行 %d 行（见 U37_summary.md 的全文）；在线档案中新加的行 %d 行（A12 的标题 %d 行、Moved from 行 %d 行、A12 的说明 1 行、开头的两句）。",
         length(cn), length(an), sum(grepl("^## A12[.] |^### A12[.]", an)), sum(grepl("^\\*Moved from", an))), "",
       sprintf("合计：%d 项；PASS %d；FAIL %d", nrow(R), sum(R$res == "PASS"), sum(R$res == "FAIL")), "", sprintf("结论：%s", if (pass) "PASS" else "FAIL"), "",
       "被核对文件：", sprintf("MD5 %s %s", md5(c(F8, FC, FA)), c(F8, FC, FA)))
writeLines(L, file.path("output_safe", "U37_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V8h: %d checks; FAIL %d\n", nrow(R), sum(R$res == "FAIL")))
