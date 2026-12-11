# ============================================================
# U72（v18 试组装第 4 步）：补充材料 v17 → manuscript/supplement_v18pre.md；记录 → output_safe/U72_supplement.md、manuscript/_v18_build/U72_supp_record.rds
#   底稿 supplement_v17.md（与 tag ms-draft-v17-pre 相同，MD5 c6984539…，即改动稿所据的暂存副本）。改动的原文、新文从改动稿 manuscript/v18_input/补充材料改动稿_S1-S30_20261115.md 中照抄
#   （代码块按节取出；行内的「原：`…`」「新：`…`」按节取出）。只用 v18 指令第 4 步表中写明的版本；每处原文断言恰好一次。逐项：
#   S-1 (a)–(d) 与 S-1（补）；S-2 (a)、(d)（U68 一行按 S-20，U71 一行为黄色标记）；S-2 (b) 与 S-15、S-3 与 S-3（补）：英文照录补充 02 所附 v18_U68b英文_S2.8与S7_20261115.md（照录前做该文件末尾的三项核对）；
#   补充 02 另改：S2.8 改动记录的标记换为指向 A14.6 的一句；导读 S11.8a–S11.8i；S11.6 表注 case pools；S2.2 加 u70-r1；A14.0 的句子取自新版 A14 合并稿；
#   S-2 (c) 与（补）至（五补）：待 U71，放 [待定：U71]，英文另拼成 manuscript/_supp_parts/U71_S28_draft.md；S-4（先只读核对冻结代码 v3-real-r1 的参照值为 0 分钟）；S-5、S-5b（措辞按 S-21；
#   9 个比例与 6 个数先从 _supp_parts/U44_results_exact.md 重算）；S-6；S-7 不改（补充 03：S-31 定稿，S11.4 保留 v17 原文，不放标记）；S-8（S2.7 一条；S2.2 加 u68b 四个 tag 与本稿 tag；U71 的 tag 行为黄色标记）；
#   S-10 第 3 版；S-11 版本行；S-12 (a)–(c)（图 S10.2a = v17 图 4，不重画；先核对 v17 图注）；S-13；「S-14 定稿」（数字与 R27e_S14_counts.md 核对）；S-16（S2.8 的钟点与 git、运行日志核对）；
#   S-17 至 S-21；S-22（S2.5 加补扫一句，结果读 output_safe/U72_id_rescan.md）；S-25（名称）；S-26（核对见 output_safe/U72_text.md）；S-27 至 S-29（S2.2 本稿一行；S2.8 加改写记录，照 A14 合并稿 A14.0）；
#   S-28 拼写 pre-specified → prespecified；S-30（S2 中第一处 public code repository 加地址）；S1 的表换为 v18 清单（R/U72_checklists.R）；导读页码
#   核对：v18 与 v17 不同的行，都由上面记录的改动产生（逐行比对：v18 有、v17 没有的行都在改动写出的行中；v17 有、v18 没有的行都在改动改掉的行中）
#   运行：Rscript --vanilla R/U72_supplement.R [--pages]（--pages：导读页码用 Word 量得的 output_safe/U72_docx_pages.txt；否则用 v17 最后量得的页码）
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; OB <- file.path(MS, "_v18_build"); dir.create(OB, showWarnings = FALSE); PAGES <- "--pages" %in% commandArgs(TRUE)
FD <- file.path(MS, "v18_input", "补充材料改动稿_S1-S31_20261115_s03.md"); FA <- file.path(MS, "v18_input", "A14_AI使用记录_合并稿_s04.md")   # 补充 03：改动稿 S1-S31（前 571 行与 S1-S30 相同）；补充 04：A14 合并稿 11-15 23:08 一版（A14.0 与前两版相同）
FU68 <- file.path(MS, "v18_input", "v18_U68b英文_S2.8与S7_20261115.md"); FB2 <- file.path(MS, "v18_input", "给ClaudeCode的指令_v18试组装_补充02_20261115.md")   # 补充 02：U68b 两段英文；本补充（第三、四节的英文）
FU44 <- file.path(MS, "_supp_parts", "U44_results_exact.md"); FS14 <- file.path(MS, "_supp_parts", "R27e_S14_counts.md"); FS1 <- file.path(MS, "_supp_parts", "U72_S1_checklist.md")
FSCAN <- file.path("output_safe", "U72_id_rescan.md")
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v17-pre", "--", "manuscript/supplement_v17.md")) == 0, md5(file.path(MS, "supplement_v17.md")) == "c6984539a82f719eb34a1cc89fd108d5",
  md5(FD) == "74430d7293b3d4a3bf4c1a456a6153c8", md5(FA) == "81745eda3dda2778838f02ab82d1248b", md5(FU68) == "61f5b83a6c7521697a5d50a813114b7e", md5(FB2) == "3bd1048519fafc3f8788cca4215bf02f", md5(FU44) == "ab9e925ba0c6c7d1214b92af1ec3b917", md5(FS14) == "bc4104da664c88417c16a065f9d1e35c",
  file.exists(FS1), file.exists(FSCAN))
C <- rd(file.path(MS, "supplement_v17.md")); C17 <- C; D <- rd(FD)
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
LOG <- data.frame(item = character(), old = character(), new = character(), stringsAsFactors = FALSE)
OLDL <- character(); NEWL <- character()                      # 改动改掉的行与写出的行（逐行比对用）
rec <- function(item, old, new) { LOG[nrow(LOG) + 1, ] <<- list(item, paste(old, collapse = " ／ "), paste(new, collapse = " ／ ")); OLDL <<- c(OLDL, old); NEWL <<- c(NEWL, new) }
rep1 <- function(x, a, b, item) { if (nocc(x, a) != 1) stop("原文不是恰好一次：", item, "：", substr(a, 1, 120)); i <- grep(a, x, fixed = TRUE); o <- x[i]; x[i] <- sub(a, b, x[i], fixed = TRUE); rec(item, o, x[i]); x }
ins <- function(x, after, lines, item) { rec(item, character(), lines); append(x, lines, after = after) }
gsubr <- function(x, a, b, item) { i <- grep(a, x, fixed = TRUE); if (!length(i)) stop("没有找到：", item); o <- x[i]; x[i] <- gsub(a, b, x[i], fixed = TRUE); rec(item, o, x[i])
  NEWL <<- gsub(a, b, NEWL, fixed = TRUE); attr(x, "n") <- nocc(o, a); x }
# 改动稿：按节取出代码块与行内原文、新文
sec <- function(L, h) { a <- one(startsWith(L, h)); lev <- nchar(sub(" .*$", "", L[a])); nx <- which(grepl("^#+ ", L) & seq_along(L) > a & nchar(sub(" .*$", "", L)) <= lev)[1]; c(a, if (is.na(nx)) length(L) else nx - 1) }
blocks <- function(L, s) { f <- which(grepl("^ *```", L) & seq_along(L) >= s[1] & seq_along(L) <= s[2]); stopifnot(length(f) %% 2 == 0)
  lapply(seq(1, length(f), 2), function(j) { ind <- nchar(sub("```.*$", "", L[f[j]])); z <- L[(f[j] + 1):(f[j + 1] - 1)]; ifelse(nzchar(z), substring(z, ind + 1), z) }) }
inl <- function(L, s, tag) { z <- L[s[1]:s[2]]; z <- z[startsWith(trimws(z), paste0("- ", tag, "：`"))]; sub("`$", "", sub(paste0("^ *- ", tag, "：`"), "", z)) }   # 「- 原：`…`」「- 新：`…`」
bq <- function(L, s, lead) { z <- L[s[1]:s[2]]; z <- z[grepl(lead, z, fixed = TRUE)]; stopifnot(length(z) >= 1); z }
git1 <- function(...) system2("git", c(...), stdout = TRUE)
cd <- function(tag) c(git1("rev-parse", "--short", paste0(tag, "^{commit}")), git1("log", "-1", "--format=%cd", "--date=format:%Y-%m-%d", paste0(tag, "^{commit}")))
TODAY <- as.Date("2026-11-15");   # v18 试组装的组装日期（第 1 轮 2026-11-15，tag ms-draft-v18-pre 的日期）；跨过午夜后不随系统日期变，免得版本行与 S2.2「this draft」一行的日期带进没有要求的改动（今晚的最保守做法，写进待决定第 4 版）
 DLONG <- sprintf("%d %s %s", as.integer(format(TODAY, "%d")), month.name[as.integer(format(TODAY, "%m"))], format(TODAY, "%Y"))
CHK <- list()                                                  # 各项核对的结果（写进报告）
# ======================= S-11、S-25：版本行、标题、导读的说明句 =======================
C <- rep1(C, "Supplementary File 1, draft v17 (U69, 7 November 2026).", sprintf("Supplementary Digital Content, draft v18 (U72, %s).", DLONG), "S-11、S-25：第 3 行（版本行；文件名称）")
C <- rep1(C, "# Supplementary Material", "# Supplementary Digital Content", "S-25：文件标题")
C <- rep1(C, "## Guide to the Supplementary Material", "## Guide to the Supplementary Digital Content", "S-25：导读标题")
C <- rep1(C, "Page numbers refer to this file (Supplementary File 1);", "Page numbers refer to this file (Supplementary Digital Content);", "S-25：导读说明句")
C <- rep1(C, "(in the format of this Supplementary Material)", "(in the format of this Supplementary Digital Content)", "S-25：S11.8 参考文献的说明")
# ======================= S1：表换为 v18 清单 =======================
s1a <- one(C == "## S1. STROBE and RECORD checklists"); s1b <- one(C == "## S2. Study history, registration and integrity")
US <- function(z) { z[1] <- sub("exposure was analysed as a continuous measure", "exposure was analyzed as a continuous measure", z[1], fixed = TRUE); z }   # v17 的 S1 说明句用美式拼写（清单脚本写 analysed）
S1v17 <- C[(s1a + 2):(s1b - 2)]; stopifnot(identical(S1v17, US(rd(file.path(MS, "_supp_parts", "U69_S1_checklist.md")))), C[s1a + 1] == "", C[s1b - 1] == "")   # v17 的 S1 = U69 清单的输出（只差这一处拼写）
S1v18 <- US(rd(FS1)); stopifnot(length(S1v18) == length(S1v17), grepl("Locations refer to sections of draft v18", S1v18[1], fixed = TRUE), grepl("exposure was analyzed as", S1v18[1], fixed = TRUE))
C <- c(C[seq_len(s1a + 1)], S1v18, C[(s1b - 1):length(C)]); rec("S1：表换为 v18 清单（R/U72_checklists.R；含 S-12 (b)、S-25 与按 v18-pre 重定的位置）", S1v17[S1v17 != S1v18], S1v18[S1v17 != S1v18])
# ======================= S-1：Box S1 =======================
s <- sec(D, "## S-1　Box S1"); B <- blocks(D, s); stopifnot(length(B) == 2, length(B[[1]]) == 1, length(B[[2]]) == 1)
s1s <- sec(D, "## S-1（补）　Box S1"); SUP1 <- regmatches(D[s1s[1]:s1s[2]], gregexpr("`[^`]+`", D[s1s[1]:s1s[2]])); SUP1 <- gsub("`", "", unlist(SUP1)); stopifnot(length(SUP1) == 2)
s19 <- sec(D, "## S-19　S11.6"); DEF19 <- gsub("`", "", regmatches(D[s19[1]:s19[2]], regexpr("`\\(case pools: [^`]+`", D[s19[1]:s19[2]]))); stopifnot(length(DEF19) == 1)
ROW1 <- sub("(case pools; Supplementary Material S11.6)", DEF19, B[[1]], fixed = TRUE); stopifnot(ROW1 != B[[1]])   # S-19：病例池的定义写在 S11.6 第一次被引用处（Box S1 新的第一行），见 summary
kold <- one(startsWith(C, "| Flagged proportions differ between databases or sites |")); kh <- one(C == "| Observed | What to check first | Evidence in this study |"); stopifnot(C[kh + 1] == "|---|---|---|", kold > kh + 1)
rec("S-1 (a)：「Flagged proportions differ…」一行移到表的第一行并改写（S-19 的定义写在其中）", C[kold], ROW1); C <- C[-kold]; C <- append(C, ROW1, after = kh + 1)
o1b <- inl(D, s, "原"); n1b <- inl(D, s, "新"); stopifnot(length(o1b) == 2, length(n1b) == 2)
N1b <- sub(SUP1[1], SUP1[2], n1b[1], fixed = TRUE); stopifnot(N1b != n1b[1])
C <- rep1(C, o1b[1], N1b, "S-1 (b) 与 S-1（补）：Box S1 第一行（换监护仪…）的证据栏"); C <- rep1(C, o1b[2], n1b[2], "S-1 (c)：「A case is not flagged…」一行的证据栏")
kq <- one(startsWith(C, "\"Flagged\", \"not flagged regardless\" and \"indeterminate\" refer to the processing rules in use")); stopifnot(endsWith(C[kq], "or removing them from the denominator."))
o <- C[kq]; C[kq] <- paste(C[kq], B[[2]]); rec("S-1 (d)：Box S1 表后说明段末尾加两句", o, C[kq])
# ======================= S-2、S-15、S-20、S-14、S-16、S-27–S-29：S2.8 =======================
s2 <- sec(D, "## S-2　S2.8"); o2a <- inl(D, s2, "原"); n2a <- inl(D, s2, "新"); stopifnot(length(o2a) == 1, length(n2a) == 1)
C <- rep1(C, o2a, sub("`（做了 U71 则为 six）", "", n2a), "S-2 (a)：S2.8 首句（five further steps）")
stopifnot(nocc(C, "five further steps") == 1)
s20 <- sec(D, "## S-20　S2.8"); z20 <- gsub("`", "", unlist(regmatches(D[s20[1]:s20[2]], gregexpr("`[^`]+`", D[s20[1]:s20[2]])))); stopifnot(length(z20) == 4)
C <- rep1(C, z20[1], z20[2], "S-20：S2.8 U68 段的核对分母")
# S-14 定稿：数字先与 R27e 的精确数核对
s14 <- sec(D, "# S-14 定稿"); B14 <- blocks(D, s14); stopifnot(length(B14) == 1, length(B14[[1]]) == 1); P14 <- B14[[1]]
R27 <- rd(FS14); cell <- function(r, j) trimws(strsplit(r, "|", fixed = TRUE)[[1]][j + 1]); val <- function(key) { r <- R27[startsWith(R27, paste0("| ", key, " |"))]; stopifnot(length(r) == 1); cell(r, 3) }
V14 <- c(nV = val("[n_V]"), k = val("[k]"), k_gt = val("[k]（备用写法，>15）"), k2 = val("[k2]（备用写法，≥15）"), t = val("[t]"), tP = val("[t_P]"))
stopifnot(identical(unname(V14), c("8", "4", "4", "4", "4", "2")), all(vapply(c("31", "21", "396", "25", "26", "19", "14"), function(v) any(grepl(sprintf("^\\| %s \\| .*\\| 是 \\|$", v), R27)), TRUE)),
  grepl("at most 4 arterial-line cases in a cohort and to 14 and 2 cases of the MOVER and VitalDB case pools", P14, fixed = TRUE), grepl("up to 31, 21 and 8 arterial-line cases", P14, fixed = TRUE),
  grepl("in 396 and 25 arterial-line cases", P14, fixed = TRUE), grepl("in up to 4 cases in a cohort and 26 in a case pool", P14, fixed = TRUE), grepl("up to 4 classifications changed in a cohort and 19 in a case pool (direction not tabulated)", P14, fixed = TRUE),
  startsWith(P14, "Separately from this correction, for one situation,"))
CHK$S14 <- sprintf("「S-14 定稿」的数与 R27e_S14_counts.md 相同：[n_V] %s、[k] %s、[k2] %s、[t] %s、[t_P] %s；31、21、396、25、26、19、14 都标「是」", V14[["nV"]], V14[["k"]], V14[["k2"]], V14[["t"]], V14[["tP"]])
AC14 <- "changed values in Supplementary Material S11 and Supplementary File 2 are marked where they appear."
C <- rep1(C, AC14, paste(AC14, P14), "「S-14 定稿」：S2.8「Correction」段末尾")
# S-16：S2.8 的钟点与 git、运行日志核对（不符才改）
tg <- function(t) git1("log", "-1", "--format=%cd", "--date=format:%H:%M", paste0(t, "^{commit}"))
U44 <- rd(FU44); run1 <- U44[startsWith(U44, "| run1 | 1 | 2026-11-01 ")]; stopifnot(length(run1) == 1); r1s <- substr(cell(run1, 3), 12, 16); r1e <- substr(cell(run1, 4), 12, 16)
T16 <- c(plan = tg("u44-plan-r1"), present = tg("u44-present-r1"), start = r1s, end = r1e)
stopifnot(identical(unname(T16), c("10:49", "14:36", "16:26", "19:25")), nocc(C, "(1 November 2026, 10:49; repository tag u44-plan-r1)") == 1, nocc(C, "committed (14:36; tag u44-present-r1)") == 1, nocc(C, "(started 16:26; completed 19:25)") == 1)
CHK$S16 <- sprintf("S2.8 的钟点与 git、运行日志相同，不改：10:49（tag u44-plan-r1 的提交 %s）、14:36（tag u44-present-r1 %s）、16:26 与 19:25（U44 运行记录：第 1 次运行开始 %s、结束 %s）", T16[1], T16[2], T16[3], T16[4])
# S-2 (b)、S-15：U68b 一段（来源文件不在本机）；S-2 (c)：U71；S-27–S-29：改写记录；S-2 (d)、S-20：表 S2.8a
kl <- one(startsWith(C, "Limits of this check: the file-reading statements at the start of four frozen functions")); stopifnot(C[kl + 1] == "", startsWith(C[kl + 2], "## S3. "))
s2d <- blocks(D, s2); stopifnot(length(s2d) == 2); T28 <- s2d[[2]]; stopifnot(startsWith(T28[1], "**Table S2.8a."))
k68 <- one(startsWith(T28, "| Expected values derived from the written rules (7 November 2026; U68) |")); T28 <- rep1(T28, z20[3], z20[4], "S-20：表 S2.8a 的 U68 一行")
k71 <- one(startsWith(T28, "| [U71 row, if done] |")); o71 <- T28[k71]; T28[k71] <- "| [待定：U71] |  |  |  |"; rec("S-2（补）至（五补）：表 S2.8a 的 U71 一行待 U71，放黄色标记", o71, T28[k71])
A14 <- rd(FA); a0 <- one(A14 == "## A14.0 Role of the first author"); P0 <- A14[a0 + 2]
REV <- regmatches(P0, regexpr("On 12 November 2026 the first author rewrote every section of the text.*?is listed in A14\\.6\\.", P0, perl = TRUE)); stopifnot(length(REV) == 1, nocc(REV, "S2 change record") == 0)   # 新版合并稿 A14.0
# 补充 02 第三节：U68b 两段英文（v18_U68b英文_S2.8与S7_20261115.md，原样照录；名称按 S-25 在全文统一改名时改）；S-15 与 S-3（补）照改动稿插入
U68 <- rd(FU68); BU <- blocks(U68, c(1L, length(U68))); stopifnot(length(BU) == 2, length(BU[[1]]) == 1, length(BU[[2]]) == 1)
P68S7 <- BU[[1]]; P68S28 <- BU[[2]]; stopifnot(startsWith(P68S7, "In each minute, the higher of the valid median"), startsWith(P68S28, "**Hand calculation by the first author (8 November 2026; synthetic data only).**"))
s15 <- sec(D, "## S-15　S2.8"); B15 <- blocks(D, s15); stopifnot(length(B15) == 1, length(B15[[1]]) == 1)
A15 <- "and Supplementary Material S7 now states this case."; stopifnot(nocc(P68S28, A15) == 1); P68S28 <- sub(A15, paste(A15, B15[[1]]), P68S28, fixed = TRUE)
s3b <- sec(D, "## S-3（补）　S7"); B3b <- blocks(D, s3b); stopifnot(length(B3b) == 1, length(B3b[[1]]) == 1, startsWith(B3b[[1]], " (a cuff value equal to the median counts as used;"))
A3b <- "only when it is the value used in its minute"; stopifnot(nocc(P68S7, A3b) == 1); P68S7 <- sub(A3b, paste0(A3b, B3b[[1]]), P68S7, fixed = TRUE)
# 照录前的三项核对（U68b 英文文件末尾）：时间与 tag（S-16）；six、18、17；路径
tgs <- function(t) git1("log", "-1", "--format=%cd", "--date=format:%Y-%m-%dT%H:%M:%S", t, "--")
TU <- c(`u68b-author-r1` = tgs("u68b-author-r1"), `u68b-program-r1` = tgs("u68b-program-r1"), `u68b-r1` = tgs("u68b-r1"))
stopifnot(identical(unname(TU), c("2026-11-08T10:27:22", "2026-11-08T10:30:53", "2026-11-08T10:37:18")), all(vapply(c("10:27:22", "10:30:53", "10:37:18"), function(x) nocc(U68, x) == 1, TRUE)),
  grepl("(8 November 2026; synthetic data only)", P68S28, fixed = TRUE), grepl("(tag u68b-author-r1)", P68S28, fixed = TRUE), grepl("(tag u68b-program-r1)", P68S28, fixed = TRUE))
CMP <- rd(file.path("output_safe", "U68b_comparison.md")); ra <- CMP[startsWith(CMP, "| A 暴露 |")]; stopifnot(length(ra) == 1); ca <- trimws(strsplit(ra, "|", fixed = TRUE)[[1]])[-1]   # 期望值行数、比较行数、相同、不符
stopifnot(identical(ca[2:5], c("18", "18", "17", "1")), grepl("Of the 18 program results compared with Claude's sealed values, 17 agreed.", P68S28, fixed = TRUE))
HR <- rd(file.path(MS, "v4_input", "U68b_作者手算_完成.md")); hk <- which(startsWith(HR, "### ")); stopifnot(length(hk) == 6)                # 作者手算：6 个结果（合成测例，不是病例数据）
hcase <- vapply(hk, function(i) sub("^## ", "", HR[max(which(startsWith(HR[seq_len(i)], "## K")))]), "")
hkey <- paste0("A|", hcase, "|", c("ENG", "SPEC", "ENG", "SPEC", "SPEC", "F_hi_5_med0")); stopifnot(identical(hcase, c("K01", "K01", "K02", "K02", "K03", "K03")), grepl("全分辨率", HR[hk[5]]), grepl("五分钟中位数", HR[hk[6]]))
hval <- t(vapply(seq_along(hk), function(j) { e <- if (j < 6) hk[j + 1] - 1 else length(HR); l <- HR[hk[j]:e]; l <- l[startsWith(l, "H = ")]; stopifnot(length(l) == 1); s <- strsplit(sub("。.*$", "", l), "，")[[1]]
  lastn <- function(p) { z <- s[startsWith(s, p)]; stopifnot(length(z) == 1); as.numeric(tail(regmatches(z, gregexpr("[0-9]+", z))[[1]], 1)) }; c(H = lastn("H = "), NH = lastn("NH = "), U = lastn("U = ")) }, c(H = 0, NH = 0, U = 0)))
pval <- t(vapply(hkey, function(k) { r <- CMP[startsWith(CMP, paste0("| ", k, " |"))]; stopifnot(length(r) == 1); x <- trimws(strsplit(r, "|", fixed = TRUE)[[1]]); p <- x[startsWith(x, "art_line=")]; stopifnot(length(p) == 1, "相同" %in% x)   # 键中含「|」，程序值一格以 art_line= 开头
  kv <- trimws(strsplit(p, ";", fixed = TRUE)[[1]]); g <- function(n) { v <- kv[startsWith(kv, paste0(n, "="))]; stopifnot(length(v) == 1); as.numeric(sub("^[^=]*=", "", v)) }   # 按「键=值」取（H_min 不能用正则取：NH_min 中也有 H_min）
  c(H = g("H_min"), NH = g("NH_min"), U = g("U_min")) }, c(H = 0, NH = 0, U = 0)))
stopifnot(all(hval == pval), grepl("All six hand-calculated results agreed with the program output.", P68S28, fixed = TRUE))
RD72 <- file.path(dirname(normalizePath(".", winslash = "/")), "ioh-indicator-computation"); stopifnot(file.exists(file.path(RD72, "protocol", "U68b_plan.md")), md5(file.path(RD72, "protocol", "U68b_plan.md")) == md5(file.path("protocol", "U68b_plan.md")))
CHK$U68b <- sprintf("U68b 两段英文照录前的核对：tag 时间与 git 相同（u68b-author-r1 %s、u68b-program-r1 %s、u68b-r1 %s；段中日期 8 November 2026）；18 与 17 与 output_safe/U68b_comparison.md（比较 18 行、相同 17 行、不符 1 行）相同；six：作者手算记录中的 6 个结果（%s）的 H、NH、U 与程序值逐个相同，不符的 K02 F_hi_5_med0 作者没有算；protocol/U68b_plan.md 在干净代码仓库中（与开发仓库逐字节相同）",
  sub("^.*T", "", TU[1]), sub("^.*T", "", TU[2]), sub("^.*T", "", TU[3]), paste(hkey, collapse = "、"))
B2X <- rd(FB2); A146 <- blocks(B2X, sec(B2X, "## 三、黄色标记")); stopifnot(length(A146) == 1, length(A146[[1]]) == 1, A146[[1]] == "Each change that Claude made to the first author's text is listed in Supplementary File 2, A14.6.")
NEW28 <- c("", P68S28, "", "[待定：U71]", "", paste("**Revision of the manuscript text by the first author (12 to 14 November 2026).**", REV), "", A146[[1]], "", T28)
C <- ins(C, kl, NEW28, "S2.8 末尾：U68b 一段（补充 02 所附英文第 2 段，接 S-15）；U71 黄色标记；改写记录（S-27 至 S-29，照新版 A14 合并稿 A14.0）与补充 02 第三节的一句（指向 A14.6）；表 S2.8a（S-2 (d)，U68 一行按 S-20）")
# U71 的英文另存（S-2（补）至（五补），留给最终版）
U71P <- c("# U71：S2.8 的 U71 段与表 S2.8a 的 U71 一行（改动稿 S-2 (c) 与（补）至（五补）的英文，按顺序拼接；R/U72_supplement.R 自动生成，未放进 v18 试组装）", "")
for (h in c("## S-2　S2.8", "## S-2（补）　S2.8", "## S-2（再补）　S2.8", "## S-2（三补）　S2.8", "## S-2（四补）　S2.8", "## S-2（五补）　S2.8")) { ss <- sec(D, h); U71P <- c(U71P, paste0("## ", sub("^## ", "", D[ss[1]])), "", D[(ss[1] + 1):ss[2]], "") }
writeLines(U71P, file.path(MS, "_supp_parts", "U71_S28_draft.md"), useBytes = TRUE)
# ======================= S-8、S-26、S-19、S-30：S2.7 与 S2.2 =======================
s8 <- sec(D, "## S-8　S2.7"); B8 <- blocks(D, s8); stopifnot(length(B8) == 1, length(B8[[1]]) == 1)
ku68 <- one(startsWith(C, "- U68 (method check after all results were known; synthetic data only;")); stopifnot(C[ku68 + 1] == "", startsWith(C[ku68 + 2], "### S2.8 "))
C <- ins(C, ku68, B8[[1]], "S-8：S2.7「After registration」末尾加 R27 一条")
s26 <- sec(D, "## S-26　图 3F"); B26 <- blocks(D, s26); stopifnot(length(B26) == 1, length(B26[[1]]) == 1); SEC26 <- B26[[1]]
q26 <- gsub("\"", "", regmatches(D[s26[1]:s26[2]], gregexpr("\"[^\"]+\"", D[s26[1]:s26[2]]))[[grep("S2.7 的 D-U29-4", D[s26[1]:s26[2]])]]); stopifnot(length(q26) == 2)
C <- rep1(C, q26[1], q26[2], "S-26：S2.7 的 D-U29-4")
C <- rep1(C, "the database-wide pass rates were re-estimated", "the case-pool pass rates were re-estimated", "S-19：S2.7 的 U41 一条")   # 「the database-wide pass rates」之后的原文
C <- rep1(C, "were added to the draft of the public code repository.", "were added to the draft of the public code repository (https://github.com/DocDu-1101/ioh-indicator-computation).", "S-30：S2 中第一处 public code repository 加地址")
stopifnot(min(grep("public code repository", C, fixed = TRUE)[grep("public code repository", C, fixed = TRUE) > one(startsWith(C, "## S2. "))]) == grep("ioh-indicator-computation", C, fixed = TRUE))
C <- rep1(C, "| `u41b-cluster-r1` | 0c9821a | 2026-10-28 | Post hoc U41 B: patient-level cluster bootstrap of the database-wide pass rates (U35) |",
  "| `u41b-cluster-r1` | 0c9821a | 2026-10-28 | Post hoc U41 B: patient-level cluster bootstrap of the case-pool pass rates (U35) |", "S-19：S2.2 中 u41b-cluster-r1 的说明")
C <- rep1(C, "this draft is `ms-draft-v17-pre`.", "this draft is `ms-draft-v18-pre`.", "S2.2：本稿一句")
TGS <- c("ms-draft-v17-pre", "u68b-plan-r1", "u68b-author-r1", "u68b-program-r1", "u68b-r1", "u70-r1"); CD <- lapply(setNames(TGS, TGS), cd)
stopifnot(identical(vapply(CD, `[`, "", 1), c(`ms-draft-v17-pre` = "d05cbb8", `u68b-plan-r1` = "67571f8", `u68b-author-r1` = "87b0b70", `u68b-program-r1` = "ed405e3", `u68b-r1` = "4ea7c4b", `u70-r1` = "7f10829")), all(vapply(CD, `[`, "", 2) == "2026-11-08"))
# 补充 02 第四节 4：S2.2 加 u70-r1（说明取自该 tag 的提交说明，英译；按提交时间排在 u68b-plan-r1 10:00:19 与 u68b-author-r1 10:27:22 之间，u70-r1 为 10:04:04）
M70 <- git1("log", "-1", "--format=%s", "u70-r1", "--"); stopifnot(startsWith(M70, "U70：由 Claude 做出的决定，作者事后复核表 v3（中文与英文）：第 1–75 行与 v2（U52）逐行相同；第 76–108 行为 2026-11-04 至本轮"), grepl("只汇编，不评价", M70, fixed = TRUE))
tt <- vapply(c("u68b-plan-r1", "u70-r1", "u68b-author-r1"), tgs, ""); stopifnot(!is.unsorted(tt))
ROW70 <- sprintf("| `u70-r1` | %s | %s | Decisions made by Claude: review table v3 for the authors' post hoc review (Chinese and English; rows 1–75 as in v2, rows 76–108 added for 4 to 8 November 2026; compiled only, without evaluation; Supplementary File 2, A11) |", CD[["u70-r1"]][1], CD[["u70-r1"]][2])
k17 <- one(C == "| `ms-draft-v17-pre` | this draft | 2026-11-07 | Draft v17 (this draft) |"); old17 <- C[k17]
ROWS <- c(sprintf("| `ms-draft-v17-pre` | %s | %s | Draft v17 |", CD[[1]][1], CD[[1]][2]),
  sprintf("| `u68b-plan-r1` | %s | %s | Hand calculation by the first author (method check, synthetic data only): plan committed before the code was written (protocol/U68b_plan.md) |", CD[[2]][1], CD[[2]][2]),
  ROW70,
  sprintf("| `u68b-author-r1` | %s | %s | Hand calculation: the first author's record committed before the program ran |", CD[[3]][1], CD[[3]][2]),
  sprintf("| `u68b-program-r1` | %s | %s | Hand calculation: program results committed before the sealed expected values were opened |", CD[[4]][1], CD[[4]][2]),
  sprintf("| `u68b-r1` | %s | %s | Hand calculation: comparison completed (Supplementary Material S2.8) |", CD[[5]][1], CD[[5]][2]),
  "| [待定：U71] |  |  |  |",
  sprintf("| `ms-draft-v18-pre` | this draft | %s | Draft v18 (this draft): main text rewritten by the first author and checked and corrected by Claude (Supplementary Material S2.8) |", format(TODAY, "%Y-%m-%d")))
C <- c(C[seq_len(k17 - 1)], ROWS, C[(k17 + 1):length(C)]); rec("S-8、S-27：S2.2 表末（v17 一行填提交号；加 u68b 四个 tag；U71 的 tag 待 U71，黄色标记；本稿一行）", old17, ROWS)
# ======================= S-10 第 3 版、S-22：S2.5 =======================
s10 <- sec(D, "## S-10（第 3 版，定稿"); B10 <- blocks(D, s10); stopifnot(length(B10) == 1, length(B10[[1]]) == 1)
SC <- rd(FSCAN); sres <- SC[startsWith(SC, "结论：")]; stopifnot(length(sres) == 1, sres == "结论：所有对象都没有命中。")
sdate <- sub("^.*扫描时间：([0-9]{4}-[0-9]{2}-[0-9]{2}).*$", "\\1", SC[grepl("扫描时间：", SC)][1]); stopifnot(grepl("^2026-11-[0-9]{2}$", sdate))
SDL <- sprintf("%d %s %s", as.integer(substr(sdate, 9, 10)), month.name[as.integer(substr(sdate, 6, 7))], substr(sdate, 1, 4))
S22 <- sprintf("Searches by the same method on 4 November 2026 and on %s covered the session records and the files given to cloud tools or written for this manuscript after the previous search, up to the files of draft v18, and also found no match (Supplementary File 2, A9 and A14.4).", SDL)
AI5 <- "This search cannot show that no other row-level values (such as blood-pressure readings or dates) were displayed, and it did not cover images."
C <- rep1(C, AI5, paste(S22, AI5, B10[[1]]), "S-22、S-10 第 3 版：S2.5 加补扫一句（扫描结果读自 output_safe/U72_id_rescan.md）与数据使用协议一段")
# ======================= S-3、S-18、S-26：S7 =======================
k557 <- one(startsWith(C, "| Five-minute medians (processing experiment) |")); A3 <- "rounded down to the minute on the specification side."
stopifnot(nocc(C[k557], paste0(A3, " (Source:")) == 1)
stopifnot(!grepl("|", P68S7, fixed = TRUE))
o <- C[k557]; C[k557] <- sub(paste0(A3, " (Source:"), paste0(A3, " ", P68S7, " (Source:"), C[k557], fixed = TRUE)
rec("S-3、S-3（补）：S7 五分钟中位数一行（补充 02 所附 U68b 英文第 1 段；S-3（补）的括号插在 only when it is the value used in its minute 之后）", o, C[k557])
s18 <- sec(D, "## S-18　S7"); B18 <- blocks(D, s18); stopifnot(length(B18) == 1, length(B18[[1]]) == 1)
A18 <- "and 6.3% under a model that assumes a flat distribution of differences near zero)"; C <- rep1(C, paste0(A18, ". |"), paste0(A18, B18[[1]], ". |"), "S-18：S7 VitalDB 袖带合并的估计")
PRI26 <- "Of 1,363 VitalDB cases, 1,326 were included in the adjusted analysis. Thirteen lacked ASA class, and 24 others lacked chronic kidney disease or anemia data required by the complete-case filter. The latter two variables were not included in the regression model."
stopifnot(1363 - 1326 == 13 + 24, nocc(C, "The 37 excluded cases lacked ASA class (13), chronic kidney disease (35) or anemia (31) (a case can lack several).") == 1,
  grepl("^Of 745 VitalDB arterial-line cases, 725 were included in the adjusted analysis. Seven lacked ASA class, and 13 others", SEC26), 745 - 725 == 7 + 13,
  nocc(C, "738 were complete on the Module A covariates of plan v1.1 (ASA class missing in 7)") == 1, nocc(C, "a further 13 lacked chronic kidney disease or anemia, leaving 725") == 1)
TR <- rd(file.path("output_safe", "U72_text.md")); stopifnot(any(grepl("R18-2：S-26 的核对成立", TR, fixed = TRUE)))
C <- rep1(C, "(a case can lack several). (Source: public code repository: `U12_lib.R:58`) |", paste0("(a case can lack several). ", PRI26, " (Source: public code repository: `U12_lib.R:58`) |"), "S-26：S7「Analysis numbers: all patients」VitalDB 一格（主要对比，照 S-26 的写法）")
C <- rep1(C, "leaving 725 for the secondary contrast (deviation D-U29-4). (Source: protocol v3.0 §2, §6; public code repository: `U12_lib.R:58`) |",
  paste0("leaving 725 for the secondary contrast (deviation D-U29-4). ", SEC26, " (Source: protocol v3.0 §2 and §6 (registration copy, pages 4 and 16); public code repository: `U12_lib.R:58`) |"), "S-26：S7「Analysis numbers: arterial-line cases」VitalDB 一格与出处")
C <- rep1(C, "VitalDB standardized risks and odds ratios use complete cases (1,326 patients in the primary contrast and 725 in the secondary contrast).",
  paste("VitalDB standardized risks and odds ratios use complete cases (1,326 patients in the primary contrast and 725 in the secondary contrast).", PRI26, SEC26), "S-26：S12 的表注（S12.0 的说明段）")
# ======================= S-12：S10.2 图 S10.2a =======================
s12 <- sec(D, "## S-12　图 4"); B12 <- blocks(D, s12); stopifnot(length(B12) == 1, length(B12[[1]]) == 1); LEG <- B12[[1]]
L17 <- rd(file.path(MS, "manuscript_v17.md")); F4 <- L17[startsWith(L17, "**Figure 4.** ")]; stopifnot(length(F4) == 1, system2("git", c("diff", "--quiet", "ms-draft-v17-pre", "--", "manuscript/manuscript_v17.md")) == 0)
F4x <- sub("^\\*\\*Figure 4\\.\\*\\* Q3: associations in the confirmation cohort, with discovery-cohort references\\.", "**Figure S10.2a.** Q3: associations in the confirmation cohort, with discovery-cohort references (Figure 4 of draft v17, moved here in draft v18; unchanged).", F4)
F4x <- sub("Ratios of confirmation to discovery ORs are in Supplementary Material S10.$", "Ratios of confirmation to discovery ORs are in Supplementary Material S10.5.", F4x); stopifnot(identical(F4x, LEG))   # v17 图注只差三处
CHK$S12 <- "图 S10.2a 的图注与 v17 图 4 的图注只差三处（图号；括号中的出处；末句 S10 → S10.5）"
FIG4 <- file.path(MS, "figures_v10", "Figure4.png"); stopifnot(md5(FIG4) == "138c29c62ee57c94270172ead5093ed0")
ko4 <- one(startsWith(C, "| O4 | 1.06 (1.00–1.12) | 0.065 | — | 0.97 (0.90–1.06) | Compatible |")); stopifnot(C[ko4 + 1] == "", startsWith(C[ko4 + 2], "When CH3b is skipped,"))
C <- ins(C, ko4 + 1, c(LEG, "", "![](../manuscript/figures_v10/Figure4.png){width=6.3in}", ""), "S-12 (a)：S10.2 第二张表之后插入图 S10.2a（v17 的图 4，不重画）与图注")
# ======================= S-4：S10.3 =======================
s4 <- sec(D, "## S-4　S10.3"); B4 <- blocks(D, s4); stopifnot(length(B4) == 1, length(B4[[1]]) == 1)
LC <- system2("git", c("show", "v3-real-r1:R/U28_lib_c1.R"), stdout = TRUE); k183 <- grep("b0 <- Hmisc::rcspline.eval(c(0, 15, 30, 60), knots = KNOTS, inclx = TRUE); orx <- function(m) exp(sum((b0[m, ] - b0[1, ]) * bb))", LC, fixed = TRUE)
stopifnot(length(k183) == 1, k183 == 183, grepl("or15 = orx(2), or30 = orx(3), or60 = orx(4)", LC[184], fixed = TRUE))   # 参照：b0 的第 1 行 = 0 分钟
pw <- sprintf("%.2f", 1.12^c(1.5, 3, 6)); stopifnot(identical(pw, c("1.19", "1.40", "1.97")), grepl("corresponds to 1.19, 1.40 and 1.97 at the same points", B4[[1]], fixed = TRUE), grepl("against 0 minutes", B4[[1]], fixed = TRUE))
CHK$S4 <- sprintf("冻结代码 v3-real-r1 的 R/U28_lib_c1.R 第 183–184 行：样条在 0、15、30、60 分钟取值，OR = exp((b0[m] − b0[1]) · β)，参照为 0 分钟（成立）；1.12^1.5、1.12^3、1.12^6 = %s", paste(pw, collapse = "、"))
ks <- one(C == "**Secondary analysis 2 (spline; knots at 1, 15 and 73.9 minutes)**:"); ke <- ks + 1L + which(C[(ks + 2):length(C)] == "")[1]; stopifnot(startsWith(C[ke - 1], "| O4 | core | Yes | 0.033 |"), C[ke] == "")
C <- ins(C, ke, c(B4[[1]], ""), "S-4：S10.3 样条表后加一句")
# ======================= S-7：S11.4（不改，放标记） =======================
k114 <- one(startsWith(C, "Source: reference 20 of the main text, the most recent public specification of BP-03 that needs no sign-in")); stopifnot(endsWith(C[k114], "does not represent MPOG's current measure."))
# 补充 03 第三节（改动稿 S-31）：S11.4 首段、末句与表后脚注都保留 v17 原文，不放 [待定：S-7]；S-7 其余各版都不用（核对在全文改名之后，见「核对」一节）
# ======================= S-19、S-13：S11.6 =======================
C <- rep1(C, "### S11.6 Database-wide pass rates by implementation (post hoc)", "### S11.6 Pass rates in the case pools by implementation (post hoc)", "S-19：S11.6 标题")
C <- rep1(C, "**Database-wide BP-03 pass rates by implementation (U35, post hoc; exposure data only).**", "**Case-pool BP-03 pass rates by implementation (U35, post hoc; exposure data only).**", "S-19：S11.6 粗体标题")
C <- rep1(C, "**Table B (MOVER). Database-wide BP-03 pass rate", "**Table B (MOVER). Case-pool BP-03 pass rate", "S-19：表 B（MOVER）标题")
C <- rep1(C, "**Table B (VitalDB). Database-wide BP-03 pass rate", "**Table B (VitalDB). Case-pool BP-03 pass rate", "S-19：表 B（VitalDB）标题")
C <- rep1(C, "in the 49,956 adult anesthetics in MOVER", "in the 49,956 eligible adult anesthetics in MOVER", "S-19：图 S11.6a 图注")
n19 <- gsub("^`|`$", "", regmatches(D[s19[1]:s19[2]], regexpr("`nor are these [^`]+`", D[s19[1]:s19[2]]))); stopifnot(length(n19) == 1)
C <- rep1(C, "It does not evaluate the quality of care of any institution;", paste("It does not evaluate the quality of care of any institution;", n19), "S-19：S11.6 表注加一句")
s4b <- sec(B2X, "## 四、你先定了的做法"); Z4 <- gsub("`", "", unlist(regmatches(B2X[s4b[1]:s4b[2]], gregexpr("`[^`]+`", B2X[s4b[1]:s4b[2]]))))   # 补充 02 第四节的英文
stopifnot(all(c("S11.8 (Tables S11.8a–S11.8i)", "Results refer to the databases (database-wide), not to a hospital.", "Results refer to the case pools, not to a hospital.", "u70-r1") %in% Z4))
C <- rep1(C, "Results refer to the databases (database-wide), not to a hospital.", "Results refer to the case pools, not to a hospital.", "补充 02 第四节 3：S11.6 表注的 database-wide 改为 case pools")
s13 <- sec(D, "## S-13　S11.6"); B13 <- blocks(D, s13); stopifnot(length(B13) == 1, length(B13[[1]]) == 1)
kc <- one(startsWith(C, "**Table C. MOVER minus VitalDB, by implementation")); stopifnot(C[kc - 1] == "")
C <- ins(C, kc - 1L, c(B13[[1]], ""), "S-13：S11.6 表 C 之前加计分档一段")
# ======================= S-5、S-5b、S-21：S11.8 =======================
C <- rep1(C, "*Note.* Tables S11.8a to S11.8h are taken", "*Note.* Tables S11.8a to S11.8i are taken", "S-5 (a)：S11.8 的说明（第一处）")
C <- rep1(C, "Tables S11.8a to S11.8h follow.", "Tables S11.8a to S11.8i follow.", "S-5 (a)：S11.8（第二处）")
s5 <- sec(D, "## S-5　S11.8"); B5 <- blocks(D, s5); stopifnot(length(B5) == 1); T5 <- B5[[1]]
s5b <- sec(D, "## S-5b　表 S11.8i"); B5b <- blocks(D, s5b); stopifnot(length(B5b) == 1, length(B5b[[1]]) == 1)
s21 <- sec(D, "## S-21　「after peer review」"); z21 <- gsub("`", "", unlist(regmatches(D[s21[1]:s21[2]], gregexpr("`[^`]+`", D[s21[1]:s21[2]])))); stopifnot(length(z21) >= 4)
T5 <- vapply(T5, function(z) sub(z21[1], z21[2], sub(z21[3], z21[4], z, fixed = TRUE), fixed = TRUE), "", USE.NAMES = FALSE)
kn5 <- one(startsWith(T5, "*Each row gives the mean proportion")); A5b <- "These shares describe arterial reference records under transplanted cuff recording times;"
stopifnot(nocc(T5[kn5], A5b) == 1, nocc(T5, "after peer review") == 0, nocc(T5, "(post hoc; added during pre-submission review)") == 1, nocc(T5, "computed during pre-submission review from these rows") == 1)
T5[kn5] <- sub(A5b, paste(B5b[[1]], A5b), T5[kn5], fixed = TRUE)    # S-5b：插在「…and they do not extend to cuff-monitored cases.」一句（以 These shares describe 开头）之前
# 9 个比例与 6 个数：从 U44 精确数版重算
rowv <- function(pat) { r <- U44[startsWith(U44, pat)]; stopifnot(length(r) >= 1); r }
blk <- function(h1, h2) { a <- one(startsWith(U44, h1)); b <- one(startsWith(U44, h2)); U44[a:b] }
COH <- list(C = blk("### 确认队列（合格", "### 发现队列（合格"), R0 = blk("### 发现队列（合格", "### VitalDB（合格"), V = blk("### VitalDB（合格", "## 5. "))   # 第 4 节「全部场景总表」
get <- function(B, lim, cls) { r <- B[startsWith(B, sprintf("| **S2 移植真实袖带时间模式（主要场景）** | %s | %s |", lim, cls))]; stopifnot(length(r) == 1); x <- trimws(strsplit(r, "|", fixed = TRUE)[[1]])[5:8]; as.numeric(sub("%", "", x)) }
G15 <- blk("### 10.1 ≥15", "### 10.2 S2 平移"); getg <- function(coh, cls) { r <- G15[startsWith(G15, sprintf("| %s | 5 分钟 | %s |", coh, cls))]; stopifnot(length(r) == 1); x <- trimws(strsplit(r, "|", fixed = TRUE)[[1]])[5:8]; as.numeric(sub("%", "", x)) }
shr <- function(f, u) 100 * f[1] * f[4] / (f[1] * f[4] + u[1] * u[4])
S9 <- c(vapply(COH, function(B) shr(get(B, "5 分钟", "标记"), get(B, "5 分钟", "未标记")), 0), vapply(COH, function(B) shr(get(B, "15 分钟", "标记"), get(B, "15 分钟", "未标记")), 0),
  mapply(function(n) shr(getg(n, "标记（≥15）"), getg(n, "未标记")), c("确认队列", "发现队列", "VitalDB")))
S6a <- vapply(COH, function(B) { f <- get(B, "5 分钟", "标记"); 100 * f[4] / (f[4] + f[3]) }, 0)
S6b <- vapply(COH, function(B) { f <- get(B, "5 分钟", "标记"); u <- get(B, "5 分钟", "未标记"); 100 * f[1] * f[3] / (f[1] * f[3] + u[1] * u[3]) }, 0)
s9 <- sprintf("%.1f%%", S9); s6a <- sprintf("%.1f%%", S6a); s6b <- sprintf("%.2f%%", S6b)
note5 <- T5[kn5]; stopifnot(grepl(sprintf("with the 5-minute limit, %s, %s and %s in the confirmation, discovery and VitalDB cohorts; with the 15-minute limit, %s, %s and %s; under the ≥15-minute rule with the 5-minute limit (Table S11.8g), %s, %s and %s.", s9[1], s9[2], s9[3], s9[4], s9[5], s9[6], s9[7], s9[8], s9[9]), note5, fixed = TRUE),
  grepl(sprintf("%s, %s and %s were indeterminate rather than not flagged regardless (5-minute limit); conversely, %s, %s and %s of replicates", s6a[1], s6a[2], s6a[3], s6b[1], s6b[2], s6b[3]), note5, fixed = TRUE))
# 表中各行与 U44 精确数版相同
TR5 <- T5[startsWith(T5, "| Confirmation cohort |") | startsWith(T5, "| Discovery cohort |") | startsWith(T5, "| VitalDB |")]; stopifnot(length(TR5) == 12)
nm <- c("Confirmation cohort" = "C", "Discovery cohort" = "R0", "VitalDB" = "V"); cl <- c(Flagged = "标记", Unflagged = "未标记")
okr <- vapply(TR5, function(r) { x <- trimws(strsplit(r, "|", fixed = TRUE)[[1]])[-1]; f <- get(COH[[nm[[x[1]]]]], sub(" min$", " 分钟", x[2]), cl[[x[3]]]); identical(c(as.numeric(x[4]), as.numeric(sub("%", "", x[5:7]))), f) }, TRUE)
stopifnot(all(okr))
CHK$S5 <- sprintf("表 S11.8i 的 12 行与 U44 精确数版相同；9 个比例重算为 %s，与表注相同；S-5b 的 6 个数重算为 %s 与 %s，与插入句相同", paste(s9, collapse = "、"), paste(s6a, collapse = "、"), paste(s6b, collapse = "、"))
kr <- one(startsWith(C, "**References for S11.8 (in the format of this Supplementary Digital Content):**")); stopifnot(C[kr - 1] == "")
C <- ins(C, kr - 1L, c(T5, ""), "S-5、S-5b、S-21：S11.8 表 S11.8h 之后加表 S11.8i 与表注")
# ======================= S-17：S11.9 =======================
s17 <- sec(D, "## S-17　S11.9"); z17 <- inl(D, s17, "原"); w17 <- inl(D, s17, "新"); stopifnot(length(z17) == 1, length(w17) == 1)
C <- rep1(C, z17, w17, "S-17：S11.9 VitalDB 规格时间窗的括号")
# ======================= S-6：S12.1 =======================
s6 <- sec(D, "## S-6　S12.1"); o6 <- inl(D, s6, "原"); n6 <- inl(D, s6, "新"); stopifnot(length(o6) == 1, length(n6) == 1)
a6 <- gsub("`", "", regmatches(D[s6[1]:s6[2]], regexpr("`A group's standardized risk[^`]+`", D[s6[1]:s6[2]]))); stopifnot(length(a6) == 1)
C <- rep1(C, o6, n6, "S-6：S12.1 的 covariate-standardized")
k6 <- one(startsWith(C, n6)); stopifnot(endsWith(C[k6], "but not sampling variation in the covariate distribution."))
o <- C[k6]; C[k6] <- paste(C[k6], a6); rec("S-6：同段末加一句", o, C[k6])
# ======================= 导读：页码模板（由 v17 的导读与 v17 最后量得的页码还原），S-12 (c)、S-19 =======================
q0 <- one(C == "## Guide to the Supplementary Digital Content"); q1 <- one(C == "## S1. STROBE and RECORD checklists"); stopifnot(C[q1 - 1] == "")
GO <- C[q0:(q1 - 2)]
P17 <- read.delim(file.path("output_safe", "U69_docx_pages.txt"), header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE)
stopifnot(identical(P17$t, rd(file.path(MS, "_v17_build", "U69_guide_targets.txt"))), !anyDuplicated(P17$p), identical(rd(file.path(MS, "_v17_build", "U69_pages_final_pass.txt")), "4"),
  identical(read.delim(file.path(MS, "_v17_build", "U69_docx_pages_used_pass4.txt"), header = FALSE, sep = "\t", quote = "", encoding = "UTF-8", stringsAsFactors = FALSE)$V2, P17$p))
GT <- GO; m <- gregexpr("p\\. [0-9]+", GT); regmatches(GT, m) <- lapply(regmatches(GT, m), function(v) { n <- as.integer(sub("p. ", "", v, fixed = TRUE)); k <- match(n, P17$p); stopifnot(!anyNA(k)); sprintf("{p:%s}", P17$t[k]) })
T17 <- unique(sub("^\\{p:(.*)\\}$", "\\1", unlist(regmatches(GT, gregexpr("\\{p:[^}]+\\}", GT))))); stopifnot(setequal(T17, P17$t))
RN <- c("S11.6 Database-wide pass rates by implementation" = "S11.6 Pass rates in the case pools by implementation")
GT <- gsub("{p:S11.6 Database-wide pass rates by implementation}", "{p:S11.6 Pass rates in the case pools by implementation}", GT, fixed = TRUE)
g1 <- function(a, b) { k <- grep(a, GT, fixed = TRUE); stopifnot(length(k) == 1); GT[k] <<- sub(a, b, GT[k], fixed = TRUE) }
g1("| Confirmatory hypotheses: results and sensitivity analyses | S10.2 (CH1–CH3b and O4);", "| Confirmatory hypotheses: results and sensitivity analyses | S10.2 (CH1–CH3b and O4; Figure S10.2a);")   # S-12 (c)
g1("| Database-wide extension |", "| Case-pool extension |")                                                                                                                # S-19
g1("S11.8 (Tables S11.8a–S11.8h)", "S11.8 (Tables S11.8a–S11.8i)")                                                                                                       # 补充 02 第四节 3
tgv <- unique(sub("^\\{p:(.*)\\}$", "\\1", unlist(regmatches(GT, gregexpr("\\{p:[^}]+\\}", GT))))); writeLines(tgv, file.path(OB, "U72_guide_targets.txt"), useBytes = TRUE)
PF <- if (PAGES) file.path("output_safe", "U72_docx_pages.txt") else file.path("output_safe", "U69_docx_pages.txt")
P <- read.delim(PF, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE); pg <- setNames(as.character(P$p), P$t)
if (!PAGES) names(pg)[names(pg) %in% names(RN)] <- RN[names(pg)[names(pg) %in% names(RN)]]                                                         # 第 1 遍：v17 的页码，目标改名
GN <- GT; for (t in tgv) { stopifnot(grepl("^[0-9]+$", pg[[t]])); GN <- gsub(paste0("{p:", t, "}"), paste0("p. ", pg[[t]]), GN, fixed = TRUE) }
writeLines(sprintf("%s\t%s", tgv, unname(pg[tgv])), file.path(OB, "U72_docx_pages_used.txt"), useBytes = TRUE)
C <- c(C[seq_len(q0 - 1)], GN, C[(q0 + length(GO)):length(C)]); stopifnot(C[q0 + length(GN)] == "", C[q0 + length(GN) + 1] == "## S1. STROBE and RECORD checklists")
dg <- which(GO != GN); if (length(dg)) rec("导读（S-12 (c)、S-19 与页码）", GO[dg], GN[dg])
# ======================= 全文：S-25 名称、S-28 拼写 =======================
C <- gsubr(C, "Supplementary Material S", "Supplement S", "S-25：Supplementary Material S… → Supplement S…（全文）"); n25 <- attr(C, "n"); attr(C, "n") <- NULL
C <- gsubr(C, "pre-specified", "prespecified", "S-28：pre-specified → prespecified（全文，只改拼写）"); n28 <- attr(C, "n"); attr(C, "n") <- NULL
CHK$S25 <- sprintf("S-25：Supplementary Material S… → Supplement S… %d 处（含改动稿新文中的）；标题、导读标题与说明句、S11.8 参考文献说明中的 Supplementary Material / Supplementary File 1 改为 Supplementary Digital Content；Supplementary File 2 照旧（正文的叫法）；自称 appendix 的地方：没有（7 处 appendix 都指登记文件或 MPOG 文件的附录）", n25)
CHK$S28 <- sprintf("S-28：pre-specified → prespecified %d 处", n28)
# ======================= 核对 =======================
stopifnot(!any(grepl("Supplementary Material", C, fixed = TRUE)), !any(grepl("pre-specified", C, fixed = TRUE)), !any(grepl("Supplementary File 1", C[-grep("received only the main text", C, fixed = TRUE)], fixed = TRUE)),
  sum(grepl("^## S[0-9]+[.] ", C)) == 12, !any(grepl("Database-wide", C, fixed = TRUE)), nocc(C, "Figure S10.2a") >= 3, nocc(C, "S11.8a to S11.8i") == 2,
  !any(grepl("database-wide", C, ignore.case = TRUE)), nocc(C, "S11.8a–S11.8h") == 0, nocc(C, "S11.8 (Tables S11.8a–S11.8i)") == 1, nocc(C, "[待定：U68b") == 0, nocc(C, "[待定：S-3") == 0, nocc(C, "[待定：S2 改动记录") == 0,
  nocc(C, "[待定：U71]") == 3, nocc(C, "[待定：S-7]") == 0, nocc(C, "`u70-r1`") == 1, nocc(C, "listed in the S2 change record") == 0)   # 补充 02 第三、四节；补充 03：[待定：S-7] 删去
# 补充 03 第三节 3：S11.4 的三处（首段、末句、表后脚注）与 v17 原文逐字相同；S11.4 与 v17 只差全文的改名（S-25、S-28）；与 tag ms-draft-v18-pre 中的 v18-pre 只差删去的标记；被取代的 S-7 各版新文都不在
s114 <- function(x) { a <- one(startsWith(x, "### S11.4 ")); b <- one(startsWith(x, "### S11.5 ")); x[a:(b - 1)] }
X17 <- s114(C17); X18 <- s114(C); RP2 <- system2("git", c("show", "ms-draft-v18-pre:manuscript/supplement_v18pre.md"), stdout = TRUE); Encoding(RP2) <- "UTF-8"; X2 <- s114(RP2)
Q3 <- c(first = "the most recent public specification of BP-03 that needs no sign-in", last = "phenotypes that require sign-in", note = "phenotypes that require sign-in and could not be checked.")
L3 <- lapply(Q3, function(q) list(v17 = X17[grepl(q, X17, fixed = TRUE)], v18 = X18[grepl(q, X18, fixed = TRUE)]))
ok3 <- vapply(L3, function(z) length(z$v17) >= 1 && identical(z$v17, z$v18), TRUE)
NRM3 <- function(s) gsub("pre-specified", "prespecified", gsub("Supplementary Material S", "Supplement S", s, fixed = TRUE), fixed = TRUE)
d17 <- which(X17 != X18); ok_ren <- length(X17) == length(X18) && identical(NRM3(X17), X18)
ok_r2 <- identical(sub(" [待定：S-7]", "", X2, fixed = TRUE), X18) && sum(grepl("[待定：S-7]", X2, fixed = TRUE)) == 1
B3 <- rd(file.path(MS, "v18_input", "给ClaudeCode的指令_v18试组装_补充03_20261115_s03.md")); stopifnot(md5(file.path(MS, "v18_input", "给ClaudeCode的指令_v18试组装_补充03_20261115_s03.md")) == "036704bf7a55b9b1a498a879288c2d9f")
a33 <- one(B3 == "### 3. 核对"); b33 <- one(B3 == "### 4. 重做第 4、5 步中受影响的部分"); BAD7 <- gsub("`", "", unlist(regmatches(B3[a33:b33], gregexpr("`[^`]{20,}`", B3[a33:b33]))))
BAD7 <- BAD7[!grepl("^\\[待定|measures\\.mpog\\.org|^…", BAD7)]; stopifnot(length(BAD7) == 5)
n7 <- vapply(BAD7, function(s) nocc(C, s), 0)
stopifnot(all(ok3), ok_ren, ok_r2, all(n7 == 0))
CHK$S114 <- sprintf("补充 03：S11.4 首段、末句与表后脚注与 v17 原文逐字相同（%s）；S11.4 与 v17 只差全文改名（S-25）%d 行：%s；与 tag ms-draft-v18-pre 中的 v18-pre 只差删去的「 [待定：S-7]」；被取代的 S-7 各版新文 %d 句都不在补充材料中",
  paste(sprintf("%s %d 行", names(ok3), vapply(L3, function(z) length(z$v18), 0L)), collapse = "、"), length(d17), paste(sprintf("第 %d 行（%s…）", d17, substr(X18[d17], 1, 60)), collapse = "；"), length(BAD7))
PHL <- unlist(regmatches(C, gregexpr("\\[(待定|待确认|v18)[^]]*\\]", C))); HAN_OUT <- gsub("\\[(待定|待确认|v18)[^]]*\\]", "", C); stopifnot(!any(grepl(HANX, HAN_OUT)))
CHK$PH <- sprintf("黄色标记 %d 处：%s", length(PHL), paste(sprintf("「%s」", substr(PHL, 1, 40)), collapse = "；"))
# 逐行比对：v18 有、v17 没有的行都由改动写出；v17 有、v18 没有的行都由改动改掉
new_only <- setdiff(C, C17); old_only <- setdiff(C17, C)
ok_new <- all(new_only %in% NEWL); ok_old <- all(old_only %in% OLDL); stopifnot(ok_new, ok_old)
# 正文中引用的补充材料各节（S-25：每个 "Supplement S…" 都有同名的节）
M <- rd(file.path(MS, "manuscript_v18pre.md")); refs <- unique(unlist(regmatches(M, gregexpr("Supplements? S[0-9]+(?:\\.[0-9]+)?(?:[–-]S?[0-9]+)?", M, perl = TRUE))))
ids <- unique(unlist(lapply(refs, function(r) { x <- sub("^Supplements? ", "", r); if (grepl("[–-]", x)) { a <- as.integer(sub("^S([0-9]+).*$", "\\1", x)); b <- as.integer(sub("^.*[–-]S?([0-9]+)$", "\\1", x)); paste0("S", a:b) } else x })))
v2 <- unlist(regmatches(M, gregexpr("(?<=Supplements S)[0-9]+ and S[0-9]+", M, perl = TRUE))); if (length(v2)) ids <- unique(c(ids, paste0("S", unlist(strsplit(v2, " and S", fixed = TRUE)))))
has <- vapply(ids, function(i) any(grepl(sprintf("^##+ %s[. ]", gsub(".", "\\.", i, fixed = TRUE)), C)), TRUE)
CHK$REFS <- sprintf("正文 v18-pre 引用的补充材料各节 %d 个（%s），在补充材料中都有同名的节：%s", length(ids), paste(ids, collapse = "、"), if (all(has)) "是" else paste0("**否**（", paste(ids[!has], collapse = "、"), "）"))
stopifnot(all(has))
writeLines(C, file.path(MS, "supplement_v18pre.md"), useBytes = TRUE); stopifnot(identical(rd(file.path(MS, "supplement_v18pre.md")), C))
saveRDS(list(LOG = LOG, CHK = CHK, ROWS = ROWS, GT = GT, tgv = tgv, PHL = PHL, P68S7 = P68S7, P68S28 = P68S28, ROW70 = ROW70, A146 = A146[[1]], TU = TU, hval = hval, pval = pval, S9 = S9, S6a = S6a, S6b = S6b, T16 = T16, V14 = V14, NEW28 = NEW28, T5 = T5, LEG = LEG, PRI26 = PRI26, SEC26 = SEC26, S22 = S22, n25 = n25, n28 = n28),
  file.path(OB, "U72_supp_record.rds"))
esc <- function(s) gsub("|", "/", s, fixed = TRUE)
writeLines(c("# U72：补充材料 v17 → v18-pre（R/U72_supplement.R 自动生成）", "", sprintf("生成：%s；导读页码取自 `%s`%s", format(Sys.time(), "%Y-%m-%d %H:%M"), PF, if (PAGES) "" else "（v17 最后量得的页码；之后按 Word 量得的重填）"), "",
  sprintf("- supplement_v18pre.md %d 行（MD5 %s）；v17 %d 行（MD5 %s）", length(C), md5(file.path(MS, "supplement_v18pre.md")), length(C17), md5(file.path(MS, "supplement_v17.md"))),
  sprintf("- 改动 %d 项（见下表）；逐行比对：v18 有、v17 没有的 %d 行都由改动写出，v17 有、v18 没有的 %d 行都由改动改掉：是", nrow(LOG), length(new_only), length(old_only)),
  paste0("- ", unlist(CHK)), "- U71 的英文另存：manuscript/_supp_parts/U71_S28_draft.md（改动稿 S-2 (c) 与（补）至（五补），按顺序原样拼接）", "",
  "| 项 | 原文 | 新文 |", "|---|---|---|", sprintf("| %s | %s | %s |", LOG$item, esc(substr(LOG$old, 1, 600)), esc(substr(LOG$new, 1, 600)))), file.path("output_safe", "U72_supplement.md"), useBytes = TRUE)
cat(sprintf("supplement_v18pre.md %d lines; edits %d; new-only %d; old-only %d; placeholders %d; pages from %s\n", length(C), nrow(LOG), length(new_only), length(old_only), length(PHL), PF))
