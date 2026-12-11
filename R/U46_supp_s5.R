# ============================================================
# U46：R18 指令第 4 节 S5、S6、S7、S10、S11（补充材料中插入的部分）。由 R/U46_supplement.R 在 S1、S4 之后读入
#   S5 Box S1 第 3 版替换 S11.7 的内容（只放 Box 本身；出处表只用于核对），T5 加在「Indeterminate cases fall sharply」一行证据栏的句末
#   S6 T1 作为 S2.8 放在 S2 末尾；S2.7 末尾加 U41–U45 各一条
#   S7 S11.8：T2（方括号按精确数版填写；[Li 2026; Poette 2026]、[Ross 2026] 改为补充材料的文内引用写法）、表 S11.8a–h（R/U46_u44_en.R 译自 U44 精确数版）、简短文献表
#   S10 T3 放在 S12.1 方法说明之后；S11 T4 加在 S7 的 VitalDB 数据来源一格末尾（方括号按 U3b 第 5 节填写：方法一是上限，写成上限）
# ============================================================
# ---------- S5 ----------
BX <- rd(file.path(V4, "BoxS1_v3_待并入最终组装.md"))
b0 <- one(BX, startsWith(BX, "**Box S1. Two kinds of uncertainty")); b1 <- one(BX, startsWith(BX, "## ")) ; b1 <- max(which(BX[seq_len(b1)] == "---")) - 1
BOX <- trimb(BX[b0:b1]); stopifnot(!any(grepl(HANX, BOX)))
k5 <- which(startsWith(C, "| 5. Specification combination; five-minute medians for arterial series (start 0) |") & seq_along(C) > one(C, startsWith(C, "**Table B (VitalDB). Database-wide BP-03 pass rate")))[1]
n5 <- as.integer(gsub(",", "", strsplit(cells(C[k5])[3], " / ", fixed = TRUE)[[1]])); stopifnot(identical(n5, c(941L, 1001L, 1602L)))
stopifnot(f1(100 * n5[2] / 3544) == "28.2", f1(100 * n5[1] / 3544) == "26.6", any(grepl("from 32.4% to 26.6% while the indeterminate share rose from 15.8% to 28.2%", BOX, fixed = TRUE)))
kb <- one(BOX, startsWith(BOX, "| Indeterminate cases fall sharply after a rule change |")); SB <- cells(BOX[kb]); stopifnot(rowstr(SB) == BOX[kb], length(SB) == 3)
SB[3] <- paste0(SB[3], fillph(T5, FILL5)); BOX[kb] <- rowstr(SB)
i7 <- one(C, startsWith(C, "### S11.7 ")); j7 <- sec_end(C, i7, 3)
logx("S5", "supplement", C[i7], sprintf("Box S1 v2 (%d lines)", j7 - i7), sprintf("Box S1 v3 (%d lines), T5 appended", length(BOX)))
C <- c(C[seq_len(i7)], "", BOX, "", C[(j7 + 1):length(C)])
# ---------- S6 ----------
k27 <- one(C, startsWith(C, "- U35 (post hoc, plan committed before running): BP-03 pass rates under six implementations")); stopifnot(startsWith(encl(C, k27), "### S2.7 "))
C <- ins(C, k27, blk("S27_BULLETS")); logx("S6", "supplement", encl(C, k27), "(end of S2.7)", "U41–U45 bullets")
i3 <- one(C, startsWith(C, "## S3. ")); C <- ins(C, i3 - 1, c(T1, "")); logx("S6", "supplement", "## S2.", "(end of S2)", T1[1])
# ---------- S7 ----------
T2f <- fillph(T2, FILL)
cite <- function(z, a, b) { k <- grep(a, z, fixed = TRUE); stopifnot(length(k) == 1); z[k] <- sub(a, b, z[k], fixed = TRUE); z }
T2f <- cite(T2f, "relative to structured gaps;[Li 2026; Poette 2026] error rates", "relative to structured gaps (Li et al., reference 21 of the main text; Poette et al., 2026); error rates")
T2f <- cite(T2f, "conditional-independence assumptions.[Ross 2026] We did not", "conditional-independence assumptions (Ross et al., 2026). We did not")
stopifnot(!any(grepl("[", T2f[-1], fixed = TRUE)) || all(!grepl("\\[[A-Z][a-z]+ 20", T2f)))
MS9 <- rd(file.path(MS, "manuscript_v9.md")); stopifnot(sum(startsWith(MS9, "21. Li G, Freundlich RE, French B, McIlroy DR. Leveraging high-frequency postoperative ICU arterial")) == 1)
tab <- function(a) c("", u44_en_table(UX, a), "")
cap <- function(s) c("", s, "")
sec <- function(h) u44_sec(UX, h); tin <- function(h) u44_tables_in(UX, sec(h))
secI <- function(a) { lev <- nchar(sub(" .*$", "", UX[a])); b <- a + which(grepl(sprintf("^#{1,%d} ", lev), UX[(a + 1):length(UX)]))[1] - 1; if (is.na(b)) b <- length(UX); c(a, b) }
tinI <- function(a) u44_tables_in(UX, secI(a))                                  # 按标题的行号（同名的队列小标题在第 4 节与第 7 节都有）
COHN <- c("确认队列" = "Confirmation cohort", "发现队列" = "Discovery cohort", "VitalDB" = "VitalDB")
coh4 <- function(h) { m <- regmatches(h, regexec("^### (确认队列|发现队列|VitalDB)（合格 ([0-9,]+) 例，参考标记 ([0-9,]+) 例；R = ([0-9]+)）$", h))[[1]]; stopifnot(length(m) == 5)
  sprintf("**%s** (%s eligible reference cases, %s reference-flagged; R = %s)", COHN[[m[2]]], m[3], m[4], m[5]) }
H4 <- grep("^### (确认队列|发现队列|VitalDB)（合格 ", UX); stopifnot(length(H4) == 3)
by4 <- function(j) unlist(lapply(H4, function(h) { t <- tinI(h); stopifnot(length(t) == 3); c(cap(coh4(UX[h])), tab(t[j])) }))
note <- function(id) c("", blk(id), "")
t1s <- tin("## 1. "); stopifnot(length(t1s) == 2)
t3s <- tin("## 3. "); a5 <- tin("## 5. "); stopifnot(length(t3s) == 1, length(a5) == 1)
e5 <- u44_en_table(UX, a5); z5 <- c(UX[a5], UX[a5 + 1]); r5 <- UX[(a5 + 2):(a5 + length(e5) - 1)]; s2 <- vapply(r5, function(r) cells(r)[2] == "**S2 移植真实袖带时间模式（主要场景）**", TRUE)
stopifnot(sum(s2) == 3); T8B <- c("", e5[1:2], e5[-(1:2)][s2], "")
t8 <- tin("## 8. "); t9 <- tin("## 9. "); stopifnot(length(t8) == 2, length(t9) == 1)
S10 <- c("### 10.1 ", "### 10.2 ", "### 10.3 ", "### 10.4 "); t10 <- lapply(S10, tin); stopifnot(lengths(t10) == c(2, 1, 1, 1))
t111 <- tin("### 11.1 "); t12 <- tin("## 12. "); stopifnot(length(t111) == 1, length(t12) == 1)
S118 <- c(T2f[1], "", blk("S118_INTRO_NOTE"), "", T2f[-1], "",
  blk("CAP_S118a"), tab(t1s[1]), tab(t1s[2]), note("NOTE_S118a"),
  blk("CAP_S118b"), cap("*Primary measure (U44 report, section 3)*"), tab(t3s), cap("*M3 in S2 (U44 report, section 5; the other scenarios are in Supplementary File 2, A13.3)*"), T8B, note("NOTE_S118b"),
  blk("CAP_S118c"), by4(1), note("NOTE_S118c"),
  blk("CAP_S118d"), by4(2), note("NOTE_S118d"),
  blk("CAP_S118e"), tab(tin("## 6. ")), note("NOTE_S118e"),
  blk("CAP_S118f"), cap("*S4 (U44 report, section 8)*"), tab(t8[1]), cap("*Distribution of the shortest flipping gap (cases)*"), tab(t8[2]), cap("*S2, S2b and S2c side by side (U44 report, section 9)*"), tab(t9), note("NOTE_S118f"),
  blk("CAP_S118g"), cap("*10.1 ≥15*"), tab(t10[[1]][1]), cap("*Transition table (≥15)*"), tab(t10[[1]][2]), cap("*10.2 S2 shifted*"), tab(t10[[2]]),
  cap("*10.3 Reference cases with at least 50 candidate donors (R unchanged and masks not redrawn; cases with fewer than 50 candidates removed)*"), tab(t10[[3]]),
  cap("*10.4 Reweighting (1 / probability of eligibility; eligible cases weighted to the arterial-line cases of the cohort)*"), tab(t10[[4]]), note("NOTE_S118g"),
  blk("CAP_S118h"), cap("*Distance of Href from 15 minutes (U44 report, section 11.1)*"), tab(t111), cap("*Adjacent identical values among MOVER donor cuff readings (U44 report, section 12)*"), tab(t12), note("NOTE_S118h"),
  blk("S118_REFS"), "")
stopifnot(!any(grepl(HANX, S118)))
i12 <- one(C, startsWith(C, "## S12. ")); C <- ins(C, i12 - 1, S118); logx("S7", "supplement", "### S11.8", "(new section after S11.7)", sprintf("%d lines", length(S118)))
# ---------- S10、S11 ----------
k12 <- one(C, startsWith(C, "Primary contrast: reference = engine combination (>15 minutes), comparison = specification combination; secondary contrast:"))
stopifnot(startsWith(encl(C, k12), "### S12.1 ")); C <- ins(C, k12, c("", T3)); logx("S10", "supplement", encl(C, k12), "(end of the methods paragraph of S12.1)", T3)
T4f <- sub("\\[U3b [^]]*\\]", FILL4, T4); stopifnot(T4f != T4, !grepl(HANX, T4f))
k7 <- one(C, startsWith(C, "| Data source: VitalDB blood-pressure tracks | — | — | ")); S7c <- cells(C[k7]); stopifnot(rowstr(S7c) == C[k7], length(S7c) == 4)
S7c[4] <- paste(S7c[4], T4f); C[k7] <- rowstr(S7c); logx("S11", "supplement", encl(C, k7, 2), "(end of the VitalDB cell of the row on VitalDB blood-pressure tracks)", T4f)
