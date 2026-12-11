# ============================================================
# U46：R18 指令第 4 节 S4（U41b 更正后，J10 的患者整群区间）。由 R/U46_supplement.R 在 S1 之后读入（表 B 第 5 行已按 U42 更新）
#   S11.6 表 B：达标率与下限（= 一定不标记的比例）、与第 1 种之差的区间换成整群区间；表 C：MOVER − VitalDB 之差同样换成整群区间
#   换入的格写 U41b 报告的两位小数（点估计也是两位小数，与区间一致）；比例的区间照表中原来的写法用「–」，差照原来用「to」
#   表注换成 U46_additions.md 的 S116_NOTE；新表 S11.6d（U41b 第 5–7 节全部行，加第 4 节中三个无法判定比例之差，共 19 个差）放在表 D 的注之后、图 S11.6a 之前
# ============================================================
UB <- rd(U41B)
ubrow <- UB[grepl("^\\| (MOVER|VitalDB|MOVER.VitalDB) \\| [1-6][.] ", UB)]
s4 <- one(UB, startsWith(UB, "## 4. ")); s5 <- one(UB, startsWith(UB, "## 5. ")); s8 <- one(UB, startsWith(UB, "## 8. "))
iu <- which(grepl("^\\| (MOVER|VitalDB|MOVER.VitalDB) \\| [1-6][.] ", UB))
UBT <- rbindlist(lapply(iu, function(i) { cc <- cells(UB[i]); stopifnot(length(cc) == 8)
  data.table(i = i, sec = if (i < s5) 4L else 5L, db = cc[1], m = as.integer(sub("^([1-6])[.].*$", "\\1", cc[2])), q = cc[3], pe = cc[4], orig = cc[5], clus = cc[6], ratio = cc[7], c0 = cc[8], raw = UB[i]) }))
stopifnot(nrow(UBT[sec == 5]) == 64, all(UBT$i < s8))
cl <- function(d, mm, qq) { x <- UBT[sec == 5 & db == d & m == mm & q == qq]; stopifnot(nrow(x) == 1); x }
rate <- function(s) { stopifnot(grepl("^[0-9.]+ \\([0-9.]+ to [0-9.]+\\)$", s)); sub(" to ", "–", s, fixed = TRUE) }
pnum <- function(s) as.numeric(sub("^([-+]?[0-9.]+).*$", "\\1", s))
i6 <- one(C, startsWith(C, "### S11.6 ")); j6 <- sec_end(C, i6, 3)
S4LOG <- list()
for (d in c("MOVER", "VitalDB")) {
  h <- one(C[i6:j6], startsWith(C[i6:j6], sprintf("**Table B (%s). ", d))) + i6 - 1
  for (mm in 1:6) {
    k <- h + which(startsWith(C[(h + 1):j6], sprintf("| %d. ", mm)))[1]; SC <- cells(C[k]); stopifnot(rowstr(SC) == C[k], length(SC) == 7)
    pr <- cl(d, mm, "Pass rate"); nf <- cl(d, mm, "Not flagged regardless")
    stopifnot(abs(pnum(SC[2]) - pnum(pr$pe)) < 0.05 + 1e-9, abs(pnum(SC[4]) - pnum(nf$pe)) < 0.05 + 1e-9)
    new <- SC; new[2] <- rate(pr$clus); new[4] <- rate(nf$clus)
    if (mm > 1) { df <- cl(d, mm, "Pass rate: difference from 1"); stopifnot(pnum(SC[5]) == pnum(df$pe)); new[5] <- df$clus } else stopifnot(SC[5] == "reference")
    for (j in which(new != SC)) logx("S4", "supplement", encl(C, k), sprintf("Table B (%s), %d., column %d: %s", d, mm, j, SC[j]), new[j])
    C[k] <- rowstr(new) }
}
hC <- one(C[i6:j6], startsWith(C[i6:j6], "**Table C. MOVER minus VitalDB")) + i6 - 1
for (mm in 1:6) {
  k <- hC + which(startsWith(C[(hC + 1):j6], sprintf("| %d. ", mm)))[1]; SC <- cells(C[k]); stopifnot(rowstr(SC) == C[k], length(SC) == 4)
  x <- UBT[sec == 5 & m == mm & startsWith(q, "Pass rate: MOVER")]; stopifnot(nrow(x) == 1, pnum(SC[4]) == pnum(x$pe))
  logx("S4", "supplement", encl(C, k), sprintf("Table C, %d., column 4: %s", mm, SC[4]), x$clus); SC[4] <- x$clus; C[k] <- rowstr(SC) }
iN <- one(C[i6:j6], startsWith(C[i6:j6], "*95% CIs: Wilson for rates; Newcombe (1998) method 10 for paired differences;")) + i6 - 1
logx("S4", "supplement", encl(C, iN), C[iN], paste(blk("S116_NOTE"), collapse = " ")); C[iN] <- paste(blk("S116_NOTE"), collapse = " ")
# 新表 S11.6d：说明中的范围与「没有一个由不含 0 变为含 0」由表中的行核对
D6 <- rbind(UBT[sec == 5], UBT[sec == 4 & startsWith(q, "Indeterminate: difference")]); isd <- grepl("difference|MOVER", D6$q)
stopifnot(sum(isd) == 19, all(D6$c0[isd] == "不含 0 → 不含 0"), all(D6$c0[!isd] == "—"),
  sprintf("%.2f", range(as.numeric(D6$ratio[!isd]))) == c("0.96", "1.09"), sprintf("%.2f", range(as.numeric(D6$ratio[isd]))) == c("0.94", "1.08"))
tr41 <- function(s) { s <- gsub("不含 0 → 不含 0", "excludes 0 → excludes 0", s, fixed = TRUE); s <- gsub("artefact", "artifact", s, fixed = TRUE); stopifnot(!grepl(HANX, s)); s }
hd <- UB[s5 + 2]; stopifnot(startsWith(hd, "| Database | Implementation | Quantity | Point estimate, % |"), startsWith(UB[s5 + 3], "|---"))
T6D <- c(blk("S116D_HEAD"), "", hd, UB[s5 + 3], tr41(D6$raw), "", blk("S116D_NOTE"))
iF <- one(C[i6:j6], startsWith(C[i6:j6], "**Figure S11.6a.** ")) + i6 - 1
C <- ins(C, iF - 1, c(T6D, ""))
# 在线档案 A8.7 与 S1.2 的 U35 一笔：原文不改，各加注
NB <- blk("NOTE_U41B"); stopifnot(length(NB) == 1)
k7 <- one(A, startsWith(A, "- Patients with two or more operations: 9,113 of 35,577 patients (25.6%) in the MOVER eligible population"))
stopifnot(startsWith(encl(A, k7), "### A8.7 ")); A <- ins(A, k7, paste("-", NB)); logx("S4", "archive", encl(A, k7), "(new bullet after the line on patients with two or more operations)", NB)
k35 <- one(A, startsWith(A, "| 2026-10-25 | [U35: database-wide BP-03 pass rates under different implementations"))
c35 <- strsplit(A[k35], " | ", fixed = TRUE)[[1]]; stopifnot(length(c35) == 4, endsWith(c35[4], " |"))
c35[2] <- paste(c35[2], NB); A[k35] <- paste(c35, collapse = " | "); logx("S4", "archive", encl(A, k35), "(end of the text cell of the U35 entry)", NB)
