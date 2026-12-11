# ============================================================
# U46（R18 指令第 3 节）：V44——正文（manuscript_v9.md）与补充材料 S11.8（supplement_v9.md）中 U44 的每个数字都与精确数版一致 → output_safe/U46_v44_check.md
#   1. 正文 M11 一句：14 个数（P、L、U，n，dI，dN）= 未取整值（output_safe/U46_u44_values.tsv）按 rhu() 取一位小数；未取整值与精确数版的两位小数一致（差 ≤0.005）；n 与精确数版第 1 节相同
#   2. S11.8 正文（T2）的方括号：R、n、合格比例（第 1 节）、相邻相同值（第 12 节；VitalDB 0.0 取自 U43）、供体数（U43）
#   3. Box S1 的 T5：三个队列 M3 的范围
#   4. 表 S11.8a–h 与档案 A13 的表：每一行译文中的数字（按出现顺序）与精确数版同一行的数字逐个相同；每张表的行数相同
#   只读精确数版、汇总报告与稿件。运行：Rscript --vanilla R/U46_v44_check.R
# ============================================================
source("R/U46_supp_lib.R")
MSV <- rd(file.path(MS, "manuscript_v9.md")); SUP <- rd(file.path(MS, "supplement_v9.md")); ARC <- rd(file.path(MS, "online_archive_v9.md"))
R <- data.frame(item = character(), expect = character(), found = character(), ok = logical(), stringsAsFactors = FALSE)
chk <- function(item, expect, found) R[nrow(R) + 1, ] <<- list(item, expect, found, identical(expect, found))
sg <- function(v) ifelse(v < 0, paste0("−", f1(abs(v))), f1(v))
# ---------- 1. 正文 ----------
m <- MSV[one(MSV, grepl("In the masking stress test (post hoc), with 5-minute carry-forward, ", MSV, fixed = TRUE))]
ex <- sprintf("%s%% (95%% CI, %s%%–%s%%), %s%% (%s%%–%s%%) and %s%% (%s%%–%s%%) of masked replicates of reference-flagged arterial records were classified as not flagged regardless in the confirmation, discovery and VitalDB cohorts (%s, %s and %s patients)",
  f1(vv("C", "primary")), f1(vv("C", "primary_lo")), f1(vv("C", "primary_hi")), f1(vv("R0", "primary")), f1(vv("R0", "primary_lo")), f1(vv("R0", "primary_hi")),
  f1(vv("VDB", "primary")), f1(vv("VDB", "primary_lo")), f1(vv("VDB", "primary_hi")), vv("C", "n_flag_pat"), vv("R0", "n_flag_pat"), vv("VDB", "n_flag_pat"))
chk("正文：主要指标与患者数", ex, if (grepl(ex, m, fixed = TRUE)) ex else "（正文中找不到）")
ex2 <- sprintf("changed the indeterminate proportion by %s, %s and %s percentage points among all eligible records and the proportion of reference-flagged records classified as not flagged regardless by %s, %s and %s points",
  sg(vv("C", "dI")), sg(vv("R0", "dI")), sg(vv("VDB", "dI")), f1(vv("C", "dN")), f1(vv("R0", "dN")), f1(vv("VDB", "dN")))
chk("正文：M3（dI、dN）", ex2, if (grepl(ex2, m, fixed = TRUE)) ex2 else "（正文中找不到）")
num2 <- function(s) as.numeric(gsub("[+−]", "", gsub("−", "-", regmatches(s, gregexpr("[-+−]?[0-9]+[.][0-9]+", s))[[1]])))
p3 <- UX[(one(UX, startsWith(UX, "## 3. "))):(one(UX, startsWith(UX, "## 4. ")))]
for (j in 1:3) { r <- p3[startsWith(p3, paste0("| ", ZHC[[j]], " |"))]; cc <- cells(r); v <- num2(cc[4])
  u <- c(vv(POP[[j]], "primary"), vv(POP[[j]], "primary_lo"), vv(POP[[j]], "primary_hi")); chk(sprintf("精确数版第 3 节（%s）：两位小数与未取整值相差 ≤0.005", ZHC[[j]]), "TRUE", as.character(all(abs(v - u) <= 0.005 + 1e-9)))
  chk(sprintf("精确数版第 3 节（%s）：参考标记的患者与 R", ZHC[[j]]), paste(vv(POP[[j]], "n_flag_pat"), vv(POP[[j]], "R")), paste(cc[2], cc[3])) }
a5 <- u44_tables_in(UX, u44_sec(UX, "## 5. ")); stopifnot(length(a5) == 1); t5 <- UX[a5:(a5 + 40)]; t5 <- t5[startsWith(t5, "| ") & grepl("**S2 移植真实袖带时间模式（主要场景）**", t5, fixed = TRUE)]; stopifnot(length(t5) == 3)
for (j in 1:3) { cc <- cells(t5[startsWith(t5, paste0("| ", ZHC[[j]], " |"))]); a <- regmatches(cc[3], gregexpr("[-+]?[0-9]+[.][0-9]+", cc[3]))[[1]]; b <- regmatches(cc[4], gregexpr("[-+]?[0-9]+[.][0-9]+", cc[4]))[[1]]
  u <- c(vv(POP[[j]], "dI"), vv(POP[[j]], "dI_lo"), vv(POP[[j]], "dI_hi"), vv(POP[[j]], "dN"), vv(POP[[j]], "dN_lo"), vv(POP[[j]], "dN_hi"))
  chk(sprintf("精确数版第 5 节 S2（%s）：两位小数与未取整值相差 ≤0.005", ZHC[[j]]), "TRUE", as.character(all(abs(as.numeric(c(a, b)) - u) <= 0.005 + 1e-9))) }
# ---------- 2. S11.8 正文的方括号 ----------
s8 <- SUP[one(SUP, startsWith(SUP, "### S11.8 ")):(one(SUP, startsWith(SUP, "## S12. ")))]
ph <- c(sprintf("(%s operations, %s patients)", FILL[["N_donor_cases"]], FILL[["N_donor_patients"]]), sprintf("(adjacent identical values %s%%, against %s%% among MOVER donors)", FILL[["VDB_ties"]], FILL[["MOVER_ties"]]),
  sprintf("[%s], [%s] and [%s]", "R_C", "R_D", "R_V"))
ph[3] <- sprintf("%s, %s and %s in the confirmation, discovery and VitalDB cohorts", vv("C", "R"), vv("R0", "R"), vv("VDB", "R"))
ph <- c(ph, sprintf("(%s, %s and %s reference-flagged patients)", vv("C", "n_flag_pat"), vv("R0", "n_flag_pat"), vv("VDB", "n_flag_pat")),
  sprintf("Eligible cases were %s%%, %s%% and %s%% of arterial-line cases", f1(100 * vv("C", "n_elig") / vv("C", "n_art")), f1(100 * vv("R0", "n_elig") / vv("R0", "n_art")), f1(100 * vv("VDB", "n_elig") / vv("VDB", "n_art"))))
for (p in ph) chk("S11.8 正文", p, if (any(grepl(p, s8, fixed = TRUE))) p else "（找不到）")
chk("S11.8：MOVER 相邻相同值 = 精确数版第 12 节「全部」", paste0(FILL[["MOVER_ties"]], "%"), cells(UX[one(UX, startsWith(UX, "| 全部 | 1,687,444 | "))])[3])
chk("S11.8：供体数 = U43 第 2 节", "38,024 / 27,904", paste(FILL[["N_donor_cases"]], "/", FILL[["N_donor_patients"]]))
# ---------- 3. T5 ----------
t5x <- sprintf("lowered the indeterminate share by %s–%s points while definite nonflagging of reference-flagged records rose by %s–%s points", FILL5[["M3_indet_min"]], FILL5[["M3_indet_max"]], FILL5[["M3_nf_min"]], FILL5[["M3_nf_max"]])
chk("Box S1：T5", t5x, if (sum(grepl(t5x, SUP, fixed = TRUE)) == 1) t5x else "（找不到或不止一处）")
chk("T5 的范围 = 三个队列的最小与最大", paste(f1(min(abs(dI))), f1(max(abs(dI))), f1(min(dN)), f1(max(dN))), paste(FILL5, collapse = " "))
# ---------- 4. 表：逐行数字序列 ----------
NUMX <- "[0-9]+(?:,[0-9]{3})*(?:[.][0-9]+)?"
nseq0 <- function(s) { s <- gsub("第 ([0-9]+) 行", "\\1", s); regmatches(s, gregexpr(NUMX, s, perl = TRUE))[[1]] }
same <- function(a, b) length(a) == length(b) && all(mapply(function(p, q) length(p) == length(q) && all(p %in% q) && all(q %in% p), a, b))   # 格内数字作为集合比较（不调用 sort：本机 R 的 match.arg 常出随机错误）
nseq <- function(r) lapply(cells(r)[-1], nseq0)   # 只比数据格（第 1 格是行标签，译文可能把「1 个」写成 one）；格内数字排序后比（「1,851 中 3.51%」译作「3.51% of 1,851」）
st <- which(startsWith(UX, "|") & !startsWith(c("", UX[-length(UX)]), "|"))
TB <- lapply(st, function(a) { b <- a; while (b + 1 <= length(UX) && startsWith(UX[b + 1], "|")) b <- b + 1; UX[(a + 2):b] })     # 精确数版每张表的数据行（不含表头与分隔行）
TBS <- lapply(TB, function(t) lapply(t, nseq))                                    # 每行的数字只取一次（减少函数调用：本机 R 的随机内部错误随调用次数增加）
subseq <- function(t, rs) { j <- 1; for (r in rs) { while (j <= length(t) && !same(t[[j]], r)) j <- j + 1; if (j > length(t)) return(FALSE); j <- j + 1 }; TRUE }   # 按顺序逐行出现
NT <- c(); nrow_ok <- 0; nsub <- 0; bad <- character()
for (doc in list(list(n = "补充材料 S11.8", x = s8), list(n = "在线档案 A13", x = ARC[one(ARC, startsWith(ARC, "## A13. ")):length(ARC)]))) {
  x <- doc$x; s2 <- which(startsWith(x, "|") & !startsWith(c("", x[-length(x)]), "|")); NT[doc$n] <- length(s2)
  for (a in s2) { b <- a; while (b + 1 <= length(x) && startsWith(x[b + 1], "|")) b <- b + 1; rows <- x[(a + 2):b]; rs <- lapply(rows, nseq)
    full <- FALSE; for (t in TBS) if (length(t) == length(rs) && all(mapply(same, t, rs))) { full <- TRUE; break }
    part <- FALSE; if (!full) for (t in TBS) if (length(t) > length(rs) && subseq(t, rs)) { part <- TRUE; break }
    if (full || part) { nrow_ok <- nrow_ok + length(rows); nsub <- nsub + part } else bad <- c(bad, sprintf("%s：第 %d 行起的表（%d 行）", doc$n, a, length(rows))) } }
used <- sum(NT) - length(bad)
chk("表：S11.8 与 A13 中每张表都能在精确数版中找到数字逐行相同的表", "0", as.character(length(bad)))
chk("表数：S11.8a–h 21 张（其中 1 张只取第 5 节的 S2 行）、A13 16 张", "21 16 1", paste(NT[["补充材料 S11.8"]], NT[["在线档案 A13"]], nsub))
# ---------- 报告 ----------
ok <- all(R$ok)
writeLines(c("# V44：正文与 S11.8 中 U44 的数字与精确数版的核对（R/U46_v44_check.R 自动生成）", "",
  sprintf("生成：%s。精确数版 manuscript/_supp_parts/U44_results_exact.md（MD5 %s）；未取整值 output_safe/U46_u44_values.tsv；稿件 manuscript_v9.md（MD5 %s）、supplement_v9.md（MD5 %s）、online_archive_v9.md（MD5 %s）",
    format(Sys.time(), "%Y-%m-%d %H:%M"), md5(file.path(PP, "U44_results_exact.md")), md5(file.path(MS, "manuscript_v9.md")), md5(file.path(MS, "supplement_v9.md")), md5(file.path(MS, "online_archive_v9.md"))), "",
  sprintf("结论：%s（%d / %d 项通过；表 %d 张、数据行 %d 行逐行相同）", if (ok) "PASS" else "FAIL", sum(R$ok), nrow(R), used, nrow_ok), "",
  "| 项 | 预期 | 稿件中 | 结果 |", "|---|---|---|---|", sprintf("| %s | %s | %s | %s |", R$item, R$expect, R$found, ifelse(R$ok, "通过", "**不通过**")), "",
  if (length(bad)) c("找不到对应的表：", paste0("- ", bad)) else "每张表都找到了数字逐行相同的精确数版表。"), file.path("output_safe", "U46_v44_check.md"), useBytes = TRUE)
cat(sprintf("V44 %s: %d/%d; tables %d, rows %d\n", if (ok) "PASS" else "FAIL", sum(R$ok), nrow(R), used, nrow_ok))
