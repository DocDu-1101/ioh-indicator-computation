# ---------- U49（R19 第 4 节）：V8c 清单补到 r19（R/U49_number_check.R 把本文件插入到 U48 清单之后、「运行核对」之前；原清单不改） ----------
# r19 改写了三条预设所在的句子（R19 P1、P3、P4），这三条按 r19 的句子重写；数字的定义、来源与算法不变。P2、P5、P6 改写的句子中没有数字
DROP19 <- c("m1_u44lim18", "r1_u44m3_18", "r2_frw18")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP19 %in% ids)); CK <- CK[!ids %in% DROP19]
# P1：方法 Q1 末句
cons("m1_u44lim19", "m1", "compared 5- and 15-minute carry-forward", c("5 minutes", "15 minutes"))
# P3：结果 Q1 的 M3 一句（同原 r1_u44m3_18）
add("r1_u44m3_19", "r1", sprintf("changed the indeterminate proportion by %s, %s and %s percentage points among all eligible records and classification as not flagged regardless among masked replicates of reference-flagged records by %s, %s and %s points",
    sg1(uv("C", "dI")), sg1(uv("R0", "dI")), sg1(uv("VDB", "dI")), f1(uv("C", "dN")), f1(uv("R0", "dN")), f1(uv("VDB", "dN"))), "U44：output_safe/U46_u44_values.tsv｜M3：dI、dN（S2）")
# P4：结果 Q2，[N] = VitalDB 次要对比中登记分析的失败重抽样数（四组相同）；0.9 同原 r2_frw18；2,000 为方案的自助法次数（同 m1_boot）
u29d <- readLines(file.path("manuscript", "_supp_parts", "U42_rerun", "J4", "U29d_results_exact_d3fix.md"), encoding = "UTF-8", warn = FALSE)
h29 <- which(u29d == "**VitalDB, secondary contrast**"); stopifnot(length(h29) == 1, startsWith(u29d[h29 + 2], "| Group | Registered: risk, % (95% CI); failures |"))
r29 <- u29d[(h29 + 4):(h29 + 7)]; stopifnot(all(startsWith(r29, "| ")))
nf29 <- unique(as.integer(sub("^.*; ([0-9]+)$", "\\1", vapply(strsplit(r29, " | ", fixed = TRUE), `[`, "", 2)))); stopifnot(length(nf29) == 1, !is.na(nf29))
add("r2_frw19", "r2", sprintf("%d of 2,000 resamples could not be fitted; resampling that kept every patient moved these limits by at most %s points", nf29, f1(max(dA6))),
    "U29d：manuscript/_supp_parts/U42_rerun/J4/U29d_results_exact_d3fix.md｜VitalDB, secondary contrast｜Registered 一列的 failures（四组相同）；A minus registered, lower / upper (pp) 的最大绝对值（同原 r2_frw18）；2,000 = 方案的自助法次数")
