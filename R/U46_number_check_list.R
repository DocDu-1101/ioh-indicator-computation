# ---------- U46（r18）：Box S1 第 3 版（补充材料 S11.7）的数字；Box 第 2 版的 6 项（box_list … box_mod）在 R/U46_number_check.R 中停用 ----------
# 出处按 manuscript/v4_input/BoxS1_v3_待并入最终组装.md 的「出处核对」表；U35 由更正后的逐台结果重算（E35、B35），U30、U34 读更正后的精确数版，T5 读 U44 的未取整值
lab("b3_list", "box", "(?m)^[1-2][.](?= )")
cons("b3_5m", "box", "5-minute limit", "5 minutes")
add("b3_res", "box", sprintf("Five-minute median aggregation lowered the flagged proportion by %s points in arterial-line cases", f1(-pp(i2s("C", "net_diff")))), "M_C_item2.csv（u42-J1）｜起点 0｜−net_diff")
add("b3_art", "box", sprintf("the 2020 public artifact rule lowered agreement with the research engine (kappa %s to %s)", f3(g2("C", "kappa_reg")), f3(g2("C", "kappa_var"))), "U33：U33_full_exact_d3fix.csv｜G2｜item1｜动脉线｜kappa_reg、kappa_var（确认队列）；2020 取自公开版原文")
add("b3_ord", "box", sprintf("the combining order changed it by %s points (confirmation cohort)", f1(-ord[["C"]])), "推算：同 abs_order（确认队列）", "derived")
sh35 <- function(d, m, col) 100 * ev35(d, m, col) / ev35(d, m, "n")
add("b3_vdb", "box", sprintf("aggregation lowered the flagged proportion from %s%% to %s%% while the indeterminate share rose from %s%% to %s%%", f1(sh35("VDB", "m1", "flag")), f1(sh35("VDB", "m5", "flag")), f1(sh35("VDB", "m1", "indet")), f1(sh35("VDB", "m5", "indet"))),
    paste(SRC35, "｜VitalDB 第 1、5 种：flag / n、indet / n（U42 更正后，u42-J10）"))
dfl <- c(sh35("MOVER", "m6", "flag") - sh35("MOVER", "m1", "flag"), sh35("VDB", "m6", "flag") - sh35("VDB", "m1", "flag"))
add("b3_cf", "box", sprintf("A 15-minute instead of a 5-minute limit cut the indeterminate share from %s%% to %s%% (MOVER case pool) and from %s%% to %s%% (VitalDB) while the flagged proportion changed by less than %s point",
    f1(sh35("MOVER", "m1", "indet")), f1(sh35("MOVER", "m6", "indet")), f1(sh35("VDB", "m1", "indet")), f1(sh35("VDB", "m6", "indet")), if (max(abs(dfl)) < 1) "1" else "（不成立）"),
    paste(SRC35, "｜第 1、6 种：indet / n；flag / n 之差的绝对值 <1 个百分点"), "derived")
u30 <- readLines(file.path("manuscript", "_supp_parts", "U42_rerun", "J5", "U30_results_exact_d3fix.md"), encoding = "UTF-8", warn = FALSE)
r30 <- function(lab) { r <- u30[startsWith(u30, paste0("| ", lab, " |"))][1]; trimws(strsplit(r, "|", fixed = TRUE)[[1]])[-1] }
h30 <- trimws(strsplit(u30[3], "|", fixed = TRUE)[[1]])[-1]; stopifnot(startsWith(u30[3], "| | Discovery"), grepl("^Confirmation", h30[3]))
fi <- as.integer(r30("flagged regardless → indeterminate")[3]); fn <- as.integer(r30("flagged regardless → not flagged regardless")[3])
add("b3_agg", "box", sprintf("Of %s confirmation-cohort arterial-line cases that lost the flag on aggregation, %s became indeterminate", fi + fn, fi), "U30（U42 更正后，J5）｜A｜确认队列｜一定标记 → 无法确定、一定标记 → 一定不标记 之和", "derived")
add("b3_src", "box", sprintf("preferring the invasive source left %s%% of arterial-line cases indeterminate, against %s%% when the higher value was used",
    f1(pp(i4("C", "f_eng_15_full", "动脉线", "无法确定") / i4("C", "f_eng_15_full", "动脉线", "n"))), f1(pp(i4("C", "f_spec_15_full", "动脉线", "无法确定") / i4("C", "f_spec_15_full", "动脉线", "n")))),
    "M_C_item4.csv（u42-J1）｜f_eng_15_full、f_spec_15_full｜动脉线｜>15｜无法确定 / n")
u34 <- readLines(file.path("manuscript", "_supp_parts", "U42_rerun", "J9", "U34_results_exact_d3fix.md"), encoding = "UTF-8", warn = FALSE)
a34 <- which(startsWith(u34, "| All cases: indeterminate, n |")); stopifnot(length(a34) == 1); i34 <- which(startsWith(u34, "| &nbsp;&nbsp;longest interval ≤5 minutes (uncovered time only after the last reading), n (%) |") & seq_along(u34) > a34)[1]; r34 <- u34[i34]   # 「全部」组（其后为动脉线、其他两组）
d34 <- as.integer(trimws(strsplit(u34[a34], "|", fixed = TRUE)[[1]])[-1][2:4])
k34 <- as.integer(sub(" .*$", "", trimws(strsplit(r34, "|", fixed = TRUE)[[1]])[-1][2:4]))
nV <- i4("VDB", "规格组合", "全部", "无法确定"); nC <- i4("C", "规格组合", "全部", "无法确定"); stopifnot(d34[2] == nC, d34[3] == nV)
add("b3_end", "box", sprintf("all uncovered time followed the last reading in %s of %s (%s%%) in the VitalDB study cohort and in %s of %s (%s%%) in the confirmation cohort", k34[3], nV, f1(100 * k34[3] / nV), k34[2], nC, f1(100 * k34[2] / nC)),
    "U34（U42 更正后，J9）｜最长间隔 ≤5 分钟（未覆盖时间只在最后一次读数之后）；分母 M_<VDB|C>_item4.csv｜规格组合｜全部｜>15｜无法确定")
add("b3_db", "box", sprintf("The difference between the two databases ranged from %s to %s points with the implementation alone", f1(100 * min(B35$diff)), f1(100 * max(B35$diff))), paste(SRC35, "｜MOVER − VitalDB 的达标率之差（最小–最大）"))
add("b3_ind", "box", sprintf("%s%% of confirmation-cohort cases were indeterminate", f1(ind[["C"]])), "M_C_item4.csv｜规格组合｜全部｜>15｜无法确定比例")
UV <- fread(file.path("output_safe", "U46_u44_values.tsv"), encoding = "UTF-8", sep = "\t"); dI46 <- abs(UV[item == "dI", value]); dN46 <- UV[item == "dN", value]; stopifnot(length(dI46) == 3, length(dN46) == 3)
add("b3_t5", "box", sprintf("lowered the indeterminate share by %s–%s points while definite nonflagging of reference-flagged records rose by %s–%s points", f1(min(dI46)), f1(max(dI46)), f1(min(dN46)), f1(max(dN46))),
    "U44：output_safe/U46_u44_values.tsv（S2 结果的未取整值，与精确数版逐字核对）｜M3｜dI 的绝对值、dN（三个队列的最小–最大）")
# ---------- 运行核对 ----------
