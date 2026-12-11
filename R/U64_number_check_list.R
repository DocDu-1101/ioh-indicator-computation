# ---------- U64（R24 指令第 5 步）：V8c 清单补到 v15（r24）（R/U64_number_check.R 把本文件插入到 U62 清单之后、「运行核对」之前；原清单不改） ----------
# 按 U62 为止的清单先在 v15 上跑一次（21:16，manuscript/_v15_build/U64_v8c_firstrun_without_list.txt）：预期文字都找到，6 个数字没有对应，都在 r24 改写的三句中：
#   引言 2027（I3：proposed … from 2027 → was finalized for MIPS from the 2027 performance year）；方法 Q1 的 15、15（M2：失败界限一句后加 "; the 2020 wording supports both[20]"）与新加的 2020；
#   讨论 2–5（D4：points → percentage points）。
# 原则同 U48–U62：数字的定义、来源与算法不变，只把预期文字换成 v15 的句子（新 id 以 _r24 结尾）；r24 新出现的数字只有 "the 2020 wording" 的 2020（年份，文献 20 的版本，同 m1_pub22 的出处）
DROP24 <- c("i_2027", "m1_fail", "d_p4p22")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP24 %in% ids), !any(grepl("_r24$", ids))); CK <- CK[!ids %in% DROP24]
# 引言（I3、F8）
add("i_2027_r24", "intro", "was finalized for MIPS from the 2027 performance year", "文献 8（CMS 2027 年医师费用表终版规则 CMS-1848-F 的公示版，FR Doc. 2026-22743；Appendix 1, Table Group A, measure A.9；同原 i_2027 的出处，R24 改引终版）", "citation")
# 方法 Q1（M2）
cons("m1_fail_r24", "m1", "exceed 15 (at least 15 as sensitivity;", c("15 minutes", "≥15"))                                 # 同原 m1_fail，句末改为分号
add("m1_2020w_r24", "m1", "the 2020 wording supports both", "protocol/external/SOURCES.md｜封面：Version 2020（文献 20；同 m1_pub22 的出处；R24 M2）", "date")
# 讨论（D4）
add("d_p4p_r24", "disc", "set this measure's scoring bands 2–5 percentage points apart", "文献 27（mpog.org/p4p，ASPIRE 计分卡；作者截图核实：2020 年 80/85/90，2021 年 80/85/87；同原 d_p4p22；R24 D4 只把 points 改为 percentage points）", "citation")
# 记录：新 id 与被替换的原 id
writeLines(c("新 id\t节\t预期文字", vapply(Filter(function(k) grepl("_r24$", k$id), CK), function(k) paste(k$id, k$sec, k$phrase, sep = "\t"), ""), "", paste("删去的原 id：", paste(DROP24, collapse = "、"))), file.path("manuscript", "_v15_build", "U64_v8c_anchor.txt"), useBytes = TRUE)
