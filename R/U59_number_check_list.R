# ---------- U59（R21 第 4 节）：V8c 清单补到 r21（R/U59_number_check.R 把本文件插入到 U50 清单之后、「运行核对」之前；原清单不改） ----------
# r21 只改写替换表中的 20 句。按 U50 清单在 r21 上先跑一次（12:02）：只有两条预期文字找不到，即 Q1b（r1_u30b20）与 D3b（d_cov18）；这两条按 r21 的句子重写，数字的定义、来源与算法不变（新 id 以 21 结尾）。
# Q2a、Q2b（两个 OR 移到 Q2 第 1 段）、A1、D1、D2、D7、K1–K3 的预期文字在新句中原样出现或不含数字，不用改；每句含哪些核对项写到 manuscript/_v12_build/U59_v8c_anchor.txt
DROP21 <- c("r1_u30b20", "d_cov18")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP21 %in% ids)); CK <- CK[!ids %in% DROP21]
# Q1b：结果 Q1 第 3 段（同原 r1_u30b20）
add("r1_u30b21", "r1", sprintf("Of the %d confirmation-cohort cases that lost the flag, %d became indeterminate.", fi + fn_, fi), "U30：U30_results_exact.md 表 A（人群 C，>15）｜肯定标记 → 无法判定、肯定标记 → 肯定不标记（同原 r1_u30b20）")
# D3b：讨论（同原 d_cov18）
cons("d_cov21", "disc", "at least 50% coverage", "50%")
# 记录：r21 的 20 处新句各含哪些核对项的预期文字（替换表取自 R/U59_text.R 的记录）
R59 <- readRDS(file.path("manuscript", "_v12_build", "U59_text_record.rds"))$J; ph59 <- vapply(CK, `[[`, "", "phrase"); id59 <- vapply(CK, `[[`, "", "id")
writeLines(vapply(seq_len(nrow(R59)), function(i) sprintf("%s\t%s", R59$id[i], paste(id59[vapply(ph59, function(p) grepl(p, R59$new[i], fixed = TRUE), TRUE)], collapse = ",")), ""),
  file.path("manuscript", "_v12_build", "U59_v8c_anchor.txt"), useBytes = TRUE)
