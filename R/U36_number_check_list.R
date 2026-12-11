# ---------- U36：核对清单的增改（R/U36_number_check.R 把本文件插入到 U25h 清单之后、「运行核对」之前；原脚本不改） ----------
# r13 改写了 3 条预设所在的句子：两处只是美式拼写（artifact、anesthetics），一处是 bootstrap 的写法（指令第 0 节第 3 条）。删去旧预设，按 r13 的写法重写，数值的算法与来源不变（变量取自 U25e、U25g 的清单）
DROP13 <- c("r2_u29d11", "r1_u3311", "r1_u35n")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP13 %in% ids)); old13 <- CK[ids %in% DROP13]; CK <- CK[!ids %in% DROP13]
re13 <- function(o, id, a, b) { stopifnot(grepl(a, o$phrase, fixed = TRUE)); add(id, o$sec, sub(a, b, o$phrase, fixed = TRUE), o$source, o$kind, o$support, o$count) }   # 只改拼写，其余照旧
for (o in old13) {
  if (o$id == "r1_u3311") re13(o, "r1_u3313", "the artefact rule of the 2020 public version", "the artifact rule of the 2020 public version")
  if (o$id == "r1_u35n") re13(o, "r1_u35n13", "adult anaesthetics in MOVER", "adult anesthetics in MOVER")
}
# bootstrap：VitalDB 两项对比（方法 A）的重抽失败数为 0（U29d 第 5、6 项对比；标题由文件读出核对）
udh <- UD[grepl("^\\*\\*.*contrast\\*\\*$", UD)]; stopifnot(length(udh) == 6, all(grepl("VitalDB", udh[5:6])), !any(grepl("VitalDB", udh[1:4])))
stopifnot(sum(failA[5:6]) == 0)
add("r2_u29d13", "r2", sprintf("a fractional-random-weight bootstrap, with no failed resamples in VitalDB, or merging ASA 3–5 moved interval limits by at most %s percentage points", f1(max(c(dA, dB)))),
    "U29d：manuscript/_supp_parts/U29d_results_exact.md｜方法 A 的重抽失败数：VitalDB 两项对比各 0（6 项对比共 1 次，在发现队列）；方法 A 与方法 B 相对登记结果的变化，取两者的最大绝对值")
# 新增：U35 的区间说明中的 24.8%（MOVER 有 2 台及以上手术的患者 / 患者数；U35_finalize 的 PAT，同表 A 中「patients with ≥2 operations」一格）
PATM <- e35$PAT[db == "MOVER"]; stopifnot(nrow(PATM) == 1, PATM$cases == 49956L)
add("m1_u35pat", "m1", sprintf("which treat operations as independent (%s%% of MOVER patients contributed more than one)", f1(100 * PATM$multi / PATM$patients)),
    paste(SRC35, "｜PAT（MOVER）：2 台及以上手术的患者 / 患者（同 U35 表 A「patients with ≥2 operations」）"))
# 新增：VitalDB 中聚合使「肯定不标记」的比例由 51.8% 降到 45.3%（第 1 种与第 5 种的 lb = 肯定不标记 / 全部病例）
add("r1_u35agg", "r1", sprintf("although aggregation lowered the VitalDB proportion unflagged regardless of uncovered time from %s%% to %s%%", f1(100 * ev35("VDB", "m1", "lb")), f1(100 * ev35("VDB", "m5", "lb"))),
    paste(SRC35, "｜VitalDB 第 1 种与第 5 种的 lb（肯定不标记 / 全部病例：1,835 / 3,544 与 1,605 / 3,544）"))
# 新增：Methods 第 3 节新加的事后分析清单中的「2020」（公开版的年份，同 r1_pub2020b）
add("m3_pub2020", "m3", "the 2020 public rules", "protocol/external/SOURCES.md｜封面：Version 2020（文献 20）", "date")
# ---------- 运行核对 ----------
