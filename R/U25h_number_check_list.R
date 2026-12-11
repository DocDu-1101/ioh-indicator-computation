# ---------- U25h：核对清单的增改（R/U25h_number_check.R 把本文件插入到 U25g 清单之后、「运行核对」之前；原脚本不改） ----------
# r12 改写了 4 条预设所在的句子（指令第 0 节第 3、4、9、10 处）：删去旧预设，按 r12 的写法重写，数值的算法与来源不变（变量取自 U25f、U25g 的清单）
# 第 5、7 处（8.8 → 8.7）不需要改预设：U25g 的预设本来就按结果写成 8.7
DROP12 <- c("r1_u35a", "r1_u34", "r3_u32", "d_u35s")
ids <- vapply(CK, `[[`, "", "id"); stopifnot(all(DROP12 %in% ids)); CK <- CK[!ids %in% DROP12]
add("r1_u35a12", "r1", sprintf("the unflagged proportion under the specification approximation was %s%% and %s%%, and %s%% and %s%% of all cases were unflagged regardless of uncovered time",
    f1(100 * ev35("MOVER", "m1", "rate")), f1(100 * ev35("VDB", "m1", "rate")), f1(100 * ev35("MOVER", "m1", "lb")), f1(100 * ev35("VDB", "m1", "lb"))), paste(SRC35, "｜第 1 种的 rate 与 lb（肯定不标记 / 全部病例）"))
add("r1_u3412", "r1", sprintf("Post hoc, indeterminate cases fell a median of %s minutes short of the 15-minute limit (5 or fewer in %s%%), and in %s%% the longest interval between readings was 5–10 minutes",
    fmin(U34A$D_中位数), f0(100 * U34A$D_le5 / U34A$无法判定), f0(100 * U34K$L_5_10 / U34K$无法判定)),
    "U34：derived_local/U34/run1/U34_C_A.csv（规格组合｜全部｜D 中位数、D ≤5 / 无法判定）与 U34_C_B_key.csv（全部｜最长间隔 >5 且 ≤10 / 无法判定）；5 与 5–10 为计划 protocol/U34_plan.md 的分组")
add("r3_u3212", "r3", sprintf("Post hoc, unadjusted ORs were larger (CH1 %s, %s–%s", f2(u1$or), f2(u1$lo), f2(u1$hi)), "U32：derived_local/U32/run1/U32_unadjusted.csv｜CH1｜or、lo、hi（两次运行逐字节相同）")
add("d_u35s12", "disc", sprintf("database-wide in MOVER (post hoc) these were %s%%, %s%% and %s%%", f1(100 * m1M$flag / m1M$n), f1(100 * m1M$noflag / m1M$n), f1(100 * m1M$indet / m1M$n)), paste(SRC35, "｜第 1 种｜肯定标记、肯定不标记、无法判定 / n"))
# ---------- 运行核对 ----------
