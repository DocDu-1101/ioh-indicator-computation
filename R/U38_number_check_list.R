# ---------- U38a：核对清单的增改（R/U38_number_check.R 把本文件插入到 U36 清单之后、「运行核对」之前；原脚本不改） ----------
# r14 改写了相容性比值一句（指令第 1.1 节）：范围对应「三个被确认的假设与复合结局」（CH1、CH2、CH3a 与 O4），并单列 CH3b。删去旧预设，按 r14 重写；数值仍由 C1_estimates.csv 读出
ids <- vapply(CK, `[[`, "", "id"); stopifnot("r3_cr11" %in% ids); CK <- CK[ids != "r3_cr11"]
crs4 <- vapply(c("CH1", "CH2", "CH3a", "O4"), function(h) es(h, "compat_ratio"), 0)
add("r3_cr14", "r3", sprintf("Ratios of confirmation to discovery ORs were %s–%s for the three confirmed hypotheses and the composite (CH1 %s, %s–%s) and %s for the exploratory CH3b estimate",
    f2(min(crs4)), f2(max(crs4)), f2(es("CH1", "compat_ratio")), f2(es("CH1", "compat_lo")), f2(es("CH1", "compat_hi")), f2(es("CH3b", "compat_ratio"))),
    "C1_estimates.csv｜CH1、CH2、CH3a、O4｜compat_ratio（最小–最大）；CH1 的 compat_ratio、compat_lo、compat_hi；CH3b 的 compat_ratio")
# r14 第 2 处：BP-02 的间隔标准「>10 分钟」（公开版说明的规则，不是结果）
add("r1_bp02_14", "r1", "below the >10-minute gap criterion we used to approximate MPOG's gap measure BP-02", "protocol/external/SOURCES.md｜MPOG SDF Appendix 2（Version 2020，文档第 9–10 页）BP-02：两次读数相隔超过 10 分钟记为间隔（补充材料 S11.5 表 B 的注）", "citation")
# ---------- 运行核对 ----------
