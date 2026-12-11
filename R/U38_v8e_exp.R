# ---------- U38a：V8e 预设的增改（由 R/U38_v8e_check.R 在 U37 的增改之后读入；原脚本不改） ----------
# r14 第 2 处：BP-02 一句改写；S11.5 的节标题改为「Distance from the 15-minute limit in indeterminate cases …」（第 1.2 节第 10 项）
setcue("too short for MPOG's gap measure BP-02", "we used to approximate MPOG's gap measure BP-02")
setkw("we used to approximate MPOG's gap measure BP-02", "### S11.5 Minutes needed to change indeterminate classifications, and intervals between readings (post hoc)", "### S11.5 Distance from the 15-minute limit in indeterminate cases, and intervals between readings (post hoc)")
# Table 1 的脚注新加一句（第 1.2 节第 1 项），引用 S7
EXP <- c(EXP, list(list(s = "S7", cue = "outcomes O3 and O4 were not computed for the discovery cohort", kw = c("## S7. Definitions by cohort", "Used only for the discovery-cohort reference values of the protocol (post hoc analogues)."))))
