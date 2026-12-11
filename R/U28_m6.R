# ============================================================
# U28 模块 M 第 6 项（OSF v3.0 §5 item 6）：MOVER（R0、人群 C）与 VitalDB 并列（R/U28_lib_m.R::m6_assemble）；定性，不做检验
# 读 R/U28_m.R 在同一 U28_OUT 目录写出的 CSV；输出 M6_side_by_side.csv
# ============================================================
source("config.R"); source("R/U28_lib_m.R"); source("R/U28_data.R")
mode <- u28_mode()
L <- lapply(setNames(c("R0", "C", "VDB"), c("R0", "C", "VDB")), function(p) lapply(setNames(nm = c("item1", "item2", "item3_vs_spec", "item3_paths")), function(f) fread(u28_out(sprintf("M_%s_%s.csv", p, f)))))
fwrite(m6_assemble(L), u28_out("M6_side_by_side.csv"))
u28_done("M6")
