# ============================================================
# U27 r2 共用函数（2026-10-22 18:00）：按登记方案的术式分组重跑确认方案 C1 的把握度模拟（只用模拟结局；人群 C 只用暴露与协变量）
#   tag u27-power-r1 的代码（R/U27_lib.R）原样载入，不改（它也是 v3-prereal-freeze 附录 E 所列的冻结文件）
#   唯一的改动：核心集的术式分组 big 由 r1 的「胃肠 577、泌尿 477、妇科 593、其他 43」改为登记方案 §4 Covariates 的四大类映射
#     （八组 → 胃肠、泌尿、子宫切除、廓清/减瘤/HIPEC，台数 577 / 477 / 413 / 223；与 R/U28_lib_c1.R 的 BIG4_OF 相同，tests/test_U27r2.R 核对）
#   完整集（八组）、O1 的组截距（八组）、O2 与 O3 的生成都不用 big，所以不受影响
# ============================================================
source("R/U27_lib.R")
G8_R2 <- c("结直肠", "上消化道", "肝胆胰", "膀胱切除", "肾或肾输尿管切除", "前列腺切除", "子宫切除", "廓清/减灭/HIPEC")
BIG4_R2 <- c("胃肠", "泌尿", "子宫切除", "廓清/减瘤/HIPEC")
BIG4_OF_R2 <- setNames(c("胃肠", "胃肠", "胃肠", "泌尿", "泌尿", "泌尿", "子宫切除", "廓清/减瘤/HIPEC"), G8_R2)
BIG4_N_R2 <- setNames(c(577L, 477L, 413L, 223L), BIG4_R2)
make_design_r1 <- make_design
make_design <- function(d) {
  d <- copy(d); stopifnot(all(d$g8 %in% G8_R2))
  d[, big := factor(unname(BIG4_OF_R2[g8]), levels = BIG4_R2)]
  stopifnot(identical(as.integer(table(d$big)), unname(BIG4_N_R2)))                  # 登记方案的台数：577 / 477 / 413 / 223
  make_design_r1(d) }
