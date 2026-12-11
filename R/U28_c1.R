# ============================================================
# U28 模块 C1 驱动（OSF v3.0 §4）：Rscript R/U28_c1.R
#   masked：结局量（住院小时、院内死亡、去向、回手术室）在病人之间整体打乱（c_permute，固定种子）之后才形成 O1–O4；输出写到 u28_masked/ 之下，不看
#   real（U29，登记之后）：不打乱
#   次要分析 5 用同一 U28_OUT 目录中 R/U28_m.R 写出的规格分钟（M_C_cases.csv）
# 输出：C1_*.csv、C1.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/U24b_lib.R")
source("R/U28_lib_c1.R"); source("R/U28_data.R")
mode <- u28_mode()
d <- load_C(); DS <- c_design(d)
Q <- mover_quantities(d$LOG_ID); if (mode == "masked") Q <- c_permute(Q)
oc <- c_outcomes(Q, d$g8)
mc <- fread(u28_out("M_C_cases.csv"), select = c("LOG_ID", "spec_H"), colClasses = list(character = "LOG_ID")); specH <- mc$spec_H[match(d$LOG_ID, mc$LOG_ID)]
r <- c1_analyze(DS, oc$Y, specH)
fw <- function(x, f) fwrite(x, u28_out(f))
fw(r$est, "C1_estimates.csv"); fw(data.table(hyp = names(r$sets), set = r$sets), "C1_sets.csv"); fw(oc$cnt, "C1_outcome_counts.csv")
fw(r$aic, "C1_aic.csv"); fw(r$spline, "C1_spline.csv"); fw(r$i30, "C1_i30.csv"); fw(r$subgroup, "C1_subgroups.csv"); fw(r$specexp, "C1_spec_exposure.csv")
fw(r$evalue, "C1_evalues.csv"); fw(r$excl33, "C1_excl33.csv")
writeLines(c(sprintf("# 模块 C1（%s 模式）", mode), "", "结果见同目录的 CSV（C1_estimates.csv：四个假设与 O4 的状态、调整集、方法、事件数、估计值与相容性）。"), u28_out("C1.md"))
u28_done("C1")
