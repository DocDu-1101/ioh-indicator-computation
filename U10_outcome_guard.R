# ============================================================
# 方案 v2（模块 E）的结局保护（2026-10-12；方案 v2 登记之前写成）
# 模块 E 代码只允许三种运行模式（环境变量 U10E_MODE）：
#   permuted  （默认）：结局在患者间整体随机置换，全部数值输出打码
#   simulated ：不读取真实结局；结局按设定的模型模拟
#   real      ：真实结局，必须同时设置 U_REAL_OUTCOME=YES_AFTER_OSF_V2（方案 v2 登记之后才设置）；
#               v1.1 的口令 YES_AFTER_OSF 或任何其他取值都会被拦截
# 冻结的 U_outcome_guard.R（v1.1）不改动；它只认 YES_AFTER_OSF，因此设置 v2 口令不会放开 v1.1 的代码
# ============================================================
U_REAL_V2 <- identical(Sys.getenv("U_REAL_OUTCOME"), "YES_AFTER_OSF_V2")
u10_mode <- function() {
  m <- Sys.getenv("U10E_MODE", "permuted")
  if (!m %in% c("permuted", "simulated", "real")) stop("U10E_MODE 只能是 permuted、simulated 或 real：", m)
  if (m == "real" && !U_REAL_V2) stop("模块 E 使用真实结局须设置 U_REAL_OUTCOME=YES_AFTER_OSF_V2（方案 v2 登记之后）；当前未设置或取值不对，已拦截")
  m
}
# analysis_data.csv 中的结局列（同 05_main_analysis.R 的 OUT_COLS）；非 real / permuted 模式下不得读取
OUTCOME_COLS_ANALYSIS <- c("primary", "death", "post_los", "los_grp", "los_p75", "los_prolonged", "nonhome",
                           "aki_eval", "aki", "aki_stage", "aki23", "base_cr", "max_cr48", "max_cr7", "n_post_cr")
# U14：双次运行（方案 v2 §6）用。设置了 U14_RESULT_DIR 时，把全精度的结果对象另存到该目录（本地 derived_local 之下，由 U14_double_run.ps1 指定），
# 供两次独立运行之间逐项比较；不设置时什么也不做。比较脚本只报告差值，不打印数值本身
u14_save <- function(obj, name) { d <- Sys.getenv("U14_RESULT_DIR"); if (!nzchar(d)) return(invisible(FALSE))
  dir.create(d, showWarnings = FALSE, recursive = TRUE); f <- file.path(d, paste0(name, ".rds")); saveRDS(obj, paste0(f, ".tmp")); file.rename(paste0(f, ".tmp"), f); invisible(TRUE) }
