# ============================================================
# U 系列关联分析的结局保护（补充方案 §7：OSF 登记之前不得在真实结局上运行任何 U 模块关联）
# - 默认：试跑模式。结局在患者间整体随机打乱（同一个排列应用到该数据集的全部结局列），
#         报告中所有由模型或结局得到的数字都被遮蔽为「▪」，只保留样本量、结构与运行状态（收敛失败数等）。
# - 只有设置环境变量 U_REAL_OUTCOME=YES_AFTER_OSF 才使用真实结局并输出真实数值（OSF 登记完成、用户确认之后）。
# ============================================================
U_REAL <- identical(Sys.getenv("U_REAL_OUTCOME"), "YES_AFTER_OSF")
U_MODE_LABEL <- if (U_REAL) "真实结局" else "试跑：结局已在患者间整体随机打乱，所有数值已遮蔽、无意义"

# 对 d 的结局列 cols 应用同一个随机排列（试跑模式）；真实模式原样返回
guard_outcome <- function(d, cols, seed = 20261011) {
  if (U_REAL) return(d)
  d <- copy(d)
  set.seed(seed)
  perm <- sample.int(nrow(d))
  for (cc in cols) set(d, j = cc, value = d[[cc]][perm])
  attr(d, "outcome_shuffled") <- TRUE
  d
}
# 数值输出：试跑模式一律遮蔽
fx <- function(x, d = 2) if (!U_REAL) rep("▪", length(x)) else ifelse(is.na(x), "NA", formatC(x, format = "f", digits = d))
fci <- function(est, lo, hi, d = 2) if (!U_REAL) rep("▪ (▪–▪)", length(est)) else sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f)"), est, lo, hi)
fp <- function(p) if (!U_REAL) rep("▪", length(p)) else ifelse(is.na(p), "NA", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
flab <- function(x) if (!U_REAL) rep("▪", length(x)) else x   # 由结果决定的文字标签（如重复性分类）
# U6_RUN_TAG（2026-10-11 新增）：只改变报告文件名，用于复核运行，避免覆盖主运行的输出
u_report_path <- function(stem) { tag <- Sys.getenv("U6_RUN_TAG", "")
  file.path("output_safe", paste0(if (U_REAL) "" else "U6_dryrun_", if (nzchar(tag)) paste0(tag, "_") else "", stem)) }
u_header <- function(title) c(paste0("# ", title), "", paste0("**模式：", U_MODE_LABEL, "**"), "",
  if (!U_REAL) c("> 这是代码试跑。结局在患者间整体随机打乱，任何数值都没有意义，已全部遮蔽；本文件只用于检查代码能否运行、输出格式是否正确。", "") else character())
