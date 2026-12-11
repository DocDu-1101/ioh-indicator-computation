# ============================================================
# U14 第 6 项（第一步）：模块 F 人群 P3、P4 的协变量缺失与最终人数（方案 v2 第 5 / 6 稿 §3.2；只看协变量，不读取任何结局）
# P3 = T8a MOVER 全库分析人群（全部版本、起点都能计算暴露者，8,292）；P4 = T8a VitalDB 全库（3,325）。人群由 load_full() 确定（同 T8a 与 U10_T5_components.R）
# 协变量（§3.2）：年龄、性别、ASA（三类）、log 手术时长。年龄、ASA、时长取自 T8a 队列表；性别另读：
#   MOVER patient_information 的 SEX（按 LOG_ID 去重保留第一条，同 R0）；VitalDB clinical_data 的 sex
# 规则（§3.2）：缺失 > 5% 的协变量在该人群的结局模型与工作模型中都不用；其余按完整病例处理
# 输出：output_safe/U14_P34_covariates.md（缺失比例与人数；计数 < 11 隐藏）
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U9b_lib_analysis.R"); source("U10_outcome_guard.R")
source("U14_T5_lib.R")
R <- lapply(c(P3 = "P3", P4 = "P4"), function(code) p34_covariates(code))
f1 <- function(x) sprintf("%.2f%%", 100 * x)
rows <- rbindlist(lapply(names(R), function(code) { r <- R[[code]]
  data.table(人群 = code, 协变量 = names(r$miss), 缺失人数 = vapply(r$miss_n, function(k) if (k > 0 && k < MIN_CELL) "<11" else format(k, big.mark = ","), ""),
             缺失比例 = vapply(seq_along(r$miss), function(i) if (r$miss_n[i] > 0 && r$miss_n[i] < MIN_CELL) "<11 例" else f1(r$miss[i]), ""),
             是否使用 = ifelse(r$miss > 0.05, "**不用（> 5%）**", "使用")) }))
nn <- rbindlist(lapply(names(R), function(code) { r <- R[[code]]
  data.table(人群 = code, 全部版本与起点可计算暴露 = format(r$n_all, big.mark = ","), 使用的协变量 = paste(r$use, collapse = "、"),
             因协变量缺失排除 = if (r$n_all - r$n_final > 0 && r$n_all - r$n_final < MIN_CELL) "<11" else format(r$n_all - r$n_final, big.mark = ","),
             最终人数 = format(r$n_final, big.mark = ",")) }))
md <- c("# U14 模块 F 人群 P3、P4：协变量缺失与最终人数（只看协变量）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U14_P34_covariates.R`（函数在 `U14_T5_lib.R`）"), "",
  "人群：T8a 全库分析人群中全部版本、全部起点都能计算暴露的病例（P3 MOVER，P4 VitalDB，同 U10_T5_components.R）。协变量与规则见方案 §3.2：缺失 > 5% 的协变量不用，其余按完整病例处理。", "",
  "## 缺失比例", "", mdt(rows), "", "## 最终人数", "", mdt(nn), "",
  "P3s、P4s 在每个重复中从上表的最终人群（P3、P4）里各抽 750 人。")
writeLines(md, file.path(OUT_DIR, "U14_P34_covariates.md")); message("完成：output_safe/U14_P34_covariates.md")
