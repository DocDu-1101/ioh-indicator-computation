# ============================================================
# T8a（v2.1）报告 2：全库测量误差（U5 式，共同观测时间上；只用暴露数据）
# 整体：逐版本、逐起点的完整表（患者 bootstrap 2,000 次，种子 20261009）；按专科与「术后住院 ≥1 天」子集：起点平均的摘要（点估计）
# 与第一批对比：同一函数作用于 U5 已保存的第一批共同时间指标（320 / 745 例）
# 专科亚组：人数 ≥30 才报告（MOVER 另按 <11 规则）
# 输出：output_safe/U9b_T8a_measurement.md；output_safe/U9_tables/U9b_T8a_measurement_*.csv
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U9b_lib_analysis.R")
CO <- Filter(Negate(is.null), list(MOVER = load_full("MOVER"), VitalDB = load_full("VitalDB")))
FIRST <- list(MOVER = c(readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds")), mover = TRUE), VitalDB = c(readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds")), mover = FALSE))
md <- c("# U9b T8a：全库测量误差（只用血压数据）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U9b_T8a_report_measurement.R`（定义同 `U5_moduleA_measurement.R`）"), "",
  "误差 = 版本 − 参照（MAP<65 累计分钟），只在两者共同观测的时间上计算；参照：MOVER 为 R1，VitalDB 为 R-hi。MOVER 的比例在分子或其补数 <11 时隐藏。专科：MOVER 为手术名称关键词粗分类（**未经人工核对**），VitalDB 为 optype；人数 <30 的专科，以及 MOVER 中为防止相减而在专科人数表里隐藏的专科，不单独报告。「术后住院 ≥1 天」只用作子集筛选。", "")
if (!length(CO)) md <- c(md, "**两个全库队列都未完成，见 U9b_待决定.md。**")
for (nm in names(CO)) { C <- CO[[nm]]
  D <- measure_detail(C, with_ci = TRUE); fwrite(D, file.path(U9_DIR, paste0("U9b_T8a_measurement_", nm, ".csv")))
  first_s <- measure_summary(FIRST[[nm]], sprintf("第一批（%d 例）", uniqueN(FIRST[[nm]]$common$LOG_ID)))
  sub <- list(measure_summary(C, sprintf("全库（%s 例）", format(C$n, big.mark = ","))), first_s,
              measure_summary(subset_cohort(C, C$los), sprintf("全库，术后住院 ≥1 天（%s 例）", format(sum(C$los), big.mark = ","))))
  sp <- spec_reportable(C)   # 人数 ≥30；MOVER 另须在专科人数表中公开显示
  spec_s <- rbindlist(lapply(sp, function(s) measure_summary(subset_cohort(C, C$spec == s), paste0("专科：", s))))
  fwrite(rbind(rbindlist(sub), spec_s), file.path(U9_DIR, paste0("U9b_T8a_measurement_summary_", nm, ".csv")))
  md <- c(md, paste0("## ", nm), "",
    "### 起点平均的摘要：全库、第一批与「术后住院 ≥1 天」子集", "", mdt(rbindlist(sub)), "",
    "### 起点平均的摘要：按专科", "", if (nrow(spec_s)) mdt(spec_s) else "（没有人数 ≥30 的专科）", "",
    "### 全库：逐版本、逐起点（95% CI 来自患者 bootstrap）", "",
    mdt(D[, .(版本, 起点, 例数, 共同观测分钟_中位, 有符号误差_均值CI, 平均绝对误差_CI, 误差_中位IQR, 误差_P5至P95)]), "",
    mdt(D[, .(版本, 起点, 至少15分钟错分, 参照0版本非0, 参照非0版本0, AUC65_有符号误差均值, TWA65_有符号误差均值, 最长段_有符号误差均值, 最长段_平均绝对误差)]), "")
}
writeLines(md, file.path(OUT_DIR, "U9b_T8a_measurement.md"))
message("完成：output_safe/U9b_T8a_measurement.md")
