# ============================================================
# T8a（v2.1）报告 4：全库 T2 误差来源（定义同 U9_T2_error_sources.R；只用暴露数据与协变量）
#   平移 / 压缩 / 排序（均值差、SD 比、Spearman、Kendall、W 对 X 的截距与斜率）；按参照发作长度分解的丢失分钟；λc 与 λ粗
#   λc 的协变量：年龄、ASA 三类、专科、入路、log 时长（按专科分组时去掉专科）；λc 只是近似
# 全库、「术后住院 ≥1 天」子集、按专科（人数 ≥30）；与第一批（U9_T2 的表）对比
# 输出：output_safe/U9b_T8a_T2.md；output_safe/U9_tables/U9b_T8a_T2_*.csv
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U9b_lib_analysis.R")
CO <- Filter(Negate(is.null), list(MOVER = load_full("MOVER"), VitalDB = load_full("VitalDB")))
f2 <- function(d, digs) { d <- copy(d); for (cc in names(digs)) set(d, j = cc, value = ifelse(is.na(d[[cc]]), "NA", formatC(d[[cc]], format = "f", digits = digs[[cc]]))); d }
DG <- list(均值差 = 2, SD比 = 3, Spearman = 3, Kendall = 3, 截距 = 2, 斜率 = 3)
F21 <- fread(file.path(U9_DIR, "U9_T2_shift_scale_rank.csv"), encoding = "UTF-8")[起点 == "平均"]
F24 <- fread(file.path(U9_DIR, "U9_T2_lambda_c.csv"), encoding = "UTF-8")[起点 == "平均"]
md <- c("# U9b T8a：全库误差来源 T2（只用血压数据与协变量）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U9b_T8a_report_T2.R`（定义同 `U9_T2_error_sources.R`）"), "",
  "X = 参照的 MAP<65 累计分钟，W = 版本的（各自观察时间）。「平均」= 各起点结果的算术平均。专科：MOVER 为关键词粗分类（**未经人工核对**），VitalDB 为 optype；人数 <30 的专科，以及 MOVER 中为防止相减而在专科人数表里隐藏的专科，不单独报告。「术后住院 ≥1 天」只用作子集筛选。λc 只是回归校准的近似（logistic 模型中未必成立），留待后续模拟研究检验。", "")
if (!length(CO)) md <- c(md, "**两个全库队列都未完成，见 U9b_待决定.md。**")
for (nm in names(CO)) { C <- CO[[nm]]
  SH <- t2_shift(C); fwrite(SH, file.path(U9_DIR, paste0("U9b_T8a_T2_shift_", nm, ".csv")))
  CL <- subset_cohort(C, C$los)
  SHL <- t2_shift(CL)[起点 == "平均"]
  LO <- t2_lost(C); LOL <- t2_lost(CL); fwrite(rbind(LO[, 人群 := "全库"], LOL[, 人群 := "术后住院 ≥1 天"]), file.path(U9_DIR, paste0("U9b_T8a_T2_lost_", nm, ".csv")))
  LA <- t2_lambda(C); LAL <- t2_lambda(CL)
  sp <- spec_reportable(C)   # 人数 ≥30；MOVER 另须在专科人数表中公开显示
  SPS <- rbindlist(lapply(sp, function(s) { Cs <- subset_cohort(C, C$spec == s)
    cbind(专科 = s, 例数 = n_safe(Cs$n, C$mover), t2_shift(Cs)[起点 == "平均", .(版本, 均值差, SD比, Spearman)], t2_lambda(Cs, use_spec = FALSE)[, .(lambda_c, lambda_crude)]) }))
  SPL <- rbindlist(lapply(sp, function(s) { Cs <- subset_cohort(C, C$spec == s); l <- t2_lost(Cs)
    l[发作长度 == "<3 分钟", .(专科 = s, 版本, `<3 分钟发作占丢失分钟` = 占全部丢失分钟, `<3 分钟发作被丢失的比例` = 该类被丢失的比例)] }))
  fwrite(SPS, file.path(U9_DIR, paste0("U9b_T8a_T2_by_spec_", nm, ".csv")))
  first <- merge(F21[队列 == nm, .(版本, 均值差, SD比, Spearman)], F24[队列 == nm, .(版本, lambda_c, lambda_crude)], by = "版本")
  full <- merge(SH[起点 == "平均", .(版本, 均值差, SD比, Spearman)], LA[, .(版本, lambda_c, lambda_crude)], by = "版本")
  fl <- merge(SHL[, .(版本, 均值差, SD比, Spearman)], LAL[, .(版本, lambda_c, lambda_crude)], by = "版本")
  CMP <- rbind(first[, 人群 := "第一批"], full[, 人群 := "全库"], fl[, 人群 := "全库，术后住院 ≥1 天"])
  setcolorder(CMP, "人群"); setorder(CMP, 版本, 人群)
  md <- c(md, paste0("## ", nm, sprintf("（全库 %s 例；术后住院 ≥1 天 %s 例）", format(C$n, big.mark = ","), format(CL$n, big.mark = ","))), "",
    "### 起点平均：第一批、全库与子集对比", "", mdt(f2(CMP, list(均值差 = 2, SD比 = 3, Spearman = 3, lambda_c = 3, lambda_crude = 3))), "",
    "### 全库：平移、压缩与排序（逐起点）", "", mdt(f2(SH, DG)), "",
    "### 全库：丢失分钟按参照发作长度分解（起点平均；分钟数为全体合计）", "", mdt(LO[, !"人群"]), "",
    "### 术后住院 ≥1 天子集：丢失分钟分解", "", mdt(LOL[, !"人群"]), "",
    "### 全库：λc（协变量条件化）与 λ粗", "", mdt(f2(LA, list(lambda_c = 3, lambda_crude = 3))), "",
    "### 按专科（起点平均）", "", if (nrow(SPS)) mdt(f2(SPS, list(均值差 = 2, SD比 = 3, Spearman = 3, lambda_c = 3, lambda_crude = 3))) else "（没有人数 ≥30 的专科）", "",
    "### 按专科：短于 3 分钟的发作", "", if (nrow(SPL)) mdt(SPL) else "", "")
}
writeLines(md, file.path(OUT_DIR, "U9b_T8a_T2.md"))
message("完成：output_safe/U9b_T8a_T2.md")
