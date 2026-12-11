# ============================================================
# T8a（v2.1）报告 3：全库 T1 阈值可迁移性（规则、指标、bootstrap、判定标准都与第一批 U9_T1_transport.R 相同；只用暴露数据）
# 设置：跨队列（MOVER 全库推导 → VitalDB 全库验证；反之）；队列内 50/50（种子 20261009）；另在「术后住院 ≥1 天」子集中做同样四种设置
# 按专科：由另一个队列的全库推导并锁定的规则，用于本队列各专科，报告 κ（起点平均，点估计；人数 <30 不报告）
# 只有一个队列完成时：只做该队列的队列内验证
# 输出：output_safe/U9b_T8a_T1.md；output_safe/U9_tables/U9b_T8a_T1*.csv
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U9b_lib_analysis.R")
CM <- load_full("MOVER"); CV <- load_full("VitalDB")
settings <- function(M, V, tag) {
  s <- list()
  if (!is.null(M) && !is.null(V)) s <- c(s, list(list(lab = paste0(tag, "跨队列：MOVER 推导 → VitalDB 验证"), der = M, val = V),
                                                list(lab = paste0(tag, "跨队列：VitalDB 推导 → MOVER 验证"), der = V, val = M)))
  if (!is.null(M)) { h <- split_half(M); s <- c(s, list(list(lab = paste0(tag, "队列内：MOVER 50/50"), der = h$der, val = h$val))) }
  if (!is.null(V)) { h <- split_half(V); s <- c(s, list(list(lab = paste0(tag, "队列内：VitalDB 50/50"), der = h$der, val = h$val))) }
  s
}
S_all <- settings(CM, CV, "全库，")
S_los <- settings(if (!is.null(CM)) subset_cohort(CM, CM$los), if (!is.null(CV)) subset_cohort(CV, CV$los), "术后住院 ≥1 天，")
RES <- rbindlist(lapply(c(S_all, S_los), function(S) { message(format(Sys.time(), "%H:%M:%S"), " ", S$lab); run_setting(S$lab, S$der, S$val) }))
fwrite(RES, file.path(U9_DIR, "U9b_T8a_T1.csv"))
BYS <- NULL
if (!is.null(CM) && !is.null(CV)) {
  gM <- spec_reportable(CM); gV <- spec_reportable(CV)   # 可单独报告的专科（人数 ≥30；MOVER 另须在人数表中公开显示）
  BYS <- list(MOVER = kappa_by_group(CV, CM, gM), VitalDB = kappa_by_group(CM, CV, gV))
  fwrite(BYS$MOVER, file.path(U9_DIR, "U9b_T8a_T1_by_spec_MOVER.csv")); fwrite(BYS$VitalDB, file.path(U9_DIR, "U9b_T8a_T1_by_spec_VitalDB.csv"))
}
# 与第一批的判定个数对比
F1 <- fread(file.path(U9_DIR, "U9_T1_transport.csv"), encoding = "UTF-8")
cnt <- function(d, lab) d[规则 != "参考：不换算（c = t）", .N, by = .(设置 = sub("^(全库|术后住院 ≥1 天)，", "", 设置), 判定)][, 来源 := lab][]
CMP <- dcast(rbind(cnt(F1, "第一批"), cnt(RES[grepl("^全库", 设置)], "全库"), cnt(RES[grepl("^术后住院", 设置)], "全库，术后住院 ≥1 天")),
             设置 + 判定 ~ 来源, value.var = "N", fill = 0)
VT <- dcast(RES[规则 != "参考：不换算（c = t）"], 设置 + 规则 + 版本 ~ t, value.var = "判定"); setnames(VT, as.character(TS), paste0("t = ", TS))
show_cols <- c("版本", "t", "规则", "版本阈值_各起点", "参照阳性_起点平均", unname(LABM[MET]), "判定")
md <- c("# U9b T8a：全库阈值可迁移性 T1（只用血压数据）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U9b_T8a_report_T1.R`（规则、指标与判定同 `U9_T1_transport.R`）"), "",
  sprintf("人群：MOVER 全库有创队列 %s 例，VitalDB 全库有创队列 %s 例（可定义模块 A 窗口者）。规则在推导样本中确定并锁定；验证样本中按患者 bootstrap 2,000 次（种子 20261009），指标取起点平均。",
          if (is.null(CM)) "（未完成）" else format(CM$n, big.mark = ","), if (is.null(CV)) "（未完成）" else format(CV$n, big.mark = ",")),
  "**判定标准（未改动）**：κ ≥ 0.80 且灵敏度、特异度都 ≥ 0.90 →「可迁移」；0.60 ≤ κ < 0.80，或 κ ≥ 0.80 但灵敏度或特异度 < 0.90 →「部分可迁移」；κ < 0.60 →「不可迁移」。验证样本为 MOVER 时，比例的分子或补数 <11 则隐藏，判定仍按点估计。「术后住院 ≥1 天」只用作子集筛选。", "",
  "## 1. 判定个数：第一批与全库对比（每个设置 4 个版本 × 5 个阈值 × 2 种规则 = 40 个组合）", "", mdt(CMP), "",
  "## 2. 逐个组合的判定", "", mdt(VT), "")
md <- c(md, "## 3. 验证样本中的一致性指标（起点平均，95% CI）", "")
for (s in unique(RES$设置)) md <- c(md, paste0("### ", s), "", mdt(RES[设置 == s, ..show_cols]), "")
md <- c(md, "## 4. 按专科的 κ（规则由另一队列的全库推导并锁定；起点平均，点估计；正文只列 t = 15 与 30，全部见 U9_tables）", "",
  if (is.null(BYS)) "（需要两个队列都完成）" else c("### MOVER（关键词粗分类，未经人工核对）", "", mdt(BYS$MOVER[t %in% c(15, 30)]), "", "### VitalDB（optype）", "", mdt(BYS$VitalDB[t %in% c(15, 30)])))
writeLines(md, file.path(OUT_DIR, "U9b_T8a_T1.md"))
message("完成：output_safe/U9b_T8a_T1.md")
