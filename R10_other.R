# ============================================================
# 投稿前审查 阶段 10：其他结果的核查（诊断性，不改变任何估计）
# 【post hoc 诊断，投稿前审查时新增；定义已于运行前写入 deviations.md（commit 3a01388）】
# A. E 值：手算核对 rare = FALSE 的换算
# B. rms::validate（B = 200）：表观与乐观校正的 Dxy/C、校准斜率与截距
# C. 影响点 46 例 vs 其余的特征
# D. g 计算对比水平的暴露分布支持
# 只输出汇总：output_safe/R10_other.txt、tables/R10_*.csv
# ============================================================
source("config.R")
need_pkgs(c("rms", "EValue"))
suppressPackageStartupMessages(library(rms))
rep_ <- open_report(file.path(OUT_DIR, "R10_other.txt"))
w <- rep_$w
w("其他结果核查（投稿前审查阶段 10）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
setorder(a, LOG_ID)
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
a[, `:=`(log_dur = log(case_min), x10 = min_below65 / 10)]
COVS <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")
m <- droplevels(a)
dd <- datadist(m); options(datadist = "dd")
fml <- function(expo) as.formula(paste("primary ~", paste(c(expo, COVS), collapse = " + ")))

# ---------- A ----------
w("\n## A. E 值核对（常见结局：RR ≈ √OR，再按 VanderWeele & Ding 公式）")
g_lin <- glm(fml("x10"), data = m, family = binomial)
b <- coef(g_lin)["x10"]; se <- sqrt(vcov(g_lin)["x10", "x10"])
or <- exp(b); lo <- exp(b - 1.96 * se)
ev_hand <- function(o) { rr <- sqrt(o); rr + sqrt(rr * (rr - 1)) }
e_pkg <- EValue::evalues.OR(or, lo, exp(b + 1.96 * se), rare = FALSE)
w(sprintf("OR %.4f（下限 %.4f）；手算 E 值 %.4f / %.4f；EValue 包（rare = FALSE）%.4f / %.4f",
          or, lo, ev_hand(or), ev_hand(lo), e_pkg["E-values", "point"], e_pkg["E-values", "lower"]))
w("若误用 rare = TRUE（RR ≈ OR）：", sprintf("%.4f", EValue::evalues.OR(or, lo, exp(b + 1.96 * se), rare = TRUE)["E-values", "point"]),
  "（会高估 E 值）")
w("代码中全部 evalues.OR 调用（05 第 390 行、05b 第 125 行、05d 第 79 行）均为 rare = FALSE。")

# ---------- B ----------
w("\n## B. 主样条模型的内部验证（rms::validate，自助法 200 次）")
f <- lrm(fml("rcs(min_below65, 3)"), data = m, x = TRUE, y = TRUE)
set.seed(20261009)
v <- validate(f, B = 200)
vt <- data.table(index = rownames(v), apparent = v[, "index.orig"], optimism = v[, "optimism"], corrected = v[, "index.corrected"])
vt <- vt[index %in% c("Dxy", "R2", "Intercept", "Slope", "Emax", "B")]
vt <- rbind(vt, data.table(index = "C (= Dxy/2 + 0.5)", apparent = vt[index == "Dxy"]$apparent / 2 + .5, optimism = vt[index == "Dxy"]$optimism / 2,
                           corrected = vt[index == "Dxy"]$corrected / 2 + .5))
w(table_text(vt[, .(指标 = index, 表观 = sprintf("%.3f", apparent), 乐观 = sprintf("%.3f", optimism), 校正后 = sprintf("%.3f", corrected))]))
w("说明：05c 的校准曲线与平均绝对误差 0.015 来自 rms::calibrate（B = 200，乐观校正）；Hosmer–Lemeshow 检验基于表观（未校正）预测。")
fwrite(vt, file.path(OUT_DIR, "tables", "R10_validate.csv"))

# ---------- C ----------
w("\n## C. 影响点（线性模型暴露系数 |dfbetas| > 2/√n）")
dfb <- dfbetas(g_lin)[, "x10"]; flag <- abs(dfb) > 2 / sqrt(nrow(m))
w("被标记：", fmt_n(sum(flag)), " / ", fmt_n(nrow(m)), "；去掉后 n = ", fmt_n(sum(!flag)))
cmp <- function(lab, x, cont = TRUE) {
  f1 <- x[flag]; f0 <- x[!flag]
  if (cont) data.table(特征 = lab, 影响点 = sprintf("%.0f (%.0f-%.0f)", median(f1), quantile(f1, .25), quantile(f1, .75)),
                       其余 = sprintf("%.0f (%.0f-%.0f)", median(f0), quantile(f0, .25), quantile(f0, .75)))
  else data.table(特征 = lab, 影响点 = paste0(fmt_n(sum(f1 == 1)), " (", fmt_pct(sum(f1 == 1), length(f1)), "%)"),
                  其余 = paste0(fmt_n(sum(f0 == 1)), " (", fmt_pct(sum(f0 == 1), length(f0)), "%)")) }
T <- rbind(cmp("MAP<65 分钟，中位 (IQR)", m$min_below65), cmp("年龄", m$age), cmp("手术时长（分钟）", m$case_min),
           cmp("主要结局", m$primary, FALSE), cmp("女性", m$female, FALSE), cmp("腔镜/机器人", m$mis, FALSE),
           cmp("胰腺手术", as.integer(m$proc_group == "胰腺"), FALSE), cmp("有创监测", as.integer(m$bp_source == "有创动脉"), FALSE))
w(table_text(T))
w("影响点中：暴露高（>30 分钟）且无结局的 ", fmt_n(sum(flag & m$min_below65 > 30 & m$primary == 0)),
  "；暴露高且有结局的 ", fmt_n(sum(flag & m$min_below65 > 30 & m$primary == 1)),
  "；暴露低（≤5 分钟）且有结局的 ", fmt_n(sum(flag & m$min_below65 <= 5 & m$primary == 1)))
w("解读：dfbetas 规则会挑出「把系数往两个方向拉」的病例；去掉后 OR 变大，说明被去掉的病例中把系数往下拉的更多，并不能证明结果稳健。")

# ---------- D ----------
w("\n## D. g 计算对比水平的数据支持")
x <- m$min_below65
w(sprintf("暴露分布：0 分钟 %.1f%%；>0–15 %.1f%%；>15–30 %.1f%%；>30–60 %.1f%%；>60 %.1f%%；P90 = %.0f，P95 = %.0f 分钟",
          100 * mean(x == 0), 100 * mean(x > 0 & x <= 15), 100 * mean(x > 15 & x <= 30), 100 * mean(x > 30 & x <= 60), 100 * mean(x > 60),
          quantile(x, .9), quantile(x, .95)))
w("对比定义：每名患者的协变量保持不变，把暴露分别设为 0、15、30、60 分钟，用模型预测风险再平均（标准化风险）；风险差 = 两个设定之间平均风险的差。",
  "「每增加 10 分钟的平均风险差」= 每人在自身实际暴露上加 10 分钟后预测风险变化的平均。CI：1,000 次非参数自助（重抽样病例、重拟合模型；样条节点固定为全样本节点），百分位法。")
w("60 分钟约在第 90 百分位；这些对比是模型外推下的「假想设定」，不对应可识别的干预（低血压不是可直接指定的处理），只用于把 OR 换算成绝对风险尺度。")
rep_$close()
