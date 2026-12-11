# ============================================================
# 投稿前审查 阶段 6：混杂与变量时序
# A. DAG（dagitty）：核对主模型调整集是否与 DAG 一致（两种情形：手术复杂度不可观测 / 以时长完全代表复杂度）
# B. 【post hoc，投稿前审查时新增，结果已知后制定；定义已于运行前写入 deviations.md】
#    rcs(log 时长, 4)；手术类型 × log 时长交互；按手术类型分层
# 只输出汇总：output_safe/R6_confounding.txt、tables/R6_estimates.csv、R6_dag.txt
# ============================================================
source("config.R")
need_pkgs(c("dagitty", "rms"))
suppressPackageStartupMessages({ library(dagitty); library(rms) })
rep_ <- open_report(file.path(OUT_DIR, "R6_confounding.txt"))
w <- rep_$w
w("混杂与变量时序（投稿前审查阶段 6）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))

# ---------- A. DAG ----------
# 节点：术前混杂（Age, Sex, ASA, Comorb, ProcType, Approach）、未测量的病情严重度 Severity、
#       手术复杂度 Complexity（不可直接观测，Duration 为其代理）、暴露 IOH、
#       术中治疗反应/中介（Vasopressor, Fluids, BloodLoss, Transfusion）、结局 LOS
dag_txt <- '
dag {
  Age [pos="0,0"]  Sex [pos="0,1"]  ASA [pos="0,2"]  Comorb [pos="0,3"]  ProcType [pos="0,4"]  Approach [pos="0,5"]
  Severity [latent, pos="1,-1"]  Complexity [latent, pos="1,6"]  Duration [pos="2,6.5"]
  IOH [exposure, pos="3,2.5"]  LOS [outcome, pos="6,2.5"]
  BloodLoss [pos="3,5"]  Fluids [pos="4,4"]  Vasopressor [pos="4,1"]  Transfusion [pos="5,5"]
  Age -> IOH  Age -> LOS  Age -> ASA  Age -> Comorb
  Sex -> LOS
  ASA -> IOH  ASA -> LOS
  Comorb -> ASA  Comorb -> IOH  Comorb -> LOS
  Severity -> ASA  Severity -> IOH  Severity -> LOS  Severity -> ProcType
  ProcType -> Approach  ProcType -> Complexity  ProcType -> IOH  ProcType -> LOS
  Approach -> Complexity  Approach -> IOH  Approach -> LOS
  Complexity -> Duration  Complexity -> BloodLoss  Complexity -> IOH  Complexity -> LOS
  Duration -> IOH
  BloodLoss -> IOH  BloodLoss -> Transfusion  BloodLoss -> LOS
  IOH -> Vasopressor  IOH -> Fluids  IOH -> LOS
  Vasopressor -> LOS  Fluids -> LOS  Transfusion -> LOS
}'
g <- dagitty(dag_txt)
writeLines(dag_txt, file.path(OUT_DIR, "R6_dag.txt"))
main_set <- c("Age", "Sex", "ASA", "Comorb", "ProcType", "Approach", "Duration")
w("\n## A. DAG 与调整集")
w("DAG 代码见 output_safe/R6_dag.txt（同时写入 FIGURE_SPEC.md）。主模型调整集：", paste(main_set, collapse = ", "))
w("说明：「Duration -> IOH」表示累计暴露分钟数随手术时间延长而增加（机会效应）；低血压本身也可能延长手术（IOH -> Duration），",
  "DAG 不允许环，这一方向在正文中作为过度调整的可能性说明。")
w("\n情形 1：复杂度与病情严重度均不可观测（latent）")
w("  主模型调整集是否为有效调整集：", isAdjustmentSet(g, main_set))
as1 <- adjustmentSets(g, type = "minimal")
w("  最小充分调整集：", if (length(as1)) paste(sapply(as1, paste, collapse = ", "), collapse = " | ") else "无（存在不可阻断的后门路径）")
pth <- paths(g, "IOH", "LOS", Z = main_set, limit = 100000)
op <- pth$paths[pth$open & !grepl("^IOH ->", pth$paths)]
w("  在主调整集下仍开放的后门路径（共 ", length(op), " 条；全部路径 ", length(pth$paths), " 条）：")
for (p in op) w("    ", p)
g2 <- g; latents(g2) <- "Severity"
w("\n情形 2：假设手术复杂度可被观测（例如时长完全代表复杂度；把 Complexity 视为已调整），病情严重度仍不可观测")
w("  主调整集 + Complexity 是否有效：", isAdjustmentSet(g2, c(main_set, "Complexity")))
g3 <- g; latents(g3) <- character(0)
w("\n情形 3：所有变量均可观测（理想情况）")
as3 <- adjustmentSets(g3, type = "minimal")
w("  最小充分调整集：", paste(sapply(as3, paste, collapse = ", "), collapse = " | "))
w("  主调整集 + Complexity + Severity 是否有效：", isAdjustmentSet(g3, c(main_set, "Complexity", "Severity")))
w("  若再加入中介（Vasopressor/Fluids/Transfusion）：是否仍为总效应的有效调整集：",
  isAdjustmentSet(g3, c(main_set, "Complexity", "Severity", "Vasopressor")))
w("\n结论：在该 DAG 下，主模型调整集只有在「复杂度和病情严重度都能被充分测量」时才足够；",
  "手术时长只是复杂度的不完全代理，ASA 和合并症只是病情严重度的不完全代理，因此存在残余混杂。",
  "升压药、补液、输血位于 IOH 之后的路径上，调整它们会阻断部分效应（过度调整），不能估计总效应。")

# ---------- B. post hoc ----------
w("\n## B. 【post hoc，投稿前审查时新增，结果已知后制定】手术时长与术式")
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
a[, `:=`(log_dur = log(case_min), x10 = min_below65 / 10)]
a <- droplevels(a)
dd <- datadist(a); options(datadist = "dd")
BASE <- c("age", "female", "asa3", "mis", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")
lin <- function(rhs, d = a) { g <- glm(as.formula(paste("primary ~ x10 +", rhs)), data = d, family = binomial)
  b <- unname(coef(g)["x10"]); se <- sqrt(vcov(g)["x10", "x10"]); list(g = g, r = c(or = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se), p = 2 * pnorm(-abs(b / se)))) }
spl_p <- function(rhs) { f <- lrm(as.formula(paste("primary ~ rcs(min_below65, 3) +", rhs)), data = a); an <- anova(f); an[grep("^min_below65", rownames(an))[1], "P"] }
EST <- list()
add <- function(lab, r, n, ev, ps = NA, extra = "") {
  w(sprintf("  %s：n = %s，事件 %s，每 10 分钟 OR %.2f（%.2f–%.2f），P = %.3f%s%s", lab, fmt_n(n), fmt_n(ev), r["or"], r["lo"], r["hi"], r["p"],
            if (!is.na(ps)) sprintf("；样条整体 P = %.3f", ps) else "", extra))
  EST[[length(EST) + 1]] <<- data.table(section = "R6_posthoc", label = lab, unit = "per 10 min", or = r["or"], lo = r["lo"], hi = r["hi"], p = r["p"],
                                        n = n, events = ev, p_spline = ps, note = paste("post hoc (pre-submission review)", extra)) }
rhs0 <- paste(c(BASE, "proc", "log_dur"), collapse = " + ")
m0 <- lin(rhs0); add("主模型（核对）", m0$r, nrow(a), sum(a$primary), spl_p(rhs0))
rhs1 <- paste(c(BASE, "proc", "rcs(log_dur, 4)"), collapse = " + ")
m1 <- lin(rhs1); add("时长改为 rcs(log 时长, 4)", m1$r, nrow(a), sum(a$primary), spl_p(rhs1))
rhs2 <- paste(c(BASE, "proc * log_dur"), collapse = " + ")
m2 <- lin(rhs2); lr <- anova(m0$g, m2$g, test = "LRT")
add("加入手术类型 × log 时长", m2$r, nrow(a), sum(a$primary), spl_p(rhs2),
    sprintf("；交互项似然比检验 P = %.3f（%d 自由度）", lr$`Pr(>Chi)`[2], lr$Df[2]))
a[, strat := fifelse(proc_group == "结直肠", "结直肠", fifelse(proc_group == "胰腺", "胰腺", "其他（胃、食管、肝胆）"))]
w("\n  按手术类型分层（层内用其余协变量；「其他」层保留 proc 区分胃/食管/肝胆）：")
for (s in c("结直肠", "胰腺", "其他（胃、食管、肝胆）")) {
  d <- droplevels(a[strat == s])
  rhs <- paste(c(BASE, if (s == "其他（胃、食管、肝胆）") "proc", "log_dur"), collapse = " + ")
  r <- tryCatch(lin(rhs, d)$r, error = function(e) c(or = NA, lo = NA, hi = NA, p = NA))
  add(paste0("分层：", s), r, nrow(d), sum(d$primary))
}
w("  注意：分层后各层事件数较少，每自由度事件数低，估计不稳定；这些分析只用于检查手术时长与术式的残余混杂，不作为主要证据。")
fwrite(rbindlist(EST, fill = TRUE), file.path(OUT_DIR, "tables", "R6_estimates.csv"))
rep_$close()
