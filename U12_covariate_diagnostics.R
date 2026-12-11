# ============================================================
# U12 第 7、8 项：协变量共线性诊断（方案 v2 第 3 稿 §2.6；只用协变量与暴露，不读取任何结局）
# 模型 × 队列：R0 全模型（MOVER R0 730；VitalDB 主要人群）、共同最小模型（同人群）、模块 A 模型（A-MOVER 320；A-VitalDB 738）
# 设计矩阵含该模型的暴露项：全模型为 rcs（节点 1.00 / 15.00 / 73.90，R0 位置）；共同最小模型与模块 A 模型为线性（每 10 分钟）
#   （v1.1 中 MOVER 共同最小模型的暴露取麻醉时间窗；这里用 R0 暴露，对协变量之间的共线性没有影响，对暴露项的 GVIF 有轻微差别）
# 报告：每项的 GVIF 与 GVIF^(1/(2·df))（自写，car 未安装；单元测试见 tests/test_U12.R）；Cramér's V；log 时长的 η²；条件数
# 规则（§2.6，只报告，不改模型）：任一协变量 GVIF^(1/(2·df)) > 2.24 → 模块 H、I 增加去掉该协变量的敏感性模型
# 输出：output_safe/U12_covariate_diagnostics.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U9_tools.R"); source("U9b_lib.R")
source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
KN <- c(1, 15, 73.9); THR <- 2.24
POP <- list(MOVER_R0 = pop_R0(), VitalDB_main = pop_VDB(), A_MOVER = pop_A("P1"), A_VitalDB = pop_A("P2"))
NP <- vapply(POP, nrow, integer(1))
add_expo <- function(d, spline) { d <- copy(d)
  if (spline) { B <- Hmisc::rcspline.eval(d$H1, knots = KN, inclx = TRUE); d[, `:=`(expo1 = B[, 1], expo2 = B[, 2])] } else d[, expo := H1 / 10]; d }
diag_model <- function(d, covs, spline) {
  d <- add_expo(d, spline); ex <- if (spline) c("expo1", "expo2") else "expo"
  DT <- design_terms(d, c(covs, ex)); a <- DT$assign; a[a %in% ex] <- "暴露"
  g <- gvif(DT$X, a)
  list(g = g, kappa = cond_number(DT$Xfull), n = nrow(d))
}
MODELS <- list(
  list(name = "R0 全模型", pops = c("MOVER_R0", "VitalDB_main"), covs = COV_FULL, spline = TRUE),
  list(name = "共同最小模型", pops = c("MOVER_R0", "VitalDB_main"), covs = COV_MIN, spline = FALSE),
  list(name = "模块 A 模型", pops = c("A_MOVER", "A_VitalDB"), covs = COV_A, spline = FALSE))
TERM_LAB <- c(age = "年龄", female = "女性", asa3 = "ASA（3 类）", proc = "手术类型", mis = "腔镜 / 机器人", log_dur = "log 手术时长",
              dx_htn = "高血压", dx_dm = "糖尿病", dx_ckd = "慢性肾病", dx_anemia = "贫血", 暴露 = "暴露（MAP<65 分钟）")
G <- list(); K <- list()
for (M in MODELS) for (p in M$pops) { r <- diag_model(POP[[p]], M$covs, M$spline)
  G[[length(G) + 1]] <- r$g[, .(模型 = M$name, 人群 = p, n = r$n, 项 = TERM_LAB[term], df, GVIF, GVIF_adj, 协变量 = term != "暴露")]
  K[[length(K) + 1]] <- data.table(模型 = M$name, 人群 = p, n = r$n, 条件数 = r$kappa) }
G <- rbindlist(G); K <- rbindlist(K)
flag <- G[协变量 == TRUE & GVIF_adj > THR]
# Cramér's V 与 η²
CV <- rbindlist(lapply(names(POP), function(p) { d <- POP[[p]]
  pr <- list(c("proc", "mis"), c("asa3", "dx_htn"), c("asa3", "dx_dm"), c("asa3", "dx_ckd"), c("asa3", "dx_anemia"), c("proc", "asa3"))
  rbindlist(lapply(pr, function(x) data.table(人群 = p, 变量对 = paste(TERM_LAB[x], collapse = " × "),
    V = if (all(x %in% names(d))) formatC(cramers_v(d[[x[1]]], d[[x[2]]]), format = "f", digits = 3) else "—（不在模块 A 模型中）"))) }))
ET <- rbindlist(lapply(names(POP), function(p) { d <- POP[[p]]
  data.table(人群 = p, 手术类型 = eta2(d$log_dur, d$proc), 入路 = eta2(d$log_dur, factor(d$mis)), ASA = eta2(d$log_dur, d$asa3),
             三者合计 = eta2(d$log_dur, d$proc, factor(d$mis), d$asa3)) }))
f3 <- function(x) formatC(x, format = "f", digits = 3)
POPLAB <- c(MOVER_R0 = "MOVER R0 队列", VitalDB_main = "VitalDB 主要人群", A_MOVER = "A-MOVER", A_VitalDB = "A-VitalDB")
md <- c("# U12 协变量共线性诊断（方案 v2 第 3 稿 §2.6；只用协变量与暴露，不读取任何结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U12_covariate_diagnostics.R`（函数在 `U12_lib.R`）"), "",
  sprintf("人群：MOVER R0 队列 %d 人；VitalDB 主要人群 %d 人（协变量与暴露完整）；A-MOVER %d 人；A-VitalDB %d 人。", NP[["MOVER_R0"]], NP[["VitalDB_main"]], NP[["A_MOVER"]], NP[["A_VitalDB"]]),
  "设计矩阵含各模型的暴露项（R0 全模型为限制性立方样条，节点 1.00 / 15.00 / 73.90；共同最小模型与模块 A 模型为线性）。GVIF 按 Fox & Monette（1992）：对不含截距的设计矩阵的相关矩阵 R，GVIF_j = det(R_jj)·det(R_−j−j) / det(R)；GVIF^(1/(2·df)) 与单自由度项的 √VIF 可比，2.24 ≈ √5。条件数：含截距的设计矩阵各列缩放为单位长度后的最大 / 最小奇异值之比（Belsley）。", "",
  "## 判断（§2.6 规则）", "",
  if (nrow(flag) == 0) sprintf("**没有任何协变量的 GVIF^(1/(2·df)) 超过 %.2f**（全部模型、全部人群中协变量的最大值为 %s：%s，%s，%s）。按 §2.6，不需要为模块 H、I 增加去掉协变量的敏感性模型。",
                               THR, f3(max(G[协变量 == TRUE]$GVIF_adj)), G[协变量 == TRUE][which.max(GVIF_adj)]$项, G[协变量 == TRUE][which.max(GVIF_adj)]$模型, POPLAB[G[协变量 == TRUE][which.max(GVIF_adj)]$人群])
  else paste0("**以下协变量 GVIF^(1/(2·df)) > 2.24，按 §2.6 需在模块 H、I 增加去掉该协变量的敏感性模型**：", paste(sprintf("%s（%s，%s，%s）", flag$项, flag$模型, POPLAB[flag$人群], f3(flag$GVIF_adj)), collapse = "；")),
  "", "## 1. GVIF", "")
for (M in MODELS) { x <- dcast(G[模型 == M$name], 项 ~ 人群, value.var = c("df", "GVIF", "GVIF_adj"))     # 手术类型的 df 两个队列不同（MOVER 5 组，VitalDB 3 组）
  ord <- match(x$项, TERM_LAB); x <- x[order(ord)]
  cols <- c("项", unlist(lapply(M$pops, function(p) c(paste0("df_", p), paste0("GVIF_", p), paste0("GVIF_adj_", p)))))
  x <- x[, cols, with = FALSE]; for (cc in grep("^GVIF", cols, value = TRUE)) set(x, j = cc, value = f3(x[[cc]]))
  setnames(x, cols[-1], unlist(lapply(M$pops, function(p) c(paste0(POPLAB[[p]], " df"), paste0(POPLAB[[p]], " GVIF"), paste0(POPLAB[[p]], " GVIF^(1/(2df))")))))
  md <- c(md, paste0("### ", M$name), "", mdt(x), "") }
md <- c(md, "## 2. 设计矩阵的条件数", "", mdt(K[, .(模型, 人群 = POPLAB[人群], n, 条件数 = sprintf("%.1f", 条件数))]), "",
  "常用参考：< 10 弱，10–30 中等，> 30 较强（Belsley）；条件数受协变量的量纲与截距影响，只作参考，方案没有据此设规则。", "",
  "## 3. 分类变量两两之间的 Cramér's V", "", mdt(dcast(CV, 变量对 ~ 人群, value.var = "V")[, c("变量对", names(POP)), with = FALSE][, setnames(.SD, names(POP), POPLAB[names(POP)])]), "",
  "## 4. log 手术时长被手术类型、入路、ASA 解释的比例（η²）", "", mdt(ET[, .(人群 = POPLAB[人群], 手术类型 = f3(手术类型), 入路 = f3(入路), ASA = f3(ASA), 三者合计 = f3(三者合计))]), "",
  "## 5. R0 中去掉手术时长或 ASA 的敏感性分析（第 8 项；只列名称，不重算）", "",
  "按 tag `v2-post-review-r1` 的全部 R0 脚本逐一检索（协变量集合、模型公式、估计表的标签）：", "",
  "| 分析 | 去掉了什么 | 结果所在文件 |", "| --- | --- | --- |",
  "| 次要结局：非回家出院的预设精简模型（暴露 + 年龄 + ASA + 结直肠 vs 其他 + 入路） | 手术时长（以及性别、合并症；手术类型合为两类） | output_safe/05_results.txt 第 6 节；tables/05_estimates.csv（Non-home discharge (reduced model)） |",
  "| 探索性：AKI 子集的未调整模型 | 全部协变量（含时长与 ASA） | output_safe/05_results.txt；tables/05_estimates.csv（AKI subset (unadjusted)） |",
  "",
  "R0 中**没有**以主要结局为对象、去掉手术时长或 ASA 的敏感性分析。与手术时长有关的 R0 分析都是改变时长的建模方式，而不是去掉时长：",
  "- 按手术时长三分位分层（05d_posthoc3.txt C 节；tables/05d_estimates.csv，Case duration tertile T1–T3）；",
  "- R6：rcs(log 时长, 4)、手术类型 × log 时长交互、按手术类型分层，以及 DAG（R6_confounding.txt；tables/R6_estimates.csv；R6_dag.txt）。",
  "",
  "R0 之后（不属于 R0）：模块 B 的「共同最小模型去掉 ASA」（两个队列，用户 2026-10-11 决定），结果在 output_safe/U6_moduleB_vitaldb.md 与 U8_results.md。",
  "因此方案第 3 稿 §2.6 中「R0 sensitivity analyses that omit it are not repeated」一句与 R0 不符，见 U12_待决定.md。")
writeLines(md, file.path(OUT_DIR, "U12_covariate_diagnostics.md")); message("完成：output_safe/U12_covariate_diagnostics.md")
