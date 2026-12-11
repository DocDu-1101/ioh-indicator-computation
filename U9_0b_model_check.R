# ============================================================
# v2.1 第一批 0b：核心模型核对（2026-10-11，U 模块真实结果已知后，事后核对；见 deviations.md）
# 对象：R0 主模型（MOVER，样条，n = 730）、VitalDB 主要全模型（样条，n = 1,326）、两边的共同最小模型（线性；MOVER 用麻醉时间窗）
# 不是新的结局模型：模型设定、人群、节点与已报告的完全相同，只是重新表达（手算 Wald、似然比检验、由基函数复算对比）。
#   1. 暴露项系数与协方差子矩阵；手算 Wald χ² = b'V⁻¹b 与 P，与 rms::anova 及报告值比较；另报似然比检验
#   2. 由 rcs 基函数与协方差矩阵复算 10/30/60 vs 0 分钟对比（估计值与 SE），与 rms::contrast 及报告值比较；
#      另给 60 vs 15、30 vs 10 分钟（仅用于解释，不作推断）
#   3. 暴露分组人数（MOVER 计数 <11 隐藏，并防止相减得出小格子）
#   4. 稿件数值一致性矩阵：由 U9_0b_ms_matrix.R 生成（output_safe/U9_tables/U9_0b_ms_matrix.csv），本脚本只汇总
# 结局保护：默认试跑（结局打乱、估计值遮蔽）；真实结局须在单次进程中设置 U_REAL_OUTCOME=YES_AFTER_OSF
# 输出：output_safe/U9_0b_model_check.md（试跑时为 U6_dryrun_U9_0b_model_check.md）；内部数值存 derived_local/U6_internal/
# ============================================================
source("config.R")
need_pkgs(c("arrow", "rms"))
suppressPackageStartupMessages({ library(arrow); library(rms) })
source("R_exposure_engine.R"); source("U_vitaldb_prep.R"); source("U_outcome_guard.R"); source("U_retry.R"); source("U9_tools.R")
options(width = 220)
T0 <- as.POSIXct("2000-01-01", tz = "UTC"); Z975 <- qnorm(0.975)
fit <- function(f) retry_or_stop(f)
CHK <- list()                                                          # 核对记录：项目、比较对象、差、是否一致
chk <- function(obj, what, x, y, tol, tol_rel = 0) {
  ok <- same_num(x, y, tol, tol_rel)
  CHK[[length(CHK) + 1]] <<- data.table(对象 = obj, 比较 = what, 最大绝对差 = if (length(x) == length(y)) sprintf("%.1e", max(abs(as.numeric(x) - as.numeric(y)))) else "长度不同",
                                       容差 = if (tol_rel > 0) sprintf("相对 %.0e", tol_rel) else sprintf("%.0e", tol), 结果 = if (ok) "一致" else "**不一致**")
  invisible(ok)
}
chk_disp <- function(obj, what, shown, value, digits) {
  ok <- same_disp(shown, value, digits)
  CHK[[length(CHK) + 1]] <<- data.table(对象 = obj, 比较 = what, 最大绝对差 = sprintf("报告 %s；重算 %s", shown, sprintf(paste0("%.", digits, "f"), value)),
                                       容差 = sprintf("%d 位小数", digits), 结果 = if (ok) "一致" else "**不一致**")
  invisible(ok)
}
f4 <- function(x, d = 4) if (!U_REAL) "▪" else formatC(x, format = "f", digits = d)
fe <- function(x) if (!U_REAL) "▪" else formatC(x, format = "e", digits = 3)

# ================= 数据：MOVER（同 05_main_analysis.R 与 U6_moduleB_vitaldb.R） =================
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
KNOTS_M <- Hmisc::rcspline.eval(a$min_below65, nk = 3, knots.only = TRUE)     # 模块 B 的写法：全部分析数据（= R0 主模型节点，下文核对）
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character", select = "LOG_ID"))
info <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM", "AN_START_DATETIME", "AN_STOP_DATETIME"),
                     colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
a <- a[LOG_ID %in% cand$LOG_ID & LOG_ID %in% info$LOG_ID]                      # 05 中与候选表、患者信息表的合并（只起筛选作用）
setorder(a, LOG_ID)
a <- guard_outcome(a, "primary")
a[, `:=`(asa3 = factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5")),
         proc = factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆")), log_dur = log(case_min))]
COVS <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")
m <- droplevels(a[complete.cases(a[, c("primary", "min_below65", COVS), with = FALSE])])
dd <- datadist(m); options(datadist = "dd")

# ---------- 1–2. R0 主模型 ----------
spline_block <- function(f, f0, xname, knots, obj, rep_p = NULL, rep_ct = NULL) {
  cf <- coef(f); j <- grep(paste0("^", xname, "'*$"), names(cf))
  b <- cf[j]; V <- vcov(f)[j, j]
  wd <- wald_chi2(b, V)
  an <- anova(f); ra <- an[grep(paste0("^", xname), rownames(an))[1], ]
  chk(obj, "手算 Wald χ² vs rms::anova", wd["chi2"], ra["Chi-Square"], 1e-8)
  chk(obj, "手算 Wald P vs rms::anova", wd["p"], ra["P"], 1e-12)
  if (!is.null(rep_p)) chk(obj, "手算 Wald P vs 已报告（全精度内部值）", wd["p"], rep_p, 1e-10)
  LR <- unname(f$stats["Model L.R."] - f0$stats["Model L.R."]); lr_p <- pchisq(LR, length(j), lower.tail = FALSE)
  lv <- c(10, 30, 60, 60, 30); rf <- c(0, 0, 0, 15, 10)
  hc <- rcs_contrast(lv, rf, knots, b, V)
  ct <- contrast(f, setNames(list(lv), xname), setNames(list(rf), xname))
  chk(obj, "手算对比（log OR）vs rms::contrast", hc[, "est"], ct$Contrast, 1e-10)
  chk(obj, "手算对比 SE vs rms::contrast", hc[, "se"], ct$SE, 1e-10)
  if (!is.null(rep_ct)) {
    chk(obj, "手算 10/30/60 vs 0 的 log OR vs 已报告（全精度内部值）", hc[1:3, "est"], rep_ct[, 1], 1e-10)
    chk(obj, "手算 10/30/60 vs 0 的 SE vs 已报告 CI 反推的 SE", hc[1:3, "se"], (rep_ct[, 3] - rep_ct[, 2]) / (2 * Z975), 1e-10)
  }
  list(b = b, V = V, wald = wd, LR = LR, lr_p = lr_p, ct = cbind(a = lv, ref = rf, hc), rms_ct = ct, n = nrow(f$x) %||% f$stats["Obs"])
}
`%||%` <- function(x, y) if (is.null(x)) y else x
f_main <- fit(function() lrm(as.formula(paste("primary ~ rcs(min_below65, 3) +", paste(COVS, collapse = " + "))), data = m, x = TRUE, y = TRUE))
f_main0 <- fit(function() lrm(as.formula(paste("primary ~", paste(COVS, collapse = " + "))), data = m, x = TRUE, y = TRUE))
knots_main <- f_main$Design$parms$min_below65
chk("MOVER R0 主模型", "样条节点：模型内 vs 全部分析数据按 rms 默认规则重算", knots_main, KNOTS_M, 1e-12)
IB <- readRDS(u_internal_path_real <- file.path("derived_local", "U6_internal", "real_moduleB_vitaldb.rds"))   # 已报告值（全精度，只读）
ct_mat <- function(F) do.call(rbind, lapply(F$ct, function(z) as.numeric(z)))
R0 <- spline_block(f_main, f_main0, "min_below65", knots_main, "MOVER R0 主模型", rep_p = IB$FM_r0$p, rep_ct = ct_mat(IB$FM_r0))
# R0 输出文件中的报告值（05_estimates.csv 的 P；05_dose_response.csv 的 OR 与 CI，文件为 7 位有效数字）
est <- fread(file.path(OUT_DIR, "tables", "05_estimates.csv"))
chk("MOVER R0 主模型", "手算 Wald P vs 05_estimates.csv", R0$wald["p"], est[section == "primary_spline"][1]$p, 0, 1e-7)
drc <- fread(file.path(OUT_DIR, "tables", "05_dose_response.csv"))[match(c(10, 30, 60), x)]
chk("MOVER R0 主模型", "手算 10/30/60 vs 0 的 OR vs 05_dose_response.csv", exp(R0$ct[1:3, "est"]), drc$or, 0, 1e-6)
chk("MOVER R0 主模型", "手算 10/30/60 vs 0 的 95% CI vs 05_dose_response.csv", c(exp(R0$ct[1:3, "est"] - Z975 * R0$ct[1:3, "se"]), exp(R0$ct[1:3, "est"] + Z975 * R0$ct[1:3, "se"])),
    c(drc$lo, drc$hi), 0, 1e-6)
chk("MOVER R0 主模型", "n 与事件数（730 / 183）", c(nrow(m), sum(m$primary)), c(730, 183), 0)

# ---------- MOVER 麻醉时间窗暴露与共同最小模型（同 U6_moduleB_vitaldb.R） ----------
info[, `:=`(an_s = parse_dt(AN_START_DATETIME), an_e = parse_dt(AN_STOP_DATETIME))]
raw <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), "\\.parquet$", full.names = TRUE),
                        function(p) as.data.table(read_parquet(p))), fill = TRUE)[LOG_ID %in% a$LOG_ID]
bpm <- prep_bp_rows(raw); rm(raw); invisible(gc())
m_an <- bp_metrics(bpm, info[LOG_ID %in% a$LOG_ID, .(LOG_ID, win_start = an_s, win_end = an_e)][!is.na(win_start) & !is.na(win_end) & win_end > win_start], carry = 15)
rm(bpm); invisible(gc())
am <- merge(a, m_an[, .(LOG_ID, x_an = min_below)], by = "LOG_ID")
am[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
am <- am[complete.cases(am[, c("primary", "x_an", COVS), with = FALSE])]
COV_MIN_M <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm")
lin_block <- function(d, xvar, covs, obj, rep_b) {
  g <- fit(function() glm(as.formula(paste0("primary ~ I(", xvar, " / 10) + ", paste(covs, collapse = " + "))), data = d, family = binomial))
  g0 <- fit(function() glm(as.formula(paste0("primary ~ ", paste(covs, collapse = " + "))), data = d, family = binomial))
  b <- coef(g)[2]; V <- vcov(g)[2, 2, drop = FALSE]
  wd <- wald_chi2(b, V); LR <- g0$deviance - g$deviance
  chk(obj, "手算 Wald P vs glm 的 z 检验 P", wd["p"], coef(summary(g))[2, 4], 1e-12)
  chk(obj, "系数与 SE vs 已报告（全精度内部值）", c(b, sqrt(V)), rep_b, 1e-10)
  lv <- c(10, 30, 60, 60, 30); rf <- c(0, 0, 0, 15, 10)
  ct <- cbind(a = lv, ref = rf, est = b * (lv - rf) / 10, se = sqrt(V[1, 1]) * abs(lv - rf) / 10)
  list(b = b, V = V, wald = wd, LR = LR, lr_p = pchisq(LR, 1, lower.tail = FALSE), ct = ct, n = nrow(d), ev = sum(d$primary))
}
MM <- lin_block(am, "x_an", COV_MIN_M, "MOVER 共同最小模型（麻醉时间窗）", IB$bM_min)
chk("MOVER 共同最小模型（麻醉时间窗）", "n（730）", MM$n, 730, 0)

# ================= VitalDB（同 U6_moduleB_vitaldb.R 的 pop_data / fit_pop） =================
LOC <- "vitaldb_local"
sens <- fread(file.path(LOC, "cohort_r2_sens_ids.csv"))
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)[caseid %in% sens$caseid]
cv <- vitaldb_covariates(cs)
rd <- as.data.table(read_parquet(file.path(LOC, "bp_readings_r2.parquet")))[caseid %in% sens$caseid]
winV <- cv[, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))][!is.na(win_start) & !is.na(win_end) & win_end > win_start]
rdm <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
eV <- bp_metrics(rdm[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE, source = fifelse(src == "art", "有创动脉", "无创袖带"))], winV, carry = 15)
rm(rd, rdm); invisible(gc())
COV_V <- c("age_num", "female", "asa3", "proc", "mis", "log_dur", "htn", "dm", "ckd", "anemia")
COV_MIN_V <- c("age_num", "female", "asa3", "proc", "mis", "log_dur", "htn", "dm")
d <- merge(cv, sens[pop == "主分析（参照）", .(caseid, grp)], by = "caseid")
d <- vitaldb_outcome(d, "grp")
d <- merge(d, eV[, .(caseid = as.integer(LOG_ID), x = min_below, bp_source)], by = "caseid")
d[, proc := factor(grp, levels = intersect(c("结直肠", "胃", "胰腺", "肝胆", "食管", "小肠"), unique(grp)))]
d <- guard_outcome(d, c("primary", "post_los", "death", "los_prolonged", "day14"))
dV <- d[complete.cases(d[, c("primary", "x", COV_V), with = FALSE])]
covsV <- COV_V[vapply(COV_V, function(v) length(unique(na.omit(dV[[v]]))) > 1, logical(1))]
dd <- datadist(as.data.frame(dV[, c("x", covsV), with = FALSE])); options(datadist = "dd")
f_v <- fit(function() lrm(as.formula(paste("primary ~ rcs(x, KNOTS_M) +", paste(covsV, collapse = " + "))), data = dV, x = TRUE, y = TRUE))
f_v0 <- fit(function() lrm(as.formula(paste("primary ~", paste(covsV, collapse = " + "))), data = dV, x = TRUE, y = TRUE))
VF <- spline_block(f_v, f_v0, "x", KNOTS_M, "VitalDB 主要全模型", rep_p = IB$FM$p, rep_ct = ct_mat(IB$FM))
chk("VitalDB 主要全模型", "n（1,326）", nrow(dV), 1326, 0)
VM <- lin_block(dV, "x", COV_MIN_V, "VitalDB 共同最小模型", IB$bV_min)
# 与 U8_results.md 中的显示值比较（3 位小数 P；2 位小数 OR 与 CI）
if (U_REAL) {
  chk_disp("VitalDB 主要全模型", "样条整体 P vs U8_results.md（0.358）", "0.358", VF$wald["p"], 3)
  ors <- exp(cbind(VF$ct[1:3, "est"], VF$ct[1:3, "est"] - Z975 * VF$ct[1:3, "se"], VF$ct[1:3, "est"] + Z975 * VF$ct[1:3, "se"]))
  shown <- rbind(c("1.03", "0.87", "1.23"), c("1.12", "0.77", "1.64"), c("1.30", "0.84", "2.04"))
  for (i in 1:3) for (j in 1:3) chk_disp("VitalDB 主要全模型", sprintf("%d vs 0 的 %s vs U8_results.md", c(10, 30, 60)[i], c("OR", "下限", "上限")[j]), shown[i, j], ors[i, j], 2)
  chk_disp("MOVER 共同最小模型（麻醉时间窗）", "每 10 分钟 OR vs U8_results.md（1.104）", "1.104", exp(MM$b), 3)
  chk_disp("VitalDB 共同最小模型", "每 10 分钟 OR vs U8_results.md（1.056）", "1.056", exp(VM$b), 3)
}

# ================= 3. 暴露分组人数 =================
expo_counts <- function(x, k3, mover) {
  br <- c(c0 = 0, c1 = 10, c2 = 15, c3 = 30, c4 = 60, c5 = k3)
  cells <- c(z = sum(x == 0), a = sum(x > 0 & x < 10), b = sum(x >= 10 & x < 15), c = sum(x >= 15 & x < 30),
             d = sum(x >= 30 & x < 60), e = sum(x >= 60 & x < k3), f = sum(x >= k3))
  stopifnot(sum(cells) == length(x))
  Q <- list(`0` = "z", `>0 且 <15` = c("a", "b"), `15 至 <73.9（第 2 至第 3 节点）` = c("c", "d", "e"), `≥73.9（≥第 3 节点）` = "f",
            `≥10` = c("b", "c", "d", "e", "f"), `≥30` = c("d", "e", "f"), `≥60` = c("e", "f"))
  if (mover) suppress_counts(cells, Q) else setNames(format(vapply(Q, function(s) sum(cells[s]), numeric(1)), big.mark = ",", trim = TRUE), names(Q))
}
EXP <- rbind(
  data.table(人群 = "MOVER R0 主模型（入/出手术室窗，n = 730）", t(expo_counts(m$min_below65, KNOTS_M[3], TRUE))),
  data.table(人群 = "MOVER 共同最小模型（麻醉时间窗，n = 730）", t(expo_counts(am$x_an, KNOTS_M[3], TRUE))),
  data.table(人群 = "VitalDB 主要全模型与共同最小模型（n = 1,326）", t(expo_counts(dV$x, KNOTS_M[3], FALSE))))
# U8 已报告的 VitalDB ≥10/≥30/≥60（675 / 204 / 50）
chk("VitalDB 主要全模型", "暴露 ≥10/≥30/≥60 人数 vs U8_results.md（675/204/50）", c(sum(dV$x >= 10), sum(dV$x >= 30), sum(dV$x >= 60)), c(675, 204, 50), 0)

# ================= 报告 =================
u_save_internal("U9_0b", list(R0 = R0[c("b", "V", "wald", "LR", "lr_p", "ct")], VF = VF[c("b", "V", "wald", "LR", "lr_p", "ct")],
                              MM = MM[c("b", "V", "wald", "LR", "lr_p", "ct")], VM = VM[c("b", "V", "wald", "LR", "lr_p", "ct")], knots = KNOTS_M))
mdt <- function(dt) { cols <- names(dt); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                                           apply(dt, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
coef_tab <- function(B, lab) {
  nm <- names(B$b); V <- as.matrix(B$V)
  data.table(模型 = lab, 项 = nm, 系数 = f4(B$b, 6), SE = f4(sqrt(diag(V)), 6),
             协方差子矩阵行 = vapply(seq_along(nm), function(i) paste(vapply(V[i, ], function(z) fe(z), ""), collapse = "，"), ""))
}
test_tab <- function(B, lab, df) data.table(模型 = lab, 自由度 = df, `Wald χ²（手算 b'V⁻¹b）` = f4(B$wald["chi2"], 3), Wald_P = f4(B$wald["p"], 4),
                                           `似然比 χ²` = f4(B$LR, 3), 似然比_P = f4(B$lr_p, 4))
ct_tab <- function(B, lab, spline) data.table(模型 = lab, 对比 = sprintf("%g vs %g 分钟", B$ct[, "a"], B$ct[, "ref"]),
  用途 = if (spline) c("报告值复算", "报告值复算", "报告值复算", "仅用于解释，不作推断", "仅用于解释，不作推断")
         else c("报告值复算（每 10 分钟 OR）", "线性倍数，未报告", "线性倍数，未报告", "仅用于解释，不作推断", "仅用于解释，不作推断"),
  log_OR = f4(B$ct[, "est"]), SE = f4(B$ct[, "se"]),
  `OR（95% CI）` = fci(exp(B$ct[, "est"]), exp(B$ct[, "est"] - Z975 * B$ct[, "se"]), exp(B$ct[, "est"] + Z975 * B$ct[, "se"]), 2),
  算法 = if (spline) "d = B(a) − B(ref)，log OR = d'b，SE = √(d'Vd)" else "线性：log OR = b × Δ/10，SE = SE(b) × Δ/10")
C <- rbindlist(CHK)
n_bad <- sum(C$结果 != "一致")
MSM <- if (file.exists(file.path(U9_DIR, "U9_0b_ms_matrix.csv"))) fread(file.path(U9_DIR, "U9_0b_ms_matrix.csv"), encoding = "UTF-8") else NULL
md <- c(u_header("U9 0b：核心模型核对（v2.1 第一批；U 模块真实结果已知后的事后核对）"),
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U9_0b_model_check.R`（共用函数 `U9_tools.R`）"), "",
  "**性质**：模型设定、人群、节点、协变量与已报告的完全相同，只是对已报告模型的重新表达（手算 Wald、似然比检验、由基函数复算对比），没有拟合新的结局模型（似然比检验所需的「不含暴露」模型只是同一模型去掉暴露项）。", "",
  sprintf("**核对汇总**：共 %d 项比较，不一致 %d 项。样条节点（MOVER R0 精确节点，两边共用）：%s 分钟。", nrow(C), n_bad, paste(sprintf("%.4f", KNOTS_M), collapse = " / ")), "",
  "## 1. 暴露项系数、协方差子矩阵与整体检验", "",
  "MOVER R0 主模型与 VitalDB 主要全模型：暴露为 3 节点限制性立方样条（2 个系数，自由度 2）。共同最小模型：暴露为线性项（每 10 分钟，1 个系数，自由度 1）；MOVER 一侧用麻醉时间窗暴露（同模块 B）。", "",
  mdt(rbind(coef_tab(R0, "MOVER R0 主模型（n = 730）"), coef_tab(VF, "VitalDB 主要全模型（n = 1,326）"),
            coef_tab(MM, "MOVER 共同最小模型（n = 730）"), coef_tab(VM, "VitalDB 共同最小模型（n = 1,326）"))), "",
  mdt(rbind(test_tab(R0, "MOVER R0 主模型", 2), test_tab(VF, "VitalDB 主要全模型", 2), test_tab(MM, "MOVER 共同最小模型", 1), test_tab(VM, "VitalDB 共同最小模型", 1))), "",
  "似然比检验 = 同一人群中含与不含暴露项的两个模型的 −2 对数似然之差（两种检验都报告；已报告的是 Wald 检验）。", "",
  "## 2. 由基函数复算的对比", "",
  mdt(rbind(ct_tab(R0, "MOVER R0 主模型", TRUE), ct_tab(VF, "VitalDB 主要全模型", TRUE), ct_tab(MM, "MOVER 共同最小模型", FALSE), ct_tab(VM, "VitalDB 共同最小模型", FALSE))), "",
  "60 vs 15、30 vs 10 分钟两行**仅用于解释，不作推断**（事后新增，方案中没有）。线性模型的对比只是系数的倍数，列出以便与样条对比并排。", "",
  "## 3. 暴露分组人数（不涉及结局）", "",
  "分组边界为样条节点（1 / 15 / 73.9 分钟）附近的报告分组：0、>0 且 <15、15 至 <73.9、≥73.9；另列 ≥10、≥30、≥60。MOVER 中计数 <11 显示为「<11」，可由其他公开计数相减得出 1–10 的组合时，相关计数显示为「隐藏」；VitalDB 报告实际数字（UPGRADE_RULES）。", "",
  mdt(EXP), "",
  "## 4. 稿件 R0 数值一致性矩阵", "",
  if (is.null(MSM)) "尚未生成（先运行 `U9_0b_ms_matrix.R`）。" else c(
    sprintf("由 `U9_0b_ms_matrix.R` 生成，全表见 `output_safe/U9_tables/U9_0b_ms_matrix.csv`（%d 行）。只读稿件 `manuscript/manuscript.docx`，不修改。", nrow(MSM)),
    "核对方法：正文中要核对的数字以「数字模板」定位（一段稿件原文，docx 中必须能找到），逐个与来源比较（R0 输出文件中的值，或由 analysis_data.csv 汇总重算的值，按稿件的小数位四舍五入后比较）；Table 1 的每个单元格由 analysis_data.csv 按 07_manuscript_tables.R 的算法独立重算；Table 2 与 05d 的对比表和 g 计算表比较。正文中不属于 R0 结果的数字（文献数值、方案定义的阈值、编号、日期）逐个归类，见 `output_safe/U9_tables/U9_0b_ms_excluded.csv`。",
    "", mdt(MSM[, .N, by = .(位置大类 = trimws(sub("[：/].*", "", 位置)), 是否一致)][order(位置大类, 是否一致)]), "",
    if (file.exists(file.path(U9_DIR, "U9_0b_ms_excluded.csv"))) { EXC <- fread(file.path(U9_DIR, "U9_0b_ms_excluded.csv"), encoding = "UTF-8")
      c(sprintf("正文中未核对的数字共 %d 个，全部归入非 R0 结果的类别（未归类 %d 个）：", nrow(EXC), sum(EXC$类别 == "未归类")), "", mdt(EXC[, .N, by = 类别])) } else "", "",
    if (any(MSM$是否一致 != "一致")) c("**不一致或未能核对的行**（只报告，不修改稿件）：", "", mdt(MSM[是否一致 != "一致"])) else "全部一致。"), "",
  "## 5. 逐项核对", "", mdt(C), "",
  "## 6. 运行信息", "",
  with(retry_summary(), sprintf("拟合调用 %d 次；重试 %d 次；3 次都失败 %d 次。", 调用次数, 重试总次数, 三次都失败的调用)))
writeLines(md, u_report_path("U9_0b_model_check.md"))
message("完成：", u_report_path("U9_0b_model_check.md"), "；核对 ", nrow(C), " 项，不一致 ", n_bad, " 项")
