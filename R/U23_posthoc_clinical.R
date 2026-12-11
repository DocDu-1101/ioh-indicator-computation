# ============================================================
# U23（2026-10-20）：增强临床意义的事后分析（post hoc；R0、v1.1、v2.0 全部结果已知之后决定；不登记 OSF）
# 计划：protocol/U23_posthoc_clinical_plan.md（tag u23-plan-r1）；实施说明：protocol/U23_implementation_notes.md
#   P1 MOVER 升压药使用描述（只用暴露与用药数据）；P2 MOVER 加输注指示变量、暴露 × 输注交互；
#   P3 VitalDB：(a) 排除输血 (b) 手术时长三分位 (c) TWA65 每 IQR (d) log 术后住院天数；P4 MOVER 住院天数换算（由已保存的 R8 估计值换算）
# 运行模式（U23_MODE；规则同模块 H、I，见 U12_lib.R::u12_mode）：
#   permuted（默认）：两个队列的结局（primary、post_los、death）在患者间整体置换，结局相关数值全部打码 → output_safe/U23_dryrun.md
#   real：须同时设置 U_REAL_OUTCOME=YES_AFTER_OSF_V2（口令只在运行命令的进程环境中设置），否则在读取任何数据之前「已拦截」→ output_safe/U23_results.md
# 模型写法同 §2.6（U13_sensitivity.R）：fit_glm（含 v1.1 失败规则与稳定性检查）、Wald CI、样条 = Hmisc::rcspline.eval，节点固定 1 / 15 / 73.9（R0 位置；
#   §2.6 用同一写法逐位重现了 R0 的整体检验 χ² 11.29、P 0.004），整体 Wald 检验 2 df。MOVER 计数按 <11 规则（含互补隐藏）；VitalDB 写精确数
# 双次运行时（U14_RESULT_DIR）另存全精度结果，并写完成标记供 R/U23_plan.ps1 判断。不打印任何行级数据
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
suppressPackageStartupMessages(library(arrow))
MODE <- u12_mode("U23_MODE")                                                      # real 且口令不对 → 在读取任何数据之前停止（「已拦截」）
if (MODE == "simulated") stop("U23_posthoc_clinical.R 没有模拟模式")
mask <- MODE == "permuted"; SEED_PERM <- 20261020; KN <- c(1, 15, 73.9); Z975 <- qnorm(0.975)
m <- function(x) if (mask) "▪" else x
f2 <- function(x) formatC(x, format = "f", digits = 2); f3 <- function(x) formatC(x, format = "f", digits = 3)
fp <- function(p) if (is.na(p)) "—" else if (p < 0.001) "<0.001" else f3(p)
orci <- function(b, se, k = 1) sprintf("%s (%s–%s)", f2(exp(k * b)), f2(exp(k * (b - Z975 * se))), f2(exp(k * (b + Z975 * se))))
vc <- function(f) { W <- f$mu * (1 - f$mu); solve(crossprod(f$X, f$X * W)) }
GIVEN <- c("Given", "New Bag", "Bolus", "Fluid - Given by Anesthesia", "Given by Other", "Rate Change", "Restarted", "Rate Verify")
VASO_RE <- "PHENYLEPHRINE|NOREPINEPHRINE|EPHEDRINE|VASOPRESSIN|EPINEPHRINE"
# 线性模型：X 的最后一列为暴露；样条：最后两列为样条项
lin <- function(Z, x, y) { f <- fit_glm(cbind(Z, x10 = x), y); if (is.null(f)) return(NULL); k <- ncol(Z) + 1; V <- vc(f)
  list(b = unname(f$coef[k]), se = sqrt(V[k, k]), dev = f$dev, n = length(y), ev = sum(y)) }
spl <- function(Z, h, y) { B <- Hmisc::rcspline.eval(h, knots = KN, inclx = TRUE); f <- fit_glm(cbind(Z, B), y, n_expo = 2); if (is.null(f)) return(NULL)
  ks <- ncol(Z) + 1:2; wd <- wald_chi2(f$coef[ks], vc(f)[ks, ks]); c(chi2 = unname(wd["chi2"]), p = unname(wd["p"])) }
rt <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) NULL else r }
RES <- list()

# ============================================================
# MOVER：R0 队列（pop_R0，与模块 H、I、§2.6 相同）+ 住院天数与死亡（P4 核对用）+ 升压药
# ============================================================
dM <- pop_R0(TRUE)
ex <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "post_los", "death"), colClasses = list(character = "LOG_ID"))
dM <- merge(dM, ex, by = "LOG_ID"); stopifnot(nrow(dM) == 730)
if (mask) { set.seed(SEED_PERM); i <- sample.int(nrow(dM)); dM[, `:=`(primary = primary[i], post_los = post_los[i], death = death[i])] }
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
info <- fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
info <- unique(info, by = "LOG_ID")[LOG_ID %in% dM$LOG_ID]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
win <- merge(cand[LOG_ID %in% dM$LOG_ID], info[, .(LOG_ID, in_or, out_or)], by = "LOG_ID"); stopifnot(nrow(win) == 730)
md <- as.data.table(read_parquet(file.path(LOCAL_DIR, "u23_meds_vaso.parquet")))
md[, t := parse_dt(MED_ACTION_TIME, "MED_ACTION_TIME")]
md <- merge(md, win, by = "MRN", allow.cartesian = TRUE)[t >= in_or & t <= out_or]
v <- md[grepl(VASO_RE, MEDICATION_NM) & !grepl("LIDOCAINE|BUPIVACAINE|ROPIVACAINE", MEDICATION_NM) & MAR_ACTION_NM %in% GIVEN]
stopifnot(uniqueN(v$LOG_ID) == 593)                                              # 与 R0 敏感性分析 7 一致
v[, drug := fcase(grepl("NOREPINEPHRINE", MEDICATION_NM), "Norepinephrine", grepl("PHENYLEPHRINE", MEDICATION_NM), "Phenylephrine",
                  grepl("VASOPRESSIN", MEDICATION_NM), "Vasopressin", grepl("EPHEDRINE", MEDICATION_NM), "Ephedrine", grepl("EPINEPHRINE", MEDICATION_NM), "Epinephrine")]
stopifnot(!anyNA(v$drug))
v[, unit_inf := !is.na(DOSE_UNIT_NM) & grepl("/min|/hr", DOSE_UNIT_NM, ignore.case = TRUE)]
v[, name_inf := grepl("infusion", MEDICATION_NM, ignore.case = TRUE) | (!is.na(DISPLAY_NAME) & grepl("infusion", DISPLAY_NAME, ignore.case = TRUE))]
v[, infusion := unit_inf | name_inf]
S <- v[, .(any_inf = any(infusion), any_unit_inf = any(unit_inf)), by = LOG_ID]
dM[, vcat := fifelse(!LOG_ID %in% S$LOG_ID, "None", fifelse(LOG_ID %in% S[any_inf == TRUE]$LOG_ID, "Infusion (any)", "Bolus only"))]
dM[, inf := as.integer(vcat == "Infusion (any)")]
dM[, egrp := cut(H1, c(-Inf, 0, 5, 15, 30, Inf), labels = c("0", ">0–5", ">5–15", ">15–30", ">30"))]

# ---------- P1 描述（只用暴露与用药数据；两种模式都按真实数据报告） ----------
CATS <- c("None", "Bolus only", "Infusion (any)")
dM[, vcatf := factor(vcat, levels = CATS)]
M <- as.matrix(dcast(dM[, .N, by = .(egrp, vcatf)], egrp ~ vcatf, value.var = "N", fill = 0, drop = FALSE)[, ..CATS])
rownames(M) <- levels(dM$egrp)
supp2d <- function(M) { H <- M < MIN_CELL; repeat { ch <- FALSE
  for (i in seq_len(nrow(M))) if (sum(H[i, ]) == 1 && sum(!H[i, ]) >= 1) { j <- which(!H[i, ])[which.min(M[i, !H[i, ]])]; H[i, j] <- TRUE; ch <- TRUE }
  for (j in seq_len(ncol(M))) if (sum(H[, j]) == 1 && sum(!H[, j]) >= 1) { i <- which(!H[, j])[which.min(M[!H[, j], j])]; H[i, j] <- TRUE; ch <- TRUE }
  if (!ch) break }; H }
H <- supp2d(M); rs <- rowSums(M); cs <- colSums(M)
cell <- function(i, j) if (H[i, j]) (if (M[i, j] < MIN_CELL) "<11" else "隐藏") else sprintf("%s (%.1f%%)", format(M[i, j], big.mark = ","), 100 * M[i, j] / rs[i])
P1a <- rbind(data.table(`MAP < 65 minutes` = rownames(M), n = vapply(rs, fmt_n, ""), None = vapply(seq_len(nrow(M)), cell, "", j = 1),
                        `Bolus only` = vapply(seq_len(nrow(M)), cell, "", j = 2), `Infusion (any)` = vapply(seq_len(nrow(M)), cell, "", j = 3)),
             data.table(`MAP < 65 minutes` = "All", n = fmt_n(sum(M)), None = sprintf("%s (%.1f%%)", fmt_n(cs[1]), 100 * cs[1] / sum(M)),
                        `Bolus only` = sprintf("%s (%.1f%%)", fmt_n(cs[2]), 100 * cs[2] / sum(M)), `Infusion (any)` = sprintf("%s (%.1f%%)", fmt_n(cs[3]), 100 * cs[3] / sum(M))))
DR <- c("Phenylephrine", "Norepinephrine", "Epinephrine", "Vasopressin", "Ephedrine")
P1b <- rbindlist(lapply(DR, function(g) { x <- v[drug == g]
  data.table(Drug = g, `Surgeries with a bolus` = fmt_n(uniqueN(x[infusion == FALSE]$LOG_ID)), `Surgeries with an infusion` = fmt_n(uniqueN(x[infusion == TRUE]$LOG_ID)),
             `Bolus records` = fmt_n(sum(!x$infusion)), `Infusion records` = fmt_n(sum(x$infusion))) }))
q_nounit <- sum(is.na(v$DOSE_UNIT_NM) | v$DOSE_UNIT_NM == ""); q_nameonly <- nrow(S[any_inf == TRUE & any_unit_inf == FALSE])
RES$P1 <- list(M = M, by_drug = v[, .(bol_s = uniqueN(LOG_ID[!infusion]), inf_s = uniqueN(LOG_ID[infusion]), bol_r = sum(!infusion), inf_r = sum(infusion)), by = drug],
               nounit = q_nounit, nameonly = q_nameonly, n_vaso = uniqueN(v$LOG_ID))

# ---------- P2 ----------
ZM <- zmat(dM, COV_FULL); yM <- dM$primary; xM <- dM$H1 / 10
p2_ref_l <- rt(lin, ZM, xM, yM); p2_ref_s <- rt(spl, ZM, dM$H1, yM)                                  # 参照：R0 主模型（应重现 1.10、P 0.004）
p2a_l <- rt(lin, cbind(ZM, inf = dM$inf), xM, yM); p2a_s <- rt(spl, cbind(ZM, inf = dM$inf), dM$H1, yM)
p2b <- rt(function() { X <- cbind(ZM, inf = dM$inf, x10 = xM, x10_inf = xM * dM$inf); f <- fit_glm(X, yM, n_expo = 2); if (is.null(f)) return(NULL)
  k <- ncol(X) - 1:0; V <- vc(f)[k, k]; b <- unname(f$coef[k])
  list(b0 = b[1], se0 = sqrt(V[1, 1]), b1 = b[1] + b[2], se1 = sqrt(V[1, 1] + V[2, 2] + 2 * V[1, 2]), dev = f$dev) })
p2_lr <- if (!is.null(p2b) && !is.null(p2a_l)) { L <- p2a_l$dev - p2b$dev; c(chi2 = L, p = pchisq(L, 1, lower.tail = FALSE)) } else c(chi2 = NA, p = NA)
lay <- dM[, .(n = .N, ev = sum(primary)), keyby = inf][, rep := ev >= MIN_CELL & (n - ev) >= MIN_CELL]
RES$P2 <- list(ref_l = p2_ref_l, ref_s = p2_ref_s, a_l = p2a_l, a_s = p2a_s, b = p2b, lr = p2_lr, layers = lay)

# ============================================================
# VitalDB 主要人群：与 U12_lib.R::pop_VDB() 完全相同的构建，另保留 twa、monitored_min、post_los、death、intraop_rbc、intraop_ffp
# ============================================================
pop_VDB_u23 <- function() {
  sens <- fread(file.path("vitaldb_local", "cohort_r2_sens_ids.csv"))[pop == "主分析（参照）"]
  cols <- c("caseid", "age", "sex", "asa", "approach", "anestart", "aneend", "emop", "preop_htn", "preop_dm", "preop_cr", "preop_hb", "dis", "opend", "death_inhosp")
  cs0 <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c(cols, "intraop_rbc", "intraop_ffp"), na.strings = NA_STRINGS)[caseid %in% sens$caseid]
  cv <- vitaldb_covariates(cs0[, ..cols])
  rd <- as.data.table(read_parquet(file.path("vitaldb_local", "bp_readings_r2.parquet")))[caseid %in% sens$caseid]
  win <- cv[, .(LOG_ID = as.character(caseid), win_start = T0_U12 + as.numeric(anestart), win_end = T0_U12 + as.numeric(aneend))][!is.na(win_start) & !is.na(win_end) & win_end > win_start]
  rdm <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
  eV <- bp_metrics(rdm[, .(LOG_ID = as.character(caseid), t = T0_U12 + sec, map = as.numeric(val), is_map = TRUE, source = fifelse(src == "art", "有创动脉", "无创袖带"))], win, carry = 15)
  d <- merge(cv, sens[, .(caseid, grp)], by = "caseid"); d <- vitaldb_outcome(d, "grp")
  d <- merge(d, eV[, .(caseid = as.integer(LOG_ID), H1 = min_below, H4 = auc, H5 = min_below55, twa, monitored_min)], by = "caseid")
  d <- merge(d, cs0[, .(caseid, rbc = as.numeric(intraop_rbc), ffp = as.numeric(intraop_ffp))], by = "caseid")
  d <- d[, .(LOG_ID = as.character(caseid), age = age_num, female = female, asa3 = asa3, proc = factor(grp, levels = c("结直肠", "胃", "胰腺")), mis = mis, log_dur = log_dur,
             dx_htn = htn, dx_dm = dm, dx_ckd = ckd, dx_anemia = anemia, H1 = H1, H4 = H4, H5 = H5, primary = primary,
             twa = twa, monitored_min = monitored_min, post_los = post_los, death = death, rbc = rbc, ffp = ffp)]
  d[complete.cases(d[, .(LOG_ID, age, female, asa3, proc, mis, log_dur, dx_htn, dx_dm, dx_ckd, dx_anemia, H1, H4, H5, primary)])]
}
dV <- pop_VDB_u23(); setorder(dV, LOG_ID)
ref <- pop_VDB(TRUE); setorder(ref, LOG_ID)
same_cols <- c("LOG_ID", "age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia", "H1", "H4", "H5", "primary")
stopifnot(nrow(dV) == 1326, isTRUE(all.equal(dV[, ..same_cols], ref[, ..same_cols], check.attributes = FALSE)), isTRUE(all.equal(dV$twa, dV$H4 / dV$monitored_min)))
rm(ref)
if (mask) { set.seed(SEED_PERM + 1); i <- sample.int(nrow(dV)); dV[, `:=`(primary = primary[i], post_los = post_los[i], death = death[i])] }
fitV <- function(d) { d <- droplevels(d); Z <- zmat(d, COV_FULL); list(l = rt(lin, Z, d$H1 / 10, d$primary), s = rt(spl, Z, d$H1, d$primary), n = nrow(d), ev = sum(d$primary)) }
p3_ref <- fitV(dV)
p3a <- fitV(dV[!is.na(rbc) & !is.na(ffp) & rbc + ffp == 0]); p3a_excl <- sum(!(!is.na(dV$rbc) & !is.na(dV$ffp) & dV$rbc + dV$ffp == 0))
dV[, dur := exp(log_dur)]; cutsV <- quantile(dV$dur, c(0, 1 / 3, 2 / 3, 1))
dV[, dur_t := cut(dur, cutsV, include.lowest = TRUE, labels = c("T1", "T2", "T3"))]
p3b <- lapply(levels(dV$dur_t), function(tt) { d <- droplevels(dV[dur_t == tt]); Z <- zmat(d, COV_FULL)
  list(t = tt, lo = min(d$dur), hi = max(d$dur), n = nrow(d), ev = sum(d$primary), l = rt(lin, Z, d$H1 / 10, d$primary)) })
p3b_lr <- rt(function() { Z <- zmat(dV, COV_FULL); TT <- model.matrix(~ dur_t, dV)[, -1, drop = FALSE]; x <- dV$H1 / 10; XT <- x * TT; colnames(XT) <- paste0("x10:", colnames(TT))
  g0 <- fit_glm(cbind(Z, TT, x10 = x), dV$primary); g1 <- fit_glm(cbind(Z, TT, x10 = x, XT), dV$primary, n_expo = 3)
  if (is.null(g0) || is.null(g1)) return(NULL); L <- g0$dev - g1$dev; c(chi2 = L, p = pchisq(L, 2, lower.tail = FALSE)) })
iqr_twa <- unname(quantile(dV$twa, 0.75) - quantile(dV$twa, 0.25)); stopifnot(iqr_twa > 0)
p3c <- rt(lin, zmat(dV, COV_FULL), dV$twa / iqr_twa, dV$primary)
dl <- droplevels(dV[death == 0 & !is.na(post_los) & post_los > 0])
p3d <- rt(function() { g <- lm(as.formula(paste("log(post_los) ~ x10 +", paste(COV_FULL, collapse = " + "))), data = dl[, x10 := H1 / 10])
  list(b = unname(coef(g)["x10"]), se = sqrt(vcov(g)["x10", "x10"]), n = nrow(dl)) })
RES$P3 <- list(ref = p3_ref, a = p3a, a_excl = p3a_excl, b = p3b, b_lr = p3b_lr, b_cuts = cutsV, c = p3c, c_iqr = iqr_twa, d = p3d)

# ---------- P4：由已保存的 R8 估计值换算（不重拟合）；真实模式另按 R8 原代码重拟合，只作核对 ----------
r8 <- fread(file.path(OUT_DIR, "tables", "R8_estimates.csv"), colClasses = "character")[grepl("log\\(术后住院天数\\)", label)]
stopifnot(nrow(r8) == 1); r8v <- as.numeric(c(r8$or, r8$lo, r8$hi))
p4 <- list(saved10 = r8v, r60 = r8v^6, days = 4.1 * (r8v^6 - 1))
if (!mask) { dl8 <- droplevels(dM[death == 0 & !is.na(post_los) & post_los > 0]); dl8[, x10 := H1 / 10]
  g8 <- lm(as.formula(paste("log(post_los) ~ x10 +", paste(COV_FULL, collapse = " + "))), data = dl8)
  p4$refit10 <- exp(unname(coef(g8)["x10"])); p4$refit_n <- nrow(dl8); p4$refit_diff <- abs(p4$refit10 - r8v[1]) }
RES$P4 <- p4
u14_save(RES, "U23_results")

# ============================================================
# 报告
# ============================================================
line_l <- function(r) if (is.null(r)) "拟合失败" else m(orci(r$b, r$se))
P2t <- data.table(Analysis = c("Reference: R0 primary model (as reported: 1.10, 1.04–1.17; spline P = 0.004)", "(a) + any vasopressor infusion (indicator)"),
  n = "730", Events = m(fmt_n(sum(yM))), `OR per 10 minutes (95% CI)` = c(line_l(p2_ref_l), line_l(p2a_l)),
  `P (linear)` = c(if (is.null(p2_ref_l)) "—" else m(fp(2 * pnorm(-abs(p2_ref_l$b / p2_ref_l$se)))), if (is.null(p2a_l)) "—" else m(fp(2 * pnorm(-abs(p2a_l$b / p2a_l$se))))),
  `Spline overall P` = c(if (is.null(p2_ref_s)) "—" else m(fp(p2_ref_s[["p"]])), if (is.null(p2a_s)) "—" else m(fp(p2a_s[["p"]]))))
evlab <- small_cells(lay$ev, lay$n, mover = TRUE)
P2b <- data.table(Stratum = c("No vasopressor infusion", "Any vasopressor infusion"), n = small_cells(lay$n, mover = TRUE), Events = m(evlab),
  `OR per 10 minutes (95% CI)` = c(if (is.null(p2b)) "拟合失败" else if (lay$rep[1]) m(orci(p2b$b0, p2b$se0)) else m("not reported (small cells)"),
                                   if (is.null(p2b)) "拟合失败" else if (lay$rep[2]) m(orci(p2b$b1, p2b$se1)) else m("not reported (small cells)")))
row3 <- function(lab, r) data.table(Analysis = lab, n = format(r$n, big.mark = ","), Events = m(format(r$ev, big.mark = ",")), `OR per 10 minutes (95% CI)` = line_l(r$l),
  `P (linear)` = if (is.null(r$l)) "—" else m(fp(2 * pnorm(-abs(r$l$b / r$l$se)))), `Spline overall P` = if (is.null(r$s)) "—" else m(fp(r$s[["p"]])))
P3a <- rbind(row3("Reference: VitalDB full model (Module B: 1.05, 0.98–1.12; spline P = 0.358)", p3_ref), row3(sprintf("(a) Excluding surgeries with intraoperative transfusion (excluded n = %s)", format(p3a_excl, big.mark = ",")), p3a))
P3b <- rbindlist(lapply(p3b, function(r) data.table(Tertile = r$t, `Case duration (minutes)` = sprintf("%.0f–%.0f", r$lo, r$hi), n = format(r$n, big.mark = ","),
  Events = m(format(r$ev, big.mark = ",")), `OR per 10 minutes (95% CI)` = line_l(r$l))))
P3c <- data.table(Exposure = c(sprintf("VitalDB: TWA65 (per IQR, %s mmHg)", if (mask) "▪" else f2(iqr_twa)), "MOVER: TWA65 (pre-specified R0 sensitivity analysis; per IQR, 0.41 mmHg)"),
  n = c("1,326", "730"), `OR per IQR (95% CI)` = c(if (is.null(p3c)) "拟合失败" else m(orci(p3c$b, p3c$se)), "1.25 (1.10–1.43)"),
  P = c(if (is.null(p3c)) "—" else m(fp(2 * pnorm(-abs(p3c$b / p3c$se)))), "as reported"))
P3d <- if (is.null(p3d)) data.table(结果 = "拟合失败") else data.table(Contrast = c("Per 10 minutes", "Per 60 minutes"), `Survivors with stay > 0 (n)` = m(format(p3d$n, big.mark = ",")),
  `Ratio of geometric mean postoperative stay (95% CI)` = c(m(sprintf("%s (%s–%s)", f3(exp(p3d$b)), f3(exp(p3d$b - Z975 * p3d$se)), f3(exp(p3d$b + Z975 * p3d$se)))),
                                                             m(sprintf("%s (%s–%s)", f3(exp(6 * p3d$b)), f3(exp(6 * (p3d$b - Z975 * p3d$se))), f3(exp(6 * (p3d$b + Z975 * p3d$se)))))))
P4t <- data.table(Contrast = c("Per 10 minutes (saved R0 estimate)", "Per 60 minutes = (per 10 minutes)^6"),
  `Ratio of geometric mean postoperative stay (95% CI)` = c(m(sprintf("%s (%s–%s)", f3(r8v[1]), f3(r8v[2]), f3(r8v[3]))), m(sprintf("%s (%s–%s)", f3(p4$r60[1]), f3(p4$r60[2]), f3(p4$r60[3])))),
  `Approximate extra days at the median stay of 4.1 days` = c("—", m(sprintf("%s (%s to %s)", f2(p4$days[1]), f2(p4$days[2]), f2(p4$days[3])))))
out <- c(if (mask) "# U23 临床意义事后分析：置换结局试跑（结局相关数值全部打码）" else "# U23 临床意义事后分析：结果（真实结局；post hoc）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U23_posthoc_clinical.R`（U23_MODE=", MODE, "）　　计划：tag u23-plan-r1"), "",
  "**全部为事后分析（post hoc）**：在 R0、v1.1、v2.0 全部结果已知之后（2026-10-20）决定，起因是临床合作者的三个问题；不登记 OSF；不做多重比较校正；不论结果如何全部报告。MOVER 计数按 <11 规则（含互补隐藏）；VitalDB 写精确数。", "",
  "## P1 MOVER：术中升压药使用（只用暴露与用药数据）", "",
  "药物、给药动作与时间窗同 R0 敏感性分析 7；输注 = 剂量单位含 /min 或 /hr，或药名、显示名含 infusion；其余为推注。按 R0 暴露（累计 MAP < 65 分钟）分组，百分比为该组内。", "",
  mdt(P1a), "", "**按药物**（同一台手术可同时有推注与输注）", "", mdt(P1b), "",
  paste0("数据质量：时间窗内缺剂量单位的升压药记录 ", fmt_n(q_nounit), " 条；只靠药名或显示名判为输注（剂量单位不含 /min、/hr）的手术 ", fmt_n(q_nameonly), " 台。用过升压药的手术 ", fmt_n(uniqueN(v$LOG_ID)), " 台（同 R0 的 593 台）。"), "",
  "## P2 MOVER：低血压与 prolonged stay 的关联，按是否输注升压药", "", mdt(P2t), "",
  "**(b) 暴露 × 输注交互（线性）**", "", mdt(P2b), "",
  paste0("交互的似然比检验（1 df）：", if (is.na(p2_lr[["chi2"]])) "拟合失败" else m(sprintf("χ² = %s，P = %s", f2(p2_lr[["chi2"]]), fp(p2_lr[["p"]])))), "",
  "事先写下的预期（不是判定规则）：若关联主要反映「顽固性低血压是病情严重的标志」，无输注层的 OR 应接近 1，并明显小于有输注层。按是否输注分层是在低血压之后发生的事情上做选择，无输注层的估计受病情严重度的高估应小于总体估计，并可能偏向无效应；结果只作描述。", "",
  "## P3 VitalDB 主要人群（模块 B 全模型；样条节点 1 / 15 / 73.9）", "", "**(a) 排除术中输血者（intraop_rbc + intraop_ffp > 0）**", "", mdt(P3a), "",
  "**(b) 手术时长三分位（写法同 R0 事后分析；切点取 VitalDB 自身分布；各三分位内与交互模型都保留 log 手术时长）**", "", mdt(P3b), "",
  paste0("暴露 × 时长三分位交互（似然比检验，2 df）：", if (is.null(p3b_lr)) "拟合失败" else m(sprintf("χ² = %s，P = %s", f2(p3b_lr[["chi2"]]), fp(p3b_lr[["p"]])))), "",
  "**(c) TWA65（AUC65 ÷ 监测分钟数；线性全模型）**", "", mdt(P3c), "",
  "**(d) log 术后住院天数（存活者；线性回归，全模型协变量）**", "", mdt(P3d), "",
  "## P4 MOVER：住院天数换算（不是新模型）", "",
  "R0 事后分析的 log 术后住院天数模型（存活者，n = 729）的估计值已全精度保存（output_safe/tables/R8_estimates.csv）；每 60 分钟比值为每 10 分钟比值的 6 次方（CI 端点同样换算）。", "",
  mdt(P4t), "", "近似天数 = 中位术后住院 4.1 天 ×（比值 − 1），只是近似值（比值作用于几何均数，不等于每位患者的天数变化）。",
  if (!mask) paste0("核对：按 R8_outcomes.R 原代码重拟合（n = ", p4$refit_n, "），每 10 分钟比值与已保存值之差 ", formatC(p4$refit_diff, format = "e", digits = 1), "。") else "")
writeLines(out, file.path(OUT_DIR, if (mask) "U23_dryrun.md" else "U23_results.md"), useBytes = TRUE)
d14 <- Sys.getenv("U14_RESULT_DIR"); if (nzchar(d14)) { dir.create(d14, showWarnings = FALSE, recursive = TRUE); writeLines("done", file.path(d14, "U23_done_1.flag")) }
message("完成（", MODE, "）")
