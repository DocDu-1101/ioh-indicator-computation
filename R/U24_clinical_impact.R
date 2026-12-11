# ============================================================
# U24（2026-10-20）：临床影响与硬结局的事后分析（post hoc；R0、v1.1、v2.0、U23 全部结果已知之后决定；不登记 OSF）
# 计划：protocol/U24_clinical_impact_plan.md（tag u24-plan-r1）；实施说明：protocol/U24_implementation_notes.md；核对：output_safe/U24_input_check.md
#   T1 绝对风险；T2 潜在影响分数（g 计算，自助法 2,000 次）；T3 出院概率（R8 Cox）；T4 质量指标随分辨率的变化；T5 剂量反应分段读数；
#   T6 可避免负担；T7 低血压负担分布；H1 AKI（事件 <30，只报计数）；H2 同次住院再次手术；H3 非回家出院；H4 复合结局
# 运行模式（U24_MODE；规则同 U12_lib.R::u12_mode）：
#   permuted（默认）：每个数据库的全部结局列作为一个整体在患者间置换，结局相关数值全部打码 → output_safe/U24_dryrun.md
#   real：须同时设置 U_REAL_OUTCOME=YES_AFTER_OSF_V2（口令只在运行命令的进程环境中设置），否则在读取任何数据之前「已拦截」→ output_safe/U24_results.md
# 模型写法同 §2.6：fit_glm（v1.1 失败规则 + U15 稳定性检查）、Wald CI、样条 = Hmisc::rcspline.eval，节点固定 1 / 15 / 73.9、整体 Wald 检验 2 df
# MOVER 计数按 <11 规则（含互补隐藏）；VitalDB 写精确数。双次运行时（U14_RESULT_DIR）另存全精度结果并写完成标记。不打印任何行级数据
# 开发用：U24_NBOOT（自助法次数，默认 2000；真实模式必须为 2000）
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
MODE <- u12_mode("U24_MODE")                                                      # real 且口令不对 → 在读取任何数据之前停止（「已拦截」）
if (MODE == "simulated") stop("U24_clinical_impact.R 没有模拟模式")
source("R/U24_lib.R")
suppressPackageStartupMessages({ library(arrow); library(survival) })
mask <- MODE == "permuted"; KN <- c(1, 15, 73.9); Z975 <- qnorm(0.975)
SEED_PERM_M <- 20261024; SEED_PERM_V <- 20261025; SEED_BOOT_M <- 20261124; SEED_BOOT_V <- 20261125
NBOOT <- as.integer(Sys.getenv("U24_NBOOT", "2000")); if (!mask && NBOOT != 2000) stop("真实模式的自助法次数必须为 2000")
m <- function(x) if (mask) "▪" else x
f1 <- function(x) formatC(x, format = "f", digits = 1); f2 <- function(x) formatC(x, format = "f", digits = 2); f3 <- function(x) formatC(x, format = "f", digits = 3)
fp <- function(p) if (is.na(p)) "—" else if (p < 0.001) "<0.001" else f3(p)
orci <- function(b, se, k = 1) sprintf("%s (%s–%s)", f2(exp(k * b)), f2(exp(k * (b - Z975 * se))), f2(exp(k * (b + Z975 * se))))
pci <- function(p, lo, hi, d = 1) sprintf("%s%% (%s–%s)", formatC(100 * p, format = "f", digits = d), formatC(100 * lo, format = "f", digits = d), formatC(100 * hi, format = "f", digits = d))
vc <- function(f) { W <- f$mu * (1 - f$mu); solve(crossprod(f$X, f$X * W)) }
rt <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) NULL else r }
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
qtxt <- function(x, d = 1) { q <- quantile(x, c(.5, .25, .75), names = FALSE); sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f)"), q[1], q[2], q[3]) }
nmask <- function(x, mover) if (mover) fmt_n(x) else format(x, big.mark = ",")
# 计数与比例：MOVER 时 x < 11 → "<11"，n − x < 11 → "隐藏"（同 small_cells）
cnt_pct <- function(x, n, mover) { if (mover && x < MIN_CELL) return("<11"); if (mover && (n - x) < MIN_CELL) return("隐藏"); sprintf("%s (%.1f%%)", nmask(x, mover), 100 * x / n) }
supp2d <- function(M) { H <- M < MIN_CELL; repeat { ch <- FALSE                    # 同 U23：行、列只有一格被隐藏时再隐藏次小的一格
  for (i in seq_len(nrow(M))) if (sum(H[i, ]) == 1 && sum(!H[i, ]) >= 1) { j <- which(!H[i, ])[which.min(M[i, !H[i, ]])]; H[i, j] <- TRUE; ch <- TRUE }
  for (j in seq_len(ncol(M))) if (sum(H[, j]) == 1 && sum(!H[, j]) >= 1) { i <- which(!H[, j])[which.min(M[!H[, j], j])]; H[i, j] <- TRUE; ch <- TRUE }
  if (!ch) break }; H }
thr_rule <- function(ev, n) { mn <- min(ev, n - ev); if (mn >= 50) "full" else if (mn >= 30) "firth" else "counts" }
THR_LAB <- c(full = "≥50 events and non-events: full model", firth = "30–49: Firth (logistf)", counts = "<30: counts and unadjusted proportions only")
grab_all <- function(f, pat) { L <- readLines(f, encoding = "UTF-8", warn = FALSE); trimws(grep(pat, L, value = TRUE)) }

# ---------- 模型工具 ----------
basis <- function(x) Hmisc::rcspline.eval(x, knots = KN, inclx = TRUE)
fit_spl <- function(Z, x, y) { f <- fit_glm(cbind(Z, basis(x)), y, n_expo = 2); if (is.null(f)) return(NULL); f$k <- ncol(Z) + 1:2; f }
fit_lin <- function(Z, x, y) { f <- fit_glm(cbind(Z, x10 = x / 10), y); if (is.null(f)) return(NULL); k <- ncol(Z) + 1; V <- vc(f); list(b = unname(f$coef[k]), se = sqrt(V[k, k])) }
spl_p <- function(f) { if (is.null(f)) return(NA_real_); wd <- wald_chi2(f$coef[f$k], vc(f)[f$k, f$k]); unname(wd["p"]) }
pred_p <- function(f, Z, x) plogis(drop(cbind(Z, basis(x)) %*% f$coef))
RES <- list()

# ============================================================
# 数据：MOVER（R0 730 台）
# ============================================================
dM <- pop_R0(TRUE)
ex <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "post_los", "death"), colClasses = list(character = "LOG_ID"))
dM <- merge(dM, ex, by = "LOG_ID")
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
inf <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM", "DISCH_DISP"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
inf <- inf[LOG_ID %in% dM$LOG_ID][, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
dM <- merge(merge(dM, cand, by = "LOG_ID"), inf[, .(LOG_ID, in_or, out_or, DISCH_DISP)], by = "LOG_ID")
crM <- clean_cr(read_parquet(file.path(LOCAL_DIR, "u24_cr_mover.parquet"))); setnames(crM, "MRN", "key")
kM <- kdigo(dM[, .(LOG_ID, key = MRN, t_in = as.numeric(in_or), t_out = as.numeric(out_or))], crM)
dM <- merge(dM, kM[, .(LOG_ID, has_base, base, n_post, eval, aki, aki2)], by = "LOG_ID")
rp <- as.data.table(read_parquet(file.path(LOCAL_DIR, "u24_reop_mover.parquet")))
dM[, `:=`(reop = as.integer(LOG_ID %in% rp$LOG_ID), reop_major = as.integer(LOG_ID %in% rp[minor == FALSE]$LOG_ID))]
setorder(dM, LOG_ID); stopifnot(nrow(dM) == 730)
OB_M <- c("primary", "post_los", "death", "DISCH_DISP", "reop", "reop_major", "has_base", "base", "n_post", "eval", "aki", "aki2")
if (mask) { set.seed(SEED_PERM_M); i <- sample.int(nrow(dM)); dM[, (OB_M) := lapply(.SD, function(z) z[i]), .SDcols = OB_M] }
dM[, `:=`(nh_plan = fifelse(death == 0 & !is.na(DISCH_DISP), as.integer(!grepl("Home", DISCH_DISP)), NA_integer_),
          nh_r0 = fifelse(death == 0 & !is.na(DISCH_DISP), as.integer(!grepl("^Home", DISCH_DISP)), NA_integer_))]
dM[, comp := as.integer(death == 1 | reop == 1 | aki2 %in% 1L | nh_plan %in% 1L)]
# 发作（逐台核对：各发作之和 = R0 的累计 MAP<65 分钟）
inM <- mover_bp_inputs(dM$LOG_ID); epM <- episodes_of(bp_intervals(inM$bp, inM$win)); rm(inM)
stopifnot(max(abs(capped_minutes(epM, dM$LOG_ID) - dM$H1)) < 1e-9)
ZM <- zmat(dM, COV_FULL)

# ============================================================
# 数据：VitalDB 主要人群（1,326 例，同 pop_VDB）
# ============================================================
dV <- pop_VDB(TRUE); setorder(dV, LOG_ID); stopifnot(nrow(dV) == 1326)
P2 <- load_P("P2"); P1 <- load_P("P1")
idsV <- union(dV$LOG_ID, P2$d$LOG_ID)
csV <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "opend", "preop_cr"), na.strings = NA_STRINGS)[as.character(caseid) %in% idsV]
labV <- fread(file.path(VITALDB_DIR, "lab_data.csv"), select = c("caseid", "dt", "name", "result"), na.strings = NA_STRINGS)[name == "cr" & as.character(caseid) %in% idsV]
labV <- labV[, .(key = as.character(caseid), t = as.numeric(dt), v = suppressWarnings(as.numeric(result)))][!is.na(t) & !is.na(v) & v >= 0.1 & v <= 20]
kV <- kdigo(csV[, .(LOG_ID = as.character(caseid), key = as.character(caseid), t_in = NA_real_, t_out = as.numeric(opend))], labV,
            base = csV[, .(LOG_ID = as.character(caseid), base = suppressWarnings(as.numeric(preop_cr)))])
dV <- merge(dV, kV[, .(LOG_ID, has_base, base, n_post, eval, aki, aki2)], by = "LOG_ID"); setorder(dV, LOG_ID)
OB_V <- c("primary", "has_base", "base", "n_post", "eval", "aki", "aki2")
if (mask) { set.seed(SEED_PERM_V); i <- sample.int(nrow(dV)); dV[, (OB_V) := lapply(.SD, function(z) z[i]), .SDcols = OB_V] }
inV <- vdb_bp_inputs(); epV <- episodes_of(bp_intervals(inV$bp, inV$win[LOG_ID %in% dV$LOG_ID])); rm(inV)
stopifnot(max(abs(capped_minutes(epV, dV$LOG_ID) - dV$H1)) < 1e-9)
ZV <- zmat(dV, COV_FULL)

# ============================================================
# 参照模型（重现 R0 与模块 B）
# ============================================================
fM <- rt(fit_spl, ZM, dM$H1, dM$primary); lM <- rt(fit_lin, ZM, dM$H1, dM$primary)
fV <- rt(fit_spl, ZV, dV$H1, dV$primary); lV <- rt(fit_lin, ZV, dV$H1, dV$primary)
if (is.null(fM) || is.null(fV) || is.null(lM) || is.null(lV)) stop("参照模型拟合失败")
fM$V <- vc(fM); fV$V <- vc(fV)
ref_chk <- c(M_or = orci(lM$b, lM$se), M_p = f3(spl_p(fM)), V_or = orci(lV$b, lV$se), V_p = f3(spl_p(fV)))
if (!mask && !identical(unname(ref_chk), c("1.10 (1.04–1.17)", "0.004", "1.05 (0.98–1.12)", "0.358"))) stop("参照模型没有重现已报告的 R0 / 模块 B 结果：", paste(ref_chk, collapse = "；"))
RES$ref <- list(M = c(lM, p = spl_p(fM)), V = c(lV, p = spl_p(fV)))

# ============================================================
# T1 绝对风险
# ============================================================
ref_pat <- function(d) { dur <- exp(d$log_dur)
  data.table(who = c("Lower-risk", "Higher-risk"), age = c(55, 75), female = 0L, asa3 = factor(c("1-2", "3"), levels = levels(d$asa3)),
             proc = factor(c("结直肠", "胰腺"), levels = levels(d$proc)), mis = c(1L, 0L), log_dur = log(c(median(dur), quantile(dur, .75, names = FALSE))),
             dx_htn = c(0L, 1L), dx_dm = c(0L, 1L), dx_ckd = 0L, dx_anemia = 0L, dur = c(median(dur), quantile(dur, .75, names = FALSE))) }
T1_of <- function(d, Z, f) {
  rp_ <- ref_pat(d); Zr <- zmat(rp_, COV_FULL); stopifnot(identical(colnames(Zr), colnames(Z)))
  rbindlist(lapply(1:2, function(r) rbindlist(lapply(c(0, 15, 30, 60), function(x) {
    x1 <- c(Zr[r, ], basis(x)); x0 <- c(Zr[r, ], basis(0)); eta <- sum(x1 * f$coef); se <- sqrt(drop(t(x1) %*% f$V %*% x1))
    p1 <- plogis(eta); p0 <- plogis(sum(x0 * f$coef)); g <- p1 * (1 - p1) * x1 - p0 * (1 - p0) * x0; sd <- sqrt(drop(t(g) %*% f$V %*% g))
    data.table(who = rp_$who[r], dur = rp_$dur[r], x = x, p = p1, lo = plogis(eta - Z975 * se), hi = plogis(eta + Z975 * se), rd = p1 - p0, rd_lo = p1 - p0 - Z975 * sd, rd_hi = p1 - p0 + Z975 * sd) })))) }
RES$T1 <- list(M = T1_of(dM, ZM, fM), V = T1_of(dV, ZV, fV))

# ============================================================
# T2 g 计算与自助法
# ============================================================
scen_of <- function(d, ep) list(a = rep(0, nrow(d)), b = pmin(d$H1, 15), c = pmin(d$H1, 30), d = capped_minutes(ep, d$LOG_ID, 5))
g_stats <- function(f, Z, xs) { obs <- mean(f$mu); sc <- vapply(xs, function(v) mean(pred_p(f, Z, v)), numeric(1)); c(obs = obs, sc, setNames(obs - sc, paste0("diff_", names(xs))), setNames((obs - sc) / obs, paste0("pif_", names(xs)))) }
T2_of <- function(d, Z, f, ep, seed) {
  xs <- scen_of(d, ep); pt <- g_stats(f, Z, xs); n <- nrow(d)
  set.seed(seed); idx <- matrix(replicate(NBOOT, sample.int(n, replace = TRUE)), nrow = n)
  B <- matrix(NA_real_, NBOOT, length(pt), dimnames = list(NULL, names(pt))); nfail <- 0L
  for (r in seq_len(NBOOT)) { i <- idx[, r]; fb <- rt(fit_spl, Z[i, , drop = FALSE], d$H1[i], d$primary[i])
    if (is.null(fb)) { nfail <- nfail + 1L; next }
    B[r, ] <- g_stats(fb, Z[i, , drop = FALSE], lapply(xs, function(v) v[i])) }
  list(pt = pt, lo = apply(B, 2, quantile, 0.025, na.rm = TRUE), hi = apply(B, 2, quantile, 0.975, na.rm = TRUE), nfail = nfail, nboot = NBOOT) }
RES$T2 <- list(M = T2_of(dM, ZM, fM, epM, SEED_BOOT_M), V = T2_of(dV, ZV, fV, epV, SEED_BOOT_V))

# ============================================================
# T3 出院概率（R8_outcomes.R 第 77–98 行的写法）
# ============================================================
COVS <- COV_FULL
mt <- droplevels(dM[!is.na(post_los) & post_los > 0]); mt[, status := fifelse(death == 1, 2L, 1L)]; mt[, x10 := H1 / 10]
cs <- coxph(as.formula(paste("Surv(post_los, status == 1) ~ x10 +", paste(COVS, collapse = " + "))), data = mt)
mt[, ev := as.integer(status == 1)]
sp <- as.data.table(survSplit(as.data.frame(mt), cut = c(5, 10), end = "post_los", event = "ev", start = "tstart", episode = "seg"))
sp[, seg := factor(seg, levels = 1:3, labels = c("0-5", "5-10", ">10"))]
cpw <- coxph(as.formula(paste("Surv(tstart, post_los, ev) ~ x10:seg +", paste(COVS, collapse = " + "))), data = sp)
hr_pw <- exp(coef(cpw)[paste0("x10:seg", levels(sp$seg))])
# survfit() 不能对「只有交互、没有主效应」的写法画曲线：改写为三个分段暴露列 xs1–xs3 = x10 × 段指示（同一个模型，系数相同，逐项核对），只用于 survfit
sp[, `:=`(xs1 = x10 * (seg == "0-5"), xs2 = x10 * (seg == "5-10"), xs3 = x10 * (seg == ">10"))]
cpw2 <- coxph(as.formula(paste("Surv(tstart, post_los, ev) ~ xs1 + xs2 + xs3 +", paste(COVS, collapse = " + "))), data = sp)
d_rep <- max(abs(unname(coef(cpw2)[c("xs1", "xs2", "xs3")]) - unname(coef(cpw)[paste0("x10:seg", levels(sp$seg))])))
if (d_rep > 1e-8) stop("T3：分段模型的等价改写与原写法不一致（差 ", d_rep, "）")
if (!mask) { r8 <- fread(file.path(OUT_DIR, "tables", "R8_estimates.csv"), colClasses = "character")[grepl("Cox 分段", label)]
  stopifnot(nrow(r8) == 3); d8 <- max(abs(as.numeric(r8$or) - hr_pw)); if (d8 > 1e-8) stop("T3：分段 Cox 没有重现 R8 的已保存值（差 ", d8, "）") } else d8 <- NA_real_
tmax <- max(mt$post_los) + 1
T3_of <- function(who_i, x) {
  rp_ <- ref_pat(dM)[who_i]; rp_[, `:=`(proc = factor(as.character(proc), levels = levels(mt$proc)), asa3 = factor(as.character(asa3), levels = levels(mt$asa3)), x10 = x / 10)]
  s1 <- summary(survfit(cs, newdata = rp_), times = c(4, 5))
  nd <- rp_[rep(1, 3)][, `:=`(tstart = c(0, 5, 10), post_los = c(5, 10, tmax), ev = 0L, xs1 = c(x / 10, 0, 0), xs2 = c(0, x / 10, 0), xs3 = c(0, 0, x / 10), id = 1L)]
  s2 <- summary(survfit(cpw2, newdata = nd, id = id), times = c(4, 5))
  rbind(data.table(model = "piecewise", who = rp_$who, x = x, day = c(4, 5), p = 1 - s2$surv, lo = 1 - s2$upper, hi = 1 - s2$lower),
        data.table(model = "PH", who = rp_$who, x = x, day = c(4, 5), p = 1 - s1$surv, lo = 1 - s1$upper, hi = 1 - s1$lower)) }
RES$T3 <- list(tab = rbindlist(lapply(1:2, function(w) rbindlist(lapply(c(0, 30, 60), function(x) T3_of(w, x))))), hr_pw = hr_pw, d8 = d8, d_rep = d_rep, n = nrow(mt),
               ev = sum(mt$status == 1), dth = sum(mt$status == 2), hr_ph = exp(unname(coef(cs)["x10"])))

# ============================================================
# T4 质量指标随分辨率的变化（A-MOVER；只用暴露）
# ============================================================
ivM <- readRDS(file.path(LOCAL_DIR, "U9_moduleA_iv_mover.rds")); dA <- P1$d
m55 <- function(x) { r <- iv_metrics(copy(x), ivM$win, thr = 55)[, .(LOG_ID, v = min_below)]; o <- data.table(LOG_ID = dA$LOG_ID)[r, v := i.v, on = "LOG_ID"]; o[is.na(v), v := 0]; o$v }
E55 <- c(list(R1 = m55(ivM$V$R1[["0"]])), setNames(lapply(ivM$V$D3, m55), paste0("D3_", names(ivM$V$D3))))
E65 <- c(list(R1 = dA$R1_0), setNames(lapply(0:4, function(p) dA[[paste0("D3_", p)]]), paste0("D3_", 0:4)))
IND <- list(`BP-03: MAP < 65 for ≥15 min` = list(E = E65, cut = 15), `BP-01: MAP < 55 for ≥20 min` = list(E = E55, cut = 20), `BP-06: MAP < 55 for ≥10 min` = list(E = E55, cut = 10))
RES$T4 <- lapply(IND, function(q) { full <- q$E$R1 >= q$cut; d3 <- q$E$D3_0 >= q$cut
  M <- matrix(c(sum(full & d3), sum(full & !d3), sum(!full & d3), sum(!full & !d3)), 2, byrow = TRUE)
  list(n = length(full), p_full = mean(full), p_d3 = mean(d3), M = M, net = 100 * (mean(d3) - mean(full)),
       net_range = range(vapply(0:4, function(p) 100 * (mean(q$E[[paste0("D3_", p)]] >= q$cut) - mean(full)), numeric(1)))) })

# ============================================================
# T5 剂量反应分段读数
# ============================================================
CON <- list(c(15, 0), c(30, 15), c(60, 30), c(60, 0))
T5_of <- function(f) rbindlist(lapply(CON, function(cc) { dB <- drop(basis(cc[1]) - basis(cc[2])); b <- f$coef[f$k]; V <- vc(f)[f$k, f$k]
  data.table(contrast = sprintf("%d vs %d minutes", cc[1], cc[2]), b = sum(dB * b), se = sqrt(drop(t(dB) %*% V %*% dB))) }))
RES$T5 <- list(M = T5_of(fM), V = T5_of(fV))

# ============================================================
# T6 可避免负担（只用暴露）
# ============================================================
T6_of <- function(ep, d) { ids <- d$LOG_ID; nep <- data.table(LOG_ID = ids)[ep[, .N, by = LOG_ID], k := i.N, on = "LOG_ID"][is.na(k), k := 0L]$k
  m0 <- capped_minutes(ep, ids); m5 <- capped_minutes(ep, ids, 5); m10 <- capped_minutes(ep, ids, 10)
  list(n = length(ids), nep = nep, len = ep$len, share10 = sum(ep$len[ep$len >= 10]) / sum(ep$len), m0 = m0, m5 = m5, m10 = m10) }
RES$T6 <- list(M = T6_of(epM, dM), V = T6_of(epV, dV))

# ============================================================
# T7 低血压负担的分布（MOVER；只用暴露）
# ============================================================
cutsT <- quantile(exp(dM$log_dur), c(0, 1 / 3, 2 / 3, 1), names = FALSE)
G7 <- list(`Age` = cut(dM$age, c(-Inf, 65, 75, Inf), right = FALSE, labels = c("<65", "65–74", "≥75")),
           `ASA` = factor(fifelse(dM$asa3 == "1-2", "≤2", "≥3"), levels = c("≤2", "≥3")),
           `Procedure` = factor(dM$proc, labels = c("Colorectal", "Pancreatic", "Gastric", "Oesophageal", "Hepatobiliary")),
           `Approach` = factor(fifelse(dM$mis == 1, "Laparoscopic or robotic", "Open"), levels = c("Open", "Laparoscopic or robotic")),
           `Case duration tertile` = cut(exp(dM$log_dur), cutsT, include.lowest = TRUE, labels = sprintf("T%d (%.0f–%.0f min)", 1:3, cutsT[1:3], cutsT[2:4])))
stopifnot(identical(levels(dM$proc), c("结直肠", "胰腺", "胃", "食管", "肝胆")))
RES$T7 <- rbindlist(lapply(names(G7), function(g) dM[, .(n = .N, med = as.double(median(H1)), q1 = quantile(H1, .25, names = FALSE), q3 = quantile(H1, .75, names = FALSE), gt30 = sum(H1 > 30)),
                                                     by = .(lev = G7[[g]])][order(lev)][, grp := g]))

# ============================================================
# H1 AKI（事件 <30：只报计数）
# ============================================================
egrp <- function(x) cut(x, c(-Inf, 0, 15, 30, Inf), labels = c("0", ">0–15", ">15–30", ">30"))
H1_of <- function(d, mover) { e <- d[eval == TRUE]; list(n = nrow(e), ev1 = sum(e$aki), ev2 = sum(e$aki2), rule1 = thr_rule(sum(e$aki), nrow(e)), rule2 = thr_rule(sum(e$aki2), nrow(e)),
  grp = e[, .(n = .N, ev = sum(aki)), keyby = .(g = egrp(H1))],
  cmp = rbind(d[, .(set = fifelse(eval == TRUE, "Included (evaluable)", "Excluded"), age, asa_hi = asa3 != "1-2", proc, H1, nobase = !has_base, nopost = has_base & n_post == 0)]), mover = mover) }
RES$H1 <- list(M = H1_of(dM, TRUE), V = H1_of(dV, FALSE))
H1b_of <- function(ids, d, E_full, E_d3) { x <- data.table(LOG_ID = ids, full = E_full, d3 = E_d3)[d[eval == TRUE, .(LOG_ID, aki)], on = "LOG_ID", nomatch = NULL]
  list(n = nrow(x), ev = sum(x$aki), rule = thr_rule(sum(x$aki), nrow(x)), full = x[, .(n = .N, ev = sum(aki)), keyby = .(g = egrp(full))], d3 = x[, .(n = .N, ev = sum(aki)), keyby = .(g = egrp(d3))]) }
dVb <- copy(dV)                                                                   # A-VitalDB 中不在主要人群的病例：用未置换的 kV（只在置换模式下与主要人群不同；输出全部打码）
dVb <- rbind(dVb[, .(LOG_ID, eval, aki)], kV[!LOG_ID %in% dV$LOG_ID, .(LOG_ID, eval, aki)])
RES$H1b <- list(M = H1b_of(P1$d$LOG_ID, dM, P1$d$R1_0, P1$d$D3_0), V = H1b_of(P2$d$LOG_ID, dVb, P2$d$Rhi_0, P2$d$D3_0))

# ============================================================
# H2–H4（MOVER；COVS；线性每 10 分钟与样条）
# ============================================================
Hfit <- function(d, y) { d <- droplevels(d); Z <- zmat(d, COVS); yy <- d[[y]]; rule <- thr_rule(sum(yy), length(yy))
  if (rule != "full") return(list(n = length(yy), ev = sum(yy), rule = rule))
  l <- rt(fit_lin, Z, d$H1, yy); s <- rt(fit_spl, Z, d$H1, yy); list(n = length(yy), ev = sum(yy), rule = rule, l = l, p_spl = spl_p(s)) }
RES$H2 <- list(any = Hfit(dM, "reop"), major = Hfit(dM, "reop_major"))
RES$H3 <- list(plan = Hfit(dM[death == 0 & !is.na(nh_plan)], "nh_plan"), r0 = Hfit(dM[death == 0 & !is.na(nh_r0)], "nh_r0"))
RES$H4 <- list(comp = Hfit(dM, "comp"), parts = c(death = sum(dM$death), reop = sum(dM$reop), aki2 = sum(dM$aki2 %in% 1L), nonhome = sum(dM$nh_plan %in% 1L), any = sum(dM$comp)))
u14_save(RES, "U24_results")

# ============================================================
# 报告
# ============================================================
EV <- sub("^- ", "", grab_all(file.path(OUT_DIR, "U6_moduleD_evalue.md"), "E 值："))
out <- c(if (mask) "# U24 临床影响与硬结局事后分析：置换结局试跑（结局相关数值全部打码）" else "# U24 临床影响与硬结局事后分析：结果（真实结局；post hoc）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U24_clinical_impact.R`（U24_MODE=", MODE, "）　　计划：tag u24-plan-r1　　自助法 ", NBOOT, " 次"), "",
  "**全部为事后分析（post hoc）**：在 R0、v1.1、v2.0 与 U23 全部结果已知之后（2026-10-20）决定，起因是作者认为现有结果的现实意义不够；不登记 OSF；不做多重比较校正；不论结果如何全部报告。MOVER 计数按 <11 规则（含互补隐藏）；VitalDB 写精确数。", "",
  paste0("参照模型（重现已报告值）：MOVER R0 主模型每 10 分钟 OR ", m(ref_chk[["M_or"]]), "，样条整体 P ", m(ref_chk[["M_p"]]), "；VitalDB 模块 B 全模型 ", m(ref_chk[["V_or"]]), "，样条整体 P ", m(ref_chk[["V_p"]]), "。"), "")
# T1
t1tab <- function(x) x[, .(`Reference patient` = who, `Case duration (min)` = sprintf("%.0f", dur), `MAP < 65 (min)` = x, `Predicted probability (95% CI)` = m(pci(p, lo, hi)),
  `Risk difference vs 0 min, percentage points (95% CI)` = ifelse(x == 0, "—", m(sprintf("%s (%s to %s)", f1(100 * rd), f1(100 * rd_lo), f1(100 * rd_hi)))))]
out <- c(out, "## T1 Absolute risk of the primary outcome (prolonged stay or in-hospital death) for two reference patients", "",
  "Lower-risk: 55 years, male, ASA 1–2, laparoscopic colorectal, median case duration, no hypertension, diabetes, CKD or anaemia. Higher-risk: 75 years, male, ASA 3, open pancreatic, 75th-percentile case duration, hypertension and diabetes (no CKD or anaemia). Spline model (knots 1/15/73.9) with all R0 covariates; 95% CI by the delta method on the logit scale; risk differences by the delta method on the probability scale.", "",
  "**MOVER (R0 primary model, n = 730)**", "", mdt(t1tab(RES$T1$M)), "", "**VitalDB (Module B full model, n = 1,326; case duration = anaesthesia duration)**", "", mdt(t1tab(RES$T1$V)), "")
# T2
t2tab <- function(r) { s <- c(a = "(a) No hypotension (0 min)", b = "(b) Capped at 15 min (MPOG BP-03 met)", c = "(c) Capped at 30 min", d = "(d) Each episode truncated at 5 min")
  rbind(data.table(Scenario = "Observed (model-fitted)", `Expected proportion (95% CI)` = m(pci(r$pt[["obs"]], r$lo[["obs"]], r$hi[["obs"]])), `Absolute difference, percentage points (95% CI)` = "—", `Potential impact fraction (95% CI)` = "—"),
        rbindlist(lapply(names(s), function(k) data.table(Scenario = s[[k]], `Expected proportion (95% CI)` = m(pci(r$pt[[k]], r$lo[[k]], r$hi[[k]])),
          `Absolute difference, percentage points (95% CI)` = m(sprintf("%s (%s to %s)", f1(100 * r$pt[[paste0("diff_", k)]]), f1(100 * r$lo[[paste0("diff_", k)]]), f1(100 * r$hi[[paste0("diff_", k)]]))),
          `Potential impact fraction (95% CI)` = m(pci(r$pt[[paste0("pif_", k)]], r$lo[[paste0("pif_", k)]], r$hi[[paste0("pif_", k)]])))))) }
out <- c(out, "## T2 Potential impact fractions (g-computation) — **if the association were causal**", "",
  sprintf("Covariates held at their observed values; exposure set to each scenario; spline model; mean predicted probability over the cohort. 95%% CI: %d nonparametric bootstrap resamples, refitting the model each time (fixed knots), percentile intervals. Failed refits: MOVER %d, VitalDB %d.", NBOOT, RES$T2$M$nfail, RES$T2$V$nfail), "",
  "**MOVER (n = 730)**", "", mdt(t2tab(RES$T2$M)), "", "**VitalDB (n = 1,326)**", "", mdt(t2tab(RES$T2$V)), "",
  "E-values for unmeasured confounding (Module D, output_safe/U6_moduleD_evalue.md):", "", paste0("- MOVER：", EV[1], "；", EV[2]), paste0("- VitalDB：", EV[3], "；", EV[4]), "",
  "These figures assume that the association is causal and fully explained by hypotension; they are not estimates of the effect of any intervention.", "")
# T3
t3 <- RES$T3$tab
out <- c(out, "## T3 Cumulative probability of discharge alive by postoperative day 4 and day 5 (MOVER; R8 Cox models)", "",
  sprintf("Cause-specific Cox models exactly as in R8_outcomes.R (n = %s with postoperative stay > 0; %s discharges alive; in-hospital deaths censored, %s — the cumulative probability is 1 − S(t) and does not subtract the competing risk of death). Primary: piecewise model (exposure HR per 10 min for days 0–5, 5–10 and >10, covariate effects shared); proportional-hazards model shown alongside. Reference patients as in T1.%s",
          fmt_n(RES$T3$n), m(fmt_n(RES$T3$ev)), m(fmt_n(RES$T3$dth)), if (!mask) sprintf(" The refitted piecewise HRs reproduce the saved R8 estimates (maximum difference %.1e).", RES$T3$d8) else ""), "",
  mdt(t3[, .(Model = fifelse(model == "piecewise", "Piecewise (primary)", "Proportional hazards"), `Reference patient` = who, `MAP < 65 (min)` = x, Day = day, `Discharged alive (95% CI)` = m(pci(p, lo, hi)))]), "",
  paste0("Piecewise exposure HR per 10 minutes: days 0–5 ", m(f2(RES$T3$hr_pw[1])), "; days 5–10 ", m(f2(RES$T3$hr_pw[2])), "; >10 days ", m(f2(RES$T3$hr_pw[3])), ". Proportional-hazards HR per 10 minutes ", m(f2(RES$T3$hr_ph)), "."), "")
# T4
t4row <- function(nm, r) { H <- supp2d(r$M); cl <- function(i, j) if (H[i, j]) (if (r$M[i, j] < MIN_CELL) "<11" else "隐藏") else fmt_n(r$M[i, j])
  data.table(Indicator = nm, n = fmt_n(r$n), `Not met, full resolution` = sprintf("%.1f%%", 100 * r$p_full), `Not met, 5-min median (start 0)` = sprintf("%.1f%%", 100 * r$p_d3),
             `Both not met` = cl(1, 1), `Full only` = cl(1, 2), `5-min only` = cl(2, 1), `Neither` = cl(2, 2),
             `Net change, percentage points` = sprintf("%+.1f", r$net), `Range over 5 window starts` = sprintf("%+.1f to %+.1f", r$net_range[1], r$net_range[2]),
             Direction = if (r$net < 0) "Fewer cases flagged at 5-min resolution" else if (r$net > 0) "More cases flagged at 5-min resolution" else "No change") }
out <- c(out, "## T4 Quality-indicator performance by recording resolution (MOVER arterial-line population; exposure only)", "",
  "Full resolution = Module A reference (R1); 5-min median = Module A version D3 (start 0; range over starts 0–4 shown). \"Not met\" = the case exceeds the indicator threshold. BP-01 and BP-06 are defined on MAP < 55 as written in the plan.", "",
  mdt(rbindlist(lapply(names(RES$T4), function(k) t4row(k, RES$T4[[k]])))), "")
# T5
t5tab <- function(r) r[, .(Contrast = contrast, `OR (95% CI)` = m(orci(b, se)), P = m(vapply(2 * pnorm(-abs(b / se)), fp, "")))]
out <- c(out, "## T5 Segment-wise reading of the dose–response curve (spline models)", "", "**MOVER**", "", mdt(t5tab(RES$T5$M)), "", "**VitalDB**", "", mdt(t5tab(RES$T5$V)), "")
# T6
t6tab <- function(r, mover) { q <- function(x) qtxt(x, 1); gt15 <- function(x) cnt_pct(sum(x >= 15), r$n, mover)
  rbind(data.table(Item = "Episodes per case, median (IQR)", Value = qtxt(r$nep, 0)),
        data.table(Item = "Cases with no episode", Value = cnt_pct(sum(r$nep == 0), r$n, mover)),
        data.table(Item = "Episode duration, min: median (IQR); P90", Value = sprintf("%s; %.1f", q(r$len), quantile(r$len, .9, names = FALSE))),
        data.table(Item = "Share of cumulative MAP < 65 minutes in episodes ≥10 min", Value = sprintf("%.1f%%", 100 * r$share10)),
        data.table(Item = c("Cumulative minutes, observed: median (IQR); P90", "Each episode truncated at 10 min", "Each episode truncated at 5 min"),
                   Value = vapply(list(r$m0, r$m10, r$m5), function(x) sprintf("%s; %.1f", q(x), quantile(x, .9, names = FALSE)), "")),
        data.table(Item = c("≥15 minutes, observed", "≥15 minutes, truncated at 10 min", "≥15 minutes, truncated at 5 min"), Value = c(gt15(r$m0), gt15(r$m10), gt15(r$m5)))) }
out <- c(out, "## T6 Avoidable burden (exposure engine only)", "", "Episodes: consecutive MAP < 65 intervals with no gap longer than the 15-minute carry-forward limit (same engine as the primary exposure; sums equal the primary exposure case by case).", "",
  "**MOVER (n = 730)**", "", mdt(t6tab(RES$T6$M, TRUE)), "", "**VitalDB (n = 1,326)**", "", mdt(t6tab(RES$T6$V, FALSE)), "")
# T7
out <- c(out, "## T7 Distribution of hypotension burden (MOVER; exposure only)", "",
  mdt(RES$T7[, .(Characteristic = grp, Category = as.character(lev), n = vapply(n, fmt_n, ""),
                 `MAP < 65 minutes, median (IQR)` = ifelse(n < MIN_CELL, "—", sprintf("%.0f (%.0f–%.0f)", med, q1, q3)),
                 `> 30 minutes` = ifelse(n < MIN_CELL, "—", mapply(cnt_pct, gt30, n, MoreArgs = list(mover = TRUE))))]), "",
  "Groups with fewer than 11 cases: summary statistics not shown.", "")
# H1
h1grp <- function(r, mover) { g <- r$grp; if (mover) { M <- cbind(g$ev, g$n - g$ev); H <- supp2d(M)
    data.table(`MAP < 65 (min)` = as.character(g$g), n = m(vapply(g$n, fmt_n, "")),
               `AKI (≥ stage 1)` = m(ifelse(g$ev < MIN_CELL, "<11", ifelse(H[, 1] | H[, 2], "隐藏", sprintf("%s (%.1f%%)", fmt_n(g$ev), 100 * g$ev / g$n))))) }
  else data.table(`MAP < 65 (min)` = as.character(g$g), n = m(as.character(g$n)), `AKI (≥ stage 1)` = m(sprintf("%d (%.1f%%)", g$ev, 100 * g$ev / g$n))) }
h1cmp <- function(r, mover) { c0 <- r$cmp; rbindlist(lapply(c("Included (evaluable)", "Excluded"), function(s) { x <- c0[set == s]; n <- nrow(x)
  data.table(Group = s, n = m(nmask(n, mover)), `Age, median (IQR)` = m(qtxt(x$age, 0)), `ASA ≥ 3` = m(cnt_pct(sum(x$asa_hi), n, mover)),
             `Colorectal` = m(cnt_pct(sum(x$proc == "结直肠"), n, mover)), `MAP < 65 min, median (IQR)` = m(qtxt(x$H1, 0)),
             `No baseline creatinine` = m(cnt_pct(sum(x$nobase), n, mover)), `Baseline but no postoperative creatinine` = m(cnt_pct(sum(x$nopost), n, mover))) })) }
h1sum <- function(r, mover) sprintf("Evaluable %s; AKI ≥ stage 1: %s; ≥ stage 2: %s → %s (stage ≥1); %s (stage ≥2).", m(nmask(r$n, mover)), m(nmask(r$ev1, mover)), m(nmask(r$ev2, mover)), THR_LAB[[r$rule1]], THR_LAB[[r$rule2]])
h1btab <- function(r, mover, lab_full) { mk <- function(g) if (mover) vapply(seq_len(nrow(g)), function(i) if (g$ev[i] < MIN_CELL) "<11" else if (g$n[i] - g$ev[i] < MIN_CELL) "隐藏" else sprintf("%s/%s", fmt_n(g$ev[i]), fmt_n(g$n[i])), "") else sprintf("%d/%d", g$ev, g$n)
  data.table(`MAP < 65 (min)` = as.character(r$full$g), `AKI/n, full resolution` = m(mk(r$full)), `AKI/n, 5-min median (start 0)` = m(mk(r$d3))) }
out <- c(out, "## H1 Acute kidney injury (KDIGO creatinine criteria) — event counts below the pre-specified threshold", "",
  "Baseline: most recent creatinine within 30 days before entering the operating room (MOVER; laboratory table by MRN and time window) or preop_cr (VitalDB). Postoperative: all creatinine values within 7 days after leaving the operating room (MOVER) or after opend (VitalDB). AKI: rise ≥0.3 mg/dL within 48 h or ≥1.5× baseline within 7 days; stage ≥2: ≥2.0× baseline. Excluded: no baseline, no postoperative value, or baseline >4 mg/dL. Pre-specified rule: <30 events → counts and unadjusted proportions only (no model, no inverse-probability weighting).", "",
  "**MOVER**", "", h1sum(RES$H1$M, TRUE), "", mdt(h1grp(RES$H1$M, TRUE)), "", mdt(h1cmp(RES$H1$M, TRUE)), "",
  "**VitalDB**", "", h1sum(RES$H1$V, FALSE), "", mdt(h1grp(RES$H1$V, FALSE)), "", mdt(h1cmp(RES$H1$V, FALSE)), "",
  "**H1b Arterial-line populations (Module A): AKI by exposure group under the two recording resolutions** — the ratio of ORs could not be estimated (events below threshold).", "",
  sprintf("A-MOVER: evaluable %s, AKI %s → %s.", m(fmt_n(RES$H1b$M$n)), m(fmt_n(RES$H1b$M$ev)), THR_LAB[[RES$H1b$M$rule]]), "", mdt(h1btab(RES$H1b$M, TRUE)), "",
  sprintf("A-VitalDB: evaluable %s, AKI %s → %s.", m(as.character(RES$H1b$V$n)), m(as.character(RES$H1b$V$ev)), THR_LAB[[RES$H1b$V$rule]]), "", mdt(h1btab(RES$H1b$V, FALSE)), "")
# H2–H4
hrow <- function(lab, r) data.table(Outcome = lab, n = fmt_n(r$n), Events = m(fmt_n(r$ev)), Rule = THR_LAB[[r$rule]],
  `OR per 10 minutes (95% CI)` = if (r$rule != "full") "—" else if (is.null(r$l)) "拟合失败" else m(orci(r$l$b, r$l$se)),
  `P (linear)` = if (r$rule != "full" || is.null(r$l)) "—" else m(fp(2 * pnorm(-abs(r$l$b / r$l$se)))), `Spline overall P` = if (r$rule != "full") "—" else m(fp(r$p_spl)))
pp <- RES$H4$parts
out <- c(out, "## H2 Reoperation during the same admission (MOVER)", "",
  "Another LOG_ID for the same MRN starting after this surgery left the operating room and before hospital discharge. Sensitivity: records whose procedure name matches TRACHEOSTOMY, GASTROSTOMY, CENTRAL LINE, PORT, CATHETER, BRONCHOSCOPY, ENDOSCOPY, EGD, COLONOSCOPY, WOUND VAC or DRESSING (whole word) are not counted. Covariates as in the R0 model.", "",
  mdt(rbind(hrow("Any reoperation (primary definition)", RES$H2$any), hrow("Excluding minor procedures (sensitivity)", RES$H2$major))), "",
  "## H3 Non-home discharge among survivors (MOVER)", "",
  "Plan definition: DISCH_DISP not containing \"Home\" (Home Routine and Home Health count as home). R0 classification: not starting with \"Home\" (differs only for Hospice Home). R8 has no such model; the R0 pre-specified secondary analysis (reduced model) is quoted for comparison.", "",
  mdt(rbind(hrow("Non-home discharge, plan definition (primary)", RES$H3$plan), hrow("Non-home discharge, R0 classification", RES$H3$r0))), "",
  paste0("R0 pre-specified secondary outcome (reduced model: exposure + age + ASA + colorectal vs other + approach; output_safe/05_results.txt): ", m("n = 729, 64 events; OR per 10 minutes 1.11 (1.05–1.18)"), "."), "",
  "## H4 Composite (MOVER): in-hospital death, reoperation (primary definition), AKI stage ≥2 or non-home discharge", "",
  "AKI stage ≥2 can be assessed only in evaluable cases (16% of the cohort); other cases count as no AKI stage ≥2.", "",
  mdt(hrow("Composite", RES$H4$comp)), "",
  paste0("Components: in-hospital death ", m(fmt_n(pp[["death"]])), "; reoperation ", m(fmt_n(pp[["reop"]])), "; AKI stage ≥2 ", m(fmt_n(pp[["aki2"]])), "; non-home discharge ", m(fmt_n(pp[["nonhome"]])), "; any ", m(fmt_n(pp[["any"]])), "."))
writeLines(out, file.path(OUT_DIR, if (mask) "U24_dryrun.md" else "U24_results.md"), useBytes = TRUE)
d14 <- Sys.getenv("U14_RESULT_DIR"); if (nzchar(d14)) { dir.create(d14, showWarnings = FALSE, recursive = TRUE); writeLines("done", file.path(d14, "U24_done_1.flag")) }
message("完成（", MODE, "）")
