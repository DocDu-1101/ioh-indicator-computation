# ============================================================
# U24b（2026-10-20）：探索批「没来得及处理的低血压，还是处理不了的低血压？」（exploratory，hypothesis-generating；全部结果已知之后决定；不登记 OSF）
# 计划：protocol/U24b_explore_plan.md（tag u24b-plan-r1）；实施说明：protocol/U24b_implementation_notes.md；核对：output_safe/U24b_input_check.md
#   X1 分解模型；X2 处理速度；X3 术后病房低血压；X4 出血、液体与升压药剂量；X5 效应修饰；X6 硬结局剂量反应形状（含 H2c Firth）；
#   X7 三段折线；X8 硬结局绝对风险与潜在影响
# 运行模式（U24b_MODE；规则同 U12_lib.R::u12_mode）：permuted（默认，结局整体置换、结局相关数值打码 → output_safe/U24b_dryrun.md）；
#   real：须同时设置 U_REAL_OUTCOME=YES_AFTER_OSF_V2，否则在读取任何数据之前「已拦截」→ output_safe/U24b_results.md
# 模型写法同 §2.6：fit_glm（v1.1 失败规则 + U15 稳定性检查）、Wald CI；样条 = Hmisc::rcspline.eval，节点 1 / 15 / 73.9；Firth = logistf 1.26.1（轮廓似然 CI）
# MOVER 计数按 <11 规则（含互补隐藏）；VitalDB 写精确数。双次运行时另存全精度结果并写完成标记。不打印任何行级数据
# 开发用：U24b_NBOOT（自助法次数，默认 2000；真实模式必须为 2000）
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
MODE <- u12_mode("U24b_MODE")                                                     # real 且口令不对 → 在读取任何数据之前停止（「已拦截」）
if (MODE == "simulated") stop("U24b_explore.R 没有模拟模式")
source("R/U24_lib.R"); source("R/U24b_lib.R")
suppressPackageStartupMessages({ library(arrow); library(logistf) })
stopifnot(as.character(packageVersion("logistf")) == "1.26.1")
mask <- MODE == "permuted"; KN <- c(1, 15, 73.9); Z975 <- qnorm(0.975)
SEED_PERM_M <- 20261026; SEED_PERM_V <- 20261027; SEED_BOOT_H3 <- 20261126; SEED_BOOT_H4 <- 20261127
NBOOT <- as.integer(Sys.getenv("U24b_NBOOT", "2000")); if (!mask && NBOOT != 2000) stop("真实模式的自助法次数必须为 2000")
m <- function(x) if (mask) "▪" else x
f1 <- function(x) formatC(x, format = "f", digits = 1); f2 <- function(x) formatC(x, format = "f", digits = 2); f3 <- function(x) formatC(x, format = "f", digits = 3)
fp <- function(p) vapply(p, function(z) if (is.na(z)) "—" else if (z < 0.001) "<0.001" else f3(z), "")
orci <- function(b, se) sprintf("%s (%s–%s)", f2(exp(b)), f2(exp(b - Z975 * se)), f2(exp(b + Z975 * se)))
pci <- function(p, lo, hi) sprintf("%s%% (%s–%s)", f1(100 * p), f1(100 * lo), f1(100 * hi))
vc <- function(f) { W <- f$mu * (1 - f$mu); solve(crossprod(f$X, f$X * W)) }
rt <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) NULL else r }
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
qtxt <- function(x, d = 1) { if (length(x) < MIN_CELL) return("—"); q <- quantile(x, c(.5, .25, .75), names = FALSE); sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f)"), q[1], q[2], q[3]) }
cnt_pct <- function(x, n) { if (x < MIN_CELL) return("<11"); if ((n - x) < MIN_CELL) return("隐藏"); sprintf("%s (%.1f%%)", fmt_n(x), 100 * x / n) }
pw <- function(b, V, i, j) { d <- b[i] - b[j]; s <- sqrt(V[i, i] + V[j, j] - 2 * V[i, j]); 2 * pnorm(-abs(d / s)) }

# ---------- 模型工具 ----------
basis <- function(x) Hmisc::rcspline.eval(x, knots = KN, inclx = TRUE)
fitX <- function(Z, X, y) { X <- as.matrix(X); colnames(X) <- paste0("e", seq_len(ncol(X)))
  f <- fit_glm(cbind(Z, X), y, n_expo = ncol(X)); if (is.null(f)) return(NULL)
  k <- ncol(Z) + seq_len(ncol(X)); V <- vc(f); list(b = unname(f$coef[k]), V = unname(V[k, k, drop = FALSE]), dev = f$dev, aic = f$aic, coef = f$coef, Vall = V, mu = f$mu, k = k) }
fit_spl <- function(Z, x, y) fitX(Z, basis(x), y)
spl_p <- function(f) if (is.null(f)) NA_real_ else unname(wald_chi2(f$b, f$V)["p"])
pred_p <- function(f, Z, x) plogis(drop(cbind(Z, basis(x)) %*% f$coef))
or1 <- function(f, i = 1, s = 1) if (is.null(f)) "拟合失败" else m(orci(s * f$b[i], s * sqrt(f$V[i, i])))
p1 <- function(f, i = 1) if (is.null(f)) "—" else m(fp(2 * pnorm(-abs(f$b[i] / sqrt(f$V[i, i])))))
RES <- list()
# 本机 R 进程会随机出现瞬时错误（locked binding 等）：重的数据步骤在进程内重试（U_retry.R::retry_call，最多 3 次），3 次都失败才停止
must <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) stop("数据步骤重试 3 次仍失败：", r$msg); r }

# ============================================================
# 数据：MOVER R0（730 台）
# ============================================================
dM <- pop_R0(TRUE)
ex <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "post_los", "death", "bp_source"), colClasses = list(character = "LOG_ID"))
dM <- merge(dM, ex, by = "LOG_ID")
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
inf <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM", "AN_START_DATETIME", "DISCH_DISP"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
inf <- inf[LOG_ID %in% dM$LOG_ID][, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"), an_s = parse_dt(AN_START_DATETIME, "AN_START_DATETIME"))]
dM <- merge(merge(dM, cand, by = "LOG_ID"), inf[, .(LOG_ID, in_or, out_or, an_s, DISCH_DISP)], by = "LOG_ID")
crM <- clean_cr(read_parquet(file.path(LOCAL_DIR, "u24_cr_mover.parquet"))); setnames(crM, "MRN", "key")
kM <- kdigo(dM[, .(LOG_ID, key = MRN, t_in = as.numeric(in_or), t_out = as.numeric(out_or))], crM)
dM <- merge(dM, kM[, .(LOG_ID, eval, aki2)], by = "LOG_ID")
rp <- as.data.table(read_parquet(file.path(LOCAL_DIR, "u24_reop_mover.parquet"))); rp[, keep2 := h2c_keep(rp)]
dM[, `:=`(reop = as.integer(LOG_ID %in% rp$LOG_ID), reop_major = as.integer(LOG_ID %in% rp[minor == FALSE]$LOG_ID), reop_c = as.integer(LOG_ID %in% rp[keep2 == TRUE]$LOG_ID))]
setorder(dM, LOG_ID); stopifnot(nrow(dM) == 730)
OB_M <- c("primary", "post_los", "death", "DISCH_DISP", "reop", "reop_major", "reop_c", "eval", "aki2")
if (mask) { set.seed(SEED_PERM_M); i <- sample.int(nrow(dM)); dM[, (OB_M) := lapply(.SD, function(z) z[i]), .SDcols = OB_M] }
dM[, nh_r0 := fifelse(death == 0 & !is.na(DISCH_DISP), as.integer(!grepl("^Home", DISCH_DISP)), NA_integer_)]
dM[, comp := as.integer(death == 1 | reop == 1 | aki2 %in% 1L | nh_r0 %in% 1L)]
dM[, `:=`(art = as.integer(bp_source %in% "有创动脉"), hrs = exp(log_dur) / 60)]
ZM <- zmat(dM, COV_FULL); yM <- dM$primary

# ---------- 暴露侧：发作、处理、分解（不受置换影响） ----------
inM <- must(mover_bp_inputs, dM$LOG_ID); bM <- must(bp_intervals, inM$bp, inM$win); rm(inM)
ep <- episodes_full(bM); stopifnot(max(abs(capped_minutes(ep[, .(LOG_ID, len)], dM$LOG_ID) - dM$H1)) < 1e-9)
win <- dM[, .(LOG_ID, MRN, in_or, out_or)]
v <- must(vaso_records, win); et <- must(episode_treatment, ep, v)
an <- dM[, .(LOG_ID, an_s = fifelse(is.na(an_s), in_or, an_s))]
Dm <- must(induction_minutes, bM, an)
pc <- et[, .(A = sum(A), B = sum(B), C = sum(C)), by = LOG_ID]
dM <- merge(dM, pc, by = "LOG_ID", all.x = TRUE); dM <- merge(dM, Dm, by = "LOG_ID", all.x = TRUE)
for (k in c("A", "B", "C", "D")) dM[is.na(get(k)), (k) := 0]
setorder(dM, LOG_ID); stopifnot(max(abs(dM$A + dM$B + dM$C - dM$H1)) < 1e-9, identical(dM$LOG_ID, sort(dM$LOG_ID)))
e3 <- et[len >= 3]
sp2 <- e3[, .(m1 = if (any(treated)) median(ttt[treated]) else NA_real_, prop5 = mean(treated & ttt < 5)), by = LOG_ID]
dM <- merge(dM, sp2, by = "LOG_ID", all.x = TRUE); setorder(dM, LOG_ID)
# 术后病房（出手术室后 2–24 小时）
pb <- must(postop_nibp, dM$LOG_ID, dM[, .(LOG_ID, out_or)])
wd <- pb[h > 2 & h <= 24][, hypo := (map < 65) %in% TRUE | (sbp < 90) %in% TRUE]
wds <- wd[, .(n_read = .N, n_hypo = sum(hypo)), by = LOG_ID]
dM <- merge(dM, wds, by = "LOG_ID", all.x = TRUE); setorder(dM, LOG_ID); dM[, post_hypo := as.integer(n_hypo > 0)]
# 出血、液体（时间窗内记录求和）
io <- as.data.table(read_parquet(file.path(LOCAL_DIR, "u24b_flow_io_r0.parquet")))
io[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]; io <- merge(io, dM[, .(LOG_ID, in_or, out_or)], by = "LOG_ID")[!is.na(t) & t >= in_or & t <= out_or]
io[, item := fcase(grepl("^QBL", toupper(FLO_DISPLAY_NAME)), "qbl", grepl("URINE OUTPUT", toupper(FLO_DISPLAY_NAME)), "uo", toupper(FLO_DISPLAY_NAME) == "VOLUME", "vol", default = NA_character_)]
io[, val := suppressWarnings(as.numeric(MEAS_VALUE))]
ios <- dcast(io[!is.na(item) & !is.na(val), .(s = sum(val)), by = .(LOG_ID, item)], LOG_ID ~ item, value.var = "s")
dM <- merge(dM, ios, by = "LOG_ID", all.x = TRUE); setorder(dM, LOG_ID)
# 升压药剂量（实施说明第 17 条）
vv <- v[MAR_ACTION_NM != "Canceled Entry"][, dose := suppressWarnings(as.numeric(ADMIN_SIG))]
vv[, rate_rec := !is.na(DOSE_UNIT_NM) & grepl("/min", DOSE_UNIT_NM)]
ph <- vv[drug == "Phenylephrine"]
ph_bol <- ph[rate_rec == FALSE & MAR_ACTION_NM == "Given" & !is.na(dose), .(mcg = sum(fifelse(DOSE_UNIT_NM %in% "mg", dose * 1000, dose))), by = LOG_ID]
pr_ <- ph[(rate_rec == TRUE & MAR_ACTION_NM %in% c("New Bag", "Rate Change", "Restarted", "Rate Verify")) | (infusion == TRUE & MAR_ACTION_NM == "Stopped")]
pr_ <- merge(pr_, dM[, .(LOG_ID, out_or_n = as.numeric(out_or))], by = "LOG_ID")[order(LOG_ID, tt)]
pr_[, `:=`(r = fifelse(MAR_ACTION_NM == "Stopped", 0, fifelse(is.na(dose), 0, dose)), t_end = shift(tt, type = "lead")), by = LOG_ID]
pr_[is.na(t_end), t_end := out_or_n]
ph_inf <- pr_[, .(mcg = sum(r * pmax(0, t_end - tt) / 60)), by = LOG_ID]
phd <- rbind(ph_bol, ph_inf)[, .(phe = sum(mcg)), by = LOG_ID]
epd <- vv[drug == "Ephedrine" & MAR_ACTION_NM == "Given" & !is.na(dose), .(eph = sum(dose)), by = LOG_ID]
dM <- merge(merge(dM, phd, by = "LOG_ID", all.x = TRUE), epd, by = "LOG_ID", all.x = TRUE); setorder(dM, LOG_ID)
dM[is.na(phe), phe := 0]; dM[is.na(eph), eph := 0]

# ============================================================
# 数据：VitalDB（只用于 X7 主要结局）
# ============================================================
dV <- must(pop_VDB, TRUE); setorder(dV, LOG_ID); stopifnot(nrow(dV) == 1326)
if (mask) { set.seed(SEED_PERM_V); i <- sample.int(nrow(dV)); dV[, primary := primary[i]] }
ZV <- zmat(dV, COV_FULL)

# ============================================================
# 参照模型（真实模式下须重现已报告值）
# ============================================================
r_prim <- rt(fitX, ZM, dM$H1 / 10, yM); r_spl <- rt(fit_spl, ZM, dM$H1, yM)
r_v <- rt(fitX, ZV, dV$H1 / 10, dV$primary); r_vs <- rt(fit_spl, ZV, dV$H1, dV$primary)
r_h2s <- rt(fitX, ZM, dM$H1 / 10, dM$reop_major)
dS <- dM[death == 0 & !is.na(nh_r0)]; ZS <- zmat(droplevels(dS), COV_FULL)
r_h3 <- rt(fitX, ZS, dS$H1 / 10, dS$nh_r0)
oc <- function(f) if (is.null(f)) "拟合失败" else orci(f$b[1], sqrt(f$V[1, 1]))
nul <- c(prim = is.null(r_prim), spl = is.null(r_spl), v = is.null(r_v), vs = is.null(r_vs), h2s = is.null(r_h2s), h3 = is.null(r_h3))
if (any(nul)) message("参照模型拟合失败：", paste(names(nul)[nul], collapse = "、"))
ref_chk <- c(oc(r_prim), f3(spl_p(r_spl)), oc(r_v), f3(spl_p(r_vs)), oc(r_h2s), oc(r_h3))
if (!mask && !identical(ref_chk, c("1.10 (1.04–1.17)", "0.004", "1.05 (0.98–1.12)", "0.358", "1.12 (1.04–1.20)", "1.12 (1.05–1.20)"))) stop("参照模型没有重现已报告值：", paste(ref_chk, collapse = "；"))
RES$ref <- ref_chk

# ============================================================
# X1 分解模型
# ============================================================
x1_1 <- rt(fitX, ZM, cbind(dM$H1 / 10), yM)
x1_2 <- rt(fitX, ZM, cbind(dM$A / 10, dM$B / 10, dM$C / 10), yM)
x1_3 <- rt(fitX, ZM, cbind(dM$D / 10, (dM$H1 - dM$D) / 10), yM)
RES$X1 <- list(m1 = x1_1, m2 = x1_2, m3 = x1_3,
  lr = if (!is.null(x1_1) && !is.null(x1_2)) { L <- x1_1$dev - x1_2$dev; c(chi2 = L, p = pchisq(L, 2, lower.tail = FALSE)) } else c(chi2 = NA, p = NA),
  p_bc = if (!is.null(x1_2)) pw(x1_2$b, x1_2$V, 2, 3) else NA, p_d = if (!is.null(x1_3)) pw(x1_3$b, x1_3$V, 1, 2) else NA,
  tot = c(A = sum(dM$A), B = sum(dM$B), C = sum(dM$C), D = sum(dM$D), H1 = sum(dM$H1)))

# ============================================================
# X2 处理速度
# ============================================================
s_a <- dM[!is.na(m1)]; s_b <- dM[!is.na(prop5)]
Za <- zmat(droplevels(s_a), COV_FULL); Zb <- zmat(droplevels(s_b), COV_FULL)
RES$X2 <- list(na = nrow(s_a), eva = sum(s_a$primary), nb = nrow(s_b), evb = sum(s_b$primary),
  a = rt(fitX, Za, cbind(s_a$H1 / 10, s_a$m1 / 5), s_a$primary), a0 = rt(fitX, Za, cbind(s_a$H1 / 10), s_a$primary),
  b = rt(fitX, Zb, cbind(s_b$H1 / 10, s_b$prop5 / 0.25), s_b$primary), b0 = rt(fitX, Zb, cbind(s_b$H1 / 10), s_b$primary))
sev <- function(d) { G <- list(`ASA` = fifelse(d$asa3 == "1-2", "≤2", "≥3"), `Age` = fifelse(d$age >= 75, "≥75", "<75"),
  `Procedure` = as.character(factor(d$proc, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"), labels = c("Colorectal", "Pancreatic", "Gastric", "Oesophageal", "Hepatobiliary"))),
  `Arterial line` = fifelse(d$art == 1, "Yes", "No"))
  rbindlist(lapply(names(G), function(g) d[, .(n = .N, m1 = qtxt(m1[!is.na(m1)], 1), n1 = sum(!is.na(m1)), p5 = qtxt(100 * prop5[!is.na(prop5)], 0)), keyby = .(lev = G[[g]])][, grp := g])) }
RES$X2$sev <- sev(dM[!is.na(prop5)])

# ============================================================
# X3 术后病房低血压（覆盖率 98.5% ≥70%）
# ============================================================
s3 <- dM[!is.na(n_read) & n_read > 0]; Z3 <- zmat(droplevels(s3), COV_FULL)
RES$X3 <- list(n = nrow(s3), ev = sum(s3$primary), reads = sum(s3$n_read), hypo_reads = sum(s3$n_hypo), cases_hypo = sum(s3$post_hypo),
  with = rt(fitX, Z3, cbind(s3$H1 / 10, s3$post_hypo), s3$primary), without = rt(fitX, Z3, cbind(s3$H1 / 10), s3$primary))

# ============================================================
# X4 出血、液体与升压药剂量（覆盖率均 ≥50%）
# ============================================================
X4V <- list(qbl = list(lab = "log(QBL + 1), per 1 log-unit", sub = !is.na(dM$qbl), f = function(d) log(d$qbl + 1), iqr = FALSE),
            vol = list(lab = "Fluid volume per case hour (mL/h)", sub = !is.na(dM$vol), f = function(d) d$vol / d$hrs, iqr = TRUE),
            uo = list(lab = "Urine output per case hour (mL/h)", sub = !is.na(dM$uo), f = function(d) d$uo / d$hrs, iqr = TRUE),
            phe = list(lab = "Phenylephrine dose per case hour (mcg/h)", sub = rep(TRUE, nrow(dM)), f = function(d) d$phe / d$hrs, iqr = TRUE),
            eph = list(lab = "Ephedrine dose per case hour (mg/h)", sub = rep(TRUE, nrow(dM)), f = function(d) d$eph / d$hrs, iqr = TRUE))
RES$X4 <- lapply(X4V, function(q) { d <- dM[q$sub]; Z <- zmat(droplevels(d), COV_FULL); z <- q$f(d)
  sc <- if (q$iqr) { s <- IQR(z); if (s > 0) s else 1 } else 1
  list(n = nrow(d), ev = sum(d$primary), scale = sc, scale_note = if (q$iqr) (if (IQR(z) > 0) "IQR" else "IQR = 0，改为每 1 单位") else "1",
       med = median(z), with = rt(fitX, Z, cbind(d$H1 / 10, z / sc), d$primary), without = rt(fitX, Z, cbind(d$H1 / 10), d$primary)) })

# ============================================================
# X5 效应修饰
# ============================================================
MODS <- list(`ASA ≥3` = as.integer(dM$asa3 != "1-2"), `Age ≥75` = as.integer(dM$age >= 75), `Open (vs laparoscopic or robotic)` = as.integer(dM$mis == 0), `Arterial line` = dM$art)
RES$X5 <- lapply(MODS, function(mm) { x <- dM$H1 / 10
  add_main <- qr(cbind(ZM, mm))$rank > qr(ZM)$rank                                # ASA ≥3、开放手术的主效应已由协变量（ASA 三类、入路）表示：不重复加入，否则信息矩阵奇异
  f <- rt(function() { X <- if (add_main) cbind(ZM, mod = mm, ex = x, exm = x * mm) else cbind(ZM, ex = x, exm = x * mm); g <- fit_glm(X, yM, n_expo = 2); if (is.null(g)) return(NULL)
    k <- ncol(X) - 1:0; V <- vc(g)[k, k]; b <- unname(g$coef[k]); list(b = b, V = V) })
  lay <- data.table(mod = mm, y = yM)[, .(n = .N, ev = sum(y)), keyby = mod]
  list(f = f, lay = lay, add_main = add_main) })

# ============================================================
# X6 硬结局的剂量反应形状
# ============================================================
CON <- list(c(15, 0), c(30, 15), c(60, 30), c(60, 0))
contr <- function(f) rbindlist(lapply(CON, function(cc) { dB <- drop(basis(cc[1]) - basis(cc[2]))
  data.table(contrast = sprintf("%d vs %d minutes", cc[1], cc[2]), b = sum(dB * f$b), se = sqrt(drop(t(dB) %*% f$V %*% dB))) }))
X6O <- list(h2s = list(lab = "Reoperation, excluding minor procedures (U24 H2 sensitivity)", d = dM, y = "reop_major"),
            h3 = list(lab = "Non-home discharge, R0 classification (survivors)", d = dS, y = "nh_r0"),
            h4 = list(lab = "Composite: death, reoperation, AKI stage ≥2 or non-home discharge (R0 classification)", d = dM, y = "comp"))
RES$X6 <- lapply(X6O, function(o) { d <- droplevels(o$d); Z <- zmat(d, COV_FULL); y <- d[[o$y]]; f <- rt(fit_spl, Z, d$H1, y)
  list(n = nrow(d), ev = sum(y), p = spl_p(f), con = if (is.null(f)) NULL else contr(f)) })
fd <- as.data.frame(dM[, c("reop_c", COV_FULL, "H1"), with = FALSE]); fd$x10 <- fd$H1 / 10
ff <- rt(function() logistf(as.formula(paste("reop_c ~ x10 +", paste(COV_FULL, collapse = " + "))), data = fd))
RES$X6$h2c <- list(n = nrow(fd), ev = sum(fd$reop_c), b = if (is.null(ff)) NA else unname(coef(ff)["x10"]),
                   lo = if (is.null(ff)) NA else unname(ff$ci.lower["x10"]), hi = if (is.null(ff)) NA else unname(ff$ci.upper["x10"]), p = if (is.null(ff)) NA else unname(ff$prob["x10"]))

# ============================================================
# X7 三段折线
# ============================================================
segs <- function(x, k1, k2) cbind(pmin(x, k1), pmin(pmax(x - k1, 0), k2 - k1), pmax(x - k2, 0)) / 10
X7O <- list(`Primary outcome, MOVER` = list(d = dM, Z = ZM, y = "primary"), `Primary outcome, VitalDB` = list(d = dV, Z = ZV, y = "primary"),
            `Non-home discharge (H3), MOVER` = list(d = dS, Z = ZS, y = "nh_r0"), `Composite (H4), MOVER` = list(d = dM, Z = ZM, y = "comp"))
BRK <- list(c(15, 30), c(10, 30), c(15, 45), c(20, 40))
RES$X7 <- lapply(X7O, function(o) { y <- o$d[[o$y]]; fl <- rt(fitX, o$Z, cbind(o$d$H1 / 10), y)
  list(n = nrow(o$d), ev = sum(y), lin = fl, br = lapply(BRK, function(k) { fp_ <- rt(fitX, o$Z, segs(o$d$H1, k[1], k[2]), y)
    if (is.null(fp_) || is.null(fl)) return(list(k = k, f = fp_))
    L <- fl$dev - fp_$dev; list(k = k, f = fp_, lr = L, p_lr = pchisq(L, 2, lower.tail = FALSE), p31 = pw(fp_$b, fp_$V, 3, 1), daic = fp_$aic - fl$aic) })) })

# ============================================================
# X8 硬结局的绝对风险与潜在影响
# ============================================================
ref_pat <- function(d) { dur <- exp(d$log_dur)
  data.table(who = c("A", "B"), age = c(55, 75), female = 0L, asa3 = factor(c("1-2", "3"), levels = levels(d$asa3)),
             proc = factor(c("结直肠", "胰腺"), levels = levels(d$proc)), mis = c(1L, 0L), log_dur = log(c(median(dur), quantile(dur, .75, names = FALSE))),
             dx_htn = c(0L, 1L), dx_dm = c(0L, 1L), dx_ckd = 0L, dx_anemia = 0L, dur = c(median(dur), quantile(dur, .75, names = FALSE))) }
T1_of <- function(d, Z, f) { rp_ <- ref_pat(d); Zr <- zmat(rp_, COV_FULL); stopifnot(identical(colnames(Zr), colnames(Z)))
  rbindlist(lapply(1:2, function(r) rbindlist(lapply(c(0, 15, 30, 60), function(x) {
    x1 <- c(Zr[r, ], basis(x)); x0 <- c(Zr[r, ], basis(0)); eta <- sum(x1 * f$coef); se <- sqrt(drop(t(x1) %*% f$Vall %*% x1))
    p1_ <- plogis(eta); p0 <- plogis(sum(x0 * f$coef)); g <- p1_ * (1 - p1_) * x1 - p0 * (1 - p0) * x0; sd <- sqrt(drop(t(g) %*% f$Vall %*% g))
    data.table(who = rp_$who[r], dur = rp_$dur[r], x = x, p = p1_, lo = plogis(eta - Z975 * se), hi = plogis(eta + Z975 * se), rd = p1_ - p0, rd_lo = p1_ - p0 - Z975 * sd, rd_hi = p1_ - p0 + Z975 * sd) })))) }
g_stats <- function(f, Z, xs) { obs <- mean(f$mu); sc <- vapply(xs, function(v_) mean(pred_p(f, Z, v_)), numeric(1))
  c(obs = obs, sc, setNames(obs - sc, paste0("diff_", names(xs))), setNames((obs - sc) / obs, paste0("pif_", names(xs)))) }
G_of <- function(d, Z, y, f, seed) { xs <- list(b = pmin(d$H1, 15), c = pmin(d$H1, 30), d = capped_minutes(ep[, .(LOG_ID, len)], d$LOG_ID, 5)); pt <- g_stats(f, Z, xs); n <- nrow(d)
  set.seed(seed); idx <- matrix(replicate(NBOOT, sample.int(n, replace = TRUE)), nrow = n)
  B <- matrix(NA_real_, NBOOT, length(pt), dimnames = list(NULL, names(pt))); B2 <- B; nfail <- 0L; nfail2 <- 0L
  for (r in seq_len(NBOOT)) { i <- idx[, r]; xi <- lapply(xs, function(v_) v_[i])
    fb <- rt(fit_spl, Z[i, , drop = FALSE], d$H1[i], y[i]); if (is.null(fb)) nfail <- nfail + 1L else B[r, ] <- g_stats(fb, Z[i, , drop = FALSE], xi)
    fb2 <- rt(fit_spl_len, Z[i, , drop = FALSE], d$H1[i], y[i]); if (is.null(fb2)) nfail2 <- nfail2 + 1L else B2[r, ] <- g_stats(fb2, Z[i, , drop = FALSE], xi) }
  list(pt = pt, lo = apply(B, 2, quantile, 0.025, na.rm = TRUE), hi = apply(B, 2, quantile, 0.975, na.rm = TRUE), nfail = nfail,
       lo2 = apply(B2, 2, quantile, 0.025, na.rm = TRUE), hi2 = apply(B2, 2, quantile, 0.975, na.rm = TRUE), nfail2 = nfail2) }
# 补充区间（置换试跑后、任何真实结局运行之前加入；计划规定的写法照旧为主）：重抽样中只把「不收敛或样条系数缺失」算作失败，
#   不用 v1.1 的分离警告与 U15 稳定性检查——这两条规则针对暴露系数的估计；g 计算的目标是队列平均预测风险，不受稀疏协变量组分离的影响
fit_spl_len <- function(Z, x, y) { X <- cbind(Z, basis(x)); f <- suppressWarnings(glm.fit(X, y, family = binomial()))
  k <- ncol(X) - 1:0; if (!f$converged || anyNA(f$coefficients[k])) return(NULL); cf <- f$coefficients; cf[is.na(cf)] <- 0; list(coef = cf, mu = f$fitted.values) }
dS2 <- droplevels(dS); fS <- rt(fit_spl, ZS, dS2$H1, dS2$nh_r0); fC <- rt(fit_spl, ZM, dM$H1, dM$comp)
if (is.null(fS) || is.null(fC)) stop("X8 样条模型拟合失败")
RES$X8 <- list(h3 = list(T1 = T1_of(dS2, ZS, fS), G = G_of(dS2, ZS, dS2$nh_r0, fS, SEED_BOOT_H3)), h4 = list(T1 = T1_of(dM, ZM, fC), G = G_of(dM, ZM, dM$comp, fC, SEED_BOOT_H4)))
u14_save(RES, "U24b_results")

# ============================================================
# 报告
# ============================================================
tot <- RES$X1$tot
out <- c(if (mask) "# U24b 探索批：置换结局试跑（结局相关数值全部打码）" else "# U24b 探索批：结果（真实结局；exploratory）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U24b_explore.R`（U24b_MODE=", MODE, "）　　计划：tag u24b-plan-r1　　自助法 ", NBOOT, " 次　　logistf 1.26.1"), "",
  "**探索性分析（exploratory, hypothesis-generating）**：全部结果已知之后决定；计划在运行前冻结，事后完整报告，不删不选；不做多重比较校正。任何由此产生的「重点」须在独立人群中确认（确认方案在 OSF 登记之后）后才能写成主要结论。MOVER 计数按 <11 规则；VitalDB 写精确数。", "",
  paste0("参照模型（重现已报告值）：R0 主模型 ", m(RES$ref[1]), "，样条 P ", m(RES$ref[2]), "；VitalDB ", m(RES$ref[3]), "，样条 P ", m(RES$ref[4]),
         "；U24 H2 敏感性 ", m(RES$ref[5]), "；U24 H3（R0 归类）", m(RES$ref[6]), "。"), "",
  "第 1 节的描述（给药时间精度、分解比例、处理速度分布、覆盖率、确认人群规模、H2c 名称）见 output_safe/U24b_input_check.md。", "")
# X1
rowX <- function(lab, f, i) data.table(Term = lab, `OR per 10 minutes (95% CI)` = or1(f, i), P = p1(f, i))
out <- c(out, "## X1 Decomposition of cumulative MAP < 65 minutes (primary outcome; MOVER, n = 730)", "",
  sprintf("Cohort totals: A untreated %.1f%%, B before first treatment %.1f%%, C after first treatment %.1f%% of all MAP < 65 minutes; D (first 30 min after anaesthesia start, overlaps A–C) %.1f%%.",
          100 * tot[["A"]] / tot[["H1"]], 100 * tot[["B"]] / tot[["H1"]], 100 * tot[["C"]] / tot[["H1"]], 100 * tot[["D"]] / tot[["H1"]]), "",
  mdt(rbind(rowX("Model 1: cumulative minutes", RES$X1$m1, 1), rowX("Model 2: A, untreated and self-resolving", RES$X1$m2, 1), rowX("Model 2: B, before first treatment", RES$X1$m2, 2),
            rowX("Model 2: C, persisting after first treatment", RES$X1$m2, 3), rowX("Model 3: D, induction period", RES$X1$m3, 1), rowX("Model 3: outside the induction period", RES$X1$m3, 2))), "",
  paste0("Model 2 vs model 1 (likelihood ratio, 2 df): ", m(sprintf("χ² = %s, P = %s", f2(RES$X1$lr[["chi2"]]), fp(RES$X1$lr[["p"]]))), "; B = C (Wald): P = ", m(fp(RES$X1$p_bc)),
         "; model 3, D = non-induction (Wald): P = ", m(fp(RES$X1$p_d)), "."), "",
  "Pre-specified reading (not a decision rule): B largest → minutes that could have been treated but were not; C largest → hypotension refractory to vasopressors, more like a marker of severity; A largest or all similar → the decomposition adds no information.", "")
# X2
x2 <- RES$X2
out <- c(out, "## X2 Speed of treatment (cases with at least one episode ≥3 min)", "",
  mdt(rbind(data.table(Model = "Median time to first treatment (treated episodes ≥3 min), per 5 min", n = fmt_n(x2$na), Events = m(fmt_n(x2$eva)),
                       `Speed OR (95% CI)` = or1(x2$a, 2), `P` = p1(x2$a, 2), `Exposure OR per 10 min, with speed` = or1(x2$a, 1), `Exposure OR per 10 min, same subset without speed` = or1(x2$a0, 1)),
            data.table(Model = "Share of episodes ≥3 min treated within 5 min, per 25 percentage points", n = fmt_n(x2$nb), Events = m(fmt_n(x2$evb)),
                       `Speed OR (95% CI)` = or1(x2$b, 2), `P` = p1(x2$b, 2), `Exposure OR per 10 min, with speed` = or1(x2$b, 1), `Exposure OR per 10 min, same subset without speed` = or1(x2$b0, 1)))), "",
  "**Speed of treatment by markers of severity (exposure and covariates only)**", "",
  mdt(x2$sev[, .(Characteristic = grp, Category = lev, n = vapply(n, fmt_n, ""), `Median time to first treatment, min (IQR)` = ifelse(n1 < MIN_CELL, "—", m1),
                 `Treated within 5 min, % of episodes ≥3 min, median (IQR)` = ifelse(n < MIN_CELL, "—", p5))]), "")
# X3
x3 <- RES$X3
out <- c(out, "## X3 Postoperative ward hypotension (2–24 h after leaving the operating room; MAP < 65 or SBP < 90)", "",
  sprintf("Cases with ward readings: %s; ward readings %s, of which hypotensive %s (%.1f%%); cases with any hypotensive reading %s.",
          fmt_n(x3$n), fmt_n(x3$reads), fmt_n(x3$hypo_reads), 100 * x3$hypo_reads / x3$reads, cnt_pct(x3$cases_hypo, x3$n)), "",
  mdt(data.table(Model = c("Intraoperative minutes only (same subset)", "Intraoperative minutes + any ward hypotension"), n = fmt_n(x3$n), Events = m(fmt_n(x3$ev)),
                 `Intraoperative OR per 10 min (95% CI)` = c(or1(x3$without, 1), or1(x3$with, 1)), `Ward hypotension OR (95% CI)` = c("—", or1(x3$with, 2)), `P (ward)` = c("—", p1(x3$with, 2)))), "")
# X4
out <- c(out, "## X4 Blood loss, fluids and vasopressor doses (each added to the R0 model separately)", "",
  mdt(rbindlist(lapply(names(RES$X4), function(k) { r <- RES$X4[[k]]
    data.table(Variable = X4V[[k]]$lab, n = fmt_n(r$n), Events = m(fmt_n(r$ev)), Scale = if (r$scale_note == "1") "per 1" else sprintf("per %s (%s)", r$scale_note, trimws(formatC(r$scale, format = "g", digits = 3))),
               `Variable OR (95% CI)` = or1(r$with, 2), P = p1(r$with, 2), `Exposure OR per 10 min, without` = or1(r$without, 1), `Exposure OR per 10 min, with` = or1(r$with, 1)) }))), "",
  "Fluids and urine: sums of the records within the operating-room window (cases with records only); vasopressor doses: boluses plus integrated infusion rates (0 if not given; all 730 cases).", "")
# X5
x5row <- function(nm, r) { L <- r$lay; rep_ok <- L$ev >= MIN_CELL & (L$n - L$ev) >= MIN_CELL
  st <- function(j) { if (is.null(r$f)) return("拟合失败"); if (!rep_ok[j]) return(m("not reported (small cells)"))
    b <- if (j == 1) r$f$b[1] else r$f$b[1] + r$f$b[2]; s <- if (j == 1) sqrt(r$f$V[1, 1]) else sqrt(r$f$V[1, 1] + r$f$V[2, 2] + 2 * r$f$V[1, 2]); m(orci(b, s)) }
  data.table(Modifier = nm, `Main effect` = if (r$add_main) "added" else "already in covariates", `n (no / yes)` = paste(fmt_n(L$n[1]), "/", fmt_n(L$n[2])), `OR per 10 min, modifier = no` = st(1), `OR per 10 min, modifier = yes` = st(2),
             `Interaction P` = if (is.null(r$f)) "—" else m(fp(2 * pnorm(-abs(r$f$b[2] / sqrt(r$f$V[2, 2])))))) }
out <- c(out, "## X5 Effect modification (primary outcome; linear exposure × modifier)", "", mdt(rbindlist(lapply(names(RES$X5), function(k) x5row(k, RES$X5[[k]])))), "")
# X6
out <- c(out, "## X6 Dose–response shape for hard outcomes (MOVER; spline knots 1/15/73.9)", "")
for (k in names(RES$X6)[names(RES$X6) != "h2c"]) { r <- RES$X6[[k]]
  out <- c(out, sprintf("**%s** — n = %s, events %s, spline overall P %s", X6O[[k]]$lab, fmt_n(r$n), m(fmt_n(r$ev)), m(fp(r$p))), "",
           if (is.null(r$con)) "拟合失败" else mdt(r$con[, .(Contrast = contrast, `OR (95% CI)` = m(orci(b, se)), P = m(fp(2 * pnorm(-abs(b / se)))))]), "") }
h2c <- RES$X6$h2c
out <- c(out, sprintf("**Return to the operating room (H2c; Firth logistic, logistf 1.26.1; linear only)** — n = %s, events %s (below 30; fitted with Firth as the plan specifies): OR per 10 minutes %s, P %s (profile-likelihood CI).",
                      fmt_n(h2c$n), m(fmt_n(h2c$ev)), m(sprintf("%s (%s–%s)", f2(exp(h2c$b)), f2(exp(h2c$lo)), f2(exp(h2c$hi)))), m(fp(h2c$p))), "")
# X7
out <- c(out, "## X7 Three-segment piecewise-linear model (OR per 10 minutes within each segment)", "")
for (k in names(RES$X7)) { r <- RES$X7[[k]]
  rows <- rbindlist(lapply(r$br, function(z) { lab <- sprintf("%d/%d%s", z$k[1], z$k[2], if (identical(z$k, c(15, 30))) " (main)" else "")
    if (is.null(z$f)) return(data.table(Breakpoints = lab, `Segment 1` = "拟合失败", `Segment 2` = "", `Segment 3` = "", `Equal slopes (LR, 2 df) P` = "", `Segment 3 − segment 1 (Wald) P` = "", `AIC difference vs linear` = ""))
    data.table(Breakpoints = lab, `Segment 1` = or1(z$f, 1), `Segment 2` = or1(z$f, 2), `Segment 3` = or1(z$f, 3), `Equal slopes (LR, 2 df) P` = m(fp(z$p_lr)),
               `Segment 3 − segment 1 (Wald) P` = m(fp(z$p31)), `AIC difference vs linear` = m(sprintf("%+.2f", z$daic))) }))
  out <- c(out, sprintf("**%s** — n = %s, events %s; linear OR per 10 min %s", k, if (grepl("VitalDB", k)) format(r$n, big.mark = ",") else fmt_n(r$n),
                        m(if (grepl("VitalDB", k)) format(r$ev, big.mark = ",") else fmt_n(r$ev)), or1(r$lin, 1)), "", mdt(rows), "") }
out <- c(out, "Segments: 0 to k1 minutes, k1 to k2 minutes, and beyond k2 minutes (e.g. 40 minutes at 15/30 = 15 + 15 + 10). Pre-specified reading: segment 3 clearly above segment 1, in the same direction for the primary outcome, H3 and H4, supports the \"risk concentrated in prolonged hypotension\" line; otherwise it is not supported.", "")
# X8
# 自助法失败（重抽样中模型拟合失败，多为小术式组的分离）：剔除并报告；>5% 时标为「不稳定」（同模块 A、E 的规则），区间只作参考
bfail <- function(k, k2) sprintf("Bootstrap refits that failed under the plan's fitting rules (v1.1 failure rule and U15 stability check; excluded): %d of %d (%.1f%%)%s. Supplementary interval (added after the permuted dry run, before any real-outcome run): all refits that converged, failures %d of %d — the target is the cohort-average predicted risk, which separation in a sparse covariate group does not distort.",
  k, NBOOT, 100 * k / NBOOT, if (k / NBOOT > 0.05) " — **unstable (>5% failures); the main intervals are indicative only**" else "", k2, NBOOT)
t1tab <- function(x) x[, .(`Reference patient` = who, `Case duration (min)` = sprintf("%.0f", dur), `MAP < 65 (min)` = x, `Predicted probability (95% CI)` = m(pci(p, lo, hi)),
  `Risk difference vs 0 min, percentage points (95% CI)` = ifelse(x == 0, "—", m(sprintf("%s (%s to %s)", f1(100 * rd), f1(100 * rd_lo), f1(100 * rd_hi)))))]
gtab <- function(r) { s <- c(b = "Capped at 15 min (MPOG BP-03 met)", c = "Capped at 30 min", d = "Each episode truncated at 5 min")
  rbind(data.table(Scenario = "Observed (model-fitted)", `Expected proportion (95% CI)` = m(pci(r$pt[["obs"]], r$lo[["obs"]], r$hi[["obs"]])), `Absolute difference, percentage points (95% CI)` = "—", `Potential impact fraction (95% CI)` = "—", `Supplementary 95% CI, all converged refits: absolute difference; PIF` = "—"),
        rbindlist(lapply(names(s), function(k) data.table(Scenario = s[[k]], `Expected proportion (95% CI)` = m(pci(r$pt[[k]], r$lo[[k]], r$hi[[k]])),
          `Absolute difference, percentage points (95% CI)` = m(sprintf("%s (%s to %s)", f1(100 * r$pt[[paste0("diff_", k)]]), f1(100 * r$lo[[paste0("diff_", k)]]), f1(100 * r$hi[[paste0("diff_", k)]]))),
          `Potential impact fraction (95% CI)` = m(pci(r$pt[[paste0("pif_", k)]], r$lo[[paste0("pif_", k)]], r$hi[[paste0("pif_", k)]])),
          `Supplementary 95% CI, all converged refits: absolute difference; PIF` = m(sprintf("%s to %s; %s–%s%%", f1(100 * r$lo2[[paste0("diff_", k)]]), f1(100 * r$hi2[[paste0("diff_", k)]]),
                                                                                      f1(100 * r$lo2[[paste0("pif_", k)]]), f1(100 * r$hi2[[paste0("pif_", k)]]))))))) }
out <- c(out, "## X8 Absolute risk and potential impact for hard outcomes — **if the association were causal**", "",
  "Reference patients A (55 years, male, ASA 1–2, laparoscopic colorectal, median duration, no comorbidities) and B (75 years, male, ASA 3, open pancreatic, 75th-percentile duration, hypertension and diabetes); spline models with all R0 covariates.", "",
  "**Non-home discharge (H3, R0 classification; survivors)**", "", mdt(t1tab(RES$X8$h3$T1)), "", bfail(RES$X8$h3$G$nfail, RES$X8$h3$G$nfail2), "", mdt(gtab(RES$X8$h3$G)), "",
  "**Composite (H4)**", "", mdt(t1tab(RES$X8$h4$T1)), "", bfail(RES$X8$h4$G$nfail, RES$X8$h4$G$nfail2), "", mdt(gtab(RES$X8$h4$G)), "",
  "These figures assume a causal association fully explained by hypotension; they are not estimates of the effect of any intervention.")
writeLines(out, file.path(OUT_DIR, if (mask) "U24b_dryrun.md" else "U24b_results.md"), useBytes = TRUE)
d14 <- Sys.getenv("U14_RESULT_DIR"); if (nzchar(d14)) { dir.create(d14, showWarnings = FALSE, recursive = TRUE); writeLines("done", file.path(d14, "U24b_done_1.flag")) }
message("完成（", MODE, "）")
