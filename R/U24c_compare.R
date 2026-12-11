# ============================================================
# U24c（2026-10-21）：R0 中的连续 vs 二分拟合比较（post hoc；全部结果已知之后决定；不登记 OSF）
# 计划：protocol/U24c_binary_vs_continuous_plan.md（tag u24c-plan-r1）；实施说明：protocol/U24c_implementation_notes.md
#   结局：主要结局（MOVER、VitalDB）、非回家出院（R0 归类；存活者）、复合结局（MOVER，同 U24b X6）
#   模型（fit_glm，协变量 COV_FULL）：1 线性（每 10 分钟）；2 ≥15 分钟二分（BP-03 不达标）；3 ≥30 分钟二分；4 线性 + ≥15 分钟二分
# 运行模式（U24c_MODE；规则同 U12_lib.R::u12_mode）：permuted（默认，结局整体置换、结局相关数值打码 → output_safe/U24c_dryrun.md）；
#   real：须同时设置 U_REAL_OUTCOME=YES_AFTER_OSF_V2，否则在读取任何数据之前「已拦截」→ output_safe/U24c_results.md
# MOVER 计数按 <11 规则；VitalDB 写精确数。双次运行时另存全精度结果并写完成标记。不打印任何行级数据
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
MODE <- u12_mode("U24c_MODE")                                                     # real 且口令不对 → 在读取任何数据之前停止（「已拦截」）
if (MODE == "simulated") stop("U24c_compare.R 没有模拟模式")
source("R/U24_lib.R")
suppressPackageStartupMessages(library(arrow))
mask <- MODE == "permuted"; Z975 <- qnorm(0.975); SEED_PERM_M <- 20261028; SEED_PERM_V <- 20261029
m <- function(x) if (mask) "▪" else x
f2 <- function(x) formatC(x, format = "f", digits = 2); f3 <- function(x) formatC(x, format = "f", digits = 3)
fp <- function(p) vapply(p, function(z) if (is.na(z)) "—" else if (z < 0.001) "<0.001" else f3(z), "")
orci <- function(b, se) sprintf("%s (%s–%s)", f2(exp(b)), f2(exp(b - Z975 * se)), f2(exp(b + Z975 * se)))
vc <- function(f) { W <- f$mu * (1 - f$mu); solve(crossprod(f$X, f$X * W)) }
rt <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) NULL else r }
must <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) stop("数据步骤重试 3 次仍失败：", r$msg); r }
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
fitX <- function(Z, X, y) { X <- as.matrix(X); colnames(X) <- paste0("e", seq_len(ncol(X)))
  f <- fit_glm(cbind(Z, X), y, n_expo = ncol(X)); if (is.null(f)) return(NULL)
  k <- ncol(Z) + seq_len(ncol(X)); V <- vc(f); list(b = unname(f$coef[k]), V = unname(V[k, k, drop = FALSE]), dev = f$dev, aic = f$aic) }
RES <- list()

# ---------- MOVER R0 ----------
dM <- pop_R0(TRUE)
ex <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "post_los", "death"), colClasses = list(character = "LOG_ID"))
dM <- merge(dM, ex, by = "LOG_ID")
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
inf <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM", "DISCH_DISP"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
inf <- inf[LOG_ID %in% dM$LOG_ID][, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
dM <- merge(merge(dM, cand, by = "LOG_ID"), inf[, .(LOG_ID, in_or, out_or, DISCH_DISP)], by = "LOG_ID")
crM <- clean_cr(read_parquet(file.path(LOCAL_DIR, "u24_cr_mover.parquet"))); setnames(crM, "MRN", "key")
kM <- must(kdigo, dM[, .(LOG_ID, key = MRN, t_in = as.numeric(in_or), t_out = as.numeric(out_or))], crM)
dM <- merge(dM, kM[, .(LOG_ID, eval, aki2)], by = "LOG_ID")
rp <- as.data.table(read_parquet(file.path(LOCAL_DIR, "u24_reop_mover.parquet"))); dM[, reop := as.integer(LOG_ID %in% rp$LOG_ID)]
setorder(dM, LOG_ID); stopifnot(nrow(dM) == 730)
OB_M <- c("primary", "post_los", "death", "DISCH_DISP", "reop", "eval", "aki2")
if (mask) { set.seed(SEED_PERM_M); i <- sample.int(nrow(dM)); dM[, (OB_M) := lapply(.SD, function(z) z[i]), .SDcols = OB_M] }
dM[, nh_r0 := fifelse(death == 0 & !is.na(DISCH_DISP), as.integer(!grepl("^Home", DISCH_DISP)), NA_integer_)]
dM[, comp := as.integer(death == 1 | reop == 1 | aki2 %in% 1L | nh_r0 %in% 1L)]
ZM <- zmat(dM, COV_FULL); dS <- droplevels(dM[death == 0 & !is.na(nh_r0)]); ZS <- zmat(dS, COV_FULL)
# ---------- VitalDB ----------
dV <- must(pop_VDB, TRUE); setorder(dV, LOG_ID); stopifnot(nrow(dV) == 1326)
if (mask) { set.seed(SEED_PERM_V); i <- sample.int(nrow(dV)); dV[, primary := primary[i]] }
ZV <- zmat(dV, COV_FULL)

# ---------- 四个模型 ----------
OUTC <- list(`Primary outcome, MOVER` = list(d = dM, Z = ZM, y = "primary", ref = "1.10 (1.04–1.17)", mover = TRUE),
             `Primary outcome, VitalDB` = list(d = dV, Z = ZV, y = "primary", ref = "1.05 (0.98–1.12)", mover = FALSE),
             `Non-home discharge (R0 classification; survivors), MOVER` = list(d = dS, Z = ZS, y = "nh_r0", ref = "1.12 (1.05–1.20)", mover = TRUE),
             `Composite (death, reoperation, AKI stage ≥2 or non-home discharge), MOVER` = list(d = dM, Z = ZM, y = "comp", ref = "1.08 (1.02–1.14)", mover = TRUE))
RES$fits <- lapply(OUTC, function(o) { x <- o$d$H1; y <- o$d[[o$y]]; i15 <- as.integer(x >= 15); i30 <- as.integer(x >= 30)
  list(n = length(y), ev = sum(y), n15 = sum(i15), n30 = sum(i30),
       m1 = rt(fitX, o$Z, cbind(x / 10), y), m2 = rt(fitX, o$Z, cbind(i15), y), m3 = rt(fitX, o$Z, cbind(i30), y), m4 = rt(fitX, o$Z, cbind(x / 10, i15), y)) })
ref_chk <- vapply(names(OUTC), function(k) { f <- RES$fits[[k]]$m1; if (is.null(f)) "拟合失败" else orci(f$b[1], sqrt(f$V[1, 1])) }, "")
if (!mask && !identical(unname(ref_chk), unname(vapply(OUTC, `[[`, "", "ref")))) stop("模型 1 没有重现已报告值：", paste(ref_chk, collapse = "；"))
RES$ref <- ref_chk
u14_save(RES, "U24c_results")

# ---------- 报告 ----------
cnt <- function(x, mover) if (mover) fmt_n(x) else format(x, big.mark = ",")
out <- c(if (mask) "# U24c 连续 vs 二分拟合比较：置换结局试跑（结局相关数值全部打码）" else "# U24c 连续 vs 二分拟合比较：结果（真实结局；post hoc）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U24c_compare.R`（U24c_MODE=", MODE, "）　　计划：tag u24c-plan-r1"), "",
  "**事后分析（post hoc）**：全部结果已知之后决定；不登记 OSF；不做多重比较校正；不论结果如何全部报告。MOVER 计数按 <11 规则；VitalDB 写精确数。",
  "Models (all with the R0 covariates; VitalDB with the Module B full model): (1) cumulative MAP < 65 minutes, linear per 10 minutes; (2) ≥15 minutes (MPOG BP-03 not met); (3) ≥30 minutes; (4) linear + ≥15 minutes. AIC from the logistic likelihood; ΔAIC = AIC − AIC of model 1 (negative = better fit than the linear model). Pre-specified reading (not a decision rule): |ΔAIC| ≥ 2 is a distinguishable difference; a non-significant binary term in model 4 with no AIC gain means \"≥15 minutes\" adds nothing beyond the continuous minutes.", "")
for (k in names(OUTC)) { r <- RES$fits[[k]]; mv <- OUTC[[k]]$mover; a1 <- if (is.null(r$m1)) NA else r$m1$aic
  row <- function(lab, f, terms) { if (is.null(f)) return(data.table(Model = lab, AIC = "拟合失败", `ΔAIC vs model 1` = "—", `OR (95% CI)` = "—", P = "—"))
    data.table(Model = lab, AIC = m(formatC(f$aic, format = "f", digits = 2)), `ΔAIC vs model 1` = m(sprintf("%+.2f", f$aic - a1)),
               `OR (95% CI)` = m(paste(sprintf("%s: %s", terms, vapply(seq_along(terms), function(j) orci(f$b[j], sqrt(f$V[j, j])), "")), collapse = "; ")),
               P = m(paste(sprintf("%s: %s", terms, fp(2 * pnorm(-abs(f$b / sqrt(diag(f$V)))))), collapse = "; "))) }
  lr <- if (!is.null(r$m1) && !is.null(r$m4)) { L <- r$m1$dev - r$m4$dev; sprintf("χ² = %s, P = %s", f2(L), fp(pchisq(L, 1, lower.tail = FALSE))) } else "—"
  out <- c(out, sprintf("## %s", k), "",
    sprintf("n = %s; events %s; cases with ≥15 minutes %s, ≥30 minutes %s.", cnt(r$n, mv), m(cnt(r$ev, mv)), cnt(r$n15, mv), cnt(r$n30, mv)), "",
    mdt(rbind(row("1 Linear (per 10 min)", r$m1, "per 10 min"), row("2 ≥15 min (BP-03 not met)", r$m2, "≥15 min"), row("3 ≥30 min", r$m3, "≥30 min"),
              row("4 Linear + ≥15 min", r$m4, c("per 10 min", "≥15 min")))), "",
    paste0("Model 4 vs model 1 (likelihood ratio, 1 df): ", m(lr), "."), "") }
writeLines(out, file.path(OUT_DIR, if (mask) "U24c_dryrun.md" else "U24c_results.md"), useBytes = TRUE)
d14 <- Sys.getenv("U14_RESULT_DIR"); if (nzchar(d14)) { dir.create(d14, showWarnings = FALSE, recursive = TRUE); writeLines("done", file.path(d14, "U24c_done_1.flag")) }
message("完成（", MODE, "）")
