# ============================================================
# C0b-2（2026-10-21）：把握度模拟（不用确认人群的任何结局；只用暴露与协变量；不需要口令）
#   人群：C0（derived_local/C0_confirm_exposure.parquet）与 C0b（derived_local/C0b_confirm_exposure.parquet）
#   数据生成：logit P = α + β × (累计 MAP<65 分钟 / 10)；β = log(OR)，OR 每 10 分钟 1.05、1.08、1.10、1.12；
#     α 按目标事件率校准（使模拟的平均事件率等于目标）：O1 25%、O2 8.8%、O3 29/730、O3b 6%；协变量在生成中不起作用（作者指令）
#   拟合：协变量 = R0 的 COVS（年龄、性别、ASA 三类、术式、入路、log 手术时长、高血压、糖尿病、慢性肾病、贫血）+ 肿瘤诊断 + 择期与否；
#     O1、O2：logistic（glm.fit，Wald CI）；O3、O3b：Firth（logistf 1.26.1，暴露项的轮廓似然 CI）
#   把握度 = 每 10 分钟 OR 的 95% CI 不含 1 的比例（拟合失败计为不显著，另报失败数）
#   AIC：同一模拟数据上「线性累计分钟」与「≥15 分钟二分」两个 logistic 模型（协变量相同）的 AIC，线性模型低至少 2 的比例
#   模拟 2,000 次，种子 = 20261021 + 情形编号；每个情形一个结果文件（derived_local/c0b_power/sc_XX.rds），可分段续跑
# 分段：环境变量 C0BP_A、C0BP_B 给出情形编号范围（1–32）；全部完成后由 R/UC0b_power_report.R 写报告
# ============================================================
source("config.R"); source("U_retry.R")
suppressPackageStartupMessages({ library(arrow); library(logistf) })
stopifnot(as.character(packageVersion("logistf")) == "1.26.1")
NSIM <- as.integer(Sys.getenv("C0BP_NSIM", "2000"))
OUTD <- file.path(LOCAL_DIR, "c0b_power"); dir.create(OUTD, showWarnings = FALSE)
COVS <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia", "neo", "nonelective")
load_pop <- function(k) {
  if (k == "C0") { d <- as.data.table(read_parquet(file.path(LOCAL_DIR, "C0_confirm_exposure.parquet"))); d[, neo := neo_r0] }
  else { d <- as.data.table(read_parquet(file.path(LOCAL_DIR, "C0b_confirm_exposure.parquet"))); d[, neo := neo_any] }
  d[, `:=`(proc = droplevels(factor(proc)), asa3 = droplevels(factor(asa3)))]
  d <- d[complete.cases(d[, c("H1", COVS), with = FALSE])]
  d[] }
SCEN <- CJ(pop = c("C0", "C0b"), outcome = c("O1", "O2", "O3", "O3b"), or = c(1.05, 1.08, 1.10, 1.12), sorted = FALSE)
SCEN[, id := .I]; TARGET <- c(O1 = 0.25, O2 = 0.088, O3 = 29 / 730, O3b = 0.06)
a <- as.integer(Sys.getenv("C0BP_A", "1")); b <- as.integer(Sys.getenv("C0BP_B", as.character(nrow(SCEN))))
POP <- list()
for (s in a:b) {
  f_out <- file.path(OUTD, sprintf("sc_%02d.rds", s))
  sc <- SCEN[id == s]; if (is.null(POP[[sc$pop]])) POP[[sc$pop]] <- load_pop(sc$pop); d <- POP[[sc$pop]]
  # 修正（2026-10-21 11:20，第一次运行之后）：该人群中取值不变的协变量（C0 的肿瘤诊断全为 0）不进入模型，否则信息矩阵奇异、每次拟合都失败
  is_const <- vapply(COVS, function(v) { z <- d[[v]]; if (is.factor(z)) nlevels(droplevels(z)) < 2 else var(z) == 0 }, logical(1))
  covs_use <- COVS[!is_const]; dropped <- COVS[is_const]
  # 只跳过模拟次数相同、且（已按修正写法计算过，或本人群没有常数协变量）的已完成情形
  if (file.exists(f_out)) { old <- readRDS(f_out); if (identical(old$nsim, NSIM) && (!is.null(old$dropped) || !length(dropped))) next }
  x10 <- d$H1 / 10; i15 <- as.integer(d$H1 >= 15); beta <- log(sc$or); tgt <- TARGET[[sc$outcome]]
  alpha <- uniroot(function(al) mean(plogis(al + beta * x10)) - tgt, c(-15, 10), tol = 1e-12)$root
  p <- plogis(alpha + beta * x10)
  Z <- model.matrix(as.formula(paste("~", paste(covs_use, collapse = " + "))), data = d)
  Xl <- cbind(Z, x10 = x10); Xb <- cbind(Z, i15 = i15); kl <- ncol(Xl)
  firth <- sc$outcome %in% c("O3", "O3b")
  fd <- if (firth) as.data.frame(d[, covs_use, with = FALSE]) else NULL
  if (firth) { fd$x10 <- x10; fml <- as.formula(paste("y ~", paste(c(covs_use, "x10"), collapse = " + "))) }
  set.seed(20261021 + s)
  R <- matrix(NA_real_, NSIM, 6, dimnames = list(NULL, c("ev", "sig", "fail", "aic_lin", "aic_bin", "b")))
  for (r in seq_len(NSIM)) {
    y <- rbinom(length(p), 1, p); R[r, "ev"] <- sum(y)
    gl <- suppressWarnings(glm.fit(Xl, y, family = binomial())); gb <- suppressWarnings(glm.fit(Xb, y, family = binomial()))
    R[r, "aic_lin"] <- if (gl$converged) gl$aic else NA; R[r, "aic_bin"] <- if (gb$converged) gb$aic else NA
    if (!firth) {
      ok <- gl$converged && !is.na(gl$coefficients[kl])
      if (ok) { W <- gl$fitted.values * (1 - gl$fitted.values); V <- tryCatch(solve(crossprod(Xl, Xl * W)), error = function(e) NULL)
        if (is.null(V) || !is.finite(V[kl, kl]) || V[kl, kl] <= 0) ok <- FALSE else { bb <- gl$coefficients[kl]; se <- sqrt(V[kl, kl]); R[r, "b"] <- bb
          R[r, "sig"] <- as.numeric(bb - 1.959964 * se > 0 | bb + 1.959964 * se < 0) } }
      R[r, "fail"] <- as.numeric(!ok)
    } else {
      fd$y <- y
      ff <- retry_call(function() logistf(fml, data = fd, plconf = kl))             # x10 是设计矩阵的最后一列（第 kl 列）：只为它计算轮廓似然 CI
      if (is_retry_fail(ff)) { R[r, "fail"] <- 1 } else {
        lo <- unname(ff$ci.lower["x10"]); hi <- unname(ff$ci.upper["x10"])
        if (!is.finite(lo) || !is.finite(hi)) R[r, "fail"] <- 1 else { R[r, "fail"] <- 0; R[r, "b"] <- unname(coef(ff)["x10"]); R[r, "sig"] <- as.numeric(lo > 0 | hi < 0) } }
    }
  }
  R[is.na(R[, "sig"]), "sig"] <- 0
  saveRDS(list(sc = sc, n = nrow(d), alpha = alpha, nsim = NSIM, R = R, dropped = dropped), paste0(f_out, ".tmp")); file.rename(paste0(f_out, ".tmp"), f_out)
  message(format(Sys.time(), "%H:%M:%S "), sprintf("情形 %02d（%s %s OR %.2f）完成", s, sc$pop, sc$outcome, sc$or))
}
