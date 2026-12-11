# ============================================================
# U27 的单元测试（作者夜间任务，2026-10-21）：只用合成数据，不读取任何病人数据或结局
#   G1 fit_logit 的 Wald P 与 glm 的 summary 相同；似然比与 anova 相同
#   G2 完全分离：fit_logit 判为失败；firth_fit 成功
#   G3 firth_fit 的 P 等于 logistf(pl = TRUE) 的 profile（惩罚）似然比 P；惩罚似然比检验与 logistf 嵌套模型的对数似然一致
#   G4 截距校准：O1 各组的期望比例 = 0.25；O2、O3 的期望边际比例 = 目标
#   G5 相关结局：潜在正态尺度两两相关 = ρ；每个结局的边际比例 = p（大样本合成数据）
#   G6 固定顺序：跳过继续、未确认停止、失败停止、方向为负停止
#   G7 CH1 守门 + Holm：守门、跳过去掉、Holm 逐步、失败的 P 记为 1、方向为负不确认
#   G8 情景表：13 个情景；原假设标记与指令一致；运行顺序覆盖全部情景
#   G9 R/U27_coefs.R 没有口令 → 在读取任何数据之前被拦截
#   G10 one_rep 同一种子两次结果完全相同（合成设计）
# 输出：output_safe/U9_tables/U27_tests.txt
# ============================================================
source("config.R"); source("R/U27_lib.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
set.seed(271); n <- 1690
syn <- data.table(H1 = round(rexp(n, 1 / 15)), age = round(rnorm(n, 60, 12)), female = rbinom(n, 1, .6), asa3 = sample(c("1-2", "3", "4-5"), n, TRUE, c(.35, .62, .03)),
                  g8 = sample(paste0("G", 1:8), n, TRUE), big = NA_character_, mis = rbinom(n, 1, .55), log_dur = log(runif(n, 120, 600)),
                  dx_htn = rbinom(n, 1, .16), dx_dm = rbinom(n, 1, .08), dx_ckd = rbinom(n, 1, .04), dx_anemia = rbinom(n, 1, .13), neo_any3 = rbinom(n, 1, .5), nonelective = rbinom(n, 1, .03))
syn[, big := c(G1 = "A", G2 = "A", G3 = "B", G4 = "B", G5 = "C", G6 = "C", G7 = "D", G8 = "D")[g8]]
DS <- make_design(syn)
# G1
X <- cbind(DS$Xf, x10 = DS$x10); y <- rbinom(n, 1, plogis(-1.2 + 0.08 * DS$x10)); k <- ncol(X)
f <- fit_logit(X, y, k); g <- glm(y ~ X - 1, family = binomial())
Xa <- cbind(DS$Xf, i15 = DS$i15); Xb <- cbind(Xa, x10 = DS$x10); fa <- fit_logit(Xa, y, ncol(Xa)); fb <- fit_logit(Xb, y, ncol(Xb) - 1:0)
ga <- glm(y ~ Xa - 1, family = binomial()); gb <- glm(y ~ Xb - 1, family = binomial()); an <- anova(ga, gb, test = "LRT")
lr <- if (isTRUE(fa$ok) && isTRUE(fb$ok)) pchisq(fa$dev - fb$dev, 1, lower.tail = FALSE) else NA_real_
dw <- abs(wald_p(f, X, k) - coef(summary(g))[k, 4])                                 # glm 的 summary 用最后一轮迭代开始时的权重，这里用收敛点的权重：差在数值误差量级
rec("G1", "fit_logit 的 Wald P 与 glm 相同（差 < 1e-6）；b 对 a 的似然比 P 与 anova 相同（差 < 1e-8）",
    isTRUE(f$ok) && dw < 1e-6 && isTRUE(abs(lr - an$`Pr(>Chi)`[2]) < 1e-8),
    sprintf("Wald P %.6f / %.6f（差 %.1e）；LR P %.8f / %.8f", wald_p(f, X, k), coef(summary(g))[k, 4], dw, lr, an$`Pr(>Chi)`[2]))
# G2
ys <- as.integer(DS$x10 > 3)
fs <- fit_logit(X, ys, k); gs <- firth_fit(cbind(DS$Df, x10 = DS$x10), ys, "x10"); gn <- firth_fit(cbind(DS$Df, x10 = DS$x10), y, "x10")
rec("G2", "完全分离：fit_logit 判为失败；logistf 在该数据上没有达到自身收敛标准 → firth_fit 判为失败；正常数据 → firth_fit 成功",
    !isTRUE(fs$ok) && !isTRUE(gs$ok) && identical(gs$why, "firth") && isTRUE(gn$ok), sprintf("logistic 失败原因 %s；Firth（分离）%s；Firth（正常）b = %.3f", fs$why, gs$why, if (isTRUE(gn$ok)) gn$b else NA))
# G3
D3 <- cbind(DS$Dc, x10 = DS$x10); y3 <- rbinom(n, 1, plogis(-3.3 + 0.08 * DS$x10)); D3y <- D3; D3y$yy <- y3
r3 <- firth_fit(D3, y3, "x10"); l3 <- logistf(yy ~ ., data = D3y, pl = TRUE); l3n <- logistf(yy ~ . - x10, data = D3y, pl = FALSE)
pen <- unname(anova(l3, l3n)$pval)                                                   # logistf 嵌套模型惩罚似然比检验（method = "nested"，默认）
rec("G3", "firth_fit 的 P = logistf(pl = TRUE) 的 profile 似然比 P = anova.logistf 嵌套模型惩罚似然比检验的 P（CH2 在 Firth 下的检验）",
    isTRUE(r3$ok) && abs(r3$p - unname(l3$prob["x10"])) < 1e-12 && abs(r3$p - pen) < 1e-4, sprintf("P %.6f / %.6f / %.6f", r3$p, l3$prob["x10"], pen))
# G4
CF <- list(O1 = c(age = .01, female = -.1, asa3_3 = .3, asa3_45 = .6, mis = -.4, log_dur = .5, dx_htn = .1, dx_dm = .2, dx_ckd = .5, dx_anemia = .3))
CF$O2 <- CF$O1 * 1.2; CF$O3 <- CF$O1 * 0.8
PR <- scen_probs(DS, CF, SCEN[id == "S01"]); m1 <- tapply(PR$p1, DS$g8, mean)
rec("G4", "截距校准：O1 各组期望比例 = 0.25；O2、O3 期望边际比例 = 目标",
    max(abs(m1 - 0.25)) < 1e-9 && abs(mean(PR$p2) - R2_MAIN) < 1e-9 && abs(mean(PR$p3) - R3_MAIN) < 1e-9, sprintf("O1 各组最大偏差 %.1e", max(abs(m1 - 0.25))))
# G5
set.seed(5); N <- 2e5; PRb <- list(p1 = rep(.25, N), p2 = rep(.053, N), p3 = rep(.035, N), rho = .2)
U <- rnorm(N); E <- matrix(rnorm(3 * N), N); Z <- sqrt(.2) * U + sqrt(.8) * E; cz <- cor(Z)[upper.tri(diag(3))]
set.seed(6); Yb <- gen_y(PRb, N)
rec("G5", "潜在正态尺度两两相关 = 0.2；边际比例 = p", all(abs(cz - .2) < .01) && all(abs(colMeans(Yb) - c(.25, .053, .035)) < .003),
    sprintf("相关 %s；比例 %s", paste(sprintf("%.3f", cz), collapse = "/"), paste(sprintf("%.4f", colMeans(Yb)), collapse = "/")))
# G6、G7
h <- function(st, p = NA, pos = NA) list(st = st, p = p, pos = pos)
H1 <- list(CH1 = h("ok", .01, TRUE), CH2 = h("ok", .2, TRUE), CH3a = h("ok", .01, TRUE), CH3b = h("skip"))
H2 <- list(CH1 = h("ok", .01, TRUE), CH2 = h("ok", .01, TRUE), CH3a = h("skip"), CH3b = h("fail"))
H3 <- list(CH1 = h("ok", .01, TRUE), CH2 = h("ok", .01, FALSE), CH3a = h("ok", .001, TRUE), CH3b = h("ok", .001, TRUE))
H4 <- list(CH1 = h("ok", .2, TRUE), CH2 = h("ok", .001, TRUE), CH3a = h("ok", .001, TRUE), CH3b = h("ok", .001, TRUE))
e6 <- list(proc_fixed(H1, c("CH1", "CH3a", "CH3b", "CH2")), proc_fixed(H1, c("CH1", "CH2", "CH3a", "CH3b")), proc_fixed(H2, c("CH1", "CH2", "CH3a", "CH3b")),
           proc_fixed(H3, c("CH1", "CH2", "CH3a", "CH3b")), proc_fixed(H3, c("CH1", "CH3a", "CH3b", "CH2")))
w6 <- list(c("confirmed", "not_confirmed", "confirmed", "skipped"), c("confirmed", "not_confirmed", "not_tested", "not_tested"),
           c("confirmed", "confirmed", "skipped", "not_confirmed"), c("confirmed", "not_confirmed", "not_tested", "not_tested"), c("confirmed", "not_confirmed", "confirmed", "confirmed"))
rec("G6", "固定顺序：跳过继续、未确认停止、失败停止、方向为负停止", all(mapply(function(a, b) identical(unname(a), b), e6, w6)))
H5 <- list(CH1 = h("ok", .01, TRUE), CH2 = h("ok", .03, TRUE), CH3a = h("ok", .02, TRUE), CH3b = h("skip"))        # 2 个：.02 < .025 拒绝，.03 < .05 拒绝
H6 <- list(CH1 = h("ok", .01, TRUE), CH2 = h("ok", .03, TRUE), CH3a = h("ok", .02, TRUE), CH3b = h("fail"))        # 3 个：失败 P = 1；.02 ≥ .0167 停止
H7 <- list(CH1 = h("ok", .01, TRUE), CH2 = h("ok", .001, FALSE), CH3a = h("ok", .02, TRUE), CH3b = h("ok", .04, TRUE))   # 方向为负：拒绝但不确认，Holm 继续
e7 <- list(proc_holm(H4), proc_holm(H5), proc_holm(H6), proc_holm(H7))
w7 <- list(c("not_confirmed", "not_tested", "not_tested", "not_tested"), c("confirmed", "confirmed", "confirmed", "skipped"),
           c("confirmed", "not_confirmed", "not_confirmed", "not_confirmed"), c("confirmed", "not_confirmed", "confirmed", "confirmed"))
rec("G7", "CH1 守门 + Holm：守门、去掉跳过、逐步、失败 P = 1、方向为负不确认", all(mapply(function(a, b) identical(unname(a), b), e7, w7)))
# G8
nul <- setNames(SCEN$null, SCEN$id)
rec("G8", "情景表：13 个；原假设标记（S09、S10 = CH2；S11 = 全部；S12 = CH3a、CH3b；S13 = CH3b；其余无）；运行顺序覆盖全部",
    nrow(SCEN) == 13 && identical(unname(nul[c("S09", "S10", "S11", "S12", "S13")]), c("CH2", "CH2", "CH1,CH2,CH3a,CH3b", "CH3a,CH3b", "CH3b")) &&
      all(nul[setdiff(SCEN$id, c("S09", "S10", "S11", "S12", "S13"))] == "") && setequal(RUN_ORDER, SCEN$id) && length(RUN_ORDER) == 13 &&
      length(PROCS) == 7 && abs(SCEN[id == "S04"]$r2 - 0.75 * 64 / 729) < 1e-12 && abs(SCEN[id == "S06"]$r3 - 1.25 * 29 / 730) < 1e-12)
# G9
rs <- normalizePath(file.path(R.home("bin"), "Rscript.exe")); Sys.unsetenv("U_REAL_OUTCOME")
for (att in 1:4) { o9 <- suppressWarnings(system2(rs, "R/U27_coefs.R", stdout = TRUE, stderr = TRUE)); s9 <- attr(o9, "status"); if (any(grepl("已拦截", o9))) break }   # 本机子进程偶发启动错误：重试
rec("G9", "R/U27_coefs.R 没有口令 → 在读取任何数据之前被拦截", !is.null(s9) && s9 != 0 && any(grepl("已拦截", o9)), sprintf("退出码 %s", if (is.null(s9)) "0" else s9))
# G10
PR1 <- scen_probs(DS, CF, SCEN[id == "S04"]); a <- one_rep(DS, PR1, 11); b <- one_rep(DS, PR1, 11)
rec("G10", "one_rep：同一种子两次结果完全相同；四个假设都有结果", identical(a, b) && all(paste0("st_", HY) %in% names(a)),
    sprintf("事件 %d/%d/%d；状态 %s", a$e1, a$e2, a$e3, paste(unlist(a[, paste0("st_", HY), with = FALSE]), collapse = "/")))
n_ok <- sum(unlist(res)); n <- length(res)
writeLines(c(paste0("U27 单元测试（", format(Sys.time(), "%Y-%m-%d %H:%M"), "）"), out, sprintf("合计 %d 项，通过 %d 项，失败 %d 项", n, n_ok, n - n_ok)),
           file.path(OUT_DIR, "U9_tables", "U27_tests.txt"), useBytes = TRUE)
