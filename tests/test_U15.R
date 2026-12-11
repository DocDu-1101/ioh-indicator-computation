# ============================================================
# U15 的单元测试与故障注入测试（合成数据、模拟结局或只读暴露；不读取任何结局）
#   S1 稳定性检查：正常数据通过，系数与 glm.fit 完全相同（fit_glm、fitw、模块 E 的 fit1）
#   S2 人造完全分离数据：v1.1 规则放行（已收敛、无警告、系数有限），稳定性检查拦下（三个拟合函数都返回 NULL），计数 +1
#   S3 失败归因：分离 → "stab"；有警告（v1.1 规则失败）→ "v11"
#   K1 E1 分类：构造 CI 落在四个类别各一种（主要界限 0.95–1.05）；K2 E2 分类（零假设 0，±1 个百分点）
#   K3 E5：参照 OR 的 CI 含 1 → 不可估计；不含 1（两侧）→ 可估计
#   K4 节点：60% 为 0 的暴露 → Hmisc 默认算法得不到 3 个节点 → 不可估计，且不打印频数表；R0 暴露 → 节点 = 1.00 / 15.00 / 73.90
#   K5 E4：换算等于每 10 分钟比值的 3 次方与 6 次方；MOVER D3 的 60 分钟换算与方案 §0.2 报告的 0.970 (0.908–1.024) 一致（3 位小数）
#   I1 模块 I 异质性判定：满足 (i) 与 (ii) → heterogeneity；只满足 (i) → no consistent heterogeneity；只满足 (ii) → no consistent heterogeneity
#   F1 模块 F 的每个重复记录失败原因（reason_lin、reason_sp）
#   G1–G3 模块 E 的 real 分支（分段阶段）：无口令、v1.1 口令都在读取数据前被拦截，不写出任何分段文件；计划脚本（-Plan）以退出码 4 结束
# 输出：output_safe/U9_tables/U15_tests.txt
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U9b_lib_analysis.R")
source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("U14_T5_lib.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
Sys.setenv(U11E_LIB_ONLY = "1"); EE <- new.env(); sys.source("U11_moduleE.R", envir = EE); Sys.unsetenv("U11E_LIB_ONLY")
Sys.setenv(U13I_LIB_ONLY = "1"); EI <- new.env(); sys.source("U12_moduleI.R", envir = EI); Sys.unsetenv("U13I_LIB_ONLY")
# ---------- S 稳定性检查 ----------
set.seed(20262101); n <- 500; x <- rnorm(n); z <- rnorm(n); y <- rbinom(n, 1, plogis(-0.5 + 0.4 * x + 0.3 * z)); X <- cbind(1, z, x)
g0 <- glm.fit(X, y, family = binomial())
a <- fit_glm(X, y); b <- fitw(X, y); cc <- EE$fit1(X, y, 1)
rec("S1", "正常数据：稳定性检查通过，系数与 glm.fit 完全相同（fit_glm、fitw、fit1）",
    !is.null(a) && !is.null(b) && !is.null(cc) && identical(unname(a$coef), unname(g0$coefficients)) && identical(unname(b$coef), unname(g0$coefficients)) && identical(unname(cc), unname(g0$coefficients)))
xs <- c(rep(-1, 50), rep(1, 50)); ys <- c(rep(0, 50), rep(1, 50)); Xs <- cbind(1, xs)
w <- character(); fs <- withCallingHandlers(glm.fit(Xs, ys, family = binomial()), warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") })
v11_pass <- fs$converged && length(w) == 0 && all(is.finite(fs$coefficients))
n0 <- STAB$n_fail_stab
rec("S2", "完全分离：v1.1 规则放行（已收敛、无警告），稳定性检查拦下（fit_glm、fitw、fit1 都返回 NULL，计数 +3）",
    v11_pass && is.null(fit_glm(Xs, ys)) && is.null(fitw(Xs, ys)) && is.null(EE$fit1(Xs, ys, 1)) && STAB$n_fail_stab - n0 == 3,
    sprintf("glm.fit：收敛 %s，警告 %d 条，斜率 %.1f", fs$converged, length(w), fs$coefficients[2]))
b0 <- stab_snapshot(); invisible(fit_glm(Xs, ys)); r_stab <- stab_reason(b0)
set.seed(20262102); xw <- rnorm(4000, 0, 3); yw <- rbinom(4000, 1, plogis(6 * xw)); b1 <- stab_snapshot(); invisible(fit_glm(cbind(1, xw), yw)); r_v11 <- stab_reason(b1)
rec("S3", "失败归因：分离 → 仅因稳定性检查；有警告 → v1.1 规则", r_stab == "stab" && r_v11 == "v11", paste(r_stab, r_v11))
# ---------- K 规则 ----------
L <- EE$CAT_LAB
k1 <- EE$cls_dual(c(0.97, 1.01, 1.02, 0.90), c(1.03, 1.04, 1.20, 1.10), 1, c(0.95, 1.05))
rec("K1", "E1 分类：四个类别各一种（主要界限 0.95–1.05）", identical(k1, unname(L[c("eq", "diff_in", "diff_out", "inc")])), paste(k1, collapse = " / "))
k2 <- EE$cls_dual(c(-0.5, 0.2, 0.5, -2), c(0.5, 0.8, 2, 2), 0, c(-1, 1))
rec("K2", "E2 分类：四个类别各一种（零假设 0，±1 个百分点）", identical(k2, unname(L[c("eq", "diff_in", "diff_out", "inc")])), paste(k2, collapse = " / "))
rec("K3", "E5：参照 OR 的 CI 含 1 → 不可估计；不含 1 → 可估计", identical(EE$e5_estimable(c(0.98, 1.01, 0.80, 1.00), c(1.10, 1.20, 0.95, 1.05)), c(FALSE, TRUE, TRUE, FALSE)))
x3 <- c(rep(0, 500), rep(5, 400), rep(10, 100)); x4 <- c(rep(0, 500), rep(5, 300), rep(10, 150), rep(20, 50))       # Hmisc 默认算法失败（报错或警告）
pr <- utils::capture.output({ k3 <- EE$own_knots(x3); k4 <- EE$own_knots(x4) })
set.seed(20262103); xz <- c(rep(0, 600), rgamma(400, 1.5, 0.1)); kz <- EE$own_knots(xz)          # 大量 0：Hmisc 先排除重复的最小值，节点不重合
r0 <- pop_R0(FALSE); kr <- EE$own_knots(r0$H1)
rec("K4", "节点：取值极少（3、4 个）→ 不可估计且不打印频数表；60% 为 0 → 仍可估计；R0 暴露 → 1.00 / 15.00 / 73.90",
    is.null(k3) && is.null(k4) && length(pr) == 0 && !is.null(kz) && !is.null(kr) && max(abs(kr - c(1, 15, 73.9))) < 1e-6,
    sprintf("R0 节点 %s", paste(format(kr, digits = 6), collapse = " / ")))
e <- EE$e4_rescale(log(0.995), log(c(0.984, 1.004)))
E4 <- EE$e4_table(); d3 <- E4[队列 == "MOVER" & 版本 == "D3"]
pr0 <- paste(readLines("protocol/U10_protocol_v2_draft.md", encoding = "UTF-8"), collapse = "\n")
# 方案 §0.2 的「0.970 (0.908–1.024)」是由四舍五入后的 0.995 (0.984–1.004) 求 6 次方得到的；按全精度换算为 0.971 (0.908–1.027)（见 U15_待决定.md）。
# 这里核对：每 10 分钟的比值（换算的底数）与 v1.1 报告的 0.995 (0.984–1.004) 一致，60 分钟换算 = 底数的 6 次方（全精度）
rec("K5", "E4：3 次方与 6 次方；换算的底数（MOVER D3 每 10 分钟）与 v1.1 报告的 0.995 (0.984–1.004) 一致",
    max(abs(e$r30 - c(0.995, 0.984, 1.004)^3)) < 1e-12 && max(abs(e$r60 - c(0.995, 0.984, 1.004)^6)) < 1e-12 &&
      max(abs(c(d3$r60, d3$r60_lo, d3$r60_hi) - exp(6 * c(d3$lr10_pt, d3$lr10_lo, d3$lr10_hi)))) < 1e-12 &&
      sprintf("%.3f (%.3f–%.3f)", exp(d3$lr10_pt), exp(d3$lr10_lo), exp(d3$lr10_hi)) == "0.995 (0.984–1.004)" && grepl("MOVER 0.995 (0.984–1.004)", pr0, fixed = TRUE),
    sprintf("60 分钟换算（全精度）%.3f (%.3f–%.3f)", d3$r60, d3$r60_lo, d3$r60_hi))
# ---------- I 异质性判定 ----------
A <- c(结直肠 = 0.10, 胃 = 0.30, 胰腺 = 0.05, 食管 = 0.9); B_same <- c(结直肠 = 0.08, 胃 = 0.20, 胰腺 = 0.02); B_rev <- c(结直肠 = 0.08, 胃 = 0.01, 胰腺 = 0.20)
h1 <- EI$het_decision(A, B_same, 0.01); h2 <- EI$het_decision(A, B_rev, 0.01); h3 <- EI$het_decision(A, B_same, 0.20)
rec("I1", "异质性判定：两条都满足 → heterogeneity；只满足 (i) 或只满足 (ii) → no consistent heterogeneity（食管不参与）",
    h1$label == "heterogeneity" && isTRUE(h1$i) && isTRUE(h1$ii) && h2$label == "no consistent heterogeneity" && isTRUE(h2$i) && !isTRUE(h2$ii) &&
      h3$label == "no consistent heterogeneity" && !isTRUE(h3$i) && isTRUE(h3$ii) && h1$gmax == "胃" && h1$gmin == "胰腺",
    sprintf("%s / %s / %s", h1$label, h2$label, h3$label))
# ---------- F 模块 F 的失败原因 ----------
Sys.setenv(U13F_LIB_ONLY = "1"); EF <- new.env(); sys.source("U13_T5_run.R", envir = EF); Sys.unsetenv("U13F_LIB_ONLY")
P1 <- load_P("P1"); S <- list(prob = rep(0.25, nrow(P1$d)))                    # 只需要结局概率；不做校准与真值，不写任何文件
r1 <- EF$one_rep(EF$SCEN[2], P1, S, 1L); EF$default_rng()
rec("F1", "模块 F 的每个重复记录失败原因（reason_lin、reason_sp）", all(c("reason_lin", "reason_sp") %in% names(r1)) && r1$reason_lin %in% c("none", "v11", "stab") && r1$reason_sp %in% c("none", "v11", "stab"),
    sprintf("reason_lin = %s，reason_sp = %s", r1$reason_lin, r1$reason_sp))
# ---------- G 模块 E real 分支的结局保护 ----------
R <- file.path(R.home("bin"), "Rscript")
mt <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else "无"
outs <- file.path(OUT_DIR, c("U15_moduleE_results.md", "U15_moduleE_results_E3.png", "U15_moduleE_results_E3.csv")); before <- vapply(outs, mt, "")
probeE <- function(phrase) { bd <- file.path(U9_DIR, paste0("U15_guard_", format(Sys.time(), "%H%M%OS3")))
  if (is.na(phrase)) Sys.unsetenv("U_REAL_OUTCOME") else Sys.setenv(U_REAL_OUTCOME = phrase)
  Sys.setenv(U10E_MODE = "real", U11E_STAGE = "chunk", U11E_COHORTS = "MOVER", U11E_BOOT_FROM = "0", U11E_BOOT_TO = "1", U11E_BOOT_DIR = bd)
  o <- suppressWarnings(system2(R, "U11_moduleE.R", stdout = TRUE, stderr = TRUE))
  Sys.unsetenv(c("U_REAL_OUTCOME", "U10E_MODE", "U11E_STAGE", "U11E_COHORTS", "U11E_BOOT_FROM", "U11E_BOOT_TO", "U11E_BOOT_DIR"))
  list(blocked = any(grepl("已拦截", o)), nofile = !dir.exists(bd) || length(list.files(bd)) == 0) }
g1 <- probeE(NA); g2 <- probeE("YES_AFTER_OSF")
rec("G1", "模块 E real（分段阶段）无口令：读取数据前拦截，不写分段文件", g1$blocked && g1$nofile)
rec("G2", "模块 E real（分段阶段）v1.1 口令：读取数据前拦截，不写分段文件", g2$blocked && g2$nofile)
Sys.setenv(U10E_MODE = "real", U11E_BOOT_DIR = file.path(U9_DIR, paste0("U15_guardplan_", format(Sys.time(), "%H%M%S")))); Sys.unsetenv("U_REAL_OUTCOME")
code <- suppressWarnings(system2("powershell.exe", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", "U15_moduleE_plan.ps1"), stdout = TRUE, stderr = TRUE))
st <- attr(code, "status"); bdp <- Sys.getenv("U11E_BOOT_DIR"); Sys.unsetenv(c("U10E_MODE", "U11E_BOOT_DIR"))
after <- vapply(outs, mt, "")
rec("G3", "计划脚本（-Plan）在 real 无口令时以退出码 4 结束；不写分段文件；正式输出不变", identical(as.integer(st), 4L) && (!dir.exists(bdp) || length(list.files(bdp)) == 0) && identical(before, after),
    sprintf("退出码 %s", if (is.null(st)) "0" else st))
for (d in list.files(U9_DIR, "^U15_guard", full.names = TRUE)) unlink(d, recursive = TRUE)
n_fail <- sum(!unlist(res))
writeLines(c(sprintf("U15 单元测试与故障注入测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)), file.path(U9_DIR, "U15_tests.txt"))
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
