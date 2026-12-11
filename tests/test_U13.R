# ============================================================
# U13 的单元测试与故障注入测试（合成数据或模拟结局；不读取任何结局）
#   L1 RE_lin (i)：版本暴露 = 参照暴露的仿射变换（2.5·X + 3），同一组结局 → RE_lin = 1（容差 1e-8；P1、M1，30 次重复）
#   L2 RE_lin (ii)：θ 减半、SE 不变 → 0.25；L3 θ_ref = 0（M0）→ 不定义
#   I1 模块 I：肝胆组不设交互项 → 交互检验 df = 组数 − 2；肝胆组的 OR 与参照组（结直肠）相同；与独立写法（glm + 交互项）的似然比统计量一致
#   F1 模块 F 分段运行：P1 M1（情形 2）第 1–10 次重复，作为一段运行与分成两段（1–5、6–10）运行，各在独立的 R 进程中，结果完全相同（identical）
#   F2 情形表：64 个情形，序号与基础种子按 U13_T5_run.R 的规定（P1 M1 = 情形 2，基础种子 20261014）
#   F3 每个重复的随机数流与运行顺序无关：在同一进程中先算第 7 次再算第 3 次，与按顺序算的结果相同
#   S1–S4 §2.6 敏感性模型的结局保护：U13S_MODE=real 时无口令、v1.1 口令都必须在读取数据前被拦截，且不写出任何文件；默认模式为 permuted；未知模式被拦截
# 输出：output_safe/U9_tables/U13_tests.txt
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U9_tools.R"); source("U9b_lib.R")
source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
R <- file.path(R.home("bin"), "Rscript")
# ---------- RE_lin ----------
P <- load_P("P1"); G <- gamma_for(colnames(P$Z)); cal <- calibrate_beta(P, "M1", gamma = G)
prob <- plogis(cal$alpha + drop(P$Z %*% G) + cal$beta * comp_vec(P, "M1"))
PA <- P; PA$d <- copy(P$d); PA$d[, aff_0 := 2.5 * get(P$ref) + 3]; PA$fams <- list(DA = "aff_0")
TR <- truth_stack(PA, prob, K = 50, seed = 20261901)
EST <- rbindlist(lapply(1:30, function(s) estimate_rho(PA, gen_y(prob, 20261910 + s), sandwich = FALSE)[, rep := s]))
rl <- rel_eff_lin(EST, TR, B = 20)
rec("L1", "(i) 版本暴露为参照暴露的仿射变换（2.5·X + 3）→ RE_lin = 1", abs(rl[version == "DA"]$RE_lin - 1) < 1e-8,
    sprintf("RE_lin − 1 = %.1e；θ 之比 = %.6f（理论 0.4）", rl[version == "DA"]$RE_lin - 1, rl[version == "DA"]$theta_ratio))
E2 <- data.table(rep = rep(1:40, each = 1), version = "D3", theta_v = rnorm(40, 0.05, 0.02), theta_ref = rnorm(40, 0.1, 0.02))
set.seed(20261920); E2[, theta_v := theta_ref + 0.3]                                 # 与参照同样的 SE
rl2 <- rel_eff_lin(E2, data.table(version = "D3", theta_v = 0.05, theta_ref = 0.10), B = 20)
rec("L2", "(ii) θ 减半、SE 不变 → RE_lin = 0.25", abs(rl2[version == "D3"]$RE_lin - 0.25) < 1e-12, sprintf("%.6f", rl2[version == "D3"]$RE_lin))
rl3 <- rel_eff_lin(E2, data.table(version = "D3", theta_v = 0, theta_ref = 0), B = 5)
rec("L3", "θ_ref = 0（M0）→ RE_lin 不定义", all(is.na(rl3$RE_lin)))
# ---------- 模块 I：肝胆组不设交互项 ----------
Sys.setenv(U13I_LIB_ONLY = "1"); EI <- new.env(); sys.source("U12_moduleI.R", envir = EI); Sys.unsetenv("U13I_LIB_ONLY")
set.seed(20261930); n <- 900; g <- factor(sample(c("结直肠", "胰腺", "胃", "食管", "肝胆"), n, TRUE, prob = c(.45, .25, .1, .1, .1)), levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))
dI <- data.table(proc = g, age = rnorm(n, 60, 10), H1 = rgamma(n, 1.2, 1 / 20)); yI <- rbinom(n, 1, plogis(-2 + 0.01 * dI$age + 0.01 * dI$H1))
ri <- EI$i_analysis(dI, yI, c("age", "proc"), c("结直肠", "胰腺", "胃", "食管"), no_int = "肝胆")
g1 <- glm(yI ~ age + proc + I(H1 / 10) + I(H1 / 10):I(proc == "胰腺") + I(H1 / 10):I(proc == "胃") + I(H1 / 10):I(proc == "食管"), data = dI, family = binomial)
g0 <- glm(yI ~ age + proc + I(H1 / 10), data = dI, family = binomial)
rec("I1", "模块 I：肝胆组无交互项 → df = 3，肝胆 OR = 参照组 OR，LR 与独立写法一致", ri$ok && ri$df == 3 &&
      abs(ri$grp[组 == "肝胆"]$logOR - ri$grp[组 == "结直肠"]$logOR) < 1e-12 && abs(ri$LR - (g0$deviance - g1$deviance)) < 1e-8,
    sprintf("df = %d；LR 差 %.1e", ri$df, ri$LR - (g0$deviance - g1$deviance)))
# ---------- 模块 F 分段运行 ----------
Sys.setenv(U13F_LIB_ONLY = "1"); EF <- new.env(); sys.source("U13_T5_run.R", envir = EF); Sys.unsetenv("U13F_LIB_ONLY")
rec("F2", "情形表：64 个情形；P1 M1 = 情形 2，基础种子 20261014", nrow(EF$SCEN) == 64 && EF$SCEN[idx == 2]$pop == "P1" && EF$SCEN[idx == 2]$mech == "M1" && EF$SCEN[idx == 2]$base_seed == 20261014)
runF <- function(dir, a, b) { Sys.setenv(U13F_SCEN = "2", U13F_FROM = a, U13F_TO = b, U13F_PARTS = dir, U13F_LOCAL = dir)   # U14：真值步骤写到测试专用目录
  o <- suppressWarnings(system2(R, "U13_T5_run.R", stdout = TRUE, stderr = TRUE)); Sys.unsetenv(c("U13F_SCEN", "U13F_FROM", "U13F_TO", "U13F_PARTS", "U13F_LOCAL"))
  any(grepl("CHUNK_DONE", o)) }
dA <- "U13F_testA"; dB <- "U13F_testB"; unlink(file.path(U9_DIR, c(dA, dB)), recursive = TRUE)
okA <- runF(dA, 1, 10); okB <- runF(dB, 1, 5) && runF(dB, 6, 10)
rA <- readRDS(file.path(U9_DIR, dA, "S02_0001-0010.rds"))$reps
rB <- c(readRDS(file.path(U9_DIR, dB, "S02_0001-0005.rds"))$reps, readRDS(file.path(U9_DIR, dB, "S02_0006-0010.rds"))$reps)
same <- okA && okB && length(rA) == 10 && length(rB) == 10 && identical(rA, rB)
rec("F1", "模块 F：P1 M1 第 1–10 次重复，一段运行 vs 两段运行（独立 R 进程）→ 完全相同", same,
    sprintf("进程 %s / %s；10 次重复的线性估计成功 %d", okA, okB, sum(!vapply(rA, `[[`, logical(1), "fail_lin"))))
S <- readRDS(file.path(U9_DIR, dA, "S02_setup.rds")); Pf <- load_P("P1")
r7 <- EF$one_rep(EF$SCEN[2], Pf, S, 7L); r3 <- EF$one_rep(EF$SCEN[2], Pf, S, 3L); EF$default_rng()
rt <- function(x) unserialize(serialize(x, NULL))                                  # 去掉 data.table 的内存指针属性后再比较（rds 中保存的对象没有该属性）
dmax <- function(a, b) max(abs(c(a$est$log_rho - b$est$log_rho, a$sp$lor - b$sp$lor)))
rec("F3", "每个重复的随机数流与计算顺序无关（先第 7 次后第 3 次）", identical(rt(r7), rA[[7]]) && identical(rt(r3), rA[[3]]),
    sprintf("数值最大差 %.1e", max(dmax(r7, rA[[7]]), dmax(r3, rA[[3]]))))
unlink(file.path(U9_DIR, c(dA, dB)), recursive = TRUE)
# ---------- 敏感性模型的结局保护 ----------
probeS <- function(phrase, mode) {
  code <- 'r <- tryCatch({ source("U13_sensitivity.R"); "RAN" }, error = function(e) if (grepl("已拦截", conditionMessage(e))) "BLOCKED" else if (grepl("只能是", conditionMessage(e))) "BLOCKED_MODE" else paste("ERROR", conditionMessage(e))); cat("RESULT=", r, "\n", sep = "")'
  tf <- tempfile(fileext = ".R"); writeLines(code, tf)
  if (is.na(phrase)) Sys.unsetenv("U_REAL_OUTCOME") else Sys.setenv(U_REAL_OUTCOME = phrase)
  if (is.na(mode)) Sys.unsetenv("U13S_MODE") else Sys.setenv(U13S_MODE = mode)
  o <- suppressWarnings(system2(R, tf, stdout = TRUE, stderr = TRUE)); Sys.unsetenv(c("U_REAL_OUTCOME", "U13S_MODE"))
  r <- sub("^RESULT=", "", grep("^RESULT=", o, value = TRUE)[1]); if (is.na(r)) "NO_RESULT" else r }
mt <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else "无"
fs <- file.path(OUT_DIR, c("U13_sensitivity_dryrun.md", "U13_sensitivity_results.md")); before <- vapply(fs, mt, "")
s1 <- probeS(NA, "real"); s2 <- probeS("YES_AFTER_OSF", "real"); s4 <- probeS(NA, "realx")
after <- vapply(fs, mt, "")
rec("S1", "敏感性模型，real 模式无口令 → 读取数据前拦截", s1 == "BLOCKED", s1)
rec("S2", "敏感性模型，real 模式 v1.1 口令 → 读取数据前拦截", s2 == "BLOCKED", s2)
rec("S3", "被拦截的运行没有写出或改动任何敏感性模型的输出文件", identical(before, after))
Sys.unsetenv("U13S_MODE"); rec("S4", "u12_mode(\"U13S_MODE\")：默认 permuted；未知模式被拦截", identical(u12_mode("U13S_MODE"), "permuted") && s4 == "BLOCKED_MODE", s4)
n_fail <- sum(!unlist(res))
writeLines(c(sprintf("U13 单元测试与故障注入测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)), file.path(U9_DIR, "U13_tests.txt"))
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
