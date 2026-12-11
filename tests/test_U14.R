# ============================================================
# U14 的单元测试与故障注入测试（合成数据、模拟结局或只读协变量；不读取任何结局）
#   A1 情形表（U13_T5_run.R::SCEN）与方案 §3.6 附表逐行一致（序号、人群、机制、OR、γ）：按附表的文字规则独立构造 64 行比较；附表中的举例与规则文字须在方案中
#   B1 逐起点 RE_lin：只有 1 个起点时等于 RE_lin（差 < 1e-12）；B2 θ_ref = 0 → 不定义
#   C1 可续跑的 β 校准（calibrate_beta_steps）与 calibrate_beta 结果相同（P1 M1，无叠加拟合警告）；C2 中断后续跑：先只做部分求值（缓存），再完整运行，结果相同；C3 失败的求值不写缓存
#   D1 可续跑的叠加真值（truth_step / truth_assemble）与 truth_stack、spline_truth 相同（P1 M1，叠加 20 份）
#   E1 fitw_stack：只有「拟合概率接近 0 或 1」警告且已收敛的拟合被接受（fitw 拒绝）；E2 不收敛仍被拒绝
#   F1 load_P34：P3 8,279、P4 3,247；记录的人数被改动时必须停止（故障注入）
#   G1 双次运行的比较：完全相同 → 一致；差 1e-13 → 一致；.rds 中一个数改动 1e-9 → 不一致；.md 中一个数改动 → 不一致；文件集合不同 → 不一致
#   G2 双次运行与结局保护：real 模式无口令、v1.1 口令时，两个进程都被拦截，不写出任何结果文件，正式输出不变
# 输出：output_safe/U9_tables/U14_tests.txt
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U9b_lib_analysis.R")
source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U14_T5_lib.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
TD <- file.path(U9_DIR, paste0("U14_testtmp_", format(Sys.time(), "%H%M%S"))); dir.create(TD, recursive = TRUE)
# ---------- A1 情形表 ----------
Sys.setenv(U13F_LIB_ONLY = "1"); EF <- new.env(); sys.source("U13_T5_run.R", envir = EF); Sys.unsetenv("U13F_LIB_ONLY")
pops <- c("P1", "P2", "P3", "P3s", "P4", "P4s"); mechs <- paste0("M", 0:7)
ex <- rbind(
  data.table(idx = integer(), pop = character(), mech = character(), or = numeric(), gamma0 = logical()),
  rbindlist(lapply(1:6, function(p) rbindlist(lapply(0:7, function(m) data.table(idx = (p - 1L) * 8L + m + 1L, pop = pops[p], mech = mechs[m + 1], or = 1.10, gamma0 = FALSE))))),
  rbindlist(lapply(seq_along(pops), function(p) data.table(idx = 48L + (p - 1L) * 2L + 1:2, pop = pops[p], mech = c("M1", "M5"), or = 1.25, gamma0 = FALSE))),
  data.table(idx = 61:64, pop = c("P1", "P1", "P2", "P2"), mech = c("M1", "M5", "M1", "M5"), or = 1.10, gamma0 = TRUE))
got <- EF$SCEN[, .(idx, pop, mech, or, gamma0)]
pr <- paste(readLines("protocol/U10_protocol_v2_draft.md", encoding = "UTF-8"), collapse = "\n")
txt <- c("Index = (population number − 1) × 8 + mechanism number + 1; e.g. P1–M0 = 1, P1–M1 = 2, P2–M0 = 9", "P1–M1 = 49, P1–M5 = 50, …, P4s–M5 = 60", "| 61–64 | γ = 0: P1–M1, P1–M5, P2–M1, P2–M5 |",
         "base seed for each scenario is 20261012 + scenario index", "seed = base seed + 1,000,000", "The β calibration uses seed 20261012")
rec("A1", "情形表与方案 §3.6 附表逐行一致（64 行：序号、人群、机制、OR、γ），附表规则与种子文字在方案中", nrow(got) == 64 && isTRUE(all.equal(got, ex, check.attributes = FALSE)) &&
      all(vapply(txt, function(t) grepl(t, pr, fixed = TRUE), logical(1))) && all(EF$SCEN$base_seed == 20261012L + EF$SCEN$idx),
    sprintf("逐行一致 %s；附表文字 %d / %d", isTRUE(all.equal(got, ex, check.attributes = FALSE)), sum(vapply(txt, function(t) grepl(t, pr, fixed = TRUE), logical(1))), length(txt)))
# ---------- B 逐起点 RE_lin ----------
set.seed(20262001); E <- data.table(rep = 1:40, version = "D3", theta_v = rnorm(40, 0.08, 0.03), theta_ref = rnorm(40, 0.10, 0.03))
Pb <- list(ref = "R_0", fams = list(D3 = "D3_1")); ECOL <- E[, .(R_0 = theta_ref, D3_1 = theta_v)]
rl <- rel_eff_lin(E, data.table(version = "D3", theta_v = 0.08, theta_ref = 0.10), B = 10); rp <- rel_eff_lin_phase(ECOL, c(R_0 = 0.10, D3_1 = 0.08), Pb, B = 10)
rec("B1", "逐起点 RE_lin：只有 1 个起点时等于 RE_lin", abs(rp$RE_lin_phase - rl[version == "D3"]$RE_lin) < 1e-12, sprintf("差 %.1e", rp$RE_lin_phase - rl[version == "D3"]$RE_lin))
rec("B2", "逐起点 RE_lin：θ_ref = 0 → 不定义", is.na(rel_eff_lin_phase(ECOL, c(R_0 = 0, D3_1 = 0.08), Pb, B = 5)$RE_lin_phase))
# ---------- C 可续跑的 β 校准 ----------
P <- load_P("P1"); G <- gamma_for(colnames(P$Z))
c0 <- calibrate_beta(P, "M1", gamma = G); c1 <- calibrate_beta_steps(P, "M1", 1.10, G, file.path(TD, "cal1"), "T")
rec("C1", "可续跑的 β 校准与 calibrate_beta 相同（P1 M1）", identical(c(c0$beta, c0$alpha, c0$achieved_or), c(c1$beta, c1$alpha, c1$achieved_or)) && identical(c0$capped, c1$capped),
    sprintf("求值 %d 次", c1$n_fit))
d2 <- file.path(TD, "cal2"); cnt <- 0L
tr <- tryCatch(withCallingHandlers(calibrate_beta_steps(P, "M1", 1.10, G, d2, "T"), message = function(m) NULL), error = function(e) NULL)     # 完整运行一次以得到缓存数
fs <- list.files(d2, "^T_cal_"); unlink(file.path(d2, fs[-(1:3)]))                 # 模拟中断：只保留前 3 个求值缓存
c2 <- calibrate_beta_steps(P, "M1", 1.10, G, d2, "T")
rec("C2", "中断后续跑（保留部分求值缓存）与一次跑完相同", identical(c(c2$beta, c2$alpha, c2$achieved_or), c(c1$beta, c1$alpha, c1$achieved_or)), sprintf("续跑时新做求值 %d 次（缓存 %d 个）", c2$n_fit, length(fs)))
Pz <- P; Pz$d <- copy(P$d); set(Pz$d, j = P$ref, value = 0)                       # 故障注入：参照暴露为常数 → 暴露系数为 NA，叠加拟合失败
c3 <- tryCatch(calibrate_beta_steps(Pz, "M1", 1.10, G, file.path(TD, "cal3"), "T"), error = function(e) conditionMessage(e))
rec("C3", "失败的求值报错且不写缓存", is.character(c3) && length(list.files(file.path(TD, "cal3"), "^T_cal_")) == 0, if (is.character(c3)) substr(c3, 1, 40) else "没有报错")
# ---------- D 可续跑的叠加真值 ----------
prob <- plogis(c1$alpha + drop(P$Z %*% G) + c1$beta * comp_vec(P, "M1"))
T0 <- truth_stack(P, prob, K = 20, seed = 20262002); S0 <- spline_truth(P, prob, K = 20, seed = 20262002)
ld <- file.path(TD, "truth"); dir.create(ld); ST <- truth_steps_list(P)
for (i in seq_len(nrow(ST))) truth_step(P, prob, 20, 20262002, ST$kind[i], ST$col[i], ld, "T")
A <- truth_assemble(P, ld, "T"); mT <- merge(T0, A$truth, by = "version"); mS <- merge(S0, A$spline_truth, by = c("version", "r", "c"))
dT <- max(abs(c(mT$log_rho.x - mT$log_rho.y, mT$truth_mcse.x - mT$truth_mcse.y, mT$kappa.x - mT$kappa.y, mT$log_psi_ratio.x - mT$log_psi_ratio.y))); dS <- max(abs(mS$psi.x - mS$psi.y))
rec("D1", "可续跑的叠加真值与 truth_stack、spline_truth 相同（P1 M1，叠加 20 份）", nrow(mT) == 4 && nrow(mS) == 30 && dT < 1e-10 && dS < 1e-10, sprintf("最大差 %.1e / %.1e", dT, dS))
# ---------- E fitw_stack ----------
set.seed(20262003); n <- 4000; x <- rnorm(n, 0, 3); y <- rbinom(n, 1, plogis(6 * x)); X <- cbind(1, x)
w <- character(); f <- withCallingHandlers(glm.fit(X, y, family = binomial()), warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") })
only_ok <- length(w) > 0 && all(grepl(OK_STACK_WARN, w, fixed = TRUE)) && f$converged
rec("E1", "fitw_stack 接受只有「拟合概率接近 0 或 1」警告且已收敛的拟合（fitw 拒绝）", only_ok && !is.null(fitw_stack(X, y)) && is.null(fitw(X, y)), paste0("警告：", paste(unique(w), collapse = " / ")))
xs <- c(rep(-1, 50), rep(1, 50)); ys <- c(rep(0, 50), rep(1, 50))
rec("E2", "完全分离（glm.fit 报告已收敛、没有警告）也被拒绝（稳定性检查）", is.null(fitw_stack(cbind(1, xs), ys)))
# ---------- F load_P34 ----------
p3 <- load_P34("P3"); p4 <- load_P34("P4")
rec("F1", "load_P34：P3 8,279、P4 3,247；成分与 T8a 逐例一致（函数内断言）", nrow(p3$d) == 8279 && nrow(p4$d) == 3247 && ncol(p3$Z) == 5 && length(p3$fams) == 4)
old <- P34_NFINAL; P34_NFINAL[["P3"]] <- 8280L; blk <- tryCatch({ load_P34("P3"); FALSE }, error = function(e) TRUE); P34_NFINAL <- old
rec("F2", "故障注入：记录的人数被改动时 load_P34 必须停止", blk)
# ---------- G1 双次运行的比较 ----------
Sys.setenv(U14_CMP_LIB_ONLY = "1"); EC <- new.env(); sys.source("U14_compare_runs.R", envir = EC); Sys.unsetenv("U14_CMP_LIB_ONLY")
mk <- function(tag, bump_rds = 0, md_num = "1.2345") { l <- file.path(TD, tag, "L"); o <- file.path(TD, tag, "O"); dir.create(l, recursive = TRUE); dir.create(o, recursive = TRUE)
  saveRDS(list(a = data.table(x = c(0.1, 0.2, NA), g = c("a", "b", "c")), b = c(k = 3.5 + bump_rds)), file.path(l, "res.rds"))
  writeLines(c("# 标题", "生成时间：2026-10-12 18:00", paste0("| D3 | ", md_num, " | 0.95 |")), file.path(o, "out.md")); c(l, o) }
a <- mk("r1"); b <- mk("r2"); b2 <- mk("r3", bump_rds = 1e-13); b3 <- mk("r4", bump_rds = 1e-9); b4 <- mk("r5", md_num = "1.2346")
v <- function(x, y) all(EC$compare_dirs(x[1], y[1], x[2], y[2])$一致)
b5 <- mk("r6"); file.create(file.path(b5[2], "extra.md"))
rec("G1", "比较：相同 → 一致；差 1e-13 → 一致；.rds 改动 1e-9、.md 改动一个数、多一个文件 → 不一致",
    v(a, b) && v(a, b2) && !v(a, b3) && !v(a, b4) && !v(a, b5), sprintf("%s / %s / %s / %s / %s", v(a, b), v(a, b2), v(a, b3), v(a, b4), v(a, b5)))
# ---------- G2 双次运行与结局保护 ----------
mt <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else "无"
outs <- file.path(OUT_DIR, c("U12_moduleH_dryrun.md", "U12_moduleH_results.md")); before <- vapply(outs, mt, "")
dbl <- function(phrase, nm) { if (is.na(phrase)) Sys.unsetenv("U_REAL_OUTCOME") else Sys.setenv(U_REAL_OUTCOME = phrase); Sys.setenv(U12_MODE = "real")
  o <- suppressWarnings(system2("powershell.exe", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", "U14_double_run.ps1", "-Script", "U12_moduleH.R", "-Name", nm, "-Outputs", "output_safe\\U12_moduleH_results.md"), stdout = TRUE, stderr = TRUE))
  Sys.unsetenv(c("U_REAL_OUTCOME", "U12_MODE"))
  lg <- readLines(file.path(U9_DIR, "U14_double_runs.tsv"), encoding = "UTF-8"); lg <- lg[grepl(paste0("\t", nm, "\t"), lg)]
  sb <- file.path(U9_DIR, "U14_double", nm); files <- list.files(sb, recursive = TRUE); files <- files[!grepl("^run[12]/_|compare", files)]
  list(stop = any(grepl("STOP：第 1 次 拦截，第 2 次 拦截", o)), blocked2 = sum(grepl("被结局保护拦截", lg)) == 2, nofile = length(files) == 0) }
tag <- format(Sys.time(), "%H%M%S"); g1 <- dbl(NA, paste0("guardtest_nopass_", tag)); g2 <- dbl("YES_AFTER_OSF", paste0("guardtest_v11_", tag))
after <- vapply(outs, mt, "")
rec("G2", "双次运行 real 模式：无口令、v1.1 口令时两个进程都被拦截，不写出结果，正式输出不变",
    g1$stop && g1$blocked2 && g1$nofile && g2$stop && g2$blocked2 && g2$nofile && identical(before, after),
    sprintf("无口令：拦截 %s、无文件 %s；v1.1 口令：拦截 %s、无文件 %s", g1$blocked2, g1$nofile, g2$blocked2, g2$nofile))
unlink(TD, recursive = TRUE)
n_fail <- sum(!unlist(res))
writeLines(c(sprintf("U14 单元测试与故障注入测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)), file.path(U9_DIR, "U14_tests.txt"))
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
