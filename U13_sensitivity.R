# ============================================================
# 方案 v2 第 4 稿 §2.6 的预设敏感性模型——代码（2026-10-12，登记之前；只在置换结局下运行）
# 人群：MOVER R0 队列（730）与 VitalDB 主要人群（1,326），各自全模型（年龄、性别、ASA、手术类型、入路、log 手术时长、高血压、糖尿病、慢性肾病、贫血）
# 模型：主模型（对照）；(a) 去掉 log 手术时长；(b) 去掉 ASA。不论协变量诊断结果，预先加入（作者确认）
# 估计：每 10 分钟线性 OR（95% Wald CI）；暴露的限制性立方样条（节点 1.00 / 15.00 / 73.90，R0 位置）的整体 Wald 检验（2 df）
# 运行模式（U13S_MODE；规则同模块 H、I，见 U12_lib.R::u12_mode）：
#   permuted（默认）：真实结局在患者间整体置换，全部数值打码 → output_safe/U13_sensitivity_dryrun.md
#   real：须 U_REAL_OUTCOME=YES_AFTER_OSF_V2（方案 v2 登记之后）→ output_safe/U13_sensitivity_results.md
#   simulated：本脚本不需要，拒绝运行
# 置换种子 20261011（同模块 E、H、I）
# U16 改动（待决定第 1、2 项，作者确认）：运行错误（重试 3 次都失败）单独标出；报告中 MOVER 人群的事件数按 <11 规则保护（U12_lib.R::small_cells）。不改任何估计
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R"); source("U9b_lib.R")
source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
MODE <- u12_mode("U13S_MODE")                                                     # real 且口令不对 → 在读取任何数据之前停止
OUTS <- Sys.getenv("U13S_OUT", "U13_sensitivity")                                # U15：输出文件名前缀（默认同 U13）
if (MODE == "simulated") stop("U13_sensitivity.R 没有模拟模式")
KN <- c(1, 15, 73.9); SEED_PERM <- 20261011
MODELS <- list(主模型 = COV_FULL, `(a) 去掉 log 手术时长` = setdiff(COV_FULL, "log_dur"), `(b) 去掉 ASA` = setdiff(COV_FULL, "asa3"))
sens_fit <- function(d, y, covs) {
  Z <- zmat(d, covs)
  fl <- fit_glm(cbind(Z, d$H1 / 10), y); B <- Hmisc::rcspline.eval(d$H1, knots = KN, inclx = TRUE); fs <- fit_glm(cbind(Z, B), y, n_expo = 2)
  if (is.null(fl) || is.null(fs)) return(NULL)
  vc <- function(f) { W <- f$mu * (1 - f$mu); solve(crossprod(f$X, f$X * W)) }
  kl <- ncol(Z) + 1; Vl <- vc(fl); b <- fl$coef[kl]; se <- sqrt(Vl[kl, kl])
  ks <- ncol(Z) + 1:2; Vs <- vc(fs)[ks, ks]; bs <- fs$coef[ks]; wd <- wald_chi2(bs, Vs)
  data.table(n = nrow(d), 事件 = sum(y), logOR = b, se = se, p_lin = 2 * pnorm(-abs(b / se)), chi2 = unname(wd["chi2"]), p_spline = unname(wd["p"]))
}
RES <- rbindlist(lapply(c("MOVER R0 队列", "VitalDB 主要人群"), function(nm) { d <- if (nm == "MOVER R0 队列") pop_R0(TRUE) else pop_VDB(TRUE)
  y <- d$primary; if (MODE == "permuted") { set.seed(SEED_PERM); y <- y[sample.int(length(y))] }
  rbindlist(lapply(names(MODELS), function(mn) { b0 <- stab_snapshot(); r <- retry_call(sens_fit, d, y, MODELS[[mn]]); why <- stab_reason(b0)   # U15：失败原因
    if (is_retry_fail(r) || is.null(r)) data.table(人群 = nm, 模型 = mn, 拟合 = if (is_retry_fail(r)) "失败（运行错误，重试 3 次）" else if (why == "stab") "失败（仅因稳定性检查）" else "失败") else cbind(data.table(人群 = nm, 模型 = mn, 拟合 = "成功"), r) })) }), fill = TRUE)
u14_save(RES, "sensitivity_results")                                             # U14：双次运行时另存全精度结果（本地）
mask <- MODE == "permuted"; m <- function(x) if (mask) "▪" else x; f2 <- function(x) formatC(x, format = "f", digits = 2)
md <- c(if (mask) "# U13 §2.6 敏感性模型：置换结局试跑（全部估计值打码）" else "# U13 §2.6 敏感性模型：结果（真实结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U13_sensitivity.R`（U13S_MODE=", MODE, "）"), "",
  if (mask) "**模式：置换结局**（真实结局在患者间整体随机置换；估计值、事件数都已打码）。目的只是确认两个队列、三个模型都能拟合。" else "", "",
  "模型：各队列全模型（主模型）；(a) 去掉 log 手术时长；(b) 去掉 ASA。暴露为线性（每 10 分钟）或限制性立方样条（节点 1.00 / 15.00 / 73.90，整体 Wald 检验 2 df）。", "",
  mdt(RES[, .(人群, 模型, 拟合, 仅因稳定性检查失败 = as.integer(拟合 == "失败（仅因稳定性检查）"), n, 事件 = m(mapply(function(e, nn, p) if (is.na(e)) "—" else small_cells(e, nn, mover = grepl("MOVER", p)), 事件, n, 人群)), `OR（每 10 分钟）` = m(ifelse(拟合 == "成功", sprintf("%s (%s–%s)", f2(exp(logOR)), f2(exp(logOR - 1.96 * se)), f2(exp(logOR + 1.96 * se))), "—")),
              线性P = m(ifelse(拟合 == "成功", sprintf("%.3f", p_lin), "—")), `样条整体检验 χ²（2 df）` = m(ifelse(拟合 == "成功", f2(chi2), "—")), 样条P = m(ifelse(拟合 == "成功", sprintf("%.3f", p_spline), "—")))]))
writeLines(md, file.path(OUT_DIR, paste0(OUTS, if (mask) "_dryrun.md" else "_results.md"))); message("完成：敏感性模型（", MODE, "）")
