# ============================================================
# F19 B 部分（方案 protocol/F19_plan.md §3，tag f19-plan-r1；补充 19 第 3 节）：登记的次要分析 2（O1、O2、O4 的限制性立方样条，节点 1、15、73.9 分钟）的
#   Wald 95% 区间与非线性检验。只由作者在 Git Bash 中经 R/F19_run_real.sh 在真实模式下运行（Claude Code 不在真实模式下运行本文件）
#   入口：U28_MODE=real、U_REAL_OUTCOME（口令，由 R/F19_run_real.sh 用 read -s 读入）、F19_OUT=derived_local/F19/run<k>；Rscript R/F19_spline_ci.R（仓库根目录）
#   读结局只经冻结的门控 R/U28_data.R::u28_mode()；门控不过就停止：此前不读任何数据、不建任何目录、不写任何文件
#   冻结代码（tag v3-real-r1，不改；先逐个核对工作区的文件与 tag 中的相同）：R/U28_c1.R 所 source 的全部文件；用 c_design、c_outcomes、pick_set、SETS、est_logit、fit_hyp、
#     est_firth、KNOTS（R/U28_lib_c1.R）与 load_C、mover_quantities（R/U28_data.R）；样条与线性模型的拟合照冻结的 c1_analyze 第 150–152、178–184 行
#   B0（只读代码）：样条 = Hmisc::rcspline.eval(H1, knots = c(1, 15, 73.9), inclx = TRUE)（2 列：s1 线性、s2 非线性）；O1 完整集、O2 与 O4 按事件数的集（pick_set）；
#     分析人群 = 该结局不缺失的病人；只用 logistic（est_logit；失败为 fit_ok = FALSE），不用 Firth；p_overall 是 s1、s2 联合的 2 自由度 Wald 检验
#   B1 重现守卫（先做）：三个样条模型的 set、fit_ok、p_overall、or15、or30、or60 与冻结输出 derived_local/U29_real/run1/C1_spline.csv 逐字相同；
#     线性模型（同一病人、同一调整集，线性分钟代替样条；冻结代码拟合 CH1、CH3a、O4 的同一函数 fit_hyp）的每 10 分钟 OR 与区间与 C1_estimates.csv 逐字相同。
#     有一项不符：只写哪一项不符（F19_B_guard.txt），退出（返回码 3）；不计算、不写任何区间或检验结果
#   B2：or15、or30、or60 的 Wald 95% 区间（R/F19_lib.R::f19_sp_or；z = qnorm(0.975)，同登记的 logistic 模型）
#   B3：p_overall 是 Wald 检验，所以非线性检验 = 样条非线性项 s2 的 1 自由度 Wald 检验（R/F19_lib.R::f19_wald_nonlin）
#   输出（F19_OUT）：F19_B_guard.txt、F19_B_results.csv（精确数，只在本机）、F19_B_results_exact.md、F19_B_results_masked.md（第一行只写运行标记）
#     O2 的 n 照补充材料 S10.2 写 1,680–1,689；遮挡版中 MOVER 的 1–10 计数写 <11。不写口令，不打印任何逐例数据
# ============================================================
source("R/U28_data.R"); mode <- u28_mode()                                          # 冻结的门控（第 8–12 行）：不设口令就在这里停止
if (!identical(mode, "real")) stop("已拦截：F19 B 部分只用于真实模式")
OUT <- gsub("\\\\", "/", Sys.getenv("F19_OUT")); if (!grepl("^derived_local/F19/run[12]$", OUT)) stop("已拦截：F19_OUT 须为 derived_local/F19/run1 或 run2")
RUN <- basename(OUT)
FILES <- c("config.R", "U_moduleA_engine.R", "U_vitaldb_prep.R", "R_exposure_engine.R", "U_retry.R", "U9_tools.R", "U9b_lib.R", "U10_outcome_guard.R", "U10_T5_lib.R", "U11_gamma.R",
           "U12_lib.R", "R/U24_lib.R", "R/U24b_lib.R", "R/U28_lib_c1.R", "R/U28_data.R")
same_tag <- vapply(FILES, function(f) identical(system2("git", c("rev-parse", sprintf("v3-real-r1:%s", f)), stdout = TRUE), system2("git", c("hash-object", f), stdout = TRUE)), TRUE)
if (!all(same_tag)) stop("已拦截：工作区的文件与 tag v3-real-r1 中的不同：", paste(FILES[!same_tag], collapse = "、"))
for (f in FILES) source(f)
source("R/F19_lib.R")
stopifnot(identical(KNOTS, c(1, 15, 73.9)))
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
for (f in c("F19_B_guard.txt", "F19_B_results.csv", "F19_B_results_exact.md", "F19_B_results_masked.md")) if (file.exists(file.path(OUT, f))) stop("已存在：", file.path(OUT, f), "（不覆盖）")

d <- load_C(); DS <- c_design(d)
Q <- mover_quantities(d$LOG_ID); oc <- c_outcomes(Q, d$g8); Y <- oc$Y
ev <- vapply(Y, function(y) sum(y == 1L, na.rm = TRUE), 0)
SET <- c(O1 = "full", O2 = pick_set(ev[["O2"]]), O4 = pick_set(ev[["O4"]]))            # 同 c1_analyze 第 154、178 行（O2 = CH3a 的集）
HYP <- c(O1 = "CH1", O2 = "CH3a", O4 = "O4")
REG <- file.path(LOCAL_DIR, "U29_real", "run1")
st_sp <- fread(file.path(REG, "C1_spline.csv"), colClasses = "character", encoding = "UTF-8")
st_es <- fread(file.path(REG, "C1_estimates.csv"), colClasses = "character", encoding = "UTF-8")
dt_txt <- function(x) { tf <- tempfile(fileext = ".csv"); on.exit(unlink(tf)); fwrite(x, tf); fread(tf, colClasses = "character", encoding = "UTF-8") }
sub_m <- function(M, i) M[i, , drop = FALSE]
FIT <- list(); bad <- character()
for (o in names(SET)) { s <- SET[[o]]; y <- Y[[o]]
  if (s == "skip") { bad <- c(bad, sprintf("%s：按事件数为 skip（冻结结果中没有样条模型）", o)); next }
  idx <- which(!is.na(y))
  g <- est_logit(sub_m(SETS(DS, s), idx), DS$sp[idx, , drop = FALSE], y[idx], "s1")      # 同 c1_analyze 第 180 行
  if (!g$ok) { bad <- c(bad, sprintf("%s：样条模型没有拟合成功（fit_ok = FALSE）", o)); next }
  j <- match(c("s1", "s2"), g$cols); bb <- g$coef[j]; VV <- g$V[j, j]; w <- drop(t(bb) %*% solve(VV) %*% bb)
  b0 <- Hmisc::rcspline.eval(c(0, 15, 30, 60), knots = KNOTS, inclx = TRUE); orx <- function(m) exp(sum((b0[m, ] - b0[1, ]) * bb))
  new_sp <- dt_txt(data.table(outcome = o, set = s, fit_ok = TRUE, p_overall = pchisq(w, 2, lower.tail = FALSE), or15 = orx(2), or30 = orx(3), or60 = orx(4)))
  old_sp <- st_sp[outcome == o]
  for (cc in names(old_sp)) if (nrow(old_sp) != 1 || !identical(new_sp[[cc]], old_sp[[cc]])) bad <- c(bad, sprintf("%s：样条模型的 %s 与冻结输出 C1_spline.csv 不同", o, cc))
  r <- fit_hyp(sub_m(SETS(DS, s), idx), cbind(x10 = DS$x10[idx]), y[idx], "x10", FALSE, est_firth)   # 同 c1_analyze 第 150–152 行（CH1、CH3a、O4）
  old_es <- st_es[hyp == HYP[[o]]]
  if (nrow(old_es) != 1 || !identical(old_es$set, s)) bad <- c(bad, sprintf("%s：线性模型（%s）的调整集与冻结输出不同", o, HYP[[o]])) else {
    new_es <- dt_txt(data.table(or = if (isTRUE(r$ok)) exp(r$b) else NA_real_, lo = if (isTRUE(r$ok)) exp(r$lo) else NA_real_, hi = if (isTRUE(r$ok)) exp(r$hi) else NA_real_))
    for (cc in c("or", "lo", "hi")) if (!identical(new_es[[cc]], old_es[[cc]])) bad <- c(bad, sprintf("%s：线性模型（%s）的 %s 与冻结输出 C1_estimates.csv 不同", o, HYP[[o]], cc)) }
  FIT[[o]] <- list(set = s, n = length(idx), events = sum(y[idx]), bb = bb, VV = VV, p_overall = pchisq(w, 2, lower.tail = FALSE), method = g$method,
                   lin = list(method = r$method, or = exp(r$b), lo = exp(r$lo), hi = exp(r$hi))) }
if (length(bad)) { writeLines(c(sprintf("运行：%s", RUN), "", "B1 重现守卫：不符（只写哪一项不符；没有计算、没有写任何区间或检验结果）", "", paste0("- ", bad)), file.path(OUT, "F19_B_guard.txt"), useBytes = TRUE)
  message("F19 B：重现守卫不符，停止"); quit(status = 3) }
# ---------- B2、B3（先在内存中算完，再一起写出：中途出错时不留下部分结果，可以原样重试） ----------
R <- rbindlist(lapply(names(FIT), function(o) { f <- FIT[[o]]; c2 <- f19_sp_or(f$bb, f$VV, KNOTS, c(15, 30, 60)); wn <- f19_wald_nonlin(f$bb, f$VV)
  data.table(outcome = o, set = f$set, n = f$n, events = f$events, method = f$method, p_overall = f$p_overall,
             or15 = c2$or[1], or15_lo = c2$lo[1], or15_hi = c2$hi[1], or30 = c2$or[2], or30_lo = c2$lo[2], or30_hi = c2$hi[2], or60 = c2$or[3], or60_lo = c2$lo[3], or60_hi = c2$hi[3],
             se15 = c2$se[1], se30 = c2$se[2], se60 = c2$se[3], nonlin_test = "Wald（样条非线性项 s2）", nonlin_stat = wn[["stat"]], nonlin_df = wn[["df"]], nonlin_p = wn[["p"]],
             lin_method = f$lin$method, lin_or10 = f$lin$or, lin_lo = f$lin$lo, lin_hi = f$lin$hi) }))
writeLines(c(sprintf("运行：%s", RUN), "", "B1 重现守卫：全部通过（三个样条模型的 set、fit_ok、p_overall、or15、or30、or60 与 C1_spline.csv 逐字相同；三个线性模型的 OR 与区间与 C1_estimates.csv 逐字相同）"),
           file.path(OUT, "F19_B_guard.txt"), useBytes = TRUE)
fwrite(R, file.path(OUT, "F19_B_results.csv"))
f3 <- function(x) sprintf("%.3f", x); fp <- function(p) ifelse(p < 0.001, formatC(p, format = "e", digits = 2), sprintf("%.3f", p))
mkB <- function(masked) {
  nn <- ifelse(R$outcome == "O2", "1,680–1,689", f19_n(R$n)); ee <- if (masked) f19_mask(R$events) else f19_n(R$events)
  c(sprintf("运行：%s", RUN), "", sprintf("# F19 B 部分结果（%s；R/F19_spline_ci.R；方案 protocol/F19_plan.md，tag f19-plan-r1；事后）", if (masked) "output_safe 版：MOVER 的 1–10 计数写 <11" else "精确数版"), "",
    "登记的次要分析 2（O1、O2、O4 的限制性立方样条，节点 1、15、73.9 分钟，主分析的调整集；Hmisc::rcspline.eval，inclx = TRUE），参照 0 分钟。",
    "OR 的 95% 区间：Wald（log OR ± qnorm(0.975) × SE，SE 由拟合模型的方差–协方差矩阵）。非线性检验：样条非线性项的 1 自由度 Wald 检验（与冻结的 p_overall 同为 Wald 检验）。O2 的 n 照补充材料 S10.2。", "",
    "B1 重现守卫：全部通过（详见 F19_B_guard.txt）。", "",
    "| 结局 | 调整集 | n | 事件数 | 拟合方法 | OR 15 vs 0（95% CI） | OR 30 vs 0（95% CI） | OR 60 vs 0（95% CI） | 整体 P（冻结，Wald 2 df） | 非线性：统计量 | 自由度 | P |",
    "|---|---|---|---|---|---|---|---|---|---|---|---|",
    sprintf("| %s | %s | %s | %s | %s | %s (%s–%s) | %s (%s–%s) | %s (%s–%s) | %s | %s | %d | %s |", R$outcome, R$set, nn, ee, R$method, f3(R$or15), f3(R$or15_lo), f3(R$or15_hi),
            f3(R$or30), f3(R$or30_lo), f3(R$or30_hi), f3(R$or60), f3(R$or60_lo), f3(R$or60_hi), fp(R$p_overall), sprintf("%.3f", R$nonlin_stat), as.integer(R$nonlin_df), fp(R$nonlin_p)), "",
    "重现核对用的线性模型（每 10 分钟 OR，95% CI；与登记结果逐字相同）：", sprintf("- %s（%s）：%s (%s–%s)，%s", R$outcome, R$set, sprintf("%.2f", R$lin_or10), sprintf("%.2f", R$lin_lo), sprintf("%.2f", R$lin_hi), R$lin_method), "") }
writeLines(mkB(FALSE), file.path(OUT, "F19_B_results_exact.md"), useBytes = TRUE)
writeLines(mkB(TRUE), file.path(OUT, "F19_B_results_masked.md"), useBytes = TRUE)
message("F19 B ", RUN, " done")
