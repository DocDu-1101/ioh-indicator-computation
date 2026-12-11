# ============================================================
# U29c 模块 L bootstrap 失败的诊断（post hoc，2026-10-23；计划 protocol/U29c_plan.md，tag u29c-plan-r1）→ output_safe/U29c_lboot_diag.md
#   冻结文件不改。这里复制 fit_logit（R/U28_lib_c1.R）、l_fit 与 l_adjusted、l_flag_or 的 bootstrap 部分（R/U28_lib_l.R），只加原因记录；计算与冻结函数相同
#   输入与真实运行相同：模块 M 的病例文件取自 derived_local/U29_real/run1；结局与协变量按 R/U28_l.R 重建；种子与 l_population 相同
#   第 3 步：重现的失败次数、点估计与 CI 须与 v3-real-r1 的结果文件完全相同（同样 fwrite 后逐格比较），否则停止、不写报告
#   第 5 步：Firth 达到 maxit 而失败的重抽，用 logistf.control(maxit = 200) 重新拟合（其余收敛标准不变）
#   须在真实模式下运行（U28_MODE = real，口令只在运行命令的进程中设置）；不打印任何行级数据
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/U24b_lib.R")
source("R/U28_lib_m.R"); source("R/U28_lib_c1.R"); source("R/U28_lib_l.R"); source("R/U28_data.R")
stopifnot(u28_mode() == "real")
RUN1 <- file.path(LOCAL_DIR, "U29_real", "run1")
# ---------- 输入（R/U28_l.R 的写法） ----------
inputs <- function(pop) {
  M <- fread(file.path(RUN1, sprintf("M_%s_cases.csv", pop)), colClasses = list(character = "LOG_ID"))
  if (pop == "C") { d <- load_C(); Q <- mover_quantities(d$LOG_ID)
    Y <- c_outcomes(Q, d$g8)$Y[, LOG_ID := d$LOG_ID]; X <- c_design(d)$Xc; rownames(X) <- d$LOG_ID }
  if (pop == "R0") { a <- r0_ids(); Q <- mover_quantities(a$LOG_ID)
    pr <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "primary"), colClasses = list(character = "LOG_ID"))[match(a$LOG_ID, LOG_ID)]
    stopifnot(identical(r0_outcomes(Q, a$proc_group)$O1, as.integer(pr$primary)))
    Y <- r0_outcomes(Q, a$proc_group)[, LOG_ID := a$LOG_ID]; X <- model.matrix(~ age + asa3 + log_dur + mis, a)[, -1, drop = FALSE]; rownames(X) <- a$LOG_ID }
  if (pop == "VDB") { v <- vdb_main(); pv <- pop_VDB(TRUE); Q <- vdb_quantities(v$ids$caseid); grp <- v$ids$grp
    o0 <- vdb_outcome1(Q, grp); stopifnot(identical(o0[match(pv$LOG_ID, Q$LOG_ID)], as.integer(pv$primary)))
    Y <- data.table(LOG_ID = Q$LOG_ID, O1 = vdb_outcome1(Q, grp)); X <- model.matrix(~ age + asa3 + proc + mis + log_dur, pv)[, -1, drop = FALSE]; rownames(X) <- pv$LOG_ID }
  list(D = merge(M, Y, by = "LOG_ID"), X = X) }
contrast <- function(I, which) {                                                      # l_population 的 one()：主要对比 / 次要对比
  if (which == "primary") { Dx <- copy(I$D[spec_defined == TRUE]); ref <- "eng"; comp <- "spec" } else { Dx <- copy(I$D[art == TRUE & spec_defined == TRUE]); ref <- "spec"; comp <- "d3_0" }
  Dx[, grp := l_group(get(paste0(ref, "_gt")), get(paste0(comp, "_gt")))]
  cc <- Dx[LOG_ID %in% rownames(I$X)]; list(grp = cc$grp, fr = cc[[paste0(ref, "_gt")]], fc = cc[[paste0(comp, "_gt")]], Xs = I$X[cc$LOG_ID, , drop = FALSE], y = cc$O1) }
# ---------- 加了原因记录的拟合函数（计算与 fit_logit、l_fit 相同） ----------
fit_logit_d <- function(X, y, k) {
  warn <- FALSE
  f <- withCallingHandlers(glm.fit(X, y, family = binomial()), warning = function(w) { warn <<- TRUE; invokeRestart("muffleWarning") })
  if (!f$converged || warn || anyNA(f$coefficients[k])) return(list(ok = FALSE, why = "v11", sub = paste(c(if (!f$converged) "不收敛", if (warn) "有警告", if (anyNA(f$coefficients[k])) "组或标记系数缺失"), collapse = "、")))
  st <- f$coefficients; st[is.na(st)] <- 0
  f2 <- suppressWarnings(glm.fit(X, y, family = binomial(), start = st, control = glm.control(epsilon = 1e-14, maxit = 200)))
  if (!(all(is.finite(f2$coefficients[k])) && max(abs(f2$coefficients[k] - f$coefficients[k]) / pmax(1, abs(f$coefficients[k]))) <= STAB_TOL)) return(list(ok = FALSE, why = "stab", sub = "不通过稳定性检查"))
  W <- f$fitted.values * (1 - f$fitted.values); V <- tryCatch(solve(crossprod(X, X * W)), error = function(e) NULL)
  if (is.null(V)) return(list(ok = FALSE, why = "v11", sub = "信息矩阵奇异"))
  list(ok = TRUE, why = "", coef = f$coefficients, V = V, dev = f$deviance, aic = f$aic) }
l_fit_d <- function(G, Xc, y, maxit = NULL) {
  X <- cbind(G, Xc); zc <- colSums(G[y == 1, , drop = FALSE]) == 0; zero <- any(zc)
  gn <- if (is.null(colnames(G))) "标记" else colnames(G)
  entry <- if (zero) sprintf("某组没有事件或没有被抽到 → Firth（%s）", paste(ifelse(colSums(G)[zc] == 0, paste0(gn[zc], "：未被抽到"), paste0(gn[zc], "：没有事件")), collapse = "；")) else NA_character_
  if (!zero) { f <- fit_logit_d(cbind(1, X), y, seq_len(ncol(G)) + 1); if (f$ok) return(list(ok = TRUE, method = "logistic", beta = f$coef, firth = FALSE, entry = "logistic 通过", result = "拟合成功"))
    entry <- sprintf("logistic 不通过（%s）→ Firth", f$sub) }
  D <- as.data.frame(X); names(D) <- sprintf("v%02d", seq_len(ncol(X))); D$y__ <- y
  msg <- NULL
  g <- tryCatch(suppressWarnings(if (is.null(maxit)) logistf(y__ ~ ., data = D, pl = FALSE) else logistf(y__ ~ ., data = D, pl = FALSE, control = logistf.control(maxit = maxit))),
                error = function(e) { msg <<- conditionMessage(e); NULL })
  if (is.null(g)) return(list(ok = FALSE, method = "Firth", entry = entry, result = sprintf("Firth 出错（%s）", substr(gsub("[[:space:]]+", " ", msg), 1, 80)), maxit_hit = FALSE))
  ct <- g$control; cv <- unname(g$conv)
  bad <- c(lconv = !(is.finite(cv[1]) && cv[1] <= ct$lconv), gconv = !(is.finite(cv[2]) && cv[2] <= ct$gconv), xconv = !(is.finite(cv[3]) && cv[3] <= ct$xconv), maxit = !(unname(g$iter[1]) < ct$maxit))
  if (!(all(is.finite(cv)) && cv[1] <= ct$lconv && cv[2] <= ct$gconv && cv[3] <= ct$xconv && unname(g$iter[1]) < ct$maxit))
    return(list(ok = FALSE, method = "Firth", entry = entry, result = sprintf("Firth 未达到收敛标准（%s）", paste(names(bad)[bad], collapse = "、")), maxit_hit = bad[["maxit"]]))
  list(ok = TRUE, method = "Firth", beta = unname(coef(g)), firth = TRUE, entry = entry, result = "拟合成功") }
# 稀疏情况：核心协变量中只取 0 / 1 的列；未被抽到 / 事件数为 0 / 非事件数为 0
DUMMY <- function(Xc) colnames(Xc)[apply(Xc, 2, function(v) all(v %in% c(0, 1)))]
sparse <- function(Xc, y, dm) { out <- character()
  for (v in dm) { x <- Xc[, v]; if (sum(x) == 0) out <- c(out, paste0(v, "｜未被抽到")) else { if (sum(x[y == 1]) == 0) out <- c(out, paste0(v, "｜事件数为 0")); if (sum(x[y == 0]) == 0) out <- c(out, paste0(v, "｜非事件数为 0")) } }
  out }
# ---------- 标准化风险（l_adjusted 的计算 + 记录） ----------
diag_adjusted <- function(grp, Xc, y, B = NBOOT, seed = SEED_BOOT) {
  ok <- !is.na(y); grp <- droplevels(grp[ok]); Xc <- Xc[ok, , drop = FALSE]; y <- y[ok]
  lv <- levels(grp); G <- sapply(lv[-1], function(l) as.numeric(grp == l)); G <- matrix(G, ncol = length(lv) - 1, dimnames = list(NULL, lv[-1]))
  n_g <- as.integer(table(grp)); e_g <- as.integer(tapply(y, grp, sum)); dm <- DUMMY(Xc)
  f <- l_fit_d(G, Xc, y); stopifnot(f$ok)
  est <- gstd(f$beta, G, Xc)
  set.seed(seed); bs <- matrix(NA_real_, B, length(lv)); REC <- list(); SPS <- list(); IDX <- list()
  for (b in seq_len(B)) { i <- sample.int(length(y), length(y), TRUE); fb <- l_fit_d(G[i, , drop = FALSE], Xc[i, , drop = FALSE], y[i])
    good <- fb$ok && length(fb$beta) == length(f$beta) && all(is.finite(fb$beta)); sp <- sparse(Xc[i, , drop = FALSE], y[i], dm)
    SPS[[b]] <- data.table(b = b, failed = !good, level = if (length(sp)) sp else NA_character_)
    if (good) { bs[b, ] <- gstd(fb$beta, G, Xc); next }
    res <- if (!fb$ok) fb$result else if (length(fb$beta) != length(f$beta)) "拟合成功，但系数个数与全样本不同" else
      sprintf("拟合成功，但有系数不是有限值（%s）", paste(c("截距", colnames(G), colnames(Xc))[!is.finite(fb$beta)], collapse = "、"))
    REC[[length(REC) + 1]] <- data.table(b = b, fit = "四组模型", entry = fb$entry, result = res, maxit_hit = isTRUE(fb$maxit_hit))
    if (isTRUE(fb$maxit_hit)) IDX[[as.character(b)]] <- i }
  tab <- function(bs) { rep_ok <- ifelse(lv %in% L_GROUPS[3:4], n_g >= L_MIN_N & e_g >= L_MIN_EV, TRUE) & e_g > 0
    data.table(组 = lv, n = n_g, 事件 = e_g, 方法 = f$method, 标准化风险 = ifelse(rep_ok, est, NA_real_),
               lo = ifelse(rep_ok, apply(bs, 2, quantile, .025, na.rm = TRUE), NA_real_), hi = ifelse(rep_ok, apply(bs, 2, quantile, .975, na.rm = TRUE), NA_real_),
               报告 = ifelse(rep_ok, "报告", ifelse(e_g == 0, "零事件，只作描述", "不足 40 人或不足 10 个事件，只作描述")), bootstrap_failed = sum(is.na(bs[, 1]))) }
  out <- tab(bs)
  bs2 <- bs; for (k in names(IDX)) { i <- IDX[[k]]; fb <- l_fit_d(G[i, , drop = FALSE], Xc[i, , drop = FALSE], y[i], maxit = 200)     # 第 5 步
    if (fb$ok && length(fb$beta) == length(f$beta) && all(is.finite(fb$beta))) bs2[as.integer(k), ] <- gstd(fb$beta, G, Xc) }
  list(out = out, out200 = tab(bs2), rec = rbindlist(REC), sps = rbindlist(SPS), n_refit = length(IDX)) }
# ---------- 两个标记的 OR（l_flag_or 的计算 + 记录） ----------
diag_flag <- function(fr, fc, Xc, y, B = NBOOT, seed = SEED_BOOT) {
  ok <- !is.na(y); fr <- fr[ok]; fc <- fc[ok]; Xc <- Xc[ok, , drop = FALSE]; y <- y[ok]; dm <- DUMMY(Xc)
  b1d <- function(flag, i, maxit = NULL) { r <- l_fit_d(matrix(as.numeric(flag[i]), ncol = 1), Xc[i, , drop = FALSE], y[i], maxit); list(v = if (r$ok) r$beta[2] else NA_real_, r = r) }
  all_i <- seq_along(y); br <- b1d(fr, all_i)$v; bc <- b1d(fc, all_i)$v
  set.seed(seed); bs <- matrix(NA_real_, B, 2); REC <- list(); SPS <- list(); IDX <- list()
  for (b in seq_len(B)) { i <- sample.int(length(y), length(y), TRUE); x1 <- b1d(fr, i); x2 <- b1d(fc, i); bs[b, ] <- c(x1$v, x2$v)
    sp <- sparse(Xc[i, , drop = FALSE], y[i], dm); SPS[[b]] <- data.table(b = b, failed = anyNA(bs[b, ]), level = if (length(sp)) sp else NA_character_)
    for (j in 1:2) { x <- if (j == 1) x1 else x2; if (!is.na(x$v)) next
      REC[[length(REC) + 1]] <- data.table(b = b, fit = c("参照标记模型", "比较标记模型")[j], entry = x$r$entry, result = if (x$r$ok) "拟合成功，但标记系数缺失" else x$r$result, maxit_hit = isTRUE(x$r$maxit_hit))
      if (isTRUE(x$r$maxit_hit)) IDX[[paste(b, j)]] <- list(b = b, j = j, i = i) } }
  tab <- function(bs) { rat <- bs[, 2] - bs[, 1]
    data.table(OR_参照 = exp(br), OR_参照_lo = exp(quantile(bs[, 1], .025, na.rm = TRUE)), OR_参照_hi = exp(quantile(bs[, 1], .975, na.rm = TRUE)),
               OR_比较 = exp(bc), OR_比较_lo = exp(quantile(bs[, 2], .025, na.rm = TRUE)), OR_比较_hi = exp(quantile(bs[, 2], .975, na.rm = TRUE)),
               OR_比 = exp(bc - br), OR_比_lo = exp(quantile(rat, .025, na.rm = TRUE)), OR_比_hi = exp(quantile(rat, .975, na.rm = TRUE)), bootstrap_failed = sum(is.na(rat))) }
  out <- tab(bs)
  bs2 <- bs; for (z in IDX) bs2[z$b, z$j] <- b1d(if (z$j == 1) fr else fc, z$i, maxit = 200)$v                     # 第 5 步
  list(out = out, out200 = tab(bs2), rec = rbindlist(REC), sps = rbindlist(SPS), n_refit = length(IDX), fail_ref = sum(is.na(bs[, 1])), fail_comp = sum(is.na(bs[, 2]))) }
# ---------- 运行四项，并与 v3-real-r1 逐格比较 ----------
same_csv <- function(x, f) { tf <- tempfile(fileext = ".csv"); fwrite(x, tf); a <- fread(tf, encoding = "UTF-8"); b <- fread(file.path(RUN1, f), encoding = "UTF-8"); unlink(tf)
  identical(names(a), names(b)) && isTRUE(all.equal(a, b, check.attributes = FALSE, tolerance = 0)) }
ITEMS <- list(list(pop = "VDB", which = "primary", lab = "VitalDB 主要对比"), list(pop = "VDB", which = "secondary", lab = "VitalDB 次要对比"),
              list(pop = "C", which = "secondary", lab = "人群 C 次要对比"), list(pop = "R0", which = "primary", lab = "R0 主要对比"))
IN <- list(); RES <- list()
for (it in ITEMS) { if (is.null(IN[[it$pop]])) IN[[it$pop]] <- inputs(it$pop)
  k <- contrast(IN[[it$pop]], it$which)
  a <- diag_adjusted(k$grp, k$Xs, k$y); fo <- diag_flag(k$fr, k$fc, k$Xs, k$y, NBOOT, SEED_BOOT + 1L)
  chk <- c(adjusted = same_csv(a$out, sprintf("L_%s_%s_adjusted.csv", it$pop, it$which)), flag_or = same_csv(fo$out, sprintf("L_%s_%s_flag_or.csv", it$pop, it$which)))
  message(sprintf("%s：重现 标准化风险 %s，标记 OR %s；失败 %d / %d", it$lab, chk[1], chk[2], a$out$bootstrap_failed[1], fo$out$bootstrap_failed))
  RES[[it$lab]] <- list(it = it, a = a, fo = fo, chk = chk) }
REP <- rbindlist(lapply(RES, function(r) data.table(项 = r$it$lab, 标准化风险 = r$chk[["adjusted"]], 标记OR = r$chk[["flag_or"]])))
od <- file.path(OUT_DIR, "U29c"); dir.create(od, showWarnings = FALSE)
fwrite(REP, file.path(od, "reproduction.csv"))
if (!all(REP$标准化风险 & REP$标记OR)) { message("重现断言不通过：停止，不写报告"); quit(status = 1) }
# ---------- 报告 ----------
mk <- function(v) ifelse(is.na(v), "—", ifelse(v >= 1 & v <= 10, "<11", format(v, big.mark = ",", trim = TRUE)))
md <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", strrep(" --- |", ncol(d))), apply(as.matrix(d), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
ci <- function(e, lo, hi) ifelse(is.na(e), "—", sprintf("%.3f (%.3f–%.3f)", e, lo, hi))
L <- c("# U29c：模块 L bootstrap 失败的诊断（post hoc）", "",
  sprintf("生成时间：%s。**事后诊断**：登记结果不变，仍以 tag v3-real-r1 为准。计划 `protocol/U29c_plan.md`（tag u29c-plan-r1，运行之前提交）；脚本 `R/U29c_lboot_diag.R`；冻结文件不改。", format(Sys.time(), "%Y-%m-%d %H:%M")),
  "人数与事件数 1–10 显示为 <11；失败次数是重抽的次数（每项 2,000 次），不是人数，照写。", "",
  "## 0. 重现断言（第 3 步）", "",
  "用相同的种子、相同的 2,000 次重抽重跑；失败次数、点估计与 CI 与 v3-real-r1 的结果文件逐格比较：", "",
  md(REP[, .(项, `标准化风险（各组点估计、CI、失败次数）` = ifelse(标准化风险, "完全相同", "不同"), `标记 OR（两个 OR、OR 比及其 CI、失败次数）` = ifelse(标记OR, "完全相同", "不同"))]), "")
for (r in RES) { a <- r$a; fo <- r$fo
  rec <- rbind(a$rec, fo$rec)
  t1 <- if (nrow(rec)) rec[, .(次数 = .N), by = .(拟合 = fit, `进入 Firth 的原因` = entry, 结果 = result)][order(拟合, -次数)] else data.table(拟合 = "—", `进入 Firth 的原因` = "—", 结果 = "没有失败", 次数 = 0L)
  sp <- rbind(a$sps[, .(模型 = "四组模型（标准化风险）", b, failed, level)], fo$sps[, .(模型 = "标记模型（OR）", b, failed, level)])[!is.na(level)]
  t2 <- if (nrow(sp)) sp[, .(`失败的重抽中` = uniqueN(b[failed]), `成功的重抽中` = uniqueN(b[!failed])), by = .(模型, `协变量水平｜情况` = level)][order(模型, -`失败的重抽中`)] else data.table(说明 = "所有重抽中都没有稀疏的哑变量")
  g <- a$out; g2 <- a$out200; o <- fo$out; o2 <- fo$out200
  t3 <- rbind(data.table(量 = paste0("标准化风险：", g$组, "（n = ", mk(g$n), "，事件 ", mk(g$事件), "）"), `登记结果（v3-real-r1）` = ci(g$标准化风险, g$lo, g$hi), `maxit = 200` = ci(g2$标准化风险, g2$lo, g2$hi)),
              data.table(量 = "标准化风险：失败的重抽", `登记结果（v3-real-r1）` = as.character(g$bootstrap_failed[1]), `maxit = 200` = as.character(g2$bootstrap_failed[1])),
              data.table(量 = c("OR（参照标记）", "OR（比较标记）", "OR 比"), `登记结果（v3-real-r1）` = c(ci(o$OR_参照, o$OR_参照_lo, o$OR_参照_hi), ci(o$OR_比较, o$OR_比较_lo, o$OR_比较_hi), ci(o$OR_比, o$OR_比_lo, o$OR_比_hi)),
                         `maxit = 200` = c(ci(o2$OR_参照, o2$OR_参照_lo, o2$OR_参照_hi), ci(o2$OR_比较, o2$OR_比较_lo, o2$OR_比较_hi), ci(o2$OR_比, o2$OR_比_lo, o2$OR_比_hi))),
              data.table(量 = "OR 比：失败的重抽（参照 / 比较标记各自失败）", `登记结果（v3-real-r1）` = sprintf("%d（%d / %d）", o$bootstrap_failed, fo$fail_ref, fo$fail_comp),
                         `maxit = 200` = sprintf("%d", o2$bootstrap_failed)))
  L <- c(L, sprintf("## %s", r$it$lab), "",
    sprintf("失败的重抽：标准化风险 %d 次；OR 比 %d 次（参照标记模型失败 %d 次，比较标记模型失败 %d 次）。第 5 步重拟合的拟合：标准化风险 %d 次，标记模型 %d 次。", a$out$bootstrap_failed[1], fo$out$bootstrap_failed, fo$fail_ref, fo$fail_comp, a$n_refit, fo$n_refit), "",
    "**表 1　失败次数按原因分类**（每一次失败的拟合一行；标记 OR 中两个标记分别计）", "", md(t1), "",
    "**表 2　各协变量水平与稀疏相关的次数**（核心协变量中只取 0 / 1 的列；一次重抽可同时有多个水平；失败的重抽与成功的重抽并列）", "", md(t2), "",
    "**表 3　敏感性分析（事后）：Firth 达到 maxit 而失败的重抽用 maxit = 200 重新拟合**（登记结果仍是主要结果）", "", md(t3), "") }
writeLines(L, file.path(OUT_DIR, "U29c_lboot_diag.md"), useBytes = TRUE)
message("written: ", file.path(OUT_DIR, "U29c_lboot_diag.md"))
