# ============================================================
# U29d：模块 L bootstrap 区间的事后敏感性分析（post hoc；计划 protocol/U29d_plan.md，tag u29d-plan-r1）。登记结果不变，仍以 v3-real-r1 为准
#   方法 A：分数随机权重 bootstrap（w = n × Dirichlet(1, …, 1)，由 rexp 归一化生成），6 项对比；加权 logistic / 加权 Firth / 加权 g 计算
#   方法 B：VitalDB 两项对比把 ASA 合并为 1–2 与 3–5，调用冻结函数 l_adjusted、l_flag_or（普通 bootstrap，同一种子）
#   冻结文件不改：输入代码同 U29c（复制 R/U28_l.R 的写法）；加权函数是 fit_logit、l_fit、gstd 的加权版，另加 U29c 式的原因记录
#   实现检查：权重全为 1 时，加权版的点估计须与冻结函数在同一进程中的结果 identical，且与 v3-real-r1 结果文件相差 ≤ 1e-12，否则停止
#   用法（真实模式；口令只在运行命令的进程中设置）：Rscript R/U29d_lboot_sens.R <输出目录>（两个独立进程各运行一次，比较输出）
#   输出（全部是汇总值，写到 derived_local 下的输出目录）：U29d_adjusted.csv、U29d_flag.csv、U29d_reasons.csv、U29d_check.csv、U29d_results_exact.md、U29d_results_safe.md
# ============================================================
OD <- commandArgs(TRUE)[1]; stopifnot(!is.na(OD)); dir.create(OD, showWarnings = FALSE, recursive = TRUE)
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/U24b_lib.R")
source("R/U28_lib_m.R"); source("R/U28_lib_c1.R"); source("R/U28_lib_l.R"); source("R/U28_data.R")
stopifnot(u28_mode() == "real")
RUN1 <- file.path(LOCAL_DIR, "U29_real", "run1")
# ---------- 输入（同 U29c，即 R/U28_l.R 的写法；VitalDB 另给方法 B 的协变量矩阵） ----------
inputs <- function(pop) {
  M <- fread(file.path(RUN1, sprintf("M_%s_cases.csv", pop)), colClasses = list(character = "LOG_ID")); XB <- NULL
  if (pop == "C") { d <- load_C(); Q <- mover_quantities(d$LOG_ID)
    Y <- c_outcomes(Q, d$g8)$Y[, LOG_ID := d$LOG_ID]; X <- c_design(d)$Xc; rownames(X) <- d$LOG_ID }
  if (pop == "R0") { a <- r0_ids(); Q <- mover_quantities(a$LOG_ID)
    pr <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "primary"), colClasses = list(character = "LOG_ID"))[match(a$LOG_ID, LOG_ID)]
    stopifnot(identical(r0_outcomes(Q, a$proc_group)$O1, as.integer(pr$primary)))
    Y <- r0_outcomes(Q, a$proc_group)[, LOG_ID := a$LOG_ID]; X <- model.matrix(~ age + asa3 + log_dur + mis, a)[, -1, drop = FALSE]; rownames(X) <- a$LOG_ID }
  if (pop == "VDB") { v <- vdb_main(); pv <- pop_VDB(TRUE); Q <- vdb_quantities(v$ids$caseid); grp <- v$ids$grp
    o0 <- vdb_outcome1(Q, grp); stopifnot(identical(o0[match(pv$LOG_ID, Q$LOG_ID)], as.integer(pv$primary)))
    Y <- data.table(LOG_ID = Q$LOG_ID, O1 = vdb_outcome1(Q, grp)); X <- model.matrix(~ age + asa3 + proc + mis + log_dur, pv)[, -1, drop = FALSE]; rownames(X) <- pv$LOG_ID
    pv[, asa35 := as.integer(asa3 != "1-2")]; XB <- model.matrix(~ age + asa35 + proc + mis + log_dur, pv)[, -1, drop = FALSE]; rownames(XB) <- pv$LOG_ID   # 方法 B：ASA 1–2 与 3–5
    stopifnot(ncol(XB) == ncol(X) - 1, !anyNA(XB)) }
  list(D = merge(M, Y, by = "LOG_ID"), X = X, XB = XB) }
contrast <- function(I, which, X = I$X) {
  if (which == "primary") { Dx <- copy(I$D[spec_defined == TRUE]); ref <- "eng"; comp <- "spec" } else { Dx <- copy(I$D[art == TRUE & spec_defined == TRUE]); ref <- "spec"; comp <- "d3_0" }
  Dx[, grp := l_group(get(paste0(ref, "_gt")), get(paste0(comp, "_gt")))]
  cc <- Dx[LOG_ID %in% rownames(X)]; list(grp = cc$grp, fr = cc[[paste0(ref, "_gt")]], fc = cc[[paste0(comp, "_gt")]], Xs = X[cc$LOG_ID, , drop = FALSE], y = cc$O1) }
# ---------- 加权拟合（w 全为 1 时与 fit_logit、l_fit、gstd 相同） ----------
NONINT <- "non-integer #successes in a binomial glm!"
fit_logit_w <- function(X, y, k, w) {
  warn <- FALSE; ni <- FALSE
  h <- function(wn) { if (identical(conditionMessage(wn), NONINT)) ni <<- TRUE else warn <<- TRUE; invokeRestart("muffleWarning") }
  f <- withCallingHandlers(glm.fit(X, y, weights = w, family = binomial()), warning = h)
  if (!f$converged || warn || anyNA(f$coefficients[k])) return(list(ok = FALSE, ni = ni, sub = paste(c(if (!f$converged) "不收敛", if (warn) "有警告", if (anyNA(f$coefficients[k])) "组或标记系数缺失"), collapse = "、")))
  st <- f$coefficients; st[is.na(st)] <- 0
  f2 <- suppressWarnings(glm.fit(X, y, weights = w, family = binomial(), start = st, control = glm.control(epsilon = 1e-14, maxit = 200)))
  if (!(all(is.finite(f2$coefficients[k])) && max(abs(f2$coefficients[k] - f$coefficients[k]) / pmax(1, abs(f$coefficients[k]))) <= STAB_TOL)) return(list(ok = FALSE, ni = ni, sub = "不通过稳定性检查"))
  W <- f$fitted.values * (1 - f$fitted.values); V <- tryCatch(solve(crossprod(X, X * (W * w))), error = function(e) NULL)
  if (is.null(V)) return(list(ok = FALSE, ni = ni, sub = "信息矩阵奇异"))
  list(ok = TRUE, ni = ni, coef = f$coefficients) }
l_fit_w <- function(G, Xc, y, w) {
  X <- cbind(G, Xc); zc <- colSums(G[y == 1, , drop = FALSE]) == 0; zero <- any(zc); ni <- FALSE
  gn <- if (is.null(colnames(G))) "标记" else colnames(G)
  entry <- if (zero) sprintf("某组没有事件或没有被抽到 → Firth（%s）", paste(ifelse(colSums(G)[zc] == 0, paste0(gn[zc], "：未被抽到"), paste0(gn[zc], "：没有事件")), collapse = "；")) else NA_character_
  if (!zero) { f <- fit_logit_w(cbind(1, X), y, seq_len(ncol(G)) + 1, w); ni <- f$ni
    if (f$ok) return(list(ok = TRUE, method = "logistic", beta = f$coef, entry = "logistic 通过", result = "拟合成功", ni = ni))
    entry <- sprintf("logistic 不通过（%s）→ Firth", f$sub) }
  D <- as.data.frame(X); names(D) <- sprintf("v%02d", seq_len(ncol(X))); D$y__ <- y; msg <- NULL
  g <- tryCatch(suppressWarnings(logistf(y__ ~ ., data = D, weights = w, pl = FALSE)), error = function(e) { msg <<- conditionMessage(e); NULL })
  if (is.null(g)) return(list(ok = FALSE, method = "Firth", entry = entry, result = sprintf("Firth 出错（%s）", substr(gsub("[[:space:]]+", " ", msg), 1, 80)), ni = ni))
  ct <- g$control; cv <- unname(g$conv)
  bad <- c(lconv = !(is.finite(cv[1]) && cv[1] <= ct$lconv), gconv = !(is.finite(cv[2]) && cv[2] <= ct$gconv), xconv = !(is.finite(cv[3]) && cv[3] <= ct$xconv), maxit = !(unname(g$iter[1]) < ct$maxit))
  if (any(bad)) return(list(ok = FALSE, method = "Firth", entry = entry, result = sprintf("Firth 未达到收敛标准（%s）", paste(names(bad)[bad], collapse = "、")), ni = ni))
  list(ok = TRUE, method = "Firth", beta = unname(coef(g)), entry = entry, result = "拟合成功", ni = ni) }
gstd_w <- function(beta, G, Xc, w) { lv <- ncol(G); sapply(0:lv, function(k) { Gk <- matrix(0, nrow(G), lv); if (k > 0) Gk[, k] <- 1; mean(w * plogis(cbind(1, Gk, Xc) %*% beta)) / mean(w) }) }
dw <- function(n) { e <- rexp(n); n * e / sum(e) }                                   # w = n × Dirichlet(1, …, 1)
# ---------- 方法 A ----------
REASONS <- list(); add_reason <- function(tag, fit) if (!isTRUE(fit$ok) || !identical(fit$entry, "logistic 通过"))
  REASONS[[length(REASONS) + 1]] <<- data.table(tag = tag, entry = fit$entry, result = fit$result)
adjusted_A <- function(tag, grp, Xc, y, B = NBOOT, seed = SEED_BOOT) {
  ok <- !is.na(y); grp <- droplevels(grp[ok]); Xc <- Xc[ok, , drop = FALSE]; y <- y[ok]; n <- length(y)
  lv <- levels(grp); G <- sapply(lv[-1], function(l) as.numeric(grp == l)); G <- matrix(G, ncol = length(lv) - 1, dimnames = list(NULL, lv[-1]))
  n_g <- as.integer(table(grp)); e_g <- as.integer(tapply(y, grp, sum))
  f1 <- l_fit_w(G, Xc, y, rep(1, n)); fz <- l_fit(G, Xc, y); est1 <- gstd_w(f1$beta, G, Xc, rep(1, n)); estz <- gstd(fz$beta, G, Xc)       # 实现检查
  set.seed(seed); nint <- 0L
  bs <- t(vapply(seq_len(B), function(b) { w <- dw(n); fb <- l_fit_w(G, Xc, y, w); nint <<- nint + fb$ni; add_reason(tag, fb)
    if (fb$ok && length(fb$beta) == length(f1$beta) && all(is.finite(fb$beta))) gstd_w(fb$beta, G, Xc, w) else rep(NA_real_, length(lv)) }, numeric(length(lv))))
  list(tab = data.table(tag = tag, 组 = lv, n = n_g, 事件 = e_g, est_w1 = est1, A_lo = apply(bs, 2, quantile, .025, na.rm = TRUE), A_hi = apply(bs, 2, quantile, .975, na.rm = TRUE),
                        A_failed = sum(is.na(bs[, 1])), A_nonint = nint),
       check = data.table(tag = tag, what = paste0("标准化风险：", lv), weighted = est1, frozen = estz, method_w = f1$method, method_frozen = fz$method)) }
flag_A <- function(tag, fr, fc, Xc, y, B = NBOOT, seed = SEED_BOOT) {
  ok <- !is.na(y); fr <- fr[ok]; fc <- fc[ok]; Xc <- Xc[ok, , drop = FALSE]; y <- y[ok]; n <- length(y); nint <- 0L
  b1 <- function(flag, w, rec = TRUE) { r <- l_fit_w(matrix(as.numeric(flag), ncol = 1), Xc, y, w); nint <<- nint + r$ni; if (rec) add_reason(tag, r); if (r$ok) r$beta[2] else NA_real_ }
  z1 <- function(flag) { r <- l_fit(matrix(as.numeric(flag), ncol = 1), Xc, y); if (r$ok) r$beta[2] else NA_real_ }
  br <- b1(fr, rep(1, n), FALSE); bc <- b1(fc, rep(1, n), FALSE); nint <- 0L
  set.seed(seed); bs <- t(vapply(seq_len(B), function(b) { w <- dw(n); c(b1(fr, w), b1(fc, w)) }, numeric(2))); rat <- bs[, 2] - bs[, 1]
  list(tab = data.table(tag = tag, 量 = c("OR_参照", "OR_比较", "OR_比"), est_w1 = exp(c(br, bc, bc - br)),
                        A_lo = exp(c(quantile(bs[, 1], .025, na.rm = TRUE), quantile(bs[, 2], .025, na.rm = TRUE), quantile(rat, .025, na.rm = TRUE))),
                        A_hi = exp(c(quantile(bs[, 1], .975, na.rm = TRUE), quantile(bs[, 2], .975, na.rm = TRUE), quantile(rat, .975, na.rm = TRUE))),
                        A_failed = c(sum(is.na(bs[, 1])), sum(is.na(bs[, 2])), sum(is.na(rat))), A_nonint = nint),
       check = data.table(tag = tag, what = c("OR_参照（对数）", "OR_比较（对数）"), weighted = c(br, bc), frozen = c(z1(fr), z1(fc)), method_w = NA_character_, method_frozen = NA_character_)) }
# ---------- 运行 ----------
ADJ <- list(); FLG <- list(); CHK <- list()
for (pop in c("C", "R0", "VDB")) { I <- inputs(pop)
  for (which in c("primary", "secondary")) { tag <- paste(pop, which, sep = "_"); k <- contrast(I, which)
    a <- adjusted_A(tag, k$grp, k$Xs, k$y); fl <- flag_A(tag, k$fr, k$fc, k$Xs, k$y)
    ra <- fread(file.path(RUN1, sprintf("L_%s_%s_adjusted.csv", pop, which)), encoding = "UTF-8"); rf <- fread(file.path(RUN1, sprintf("L_%s_%s_flag_or.csv", pop, which)), encoding = "UTF-8")
    stopifnot(identical(ra$组, a$tab$组))
    A <- cbind(a$tab, reg_est = ra$标准化风险, reg_lo = ra$lo, reg_hi = ra$hi, reg_failed = ra$bootstrap_failed, 报告 = ra$报告)
    Fl <- cbind(fl$tab, reg_est = c(rf$OR_参照, rf$OR_比较, rf$OR_比), reg_lo = c(rf$OR_参照_lo, rf$OR_比较_lo, rf$OR_比_lo), reg_hi = c(rf$OR_参照_hi, rf$OR_比较_hi, rf$OR_比_hi), reg_failed = rf$bootstrap_failed)
    CHK[[tag]] <- rbind(cbind(a$check, csv = ra$标准化风险), cbind(fl$check, csv = log(c(rf$OR_参照, rf$OR_比较))))
    if (pop == "VDB") { kb <- contrast(I, which, I$XB)
      b <- l_adjusted(kb$grp, kb$Xs, kb$y, NBOOT, SEED_BOOT); bf <- l_flag_or(kb$fr, kb$fc, kb$Xs, kb$y, NBOOT, SEED_BOOT + 1L); stopifnot(identical(b$组, A$组))
      A[, `:=`(B_est = b$标准化风险, B_lo = b$lo, B_hi = b$hi, B_failed = b$bootstrap_failed, B_method = b$方法)]
      Fl[, `:=`(B_est = c(bf$OR_参照, bf$OR_比较, bf$OR_比), B_lo = c(bf$OR_参照_lo, bf$OR_比较_lo, bf$OR_比_lo), B_hi = c(bf$OR_参照_hi, bf$OR_比较_hi, bf$OR_比_hi), B_failed = bf$bootstrap_failed)] }
    ADJ[[tag]] <- A; FLG[[tag]] <- Fl } }
ADJ <- rbindlist(ADJ, fill = TRUE); FLG <- rbindlist(FLG, fill = TRUE); CHK <- rbindlist(CHK)
CHK[, `:=`(identical_frozen = mapply(identical, weighted, frozen), diff_csv = abs(weighted - csv))]
chk_ok <- all(CHK$identical_frozen) && all(is.na(CHK$csv) | CHK$diff_csv <= 1e-12)
fwrite(CHK, file.path(OD, "U29d_check.csv"))
if (!chk_ok) stop("实现检查不通过：权重全为 1 时加权版的点估计与冻结函数或 v3-real-r1 不同（见 U29d_check.csv）")
RS <- if (length(REASONS)) rbindlist(REASONS)[, .N, by = .(tag, entry, result)] else data.table(tag = character(), entry = character(), result = character(), N = integer())
fwrite(ADJ, file.path(OD, "U29d_adjusted.csv")); fwrite(FLG, file.path(OD, "U29d_flag.csv")); fwrite(RS, file.path(OD, "U29d_reasons.csv"))
# ---------- 报告（不写时间，以便两次运行逐字节比较） ----------
GRP_EN <- c(一致未标记 = "Concordant not flagged", 一致标记 = "Concordant flagged", 只在参照规则下标记 = "Flagged only under the reference rule", 只在比较规则下标记 = "Flagged only under the comparison rule")
Q_EN <- c(OR_参照 = "OR, reference flag", OR_比较 = "OR, comparison flag", OR_比 = "Ratio of ORs (comparison / reference)")
TAG_EN <- c(C_primary = "Confirmation cohort (population C), primary contrast", C_secondary = "Confirmation cohort (population C), secondary contrast",
            R0_primary = "Discovery cohort (R0), primary contrast", R0_secondary = "Discovery cohort (R0), secondary contrast",
            VDB_primary = "VitalDB, primary contrast", VDB_secondary = "VitalDB, secondary contrast")
p1 <- function(v) ifelse(is.na(v), "—", sprintf("%.1f", 100 * v)); r2 <- function(v) ifelse(is.na(v), "—", sprintf("%.2f", v)); n0 <- function(v) ifelse(is.na(v), "—", format(v, big.mark = ",", trim = TRUE))
dpp <- function(a, b) ifelse(is.na(a) | is.na(b), "—", sprintf("%+.1f", 100 * (a - b))); dor <- function(a, b) ifelse(is.na(a) | is.na(b), "—", sprintf("%+.2f", a - b))
ci <- function(lo, hi, f) ifelse(is.na(lo) | is.na(hi), "—", sprintf("%s–%s", f(lo), f(hi)))
report <- function(exact) {
  L <- c("**Module L: sensitivity of the bootstrap intervals (U29d, post hoc; plan protocol/U29d_plan.md, tag u29d-plan-r1).** The registered results are unchanged; tag v3-real-r1 remains authoritative.", "",
         "Method A: fractional-random-weight bootstrap (weights n × Dirichlet(1, …, 1); 2,000 replicates; same models, same seeds). Method B (VitalDB only): ASA collapsed to 1–2 and 3–5, ordinary bootstrap (2,000 replicates, same seeds); its point estimates differ from the registered ones because the model differs. Differences are method minus registered, in percentage points for risks and in OR units for odds ratios; no equivalence margin is used. Failures are counts of resamples (out of 2,000), not patients.", "")
  for (tg in names(TAG_EN)) { A <- ADJ[tag == tg]; Fl <- FLG[tag == tg]; vdb <- grepl("^VDB", tg)
    L <- c(L, sprintf("**%s**", TAG_EN[[tg]]), "",
      if (vdb) "| Group | Registered: risk, % (95% CI); failures | Method A: 95% CI; failures | Method B: risk, % (95% CI); failures | A minus registered, lower / upper (pp) | B minus registered, lower / upper (pp) |" else "| Group | Registered: risk, % (95% CI); failures | Method A: 95% CI; failures | A minus registered, lower / upper (pp) |",
      if (vdb) "|---|---|---|---|---|---|" else "|---|---|---|---|",
      vapply(seq_len(nrow(A)), function(i) { r <- A[i]; g <- sprintf("%s%s", GRP_EN[[r$组]], if (exact) sprintf(" (n = %s, events %s)", n0(r$n), n0(r$事件)) else "")
        rg <- if (is.na(r$reg_est)) sprintf("not reported (%s); %s", if (r$事件 == 0) "no events" else "<40 patients or <10 events", n0(r$reg_failed)) else sprintf("%s (%s); %s", p1(r$reg_est), ci(r$reg_lo, r$reg_hi, p1), n0(r$reg_failed))
        aa <- if (is.na(r$reg_est)) sprintf("—; %s", n0(r$A_failed)) else sprintf("%s; %s", ci(r$A_lo, r$A_hi, p1), n0(r$A_failed))
        da <- if (is.na(r$reg_est)) "—" else sprintf("%s / %s", dpp(r$A_lo, r$reg_lo), dpp(r$A_hi, r$reg_hi))
        if (vdb) { bb <- if (is.na(r$B_est)) sprintf("not reported; %s", n0(r$B_failed)) else sprintf("%s (%s); %s", p1(r$B_est), ci(r$B_lo, r$B_hi, p1), n0(r$B_failed))
          db <- if (is.na(r$reg_est) || is.na(r$B_est)) "—" else sprintf("%s / %s", dpp(r$B_lo, r$reg_lo), dpp(r$B_hi, r$reg_hi))
          sprintf("| %s | %s | %s | %s | %s | %s |", g, rg, aa, bb, da, db) } else sprintf("| %s | %s | %s | %s |", g, rg, aa, da) }, ""), "",
      if (vdb) "| Quantity | Registered: OR (95% CI); failures | Method A: 95% CI; failures | Method B: OR (95% CI); failures | A minus registered, lower / upper | B minus registered, lower / upper |" else "| Quantity | Registered: OR (95% CI); failures | Method A: 95% CI; failures | A minus registered, lower / upper |",
      if (vdb) "|---|---|---|---|---|---|" else "|---|---|---|---|",
      vapply(seq_len(nrow(Fl)), function(i) { r <- Fl[i]; rg <- sprintf("%s (%s); %s", r2(r$reg_est), ci(r$reg_lo, r$reg_hi, r2), n0(r$reg_failed)); aa <- sprintf("%s; %s", ci(r$A_lo, r$A_hi, r2), n0(r$A_failed))
        da <- sprintf("%s / %s", dor(r$A_lo, r$reg_lo), dor(r$A_hi, r$reg_hi))
        if (vdb) sprintf("| %s | %s | %s | %s (%s); %s | %s | %s / %s |", Q_EN[[r$量]], rg, aa, r2(r$B_est), ci(r$B_lo, r$B_hi, r2), n0(r$B_failed), da, dor(r$B_lo, r$reg_lo), dor(r$B_hi, r$reg_hi))
        else sprintf("| %s | %s | %s | %s |", Q_EN[[r$量]], rg, aa, da) }, ""), "",
      sprintf("*Glm warnings about non-integer successes under fractional weights (expected; not failures): %s fits for the standardised risks and %s fits for the flag ORs.*", n0(A$A_nonint[1]), n0(Fl$A_nonint[1])), "") }
  RSn <- RS[, .(N = sum(N)), by = .(tag, entry, result)]
  c(L, "**Method A: fits that did not pass logistic regression, or failed (reasons classified as in U29c).**", "", "| Contrast | Reason for Firth | Result | Fits |", "|---|---|---|---|",
    if (nrow(RSn)) sprintf("| %s | %s | %s | %s |", TAG_EN[RSn$tag], en(RSn$entry), en(RSn$result), n0(RSn$N)) else "| — | — | — | 0 |", "") }
EN_MAP <- c("logistic 通过" = "logistic regression passed", "logistic 不通过" = "logistic regression not passed", "组或标记系数缺失" = "group or flag coefficient missing",
            "不通过稳定性检查" = "stability check failed", "信息矩阵奇异" = "singular information matrix", "不收敛" = "not converged", "有警告" = "warning",
            "某组没有事件或没有被抽到" = "a group without events or not drawn", "：未被抽到" = ": not drawn", "：没有事件" = ": no events", "Firth 未达到收敛标准" = "Firth did not meet the convergence criteria",
            "Firth 出错" = "Firth error", "拟合成功" = "fitted", "一致未标记" = "concordant not flagged", "一致标记" = "concordant flagged", "只在参照规则下标记" = "flagged only under the reference rule",
            "只在比较规则下标记" = "flagged only under the comparison rule", "标记" = "flag", "、" = ", ", "；" = "; ", "（" = " (", "）" = ")")
en <- function(s) { s[is.na(s)] <- "—"; for (k in names(EN_MAP)) s <- gsub(k, EN_MAP[[k]], s, fixed = TRUE); s }
writeLines(report(TRUE), file.path(OD, "U29d_results_exact.md"), useBytes = TRUE); writeLines(report(FALSE), file.path(OD, "U29d_results_safe.md"), useBytes = TRUE)
cat("implementation check passed:", chk_ok, "; rows adjusted", nrow(ADJ), "flag", nrow(FLG), "\n")
