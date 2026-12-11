# ============================================================
# U28 模块 L（OSF v3.0 方案 §6）：重新分类与结局。需先 source R/U28_lib_c1.R（fit_logit、est_logit、est_firth、NBOOT）
# 不读取任何数据：数据由驱动脚本（R/U28_l.R）传入；不报 P 值（§6）
# ============================================================
L_MIN_N <- 40; L_MIN_EV <- 10                   # §6 Adjusted risk：不一致组 ≥40 人且 ≥10 个 O1 事件才报告标准化风险（逐组判断）
L_GROUPS <- c("一致未标记", "一致标记", "只在参照规则下标记", "只在比较规则下标记")   # §6 Groups；参照组 = 一致未标记
l_group <- function(ref, comp) factor(fifelse(!ref & !comp, L_GROUPS[1], fifelse(ref & comp, L_GROUPS[2], fifelse(ref, L_GROUPS[3], L_GROUPS[4]))), levels = L_GROUPS)
q3 <- function(x) { x <- x[!is.na(x)]; if (!length(x)) return("—"); q <- quantile(x, c(.5, .25, .75), names = FALSE); sprintf("%.1f (%.1f–%.1f)", q[1], q[2], q[3]) }
# 描述项（§6 Report for each group）：D 为每台一行：grp、ref_H、comp_H、ref_H55、ref_min_map、ref_n_ep、ref_longest、dur、art、comp_U、O1（MOVER 另有 O2–O4）
l_describe <- function(D, mover = TRUE) {
  D[, .(n = .N, `<65 分钟（参照规则）` = q3(ref_H), `<65 分钟（比较规则）` = q3(comp_H), `<55 分钟（参照规则）` = q3(ref_H55), `最低一分钟 MAP（参照规则）` = q3(ref_min_map),
        `发作次数（参照规则）` = q3(ref_n_ep), `最长发作（分钟，参照规则）` = q3(ref_longest), `病例时长（分钟）` = q3(dur), `动脉线病例比例` = sprintf("%.3f", mean(art)),
        `未覆盖分钟 U（比较规则）` = q3(comp_U), `O1 风险` = sprintf("%d / %d", sum(O1 == 1, na.rm = TRUE), sum(!is.na(O1))),
        `O2 事件` = if (mover) sum(O2 == 1, na.rm = TRUE) else NA_integer_, `O3 事件` = if (mover) sum(O3 == 1, na.rm = TRUE) else NA_integer_,
        `O4 事件` = if (mover) sum(O4 == 1, na.rm = TRUE) else NA_integer_), keyby = grp] }
# 拟合 O1 ~ 组（或标记）+ 协变量；logistic 失败（分离）或有零事件组 → Firth；返回预测函数
l_fit <- function(G, Xc, y) {
  X <- cbind(G, Xc); zero <- any(colSums(G[y == 1, , drop = FALSE]) == 0)
  if (!zero) { f <- fit_logit(cbind(1, X), y, seq_len(ncol(G)) + 1); if (f$ok) return(list(ok = TRUE, method = "logistic", beta = f$coef, firth = FALSE)) }
  D <- as.data.frame(X); names(D) <- sprintf("v%02d", seq_len(ncol(X))); D$y__ <- y
  g <- tryCatch(suppressWarnings(logistf(y__ ~ ., data = D, pl = FALSE)), error = function(e) NULL)
  if (is.null(g)) return(list(ok = FALSE, method = "Firth")); ct <- g$control; cv <- unname(g$conv)
  if (!(all(is.finite(cv)) && cv[1] <= ct$lconv && cv[2] <= ct$gconv && cv[3] <= ct$xconv && unname(g$iter[1]) < ct$maxit)) return(list(ok = FALSE, method = "Firth"))
  list(ok = TRUE, method = "Firth", beta = unname(coef(g)), firth = TRUE) }
# g 计算：全队列每人依次设为第 k 组，平均预测风险
gstd <- function(beta, G, Xc) { lv <- ncol(G); sapply(0:lv, function(k) { Gk <- matrix(0, nrow(G), lv); if (k > 0) Gk[, k] <- 1; mean(plogis(cbind(1, Gk, Xc) %*% beta)) }) }
# 调整风险（§6 Adjusted risk）：标准化风险（四组）与 bootstrap 2,000 次百分位 CI；不一致组按「≥40 人且 ≥10 个事件」逐组判断；零事件的组只作描述
l_adjusted <- function(grp, Xc, y, B = NBOOT, seed = SEED_BOOT) {
  ok <- !is.na(y); grp <- droplevels(grp[ok]); Xc <- Xc[ok, , drop = FALSE]; y <- y[ok]
  lv <- levels(grp); G <- sapply(lv[-1], function(l) as.numeric(grp == l)); G <- matrix(G, ncol = length(lv) - 1, dimnames = list(NULL, lv[-1]))
  n_g <- as.integer(table(grp)); e_g <- as.integer(tapply(y, grp, sum))
  f <- l_fit(G, Xc, y); if (!f$ok) return(data.table(组 = lv, n = n_g, 事件 = e_g, 方法 = f$method, 标准化风险 = NA_real_, lo = NA_real_, hi = NA_real_, 报告 = "模型失败"))
  est <- gstd(f$beta, G, Xc)
  set.seed(seed); bs <- t(vapply(seq_len(B), function(b) { i <- sample.int(length(y), length(y), TRUE); fb <- l_fit(G[i, , drop = FALSE], Xc[i, , drop = FALSE], y[i])
    if (fb$ok && length(fb$beta) == length(f$beta) && all(is.finite(fb$beta))) gstd(fb$beta, G, Xc) else rep(NA_real_, length(lv)) }, numeric(length(lv))))
  rep_ok <- ifelse(lv %in% L_GROUPS[3:4], n_g >= L_MIN_N & e_g >= L_MIN_EV, TRUE) & e_g > 0
  data.table(组 = lv, n = n_g, 事件 = e_g, 方法 = f$method, 标准化风险 = ifelse(rep_ok, est, NA_real_),
             lo = ifelse(rep_ok, apply(bs, 2, quantile, .025, na.rm = TRUE), NA_real_), hi = ifelse(rep_ok, apply(bs, 2, quantile, .975, na.rm = TRUE), NA_real_),
             报告 = ifelse(rep_ok, "报告", ifelse(e_g == 0, "零事件，只作描述", "不足 40 人或不足 10 个事件，只作描述")), bootstrap_failed = sum(is.na(bs[, 1]))) }
# 标记的 OR（§6 Association of each rule's flag）：每种规则一个（核心协变量集，不放分钟项）；两个 OR 之比，配对 bootstrap 2,000 次
l_flag_or <- function(fr, fc, Xc, y, B = NBOOT, seed = SEED_BOOT) {
  ok <- !is.na(y); fr <- fr[ok]; fc <- fc[ok]; Xc <- Xc[ok, , drop = FALSE]; y <- y[ok]
  b1 <- function(flag, i) { r <- l_fit(matrix(as.numeric(flag[i]), ncol = 1), Xc[i, , drop = FALSE], y[i]); if (r$ok) r$beta[2] else NA_real_ }
  all_i <- seq_along(y); br <- b1(fr, all_i); bc <- b1(fc, all_i)
  set.seed(seed); bs <- t(vapply(seq_len(B), function(b) { i <- sample.int(length(y), length(y), TRUE); c(b1(fr, i), b1(fc, i)) }, numeric(2)))
  rat <- bs[, 2] - bs[, 1]
  data.table(OR_参照 = exp(br), OR_参照_lo = exp(quantile(bs[, 1], .025, na.rm = TRUE)), OR_参照_hi = exp(quantile(bs[, 1], .975, na.rm = TRUE)),
             OR_比较 = exp(bc), OR_比较_lo = exp(quantile(bs[, 2], .025, na.rm = TRUE)), OR_比较_hi = exp(quantile(bs[, 2], .975, na.rm = TRUE)),
             OR_比 = exp(bc - br), OR_比_lo = exp(quantile(rat, .025, na.rm = TRUE)), OR_比_hi = exp(quantile(rat, .975, na.rm = TRUE)), bootstrap_failed = sum(is.na(rat))) }

# ---------- 一个人群的全部计算（§6）：驱动脚本 R/U28_l.R 准备好 M（m_population 的 cases）、Y（LOG_ID、O1 [、O2–O4]）与 X（协变量，行名为 LOG_ID）后调用 ----------
# 主要对比：参照 = 引擎 >15，比较 = 规格 >15（规格时间窗有定义者）；次要对比：参照 = 规格全分辨率，比较 = 五分钟中位数起点 0（动脉线病例）
# 描述项的最低 MAP、发作、<55 分钟按参照规则；U 按比较规则；病例时长 = 引擎时间窗长度；调整模型只用 X 中有的病例（VitalDB：完整病例）
l_population <- function(M, Y, X, mover, B, seed) {
  D <- merge(M, Y, by = "LOG_ID")
  one <- function(Dx, ref, comp) {
    Dx <- copy(Dx); Dx[, grp := l_group(get(paste0(ref, "_gt")), get(paste0(comp, "_gt")))]
    Dx[, `:=`(ref_H = get(paste0(ref, "_H")), comp_H = get(paste0(comp, "_H")), ref_H55 = get(paste0(ref, "_H55")), ref_min_map = get(paste0(ref, "_min_map")),
              ref_n_ep = get(paste0(ref, "_n_ep")), ref_longest = get(paste0(ref, "_longest")), dur = eng_dur, comp_U = get(paste0(comp, "_U")))]
    cc <- Dx[LOG_ID %in% rownames(X)]; Xs <- X[cc$LOG_ID, , drop = FALSE]
    list(describe = l_describe(Dx, mover), adjusted = l_adjusted(cc$grp, Xs, cc$O1, B, seed), flag_or = l_flag_or(cc[[paste0(ref, "_gt")]], cc[[paste0(comp, "_gt")]], Xs, cc$O1, B, seed + 1L)) }
  p <- one(D[spec_defined == TRUE], "eng", "spec"); s <- one(D[art == TRUE & spec_defined == TRUE], "spec", "d3_0")
  list(primary_describe = p$describe, primary_adjusted = p$adjusted, primary_flag_or = p$flag_or,
       secondary_describe = s$describe, secondary_adjusted = s$adjusted, secondary_flag_or = s$flag_or) }
