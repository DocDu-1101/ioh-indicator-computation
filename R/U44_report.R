# ============================================================
# U44b：指标与报告（方案第 7 稿第 4、5 节；呈现约定第 2–4 节；U44b 指令第 4 节）。由 R/U44_run.R 调用；合成数据的冒烟测试见 tests/smoke_U44_report.R
#   只写数字和程序事实，不写判读。函数：u44_metrics_pop（一个队列的全部指标）、u44_fb（相邻相同值的描述）、u44_build（报告正文；mask = TRUE 时计数 1–10 显示为 <11）
# ============================================================
POPS <- c("C", "R0", "VDB"); LAB <- c(C = "确认队列", R0 = "发现队列", VDB = "VitalDB")

# ---------- 4 指标（方案第 4、5 节；呈现约定第 2–4 节）。只写数字，不写判读 ----------
UNITS <- list(S0 = c("S0", "", "S0 不遮挡"), S1_3 = c("S1", "^k3_", "S1 定时取点：每 3 分钟"), S1_5 = c("S1", "^k5_", "S1 定时取点：每 5 分钟"),
  S2 = c("S2", "", "**S2 移植真实袖带时间模式（主要场景）**"), S2s = c("S2s", "", "S2 平移（敏感性分析）"), S2b = c("S2b", "", "S2b 随血压改变的取点"),
  S2c = c("S2c", "", "S2c S2b 的读数数目匹配对照"), S3_5 = c("S3", "^G5_", "S3 一段连续中断：G = 5"), S3_10 = c("S3", "^G10_", "S3 一段连续中断：G = 10"), S3_20 = c("S3", "^G20_", "S3 一段连续中断：G = 20"))
ures <- function(PL, u) { s <- UNITS[[u]]; r <- PL$RS[[s[1]]]; o <- PL$OW[[s[1]]]; if (nzchar(s[2])) { r <- r[grepl(s[2], draw)]; o <- o[grepl(s[2], draw)] }; list(res = r, own = o) }
cmeans <- function(res, own, ref, bound = "gt_bound") { cm <- u44_case_means(res, ref, bound); cm <- merge(cm, own[, .(n_read = mean(n_own)), by = LOG_ID], by = "LOG_ID", all.x = TRUE); setorder(cm, carry, LOG_ID); cm }
srow <- function(x, Wc, sel = rep(TRUE, nrow(x))) { f <- as.numeric(x$ref_cls == "flag" & sel); g <- as.numeric(x$ref_cls == "noflag" & sel); a <- as.numeric(sel); ind <- u44_rstat(Wc, x$p_indet * a, a)
  list(n = sum(a), n_flag = sum(f), n_noflag = sum(g), primary = u44_rstat(Wc, x$p_noflag * f, f), false_flag = u44_rstat(Wc, x$p_flag * g, g), indet = ind,
       decided = c(est = 1 - ind[["est"]], lo = 1 - ind[["hi"]], hi = 1 - ind[["lo"]]), err_dec = u44_rstat(Wc, x$p_err * a, (1 - x$p_indet) * a), err_all = u44_rstat(Wc, x$p_err * a, a),
       noncov = u44_rstat(Wc, (1 - x$p_cov) * a, a), dH = quantile(x$d_H[sel], c(.5, .25, .75), type = 7, names = FALSE), adH = quantile(x$abs_dH[sel], c(.5, .25, .75), type = 7, names = FALSE),
       carried = mean(x$carried[sel]), n_read = mean(x$n_read[sel])) }
m3row <- function(x5, x15, Wc, sel = rep(TRUE, nrow(x5))) { stopifnot(identical(x5$LOG_ID, x15$LOG_ID)); a <- as.numeric(sel); f <- as.numeric(x5$ref_cls == "flag" & sel); g <- as.numeric(x5$ref_cls == "noflag" & sel)
  list(d_indet = u44_rstat(Wc, (x15$p_indet - x5$p_indet) * a, a), d_nf = u44_rstat(Wc, (x15$p_noflag - x5$p_noflag) * f, f), d_ff = u44_rstat(Wc, (x15$p_flag - x5$p_flag) * g, g),
       d_err = c(est = u44_err_decided(x15[sel == TRUE]) - u44_err_decided(x5[sel == TRUE]))) }
# 一个队列的全部指标。co：研究队列的读入结果（R/U44_run.R 第 1 节）；PL：u44_pipeline 的结果；D：参考病例与供体；R；PBC：面板 B 的重现核对；HASH：遮挡表与结果文件的 SHA-256
#   desc_rule = FALSE 只用于合成数据的冒烟测试（病例少时也走报区间的分支）
u44_metrics_pop <- function(pop, co, PL, D, R, PBC, HASH, desc_rule = TRUE) { p_ <- pop; REF <- D$REF; ids <- REF$LOG_ID
  pid <- co$per[match(ids, LOG_ID)]$pid; stopifnot(!anyNA(pid))
  desc_only <- desc_rule && (nrow(REF) < 100 || sum(REF$Href > 15) < 30)                               # 方案第 2 节：只作描述，不报区间
  set.seed(U44$SEED_BOOT); Mb <- u44_boot_counts(pid); Wc <- Mb[, match(pid, colnames(Mb)), drop = FALSE]   # 每个队列设一次种子：先合格病例的患者，再再加权人群的患者
  cand <- D$CAND[, .(n_ok = n_ok[1], zero = zero[1]), by = LOG_ID][match(ids, LOG_ID)]
  U <- list(); CM <- list()
  for (u in names(UNITS)) { z <- ures(PL, u); cm <- cmeans(z$res, z$own, REF); CM[[u]] <- cm
    U[[u]] <- lapply(setNames(U44$CARRIES, U44$CARRIES), function(cr) { x <- cm[carry == cr]; stopifnot(identical(x$LOG_ID, ids)); c(srow(x, Wc), mcse = u44_mcse(z$res, REF, cr)) })
    U[[u]]$m3 <- m3row(cm[carry == 5], cm[carry == 15], Wc); U[[u]]$trans <- u44_transition(cm[carry %in% c(5, 15)]) }
  # ≥15 敏感性分析（方案第 2 节）：参考与遮挡后都用 ≥15 的规则；只报 S2 的主要指标、M3 与转移表
  REF2 <- copy(REF)[, ref_cls := fifelse(Href >= 15, "flag", "noflag")]; z2 <- ures(PL, "S2"); cm2 <- cmeans(z2$res, z2$own, REF2, "ge_bound")
  GE <- list(s5 = c(srow(cm2[carry == 5], Wc), mcse = u44_mcse(z2$res, REF2, 5, "ge_bound")), s15 = srow(cm2[carry == 15], Wc), m3 = m3row(cm2[carry == 5], cm2[carry == 15], Wc), trans = u44_transition(cm2[carry %in% c(5, 15)]))
  # 供体候选 ≥50 的敏感性分析（方案第 3 节）：S2 的主要指标与 M3，去掉候选 <50 的病例
  s50 <- cand$n_ok >= 50; cS2 <- CM$S2
  C50 <- list(n = sum(s50), n_flag = sum(s50 & REF$Href > 15), s5 = srow(cS2[carry == 5], Wc, s50), m3 = m3row(cS2[carry == 5], cS2[carry == 15], Wc, s50),
              mcse = u44_mcse(z2$res[LOG_ID %in% ids[s50]], REF[s50], 5))
  # 再加权（方案第 2 节；附录 12）：模型人群 = 规格时间窗内至少有 2 个动脉点（监测期有定义）的动脉线病例
  dI <- merge(co$ref_all[n_pts >= 2, .(LOG_ID, len, eligible)], co$win_art[, .(LOG_ID, dur = (we - ws) / 60)], by = "LOG_ID")
  dI <- merge(dI, co$PB[carry == 5, .(LOG_ID, cls_full = gt_bound, h_full = H)], by = "LOG_ID"); setorder(dI, LOG_ID); stopifnot(all(ids %in% dI[eligible == TRUE]$LOG_ID))
  pidI <- co$per[match(dI$LOG_ID, LOG_ID)]$pid; stopifnot(!anyNA(pidI)); Ma <- u44_boot_counts(pidI)
  e5 <- cS2[carry == 5]; e15 <- cS2[carry == 15]; fI <- u44_ipw2(dI); jE <- match(ids, dI$LOG_ID); fl1 <- as.numeric(REF$ref_cls == "flag")
  wstat <- function(w) c(primary = sum(w * e5$p_noflag * fl1) / sum(w * fl1), d_indet = sum(w * (e15$p_indet - e5$p_indet)) / sum(w), d_nf = sum(w * fl1 * (e15$p_noflag - e5$p_noflag)) / sum(w * fl1))
  w0 <- fI$w[jE]; est <- wstat(w0); nd <- 0L; nc <- 0L
  bt <- vapply(seq_len(U44$B), function(b) { wt <- Ma[b, match(pidI, colnames(Ma))]; f <- u44_ipw2(dI, wt); nd <<- nd + !f$distinct; nc <<- nc + !f$converged; wstat(f$w[jE] * wt[jE]) }, est)
  IPW <- list(est = est, lo = apply(bt, 1, quantile, .025, type = 7, na.rm = TRUE), hi = apply(bt, 1, quantile, .975, type = 7, na.rm = TRUE), wmin = min(w0), wmax = max(w0), ess = sum(w0)^2 / sum(w0^2),
              n_el = sum(dI$eligible), n_in = sum(!dI$eligible), n_excl = length(co$art) - nrow(dI), knots = fI$knots, distinct = fI$distinct, converged = fI$converged, b_nd = nd, b_nc = nc)
  # 分层（方案第 4 节）：|Href − 15|（按病例，含区间）；遮挡后的最长空档（S2，按抽样，只作描述）
  dg <- cut(abs(REF$Href - 15), c(-Inf, 5, 15, Inf), labels = c("≤5", ">5 且 ≤15", ">15"))
  DST <- rbindlist(lapply(levels(dg), function(g) rbindlist(lapply(c(5, 15), function(cr) { s <- srow(cS2[carry == cr], Wc, dg == g)
    data.table(g = g, carry = cr, n = s$n, n_flag = s$n_flag, n_noflag = s$n_noflag, primary = list(s$primary), false_flag = list(s$false_flag), indet = list(s$indet)) }))))
  xr <- merge(merge(PL$RS$S2[carry %in% c(5, 15)], PL$OW$S2[, .(LOG_ID, draw, maxgap)], by = c("LOG_ID", "draw")), REF[, .(LOG_ID, ref_cls)], by = "LOG_ID")
  xr[, g := factor(fifelse(maxgap <= 5, "≤5", fifelse(maxgap <= 10, ">5 且 ≤10", ">10")), levels = c("≤5", ">5 且 ≤10", ">10"))]
  GAP <- xr[, .(n_draw = .N, n_case = uniqueN(LOG_ID), n_fd = sum(ref_cls == "flag"), nf_in_flag = mean(gt_bound[ref_cls == "flag"] == "noflag"), n_nd = sum(ref_cls == "noflag"),
                fl_in_noflag = mean(gt_bound[ref_cls == "noflag"] == "flag"), indet = mean(gt_bound == "indet"),
                err_dec = sum((gt_bound == "flag" & ref_cls == "noflag") | (gt_bound == "noflag" & ref_cls == "flag")) / sum(gt_bound != "indet")), keyby = .(carry, g)]
  # S4（方案第 3 节）
  s4 <- merge(REF[Href > 15, .(LOG_ID)], PL$S4, by = "LOG_ID", all.x = TRUE); nfl <- as.numeric(ids %in% s4[is.na(Gmin)]$LOG_ID); f4 <- as.numeric(REF$Href > 15)
  S4 <- list(n = nrow(s4), n_flip = sum(!is.na(s4$Gmin)), noflip = u44_rstat(Wc, nfl, f4), q = if (any(!is.na(s4$Gmin))) quantile(s4$Gmin, c(0, .25, .5, .75, 1), type = 7, na.rm = TRUE, names = FALSE) else rep(NA_real_, 5),
             tab = s4[!is.na(Gmin), .(n = .N), keyby = Gmin])
  # 程序检查（第 2 节）
  CHK <- u44_checks(PL, REF)
  pr <- merge(PL$OW$S2b[, .(LOG_ID, draw, n1 = n_own)], PL$OW$S2c[, .(LOG_ID, draw, n2 = n_own)], by = c("LOG_ID", "draw"), all = TRUE)
  pr <- merge(pr, PL$MK$S2b[, .(n0 = .N), by = .(LOG_ID, draw = as.character(draw))], by = c("LOG_ID", "draw"), all = TRUE)
  dl <- merge(merge(PL$MK$S2, D$CAND[, .(LOG_ID, DID, wlen)], by = c("LOG_ID", "DID")), D$NEED, by = "LOG_ID")
  za <- u44_zero_affected(PL$MK$S2, REF, D$SWS, D$CAND)
  PBm <- u44_monotone(co$PB, id = "LOG_ID")
  PRG <- list(CHK = CHK, pairs = nrow(pr), pair_same = all(!is.na(pr$n1) & !is.na(pr$n2) & pr$n1 == pr$n2 & pr$n0 == pr$n1), stops = sum(PL$STOPS$stopped), n_s2b = nrow(PL$STOPS),
    unk_S2 = sum(PL$OW$S2$n_own == 0), unk_S2s = sum(PL$OW$S2s$n_own == 0), n_S2 = nrow(PL$OW$S2), c20 = sum(cand$n_ok < 20), c50 = sum(cand$n_ok < 50), c200 = sum(cand$n_ok < 200), c0 = sum(cand$zero),
    cmin = min(cand$n_ok), dok = nrow(dl) == nrow(PL$MK$S2) && all(dl$delta >= 0 & dl$delta <= pmax(floor(dl$wlen - dl$need), 0)), dmin = min(PL$MK$S2$delta), dmax = max(PL$MK$S2$delta),
    za_n = uniqueN(za$LOG_ID), za_min = if (nrow(za)) sum(za$affected) else 0, pbm = PBm[, .(n_case = uniqueN(LOG_ID), dec_H = uniqueN(LOG_ID[dec_H]), inc_HU = uniqueN(LOG_ID[inc_HU]), flip = uniqueN(LOG_ID[flip]), back = uniqueN(LOG_ID[back]))])
  # 人群（第 1 节）
  ra <- co$ref_all; nospec <- setdiff(co$art, co$win_art$LOG_ID); nopts <- setdiff(co$win_art$LOG_ID, ra$LOG_ID)
  POPd <- list(n_case = co$n_case, n_spec = co$PB[carry == 5, .N], n_art = length(co$art), nospec = length(nospec), nopts = length(nopts), one = ra[n_pts < 2, .N],
    gap = ra[n_pts >= 2 & !((we - ws - cov) < U44$TOL), .N], short = ra[n_pts >= 2 & (we - ws - cov) < U44$TOL & len < U44$MIN_LEN, .N], el = nrow(REF), n_flag = sum(REF$Href > 15),
    n_ge = sum(REF$Href >= 15), n_1020 = sum(REF$Href >= 10 & REF$Href <= 20), n_pat = uniqueN(pid), n_pat_flag = uniqueN(pid[REF$Href > 15]), R = R)
  cmp <- merge(co$win_art[, .(LOG_ID, dur = (we - ws) / 60)], ra[, .(LOG_ID, len, eligible)], by = "LOG_ID", all.x = TRUE)
  cmp <- merge(merge(cmp, co$PB[carry == 5, .(LOG_ID, cls_full = gt_bound, h_full = H)], by = "LOG_ID", all.x = TRUE), co$gap, by = "LOG_ID", all.x = TRUE); cmp[is.na(eligible), eligible := FALSE]
  list(U = U, GE = GE, C50 = C50, IPW = IPW, DST = DST, GAP = GAP, S4 = S4, PRG = PRG, POPd = POPd, CMP = cmp, PB = co$PB, PBT = u44_trans_summary(u44_panelB_trans(co$PB)),
                     PBC = PBC[pop == p_], desc_only = desc_only, HASH = HASH[pop == p_ & startsWith(file, "mask_")])
}

# 描述（方案第 3、4 节）：MOVER 供体袖带点相邻相同值的比例（算法同 U43 中 VitalDB：同一病例按时间排序，相邻两点数值相同；阶段按前一个点的位置）
u44_fb <- function(DPTS, DWIN) {
EQ <- merge(DPTS, DWIN, by = "DID"); setorder(EQ, DID, t); EQ[, same := shift(map, type = "lead") == map, by = DID]; EQ <- EQ[!is.na(same)]
EQ[, ph := fifelse(pmax(t, ws) < ws + 900, "前 15 分钟", fifelse(pmax(t, ws) >= we - 900, "后 15 分钟", "中间"))]
FB <- rbind(EQ[, .(ph = "全部", n = .N, same = mean(same))], EQ[, .(n = .N, same = mean(same)), keyby = ph][match(c("前 15 分钟", "中间", "后 15 分钟"), ph)]); FB
}

# ---------- 5 报告（第 4 节的结构；第 13 节「运行记录」由 R/U44_finalize.R 加上） ----------
u44_build <- function(MET, FB, mask) {
  cn <- function(v) { v <- round(v); if (is.na(v)) "—" else if (mask && v >= 1 && v <= 10) "<11" else format(v, big.mark = ",", trim = TRUE) }; cv <- function(v) vapply(v, cn, "")
  p1 <- function(x) if (is.na(x)) "—" else sprintf("%.1f%%", 100 * x); p2 <- function(x) if (is.na(x)) "—" else sprintf("%.2f%%", 100 * x)
  deg <- function(v) abs(v[["hi"]] - v[["lo"]]) < 1e-12                               # 重抽样区间退化为一点（例如 [0, 0]）：不作为区间报告（呈现约定第 2 节第 3 条），标 —†
  ci <- function(v, d = 2, desc = FALSE) { if (!is.finite(v[["est"]])) return("—"); f <- paste0("%.", d, "f"); e <- sprintf(paste0(f, "%%"), 100 * v[["est"]])
    if (desc || !is.finite(v[["lo"]])) e else if (deg(v)) paste0(e, "（—†）") else sprintf(paste0(f, "%%（", f, "–", f, "）"), 100 * v[["est"]], 100 * v[["lo"]], 100 * v[["hi"]]) }
  pp <- function(v, desc = FALSE) { if (!is.finite(v[["est"]])) return("—"); e <- sprintf("%+.2f", 100 * v[["est"]])
    if (desc || !is.finite(v[["lo"]])) e else if (deg(v)) paste0(e, "（—†）") else sprintf("%+.2f（%+.2f 至 %+.2f）", 100 * v[["est"]], 100 * v[["lo"]], 100 * v[["hi"]]) }
  mq <- function(q, d = 1) sprintf(paste0("%.", d, "f（%.", d, "f–%.", d, "f）"), q[1], q[2], q[3]); yn <- function(b) if (isTRUE(b)) "是" else "**否**"
  md <- function(x) { x <- x[!is.na(x)]; if (!length(x)) "—" else mq(quantile(x, c(.5, .25, .75), type = 7, names = FALSE)) }
  L <- c("方案第 7 稿（`protocol/U44_plan.md`，tag `u44-plan-r1`）；呈现约定（`protocol/U44_presentation_commitment.md`，tag `u44-present-r1`）；U44b 指令第 4 节与 `U44b_补充_20261101.md`。代码 `R/U44_run.R`、`R/U44_report.R`、`R/U44_lib.R`。只用暴露数据。",
    "每个队列分别报告，不合并；场景按方案的顺序排列。只报告估计值、95% 区间（按患者整群重抽样 2,000 次，百分位）与蒙特卡洛标准误（MCSE），不报告 P 值。比例先在每个病例的全部抽样内平均，再在病例之间平均。",
    "「分类」指冻结代码中 >15 的三态规则：标记（H > 15）、明确未标记（H + U ≤ 15）、不可判定；≥15 只在第 10 节的敏感性分析中使用。H 至 H + U 是规则条件下的可能范围，不是置信区间。",
    "† 全部 2,000 次重抽样的值相同（例如没有观察到这类事件时为 [0, 0]）：按呈现约定第 2 节第 3 条不作为区间报告，照实给出估计值与分母。", "")
  # 1 人群
  L <- c(L, "## 1. 人群", "", "| | 确认队列 | 发现队列 | VitalDB |", "|---|---|---|---|")
  pr <- function(lab, f) sprintf("| %s | %s |", lab, paste(vapply(POPS, function(p) f(MET[[p]]$POPd), ""), collapse = " | "))
  L <- c(L, pr("病例", function(d) cn(d$n_case)), pr("规格时间窗有定义", function(d) cn(d$n_spec)), pr("动脉线病例", function(d) cn(d$n_art)),
    pr("　不合格：规格时间窗无定义", function(d) cn(d$nospec)), pr("　不合格：规格时间窗内没有动脉点", function(d) cn(d$nopts)), pr("　不合格：只有 1 个动脉点", function(d) cn(d$one)),
    pr("　不合格：R1 有空档（U_R1 > 0）", function(d) cn(d$gap)), pr("　不合格：完全覆盖但监测期 <60 分钟", function(d) cn(d$short)),
    pr("**合格参考病例**（完全覆盖、监测期 ≥60 分钟）", function(d) cn(d$el)), pr("　独立患者", function(d) cn(d$n_pat)), pr("　参考标记（Href > 15）", function(d) cn(d$n_flag)),
    pr("　参考标记的患者", function(d) cn(d$n_pat_flag)), pr("　Href ≥ 15（敏感性分析）", function(d) cn(d$n_ge)), pr("　Href 在 10–20 分钟", function(d) cn(d$n_1020)), pr("R（每例的遮挡次数）", function(d) as.character(d$R)), "",
    "**合格与不合格的动脉线病例**（规格时间窗有定义的动脉线病例；中位数（四分位间距）；全分辨率规格分类与低于 65 的分钟数取登记的规格组合，即全分辨率、5 分钟上限）：", "",
    "| 队列 | 组 | 病例 | 监测期，分钟 | 病例时长（规格时间窗），分钟 | 全分辨率规格分类：标记 / 明确未标记 / 不可判定 | 低于 65 的分钟数 | 动脉读数的最长间隔，分钟 |", "|---|---|---|---|---|---|---|---|")
  for (p in POPS) for (e in c(TRUE, FALSE)) { x <- MET[[p]]$CMP[eligible == e]
    L <- c(L, sprintf("| %s | %s | %s | %s | %s | %s / %s / %s | %s | %s |", LAB[[p]], if (e) "合格" else "不合格", cn(nrow(x)), md(x$len), md(x$dur), cn(sum(x$cls_full == "flag", na.rm = TRUE)),
      cn(sum(x$cls_full == "noflag", na.rm = TRUE)), cn(sum(x$cls_full == "indet", na.rm = TRUE)), md(x$h_full), md(x$maxgap_art))) }
  L <- c(L, "", "不合格病例中没有监测期（动脉点少于 2 个）的，监测期与最长间隔不计入中位数。", "")
  # 2 程序检查
  L <- c(L, "## 2. 程序检查", "", "全部通过（任何一项未通过时，按方案第 8 节停下，不会生成本报告）。", "",
    "| 队列 | 场景 | 病例 | 抽样 | 1 分钟上限下每个抽样都覆盖 Href | S0：2–15 分钟上限下逐例 H = Href、U = 0 | 沿用上限的单调性（每个抽样，1 < 2 < 3 < 5 < 10 < 15） |", "|---|---|---|---|---|---|---|")
  for (p in POPS) { C <- MET[[p]]$PRG$CHK
    L <- c(L, sprintf("| %s | %s | %s | %s | %s | %s | %s |", LAB[[p]], C$scen, cv(C$n_case), cv(C$n_draw), ifelse(C$n_noncov1 == 0, "是", "**否**"), ifelse(is.na(C$s0_bad), "—", ifelse(C$s0_bad == 0, "是", "**否**")),
      ifelse(C$n_mono == 0, "是（违反 0 个）", sprintf("**否（%d 个）**", C$n_mono)))) }
  L <- c(L, "", "- **单调性**（`U44b_补充_20261101.md` 第 3 条）：同一个抽样，相邻的上限之间 H 不减少、H + U 不增加，「标记」与「明确未标记」不变成别的分类（>15 与 ≥15 两种边界），不可判定只会变成确定判定。按构造必然成立，作为程序检查（呈现约定第 4 节）。",
    "- **末端点**（补充第 2 条）：「保留的读数」只计时刻在 [监测期起点, 监测期末端) 内的读数。现有代码在每个场景的展开中都已排除末端点，代码没有改动；读数数目与沿用分钟数都按这个口径（合成测例 21）。", "",
    "**面板 B 对已报告数字的重现**（停止条件；登记的模块 M 第 4 项「H／U 上下界」，规格组合即全分辨率、5 分钟上限，f_spec_15_full 即 15 分钟上限。对照 U42 更正后的版本 `output_safe/U42/J1/output_safe/U29_results_d3fix.md`（<11 的格子按 1–10 核对），并与精确数版 `manuscript/_supp_parts/U29_results_exact.md` 逐格核对；全分辨率的这些行不受 U42 更正影响，见 `output_safe/U42_old_vs_new.md`）：", "",
    "| 队列 | 规则 | 子集 | 边界 | 行（output_safe 版 / 精确数版） | 病例 | 标记 | 明确未标记 | 不可判定 | 重现 |", "|---|---|---|---|---|---|---|---|---|---|")
  for (p in POPS) { x <- MET[[p]]$PBC[order(carry, match(sub, c("全部", "动脉线", "其他")), bnd)]
    L <- c(L, sprintf("| %s | %s | %s | %s | 第 %d 行 / 第 %d 行 | %s | %s | %s | %s | %s |", LAB[[p]], x$rule, x$sub, x$bnd, x$line_s, x$line_e, cv(x$my_n), cv(x$my_flag), cv(x$my_noflag), cv(x$my_indet), ifelse(x$ok_s & x$ok_e, "是", "**否**"))) }
  L <- c(L, "", "15 分钟上限下，「全部」与「其他」两个子集在登记的输出中没有报告，所以只核对动脉线病例。", "",
    "| | 确认队列 | 发现队列 | VitalDB |", "|---|---|---|---|")
  pg <- function(lab, f) sprintf("| %s | %s |", lab, paste(vapply(POPS, function(p) f(MET[[p]]$PRG), ""), collapse = " | "))
  L <- c(L, pg("S2b 与配对的 S2c：对数；每对的读数数目相同，且等于 S2b 遮挡表的取点数", function(g) sprintf("%s；%s", cn(g$pairs), yn(g$pair_same))),
    pg("S2b「全体中也没有长于 c 的间隔、停止取点」的次数（S2b 抽样数）", function(g) sprintf("%s（%s）", cn(g$stops), cn(g$n_s2b))),
    pg("S2 中保留的读数全部落在监测期以外（全部未知）的抽样（S2 抽样数）", function(g) sprintf("%s（%s）", cn(g$unk_S2), cn(g$n_S2))),
    pg("S2 平移中全部未知的抽样", function(g) cn(g$unk_S2s)),
    pg("供体候选 <20 / <50 / <200 / 为 0 的参考病例", function(g) sprintf("%s / %s / %s / %s", cn(g$c20), cn(g$c50), cn(g$c200), cn(g$c0))), pg("供体候选数的最小值", function(g) cn(g$cmin)),
    pg("候选为 0 时超出供体时间窗、计为未知的分钟（合计）", function(g) if (g$za_n == 0) "（没有这样的病例）" else sprintf("%s 例，%.0f 分钟", cn(g$za_n), g$za_min)),
    pg("平移：0 ≤ δ ≤ ⌊供体窗长 − 所需长度⌋（不足时为 0）；δ 的范围，分钟", function(g) sprintf("%s；%d–%d", yn(g$dok), g$dmin, g$dmax)),
    pg("面板 B（不作停止条件）：沿用上限增加时违反单调性的病例（H 减少 / H + U 增加 / 确定判定之间翻转 / 确定判定变回不可判定）", function(g) if (!nrow(g$pbm) || g$pbm$n_case == 0) "0" else sprintf("%s（%s / %s / %s / %s）", cn(g$pbm$n_case), cn(g$pbm$dec_H), cn(g$pbm$inc_HU), cn(g$pbm$flip), cn(g$pbm$back))), "",
    "**遮挡表的 SHA-256**（`derived_local/U44/<运行>/<队列>/csv/`，含病例编号，不进 git；结果文件的 SHA-256 见同目录的 `hashes.txt`）：", "", "```")
  for (p in POPS) L <- c(L, sprintf("%s  %s/%s  rows=%d", MET[[p]]$HASH$sha256, p, MET[[p]]$HASH$file, MET[[p]]$HASH$rows))
  L <- c(L, "```", "")
  # 3 主要指标
  L <- c(L, "## 3. 主要指标", "", "S2、5 分钟上限，参考标记病例（Href > 15）中被判为「明确未标记」的比例（未加权，全部合格参考病例）。MCSE 为蒙特卡洛标准误（百分点），与患者重抽样的区间分别报告。", "",
    "| 队列 | 参考标记的患者 | 每例遮挡次数 R | 估计值（95% 区间） | MCSE，百分点 |", "|---|---|---|---|---|")
  for (p in POPS) { m <- MET[[p]]; s <- m$U$S2[["5"]]; L <- c(L, sprintf("| %s | %s | %d | %s | %.2f |", LAB[[p]], cn(m$POPd$n_pat_flag), m$POPd$R, ci(s$primary, 2, m$desc_only), 100 * s$mcse)) }
  L <- c(L, "")
  # 4 全部场景总表
  L <- c(L, "## 4. 全部场景总表", "", "分母固定：可判定、不可判定、不覆盖与错误率的分母为全部合格参考病例；「参考标记 → 明确未标记」的分母为参考标记病例，「参考未标记 → 标记」为参考未标记病例。「已判定者中的错误率」= Σ 各病例的错误比例 / Σ 各病例的已判定比例，与不可判定比例并列。", "")
  for (p in POPS) { m <- MET[[p]]
    L <- c(L, sprintf("### %s（合格 %s 例，参考标记 %s 例；R = %d）", LAB[[p]], cn(m$POPd$el), cn(m$POPd$n_flag), m$POPd$R), "",
      "| 场景 | 上限 | 可判定 | 不可判定 | 参考标记 → 明确未标记（MCSE） | 参考未标记 → 标记 | 已判定者中的错误率 | 不覆盖率 |", "|---|---|---|---|---|---|---|---|")
    for (u in names(UNITS)) for (cr in c("5", "15")) { s <- m$U[[u]][[cr]]
      L <- c(L, sprintf("| %s | %s 分钟 | %s | %s | %s（%.2f） | %s | %s | %s |", UNITS[[u]][3], cr, ci(s$decided, 1, m$desc_only), ci(s$indet, 1, m$desc_only), ci(s$primary, 2, m$desc_only), 100 * s$mcse,
        ci(s$false_flag, 2, m$desc_only), ci(s$err_dec, 2, m$desc_only), ci(s$noncov, 2, m$desc_only))) }
    L <- c(L, "", "| 场景 | 上限 | H − Href：中位数（四分位间距），分钟 | ∣H − Href∣：中位数（四分位间距） | 沿用分钟数（每例平均） | 保留的读数（每例平均） |", "|---|---|---|---|---|---|")
    for (u in names(UNITS)) for (cr in c("5", "15")) { s <- m$U[[u]][[cr]]
      L <- c(L, sprintf("| %s | %s 分钟 | %s | %s | %.1f | %.1f |", UNITS[[u]][3], cr, mq(s$dH, 2), mq(s$adH, 2), s$carried, s$n_read)) }
    L <- c(L, "", "H − Href 与沿用分钟数先在病例的抽样内平均，再取病例之间的中位数与四分位间距；保留的读数按 [监测期起点, 监测期末端) 计。", "",
      "**转移表**（参考分类 × 遮挡后三类；每行为该参考分类病例中的平均比例）：", "", "| 场景 | 上限 | 参考分类 | 病例 | 标记 | 明确未标记 | 不可判定 |", "|---|---|---|---|---|---|---|")
    for (u in names(UNITS)) { t <- m$U[[u]]$trans[order(carry, ref_cls)]
      L <- c(L, sprintf("| %s | %d 分钟 | %s | %s | %s | %s | %s |", UNITS[[u]][3], t$carry, ifelse(t$ref_cls == "flag", "标记", "未标记"), cv(t$n), vapply(t$flag, p2, ""), vapply(t$noflag, p2, ""), vapply(t$indet, p2, ""))) }
    L <- c(L, "") }
  # 5 M3
  L <- c(L, "## 5. M3：15 分钟减 5 分钟的配对差（同一批遮挡；百分点；同一次重抽样内计算）", "",
    "按构造，不可判定比例之差 ≤ 0，「明确未标记」与「标记」比例之差 ≥ 0（呈现约定第 4 节）；「已判定者中的错误率」没有这种单调的保证，只给点估计。", "",
    "| 队列 | 场景 | 不可判定比例之差（全部合格病例） | 参考标记病例中「明确未标记」比例之差 | 参考未标记病例中「标记」比例之差 | 已判定者中的错误率之差 |", "|---|---|---|---|---|---|")
  for (p in POPS) { m <- MET[[p]]; for (u in names(UNITS)) { s <- m$U[[u]]$m3
    L <- c(L, sprintf("| %s | %s | %s | %s | %s | %+.2f |", LAB[[p]], UNITS[[u]][3], pp(s$d_indet, m$desc_only), pp(s$d_nf, m$desc_only), pp(s$d_ff, m$desc_only), 100 * s$d_err[["est"]])) } }
  L <- c(L, "")
  # 6 面板 A
  L <- c(L, "## 6. 面板 A：S2 在六个沿用上限下（同一批遮挡，配对）", "",
    "错误的确定判定比例的分母固定为全部参考病例；已判定者中的错误率另列。**1 分钟上限下，错误的确定判定按构造必为 0**（第 3 节的覆盖性质）：这是程序检查，不是发现。面板 A 与面板 B 的人群和参照不同，不能拼成一条关系。", "",
    "| 队列 | 上限 | 可判定 | 错误的确定判定（分母：全部参考病例） | 已判定者中的错误率 | 参考标记 → 明确未标记 | 参考未标记 → 标记 | 不覆盖率 |", "|---|---|---|---|---|---|---|---|")
  for (p in POPS) { m <- MET[[p]]; for (cr in as.character(U44$CARRIES)) { s <- m$U$S2[[cr]]
    L <- c(L, sprintf("| %s | %s 分钟%s | %s | %s | %s | %s | %s | %s |", LAB[[p]], cr, if (cr == "1") "（程序检查）" else "", ci(s$decided, 1, m$desc_only), ci(s$err_all, 2, m$desc_only), ci(s$err_dec, 2, m$desc_only),
      ci(s$primary, 2, m$desc_only), ci(s$false_flag, 2, m$desc_only), ci(s$noncov, 2, m$desc_only))) } }
  L <- c(L, "")
  # 7 面板 B
  L <- c(L, "## 7. 面板 B：真实记录对沿用上限的敏感性（登记的规格组合，全部病例；没有参考值）", "",
    "以登记的 5 分钟上限为基准，逐例列出每个其他上限下的转移。相反方向的变化分开计数。这些计数说明有多少判定取决于沿用上限，不能说明新增的判定是否正确。", "")
  for (p in POPS) { m <- MET[[p]]; L <- c(L, sprintf("### %s", LAB[[p]]), "", "**各上限下的分类**（病例数）：", "", "| 子集 | 上限 | 病例 | 标记 | 明确未标记 | 不可判定 |", "|---|---|---|---|---|---|")
    for (a in c(TRUE, FALSE)) { x <- m$PB[art == a, .(n = .N, f = sum(gt_bound == "flag"), nf = sum(gt_bound == "noflag"), i = sum(gt_bound == "indet")), keyby = carry]
      L <- c(L, sprintf("| %s | %d 分钟 | %s | %s | %s | %s |", if (a) "动脉线病例" else "其他病例", x$carry, cv(x$n), cv(x$f), cv(x$nf), cv(x$i))) }
    L <- c(L, "", "**逐例转移**（以 5 分钟为基准）：", "", "| 子集 | 上限 | 病例 | 不可判定 → 标记 | 不可判定 → 明确未标记 | 标记 → 不可判定 | 明确未标记 → 不可判定 | 标记 → 明确未标记 | 明确未标记 → 标记 | 不变 |", "|---|---|---|---|---|---|---|---|---|---|")
    for (a in c(TRUE, FALSE)) { x <- m$PBT[art == a]
      L <- c(L, sprintf("| %s | %d 分钟 | %s | %s | %s | %s | %s | %s | %s | %s |", if (a) "动脉线病例" else "其他病例", x$carry, cv(x$n), cv(x$indet_to_flag), cv(x$indet_to_noflag), cv(x$flag_to_indet), cv(x$noflag_to_indet),
        cv(x$flag_to_noflag), cv(x$noflag_to_flag), cv(x$same))) }
    L <- c(L, "") }
  # 8 S4
  L <- c(L, "## 8. S4：受约束的最不利中断（参考标记病例；5 分钟上限）", "",
    "单段中断，G = 1–30 分钟，起点取 [监测期起点, 监测期末端 − G] 中的每一个整分钟；记录使分类变为「明确未标记」的最短 G。只针对这个搜索空间，不是发生率。", "",
    "| 队列 | 参考标记病例 | 30 分钟以内翻转 | 30 分钟以内都不翻转的比例 | 最短翻转中断 G：最小值、P25、中位数、P75、最大值（翻转的病例），分钟 |", "|---|---|---|---|---|")
  for (p in POPS) { s <- MET[[p]]$S4; L <- c(L, sprintf("| %s | %s | %s | %s | %s |", LAB[[p]], cn(s$n), cn(s$n_flip), ci(s$noflip, 1, MET[[p]]$desc_only), if (s$n_flip) paste(sprintf("%.0f", s$q), collapse = "、") else "—")) }
  L <- c(L, "", "**最短翻转中断的分布**（病例数）：", "", "| 队列 | G（分钟）：病例数 |", "|---|---|")
  for (p in POPS) { tb <- MET[[p]]$S4$tab; L <- c(L, sprintf("| %s | %s |", LAB[[p]], if (nrow(tb)) paste(sprintf("%d：%s", tb$Gmin, cv(tb$n)), collapse = "；") else "—")) }
  L <- c(L, "")
  # 9 S2、S2b、S2c
  L <- c(L, "## 9. S2、S2b、S2c 的并列", "", "S2b 与 S2 用同一个供体；S2c 与 S2b 的读数数目相同、在监测期内等间隔。S2c 控制的是取点数，它与 S2b 在取点的规则性、首末位置上仍有不同。", "",
    "| 队列 | 场景 | 保留的读数（每例平均） | 上限 | 参考标记 → 明确未标记 | 参考未标记 → 标记 | 不可判定 | 已判定者中的错误率 |", "|---|---|---|---|---|---|---|---|")
  for (p in POPS) { m <- MET[[p]]; for (u in c("S2", "S2b", "S2c")) for (cr in c("5", "15")) { s <- m$U[[u]][[cr]]
    L <- c(L, sprintf("| %s | %s | %.1f | %s 分钟 | %s | %s | %s | %s |", LAB[[p]], gsub("\\*", "", UNITS[[u]][3]), s$n_read, cr, ci(s$primary, 2, m$desc_only), ci(s$false_flag, 2, m$desc_only), ci(s$indet, 1, m$desc_only), ci(s$err_dec, 2, m$desc_only))) } }
  L <- c(L, "")
  # 10 敏感性分析
  L <- c(L, "## 10. 敏感性分析（S2）", "", "### 10.1 ≥15（参考与遮挡后都用冻结代码中的 ≥15 规则；R 仍按 Href > 15 确定）", "",
    "| 队列 | 参考为 ≥15 的病例 | 5 分钟：参考标记 → 明确未标记（MCSE） | 5 分钟：参考未标记 → 标记 | 5 分钟：不可判定 | M3：不可判定比例之差 | M3：「明确未标记」比例之差 |", "|---|---|---|---|---|---|---|")
  for (p in POPS) { m <- MET[[p]]; g <- m$GE
    L <- c(L, sprintf("| %s | %s | %s（%.2f） | %s | %s | %s | %s |", LAB[[p]], cn(g$s5$n_flag), ci(g$s5$primary, 2, m$desc_only), 100 * g$s5$mcse, ci(g$s5$false_flag, 2, m$desc_only), ci(g$s5$indet, 1, m$desc_only), pp(g$m3$d_indet, m$desc_only), pp(g$m3$d_nf, m$desc_only))) }
  L <- c(L, "", "转移表（≥15）：", "", "| 队列 | 上限 | 参考分类 | 病例 | 标记 | 明确未标记 | 不可判定 |", "|---|---|---|---|---|---|---|")
  for (p in POPS) { t <- MET[[p]]$GE$trans[order(carry, ref_cls)]
    L <- c(L, sprintf("| %s | %d 分钟 | %s | %s | %s | %s | %s |", LAB[[p]], t$carry, ifelse(t$ref_cls == "flag", "标记（≥15）", "未标记"), cv(t$n), vapply(t$flag, p2, ""), vapply(t$noflag, p2, ""), vapply(t$indet, p2, ""))) }
  L <- c(L, "", "### 10.2 S2 平移", "", "| 队列 | 5 分钟：参考标记 → 明确未标记（MCSE） | 5 分钟：参考未标记 → 标记 | 5 分钟：不可判定 | M3：不可判定比例之差 | M3：「明确未标记」比例之差 |", "|---|---|---|---|---|---|")
  for (p in POPS) { m <- MET[[p]]; s <- m$U$S2s[["5"]]
    L <- c(L, sprintf("| %s | %s（%.2f） | %s | %s | %s | %s |", LAB[[p]], ci(s$primary, 2, m$desc_only), 100 * s$mcse, ci(s$false_flag, 2, m$desc_only), ci(s$indet, 1, m$desc_only), pp(m$U$S2s$m3$d_indet, m$desc_only), pp(m$U$S2s$m3$d_nf, m$desc_only))) }
  L <- c(L, "", "### 10.3 只取供体候选 ≥50 个的参考病例（R 不变，抽样不重做，只去掉候选 <50 的病例）", "",
    "| 队列 | 保留的病例 | 其中参考标记 | 5 分钟：参考标记 → 明确未标记（MCSE） | M3：不可判定比例之差 | M3：「明确未标记」比例之差 |", "|---|---|---|---|---|---|")
  for (p in POPS) { m <- MET[[p]]; c5 <- m$C50
    L <- c(L, sprintf("| %s | %s | %s | %s（%.2f） | %s | %s |", LAB[[p]], cn(c5$n), cn(c5$n_flag), ci(c5$s5$primary, 2, m$desc_only), 100 * c5$mcse, pp(c5$m3$d_indet, m$desc_only), pp(c5$m3$d_nf, m$desc_only))) }
  L <- c(L, "", "### 10.4 再加权（1 / 合格概率；把合格病例加权到该队列的动脉线病例）", "",
    "logistic 回归：log 监测期、log 病例时长、全分辨率规格分类（三类）、全分辨率下低于 65 的分钟数（限制性立方样条，节点取第 10、50、90 百分位；节点不互异时改用 log(1 + 分钟数) 的线性项）。权重不截断。区间：每次重抽样中对模型人群按患者重抽，重新拟合、重新计算权重。模型人群为规格时间窗内至少有 2 个动脉点（监测期有定义）的动脉线病例。", "",
    "| 队列 | 模型人群：合格 / 不合格（不在模型中的动脉线病例） | 节点，分钟（互异） | 权重：最小值–最大值 | 有效样本量（合格病例数） | 加权：参考标记 → 明确未标记 | 加权 M3：不可判定比例之差 | 加权 M3：「明确未标记」比例之差 | 重抽样中节点不互异 / 未收敛的次数 |", "|---|---|---|---|---|---|---|---|---|")
  for (p in POPS) { m <- MET[[p]]; w <- m$IPW; v <- function(k) c(est = w$est[[k]], lo = w$lo[[k]], hi = w$hi[[k]])
    L <- c(L, sprintf("| %s | %s / %s（%s） | %s（%s） | %.2f–%.2f | %.1f（%s） | %s | %s | %s | %s / %s |", LAB[[p]], cn(w$n_el), cn(w$n_in), cn(w$n_excl), paste(sprintf("%.1f", w$knots), collapse = "、"), if (w$distinct) "是" else "否，改用线性项",
      w$wmin, w$wmax, w$ess, cn(w$n_el), ci(v("primary"), 2, m$desc_only), pp(v("d_indet"), m$desc_only), pp(v("d_nf"), m$desc_only), w$b_nd, w$b_nc)) }
  L <- c(L, "", "再加权只能校正这些变量上的差别，校正不了与空档本身有关的差别（方案第 2 节）。", "")
  # 11 分层
  L <- c(L, "## 11. 分层（S2）", "", "### 11.1 Href 与 15 的距离（按病例；含区间）", "",
    "| 队列 | ∣Href − 15∣，分钟 | 上限 | 参考标记 / 未标记病例 | 参考标记 → 明确未标记 | 参考未标记 → 标记 | 不可判定 |", "|---|---|---|---|---|---|---|")
  for (p in POPS) { m <- MET[[p]]; x <- m$DST; for (i in seq_len(nrow(x)))
    L <- c(L, sprintf("| %s | %s | %d 分钟 | %s / %s | %s | %s | %s |", LAB[[p]], x$g[i], x$carry[i], cn(x$n_flag[i]), cn(x$n_noflag[i]), ci(x$primary[[i]], 2, m$desc_only), ci(x$false_flag[[i]], 2, m$desc_only), ci(x$indet[[i]], 1, m$desc_only))) }
  L <- c(L, "", "### 11.2 遮挡后的最长空档（按抽样；只作描述，不报区间）", "",
    "S2 每个抽样中，监测期内相邻两个保留读数之间（含监测期起点到第一个、最后一个到末端）的最长时间。", "",
    "| 队列 | 最长空档，分钟 | 上限 | 抽样 | 病例 | 参考标记的抽样：被判为明确未标记 | 参考未标记的抽样：被判为标记 | 不可判定 | 已判定者中的错误率 |", "|---|---|---|---|---|---|---|---|---|")
  for (p in POPS) { x <- MET[[p]]$GAP
    L <- c(L, sprintf("| %s | %s | %d 分钟 | %s | %s | %s 中 %s | %s 中 %s | %s | %s |", LAB[[p]], x$g, x$carry, cv(x$n_draw), cv(x$n_case), cv(x$n_fd), vapply(x$nf_in_flag, p2, ""), cv(x$n_nd), vapply(x$fl_in_noflag, p2, ""), vapply(x$indet, p1, ""), vapply(x$err_dec, p2, ""))) }
  L <- c(L, "")
  # 12 描述
  L <- c(L, "## 12. 描述：MOVER 供体袖带点中相邻两个读数数值相同的比例", "",
    "算法同 U43 中 VitalDB：同一病例按时间排序，相邻两个袖带点（每分钟一个值）的数值相同；阶段按前一个点在规格时间窗中的位置。U43 中 VitalDB 非动脉线病例的这一比例为 0.0%（`output_safe/U43_feasibility.md`）。", "",
    "| 阶段 | 相邻点对 | 数值相同的比例 |", "|---|---|---|", sprintf("| %s | %s | %.1f%% |", FB$ph, cv(FB$n), 100 * FB$same), "")
  L }
