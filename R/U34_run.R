# ============================================================
# U34：「无法判定」病例距离改变分类还差多少分钟（A）；补充：无法判定与监测缺口、BP-02（B）。事后分析，只用暴露数据；计划 protocol/U34_plan.md，tag u34-plan-r1
#   运行：U34_OUT=derived_local/U34/run1 Rscript R/U34_run.R <R0|C|VDB>（两次独立运行 run1、run2，每个队列一个进程；完成标记 .done_<队列>_A / _B）
#   A：只读登记结果 M_<队列>_cases.csv（v3-real-r1）每台的 H、U 与状态，不重算暴露；无法判定 = 状态 indet（H ≤ 15 < H + U）；D = 15 − H
#      实现检查（不符即停止）：每个组合、子集的无法判定人数 = M_<队列>_item4.csv 对应行的「无法确定」
#   B：读数同 R/U28_m.R，只调用冻结函数 m_readings_*、m_tm_*、m_windows、m_win、m_points；规格时间窗内相邻有效读数（两个来源合并）的间隔
#      实现检查（不符即停止）：由这些读数按沿用 5 分钟算出的未覆盖分钟逐台等于登记的 spec_U
#   输出（U34_OUT）：只写汇总 CSV。不读取结局字段，不设置真实模式口令，不打印逐行数据
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
source("R/U28_lib_m.R"); source("R/U28_data.R")
pop <- commandArgs(TRUE)[1]; stopifnot(pop %in% c("R0", "C", "VDB"))
OUT <- gsub("\\\\", "/", Sys.getenv("U34_OUT")); stopifnot(grepl("^derived_local/U34/run[12]$", OUT)); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
of <- function(...) file.path(OUT, ...)
REG <- file.path(LOCAL_DIR, "U29_real", "run1")                                    # v3-real-r1 的模块 M 结果
TOL <- 1e-6
q3 <- function(v) if (length(v)) unname(quantile(v, c(.25, .5, .75))) else rep(NA_real_, 3)   # R 默认 type 7

reg <- fread(file.path(REG, sprintf("M_%s_cases.csv", pop)), colClasses = list(character = "LOG_ID"),
             select = c("LOG_ID", "art", "spec_defined", "spec_H", "spec_U", "spec_gt_bound", "eng_H", "eng_U", "eng_gt_bound", "d3_0_H", "d3_0_U", "d3_0_gt_bound"))
setorder(reg, LOG_ID); dd <- reg[spec_defined == TRUE]

# ---------- A. 无法判定病例与所需分钟 D（登记结果，不重算） ----------
if (!file.exists(of(sprintf(".done_%s_A", pop)))) {
  it4 <- fread(file.path(REG, sprintf("M_%s_item4.csv", pop)), encoding = "UTF-8")
  COMB <- list(list("spec", "规格组合", "全部", rep(TRUE, nrow(dd))), list("spec", "规格组合", "动脉线", dd$art), list("spec", "规格组合", "其他", !dd$art),
               list("eng", "引擎组合", "全部", rep(TRUE, nrow(dd))), list("d3_0", "规格组合，五分钟中位数（起点 0）", "动脉线", dd$art))
  A <- rbindlist(lapply(COMB, function(cb) {
    x <- dd[cb[[4]]]; H <- x[[paste0(cb[[1]], "_H")]]; U <- x[[paste0(cb[[1]], "_U")]]; st <- x[[paste0(cb[[1]], "_gt_bound")]]
    r4 <- it4[规则 == cb[[2]] & 子集 == cb[[3]] & 边界 == ">15"]; stopifnot(nrow(r4) == 1, !anyNA(H), !anyNA(U), all(st %in% c("flag", "noflag", "indet")))
    ind <- st == "indet"
    if (nrow(x) != r4$n || sum(ind) != r4$无法确定 || sum(st == "flag") != r4$一定标记 || sum(st == "noflag") != r4$一定不标记)
      stop(sprintf("实现检查不符：%s %s %s（本项 %d / %d，第 4 项 %d / %d）", pop, cb[[2]], cb[[3]], nrow(x), sum(ind), r4$n, r4$无法确定))
    D <- 15 - H[ind]; Ui <- U[ind]; stopifnot(all(D >= -TOL), all(Ui - D > -TOL))  # H ≤ 15 < H + U
    DU <- D / Ui; qD <- q3(D); qU <- q3(Ui); qR <- q3(DU)
    data.table(队列 = pop, 组合 = cb[[2]], 子集 = cb[[3]], 病例 = nrow(x), 无法判定 = sum(ind), 第4项无法确定 = r4$无法确定, 一定标记 = sum(st == "flag"), 一定不标记 = sum(st == "noflag"),
               D_中位数 = qD[2], D_P25 = qD[1], D_P75 = qD[3], D_最小 = if (length(D)) min(D) else NA_real_, D_最大 = if (length(D)) max(D) else NA_real_,
               D_le1 = sum(D <= 1 + TOL), D_le5 = sum(D <= 5 + TOL), D_le10 = sum(D <= 10 + TOL),
               U_中位数 = qU[2], U_P25 = qU[1], U_P75 = qU[3], DU_中位数 = qR[2], DU_P25 = qR[1], DU_P75 = qR[3]) }))
  fwrite(A, of(sprintf("U34_%s_A.csv", pop)))
  writeLines("done", of(sprintf(".done_%s_A", pop))); message("U34 ", pop, " A: implementation check passed")
}

# ---------- B. 补充：规格时间窗内相邻有效读数的间隔 ----------
# P：m_points 的点（LOG_ID、src、t、map）；win：规格时间窗（LOG_ID、ws、we）。两个来源同一时刻只算一次；间隔与 T 以分钟计
gap_stats <- function(P, win) {
  tt <- unique(P[, .(LOG_ID, t)]); setorder(tt, LOG_ID, t)
  tt[, dt := (shift(t, type = "lead") - t) / 60, by = LOG_ID]
  g <- tt[, .(n_pts = .N, L = if (.N > 1) max(dt, na.rm = TRUE) else 0, G10 = any(dt > 10, na.rm = TRUE), N5 = sum(dt > 5, na.rm = TRUE),
              uc_int = sum(pmax(dt - 5, 0), na.rm = TRUE), t_last = max(t)), by = LOG_ID]
  g <- merge(g, win[, .(LOG_ID, we)], by = "LOG_ID")
  g[, T := (we - t_last) / 60][, U_re := uc_int + pmax(T - 5, 0)][, c("we", "t_last", "uc_int") := NULL][] }
local({                                                                             # 合成数据自检：与冻结的 m_run（规格组合、全分辨率、沿用 5 分钟）算出的 U 相同（不涉及真实数据）
  s <- 60; rd0 <- data.table(LOG_ID = c(rep("a", 7), rep("b", 3)), t = c(10, 2 * s + 30, 3 * s, 12 * s + 5, 14 * s, 14 * s + 20, 30 * s, 0, 4 * s, 9 * s),
                             map = c(70, 60, 80, 64, 90, 85, 75, 70, 70, 70), is_map = TRUE, src = c("cuff", "art", "cuff", "cuff", "art", "cuff", "cuff", "cuff", "cuff", "cuff"))
  tm0 <- data.table(LOG_ID = c("a", "b"), eng_ws = 0, eng_we = c(40 * s, 30 * s), spec_lo = 0, spec_we = c(40 * s + 30, 30 * s))
  for (fl0 in c(TRUE, FALSE)) { W0 <- m_windows(rd0, tm0); w0 <- m_win(W0, "spec"); ref <- m_run(rd0, W0, "spec", "spec", CARRY_SPEC, "full", FALSE, fl0)
    gs <- gap_stats(m_points(rd0, w0, fl0)$p, w0); k <- merge(ref[, .(LOG_ID, U)], gs[, .(LOG_ID, U_re)], by = "LOG_ID")
    stopifnot(nrow(k) == 2, max(abs(k$U - k$U_re)) < TOL) }
  g1 <- gap_stats(m_points(rd0, m_win(m_windows(rd0, tm0), "spec"), TRUE)$p, m_win(m_windows(rd0, tm0), "spec"))
  stopifnot(identical(g1[LOG_ID == "a"]$G10, TRUE), g1[LOG_ID == "a"]$N5 == 2, g1[LOG_ID == "b"]$L == 5, g1[LOG_ID == "b"]$N5 == 0, identical(g1[LOG_ID == "b"]$G10, FALSE)) })

if (!file.exists(of(sprintf(".done_%s_B", pop)))) {
  if (pop %in% c("C", "R0")) {
    if (pop == "C") { ids <- load_C()$LOG_ID; raw <- raw_C(ids) }
    if (pop == "R0") { ids <- r0_ids()$LOG_ID; raw <- raw_R0(ids) }
    rd <- m_readings_mover(copy(raw)); rm(raw); it <- info_times(ids); fl <- TRUE
    tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e)
  }
  if (pop == "VDB") { v <- vdb_main(); rd <- m_readings_vitaldb(v$rd); fl <- FALSE
    tm <- m_tm_vitaldb(v$cs$caseid, v$cs$casestart, v$cs$caseend, v$cs$anestart, v$cs$aneend); ids <- tm$LOG_ID }
  stopifnot(setequal(ids, reg$LOG_ID), length(ids) == nrow(reg))
  win <- m_win(m_windows(rd, tm), "spec"); stopifnot(setequal(win$LOG_ID, dd$LOG_ID))
  P <- m_points(rd, win, fl)$p
  G <- merge(gap_stats(P, win), dd[, .(LOG_ID, art, st = spec_gt_bound, spec_U)], by = "LOG_ID"); stopifnot(nrow(G) == nrow(dd))
  dU <- abs(G$U_re - G$spec_U)
  fwrite(data.table(队列 = pop, 病例 = nrow(G), U相同 = sum(dU < TOL), 最大差 = max(dU)), of(sprintf("U34_%s_B_check.csv", pop)))
  if (any(dU >= TOL)) stop(sprintf("实现检查不符：%s 有 %d 例由读数重算的未覆盖分钟与登记的 spec_U 不同", pop, sum(dU >= TOL)))
  SUB <- list(全部 = rep(TRUE, nrow(G)), 动脉线 = G$art, 其他 = !G$art); ST <- c("flag", "indet", "noflag")
  cross <- rbindlist(lapply(names(SUB), function(s) { x <- G[SUB[[s]]]
    rbindlist(lapply(ST, function(k) data.table(队列 = pop, 子集 = s, 状态 = k, 病例 = sum(x$st == k), 有10分钟以上缺口 = sum(x$st == k & x$G10), 无 = sum(x$st == k & !x$G10)))) }))
  stat <- rbindlist(lapply(names(SUB), function(s) { x <- G[SUB[[s]]]
    rbindlist(lapply(ST, function(k) { y <- x[st == k]; qL <- q3(y$L); qN <- q3(y$N5); qT <- q3(y$T)
      data.table(队列 = pop, 子集 = s, 状态 = k, 病例 = nrow(y), 只有一个读数 = sum(y$n_pts == 1), L_中位数 = qL[2], L_P25 = qL[1], L_P75 = qL[3],
                 N5_中位数 = qN[2], N5_P25 = qN[1], N5_P75 = qN[3], T_中位数 = qT[2], T_P25 = qT[1], T_P75 = qT[3], T_gt5 = sum(y$T > 5)) })) }))
  key <- rbindlist(lapply(names(SUB), function(s) { y <- G[SUB[[s]] & st == "indet"]
    data.table(队列 = pop, 子集 = s, 无法判定 = nrow(y), L_le5 = sum(y$L <= 5), L_5_10 = sum(y$L > 5 & y$L <= 10), L_gt10 = sum(y$L > 10),
               L_le5_且T_gt5 = sum(y$L <= 5 & y$T > 5)) }))
  stopifnot(all(key$L_le5 + key$L_5_10 + key$L_gt10 == key$无法判定), all(key$L_le5 == key$L_le5_且T_gt5))   # L ≤ 5 时未覆盖时间只能来自最后一个读数之后
  cu <- unique(P[src == "cuff", .(LOG_ID, t)]); setorder(cu, LOG_ID, t); cu[, dt := (shift(t, type = "lead") - t) / 60, by = LOG_ID]
  oth <- G[art == FALSE, .(LOG_ID, grp = fifelse(st == "indet", "无法判定", "可以判定"))]
  ci <- merge(cu[!is.na(dt), .(LOG_ID, dt)], oth, by = "LOG_ID")
  cuff <- rbindlist(lapply(c("无法判定", "可以判定"), function(gp) { y <- ci[grp == gp]; qI <- q3(y$dt)
    data.table(队列 = pop, 组 = gp, 病例 = sum(oth$grp == gp), 有袖带间隔的病例 = uniqueN(y$LOG_ID), 间隔个数 = nrow(y), 间隔_中位数 = qI[2], 间隔_P25 = qI[1], 间隔_P75 = qI[3],
               间隔_gt5 = sum(y$dt > 5), 间隔_gt5_比例 = if (nrow(y)) mean(y$dt > 5) else NA_real_) }))
  fwrite(cross, of(sprintf("U34_%s_B_cross.csv", pop))); fwrite(stat, of(sprintf("U34_%s_B_state.csv", pop)))
  fwrite(key, of(sprintf("U34_%s_B_key.csv", pop))); fwrite(cuff, of(sprintf("U34_%s_B_cuff.csv", pop)))
  writeLines("done", of(sprintf(".done_%s_B", pop))); message("U34 ", pop, " B: per-case check of uncovered minutes passed")
}
writeLines("done", of(paste0(".done_", pop))); message("U34 ", pop, " done")
