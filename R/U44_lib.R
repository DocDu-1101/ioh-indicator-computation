# ============================================================
# U44 记录遮挡压力测试的函数库（U44a：只用合成数据开发；按方案草案第 6 稿 MD5 826d49ac…、U44a 指令 MD5 b888e47f…、
#   Claude 答复 `Claude答复_U42U43待决定与U44a补充_20261031.md` 第 3.2 节；方案未冻结，第 6 稿的数字都做成参数的默认值）
#   计时逻辑一律调用冻结函数：u44_source_frozen() 用 git show u42-d3fix-code-r1:<路径> 导出 R_exposure_engine.R、U_moduleA_engine.R、
#     R/U28_lib_m.R 到临时文件夹再 source。用到的 m_points、m_segments（全分辨率、单一来源）、m_count、readings_to_iv、sample_snapshots 不受 U42 更正的影响
#   时间单位：秒。规格一侧的点都在整分钟上（MOVER 由 m_points 归到分钟；VitalDB 为每分钟中位数序列）
#   遮挡的统一表示：保留的分钟 m（整分钟，秒），取值 = R1 在这一分钟的值。遮挡表只存生成参数（S2b 存取点的分钟），由 u44_expand() 确定性地展开；
#     计算阶段只读遮挡表，六个沿用上限读同一张表
#   随机数只在生成遮挡表时使用：种子 20261101（遮挡表），各场景的随机数流为 set.seed(种子 + 场景号)，场景号 S2 = 1、S2b = 2、S3 = 3；
#     场景内按 LOG_ID 排序、抽样号递增的顺序抽取。重抽样的种子 20261102
# ============================================================
suppressPackageStartupMessages(library(data.table))
U44 <- list(TAG = "u42-d3fix-code-r1", MIN_LEN = 60, CARRY_REF = 120, TOL = 1e-9, N_DONOR = 200, MIN_OWN = 3, CARRIES = c(1, 2, 3, 5, 10, 15),
            S1_STEPS = c(3, 5), S3_G = c(5, 10, 20), S4_GMAX = 30, S4_CARRY = 5, SEED_MASK = 20261101L, SEED_BOOT = 20261102L, B = 2000L, CLS_CUT = c(55, 65))

# ---------- 冻结函数 ----------
u44_source_frozen <- function(tag = U44$TAG, env = globalenv()) {
  td <- tempfile("u44_frozen_"); dir.create(td)
  for (f in c("R_exposure_engine.R", "U_moduleA_engine.R", "R/U28_lib_m.R")) { o <- file.path(td, f); dir.create(dirname(o), recursive = TRUE, showWarnings = FALSE)
    stopifnot(system2("git", c("show", paste0(tag, ":", f)), stdout = o) == 0L, file.size(o) > 0); sys.source(o, envir = env, keep.source = FALSE) }
  invisible(td) }

# 公开代码包中（没有 git 仓库与 tag）：直接 source 包内的同名文件。包中的这三个文件就是 tag u42-d3fix-code-r1 的版本（U45 核对）；返回所在的文件夹（供并行时的工作进程）
u44_source_local <- function(dir = ".", env = globalenv()) { for (f in c("R_exposure_engine.R", "U_moduleA_engine.R", "R/U28_lib_m.R")) sys.source(file.path(dir, f), envir = env, keep.source = FALSE)
  invisible(normalizePath(dir)) }

# ---------- 小工具 ----------
u44_R_rule <- function(n_flag) as.integer(max(20, ceiling(10000 / n_flag)))                       # 第 3 节：R = max(20, ⌈10,000 / 参考标记病例数⌉)
u44_cls3 <- function(v) fifelse(v < U44$CLS_CUT[1], "<55", fifelse(v < U44$CLS_CUT[2], "55–64", "≥65"))
u44_sha <- function(x) { tf <- tempfile(fileext = ".csv"); on.exit(unlink(tf)); fwrite(x, tf, eol = "\n"); digest::digest(file = tf, algo = "sha256") }
u44_key <- function(id, draw) paste(id, draw, sep = "|")

# ---------- 参考（第 2 节） ----------
# P：单一来源（动脉）m_points 的输出，每分钟一个点（LOG_ID、t、map）。监测期 = 第一个到最后一个点；R1 = readings_to_iv(carry = 120 秒)
# 合格：U_R1 = 0（R1 区间长度之和与监测期长度之差 < 10⁻⁹ 秒）且监测期 ≥ min_len 分钟。Href = R1 下 MAP < 65 的分钟数；参考分类按 >15（≥15 为敏感性分析）
u44_reference <- function(P, min_len = U44$MIN_LEN, carry = U44$CARRY_REF, tol = U44$TOL) {
  P <- P[, .(LOG_ID, t, map)]; setorder(P, LOG_ID, t)
  mon <- P[, .(ws = min(t), we = max(t), n_pts = .N), by = LOG_ID][, len := (we - ws) / 60]
  R1 <- readings_to_iv(P, mon[n_pts >= 2, .(LOG_ID, ws, we)], carry = carry)
  cv <- R1[, .(cov = sum(t1 - t0), Href = sum((t1 - t0)[map < 65]) / 60), by = LOG_ID]
  ref <- merge(mon, cv, by = "LOG_ID", all.x = TRUE); ref[is.na(cov), `:=`(cov = 0, Href = 0)]
  ref[, `:=`(U_R1 = pmax(we - ws - cov, 0) / 60, eligible = n_pts >= 2 & (we - ws - cov) < tol & len >= min_len)]
  ref[, `:=`(ref_gt = Href > 15, ref_ge = Href >= 15, ref_cls = fifelse(Href > 15, "flag", "noflag"))]
  list(ref = ref[], R1 = R1) }
# R1 在整分钟 m 的值（t0 ≤ m < t1；没有就 NA）
u44_r1_at <- function(R1, id, m) { q <- data.table(LOG_ID = id, m = m, o = seq_along(m)); r <- R1[, .(LOG_ID, m = t0, t1, map)]; setkey(r, LOG_ID, m)
  j <- r[q, on = .(LOG_ID, m), roll = TRUE]; setorder(j, o); fifelse(!is.na(j$t1) & j$m < j$t1, j$map, NA_real_) }

# ---------- 供体（第 3 节「缺失模式来源」） ----------
# donor_win：DID、ws（规格时间窗起点，秒）、we；donor_pts：DID、t（m_points 袖带点，整分钟）、map
# 供体的间隔（S2b）：相邻两个袖带点之间的整分钟数，类别取起点的取值；最后一个袖带点到时间窗末端为删失间隔 c
u44_donor_intervals <- function(donor_pts, donor_win) { p <- merge(donor_pts[, .(DID, t, map)], donor_win[, .(DID, we)], by = "DID"); setorder(p, DID, t)
  p[, nt := shift(t, type = "lead"), by = DID]
  p[, .(DID, cls = u44_cls3(map), len = fifelse(is.na(nt), (we - t) / 60, (nt - t) / 60), cens = is.na(nt))] }
# 候选：窗长不短于所需长度（参考规格时间窗起点到监测期末端）的供体中窗长最接近的 N 个；不足 N 个时全部取用；一个也没有时用窗长最长的 N 个
u44_candidates <- function(need, donor_win, N = U44$N_DONOR) {   # need：LOG_ID、need（分钟）
  dw <- donor_win[, .(DID, wlen = (we - ws) / 60)]
  rbindlist(lapply(seq_len(nrow(need)), function(i) { nd <- need$need[i]; ok <- dw[wlen >= nd][order(wlen - nd, DID)]
    zero <- nrow(ok) == 0L; c0 <- if (zero) dw[order(-wlen, DID)] else ok
    c0 <- c0[seq_len(min(N, nrow(c0)))]; c0[, .(LOG_ID = need$LOG_ID[i], DID, wlen, rank = seq_len(.N), n_ok = nrow(ok), zero = zero)] })) }

# 一个候选也没有的参考病例：超出供体时间窗的那段监测期没有供体读数（计为 U）。受影响的分钟 = 监测期中晚于 ⌊参考规格起点⌋ + 供体窗长 的部分（每个抽样）
u44_zero_affected <- function(par, ref, spec_ws, cand) { x <- merge(par[, .(LOG_ID, draw, DID)], unique(cand[zero == TRUE, .(LOG_ID, DID, wlen)]), by = c("LOG_ID", "DID"))
  if (!nrow(x)) return(data.table(LOG_ID = character(), draw = integer(), affected = numeric()))
  x <- merge(x, merge(ref[, .(LOG_ID, ws, we)], spec_ws[, .(LOG_ID, rws = floor(sws / 60) * 60)], by = "LOG_ID"), by = "LOG_ID")
  x[, .(LOG_ID, draw, affected = pmax(0, (we - pmax(ws, rws + floor(wlen) * 60)) / 60))] }

# ---------- 遮挡表的生成（只存参数；S2b 存取点的分钟） ----------
u44_gen_S1 <- function(ref, steps = U44$S1_STEPS) rbindlist(lapply(steps, function(k) CJ(LOG_ID = sort(ref$LOG_ID), step = k, phase = 0:(k - 1))))[, draw := sprintf("k%d_p%d", step, phase)][]
# S2：每个参考病例从候选中有放回、等概率地抽 R 个供体；平移版本的 δ（整分钟）在 0 到（供体窗长 − 所需长度）之间均匀抽取（不足时为 0）
u44_gen_S2 <- function(ref_ids, cand, need, R, seed = U44$SEED_MASK) { set.seed(seed + 1L)
  rbindlist(lapply(sort(ref_ids), function(id) { cc <- cand[LOG_ID == id][order(rank)]; nd <- need[LOG_ID == id]$need
    d <- cc[sample.int(nrow(cc), R, replace = TRUE)]; mx <- pmax(floor(d$wlen - nd), 0)
    delta <- vapply(mx, function(x) if (x > 0) sample.int(x + 1L, 1L) - 1L else 0L, 1L)
    data.table(LOG_ID = id, draw = seq_len(R), DID = d$DID, delta = delta) })) }
# S2 的展开：参考分钟 = ⌊参考规格时间窗起点⌋ + (供体分钟 − ⌊供体规格时间窗起点⌋) − δ；只取落在监测期 [ws, we) 内的，取 R1 当时的值
u44_expand_S2 <- function(par, ref, spec_ws, donor_pts, donor_win, R1, shift = FALSE) {
  dp <- merge(donor_pts[, .(DID, t)], donor_win[, .(DID, dws = floor(ws / 60) * 60)], by = "DID", allow.cartesian = TRUE)[, rel := t - dws]
  x <- merge(par[, .(LOG_ID, draw, DID, delta)], dp[, .(DID, rel)], by = "DID", allow.cartesian = TRUE)
  x <- merge(x, merge(ref[, .(LOG_ID, ws, we)], spec_ws[, .(LOG_ID, rws = floor(sws / 60) * 60)], by = "LOG_ID"), by = "LOG_ID")
  x[, m := rws + rel - if (shift) delta * 60 else 0][m >= ws & m < we, unique(.SD), .SDcols = c("LOG_ID", "draw", "m")] }
# S2b（第 6 稿第 3 节 ①–⑥）：第一个取点 = 同一抽样 S2 在监测期内的第一个取点（没有时为监测期起点）；在取点时刻读 R1 的值定类别；
#   从该供体起点类别相同的间隔中等概率抽一个（该供体该类别的间隔含删失少于 min_own 个时，从全体的该类别间隔中抽）；
#   抽到删失间隔 c：在同一集合中长度 > c 的间隔（完整或删失）里再等概率抽，直到抽到完整间隔（Efron 的向右重新分配）；
#   该集合中没有长于 c 的间隔时改在全体的该类别间隔中做同样的重抽；全体中也没有时此后不再取点，计入停止次数。取点到监测期末端为止；两次取点之间不看参考序列
# 用普通向量实现（不在循环中调用 data.table 取子集：本机 R 在大量调用时偶发内部错误）；候选按原顺序，随机数的用法与按行取子集时相同
u44_draw_interval <- function(set, pop_k) { L <- set$len; C <- set$cens; n <- length(L); if (!n) return(NA_real_)
  i <- sample.int(n, 1L); x <- L[i]; cz <- C[i]; in_pop <- identical(set, pop_k)
  while (cz) { k <- which(L > x)
    if (!length(k)) { if (in_pop) return(NA_real_); L <- pop_k$len; C <- pop_k$cens; in_pop <- TRUE; k <- which(L > x); if (!length(k)) return(NA_real_) }
    j <- k[sample.int(length(k), 1L)]; x <- L[j]; cz <- C[j] }
  x }
u44_s2b_one <- function(t1st, we, r1v, ws, own, pop, min_own = U44$MIN_OWN) {   # r1v：监测期内每分钟的 R1 值（第 j 个 = ws + (j−1)·60）
  t <- t1st; pts <- t; stopped <- FALSE; CL <- c("<55", "55–64", "≥65")
  OW <- setNames(lapply(CL, function(cc) own[own$cls == cc, .(len, cens)]), CL); PK <- setNames(lapply(CL, function(cc) pop[pop$cls == cc, .(len, cens)]), CL)   # 每个抽样开始时按类别取一次
  repeat { k <- u44_cls3(r1v[(t - ws) / 60 + 1L]); o <- OW[[k]]; pk <- PK[[k]]
    d <- u44_draw_interval(if (nrow(o) >= min_own) o else pk, pk)
    if (is.na(d)) { stopped <- TRUE; break }
    t <- t + d * 60; if (t >= we) break; pts <- c(pts, t) }
  list(m = pts, stopped = stopped) }
u44_gen_S2b <- function(par2, ref, R1, s2_minutes, donor_iv, pop_iv, seed = U44$SEED_MASK, min_own = U44$MIN_OWN) { set.seed(seed + 2L)
  setkey(donor_iv, DID); f1 <- s2_minutes[, .(t1 = min(m)), by = .(LOG_ID, draw)]; out <- list(); st <- list()
  for (id in sort(unique(par2$LOG_ID))) { r <- ref[LOG_ID == id]; mm <- seq(r$ws, r$we - 60, by = 60); r1v <- u44_r1_at(R1, rep(id, length(mm)), mm)
    pp <- par2[LOG_ID == id][order(draw)]
    for (jj in seq_len(nrow(pp))) { dj <- pp$draw[jj]; a <- f1[LOG_ID == id & draw == dj]$t1; t1st <- if (length(a)) a else r$ws
      z <- u44_s2b_one(t1st, r$we, r1v, r$ws, donor_iv[.(pp$DID[jj]), nomatch = NULL], pop_iv, min_own)
      out[[length(out) + 1L]] <- data.table(LOG_ID = id, draw = dj, m = z$m); st[[length(st) + 1L]] <- data.table(LOG_ID = id, draw = dj, stopped = z$stopped) } }
  list(minutes = rbindlist(out), stops = rbindlist(st)) }
# S2c：每个 S2b 抽样配一个读数数目 n 相同、在监测期内等间隔的取点：第 i 个在 t0 + ⌊(i − 1/2) · L / n⌋ 分钟（t0 = 监测期起点的整分钟，L = 监测期长度，分钟）
u44_gen_S2c <- function(s2b_minutes) s2b_minutes[, .(n = .N), by = .(LOG_ID, draw)]
u44_expand_S2c <- function(par, ref) { x <- merge(par, ref[, .(LOG_ID, ws, len)], by = "LOG_ID")
  x[, .(m = floor(ws / 60) * 60 + floor((seq_len(n) - 0.5) * len / n) * 60), by = .(LOG_ID, draw)] }
# S3：一段长 G 的连续中断 [s, s + G)，s 在 [ws, we − G] 的整分钟中均匀抽取；每个 G 抽 R 个
u44_gen_S3 <- function(ref, R, G = U44$S3_G, seed = U44$SEED_MASK) { set.seed(seed + 3L)
  rbindlist(lapply(G, function(g) rbindlist(lapply(sort(ref$LOG_ID), function(id) { r <- ref[LOG_ID == id]; s <- seq(r$ws, r$we - g * 60, by = 60)
    data.table(LOG_ID = id, G = g, draw = sprintf("G%d_%d", g, seq_len(R)), s = s[sample.int(length(s), R, replace = TRUE)]) })))) }

# ---------- 展开为保留的点（KEY = 病例|抽样；取值 = R1 在这一分钟的值） ----------
u44_expand <- function(scen, par, ref, P, R1, ...) { a <- list(...)
  pts <- switch(scen,
    S0 = merge(P[, .(LOG_ID, t, map)], ref[, .(LOG_ID, ws, we)], by = "LOG_ID")[t >= ws & t < we, .(LOG_ID, draw = "0", m = t)],
    S1 = rbindlist(lapply(split(par, by = "draw"), function(d) { s <- sample_snapshots(R1, ref[LOG_ID %in% d$LOG_ID, .(LOG_ID, ws, we)], d$step[1] * 60, d$phase[1] * 60)
      s[t < ref$we[match(LOG_ID, ref$LOG_ID)], .(LOG_ID, draw = d$draw[1], m = t)] })),
    S2 = u44_expand_S2(par, ref, a$spec_ws, a$donor_pts, a$donor_win, R1, shift = FALSE),
    S2s = u44_expand_S2(par, ref, a$spec_ws, a$donor_pts, a$donor_win, R1, shift = TRUE),
    S2b = par[, .(LOG_ID, draw, m)], S2c = u44_expand_S2c(par, ref),
    S3 = { x <- merge(par, P[, .(LOG_ID, t)], by = "LOG_ID", allow.cartesian = TRUE); x <- merge(x, ref[, .(LOG_ID, ws, we)], by = "LOG_ID")
      x[t >= ws & t < we & !(t >= s & t < s + G * 60), .(LOG_ID, draw, m = t)] })
  pts <- unique(pts, by = c("LOG_ID", "draw", "m")); pts[, draw := as.character(draw)]
  pts[, map := u44_r1_at(R1, LOG_ID, m)]; pts <- pts[!is.na(map)]; setorder(pts, LOG_ID, draw, m); pts[] }
# 全部抽样的时间窗（固定为遮挡前的监测期；没有保留点的抽样也在内，全部计为 U）
u44_windows <- function(par_keys, ref) { w <- merge(unique(par_keys[, .(LOG_ID, draw = as.character(draw))]), ref[, .(LOG_ID, ws, we)], by = "LOG_ID")
  w[, .(KEY = u44_key(LOG_ID, draw), LOG_ID, draw, ws, we)] }

# ---------- 计算（第 3 节）：固定的监测期，单一来源，冻结的 m_segments + m_count ----------
# 不再定位时间窗、不过滤；每个沿用上限读同一张遮挡表。carried = 由沿用值覆盖、不是读数本身那一分钟的时间
u44_compute_one <- function(pts, win, carry) {
  P <- pts[, .(LOG_ID = u44_key(LOG_ID, draw), src = "art", t = m, map)]; W <- win[, .(LOG_ID = KEY, ws, we)]
  out <- m_count(m_segments(P, NULL, W, "spec", carry), W)
  own <- P[, .(own = .N), by = LOG_ID]; out <- merge(out, own, by = "LOG_ID", all.x = TRUE); out[is.na(own), own := 0L]
  out[, .(KEY = LOG_ID, carry = carry, H, U, cov, carried = pmax(cov - own, 0), gt_bound, ge_bound)] }
# workers = 0：串行；workers = k ≥ 1：k 个工作进程按沿用上限分块计算（PSOCK；按上限顺序合并，结果与串行逐字节相同）
u44_compute <- function(pts, win, carries = U44$CARRIES, workers = 0L, frozen_dir = NULL) {
  f <- function(cr) u44_compute_one(pts, win, cr)
  L <- if (workers >= 1L) { cl <- parallel::makeCluster(workers, rscript_args = "--vanilla"); on.exit(parallel::stopCluster(cl))   # 工作进程与主进程用同一个程序库
      lib <- normalizePath(file.path("R", "U44_lib.R"))
      parallel::clusterCall(cl, function(lib, fd) { suppressPackageStartupMessages(library(data.table)); sys.source(lib, envir = globalenv())
        for (g in c("R_exposure_engine.R", "U_moduleA_engine.R", "R/U28_lib_m.R")) sys.source(file.path(fd, g), envir = globalenv()); NULL }, lib, frozen_dir)
      parallel::parLapply(cl, carries, function(cr, pts, win) u44_compute_one(pts, win, cr), pts = pts, win = win) } else lapply(carries, f)
  r <- rbindlist(L); r <- merge(win[, .(KEY, LOG_ID, draw)], r, by = "KEY"); setorder(r, carry, LOG_ID, draw); r[] }

# ---------- S4：单段中断，G = 1–30，枚举每个起点（只用于参考标记病例），返回使分类变为「明确未标记」的最短 G ----------
u44_S4 <- function(P, ref, gmax = U44$S4_GMAX, carry = U44$S4_CARRY) rbindlist(lapply(sort(ref$LOG_ID), function(id) { r <- ref[LOG_ID == id]; p <- P[LOG_ID == id & t >= r$ws & t < r$we]
  for (G in seq_len(gmax)) { s <- seq(r$ws, r$we - G * 60, by = 60); if (!length(s)) next
    kp <- rbindlist(lapply(seq_along(s), function(j) p[!(t >= s[j] & t < s[j] + G * 60), .(LOG_ID = sprintf("%s|%06d", id, j), src = "art", t, map)]))
    W <- data.table(LOG_ID = sprintf("%s|%06d", id, seq_along(s)), ws = r$ws, we = r$we)
    cn <- m_count(m_segments(kp, NULL, W, "spec", carry), W); setorder(cn, LOG_ID); j <- which(cn$gt_bound == "noflag")
    if (length(j)) return(data.table(LOG_ID = id, Gmin = G, s_first = s[j[1]], n_start = length(s))) }
  data.table(LOG_ID = id, Gmin = NA_integer_, s_first = NA_real_, n_start = NA_integer_) }))

# ---------- 指标（第 4 节）：逐例先在抽样内平均 ----------
u44_case_means <- function(res, ref, bound = "gt_bound") { x <- merge(res, ref[, .(LOG_ID, Href, ref_cls)], by = "LOG_ID"); b <- x[[bound]]
  x[, `:=`(flag = b == "flag", noflag = b == "noflag", indet = b == "indet", covered = H <= Href + U44$TOL & Href <= H + U + U44$TOL, err = (b == "flag" & ref_cls == "noflag") | (b == "noflag" & ref_cls == "flag"))]
  x[, .(n_draw = .N, p_flag = mean(flag), p_noflag = mean(noflag), p_indet = mean(indet), p_cov = mean(covered), p_err = mean(err), d_H = mean(H - Href), abs_dH = mean(abs(H - Href)),
        U = mean(U), carried = mean(carried), Href = Href[1], ref_cls = ref_cls[1]), by = .(carry, LOG_ID)] }
u44_transition <- function(cm) cm[, .(n = .N, flag = mean(p_flag), noflag = mean(p_noflag), indet = mean(p_indet)), by = .(carry, ref_cls)]
u44_summary <- function(cm) cm[, .(n = .N, primary = mean(p_noflag[ref_cls == "flag"]), false_flag = mean(p_flag[ref_cls == "noflag"]), indet = mean(p_indet), noncov = 1 - mean(p_cov),
  err_all = mean(p_err), err_decided = sum(p_err) / sum(1 - p_indet), dH_med = median(d_H), dH_q1 = quantile(d_H, .25), dH_q3 = quantile(d_H, .75), carried = mean(carried)), by = carry]
# 蒙特卡洛标准误：参考标记病例中「明确未标记」的比例；病例 i 的抽样内方差 s_i² / R，合成 sqrt(Σ s_i² / R) / n
u44_mcse <- function(res, ref, carry0 = 5, bound = "gt_bound") { x <- merge(res[carry == carry0], ref[ref_cls == "flag", .(LOG_ID)], by = "LOG_ID")
  v <- x[, .(s2 = if (.N > 1) var(get(bound) == "noflag") else 0, R = .N), by = LOG_ID]; sqrt(sum(v$s2 / v$R)) / nrow(v) }
# 按患者整群重抽样（病例内先平均）：stat(cm 的子集) 返回命名数值向量；2,000 次，百分位 95% 区间
u44_boot <- function(cm, pid, stat, B = U44$B, seed = U44$SEED_BOOT) { set.seed(seed); ids <- sort(unique(pid$pid)); idx <- split(pid$LOG_ID, pid$pid)[ids]
  est <- stat(cm); bt <- vapply(seq_len(B), function(b) { w <- table(factor(sample(ids, length(ids), TRUE), levels = ids))
    sel <- unlist(lapply(names(w)[w > 0], function(p) rep(idx[[p]], w[[p]]))); stat(cm[data.table(LOG_ID = sel), on = "LOG_ID", allow.cartesian = TRUE]) }, est)
  bt <- matrix(bt, nrow = length(est)); data.table(stat = names(est), est = est, lo = apply(bt, 1, quantile, .025, type = 7), hi = apply(bt, 1, quantile, .975, type = 7)) }
# M3：15 分钟减 5 分钟的配对差（同一批遮挡；同一次重抽样内计算）
u44_m3 <- function(cm) { a <- cm[carry == 5]; b <- cm[carry == 15]; x <- merge(a, b, by = "LOG_ID", suffixes = c("5", "15"))
  c(d_indet = mean(x$p_indet15 - x$p_indet5), d_noflag_in_flag = mean((x$p_noflag15 - x$p_noflag5)[x$ref_cls5 == "flag"])) }
# 再加权敏感性分析（第 2 节）：logistic，log 监测期、log 病例时长、全分辨率规格分类（三类）、全分辨率下低于 65 的分钟（限制性立方样条，3 个节点）；权重 = 1 / 合格概率
u44_ipw <- function(d) { stopifnot(all(c("eligible", "len", "dur", "cls_full", "h_full") %in% names(d)))
  kn <- quantile(d$h_full, c(.1, .5, .9), type = 7); S <- Hmisc::rcspline.eval(d$h_full, knots = kn, inclx = TRUE)
  fit <- glm(d$eligible ~ log(d$len) + log(d$dur) + factor(d$cls_full) + S, family = binomial()); p <- fitted(fit)
  d[, `:=`(p_elig = p, w = fifelse(eligible, 1 / p, 0))][] }

# ============================================================
# U44b 新增（方案第 7 稿，tag u44-plan-r1；U44b 指令第 2.1 节）。以上已有函数不改
#   按病例分批：生成用随机数的场景（S2、S2b、S3）在同一个 R 会话中按批顺序生成，随机数流接着上一批，所以分批不改变遮挡表；
#   每批完成后把遮挡参数、结果与当时的随机数状态一起存盘，续跑时恢复最后一个完成的批的随机数状态
#   下面的 *_core 与已有的 u44_gen_S2、u44_gen_S2b、u44_gen_S3 的循环体相同（随机数的用法与顺序相同），只是不设种子、只处理一批病例
# ============================================================
U44$BATCH <- 50L; U44$R_PLAN <- c(C = 79L, R0 = 114L, VDB = 45L); U44$N_PLAN <- c(C = 298L, R0 = 178L, VDB = 608L); U44$FLAG_PLAN <- c(C = 127L, R0 = 88L, VDB = 225L)

u44_batches <- function(ids, size = U44$BATCH) { ids <- sort(ids); if (!length(ids)) return(list()); unname(split(ids, ceiling(seq_along(ids) / min(size, length(ids))))) }
u44_gen_S2_core <- function(ids, cand, need, R) rbindlist(lapply(sort(ids), function(id) { cc <- cand[LOG_ID == id][order(rank)]; nd <- need[LOG_ID == id]$need
    d <- cc[sample.int(nrow(cc), R, replace = TRUE)]; mx <- pmax(floor(d$wlen - nd), 0)
    delta <- vapply(mx, function(x) if (x > 0) sample.int(x + 1L, 1L) - 1L else 0L, 1L)
    data.table(LOG_ID = id, draw = seq_len(R), DID = d$DID, delta = delta) }))
u44_gen_S3_core <- function(ref, R, g) rbindlist(lapply(sort(ref$LOG_ID), function(id) { r <- ref[LOG_ID == id]; s <- seq(r$ws, r$we - g * 60, by = 60)
    data.table(LOG_ID = id, G = g, draw = sprintf("G%d_%d", g, seq_len(R)), s = s[sample.int(length(s), R, replace = TRUE)]) }))
# S2b：供体的间隔按 DID 排好（同 u44_gen_S2b 中的 setkey），全体的间隔按类别分好（同 u44_s2b_one）；只做一次。own 标记使「本供体的集合」与全体永不 identical（同 u44_s2b_one 中两个 data.table 的比较）
u44_s2b_prep <- function(donor_iv, pop_iv) { d <- copy(donor_iv); setkey(d, DID); ix <- d[, .(s = .I[1L], e = .I[.N]), by = DID]; CL <- c("<55", "55–64", "≥65")
  list(d = d, ix = ix, PK = setNames(lapply(CL, function(cc) { w <- pop_iv$cls == cc; list(len = pop_iv$len[w], cens = pop_iv$cens[w]) }), CL)) }
u44_s2b_one2 <- function(t1st, we, r1v, ws, OW, PK, min_own = U44$MIN_OWN) {   # 同 u44_s2b_one 的 repeat 循环；OW、PK 为按类别的 list(len, cens)
  t <- t1st; pts <- t; stopped <- FALSE
  repeat { k <- u44_cls3(r1v[(t - ws) / 60 + 1L]); o <- OW[[k]]; pk <- PK[[k]]
    d <- u44_draw_interval(if (length(o$len) >= min_own) o else pk, pk)
    if (is.na(d)) { stopped <- TRUE; break }
    t <- t + d * 60; if (t >= we) break; pts <- c(pts, t) }
  list(m = pts, stopped = stopped) }
u44_gen_S2b_core <- function(par2, ref, R1, s2_minutes, prep, min_own = U44$MIN_OWN) { CL <- c("<55", "55–64", "≥65"); d <- prep$d; ix <- prep$ix
  f1 <- s2_minutes[, .(t1 = min(m)), by = .(LOG_ID, draw)]; f1k <- setNames(f1$t1, u44_key(f1$LOG_ID, f1$draw)); out <- list(); st <- list()
  empty <- setNames(lapply(CL, function(cc) list(len = numeric(), cens = logical(), own = TRUE)), CL)
  for (id in sort(unique(par2$LOG_ID))) { r <- ref[LOG_ID == id]; mm <- seq(r$ws, r$we - 60, by = 60); r1v <- u44_r1_at(R1, rep(id, length(mm)), mm)
    pp <- par2[LOG_ID == id][order(draw)]; pos <- match(pp$DID, ix$DID)
    for (jj in seq_len(nrow(pp))) { dj <- pp$draw[jj]; a <- unname(f1k[u44_key(id, dj)]); t1st <- if (!is.na(a)) a else r$ws
      OW <- if (is.na(pos[jj])) empty else { rr <- ix$s[pos[jj]]:ix$e[pos[jj]]; cv <- d$cls[rr]
        setNames(lapply(CL, function(cc) { w <- rr[cv == cc]; list(len = d$len[w], cens = d$cens[w], own = TRUE) }), CL) }
      z <- u44_s2b_one2(t1st, r$we, r1v, r$ws, OW, prep$PK, min_own)
      out[[length(out) + 1L]] <- data.table(LOG_ID = id, draw = dj, m = z$m); st[[length(st) + 1L]] <- data.table(LOG_ID = id, draw = dj, stopped = z$stopped) } }
  list(minutes = rbindlist(out), stops = rbindlist(st)) }

# 分批运行一个场景。batches：批的列表（按顺序）；gen(b) 返回该批的遮挡参数（data.table，或 list(par = …, 其他表 …)，可以用随机数）；comp(par, b) 返回该批的结果（命名的表的列表）。
#   seed = NA：不用随机数。每批完成后存 <dir>/<scen>_b<k>.rds（参数、结果、生成之后的随机数状态；先写临时文件再改名）。
#   续跑：已完成的批是一个前缀；从最后一个完成的批的随机数状态接着生成下一批。stop_after：本次最多再做几批（测例 17 用来模拟中断，返回 NULL）
#   返回：各表按批的顺序合并
u44_run_batches <- function(scen, batches, gen, comp, dir, seed = NA_integer_, stop_after = Inf) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE); f <- function(k) file.path(dir, sprintf("%s_b%04d.rds", scen, k)); K <- length(batches)
  done <- 0L; while (done < K && file.exists(f(done + 1L))) done <- done + 1L
  if (!is.na(seed)) { if (done == 0L) set.seed(seed) else assign(".Random.seed", readRDS(f(done))$rng, envir = globalenv()) }
  n_new <- 0L
  for (k in seq_len(K)) { if (k <= done) next; if (n_new >= stop_after) return(NULL)
    g <- gen(batches[[k]]); rng <- if (!is.na(seed)) get(".Random.seed", envir = globalenv()) else NULL
    if (is.data.frame(g)) g <- list(par = g)
    out <- comp(g$par, batches[[k]]); tf <- paste0(f(k), ".tmp"); saveRDS(c(g, out, list(rng = rng)), tf); stopifnot(file.rename(tf, f(k))); n_new <- n_new + 1L }
  L <- lapply(seq_len(K), function(k) readRDS(f(k))); nm <- setdiff(names(L[[1]]), "rng")
  setNames(lapply(nm, function(n) rbindlist(lapply(L, `[[`, n))), nm) }

# 每个抽样保留的读数数目与遮挡后的最长空档（监测期内相邻两个保留读数之间，含起点到第一个、最后一个到末端；分钟）
u44_own <- function(pts, win) { x <- merge(win[, .(LOG_ID, draw, ws, we)], pts[, .(LOG_ID, draw, m)], by = c("LOG_ID", "draw"), all.x = TRUE); setorder(x, LOG_ID, draw, m, na.last = TRUE)
  x[, { mm <- m[!is.na(m)]; .(n_own = length(mm), maxgap = max(diff(c(ws[1], mm, we[1]))) / 60) }, by = .(LOG_ID, draw)] }
# 一批的计算：展开 → 六个沿用上限 → 结果与每个抽样的读数数目。D：REF、P、R1、SWS、DPTS、DWIN
u44_comp_batch <- function(scen, par, D, carries = U44$CARRIES) { ids <- unique(par$LOG_ID); rf <- D$REF[LOG_ID %in% ids]; s2 <- scen %in% c("S2", "S2s")
  dp <- if (s2) D$DPTS[DID %chin% unique(par$DID)] else NULL; dw <- if (s2) D$DWIN[DID %chin% unique(par$DID)] else NULL
  pts <- u44_expand(scen, par, rf, D$P[LOG_ID %in% ids], D$R1[LOG_ID %in% ids], spec_ws = D$SWS[LOG_ID %in% ids], donor_pts = dp, donor_win = dw)
  win <- u44_windows(par, rf); list(res = u44_compute(pts, win, carries), own = u44_own(pts, win)) }

# S4 的向量写法（结果与 u44_S4 逐字节相同）：每个病例、每个 G，所有起点的保留点一次用向量拼出，不在起点的循环中调用 data.table 取子集
#   （开发集核对期间，合成数据的冒烟测试两次在 u44_S4 的这一循环中遇到本机 R 的内部错误；同 68522d7 的处理）。行的顺序与 u44_S4 相同：起点在外层，点按原顺序
u44_S4_v <- function(P, ref, gmax = U44$S4_GMAX, carry = U44$S4_CARRY) rbindlist(lapply(sort(ref$LOG_ID), function(id) { r <- ref[LOG_ID == id]; p <- P[LOG_ID == id & t >= r$ws & t < r$we]
  pt <- p$t; pm <- p$map; np <- length(pt)
  for (G in seq_len(gmax)) { s <- seq(r$ws, r$we - G * 60, by = 60); if (!length(s)) next
    j <- rep(seq_along(s), each = np); tt <- rep(pt, length(s)); keep <- !(tt >= s[j] & tt < s[j] + G * 60)
    kp <- data.table(LOG_ID = sprintf("%s|%06d", id, j[keep]), src = "art", t = tt[keep], map = rep(pm, length(s))[keep])
    W <- data.table(LOG_ID = sprintf("%s|%06d", id, seq_along(s)), ws = r$ws, we = r$we)
    cn <- m_count(m_segments(kp, NULL, W, "spec", carry), W); setorder(cn, LOG_ID); k <- which(cn$gt_bound == "noflag")
    if (length(k)) return(data.table(LOG_ID = id, Gmin = G, s_first = s[k[1]], n_start = length(s))) }
  data.table(LOG_ID = id, Gmin = NA_integer_, s_first = NA_real_, n_start = NA_integer_) }))

# 一个队列的全部场景（第 3 节；按病例分批）。D：REF（合格参考病例，u44_reference 的 ref）、P（动脉点）、R1、SWS（LOG_ID、sws）、NEED、CAND、DPTS、DWIN、prep（u44_s2b_prep）
#   顺序：S0、S1（不用随机数，整张表先生成，按批计算）→ S2（种子 + 1，按批生成）→ S2 平移（同一张表）→ S2b（种子 + 2；第一个取点来自同一批的 S2 展开）
#   → S2c（由 S2b 的取点数整张生成）→ S3（种子 + 3；G 在外层、批在内层，与 u44_gen_S3 的顺序相同）→ S4（参考标记病例）
#   halt = list(scen, after)：该场景本次只做 after 批就返回 NULL（测例 17 模拟中断）。返回遮挡表、结果（按 carry、LOG_ID、draw 排序）、每个抽样的读数数目、S2b 的停止、S4
u44_pipeline <- function(D, R, dir, batch = U44$BATCH, halt = NULL, seed = U44$SEED_MASK, do_S4 = TRUE, log = function(...) invisible(NULL)) {
  ids <- sort(D$REF$LOG_ID); BT <- u44_batches(ids, batch); hz <- function(s) if (!is.null(halt) && identical(halt$scen, s)) halt$after else Inf
  sub <- function(tab, b) tab[LOG_ID %in% b]; comp <- function(s) function(par, b) u44_comp_batch(s, par, D)
  MK <- list(); RS <- list(); OW <- list(); keep <- function(s, z) { RS[[s]] <<- setorder(z$res, carry, LOG_ID, draw); OW[[s]] <<- setorder(z$own, LOG_ID, draw); log(s) }
  MK$S0 <- data.table(LOG_ID = ids, draw = "0"); MK$S1 <- u44_gen_S1(D$REF)
  for (s in c("S0", "S1")) { z <- u44_run_batches(s, BT, function(b) sub(MK[[s]], b), comp(s), dir, stop_after = hz(s)); if (is.null(z)) return(NULL); keep(s, z) }
  z <- u44_run_batches("S2", BT, function(b) u44_gen_S2_core(b, D$CAND, D$NEED, R), comp("S2"), dir, seed + 1L, hz("S2")); if (is.null(z)) return(NULL)
  MK$S2 <- z$par; keep("S2", z); MK$S2s <- MK$S2
  z <- u44_run_batches("S2s", BT, function(b) sub(MK$S2s, b), comp("S2s"), dir, stop_after = hz("S2s")); if (is.null(z)) return(NULL); keep("S2s", z)
  g2b <- function(b) { p2 <- sub(MK$S2, b); rf <- D$REF[LOG_ID %in% b]; r1 <- D$R1[LOG_ID %in% b]; dd <- unique(p2$DID)
    m2 <- u44_expand("S2", p2, rf, D$P[LOG_ID %in% b], r1, spec_ws = D$SWS[LOG_ID %in% b], donor_pts = D$DPTS[DID %chin% dd], donor_win = D$DWIN[DID %chin% dd])
    x <- u44_gen_S2b_core(p2, rf, r1, m2[, .(LOG_ID, draw = as.integer(draw), m)], D$prep); list(par = x$minutes, stops = x$stops) }
  z <- u44_run_batches("S2b", BT, g2b, comp("S2b"), dir, seed + 2L, hz("S2b")); if (is.null(z)) return(NULL); MK$S2b <- z$par; STOPS <- z$stops; keep("S2b", z)
  MK$S2c <- u44_gen_S2c(MK$S2b)
  z <- u44_run_batches("S2c", BT, function(b) sub(MK$S2c, b), comp("S2c"), dir, stop_after = hz("S2c")); if (is.null(z)) return(NULL); keep("S2c", z)
  B3 <- unlist(lapply(U44$S3_G, function(g) lapply(BT, function(b) list(g = g, ids = b))), recursive = FALSE)
  z <- u44_run_batches("S3", B3, function(bb) u44_gen_S3_core(D$REF[LOG_ID %in% bb$ids], R, bb$g), function(par, bb) u44_comp_batch("S3", par, D), dir, seed + 3L, hz("S3"))
  if (is.null(z)) return(NULL); MK$S3 <- z$par; keep("S3", z)
  S4 <- NULL
  if (do_S4) { fl <- sort(D$REF[Href > 15]$LOG_ID); B4 <- u44_batches(fl, batch)
    S4 <- if (length(B4)) { z <- u44_run_batches("S4", B4, function(b) data.table(LOG_ID = b), function(par, b) list(res = u44_S4_v(D$P[LOG_ID %in% b], D$REF[LOG_ID %in% b])), dir, stop_after = hz("S4"))
      if (is.null(z)) return(NULL); z$res } else data.table(LOG_ID = character(), Gmin = integer(), s_first = numeric(), n_start = integer()); log("S4") }
  list(MK = MK, RS = RS, OW = OW, STOPS = STOPS, S4 = S4) }
# 沿用上限的单调性（U44b 补充第 3 条；呈现约定第 4 节）：同一个抽样（id）、同一张遮挡表、单一来源，相邻的上限 1 < 2 < 3 < 5 < 10 < 15 之间
#   H 不减少、H + U 不增加、「标记」与「明确未标记」不变成别的分类（>15 与 ≥15 两种边界）；不可判定只会变成确定判定。返回违反的行（与前一个上限比较）
u44_monotone <- function(res, id = "KEY", tol = U44$TOL) { x <- res[, c(id, "carry", "H", "U", "gt_bound", "ge_bound"), with = FALSE]; setorderv(x, c(id, "carry"))
  x[, `:=`(pH = shift(H), pHU = shift(H + U), pg = shift(gt_bound), pe = shift(ge_bound)), by = id]; x <- x[!is.na(pH)]
  x[, `:=`(dec_H = H < pH - tol, inc_HU = H + U > pHU + tol, flip = (pg != "indet" & gt_bound != pg & gt_bound != "indet") | (pe != "indet" & ge_bound != pe & ge_bound != "indet"),
           back = (pg != "indet" & gt_bound == "indet") | (pe != "indet" & ge_bound == "indet"))]
  x[dec_H | inc_HU | flip | back] }
u44_monotone_stop <- function(res, id = "KEY") { v <- u44_monotone(res, id); if (nrow(v)) stop(sprintf("沿用上限的单调性不成立：%d 个抽样", uniqueN(v[[id]]))); invisible(TRUE) }
# 程序检查（第 3 节、第 8 节的停止条件；U44b 补充第 3 条）：1 分钟上限下每个抽样都覆盖 Href；S0 在 2–15 分钟上限下逐例 H = Href、U = 0；每个抽样都满足单调性
u44_checks <- function(PL, REF) rbindlist(lapply(names(PL$RS), function(s) { x <- merge(PL$RS[[s]], REF[, .(LOG_ID, Href)], by = "LOG_ID")
  x1 <- x[carry == 1]; data.table(scen = s, n_case = uniqueN(x$LOG_ID), n_draw = nrow(x1), n_noncov1 = x1[!(H <= Href + U44$TOL & Href <= H + U + U44$TOL), .N],
    s0_bad = if (s == "S0") x[carry >= 2 & !(abs(H - Href) < U44$TOL & U < U44$TOL), .N] else NA_integer_, n_mono = uniqueN(u44_monotone(PL$RS[[s]])$KEY)) }))

# ---------- 面板 B（方案第 1 节 M4；附录 17）：登记的规格组合（全分辨率、两种来源取较高值），六个上限，全部病例 ----------
u44_panelB <- function(rd, W, fl, art, carries = U44$CARRIES) rbindlist(lapply(carries, function(cr) m_run(rd, W, "spec", "spec", cr, "full", FALSE, fl)[, .(LOG_ID, carry = cr, H, U, gt_bound, ge_bound)]))[, art := LOG_ID %in% art][]
# 逐例转移：以 base 上限为基准，其他每个上限下的三态分类；相反方向的变化分开计数
u44_panelB_trans <- function(pb, base = 5, bound = "gt_bound") { b <- pb[carry == base, .(LOG_ID, from = get(bound))]; x <- merge(pb[carry != base, .(LOG_ID, art, carry, to = get(bound))], b, by = "LOG_ID")
  x[, .(n = .N), keyby = .(art, carry, from, to)] }
u44_trans_summary <- function(tr) tr[, .(n = sum(n), indet_to_flag = sum(n[from == "indet" & to == "flag"]), indet_to_noflag = sum(n[from == "indet" & to == "noflag"]),
  flag_to_indet = sum(n[from == "flag" & to == "indet"]), noflag_to_indet = sum(n[from == "noflag" & to == "indet"]), flag_to_noflag = sum(n[from == "flag" & to == "noflag"]),
  noflag_to_flag = sum(n[from == "noflag" & to == "flag"]), same = sum(n[from == to])), keyby = .(art, carry)]

# ---------- 按患者整群重抽样（第 5 节）：重抽的次数矩阵；统计量为病例层面的加权比值 ----------
# u44_boot_counts：与 u44_boot 相同的抽法（sample(ids, length(ids), TRUE) 后按患者计数），不设种子（每个队列在外面设一次）；返回 B × 患者 的次数矩阵
u44_boot_counts <- function(pid, B = U44$B) { ids <- sort(unique(pid)); M <- matrix(0L, B, length(ids), dimnames = list(NULL, ids))
  for (b in seq_len(B)) M[b, ] <- as.integer(table(factor(sample(ids, length(ids), TRUE), levels = ids))); M }
# 比值统计量 Σ num / Σ den：估计值与重抽样的百分位 95% 区间（Wc：B × 病例 的次数矩阵，列与 num、den 的病例顺序相同）
u44_rstat <- function(Wc, num, den) { est <- sum(num) / sum(den); bt <- as.vector(Wc %*% num) / as.vector(Wc %*% den)
  q <- quantile(bt, c(.025, .975), type = 7, na.rm = TRUE); c(est = est, lo = unname(q[1]), hi = unname(q[2]), n_nan = sum(!is.finite(bt))) }
# 已判定者中的错误率（附录 10）：Σ 各病例的错误比例 / Σ 各病例的已判定比例
u44_err_decided <- function(cm) sum(cm$p_err) / sum(1 - cm$p_indet)

# ---------- 再加权（第 2 节；附录 12）：logistic；样条节点取第 10、50、90 百分位，节点不互异时改用 log(1 + 分钟数) 的线性项 ----------
# d：eligible、len（监测期，分钟）、dur（规格时间窗长度，分钟）、cls_full（三类）、h_full（分钟）；wt：每行的次数（重抽样时），默认 1
u44_ipw2 <- function(d, wt = rep(1, nrow(d))) { h <- rep(d$h_full, wt); kn <- unname(quantile(h, c(.1, .5, .9), type = 7)); distinct <- length(unique(kn)) == 3L
  S <- if (distinct) Hmisc::rcspline.eval(d$h_full, knots = kn, inclx = TRUE) else matrix(log1p(d$h_full), ncol = 1)
  y <- as.numeric(d$eligible); cf <- factor(d$cls_full, levels = c("flag", "noflag", "indet"))   # 某一类在重抽样中不出现时，该系数为 NA，预测时按 0 处理
  fit <- suppressWarnings(glm(y ~ log(d$len) + log(d$dur) + cf + S, family = binomial(), weights = wt))
  p <- as.vector(suppressWarnings(predict(fit, type = "response"))); list(p = p, w = ifelse(d$eligible, 1 / p, 0), knots = kn, distinct = distinct, converged = fit$converged) }
