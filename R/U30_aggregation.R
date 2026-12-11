# ============================================================
# U30：五分钟中位数聚合效应的分解（事后、描述性；只用血压与时间窗数据；计划 protocol/U30_plan.md，tag u30-plan-r1）
#   人群：三个队列的动脉线病例（R0 320、人群 C 534、VitalDB 745）；对比：规格组合全分辨率（f_spec_5_full）对五分钟中位数（f_spec_5_0）；
#   起点 1–4 与沿用 15 分钟的一对（f_spec_15_full 对 f_spec_15_0）只报告范围
#   只用 source() 调用冻结的模块 M 函数（R/U28_lib_m.R）与模块 A 引擎（U_moduleA_engine.R），不修改它们；为了知道 D3 每个时间段的值从哪里来，
#   把冻结的 m_segments_d3 用 deparse 原样取出，只在返回值中多带出它内部的基本区间表 el（med、rec、car 三列），并断言其结果与冻结函数逐段相同
#   A 病例层面 3×3 转移表；B 时间账目（按基本区间累计分钟，不离散化）；C 病例层面归因；D 两个规则变体（D-a 去掉 240 秒条件；D-b 五分钟点采样）
#   实现检查（不符即停止）：每台的 H、U、状态与模块 M（v3-real-r1 的 M_<p>_cases.csv）逐台相同；状态计数与 M_<p>_item4.csv 相同
#   不读取任何结局字段；只写汇总表（无逐台输出）。输出目录 = 环境变量 U30_OUT（derived_local/U30/run1 或 run2）
#   运行：Rscript R/U30_aggregation.R（两个独立进程各一次，见 R/U30_run.sh）
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
source("R/U28_lib_m.R"); source("R/U28_data.R")
eval(parse(text = grep("^(NBOOT|SEED_BOOT) <-", readLines("R/U28_lib_c1.R", encoding = "UTF-8"), value = TRUE)))   # 只取冻结文件中的两个常数；不载入 C1 用的 logistf、Hmisc（本机载入时常出 locked binding 错误；同 R/U31F_run.R）
stopifnot(NBOOT == 2000, SEED_BOOT == 20261101L)
OUT <- Sys.getenv("U30_OUT"); stopifnot(nzchar(OUT)); dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
RUN1 <- file.path(LOCAL_DIR, "U29_real", "run1")
SEED_U30 <- 30001L
# ---------- 冻结函数的带细节版本（只多返回 el） ----------
sd3 <- deparse(m_segments_d3); i <- grep("list(seg = seg, slot = slot)", sd3, fixed = TRUE); stopifnot(length(i) == 1)
sd3[i] <- sub("list(seg = seg, slot = slot)", "list(seg = seg, slot = slot, el = el)", sd3[i], fixed = TRUE); m_segments_d3_detail <- eval(parse(text = sd3))
# D-a：窗口只要有一个读数就算有效（去掉 240 秒的条件）；其余同冻结的 m_d3
sda <- deparse(m_d3); i <- grep("min_frac = D3_MINOBS/D3_LEN", sda, fixed = TRUE); stopifnot(length(i) == 1)
sda[i] <- sub("min_frac = D3_MINOBS/D3_LEN", "min_frac = 0", sda[i], fixed = TRUE); m_d3_any <- eval(parse(text = sda))
# D-b：五分钟点采样——每个窗口取起点那一分钟的动脉值，代表整个窗口；起点那一分钟没有动脉值，这个窗口就没有动脉值（网格同 window_medians）
m_d3_point <- function(art_p, win, phase_min) {
  W <- win[, { b <- c(ws, sseq(ws + phase_min * 60, we, D3_LEN), we); b <- sort(unique(pmin(pmax(b, ws), we))); .(w0 = head(b, -1), w1 = tail(b, -1)) }, by = LOG_ID][w1 > w0]
  a <- art_p[, .(map = median(map)), by = .(LOG_ID, m = floor(t / 60) * 60)]
  out <- merge(W[, m := floor(w0 / 60) * 60], a, by = c("LOG_ID", "m"))
  out[, .(LOG_ID, t0 = w0, t1 = w1, map)] }
# ---------- 读数据（只用暴露数据；与 R/U28_m.R 相同的读法，不调用 u28_mode，因为这里不涉及结局） ----------
load_pop <- function(pop) {
  if (pop == "C") { d <- load_C(); ids <- d$LOG_ID; rd <- m_readings_mover(raw_C(ids)); it <- info_times(ids)
    return(list(rd = rd, tm = m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e), art = d[art == 1]$LOG_ID, fl = TRUE)) }
  if (pop == "R0") { a <- r0_ids(); ids <- a$LOG_ID; rd <- m_readings_mover(raw_R0(ids)); it <- info_times(ids)
    return(list(rd = rd, tm = m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e), art = a[bp_source == "有创动脉"]$LOG_ID, fl = TRUE)) }
  v <- vdb_main(); rd <- m_readings_vitaldb(v$rd); tm <- m_tm_vitaldb(v$cs$caseid, v$cs$casestart, v$cs$caseend, v$cs$anestart, v$cs$aneend)
  T0 <- as.POSIXct("2000-01-01", tz = "UTC")
  ev <- bp_metrics(rd[, .(LOG_ID, t = T0 + t, map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))], tm[!is.na(eng_ws), .(LOG_ID, win_start = T0 + eng_ws, win_end = T0 + eng_we)], carry = 15)
  list(rd = rd, tm = tm, art = ev[bp_source == "有创动脉"]$LOG_ID, fl = FALSE) }
N_ART <- c(R0 = 320L, C = 534L, VDB = 745L)
st3 <- function(H, U, ge = FALSE) if (ge) fifelse(H >= FLAG_MIN, "flag", fifelse(H + U < FLAG_MIN, "noflag", "indet")) else fifelse(H > FLAG_MIN, "flag", fifelse(H + U <= FLAG_MIN, "noflag", "indet"))
LEV <- c("flag", "indet", "noflag")
# ---------- 一对处理（全分辨率 vs 某一聚合）的分解 ----------
decompose <- function(P, win, winD3, art_case, carry, phase, Ef) {
  Sf <- m_segments(P, NULL, win, "spec", carry, art_case); Cf <- m_count(Sf, win)
  IV <- m_d3(P[src == "art"], winD3, phase); Sd <- m_segments_d3_detail(P[src == "cuff"], IV, win, carry); Cd <- m_count(list(seg = Sd$seg, slot = Sd$slot), win)
  ref <- m_segments(P, IV, win, "spec", carry, art_case)$seg                                                    # 核对：带细节版本与冻结函数逐段相同（只报告行数与最大差）
  same <- nrow(ref) == nrow(Sd$seg) && identical(ref$LOG_ID, Sd$seg$LOG_ID) && max(abs(c(ref$a - Sd$seg$a, ref$b - Sd$seg$b, ref$v - Sd$seg$v)), 0) < 1e-9
  if (!same) stop(sprintf("带细节版本与冻结函数不同（carry %s，起点 %s）：行数 %d vs %d", carry, phase, nrow(ref), nrow(Sd$seg)))
  el <- Sd$el[, .(LOG_ID, a, b, med, rec, car, vd = v)]
  # 基本区间：两种处理的全部边界与时间窗端点
  br <- unique(rbind(win[, .(LOG_ID, x = ws)], win[, .(LOG_ID, x = we)], Sf$seg[, .(LOG_ID, x = a)], Sf$seg[, .(LOG_ID, x = b)], el[, .(LOG_ID, x = a)], el[, .(LOG_ID, x = b)]))
  br <- merge(br, win, by = "LOG_ID")[x >= ws & x <= we, .(LOG_ID, x)]; setorder(br, LOG_ID, x)
  E <- br[, .(a = head(x, -1), b = tail(x, -1)), by = LOG_ID][b > a][, `:=`(mid = (a + b) / 2, dur = (b - a) / 60)]
  E[Sf$seg, vf := i.v, on = .(LOG_ID, mid >= a, mid < b)]
  E[el, `:=`(med = i.med, rec = i.rec, car = i.car, vd = i.vd), on = .(LOG_ID, mid >= a, mid < b)]
  for (v in c("vf", "med", "rec", "car", "vd")) if (!v %in% names(E)) E[, (v) := NA_real_]
  cls <- function(v) fifelse(is.na(v), "U", fifelse(v < THR, "B", "N"))
  E[, `:=`(sf = cls(vf), sd = cls(vd))]
  # 原因（全分辨率为 B、聚合后不再是 B 的时间段）
  E[sf == "B" & sd != "B", cause := fcase(!is.na(med) & vd == med & vd >= THR, "b1", !is.na(med) & !is.na(vd) & vd > med & vd >= THR, "b2a",
                                          is.na(med) & !is.na(vd) & vd >= THR, "b2b", is.na(med) & is.na(vd), "b3", default = "b4")]
  # 核对：每台的 B 分钟 = H，U 分钟 = U（两种处理）
  k <- E[, .(Hf = sum(dur[sf == "B"]), Uf = sum(dur[sf == "U"]), Hd = sum(dur[sd == "B"]), Ud = sum(dur[sd == "U"])), by = LOG_ID]
  k <- merge(merge(k, Cf[, .(LOG_ID, H_f = H, U_f = U)], by = "LOG_ID"), Cd[, .(LOG_ID, H_d = H, U_d = U)], by = "LOG_ID")
  stopifnot(nrow(k) == nrow(win), max(abs(c(k$Hf - k$H_f, k$Uf - k$U_f, k$Hd - k$H_d, k$Ud - k$U_d))) < 1e-6)
  # 时间位置：以规格时间窗内第一个、最后一个动脉记录为界的五分钟
  ar <- P[src == "art", .(t1 = min(t), tL = max(t)), by = LOG_ID]; E <- merge(E, ar, by = "LOG_ID", all.x = TRUE)
  E[, pos := fifelse(is.na(t1), "no arterial record", fifelse(mid >= t1 & mid < t1 + D3_LEN, "first window", fifelse(mid >= tL + 60 - D3_LEN & mid < tL + 60, "last window",
               fifelse(mid >= t1 & mid < tL + 60, "middle", "outside arterial monitoring"))))]
  list(E = E, Cf = Cf, Cd = Cd) }
# ---------- 一个人群 ----------
one_pop <- function(pop) {
  L <- load_pop(pop); stopifnot(length(L$art) == N_ART[[pop]])
  W <- m_windows(L$rd, L$tm); rda <- L$rd[LOG_ID %in% L$art]; Wa <- W[LOG_ID %in% L$art]
  win <- m_win(Wa, "spec"); pp <- m_points(rda, win, L$fl); P <- pp$p; art_case <- pp$nrec[src == "art" & n >= ART_MIN_N]$LOG_ID
  winD3 <- if (L$fl) copy(win)[, ws := floor(ws / 60) * 60] else win
  Eng <- m_run(L$rd, W, "eng", "eng", CARRY_ENG, "full", FALSE, FALSE)[LOG_ID %in% win$LOG_ID, .(LOG_ID, eng_H = H)]
  MC <- fread(file.path(RUN1, sprintf("M_%s_cases.csv", pop)), colClasses = list(character = "LOG_ID"))[art == TRUE]
  I4 <- fread(file.path(RUN1, sprintf("M_%s_item4.csv", pop)), encoding = "UTF-8")[子集 == "动脉线"]
  pairs <- list(main = c(carry = 5, phase = 0), p1 = c(5, 1), p2 = c(5, 2), p3 = c(5, 3), p4 = c(5, 4), c15 = c(15, 0))
  R <- lapply(names(pairs), function(nm) { cp <- unname(pairs[[nm]]); d <- decompose(P, win, winD3, art_case, cp[1], cp[2])
    full_key <- sprintf("f_spec_%d_full", cp[1]); agg_key <- if (nm == "c15") "f_spec_15_0" else if (nm == "main") "f_spec_5_0" else sprintf("d3_%d", cp[2])
    m <- merge(MC[, c("LOG_ID", paste0(full_key, c("_H", "_U", "_gt_bound", "_ge_bound")), paste0(agg_key, c("_H", "_U", "_gt_bound", "_ge_bound"))), with = FALSE],
               merge(d$Cf[, .(LOG_ID, Hf = H, Uf = U)], d$Cd[, .(LOG_ID, Hd = H, Ud = U)], by = "LOG_ID"), by = "LOG_ID")
    stopifnot(nrow(m) == N_ART[[pop]], max(abs(c(m[[paste0(full_key, "_H")]] - m$Hf, m[[paste0(full_key, "_U")]] - m$Uf, m[[paste0(agg_key, "_H")]] - m$Hd, m[[paste0(agg_key, "_U")]] - m$Ud))) < 1e-6,
              identical(m[[paste0(full_key, "_gt_bound")]], st3(m$Hf, m$Uf)), identical(m[[paste0(agg_key, "_gt_bound")]], st3(m$Hd, m$Ud)),
              identical(m[[paste0(full_key, "_ge_bound")]], st3(m$Hf, m$Uf, TRUE)), identical(m[[paste0(agg_key, "_ge_bound")]], st3(m$Hd, m$Ud, TRUE)))
    i4 <- function(rule, b) { r <- I4[规则 == rule & 边界 == b]; stopifnot(nrow(r) == 1); c(flag = r$一定标记, indet = r$无法确定, noflag = r$一定不标记) }
    rule_full <- full_key; rule_agg <- if (nm %in% c("main", "c15")) agg_key else sprintf("规格组合，五分钟中位数（起点 %d）", cp[2])
    for (b in c(">15", "≥15")) { ge <- b == "≥15"; sf <- table(factor(st3(m$Hf, m$Uf, ge), LEV)); sdd <- table(factor(st3(m$Hd, m$Ud, ge), LEV))
      stopifnot(identical(as.integer(sf), as.integer(i4(rule_full, b))), identical(as.integer(sdd), as.integer(i4(rule_agg, b)))) }
    c(d, list(m = m, nm = nm)) })
  names(R) <- names(pairs)
  # D 变体（起点 0、沿用 5 分钟）
  Dv <- list(Da = m_d3_any(P[src == "art"], winD3, 0L), Db = m_d3_point(P[src == "art"], winD3, 0L))
  DV <- lapply(names(Dv), function(v) { S <- m_segments(P, Dv[[v]], win, "spec", CARRY_SPEC, art_case); Cv <- m_count(S, win)
    merge(Cv[, .(LOG_ID, Hv = H, Uv = U)], R$main$m[, .(LOG_ID, Hf, Uf)], by = "LOG_ID") }); names(DV) <- names(Dv)
  list(R = R, DV = DV, Eng = Eng, n = length(L$art)) }
# ---------- 汇总表 ----------
q <- function(x) sprintf("%.1f; %.1f (%.1f–%.1f)", mean(x), median(x), quantile(x, .25, names = FALSE), quantile(x, .75, names = FALSE))
PART <- function(pop) file.path(OUT, sprintf(".part_%s.csv", pop))               # 每个人群的汇总先写成一个部分文件；最终表一律由部分文件读回拼成（两次运行走同一路径）
for (pop in c("R0", "C", "VDB")) { message("population ", pop)
  if (file.exists(PART(pop))) next                                                  # 环境错误后原样重跑：已完成的人群不重算
  TAB <- list()
  X <- one_pop(pop); main <- X$R$main; E <- main$E; m <- main$m
  # A：3×3（>15 与 ≥15）
  for (b in c(">15", "≥15")) { ge <- b == "≥15"
    tt <- table(factor(st3(m$Hf, m$Uf, ge), LEV), factor(st3(m$Hd, m$Ud, ge), LEV))
    TAB[[length(TAB) + 1]] <- data.table(pop = pop, part = "A", boundary = b, row = rep(LEV, 3), col = rep(LEV, each = 3), value = as.vector(tt)) }
  # B：时间账目
  pts <- E[, .(min = sum(dur)), by = .(LOG_ID, sf, sd)]
  allc <- CJ(LOG_ID = unique(E$LOG_ID), sf = c("B", "N", "U"), sd = c("B", "N", "U")); pts <- merge(allc, pts, by = c("LOG_ID", "sf", "sd"), all.x = TRUE); pts[is.na(min), min := 0]
  TAB[[length(TAB) + 1]] <- pts[, .(pop = pop, part = "B_transition", boundary = "", row = sf, col = sd, value = sum(min), dist = q(min)), by = .(sf, sd)][, .(pop, part, boundary, row, col, value, dist)]
  lost <- E[sf == "B" & sd != "B"]; tot_lost <- sum(lost$dur)
  cz <- lost[, .(value = sum(dur)), by = cause]; cz <- merge(data.table(cause = c("b1", "b2a", "b2b", "b3", "b4")), cz, by = "cause", all.x = TRUE); cz[is.na(value), value := 0]
  TAB[[length(TAB) + 1]] <- cz[, .(pop = pop, part = "B_cause", boundary = "", row = cause, col = "minutes", value, dist = sprintf("%.1f%% of B→non-B", 100 * value / tot_lost))]
  TAB[[length(TAB) + 1]] <- data.table(pop = pop, part = "B_cause", boundary = "", row = "b2b+b3 (validity rule)", col = "minutes", value = sum(cz[cause %in% c("b2b", "b3")]$value), dist = sprintf("%.1f%% of B→non-B", 100 * sum(cz[cause %in% c("b2b", "b3")]$value) / tot_lost))
  TAB[[length(TAB) + 1]] <- data.table(pop = pop, part = "B_cause", boundary = "", row = "B→non-B total", col = "minutes", value = tot_lost, dist = "")
  TAB[[length(TAB) + 1]] <- data.table(pop = pop, part = "B_cause", boundary = "", row = "non-B→B total (reverse direction)", col = "minutes", value = sum(E[sf != "B" & sd == "B"]$dur), dist = "")
  if (nrow(lost[cause == "b4"])) TAB[[length(TAB) + 1]] <- lost[cause == "b4", .(pop = pop, part = "B_b4_detail", boundary = "", row = sprintf("med %s; rec %s; car %s; v %s", ifelse(is.na(med), "NA", "present"), ifelse(is.na(rec), "NA", "present"), ifelse(is.na(car), "NA", "present"), ifelse(is.na(vd), "NA", ifelse(vd < THR, "<65", ">=65"))), col = "minutes", value = sum(dur), dist = ""), by = .(med_na = is.na(med), rec_na = is.na(rec), car_na = is.na(car), vd_na = is.na(vd))][, .(pop, part, boundary, row, col, value, dist)]
  ps <- lost[cause %in% c("b1", "b2a", "b2b", "b3"), .(value = sum(dur)), by = .(cause, pos)]
  TAB[[length(TAB) + 1]] <- ps[, .(pop = pop, part = "B_position", boundary = "", row = cause, col = pos, value, dist = "")]
  # C：病例层面的归因（全分辨率肯定标记、聚合后不再肯定标记）
  for (b in c(">15", "≥15")) { ge <- b == "≥15"; ids <- m[st3(Hf, Uf, ge) == "flag" & st3(Hd, Ud, ge) != "flag"]$LOG_ID
    if (!length(ids)) { TAB[[length(TAB) + 1]] <- data.table(pop = pop, part = "C", boundary = b, row = "cases (flagged regardless at full resolution, not after aggregation)", col = "", value = 0, dist = ""); next }
    lc <- dcast(lost[LOG_ID %in% ids, .(m = sum(dur)), by = .(LOG_ID, cause)], LOG_ID ~ cause, value.var = "m", fill = 0)
    for (cc in c("b1", "b2a", "b2b", "b3", "b4")) if (!cc %in% names(lc)) lc[, (cc) := 0]
    lc <- merge(m[LOG_ID %in% ids, .(LOG_ID, Hd)], lc, by = "LOG_ID", all.x = TRUE); for (cc in c("b1", "b2a", "b2b", "b3", "b4")) lc[is.na(get(cc)), (cc) := 0]
    rest <- function(h) if (ge) h >= FLAG_MIN else h > FLAG_MIN
    single <- sapply(c("b1", "b2a", "b2b", "b3"), function(cc) rest(lc$Hd + lc[[cc]])); anyone <- rowSums(single) > 0
    allc4 <- rest(lc$Hd + lc$b1 + lc$b2a + lc$b2b + lc$b3); top <- c("b1", "b2a", "b2b", "b3", "b4")[max.col(as.matrix(lc[, .(b1, b2a, b2b, b3, b4)]), ties.method = "first")]
    TAB[[length(TAB) + 1]] <- rbind(data.table(pop = pop, part = "C", boundary = b, row = "cases (flagged regardless at full resolution, not after aggregation)", col = "", value = length(ids), dist = ""),
      data.table(pop = pop, part = "C", boundary = b, row = paste("restored by", c("b1", "b2a", "b2b", "b3"), "alone"), col = "single", value = colSums(single), dist = ""),
      data.table(pop = pop, part = "C", boundary = b, row = c("restored by at least one class alone", "needing two or more classes (b1–b3)", "not restored by b1–b3 together"), col = "single",
                 value = c(sum(anyone), sum(!anyone & allc4), sum(!allc4)), dist = ""),
      data.table(pop = pop, part = "C", boundary = b, row = paste("largest loss:", c("b1", "b2a", "b2b", "b3", "b4")), col = "largest", value = as.vector(table(factor(top, c("b1", "b2a", "b2b", "b3", "b4")))), dist = "")) }
  # D：两个变体
  for (v in names(X$DV)) { d <- merge(X$DV[[v]], X$Eng, by = "LOG_ID"); stopifnot(nrow(d) == X$n)
    tt <- table(factor(st3(d$Hf, d$Uf), LEV), factor(st3(d$Hv, d$Uv), LEV))
    rc <- reclass(d$Hf > FLAG_MIN, d$Hv > FLAG_MIN, d$eng_H, NBOOT, SEED_U30 + match(v, names(X$DV)))
    TAB[[length(TAB) + 1]] <- rbind(data.table(pop = pop, part = paste0("D_", v), boundary = ">15", row = rep(LEV, 3), col = rep(LEV, each = 3), value = as.vector(tt), dist = ""),
      data.table(pop = pop, part = paste0("D_", v), boundary = ">15", row = c("states (variant): flag", "states (variant): indet", "states (variant): noflag"), col = "", value = as.vector(table(factor(st3(d$Hv, d$Uv), LEV))), dist = ""),
      data.table(pop = pop, part = paste0("D_", v), boundary = ">15", row = "net difference in flagged proportion (95% CI)", col = "", value = rc$net_diff, dist = sprintf("%.4f to %.4f", rc$net_lo, rc$net_hi))) }
  # 范围：起点 1–4 与沿用 15 分钟的一对
  for (nm in c("p1", "p2", "p3", "p4", "c15")) { Z <- X$R[[nm]]; mm <- Z$m; EE <- Z$E; lz <- EE[sf == "B" & sd != "B"]
    tt <- table(factor(st3(mm$Hf, mm$Uf), LEV), factor(st3(mm$Hd, mm$Ud), LEV))
    cz2 <- sapply(c("b1", "b2a", "b2b", "b3", "b4"), function(cc) sum(lz[cause == cc]$dur))
    TAB[[length(TAB) + 1]] <- rbind(data.table(pop = pop, part = paste0("R_", nm), boundary = ">15", row = rep(LEV, 3), col = rep(LEV, each = 3), value = as.vector(tt), dist = ""),
      data.table(pop = pop, part = paste0("R_", nm), boundary = "", row = names(cz2), col = "minutes", value = unname(cz2), dist = "")) }
  rm(X); invisible(gc())
  P <- rbindlist(TAB, fill = TRUE); P[is.na(dist), dist := ""]; P[, value := round(value, 6)]; fwrite(P, PART(pop)) }
T <- rbindlist(lapply(c("R0", "C", "VDB"), function(p) fread(PART(p), colClasses = list(character = c("pop", "part", "boundary", "row", "col", "dist")), encoding = "UTF-8")), fill = TRUE)
T[is.na(dist), dist := ""]
T[, value := round(value, 6)]
fwrite(T, file.path(OUT, "U30_tables.csv"))
writeLines(c("U30 done", sprintf("rows %d", nrow(T))), file.path(OUT, "U30_done.txt"))
message("U30 written: ", nrow(T), " rows")
