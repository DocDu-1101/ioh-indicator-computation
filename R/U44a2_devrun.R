# ============================================================
# U44a2：开发集试运行（夜间指令 `夜间任务_20261031_U44a与开发集试运行_给ClaudeCode的指令.md` 第 2 节；方案草案第 6 稿第 6 节）
#   只做程序检查、资源估计与两项可行性计数；不报告开发集上的任何指标（分类转移、错误率、1 分钟以外的不覆盖率、H − Href、不可判定比例等）。
#   计时需要的中间结果只放 derived_local/U44a2/<运行>/，不进 git。只用暴露数据，不读结局，不用口令；不冻结 U44；不在研究队列上生成遮挡
#   参考 = 开发集：U35 MOVER 分析人群中研究队列以外患者的动脉线病例，按 LOG_ID 排序的前 100 例（U43 计时用的同一批），按第 6 稿的合格条件筛选
#   供体 = 第 6 稿的缺失模式来源（与 U43 相同）；研究队列只算可行性计数 (a)（只用时间窗与监测期的长度）
#   场景 S0、S1、S2、S2 平移、S2b、S2c、S3、S4；六个沿用上限；R = 20。读数据的函数取自 tag v3-prereal-freeze-r2（同 U43），计时函数取自 u42-d3fix-code-r1（R/U44_lib.R）
#   1 分钟上限下任何一个场景有一例不覆盖：停下，只报告这一点（方案第 3 节）
#   用法：Rscript R/U44a2_devrun.R <run1|run2> → output_safe/U44a2_runs/<运行>/U44a2_devrun.md（<11 隐藏）、hashes.txt、U44a2_resources.md（用时与内存，不参与比较）；
#         manuscript/_supp_parts/U44a2_runs/<运行>/U44a2_devrun_exact.md
# ============================================================
RUN <- commandArgs(TRUE)[1]; stopifnot(RUN %in% c("run1", "run2"))
FZ <- tempfile("u44a2_frozen_"); dir.create(FZ)
FILES <- c("config.R", "U_moduleA_engine.R", "U_vitaldb_prep.R", "R_exposure_engine.R", "U_retry.R", "U9_tools.R", "U9b_lib.R", "U10_outcome_guard.R", "U10_T5_lib.R",
           "U11_gamma.R", "U12_lib.R", "R/U28_lib_m.R", "R/U28_data.R")
for (f in FILES) { dir.create(dirname(file.path(FZ, f)), recursive = TRUE, showWarnings = FALSE)
  stopifnot(system2("git", c("show", paste0("v3-prereal-freeze-r2:", f)), stdout = file.path(FZ, f)) == 0, file.size(file.path(FZ, f)) > 0) }
for (f in FILES) source(file.path(FZ, f), encoding = "UTF-8")
source(file.path("R", "U44_lib.R")); FZ2 <- u44_source_frozen()                     # 计时函数换成 u42-d3fix-code-r1 的版本（与冻结版本只差不用的 m_segments_d3）
suppressPackageStartupMessages(library(arrow))
R_DEV <- 20L; DD <- file.path(LOCAL_DIR, "U44a2", RUN); dir.create(file.path(DD, "cache"), recursive = TRUE, showWarnings = FALSE)
OS <- file.path(OUT_DIR, "U44a2_runs", RUN); EXD <- file.path("manuscript", "_supp_parts", "U44a2_runs", RUN); for (d in c(OS, EXD)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
ck <- function(name, expr) { f <- file.path(DD, "cache", paste0(name, ".rds")); if (file.exists(f)) return(readRDS(f)); v <- expr; saveRDS(v, f); v }   # 断点（同 U43）
RES <- list(); res_add <- function(step, sec, mb, rows = NA_real_, bytes = NA_real_) RES[[length(RES) + 1L]] <<- data.table(step = step, sec = sec, peak_mb = mb, rows = rows, bytes = bytes)
tic <- function() { invisible(gc(reset = TRUE)); proc.time()[["elapsed"]] }; toc <- function(t0) c(sec = proc.time()[["elapsed"]] - t0, mb = sum(gc()[, 6]))
msg <- function(...) message(format(Sys.time(), "%H:%M:%S"), " U44a2 ", ...)
PI <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "MRN"), colClasses = "character", showProgress = FALSE), by = "LOG_ID")   # 患者编号只在内存中

# ---------- 1 研究队列：只算合格与所需长度（可行性计数 (a)；同 U43 第 1 节的读法） ----------
COH <- list(); MRN_COH <- character()
for (pop in c("C", "R0", "VDB")) { s1 <- ck(paste0("coh_", pop), {
  if (pop == "C") { d <- load_C(); ids <- d$LOG_ID; rd <- m_readings_mover(raw_C(ids)); it <- info_times(ids); tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e)
    art <- d[art == 1]$LOG_ID; fl <- TRUE; pid <- PI[LOG_ID %in% ids]$MRN }
  if (pop == "R0") { a <- r0_ids(); ids <- a$LOG_ID; rd <- m_readings_mover(raw_R0(ids)); it <- info_times(ids); tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e)
    art <- a[bp_source == "有创动脉"]$LOG_ID; fl <- TRUE; pid <- a$MRN }
  if (pop == "VDB") { v <- vdb_main(); rd <- m_readings_vitaldb(v$rd); tm <- m_tm_vitaldb(v$cs$caseid, v$cs$casestart, v$cs$caseend, v$cs$anestart, v$cs$aneend)
    T0 <- as.POSIXct("2000-01-01", tz = "UTC")
    ev <- bp_metrics(rd[, .(LOG_ID, t = T0 + t, map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))], tm[!is.na(eng_ws), .(LOG_ID, win_start = T0 + eng_ws, win_end = T0 + eng_we)], carry = 15)
    art <- ev[bp_source == "有创动脉"]$LOG_ID; fl <- FALSE; pid <- character() }
  stopifnot(length(art) == c(C = 534L, R0 = 320L, VDB = 745L)[[pop]])
  W <- m_windows(rd, tm); win <- m_win(W, "spec")[LOG_ID %in% art]
  pp <- m_points(rd[LOG_ID %in% art], win, fl)$p[src == "art"]
  rf <- u44_reference(pp[, .(LOG_ID, t, map)])$ref[eligible == TRUE]
  x <- merge(rf[, .(LOG_ID, we, len, Href)], win[, .(LOG_ID, sws = ws)], by = "LOG_ID")[, .(pop = pop, LOG_ID, need = (we - floor(sws / 60) * 60) / 60, len, flag = Href > 15)]
  rm(rd, tm, W, win, pp); invisible(gc()); list(x = x, pid = pid) })
  COH[[pop]] <- s1$x; MRN_COH <- c(MRN_COH, s1$pid); msg("cohort ", pop, " done") }
MRN_COH <- unique(MRN_COH); COH <- rbindlist(COH)

# ---------- 2 病例池：供体与开发集（同 U43 第 2 节的读法） ----------
EXC <- c("x_anes", "x_asa", "x_base", "x_labor", "x_proc", "x_card", "x_tx", "nospec", "nospec2")
u35_pool <- function(db) { R1d <- file.path(LOCAL_DIR, "U35", "run1"); pop <- fread(file.path(R1d, sprintf("%s_pop.csv", db)), colClasses = list(character = "LOG_ID"))
  cs <- rbindlist(lapply(sort(list.files(file.path(R1d, db), "^c_.*[.]csv$", full.names = TRUE)), function(f) fread(f, colClasses = list(character = "LOG_ID"))))
  x <- merge(pop, cs, by = "LOG_ID"); x[, `:=`(nospec = !spec_def, nospec2 = spec_def & !spec_def2)]; keep <- !Reduce(`|`, lapply(EXC, function(k) x[[k]])); x[keep] }
PM <- u35_pool("MOVER"); stopifnot(nrow(PM) == 49956L); PM <- merge(PM, PI[, .(LOG_ID, MRN)], by = "LOG_ID", all.x = TRUE)
DON <- PM[art == FALSE & !(MRN %in% MRN_COH)]; DEVID <- head(sort(PM[art == TRUE & !(MRN %in% MRN_COH)]$LOG_ID), 100)
stopifnot(nrow(DON) == 38024L, length(DEVID) == 100L)
ALL <- rbind(DON[, .(LOG_ID, chunk, dev = FALSE)], PM[LOG_ID %in% DEVID, .(LOG_ID, chunk, dev = TRUE)]); it_all <- info_times(ALL$LOG_ID)
t0 <- tic(); DAT <- list(); CHS <- sort(unique(ALL$chunk))
for (k in CHS) { kk <- as.character(k); DAT[[kk]] <- ck(paste0("pool_", kk), { ids <- ALL[chunk == k]$LOG_ID; dv <- ALL[chunk == k & dev == TRUE]$LOG_ID
  raw <- rbindlist(lapply(Sys.glob(file.path(LOCAL_DIR, "U9b_flow", "*", paste0("bucket=", k), "*.parquet")), function(p) as.data.table(read_parquet(p))), fill = TRUE)
  if ("bucket" %in% names(raw)) raw[, bucket := NULL]; raw <- raw[LOG_ID %in% ids]
  it <- it_all[LOG_ID %in% ids]; tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e); rd <- m_readings_mover(raw); rm(raw)
  W <- m_windows(rd, tm); win <- m_win(W, "spec"); p <- m_points(rd, win, TRUE)$p
  r <- list(dpts = p[src == "cuff" & !(LOG_ID %in% dv), .(DID = LOG_ID, t, map)], dwin = win[!(LOG_ID %in% dv), .(DID = LOG_ID, ws, we)],
            vpts = p[src == "art" & LOG_ID %in% dv, .(LOG_ID, t, map)], vwin = win[LOG_ID %in% dv, .(LOG_ID, sws = ws)])
  rm(rd, W, win, p); invisible(gc()); r }); msg("pool chunk ", kk, " (", match(k, CHS), "/", length(CHS), ")") }
DPTS <- rbindlist(lapply(DAT, `[[`, "dpts")); DWIN <- rbindlist(lapply(DAT, `[[`, "dwin")); VPTS <- rbindlist(lapply(DAT, `[[`, "vpts")); VWIN <- rbindlist(lapply(DAT, `[[`, "vwin")); rm(DAT); invisible(gc())
DWIN <- DWIN[DID %in% DON$LOG_ID]; DPTS <- DPTS[DID %in% DWIN$DID]; z <- toc(t0); res_add("读入病例池（供体与开发集）", z[["sec"]], z[["mb"]], nrow(DPTS))
# 可行性计数 (b)：供体袖带点中相邻两个读数数值相同的比例（同 U43 中 VitalDB 的算法：同一病例按时间排序，相邻两点的数值相同），全体与按阶段（按前一个点的位置）
setorder(DPTS, DID, t); EQ <- merge(DPTS, DWIN, by = "DID")
EQ[, same := shift(map, type = "lead") == map, by = DID]; EQ <- EQ[!is.na(same)]
EQ[, ph := fifelse(pmax(t, ws) < ws + 900, "前 15 分钟", fifelse(pmax(t, ws) >= we - 900, "后 15 分钟", "中间"))]
FB <- rbind(EQ[, .(ph = "全部", n = .N, same = mean(same))], EQ[, .(n = .N, same = mean(same)), by = ph]); rm(EQ); invisible(gc())

# ---------- 3 参考（开发集）与供体 ----------
RF <- u44_reference(VPTS); REF <- RF$ref[eligible == TRUE]; R1 <- RF$R1[LOG_ID %in% REF$LOG_ID]; P <- VPTS[LOG_ID %in% REF$LOG_ID]
SWS <- VWIN[LOG_ID %in% REF$LOG_ID]; NEED <- merge(REF[, .(LOG_ID, we)], SWS, by = "LOG_ID")[, .(LOG_ID, need = (we - floor(sws / 60) * 60) / 60)]
CAND <- u44_candidates(NEED, DWIN); DIV <- u44_donor_intervals(DPTS, DWIN); POP <- DIV[, .(cls, len, cens)]
msg("reference: ", nrow(REF), " eligible of ", nrow(RF$ref))

# ---------- 4 遮挡表（只存参数；S2b 存取点的分钟） ----------
t0 <- tic(); MK <- list()
MK$S0 <- data.table(LOG_ID = sort(REF$LOG_ID), draw = "0"); MK$S1 <- u44_gen_S1(REF); MK$S2 <- u44_gen_S2(REF$LOG_ID, CAND, NEED, R = R_DEV); MK$S2s <- MK$S2
S2M <- u44_expand("S2", MK$S2, REF, P, R1, spec_ws = SWS, donor_pts = DPTS, donor_win = DWIN)
B2 <- u44_gen_S2b(MK$S2, REF, R1, S2M[, .(LOG_ID, draw = as.integer(draw), m)], copy(DIV), POP); MK$S2b <- B2$minutes; MK$S2c <- u44_gen_S2c(B2$minutes)
MK$S3 <- u44_gen_S3(REF, R = R_DEV); z <- toc(t0)
for (s in names(MK)) fwrite(MK[[s]], file.path(DD, sprintf("mask_%s.csv", s)), eol = "\n")
HASH <- data.table(file = sprintf("mask_%s.csv", names(MK)), sha256 = vapply(names(MK), function(s) digest::digest(file = file.path(DD, sprintf("mask_%s.csv", s)), algo = "sha256"), ""),
                   rows = vapply(MK, nrow, 1L), bytes = vapply(names(MK), function(s) file.size(file.path(DD, sprintf("mask_%s.csv", s))), 1))
res_add("生成遮挡表（全部场景）", z[["sec"]], z[["mb"]], sum(HASH$rows), sum(HASH$bytes)); msg("masks done")

# ---------- 5 计算：每个场景 × 六个沿用上限（读遮挡表文件） ----------
CHK <- list(); STOP <- character()
for (s in c("S0", "S1", "S2", "S2s", "S2b", "S2c", "S3")) { t0 <- tic()
  par <- fread(file.path(DD, sprintf("mask_%s.csv", s)), colClasses = list(character = intersect(c("LOG_ID", "draw", "DID"), names(MK[[s]]))))
  stopifnot(u44_sha(par) == HASH[file == sprintf("mask_%s.csv", s)]$sha256)
  pts <- u44_expand(s, par, REF, P, R1, spec_ws = SWS, donor_pts = DPTS, donor_win = DWIN); win <- u44_windows(par, REF)
  res <- u44_compute(pts, win, U44$CARRIES); z <- toc(t0)
  fwrite(res, file.path(DD, sprintf("res_%s.csv", s)), eol = "\n"); res_add(sprintf("计算 %s（六个上限）", s), z[["sec"]], z[["mb"]], nrow(pts))
  x <- merge(res, REF[, .(LOG_ID, Href, ws, we)], by = "LOG_ID")
  cv1 <- x[carry == 1, all(H <= Href + 1e-9 & Href <= H + U + 1e-9)]; if (!isTRUE(cv1)) STOP <- c(STOP, s)
  CHK[[s]] <- data.table(scen = s, n_case = uniqueN(x$LOG_ID), n_draw = nrow(win), cov1 = cv1,
    s0 = if (s == "S0") x[carry >= 2, all(abs(H - Href) < 1e-9 & U < 1e-9)] else NA,
    inwin = all(pts$m >= REF$ws[match(pts$LOG_ID, REF$LOG_ID)] & pts$m < REF$we[match(pts$LOG_ID, REF$LOG_ID)]))
  if (s == "S2c") { nb <- MK$S2b[, .(n = .N), by = .(LOG_ID, draw = as.character(draw))]; nc <- pts[, .(n2 = .N), by = .(LOG_ID, draw)]
    CHK$pair <- merge(nb, nc, by = c("LOG_ID", "draw"), all = TRUE)[, .(n_pairs = .N, same = all(!is.na(n) & !is.na(n2) & n == n2))] }
  rm(pts, res, x); invisible(gc()); msg("compute ", s, " done") }
t0 <- tic(); S4 <- if (!length(STOP)) u44_S4(P, REF[Href > 15]) else NULL; z <- toc(t0)
if (!is.null(S4)) { fwrite(S4, file.path(DD, "res_S4.csv"), eol = "\n"); res_add("计算 S4（5 分钟上限，参考标记病例）", z[["sec"]], z[["mb"]], nrow(S4)) }
RFILES <- c(sprintf("res_%s.csv", c("S0", "S1", "S2", "S2s", "S2b", "S2c", "S3")), if (!is.null(S4)) "res_S4.csv")
HASH <- rbind(HASH, data.table(file = RFILES, sha256 = vapply(RFILES, function(f) digest::digest(file = file.path(DD, f), algo = "sha256"), ""), rows = NA_integer_,
                                bytes = vapply(RFILES, function(f) file.size(file.path(DD, f)), 1)))

# ---------- 6 可行性计数 (a)：三个研究队列的合格参考病例的供体候选 ----------
DW <- sort(DWIN[, (we - ws) / 60]); COH[, cand := length(DW) - findInterval(need - 1e-9, DW)]          # 窗长 ≥ 所需长度的供体数
FA <- COH[, .(n = .N, n_flag = sum(flag), lt200 = sum(cand < 200), zero = sum(cand == 0), min_cand = min(cand), med_need = median(need), med_len = median(len)), by = pop]

# ---------- 7 报告（不含任何指标） ----------
build <- function(mask) { cn <- function(v) { v <- round(v); if (mask && v >= 1 && v <= 10) "<11" else format(v, big.mark = ",", trim = TRUE) }; yn <- function(b) if (isTRUE(b)) "是" else if (isFALSE(b)) "**否**" else "—"
  C <- rbindlist(CHK[setdiff(names(CHK), "pair")], fill = TRUE); dl <- REF[, (we - ws) / 60]
  L <- c("## 1. 人群", "", sprintf("- 开发集 %s 例（U43 计时用的同一批）；按第 6 稿的合格条件（U_R1 = 0、监测期 ≥60 分钟）合格 %s 例，其中参考标记（Href > 15）%s 例。合格病例的监测期中位数 %.1f 分钟。",
                                     cn(nrow(RF$ref)), cn(nrow(REF)), cn(sum(REF$Href > 15)), median(dl)),
    sprintf("- 不合格 %s 例：U_R1 > 0 %s 例，监测期 <60 分钟（U_R1 = 0）%s 例，动脉点少于 2 个 %s 例。", cn(nrow(RF$ref) - nrow(REF)), cn(RF$ref[n_pts >= 2 & U_R1 > 0, .N]), cn(RF$ref[n_pts >= 2 & U_R1 == 0 & len < 60, .N]), cn(RF$ref[n_pts < 2, .N])),
    sprintf("- 供体（第 6 稿的缺失模式来源，与 U43 相同）：%s 台，袖带点 %s 个；R = %d。", cn(nrow(DWIN)), cn(nrow(DPTS)), R_DEV), "",
    "## 2. 程序检查", "")
  if (length(STOP)) return(c(L, sprintf("**1 分钟上限下有不覆盖的场景：%s。按方案第 3 节停下，先查前提和实现，不报告其他结果。**", paste(STOP, collapse = "、"))))
  L <- c(L, "| 场景 | 病例 | 抽样（病例 × 抽样） | 1 分钟上限下每个抽样都覆盖 | S0：2–15 分钟上限下逐例 H = Href、U = 0 | 保留的读数都落在监测期内 |", "|---|---|---|---|---|---|",
    sprintf("| %s | %s | %s | %s | %s | %s |", C$scen, vapply(C$n_case, cn, ""), vapply(C$n_draw, cn, ""), vapply(C$cov1, yn, ""), vapply(C$s0, yn, ""), vapply(C$inwin, yn, "")), "",
    sprintf("- S2b 与配对的 S2c：%s 对，每对的读数数目相同：%s。", cn(CHK$pair$n_pairs), yn(CHK$pair$same)),
    sprintf("- S2b 中「全体中也没有长于 c 的间隔、停止取点」的次数：%s（共 %s 个抽样）。", cn(sum(B2$stops$stopped)), cn(nrow(B2$stops))),
    sprintf("- 平移：δ ≥ 0：%s（δ 的范围 %d–%d 分钟）；S2 平移版本保留的供体读数都落在监测期内：%s。", yn(all(MK$S2$delta >= 0)), min(MK$S2$delta), max(MK$S2$delta), yn(C[scen == "S2s"]$inwin)),
    sprintf("- 开发集的供体候选：不足 200 个的参考病例 %s 例，一个也没有的 %s 例。", cn(sum(CAND[, .(n_ok = n_ok[1]), by = LOG_ID]$n_ok < 200)), cn(sum(CAND[, .(z = zero[1]), by = LOG_ID]$z))),
    sprintf("- S4：计算了 %s 例参考标记病例（只记录是否完成，不报告结果）。", cn(if (is.null(S4)) 0 else nrow(S4))),
    "- 遮挡表与结果文件的 SHA-256 见同目录的 `hashes.txt`；两次独立运行逐字节相同的核对写在 `output_safe/U44a2_devrun.md`。", "",
    "## 3. 可行性计数", "", "**(a) 三个研究队列的合格参考病例的供体候选**（窗长不短于所需长度的供体；所需长度 = 监测期末端 − ⌊规格时间窗起点⌋；只用时间窗与监测期的长度）：", "",
    "| 队列 | 合格参考病例 | 其中参考标记 | 所需长度中位数，分钟 | 候选不足 200 个 | 候选为 0 | 候选数的最小值 |", "|---|---|---|---|---|---|---|",
    sprintf("| %s | %s | %s | %.1f | %s | %s | %s |", c(C = "确认队列", R0 = "发现队列", VDB = "VitalDB")[FA$pop], vapply(FA$n, cn, ""), vapply(FA$n_flag, cn, ""), FA$med_need, vapply(FA$lt200, cn, ""), vapply(FA$zero, cn, ""), vapply(FA$min_cand, cn, "")), "",
    "**(b) 缺失模式来源的袖带点中，相邻两个读数数值相同的比例**（算法同 U43 中 VitalDB 的 0.0%：同一病例按时间排序，相邻两点的数值相同；阶段按前一个点在规格时间窗中的位置）：", "",
    "| 阶段 | 相邻点对 | 数值相同的比例 |", "|---|---|---|", sprintf("| %s | %s | %.1f%% |", FB$ph, vapply(FB$n, cn, ""), 100 * FB$same), "",
    "按方案第 6 节，开发集上只做程序检查、运行时间与 R 规则的可行性；本报告不含开发集上的任何指标。")
  L }
writeLines(c(sprintf("# U44a2 开发集试运行（%s；output_safe 版：计数 1–10 显示为 <11）", RUN), "", build(TRUE)), file.path(OS, "U44a2_devrun.md"), useBytes = TRUE)
writeLines(c(sprintf("**U44a2 development-set trial run (%s; exact counts).**", RUN), "", build(FALSE)), file.path(EXD, "U44a2_devrun_exact.md"), useBytes = TRUE)
writeLines(sprintf("%s  %s  rows=%s  bytes=%.0f", HASH$sha256, HASH$file, ifelse(is.na(HASH$rows), "—", HASH$rows), HASH$bytes), file.path(OS, "hashes.txt"), useBytes = TRUE)
RS <- rbindlist(RES); writeLines(c(sprintf("# U44a2 资源（%s；用时与峰值内存随机器状态变化，不参与两次运行的比较）", RUN), "", "| 步骤 | 用时，秒 | 峰值内存（R 的 gc 最大使用量），MB | 行数 | 文件大小，字节 |", "|---|---|---|---|---|",
  sprintf("| %s | %.1f | %.0f | %s | %s |", RS$step, RS$sec, RS$peak_mb, ifelse(is.na(RS$rows), "—", format(RS$rows, big.mark = ",")), ifelse(is.na(RS$bytes), "—", format(RS$bytes, big.mark = ","))), "",
  sprintf("开发集：合格 %d 例，参考标记 %d 例，监测期中位数 %.1f 分钟，R = %d。", nrow(REF), sum(REF$Href > 15), median(REF[, (we - ws) / 60]), R_DEV)), file.path(OS, "U44a2_resources.md"), useBytes = TRUE)
fwrite(RS, file.path(OS, "resources.csv")); fwrite(FA, file.path(OS, "feasibility.csv"))   # 只有汇总数
fwrite(data.table(n_elig = nrow(REF), n_flag = sum(REF$Href > 15), med_len = median(REF[, (we - ws) / 60]), R = R_DEV), file.path(OS, "devparams.csv"))
if (length(STOP)) quit(status = 3)
cat("U44a2", RUN, "done\n")
