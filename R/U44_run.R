# ============================================================
# U44b 正式驱动：记录遮挡压力测试（方案第 7 稿 protocol/U44_plan.md，tag u44-plan-r1；呈现约定 protocol/U44_presentation_commitment.md，tag u44-present-r1；
#   U44b 指令第 2–4 节与 U44b_补充_20261101.md 第 2、3 条）
#   只用暴露数据；不读任何结局，不用口令。读数据的函数取自 tag v3-prereal-freeze-r2（同 U43、U44a2），计时函数取自 u42-d3fix-code-r1（R/U44_lib.R）
#   用法：Rscript R/U44_run.R <precheck|run1|run2>
#     precheck（指令第 2.3 节）：读入一次病例池；开发集（R = 20）不分批与每批 10 例各运行一次，比较遮挡表与结果（必须逐字节相同），
#       并与 U44a2（tag u44-devrun-r1）的 SHA-256 对照；复查 U44a2 的程序检查。只报告这些检查 → output_safe/U44b_precheck.md
#     run1、run2（指令第 3 节）：三个研究队列，每批 50 例 → output_safe/U44_runs/<运行>/U44_results.md（计数 1–10 显示为 <11）、hashes.txt、resources.csv；
#       精确数版 manuscript/_supp_parts/U44_runs/<运行>/U44_results_exact.md。报告第一行只写运行标记；两次运行的比较与正式文件由 R/U44_finalize.R 完成
#   停止条件（方案第 8 节；补充第 3 条）：1 分钟上限下任何场景有一个抽样不覆盖 Href；S0 在 2–15 分钟上限下有一例与参考不同；任何抽样违反沿用上限的单调性；
#     面板 B 的 5 与 15 分钟没有重现已报告的数字 → 只写停止报告（不报告任何结果），退出码 3。合格数、参考标记数或 R 与方案不同 → 退出码 4
#   中间结果（含病例编号）只放 derived_local/U44/<运行>/，不进 git；断点：读数据的缓存，以及每批的存盘（遮挡参数、结果、随机数状态）
#   报告只写数字和程序事实，不写判读（指令第 0 节第 7 条）
# ============================================================
MODE <- commandArgs(TRUE)[1]; stopifnot(MODE %in% c("precheck", "run1", "run2"))
FZ <- tempfile("u44_frozen_"); dir.create(FZ)
FILES <- c("config.R", "U_moduleA_engine.R", "U_vitaldb_prep.R", "R_exposure_engine.R", "U_retry.R", "U9_tools.R", "U9b_lib.R", "U10_outcome_guard.R", "U10_T5_lib.R",
           "U11_gamma.R", "U12_lib.R", "R/U28_lib_m.R", "R/U28_data.R")
for (f in FILES) { dir.create(dirname(file.path(FZ, f)), recursive = TRUE, showWarnings = FALSE)
  stopifnot(system2("git", c("show", paste0("v3-prereal-freeze-r2:", f)), stdout = file.path(FZ, f)) == 0, file.size(file.path(FZ, f)) > 0) }
for (f in FILES) source(file.path(FZ, f), encoding = "UTF-8")
source(file.path("R", "U44_lib.R")); source(file.path("R", "U44_report.R")); FZ2 <- u44_source_frozen()                     # 计时函数换成 u42-d3fix-code-r1 的版本（与冻结版本只差不用的 m_segments_d3）
suppressPackageStartupMessages(library(arrow))
DD <- file.path(LOCAL_DIR, "U44", MODE); dir.create(file.path(DD, "cache"), recursive = TRUE, showWarnings = FALSE)
OS <- file.path(OUT_DIR, "U44_runs", MODE); EXD <- file.path("manuscript", "_supp_parts", "U44_runs", MODE); dir.create(OS, recursive = TRUE, showWarnings = FALSE)
if (MODE != "precheck") dir.create(EXD, recursive = TRUE, showWarnings = FALSE)
ck <- function(name, expr) { f <- file.path(DD, "cache", paste0(name, ".rds")); if (file.exists(f)) return(readRDS(f)); v <- expr; tf <- paste0(f, ".tmp"); saveRDS(v, tf); stopifnot(file.rename(tf, f)); v }
RES <- list(); res_add <- function(step, sec, mb) RES[[length(RES) + 1L]] <<- data.table(step = step, sec = sec, peak_mb = mb)
tic <- function() { invisible(gc(reset = TRUE)); proc.time()[["elapsed"]] }; toc <- function(t0) c(sec = proc.time()[["elapsed"]] - t0, mb = sum(gc()[, 6]))
msg <- function(...) message(format(Sys.time(), "%H:%M:%S"), " U44 ", MODE, " ", ...)
steplog <- function(prefix) { t0 <- tic(); function(s) { z <- toc(t0); res_add(paste(prefix, s), z[["sec"]], z[["mb"]]); msg(prefix, " ", s, " done"); t0 <<- tic() } }
stop_report <- function(code, lines) { writeLines(c(sprintf("# U44 停止（%s）", MODE), "", lines, "", "按方案第 8 节（以及 U44b 补充第 3 条），触发停止条件时不报告任何结果，先报告原因。"),
  file.path(OS, "U44_stop.md"), useBytes = TRUE); msg("STOP: ", paste(lines, collapse = " / ")); quit(save = "no", status = code) }
writecsv <- function(x, f) { fwrite(x, f, eol = "\n"); digest::digest(file = f, algo = "sha256") }
PI <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "MRN"), colClasses = "character", showProgress = FALSE), by = "LOG_ID")   # 患者编号只在内存中

# ---------- 1 研究队列 ----------
# 正式运行：读数、规格时间窗、面板 B（六个上限，全部病例）、动脉点、参考与合格；开发集核对只需研究队列的患者（供体与开发集要排除他们，同 U43、U44a2）
COH <- list()
if (MODE == "precheck") { MRN_COH <- unique(c(PI[LOG_ID %in% load_C()$LOG_ID]$MRN, r0_ids()$MRN)) } else {
  t0 <- tic()
  for (pop in POPS) { COH[[pop]] <- ck(paste0("coh_", pop), {
    if (pop == "C") { d <- load_C(); ids <- d$LOG_ID; rd <- m_readings_mover(raw_C(ids)); it <- info_times(ids); tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e)
      art <- d[art == 1]$LOG_ID; fl <- TRUE; per <- PI[LOG_ID %in% ids, .(LOG_ID, pid = MRN)] }
    if (pop == "R0") { a <- r0_ids(); ids <- a$LOG_ID; rd <- m_readings_mover(raw_R0(ids)); it <- info_times(ids); tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e)
      art <- a[bp_source == "有创动脉"]$LOG_ID; fl <- TRUE; per <- a[, .(LOG_ID, pid = MRN)] }
    if (pop == "VDB") { v <- vdb_main(); rd <- m_readings_vitaldb(v$rd); tm <- m_tm_vitaldb(v$cs$caseid, v$cs$casestart, v$cs$caseend, v$cs$anestart, v$cs$aneend)
      T0 <- as.POSIXct("2000-01-01", tz = "UTC")
      ev <- bp_metrics(rd[, .(LOG_ID, t = T0 + t, map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))], tm[!is.na(eng_ws), .(LOG_ID, win_start = T0 + eng_ws, win_end = T0 + eng_we)], carry = 15)
      art <- ev[bp_source == "有创动脉"]$LOG_ID; fl <- FALSE
      sj <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "subjectid"), na.strings = NA_STRINGS); per <- sj[, .(LOG_ID = as.character(caseid), pid = as.character(subjectid))][LOG_ID %in% as.character(v$cs$caseid)] }
    stopifnot(length(art) == c(C = 534L, R0 = 320L, VDB = 745L)[[pop]])
    W <- m_windows(rd, tm); win <- m_win(W, "spec")
    PB <- u44_panelB(rd, W, fl, art)                                                   # 面板 B：登记的规格组合，六个上限
    pp <- m_points(rd[LOG_ID %in% art], win[LOG_ID %in% art], fl)$p[src == "art", .(LOG_ID, t, map)]
    RF <- u44_reference(pp); el <- RF$ref[eligible == TRUE]$LOG_ID; setorder(pp, LOG_ID, t)
    gap <- pp[, .(maxgap_art = if (.N >= 2) max(diff(t)) / 60 else NA_real_), by = LOG_ID]   # 动脉读数的最长间隔（每分钟一个点；分钟）
    n_case <- uniqueN(tm$LOG_ID); rm(rd, tm, W); invisible(gc())
    list(PB = PB, P = pp[LOG_ID %in% el], ref_all = RF$ref, R1 = RF$R1[LOG_ID %in% el], art = art, win_art = win[LOG_ID %in% art], gap = gap,
         per = per[LOG_ID %in% art], pid_all = if (pop == "VDB") character() else unique(per$pid), n_case = n_case) })
    msg("cohort ", pop, " done") }
  z <- toc(t0); res_add("读入三个研究队列（含面板 B）", z[["sec"]], z[["mb"]])
  MRN_COH <- unique(unlist(lapply(COH, `[[`, "pid_all")))
  # 面板 B 的程序检查（停止条件）：5 与 15 分钟两点重现登记的模块 M（U29，U42 更正后的版本）第 4 项。output_safe 版中 <11 的格子按 1–10 核对，另与精确数版逐格核对
  F_SAFE <- file.path(OUT_DIR, "U42", "J1", "output_safe", "U29_results_d3fix.md"); F_EXACT <- file.path("manuscript", "_supp_parts", "U29_results_exact.md")
  HEADS <- c(R0 = "### R0（MOVER 胃肠肿瘤，n = 730）", C = "### 人群 C（MOVER，n = 1,690）", VDB = "### VitalDB（主要人群，n = 1,363）")
  RULES <- data.table(rule = c("规格组合", "规格组合", "规格组合", "f_spec_15_full"), sub = c("全部", "动脉线", "其他", "动脉线"), carry = c(5, 5, 5, 15))
  pb_rep <- function(file) { L <- readLines(file, encoding = "UTF-8")
    rbindlist(lapply(POPS, function(p) { i0 <- match(HEADS[[p]], L); stopifnot(!is.na(i0)); nx <- which(grepl("^### ", L) & seq_along(L) > i0)[1]
      rbindlist(lapply(seq_len(nrow(RULES)), function(k) rbindlist(lapply(c(">15", "≥15"), function(b) { pre <- sprintf("| %s | %s | %s |", RULES$rule[k], RULES$sub[k], b)
        j <- i0 - 1L + which(startsWith(L[i0:(nx - 1L)], pre)); stopifnot(length(j) == 1L); cc <- trimws(strsplit(L[j], "|", fixed = TRUE)[[1]])[-1]
        data.table(pop = p, rule = RULES$rule[k], sub = RULES$sub[k], carry = RULES$carry[k], bnd = b, line = j, n = cc[4], flag = cc[5], noflag = cc[6], indet = cc[7]) })))) })) }
  REP <- merge(pb_rep(F_SAFE), pb_rep(F_EXACT), by = c("pop", "rule", "sub", "carry", "bnd"), suffixes = c("_s", "_e"))
  PBC <- rbindlist(lapply(POPS, function(p) { pb <- COH[[p]]$PB
    rbindlist(lapply(seq_len(nrow(RULES)), function(k) { x <- pb[carry == RULES$carry[k]]; if (RULES$sub[k] == "动脉线") x <- x[art == TRUE] else if (RULES$sub[k] == "其他") x <- x[art == FALSE]
      rbindlist(lapply(c(">15", "≥15"), function(b) { v <- if (b == ">15") x$gt_bound else x$ge_bound
        data.table(pop = p, rule = RULES$rule[k], sub = RULES$sub[k], carry = RULES$carry[k], bnd = b, my_n = length(v), my_flag = sum(v == "flag"), my_noflag = sum(v == "noflag"), my_indet = sum(v == "indet")) })) })) }))
  PBC <- merge(REP, PBC, by = c("pop", "rule", "sub", "carry", "bnd"))
  num <- function(s) as.numeric(gsub(",", "", s)); okc <- function(s, v) if (identical(s, "<11")) v >= 1 & v <= 10 else num(s) == v
  PBC[, ok_s := mapply(okc, n_s, my_n) & mapply(okc, flag_s, my_flag) & mapply(okc, noflag_s, my_noflag) & mapply(okc, indet_s, my_indet)]
  PBC[, ok_e := num(n_e) == my_n & num(flag_e) == my_flag & num(noflag_e) == my_noflag & num(indet_e) == my_indet]
  stopifnot(nrow(PBC) == 24L)
  if (!all(PBC$ok_s & PBC$ok_e)) stop_report(3L, c("**面板 B 的 5、15 分钟两点没有重现登记的模块 M 第 4 项**（`output_safe/U42/J1/output_safe/U29_results_d3fix.md` 与 `manuscript/_supp_parts/U29_results_exact.md`）。不一致的行：",
    sprintf("- %s / %s / %s / %s：第 %d 行（output_safe 版）、第 %d 行（精确数版）", LAB[PBC[!(ok_s & ok_e)]$pop], PBC[!(ok_s & ok_e)]$rule, PBC[!(ok_s & ok_e)]$sub, PBC[!(ok_s & ok_e)]$bnd, PBC[!(ok_s & ok_e)]$line_s, PBC[!(ok_s & ok_e)]$line_e)))
  msg("panel B reproduces the reported module M rows (24 / 24)")
}

# ---------- 2 病例池：供体（与开发集核对时的开发集）；同 U43 第 2 节、U44a2 第 2 节的读法 ----------
EXC <- c("x_anes", "x_asa", "x_base", "x_labor", "x_proc", "x_card", "x_tx", "nospec", "nospec2")
u35_pool <- function(db) { R1d <- file.path(LOCAL_DIR, "U35", "run1"); pop <- fread(file.path(R1d, sprintf("%s_pop.csv", db)), colClasses = list(character = "LOG_ID"))
  cs <- rbindlist(lapply(sort(list.files(file.path(R1d, db), "^c_.*[.]csv$", full.names = TRUE)), function(f) fread(f, colClasses = list(character = "LOG_ID"))))
  x <- merge(pop, cs, by = "LOG_ID"); x[, `:=`(nospec = !spec_def, nospec2 = spec_def & !spec_def2)]; keep <- !Reduce(`|`, lapply(EXC, function(k) x[[k]])); x[keep] }
PM <- u35_pool("MOVER"); stopifnot(nrow(PM) == 49956L); PM <- merge(PM, PI[, .(LOG_ID, MRN)], by = "LOG_ID", all.x = TRUE)
DON <- PM[art == FALSE & !(MRN %in% MRN_COH)]; stopifnot(nrow(DON) == 38024L)
DEVID <- if (MODE == "precheck") head(sort(PM[art == TRUE & !(MRN %in% MRN_COH)]$LOG_ID), 100) else character(); stopifnot(MODE != "precheck" || length(DEVID) == 100L)
ALL <- rbind(DON[, .(LOG_ID, chunk, dev = FALSE)], PM[LOG_ID %in% DEVID, .(LOG_ID, chunk, dev = TRUE)]); it_all <- info_times(ALL$LOG_ID)
t0 <- tic(); DAT <- list(); CHS <- sort(unique(ALL$chunk))
for (k in CHS) { kk <- as.character(k); DAT[[kk]] <- ck(paste0("pool_", kk), { ids <- ALL[chunk == k]$LOG_ID; dv <- ALL[chunk == k & dev == TRUE]$LOG_ID
  raw <- rbindlist(lapply(Sys.glob(file.path(LOCAL_DIR, "U9b_flow", "*", paste0("bucket=", k), "*.parquet")), function(p) as.data.table(read_parquet(p))), fill = TRUE)
  if ("bucket" %in% names(raw)) raw[, bucket := NULL]; raw <- raw[LOG_ID %in% ids]
  it <- it_all[LOG_ID %in% ids]; tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e); rd <- m_readings_mover(raw); rm(raw)
  W <- m_windows(rd, tm); win <- m_win(W, "spec"); p <- m_points(rd, win, TRUE)$p
  r <- list(dpts = p[src == "cuff" & !(LOG_ID %in% dv), .(DID = LOG_ID, t, map)], dwin = win[!(LOG_ID %in% dv), .(DID = LOG_ID, ws, we)],
            vpts = p[src == "art" & LOG_ID %in% dv, .(LOG_ID, t, map)], vwin = win[LOG_ID %in% dv, .(LOG_ID, sws = ws)])
  rm(rd, W, win, p); invisible(gc()); r }); if (match(k, CHS) %% 32 == 0) msg("pool chunk ", match(k, CHS), "/", length(CHS)) }
DPTS <- rbindlist(lapply(DAT, `[[`, "dpts")); DWIN <- rbindlist(lapply(DAT, `[[`, "dwin")); VPTS <- rbindlist(lapply(DAT, `[[`, "vpts")); VWIN <- rbindlist(lapply(DAT, `[[`, "vwin")); rm(DAT); invisible(gc())
DWIN <- DWIN[DID %in% DON$LOG_ID]; DPTS <- DPTS[DID %in% DWIN$DID]; z <- toc(t0); res_add("读入病例池", z[["sec"]], z[["mb"]])
if (MODE != "precheck") writeLines(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), file.path(OS, ".pool_done"))   # 第 2 次运行在这之后才启动（指令第 3 节第 1 条）
msg("pool read: ", nrow(DWIN), " donors")
DIV <- u44_donor_intervals(DPTS, DWIN); POP <- DIV[, .(cls, len, cens)]; PREP <- u44_s2b_prep(DIV, POP)   # POP 的顺序与 U44a2 相同（按 DID、t）

# ---------- 3a 开发集核对（指令第 2.3 节；只报告检查） ----------
if (MODE == "precheck") {
  RFv <- u44_reference(VPTS); REF <- RFv$ref[eligible == TRUE]; SWS <- VWIN[LOG_ID %in% REF$LOG_ID]
  NEED <- merge(REF[, .(LOG_ID, we)], SWS, by = "LOG_ID")[, .(LOG_ID, need = (we - floor(sws / 60) * 60) / 60)]
  D <- list(REF = REF, P = VPTS[LOG_ID %in% REF$LOG_ID], R1 = RFv$R1[LOG_ID %in% REF$LOG_ID], SWS = SWS, NEED = NEED, CAND = u44_candidates(NEED, DWIN), DPTS = DPTS, DWIN = DWIN, prep = PREP)
  A2 <- local({ h <- readLines(file.path(OUT_DIR, "U44a2_runs", "run1", "hashes.txt"), encoding = "UTF-8"); s <- strsplit(h, "  ", fixed = TRUE); data.table(file = vapply(s, `[`, "", 2), a2 = vapply(s, `[`, "", 1)) })
  runmode <- function(lab, bsize) { dir <- file.path(DD, lab); PL <- u44_pipeline(D, 20L, dir, batch = bsize, log = steplog(lab)); cd <- file.path(dir, "csv"); dir.create(cd, showWarnings = FALSE)
    h <- c(vapply(names(PL$MK), function(s) writecsv(PL$MK[[s]], file.path(cd, sprintf("mask_%s.csv", s))), ""), vapply(names(PL$RS), function(s) writecsv(PL$RS[[s]], file.path(cd, sprintf("res_%s.csv", s))), ""),
           writecsv(PL$S4, file.path(cd, "res_S4.csv")))
    list(PL = PL, H = data.table(file = c(sprintf("mask_%s.csv", names(PL$MK)), sprintf("res_%s.csv", names(PL$RS)), "res_S4.csv"), sha = unname(h)), CHK = u44_checks(PL, REF)) }
  X1 <- runmode("nobatch_r2", Inf); X2 <- runmode("batch10_r2", 10L)   # r2：S4 改为向量写法 u44_S4_v 之后的核对；第一次核对（u44_S4）的目录 nobatch、batch10 与报告 U44b_precheck_r1.md 保留
  HC <- merge(merge(X1$H, X2$H, by = "file", suffixes = c("_1", "_10"), sort = FALSE), A2, by = "file", all.x = TRUE, sort = FALSE)
  HC[, `:=`(same = sha_1 == sha_10, same_a2 = sha_1 == a2)]
  pc <- function(X) { PL <- X$PL; pr <- merge(PL$OW$S2b[, .(LOG_ID, draw, n1 = n_own)], PL$OW$S2c[, .(LOG_ID, draw, n2 = n_own)], by = c("LOG_ID", "draw"), all = TRUE)
    nb <- PL$MK$S2b[, .(n0 = .N), by = .(LOG_ID, draw = as.character(draw))]; pr <- merge(pr, nb, by = c("LOG_ID", "draw"), all = TRUE)
    dl <- merge(merge(PL$MK$S2, D$CAND[, .(LOG_ID, DID, wlen)], by = c("LOG_ID", "DID")), D$NEED, by = "LOG_ID")
    list(pairs = nrow(pr), pair_same = all(!is.na(pr$n1) & !is.na(pr$n2) & pr$n1 == pr$n2 & pr$n0 == pr$n1), stops = sum(PL$STOPS$stopped), n_s2b = nrow(PL$STOPS),
         dmin = min(PL$MK$S2$delta), dmax = max(PL$MK$S2$delta), dok = nrow(dl) == nrow(PL$MK$S2) && all(dl$delta >= 0 & dl$delta <= pmax(floor(dl$wlen - dl$need), 0)), n_s4 = nrow(PL$S4)) }
  P1 <- pc(X1); P2 <- pc(X2); cn <- function(v) { v <- round(v); if (v >= 1 && v <= 10) "<11" else format(v, big.mark = ",", trim = TRUE) }; yn <- function(b) if (isTRUE(b)) "是" else if (isFALSE(b)) "**否**" else "—"
  ckrow <- function(lab, C) sprintf("| %s | %s | %s | %s | %s | %s | %s |", lab, C$scen, vapply(C$n_case, cn, ""), vapply(C$n_draw, cn, ""), yn_v(C$n_noncov1 == 0), vapply(C$s0_bad, function(v) if (is.na(v)) "—" else yn(v == 0), ""), yn_v(C$n_mono == 0))
  yn_v <- function(b) vapply(b, yn, "")
  RS <- rbindlist(RES); ok_all <- all(HC$same) && all(HC$same_a2, na.rm = TRUE) && !anyNA(HC$same_a2) && all(c(X1$CHK$n_noncov1, X2$CHK$n_noncov1) == 0) &&
    all(c(X1$CHK$n_mono, X2$CHK$n_mono) == 0) && all(c(X1$CHK$s0_bad, X2$CHK$s0_bad) == 0, na.rm = TRUE) && P1$pair_same && P2$pair_same && P1$dok && P2$dok
  L <- c("# U44b 运行前核对：开发集（output_safe 版：计数 1–10 显示为 <11）", "",
    "U44b 指令第 2.3 节；代码 `R/U44_run.R precheck`、`R/U44_lib.R`。在同一个 R 会话中读入一次病例池；开发集（U43 计时用的同一批，按 LOG_ID 排序的前 100 例；R = 20）以不分批（一批）与每批 10 例各运行一次。按方案第 6 节与指令，**只报告以下检查，不报告开发集上的任何指标**。", "",
    "这是第二次核对（r2）：第一次核对（`output_safe/U44b_precheck_r1.md`，全部通过）之后，S4 改用向量写法 `u44_S4_v`（结果须与已有的 `u44_S4` 逐字节相同；合成测例 23），所以重跑。病例池取自第一次核对的缓存（同一个 R 会话中只读入一次）。", "",
    sprintf("**结论：%s**", if (ok_all) "全部检查通过：不分批与每批 10 例的遮挡表与结果逐字节相同，并与 U44a2（tag `u44-devrun-r1`，不分批、用已有函数）的 SHA-256 全部相同；程序检查全部通过。" else "**有检查未通过，见下表。**"), "",
    sprintf("- 开发集：%s 例，合格 %s 例，其中参考标记 %s 例；供体 %s 台。", cn(nrow(RFv$ref)), cn(nrow(REF)), cn(sum(REF$Href > 15)), cn(nrow(DWIN))), "",
    "## 1. 分批不变（遮挡表与结果文件的 SHA-256）", "", "| 文件 | 不分批 | 每批 10 例 | 两者相同 | U44a2（run1） | 与 U44a2 相同 |", "|---|---|---|---|---|---|",
    sprintf("| `%s` | `%s…` | `%s…` | %s | `%s…` | %s |", HC$file, substr(HC$sha_1, 1, 16), substr(HC$sha_10, 1, 16), yn_v(HC$same), substr(HC$a2, 1, 16), yn_v(HC$same_a2)), "",
    "## 2. 程序检查（复查 U44a2 的各项；另加单调性）", "", "| 运行 | 场景 | 病例 | 抽样（1 分钟上限） | 1 分钟上限下每个抽样都覆盖 Href | S0：2–15 分钟上限下逐例 H = Href、U = 0 | 每个抽样都满足沿用上限的单调性 |", "|---|---|---|---|---|---|---|",
    ckrow("不分批", X1$CHK), ckrow("每批 10 例", X2$CHK), "",
    sprintf("- S2b 与配对的 S2c：不分批 %s 对、每批 10 例 %s 对；每对的读数数目相同，并等于 S2b 遮挡表中的取点数：%s、%s。", cn(P1$pairs), cn(P2$pairs), yn(P1$pair_same), yn(P2$pair_same)),
    sprintf("- S2b「全体中也没有长于 c 的间隔、停止取点」的次数：%s、%s（各 %s 个抽样）。", cn(P1$stops), cn(P2$stops), cn(P1$n_s2b)),
    sprintf("- 平移：0 ≤ δ ≤ ⌊供体窗长 − 所需长度⌋（不足时为 0）：%s、%s（δ 的范围 %d–%d 分钟）。保留的读数都在监测期 [起点, 末端) 内：由展开函数保证（U44b 补充第 2 条；测例 21）。", yn(P1$dok), yn(P2$dok), P1$dmin, P1$dmax),
    sprintf("- S4：计算了 %s、%s 例参考标记病例（只记录是否完成，不报告结果）。", cn(P1$n_s4), cn(P2$n_s4)), "",
    "## 3. 用时（随机器状态变化）", "", "| 步骤 | 用时，秒 | 峰值内存（R 的 gc 最大使用量），MB |", "|---|---|---|", sprintf("| %s | %.1f | %.0f |", RS$step, RS$sec, RS$peak_mb), "",
    "按方案第 6 节，开发集上只做程序检查与运行时间；本报告不含开发集上的任何指标（分类转移、错误率、1 分钟以外的不覆盖率、H − Href、不可判定比例等）。")
  writeLines(L, file.path(OUT_DIR, "U44b_precheck.md"), useBytes = TRUE); fwrite(RS, file.path(OS, "resources.csv"))
  cat("U44 precheck:", if (ok_all) "PASS" else "FAIL", "\n"); quit(save = "no", status = if (ok_all) 0L else 3L)
}

# ---------- 3b 正式运行：三个研究队列 ----------
PL_ALL <- list(); D_ALL <- list(); HASH <- list(); R_POP <- c()
for (pop in POPS) { co <- COH[[pop]]; REF <- co$ref_all[eligible == TRUE]; setorder(REF, LOG_ID); nf <- sum(REF$Href > 15); R <- u44_R_rule(nf); R_POP[pop] <- R
  if (nrow(REF) != U44$N_PLAN[[pop]] || nf != U44$FLAG_PLAN[[pop]] || R != U44$R_PLAN[[pop]])
    stop_report(4L, sprintf("**%s：合格参考病例 %d、参考标记 %d、R = %d，与方案第 2、3 节（%d、%d、%d）不同。** 按方案第 6 节，冻结后不改 R；先停下。", LAB[[pop]], nrow(REF), nf, R, U44$N_PLAN[[pop]], U44$FLAG_PLAN[[pop]], U44$R_PLAN[[pop]]))
  SWS <- co$win_art[LOG_ID %in% REF$LOG_ID, .(LOG_ID, sws = ws)]; NEED <- merge(REF[, .(LOG_ID, we)], SWS, by = "LOG_ID")[, .(LOG_ID, need = (we - floor(sws / 60) * 60) / 60)]
  CAND <- ck(paste0("cand_", pop), u44_candidates(NEED, DWIN))
  D <- list(REF = REF, P = co$P, R1 = co$R1, SWS = SWS, NEED = NEED, CAND = CAND, DPTS = DPTS, DWIN = DWIN, prep = PREP)
  PL <- u44_pipeline(D, R, file.path(DD, pop), batch = U44$BATCH, log = steplog(pop))
  CHK <- u44_checks(PL, REF)
  if (any(CHK$n_noncov1 > 0) || any(CHK$s0_bad > 0, na.rm = TRUE) || any(CHK$n_mono > 0))
    stop_report(3L, c(sprintf("**%s：程序检查未通过。**", LAB[[pop]]), "", "| 场景 | 1 分钟上限下不覆盖的抽样 | S0：2–15 分钟上限下与参考不同的行 | 违反单调性的抽样 |", "|---|---|---|---|",
      sprintf("| %s | %d | %s | %d |", CHK$scen, CHK$n_noncov1, ifelse(is.na(CHK$s0_bad), "—", CHK$s0_bad), CHK$n_mono)))
  cd <- file.path(DD, pop, "csv"); dir.create(cd, showWarnings = FALSE)
  fl <- c(setNames(sprintf("mask_%s.csv", names(PL$MK)), paste0("MK_", names(PL$MK))), setNames(sprintf("res_%s.csv", names(PL$RS)), paste0("RS_", names(PL$RS))),
          setNames(sprintf("own_%s.csv", names(PL$OW)), paste0("OW_", names(PL$OW))), c(S4 = "res_S4.csv", STOPS = "stops_S2b.csv", PB = "panelB.csv"))
  obj <- c(setNames(PL$MK, paste0("MK_", names(PL$MK))), setNames(PL$RS, paste0("RS_", names(PL$RS))), setNames(PL$OW, paste0("OW_", names(PL$OW))), list(S4 = PL$S4, STOPS = PL$STOPS, PB = co$PB))
  HASH[[pop]] <- data.table(pop = pop, file = unname(fl), sha256 = vapply(names(fl), function(k) writecsv(obj[[k]], file.path(cd, fl[[k]])), ""), rows = vapply(names(fl), function(k) nrow(obj[[k]]), 1L))
  PL_ALL[[pop]] <- PL; D_ALL[[pop]] <- D; msg(pop, " pipeline and checks done") }
HASH <- rbindlist(HASH)

# ---------- 4 指标与 5 报告（R/U44_report.R） ----------
MET <- list(); for (pop in POPS) { MET[[pop]] <- u44_metrics_pop(pop, COH[[pop]], PL_ALL[[pop]], D_ALL[[pop]], R_POP[[pop]], PBC, HASH); msg(pop, " metrics done") }
FB <- u44_fb(DPTS, DWIN)
writeLines(c(sprintf("# U44 记录遮挡压力测试：结果（%s；output_safe 版：计数 1–10 显示为 <11）", MODE), "", u44_build(MET, FB, TRUE)), file.path(OS, "U44_results.md"), useBytes = TRUE)
writeLines(c(sprintf("**U44 masking stress test: results (%s; exact counts).**", MODE), "", u44_build(MET, FB, FALSE)), file.path(EXD, "U44_results_exact.md"), useBytes = TRUE)
writeLines(sprintf("%s  %s/%s  rows=%d", HASH$sha256, HASH$pop, HASH$file, HASH$rows), file.path(OS, "hashes.txt"), useBytes = TRUE)
RS <- rbindlist(RES); fwrite(RS, file.path(OS, "resources.csv"))
writeLines(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), file.path(OS, ".report_written"))
cat("U44", MODE, "done\n")
