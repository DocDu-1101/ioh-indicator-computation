# ============================================================
# U43：遮挡实验前的数据可行性盘点（计划 protocol/U43_plan.md，运行前提交 238b2ff；只用暴露数据，不读结局，不设口令，不打印逐行数据）
#   不做任何遮挡，不计算遮挡后的结果、覆盖率或分类转移；不写 U44 的代码
#   代码来源：用到的函数一律从 tag v3-prereal-freeze-r2 导出到临时文件夹后 source（工作区的 R/U28_lib_m.R 含 U42 的更正，不用）
#   第 1 节 参考病例（三个队列的动脉线病例）；第 2 节 缺失模式来源（U35 MOVER 分析人群中研究队列以外患者的袖带病例）；第 3 节 数据与代码状态、计时
#   输出（<输出文件夹>）：U43_feasibility.md（计数 1–10 显示为 <11）、U43_feasibility_exact.md（精确数）、U43_timing.md（用时，不参与两次运行的比较）
#   用法：Rscript R/U43_feasibility.R <输出文件夹>
# ============================================================
OD <- commandArgs(TRUE)[1]; stopifnot(!is.na(OD)); dir.create(OD, recursive = TRUE, showWarnings = FALSE)
FZ <- tempfile("u43_frozen_"); dir.create(FZ)
FILES <- c("config.R", "U_moduleA_engine.R", "U_vitaldb_prep.R", "R_exposure_engine.R", "U_retry.R", "U9_tools.R", "U9b_lib.R", "U10_outcome_guard.R", "U10_T5_lib.R",
           "U11_gamma.R", "U12_lib.R", "R/U28_lib_m.R", "R/U28_data.R")
for (f in FILES) { dir.create(dirname(file.path(FZ, f)), recursive = TRUE, showWarnings = FALSE)
  stopifnot(system2("git", c("show", paste0("v3-prereal-freeze-r2:", f)), stdout = file.path(FZ, f)) == 0, file.size(file.path(FZ, f)) > 0) }
md5 <- function(f) unname(tools::md5sum(f))
stopifnot(md5(file.path(FZ, "R/U28_lib_m.R")) == "3df96a4441196238fc408dff7fd81438")
for (f in FILES) source(file.path(FZ, f), encoding = "UTF-8")
suppressPackageStartupMessages(library(arrow))
q5 <- function(x) if (length(x)) c(med = median(x), p25 = unname(quantile(x, .25)), p75 = unname(quantile(x, .75)), min = min(x), max = max(x)) else c(med = NA, p25 = NA, p75 = NA, min = NA, max = NA)
qs <- function(x, p) if (length(x)) unname(quantile(x, p, type = 7)) else rep(NA_real_, length(p))
PI <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "MRN"), colClasses = "character", showProgress = FALSE), by = "LOG_ID")   # 患者编号只在内存中

# ---------- 第 1 节：参考病例 ----------
# 断点（2026-10-31 补；只缓存中间结果，不改任何计算）：同一次运行中，R 的随机环境错误之后的重试从已完成的人群与分块接着做；
#   缓存含逐台数据，所以放 derived_local/U43_cache/<运行>；两次运行各用自己的缓存，互不读取
CK <- file.path(LOCAL_DIR, "U43_cache", basename(OD)); dir.create(CK, recursive = TRUE, showWarnings = FALSE)
ck <- function(name, expr) { f <- file.path(CK, paste0(name, ".rds")); if (file.exists(f)) return(readRDS(f)); v <- expr; saveRDS(v, f); v }
REF <- list(); MRN_COH <- character()
for (pop in c("C", "R0", "VDB")) { s1 <- ck(paste0("s1_", pop), {
  if (pop == "C") { d <- load_C(); ids <- d$LOG_ID; rd <- m_readings_mover(raw_C(ids)); it <- info_times(ids); tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e)
    art <- d[art == 1]$LOG_ID; fl <- TRUE; per <- PI[LOG_ID %in% ids, .(LOG_ID, pid = MRN)] }
  if (pop == "R0") { a <- r0_ids(); ids <- a$LOG_ID; rd <- m_readings_mover(raw_R0(ids)); it <- info_times(ids); tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e)
    art <- a[bp_source == "有创动脉"]$LOG_ID; fl <- TRUE; per <- a[, .(LOG_ID, pid = MRN)] }
  if (pop == "VDB") { v <- vdb_main(); rd <- m_readings_vitaldb(v$rd); tm <- m_tm_vitaldb(v$cs$caseid, v$cs$casestart, v$cs$caseend, v$cs$anestart, v$cs$aneend)
    T0 <- as.POSIXct("2000-01-01", tz = "UTC")
    ev <- bp_metrics(rd[, .(LOG_ID, t = T0 + t, map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))], tm[!is.na(eng_ws), .(LOG_ID, win_start = T0 + eng_ws, win_end = T0 + eng_we)], carry = 15)
    art <- ev[bp_source == "有创动脉"]$LOG_ID; fl <- FALSE
    sj <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "subjectid"), na.strings = NA_STRINGS); per <- sj[, .(LOG_ID = as.character(caseid), pid = as.character(subjectid))][LOG_ID %in% v$cs$caseid] }
  stopifnot(length(art) == c(C = 534L, R0 = 320L, VDB = 745L)[[pop]])
  W <- m_windows(rd, tm); win <- m_win(W, "spec")[LOG_ID %in% art]
  pp <- m_points(rd[LOG_ID %in% art], win, fl)$p[src == "art"]; setorder(pp, LOG_ID, t)
  mon <- pp[, .(t0 = min(t), t1 = max(t), n = .N), by = LOG_ID][, len := (t1 - t0) / 60]
  pp[, dt := (shift(t, type = "lead") - t) / 60, by = LOG_ID]; iv <- pp[!is.na(dt)]
  lg <- iv[, .(mx = max(dt)), by = LOG_ID]
  R1 <- readings_to_iv(pp[, .(LOG_ID, t, map)], mon[n >= 2, .(LOG_ID, ws = t0, we = t1)], carry = 120)
  cv <- R1[, .(cov = sum(t1 - t0), hm = sum((t1 - t0)[map < 65]) / 60), by = LOG_ID]
  mc <- merge(mon[n >= 2], cv, by = "LOG_ID", all.x = TRUE); mc[is.na(cov), `:=`(cov = 0, hm = 0)]; mc[, gap := pmax(t1 - t0 - cov, 0) / 60]
  full <- mc[gap < 1e-9]; full1 <- mc[gap <= 1 + 1e-9]
  rp <- per[LOG_ID %in% art, .N, by = pid]
  r1 <- list(ref = list(n_art = length(art), n_win = nrow(win), n_pts1 = sum(mon$n < 2), mon = q5(mc$len), n_iv = nrow(iv),
    p1 = mean(abs(iv$dt - 1) < 1e-9), p2 = mean(iv$dt <= 2 + 1e-9), g2 = mean(iv$dt > 2 + 1e-9), g5 = mean(iv$dt > 5 + 1e-9), lg = q5(lg$mx),
    full = nrow(full), full1 = nrow(full1), full_len = sapply(c(30, 60, 120), function(L) sum(full$len >= L)), full1_len = sapply(c(30, 60, 120), function(L) sum(full1$len >= L)),
    full_mon_med = median(full$len), href = q5(full$hm), h_gt = sum(full$hm > 15 + 1e-9), h_ge = sum(full$hm >= 15 - 1e-9), h_1020 = sum(full$hm >= 10 - 1e-9 & full$hm <= 20 + 1e-9),
    rep_pat = sum(rp$N >= 2), rep_case = sum(rp$N[rp$N >= 2]), n_pat = nrow(rp)), pid = if (pop == "VDB") character() else per$pid)
  rm(rd, tm, W, win, pp, iv, R1, mc); invisible(gc()); r1 })
  REF[[pop]] <- s1$ref; MRN_COH <- c(MRN_COH, s1$pid)
  message(format(Sys.time(), "%H:%M:%S"), " U43 section 1 ", pop, " done") }
MRN_COH <- unique(MRN_COH)

# ---------- 第 2 节：缺失模式来源（U35 MOVER 分析人群中研究队列以外患者的袖带病例） ----------
EXC <- c("x_anes", "x_asa", "x_base", "x_labor", "x_proc", "x_card", "x_tx", "nospec", "nospec2")         # R/U35_finalize.R 的排除顺序
u35_pool <- function(db) { R1d <- file.path(LOCAL_DIR, "U35", "run1"); pop <- fread(file.path(R1d, sprintf("%s_pop.csv", db)), colClasses = list(character = "LOG_ID"))
  cs <- rbindlist(lapply(sort(list.files(file.path(R1d, db), "^c_.*[.]csv$", full.names = TRUE)), function(f) fread(f, colClasses = list(character = "LOG_ID"))))
  x <- merge(pop, cs, by = "LOG_ID"); x[, `:=`(nospec = !spec_def, nospec2 = spec_def & !spec_def2)]; keep <- !Reduce(`|`, lapply(EXC, function(k) x[[k]])); x[keep] }
PM <- u35_pool("MOVER"); stopifnot(nrow(PM) == 49956L)
PM <- merge(PM, PI[, .(LOG_ID, MRN)], by = "LOG_ID", all.x = TRUE)
DON <- PM[art == FALSE & !(MRN %in% MRN_COH)]; DEV <- PM[art == TRUE & !(MRN %in% MRN_COH)]
it_all <- info_times(c(DON$LOG_ID, head(sort(DEV$LOG_ID), 100)))
S2 <- list(); CHS <- sort(unique(DON$chunk))
for (k in CHS) { kk <- as.character(k); S2[[kk]] <- ck(paste0("s2_", kk), { ids <- DON[chunk == k]$LOG_ID
  raw <- rbindlist(lapply(Sys.glob(file.path(LOCAL_DIR, "U9b_flow", "*", paste0("bucket=", k), "*.parquet")), function(p) as.data.table(read_parquet(p))), fill = TRUE)
  if ("bucket" %in% names(raw)) raw[, bucket := NULL]; raw <- raw[LOG_ID %in% ids]
  it <- it_all[LOG_ID %in% ids]; tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e)
  bp <- prep_bp_rows(copy(raw))[map >= MAP_LO & map <= MAP_HI & source == "无创袖带"]
  rd <- m_readings_mover(copy(raw)); rm(raw)
  W <- m_windows(rd, tm); win <- m_win(W, "spec")
  b2 <- merge(bp[, .(LOG_ID, t = as.numeric(t), nm = FLO_DISPLAY_NAME)], win, by = "LOG_ID")[t >= ws & t <= we]
  nm1 <- b2[, .N, by = nm]; dup1 <- data.table(exact = b2[, .N, by = .(LOG_ID, t)][N > 1, .N], minute = b2[, .N, by = .(LOG_ID, m = floor(t / 60))][N > 1, .N], recs = nrow(b2))
  p <- merge(m_points(rd, win, TRUE)$p[src == "cuff"], win, by = "LOG_ID"); setorder(p, LOG_ID, t)
  p[, `:=`(nt = shift(t, type = "lead")), by = LOG_ID]
  p[, `:=`(dt = (nt - t) / 60, pos = pmax(t - ws, 0) / (we - ws), from_end = (we - pmax(t, ws)) / 60, wlen = (we - ws) / 60, cls = fifelse(map < 55, "<55", fifelse(map < 65, "55–64", "≥65")))]
  p[, ph := fifelse(pmax(t, ws) < ws + 900, "前 15 分钟", fifelse(pmax(t, ws) >= we - 900, "后 15 分钟", "中间"))]
  p <- merge(p, DON[chunk == k, .(LOG_ID, MRN)], by = "LOG_ID")
  r2 <- list(pts = p[, .(LOG_ID, MRN, dt, pos, from_end, ph, cls)], wl = win[LOG_ID %in% ids, .(LOG_ID, wlen = (we - ws) / 60)], nm = nm1, dup = dup1)
  rm(bp, rd, W, win, b2, p); invisible(gc()); r2 })
  message(format(Sys.time(), "%H:%M:%S"), " U43 section 2 chunk ", kk, " (", match(k, CHS), "/", length(CHS), ")") }
P2 <- rbindlist(lapply(S2, `[[`, "pts")); WLs <- rbindlist(lapply(S2, `[[`, "wl")); NMs <- rbindlist(lapply(S2, `[[`, "nm"))[, .(N = sum(N)), by = nm][order(-N)]; DUPs <- rbindlist(lapply(S2, `[[`, "dup"))[, lapply(.SD, sum)]
rm(S2); invisible(gc())
I2 <- P2[!is.na(dt)]; CEN <- P2[is.na(dt)]
message(format(Sys.time(), "%H:%M:%S"), " U43 section 2 done")
# VitalDB 的非动脉线病例：中位间隔与连续两个读数数值相同的比例
PV <- u35_pool("VDB"); VN <- PV[art == FALSE]
VNS <- ck("s2_vdb", {
rdall <-as.data.table(read_parquet(file.path("vitaldb_local", "U9b_bp_readings_full.parquet"))); csv <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "casestart", "caseend", "anestart", "aneend"), na.strings = NA_STRINGS)
e1 <- csv[as.character(caseid) %in% VN$LOG_ID]; tmv <- m_tm_vitaldb(e1$caseid, e1$casestart, e1$caseend, e1$anestart, e1$aneend); rdv <- m_readings_vitaldb(rdall[as.character(caseid) %in% VN$LOG_ID]); rm(rdall)
Wv <- m_windows(rdv, tmv); pv <- m_points(rdv, m_win(Wv, "spec"), FALSE)$p[src == "cuff"]; setorder(pv, LOG_ID, t)
pv[, `:=`(dt = (shift(t, type = "lead") - t) / 60, same = shift(map, type = "lead") == map), by = LOG_ID]
list(n = nrow(VN), n_pts = nrow(pv), med = median(pv$dt, na.rm = TRUE), same = mean(pv$same, na.rm = TRUE)) })

# ---------- 第 3 节：数据与代码状态 ----------
ls_dir <- function(d, depth1 = TRUE) { if (!dir.exists(d)) return(data.table(path = d, type = "不存在", files = NA_integer_, bytes = NA_real_))
  top <- list.files(d, all.files = TRUE, no.. = TRUE); rbindlist(lapply(top, function(e) { p <- file.path(d, e)
    if (dir.exists(p)) { f <- list.files(p, recursive = TRUE, all.files = TRUE, full.names = TRUE); ex <- table(tolower(tools::file_ext(f)))
      data.table(path = e, type = paste0("目录（", paste(sprintf("%s %d", ifelse(names(ex) == "", "无扩展名", names(ex)), as.integer(ex)), collapse = "，"), "）"), files = length(f), bytes = sum(as.numeric(file.info(f)$size))) }
    else data.table(path = e, type = tolower(tools::file_ext(e)), files = 1L, bytes = as.numeric(file.info(p)$size)) })) }
hdr <- function(f) { e <- tolower(tools::file_ext(f))
  if (e == "parquet") return(paste(names(arrow::open_dataset(f)$schema), collapse = ", "))
  if (e %in% c("csv", "gz") || basename(f) == "trks_raw") { con <- if (e == "gz" || basename(f) == "trks_raw") gzfile(f) else file(f); on.exit(close(con)); h <- readLines(con, n = 1L, warn = FALSE)
    tk <- trimws(gsub('"', "", strsplit(h, ",", fixed = TRUE)[[1]])); if (!length(tk) || mean(grepl("^[-+0-9.: /]*$", tk)) >= 0.5) return("（第一行像数据而不是列名，不显示）"); return(h) }   # 2026-10-31 更正：原来漏写 return，CSV 都被报成「不是表格文件」
  "（不是表格文件）" }
VD1 <- ls_dir(VITALDB_DIR); VD2 <- ls_dir("vitaldb_local")
VCOL <- rbindlist(lapply(c(file.path(VITALDB_DIR, list.files(VITALDB_DIR)), file.path("vitaldb_local", list.files("vitaldb_local", "[.](parquet|csv)$"))), function(f) if (file.exists(f) && !dir.exists(f)) data.table(file = f, cols = tryCatch(hdr(f), error = function(e) "（读不出表头）"))))
trk <- list.files(file.path("vitaldb_local", "trk")); trk_type <- table(tolower(tools::file_ext(trk)))   # 2026-10-31 更正：只按扩展名计数（文件名是编码，按形状列出来没有意义）
wave <- c(sum(grepl("SNUADC", c(trk, list.files(VITALDB_DIR, recursive = TRUE), list.files("vitaldb_local", recursive = TRUE)), ignore.case = TRUE)))
MV <- list.files(file.path(DATA_DIR, "MOVER"), recursive = TRUE, all.files = TRUE, full.names = TRUE); MV <- MV[!grepl("EPIC_MRN_PAT_ID", basename(MV), fixed = TRUE)]   # 这个文件不碰，也不列
MVI <- data.table(file = sub(paste0("^", DATA_DIR, "/MOVER/"), "", MV), bytes = as.numeric(file.info(MV)$size))
mwave <- MVI[grepl("wave|waveform|\\.(wfdb|dat|hea|vital)$", file, ignore.case = TRUE)]
# 代码确认：签名、文件、冻结版本与 HEAD 的定义是否相同
FN <- c("m_points", "m_segments", "m_count", "m_windows", "m_win", "sample_snapshots", "readings_to_iv"); FF <- c(rep("R/U28_lib_m.R", 5), rep("U_moduleA_engine.R", 2))
defs <- function(path) { ex <- parse(path, encoding = "UTF-8", keep.source = FALSE)                     # 只解析，不执行（工作区的文件不 source）
  nm <- vapply(ex, function(e) if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]])) as.character(e[[2]]) else "", ""); setNames(lapply(which(nzchar(nm)), function(i) ex[[i]][[3]]), nm[nzchar(nm)]) }
dF <- c(defs(file.path(FZ, "R/U28_lib_m.R")), defs(file.path(FZ, "U_moduleA_engine.R"))); dH <- c(defs("R/U28_lib_m.R"), defs("U_moduleA_engine.R"))
CODE <- data.table(fn = FN, file = FF, sig = vapply(FN, function(f) paste(deparse(args(get(f)))[1], collapse = ""), ""), same = vapply(FN, function(f) identical(deparse(dF[[f]]), deparse(dH[[f]])), TRUE))
CODE[, sig := sub("^function ", "", sub(" ?NULL$", "", sig))]
LIBMD5 <- c(frozen = md5(file.path(FZ, "R/U28_lib_m.R")), head = md5("R/U28_lib_m.R")); AMD5 <- c(frozen = md5(file.path(FZ, "U_moduleA_engine.R")), head = md5("U_moduleA_engine.R"))
# 已有输出：文件名与结构（只列名称）
idlike <- function(n) length(n) > 30 || (length(n) && all(grepl("^[0-9]+$", n)))                           # 元素名可能是病例编号时不显示，只报个数
lnames <- function(o) { n <- names(o); if (is.null(n)) sprintf("%d 个未命名元素", length(o)) else if (idlike(n)) sprintf("%d 个元素，名称为编号（不显示）", length(n)) else paste(n, collapse = ", ") }
stru <- function(f) { x <- readRDS(f); nm <- function(o) if (is.data.frame(o)) sprintf("表（%d 列：%s）", ncol(o), paste(names(o), collapse = ", ")) else if (is.list(o)) sprintf("列表（%s）", lnames(o)) else class(o)[1]
  if (is.list(x) && !is.data.frame(x) && !is.null(names(x)) && !idlike(names(x))) paste(vapply(names(x), function(n) sprintf("%s: %s", n, nm(x[[n]])), ""), collapse = "；") else nm(x) }
EXF <- c(file.path("derived_local", c("U6_internal/real_moduleA.rds", "U5_moduleA_mover.rds", "U9_moduleA_iv_mover.rds", "U9b_moduleA_mover_full.rds")),
         file.path("vitaldb_local", c("U5_moduleA_vitaldb.rds", "U9_moduleA_iv_vitaldb.rds", "U9b_moduleA_vitaldb_full.rds")))
EX <- rbindlist(lapply(EXF, function(f) data.table(file = f, exists = file.exists(f), structure = if (file.exists(f)) tryCatch(stru(f), error = function(e) "（读不出结构）") else "—")))
U30F <- list.files(file.path("derived_local", "U30", "run1"), recursive = TRUE)

# ---------- 计时（开发集 100 例；只报用时，不报任何结果数值） ----------
dv <- head(sort(DEV$LOG_ID), 100); ch <- unique(DEV[LOG_ID %in% dv]$chunk)
raw <- rbindlist(lapply(ch, function(k) { r <- rbindlist(lapply(Sys.glob(file.path(LOCAL_DIR, "U9b_flow", "*", paste0("bucket=", k), "*.parquet")), function(p) as.data.table(read_parquet(p))), fill = TRUE)
  if ("bucket" %in% names(r)) r[, bucket := NULL]; r[LOG_ID %in% dv] }), fill = TRUE)
it <- it_all[LOG_ID %in% dv]; tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e); rd <- m_readings_mover(raw); rm(raw)
W <- m_windows(rd, tm); win <- m_win(W, "spec"); pa <- m_points(rd, win, TRUE)$p[src == "art"]; wm <- pa[, .(ws = min(t), we = max(t)), by = LOG_ID][we > ws]
el <- system.time({ S <- m_segments(pa[LOG_ID %in% wm$LOG_ID], NULL, wm, "spec", 5); invisible(m_count(S, wm)) })[["elapsed"]]
TIM <- list(n = nrow(wm), sec = el)

# ---------- 报告 ----------
build <- function(mask) { cn <- function(v) { if (is.na(v)) return("—"); v <- round(v); if (mask && v >= 1 && v <= 10) "<11" else format(v, big.mark = ",", trim = TRUE) }
  f1 <- function(x) ifelse(is.na(x), "—", sprintf("%.1f", x)); pc <- function(x) ifelse(is.na(x), "—", sprintf("%.1f%%", 100 * x))
  qq <- function(z) sprintf("%s（%s–%s）；%s–%s", f1(z[["med"]]), f1(z[["p25"]]), f1(z[["p75"]]), f1(z[["min"]]), f1(z[["max"]]))
  PL <- c(C = "确认队列（534）", R0 = "发现队列（320）", VDB = "VitalDB（745）")
  L <- c("## 1. 参考病例：三个队列的动脉线病例（U43 指令第 1 节）", "",
    "点：冻结的模块 M 规格一侧 `m_points` 的动脉点（MOVER 归到整分钟，VitalDB 为每分钟中位数序列）；监测期 = 规格时间窗内第一个到最后一个动脉点；R1 = 模块 A 的 `readings_to_iv`（carry = 120 秒）在监测期内的覆盖。分钟：中位数（四分位间距）；最小值–最大值。", "",
    "| 量 | 确认队列（534） | 发现队列（320） | VitalDB（745） |", "|---|---|---|---|")
  row <- function(lab, f) sprintf("| %s | %s | %s | %s |", lab, f(REF$C), f(REF$R0), f(REF$VDB))
  L <- c(L, row("规格时间窗有定义的动脉线病例", function(r) cn(r$n_win)), row("其中动脉点少于 2 个（监测期为 0，不计入下面各行）", function(r) cn(r$n_pts1)),
    row("监测期长度，分钟", function(r) qq(r$mon)), row("相邻动脉点的间隔对数", function(r) cn(r$n_iv)),
    row("间隔 = 1 分钟", function(r) pc(r$p1)), row("间隔 ≤2 分钟", function(r) pc(r$p2)), row("间隔 >2 分钟", function(r) pc(r$g2)), row("间隔 >5 分钟", function(r) pc(r$g5)),
    row("每例最长间隔，分钟", function(r) qq(r$lg)),
    row("R1 完全覆盖（监测期内没有空档）", function(r) cn(r$full)), row("　其中监测期 ≥30 / ≥60 / ≥120 分钟", function(r) paste(vapply(r$full_len, cn, ""), collapse = " / ")),
    row("R1 空档合计 ≤1 分钟（只作参考）", function(r) cn(r$full1)), row("　其中监测期 ≥30 / ≥60 / ≥120 分钟", function(r) paste(vapply(r$full1_len, cn, ""), collapse = " / ")),
    row("R1 完全覆盖病例的监测期中位数，分钟", function(r) f1(r$full_mon_med)),
    row("R1 完全覆盖病例中 Href（R1 下低于 65 的分钟）", function(r) qq(r$href)),
    row("　Href > 15 / Href ≥ 15 / Href 在 10–20 分钟之间", function(r) sprintf("%s / %s / %s", cn(r$h_gt), cn(r$h_ge), cn(r$h_1020))),
    row("患者数；有 ≥2 台的患者（其手术台数）", function(r) sprintf("%s；%s（%s）", cn(r$n_pat), cn(r$rep_pat), cn(r$rep_case))), "",
    "患者：确认队列与发现队列按 MRN，VitalDB 按 `subjectid`（只在内存中计数）。",
    "", "## 2. 缺失模式来源：MOVER 全库病例池中研究队列以外患者的袖带病例（U43 指令第 2 节）", "",
    "人群：U35 的分析人群（49,956 台，已满足规格时间窗有定义、≥10 个读数且覆盖 ≥50%）中的非动脉线病例，患者不属于确认队列或发现队列。读数 = 冻结的 `m_points` 规格一侧的袖带点（每分钟一个值）。**这些是数据库中的记录间隔，不一定等于真实的测量间隔**（例如自动测量未必全部写入记录）。", "",
    sprintf("- 符合条件的病例 %s 台，患者 %s 人；袖带点 %s 个。", cn(nrow(DON)), cn(uniqueN(DON$MRN)), cn(nrow(P2))),
    sprintf("- 读数的流程表项目（规格时间窗内、20–200 mmHg 的袖带记录，共 %s 条）：%s。", cn(DUPs$recs), paste(sprintf("%s %s", NMs$nm, vapply(NMs$N, cn, "")), collapse = "；")),
    sprintf("- 同一病例同一精确时刻有 ≥2 条记录的情况 %s 处；同一病例同一整分钟有 ≥2 条记录的情况 %s 处（`m_points` 把同一分钟的记录合并为一个值）。", cn(DUPs$exact), cn(DUPs$minute)),
    sprintf("- 时间窗长度，分钟：%s。时间窗长度不短于 R1 完全覆盖病例的监测期中位数的供体：确认队列（%s 分钟）%s 台；发现队列（%s 分钟）%s 台；VitalDB（%s 分钟）%s 台。",
            qq(q5(WLs$wlen)), f1(REF$C$full_mon_med), cn(sum(WLs$wlen >= REF$C$full_mon_med)), f1(REF$R0$full_mon_med), cn(sum(WLs$wlen >= REF$R0$full_mon_med)), f1(REF$VDB$full_mon_med), cn(sum(WLs$wlen >= REF$VDB$full_mon_med))), "",
    "**袖带点的间隔（相邻两点，分钟）：**", "", "| 阶段 | 间隔数 | 患者数 | 中位数（四分位间距） | P90 | P99 | >5 | >10 | >15 | >30 |", "|---|---|---|---|---|---|---|---|---|---|")
  ivrow <- function(lab, x) sprintf("| %s | %s | %s | %s（%s–%s） | %s | %s | %s | %s | %s | %s |", lab, cn(nrow(x)), cn(uniqueN(x$MRN)), f1(median(x$dt)), f1(qs(x$dt, .25)), f1(qs(x$dt, .75)), f1(qs(x$dt, .9)), f1(qs(x$dt, .99)),
    pc(mean(x$dt > 5)), pc(mean(x$dt > 10)), pc(mean(x$dt > 15)), pc(mean(x$dt > 30)))
  L <- c(L, ivrow("全部", I2), vapply(c("前 15 分钟", "中间", "后 15 分钟"), function(h) ivrow(h, I2[ph == h]), ""), "",
    "阶段按间隔的起点在时间窗中的位置归类。",
    sprintf("**缺口的位置：** 间隔 >5 分钟的缺口共 %s 个，起点落在时间窗前 10%% 的 %s、中间 80%% 的 %s、后 10%% 的 %s。", cn(sum(I2$dt > 5)), pc(mean(I2[dt > 5]$pos < .1)), pc(mean(I2[dt > 5]$pos >= .1 & I2[dt > 5]$pos < .9)), pc(mean(I2[dt > 5]$pos >= .9))), "",
    "**测量间隔与血压：** 每个袖带点按取值分类，报告它到下一个点的间隔（分钟）。最后一个点之后没有下一个点的是末端删失，不删除，另列。", "",
    "| 类别 | 读数 | 间隔数 | 患者数 | P10 | P25 | P50 | P75 | P90 | P99 | >5 | >10 | 末端删失：个数（本类读数中的比例） | 删失：到时间窗末端，分钟，中位数（四分位间距） |", "|---|---|---|---|---|---|---|---|---|---|---|---|---|---|")
  for (cl in c("<55", "55–64", "≥65")) { a <- P2[cls == cl]; x <- a[!is.na(dt)]; z <- a[is.na(dt)]
    L <- c(L, sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s（%s） | %s（%s–%s） |", cl, cn(nrow(a)), cn(nrow(x)), cn(uniqueN(a$MRN)), f1(qs(x$dt, .1)), f1(qs(x$dt, .25)), f1(qs(x$dt, .5)), f1(qs(x$dt, .75)), f1(qs(x$dt, .9)), f1(qs(x$dt, .99)),
      pc(mean(x$dt > 5)), pc(mean(x$dt > 10)), cn(nrow(z)), pc(nrow(z) / nrow(a)), f1(median(z$from_end)), f1(qs(z$from_end, .25)), f1(qs(z$from_end, .75)))) }
  L <- c(L, "", sprintf("**VitalDB 的非动脉线病例**（U35 VitalDB 分析人群中引擎来源为袖带的 %s 例；袖带点 %s 个）：中位间隔 %s 分钟；连续两个读数数值相同的比例 %s。按计划只报告这两项，不作解释。",
    cn(VNS$n), cn(VNS$n_pts), f1(VNS$med), pc(VNS$same)), "",
    "## 3. 数据与代码状态（U43 指令第 3 节）", "", "### 3.1 VitalDB（只报目录名、文件类型、文件数、大小与列名；不打开任何数据内容）", "",
    "| 位置 | 项 | 类型 | 文件数 | 大小 |", "|---|---|---|---|---|",
    sprintf("| `%s` | `%s` | %s | %s | %.1f MB |", VITALDB_DIR, VD1$path, VD1$type, VD1$files, VD1$bytes / 1024^2), sprintf("| `vitaldb_local` | `%s` | %s | %s | %.1f MB |", VD2$path, VD2$type, VD2$files, VD2$bytes / 1024^2), "",
    "列名：", "", sprintf("- `%s`：%s", VCOL$file, VCOL$cols), "",
    sprintf("- `vitaldb_local/trk` 中的文件 %d 个，按扩展名：%s。", length(trk), paste(sprintf("`%s` %d", ifelse(names(trk_type) == "", "无扩展名", names(trk_type)), as.integer(trk_type)), collapse = "；")),
    sprintf("- 文件名含 SNUADC（波形）的文件：%d 个。", wave), "",
    "### 3.2 MOVER（只报文件名与大小；`EPIC_MRN_PAT_ID.csv` 不碰，不列）", "", "| 文件 | 大小 |", "|---|---|", sprintf("| `%s` | %.1f MB |", MVI$file, MVI$bytes / 1024^2), "",
    sprintf("- 文件名像波形数据的文件：%s。", if (nrow(mwave)) paste0("`", mwave$file, "`", collapse = "、") else "没有"), "",
    "### 3.3 代码确认", "", "| 函数 | 文件 | 签名 | 冻结版本（v3-prereal-freeze-r2）与 HEAD 的定义相同 |", "|---|---|---|---|",
    sprintf("| `%s` | `%s` | `%s` | %s |", CODE$fn, CODE$file, CODE$sig, ifelse(CODE$same, "是", "**否**")), "",
    sprintf("- `R/U28_lib_m.R` 整个文件：冻结版本 MD5 %s，HEAD %s（不同只在 U42 更正的 `m_segments_d3`，本任务不用）；`U_moduleA_engine.R`：冻结 %s，HEAD %s（%s）。",
            LIBMD5[["frozen"]], LIBMD5[["head"]], AMD5[["frozen"]], AMD5[["head"]], if (AMD5[["frozen"]] == AMD5[["head"]]) "逐字节相同" else "不同"),
    "- 遮挡可以只在 `m_points` 的输出上筛点实现：`m_segments(P, NULL, win, \"spec\", 上限)` 只读点表 `P`（LOG_ID、src、t、map）与时间窗，`m_count(S, win)` 只读区段与时间窗；删去 `P` 中的行即是遮挡，沿用与计数都由冻结函数完成，不需要新写计时逻辑。本任务没有做任何遮挡。", "",
    "### 3.4 已有输出能否复用（只列文件名与结构，不计算任何数值）", "", "| 文件 | 存在 | 结构（列表元素与列名） |", "|---|---|---|",
    sprintf("| `%s` | %s | %s |", EX$file, ifelse(EX$exists, "是", "否"), gsub("\\|", "/", EX$structure)), "",
    sprintf("- U30 D-b：`derived_local/U30/run1` 中的文件：%s。`R/U30_aggregation.R` 只写汇总表，没有逐例中间结果。", if (length(U30F)) paste0("`", U30F, "`", collapse = "、") else "（无）"),
    "- 是否由已有输出计算 S1，由 Claude 在冻结 U44 时决定；本任务没有用这些文件计算覆盖率或分类转移。", "",
    "### 3.5 计时", "", "用时随机器状态变化，写在单独的文件 `U43_timing.md` 中（不参与两次运行的逐字节比较）。")
  L }
writeLines(c("# U43：遮挡实验前的数据可行性盘点（output_safe 版：计数 1–10 显示为 <11）", "", "计划 `protocol/U43_plan.md`（238b2ff）。只用暴露数据，不读结局；不做任何遮挡，不计算覆盖率或分类转移。函数取自 tag `v3-prereal-freeze-r2`（导出到临时文件夹后 source）。", "", build(TRUE)), file.path(OD, "U43_feasibility.md"), useBytes = TRUE)
writeLines(c("**U43: data feasibility for the masking stress test (exact counts; exposure data only).**", "", build(FALSE)), file.path(OD, "U43_feasibility_exact.md"), useBytes = TRUE)
nref <- REF$C$full + REF$R0$full + REF$VDB$full; per <- TIM$sec / TIM$n
SC <- data.table(scen = c("S0 不遮挡", "S1 定时取点（3 分钟 × 3 个起点 + 5 分钟 × 5 个起点）× 上限 5、15", "S2 移植袖带模式：R = 20 × 上限 1、2、3、5、10、15", "S2b：R = 20 × 上限 5、15", "S2c：R = 20 × 上限 5、15", "S3 连续中断：G = 5、10、20 × 20 个起点 × 上限 5、15", "S4 最不利中断（参考标记病例；G = 1–30 × 每个起点，上限 5）"),
                 runs = c(1, 8 * 2, 20 * 6, 20 * 2, 20 * 2, 3 * 20 * 2, NA))
s4n <- REF$C$h_gt + REF$R0$h_gt + REF$VDB$h_gt; s4per <- 30 * mean(c(REF$C$full_mon_med, REF$R0$full_mon_med, REF$VDB$full_mon_med))
SC[is.na(runs), runs := s4per]; SC[, cases := c(rep(nref, 6), s4n)]; SC[, hours := runs * cases * per / 3600]
writeLines(c("# U43 计时（只报用时，不报任何结果数值）", "", sprintf("开发集（U35 MOVER 分析人群中研究队列以外患者的动脉线病例，按 LOG_ID 排序的前 100 例中监测期大于 0 的 %d 例）：每例一次 5 分钟上限的规格计算（只用动脉点，时间窗为监测期；`m_segments` + `m_count`），合计 %.2f 秒，每例 %.3f 秒（不含读入数据）。", TIM$n, TIM$sec, per), "",
  "按 U44 草案（MD5 e9d77c09…）各场景外推（假设：参考病例 = 三个队列中 R1 完全覆盖的病例；每例运算一次的用时与开发集相同；S4 的起点数取监测期中位数的分钟数；只算 `m_segments` + `m_count`，不含取点、读入与汇总）：", "",
  "| 场景 | 每例运算次数 | 病例 | 预计小时 |", "|---|---|---|---|", sprintf("| %s | %.0f | %.0f | %.2f |", SC$scen, SC$runs, SC$cases, SC$hours), "", sprintf("合计约 %.1f 小时（单进程）。", sum(SC$hours))), file.path(OD, "U43_timing.md"), useBytes = TRUE)
cat("U43 done\n")
