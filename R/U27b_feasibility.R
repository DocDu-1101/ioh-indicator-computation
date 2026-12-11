# ============================================================
# U27b（作者指令 2026-10-22 10:30）：登记前的可行性核对——只报计数、覆盖率和字段是否存在
#   一 人群 C（r3）与 U24b 可行性人群（1,966 台）的重叠（只看成员身份）与排除原因；U24b「按大类」的分组定义（原文引用代码）
#   二 动脉线病人：R0 引擎规则（时间窗内有效有创 MAP ≥10 条）与「时间窗内有任何有创 MAP」，R0 与人群 C
#   三 VitalDB：时间字段、血压来源、NIBP 读数间隔、ART 与 NIBP 同一分钟并存
# 规则：不读、不算、不连接人群 C 的任何真实结局（patient_information 只读 UC0_INFO_COLS，其中没有 DISCH_DISP、LOS、HOSP_DISCH_TIME；
#   analysis_data.csv 只读 LOG_ID、协变量与 bp_source）。任何人群中都不计算低血压分钟数、BP-03 状态或任何标记比例：
#   「血压数据合格」只用读数个数与监测分钟（cov_only()：R_exposure_engine.R::bp_metrics 的前半段，不含任何阈值），不调用 bp_metrics 与 pop_R0
# 计数 1–10 写 <11，0 写 0（MOVER 与 VitalDB 一律）。不打印任何行级数据
# 输出：output_safe/U27b_feasibility.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/U24b_lib.R")
source("R/UC0_lib.R"); source("R/UC0b_lib.R"); source("R/UC0b2_lib.R"); source("R/UC0b3_lib.R")
suppressPackageStartupMessages(library(arrow))
say <- function(...) message(format(Sys.time(), "%H:%M:%S "), ...)
must <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) stop("步骤重试 3 次仍失败：", r$msg); r }
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
fn <- function(n) vapply(n, function(x) if (is.na(x)) "NA" else if (x == 0) "0" else fmt_n(x), "")      # 0 写 0，1–10 写 <11
pct <- function(x, n) ifelse(x >= MIN_CELL & (n - x >= MIN_CELL | n == x), sprintf("%s (%.1f%%)", fn(x), 100 * x / n), ifelse(x < MIN_CELL, fn(x), sprintf("%s（其余 <11）", fn(x))))
q3 <- function(x, d = 1) { x <- x[!is.na(x)]; if (length(x) < MIN_CELL) return("—"); q <- quantile(x, c(.5, .25, .75), names = FALSE); sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f)"), q[1], q[2], q[3]) }
# 一组加总已知的计数中恰有一格为 1–10 时，再隐藏一格（最小的其余非零格），以免由合计推出
comp <- function(v) { s <- fn(v); small <- v >= 1 & v < MIN_CELL
  if (sum(small) == 1) { o <- which(!small & v > 0); if (length(o)) s[o[which.min(v[o])]] <- "隐藏" }; s }
# 读数个数与监测分钟（bp_metrics 的前半段：时间窗、伪差范围、有创优先、同一时刻去重、每个读数延续 ≤carry 分钟；不涉及任何 MAP 阈值）
cov_only <- function(bp, win, carry = 15, rng = c(20, 200), art_min = 10) {
  b <- bp[!is.na(map) & !is.na(t) & map >= rng[1] & map <= rng[2]]
  b <- merge(b, win[!is.na(win_start) & !is.na(win_end), .(LOG_ID, win_start, win_end)], by = "LOG_ID")[t >= win_start & t <= win_end]
  b[, n_art := sum(source == "有创动脉"), by = LOG_ID]
  b <- b[(n_art >= art_min & source == "有创动脉") | (n_art < art_min & source == "无创袖带")]
  b[, keep := is_map == max(is_map), by = .(LOG_ID, t)]
  b <- b[keep == TRUE, .(source = source[1]), by = .(LOG_ID, t, win_start, win_end)]
  setorder(b, LOG_ID, t); b[, t_next := shift(t, type = "lead"), by = LOG_ID]
  b[, t_stop := pmin(fifelse(is.na(t_next), win_end, t_next), t + carry * 60, win_end)][, dur := pmax(as.numeric(difftime(t_stop, t, units = "mins")), 0)]
  b[, .(n_readings = .N, bp_source = source[1], monitored_min = sum(dur)), by = LOG_ID] }
# 时间窗内有效（20–200 mmHg）有创读数的条数（去重之前，与 bp_metrics 的 n_art 相同）
art_n <- function(bp, win) merge(bp[!is.na(map) & map >= 20 & map <= 200, .(LOG_ID, t, source)], win[, .(LOG_ID, win_start, win_end)], by = "LOG_ID")[
  t >= win_start & t <= win_end, .(n_art = sum(source == "有创动脉")), by = LOG_ID]

# ---------- 0. 人群（只读 ID、协变量与成员身份） ----------
say("人群")
cand_r0 <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
aR <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "age", "female", "asa", "proc_group", "mis", "case_min", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia", "bp_source"),
            colClasses = list(character = "LOG_ID"))[LOG_ID %in% cand_r0$LOG_ID]
aR[, `:=`(asa3 = asa3_of(asa), proc = factor(proc_group, levels = names(GRP_LAB)), log_dur = log(case_min))]
r0 <- aR[complete.cases(aR[, COV_FULL, with = FALSE])]; stopifnot(nrow(r0) == 730)        # 与 U12_lib.R::pop_R0 相同的完整病例规则（不读低血压列）
r0_mrns <- unique(cand_r0[LOG_ID %in% r0$LOG_ID]$MRN); stopifnot(length(r0_mrns) == 730)
cid <- fread(file.path(LOCAL_DIR, "C0b3_confirm_ids.csv"), colClasses = "character"); stopifnot(nrow(cid) == 1690, !anyDuplicated(cid$MRN))
cg8 <- as.data.table(read_parquet(file.path(LOCAL_DIR, "C0b3_confirm_exposure.parquet"), col_select = c("LOG_ID", "g8", "art")))
cid <- merge(cid, cg8, by = "LOG_ID"); stopifnot(nrow(cid) == 1690)
uid <- as.data.table(read_parquet(file.path(LOCAL_DIR, "u24b_confirm_ids.parquet"))); stopifnot(identical(names(uid), c("LOG_ID", "MRN")), nrow(uid) == 1966, !anyDuplicated(uid$MRN))
cand3 <- fread(file.path(LOCAL_DIR, "uc0b3_candidate_ids.csv"), colClasses = "character"); stopifnot(nrow(cand3) == 2010)
need <- unique(c(uid$LOG_ID, cand3$LOG_ID, cid$LOG_ID, cand_r0$LOG_ID))
info <- unique(fread(find_file("patient_information"), select = UC0_INFO_COLS, colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% need]
stopifnot(!any(c("DISCH_DISP", "LOS", "HOSP_DISCH_TIME") %in% names(info)))
info[, `:=`(P = toupper(PRIMARY_PROCEDURE_NM), pn = tolower(PRIMARY_PROCEDURE_NM))]
cg <- uc0b3_category(info$P, info$pn); info[, `:=`(big = cg$big, proc_group = cg$sub)]
info[, `:=`(age = suppressWarnings(as.numeric(BIRTH_DATE)), bariatric = grepl(UC0_BARIATRIC, P, perl = TRUE),
            transplant = grepl("\\bTRANSPLANT[A-Z]*\\b|\\bPROCUREMENT\\b", P, perl = TRUE), donor = grepl("\\bDONOR\\b", P, perl = TRUE),
            outpt = PATIENT_CLASS_NM %in% "Hospital Outpatient Surgery", u24cat = conf_category(P))]       # 与 R/UC0b3_lib.R::uc0b3_candidates 相同的表达式
info <- uc0_windows(info)

# ---------- 血压行（只为 R0 候选与 r3 候选；与 R/UC0b3_exposure.R 相同的读法） ----------
say("读取血压行")
ids_r1 <- fread(file.path(LOCAL_DIR, "uc0b_candidate_ids.csv"), colClasses = "character")$LOG_ID
rd_parts <- function(dir) rbindlist(lapply(list.files(file.path(LOCAL_DIR, dir), "\\.parquet$", full.names = TRUE), function(p) as.data.table(read_parquet(p))), fill = TRUE)
raw <- must(function() rbind(rd_parts("uc0b_bp_parts"), rd_parts("uc0b2_bp_parts")[!LOG_ID %in% ids_r1], fill = TRUE))
raw <- raw[LOG_ID %in% c(cand_r0$LOG_ID, cand3$LOG_ID)]; bp <- must(prep_bp_rows, raw); rm(raw); invisible(gc())
WIN <- info[, .(LOG_ID, win_start, win_end, case_min)]

# ---------- cov_only 在 R0 候选上与 03 的合格标记逐台核对 ----------
say("R0 核对")
cR <- merge(WIN[LOG_ID %in% cand_r0$LOG_ID, .(LOG_ID, case_min)], cov_only(bp[LOG_ID %in% cand_r0$LOG_ID], WIN[LOG_ID %in% cand_r0$LOG_ID]), by = "LOG_ID", all.x = TRUE)
cR[, adequate := (!is.na(n_readings) & n_readings >= 10 & monitored_min / case_min >= 0.5) %in% TRUE]
e03 <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), select = c("LOG_ID", "n_readings", "monitored_min", "adequate"), colClasses = list(character = "LOG_ID"))[, adequate := as.logical(adequate) %in% TRUE]
k03 <- merge(e03, cR, by = "LOG_ID", suffixes = c("_03", "_u")); stopifnot(nrow(k03) == nrow(cand_r0))
chk_adeq <- identical(k03$adequate_03, k03$adequate_u); chk_mon <- max(abs(k03$monitored_min_03 - k03$monitored_min_u), na.rm = TRUE)
if (!chk_adeq || chk_mon > 1e-9) stop("cov_only 在 R0 候选上没有重现 03：合格标记一致 ", chk_adeq, "；监测分钟最大差 ", chk_mon)

# ---------- r3 候选 → 人群 C：按 r3 的流程重现（合格 → 无透析／ESRD → 每人首台） ----------
say("重现人群 C")
d3 <- info[LOG_ID %in% cand3$LOG_ID]; stopifnot(nrow(d3) == 2010)
c3 <- cov_only(bp[LOG_ID %in% d3$LOG_ID], WIN[LOG_ID %in% d3$LOG_ID]); d3 <- merge(d3, c3, by = "LOG_ID", all.x = TRUE)
d3[, adequate := (!is.na(n_readings) & n_readings >= 10 & monitored_min / case_min >= 0.5) %in% TRUE]
d3 <- must(uc0_covariates, d3)
f1 <- d3[adequate == TRUE]; f2 <- f1[dx_esrd == 0]; setorder(f2, MRN, in_or); f3 <- f2[, .SD[1], by = MRN]
flow_ok <- c(nrow(f1) == 1776, nrow(f2) == 1733, nrow(f3) == 1690, setequal(f3$LOG_ID, cid$LOG_ID))
if (!all(flow_ok)) stop("没有重现人群 C 的流程（1,776 / 1,733 / 1,690 / 同一组 LOG_ID）：", paste(flow_ok, collapse = " "))

# ---------- 一 1–2：重叠与排除原因 ----------
say("重叠")
u <- merge(uid, info[, .(LOG_ID, big, bariatric, transplant, donor, outpt, age, u24cat, P)], by = "LOG_ID", all.x = TRUE); stopifnot(nrow(u) == 1966, !anyNA(u$u24cat))
u <- merge(u, d3[, .(LOG_ID, adequate, esrd = dx_esrd)], by = "LOG_ID", all.x = TRUE)
u[, inC := LOG_ID %in% cid$LOG_ID][, mrnC := MRN %in% cid$MRN]
# r3 候选条件逐条套到 1,966 台上，应正好得到 1,966 ∩ r3 候选
pass <- u[!is.na(big) & !MRN %in% r0_mrns & !bariatric & !transplant & !donor & !outpt & (age >= 18) %in% TRUE]$LOG_ID
stopifnot(setequal(pass, intersect(u$LOG_ID, cand3$LOG_ID)))
RS <- c("减重", "移植或供体", "门诊", "血压数据不足", "透析或终末期肾病", "R0", "其他：不符合人群 C 的手术名称规则", "其他：年龄 <18 岁",
        "其他：同一病人在人群 C 中入选的是另一台手术", "其他：未解释")
u[, reason := fcase(inC, "在人群 C 中", bariatric, "减重", transplant | donor, "移植或供体", outpt, "门诊", MRN %in% r0_mrns, "R0", is.na(big), RS[7], !(age >= 18) %in% TRUE, RS[8],
                    adequate %in% FALSE, "血压数据不足", esrd %in% 1L, "透析或终末期肾病", mrnC, RS[9], default = RS[10])]
ov <- data.table(g8 = G8)[, .(C台数 = sum(cid$g8 == g8), 同一台手术 = sum(cid$g8 == g8 & cid$LOG_ID %in% uid$LOG_ID), 同一病人 = sum(cid$g8 == g8 & cid$MRN %in% uid$MRN)), by = g8]
ovt <- data.table(术式组 = c(ov$g8, "合计"), `人群 C（台）` = fn(c(ov$C台数, sum(ov$C台数))), `其中这台手术属于 1,966 台` = fn(c(ov$同一台手术, sum(ov$同一台手术))),
                  `其中这名病人在 1,966 台中（不论哪一台）` = fn(c(ov$同一病人, sum(ov$同一病人))))
nr <- u[reason != "在人群 C 中", .N, by = reason]; nr <- merge(data.table(reason = RS), nr, by = "reason", all.x = TRUE)[order(match(reason, RS))][is.na(N), N := 0L]
rt <- data.table(排除原因 = c(nr$reason, "合计（1,966 台中不在人群 C 的）"), 台数 = c(comp(nr$N), fn(sum(nr$N))))
nm7 <- u[reason == RS[7], .N, by = .(手术名称 = P, U24b大类 = u24cat)][order(-N)]
nm9 <- u[reason == RS[9], .N, by = .(U24b大类 = u24cat)][order(-N)]
xt <- dcast(u[inC == TRUE][cid, on = "LOG_ID", nomatch = 0L][, .N, by = .(U24b大类 = u24cat, g8)], U24b大类 ~ g8, value.var = "N", fill = 0L)
for (k in setdiff(names(xt), "U24b大类")) xt[[k]] <- fn(xt[[k]])
setcolorder(xt, c("U24b大类", intersect(G8, names(xt)))); xt <- xt[order(match(U24b大类, CATS5 <- c("结直肠", "上消化道", "肝胆胰", "泌尿", "妇科", "其他")))]
q24 <- readLines("R/U24b_lib.R", encoding = "UTF-8"); i1 <- grep("^CONF_TERMS <- ", q24); i2 <- grep("^INPT <- ", q24) - 1L
q24b <- readLines("R/U24b_check_inputs.R", encoding = "UTF-8"); j1 <- grep("^CATS5 <- ", q24b)

# ---------- 二 动脉线病人 ----------
say("动脉线")
nR <- art_n(bp[LOG_ID %in% r0$LOG_ID], WIN[LOG_ID %in% r0$LOG_ID]); nC <- art_n(bp[LOG_ID %in% cid$LOG_ID], WIN[LOG_ID %in% cid$LOG_ID])
art <- data.table(人群 = c("R0（730 台）", "人群 C r3（1,690 台）"),
  `R0 引擎规则：时间窗内有效有创 MAP ≥10 条（有创优先）` = c(pct(sum(nR$n_art >= 10), 730), pct(sum(nC$n_art >= 10), 1690)),
  `时间窗内有任何有效有创 MAP（≥1 条）` = c(pct(sum(nR$n_art >= 1), 730), pct(sum(nC$n_art >= 1), 1690)))
art_chk <- c(R0_10 = sum(nR$n_art >= 10), R0_1 = sum(nR$n_art >= 1), R0_src = sum(r0$bp_source == "有创动脉"), C_10 = sum(nC$n_art >= 10), C_1 = sum(nC$n_art >= 1), C_src = sum(cid$art == 1))

# ---------- 三 VitalDB ----------
say("VitalDB")
LOC <- "vitaldb_local"; T0 <- as.POSIXct("2000-01-01", tz = "UTC")
vid <- fread(file.path(LOC, "cohort_r2_ids.csv"))[cohort == "main"]; stopifnot(nrow(vid) == 1363)
TCOL <- c("casestart", "caseend", "anestart", "aneend", "opstart", "opend")
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", TCOL), na.strings = NA_STRINGS)[caseid %in% vid$caseid]; stopifnot(nrow(cs) == 1363)
rd <- as.data.table(read_parquet(file.path(LOC, "bp_readings_r2.parquet"), col_select = c("caseid", "src", "sec", "val")))[caseid %in% vid$caseid]
an <- cs[, .(caseid, a0 = as.numeric(anestart), a1 = as.numeric(aneend))]
rw <- merge(rd[val >= 20 & val <= 200], an, by = "caseid")[sec >= a0 & sec <= a1]                                   # 麻醉窗内的有效读数
rmin <- rw[, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]                                   # 每分钟中位数（同 U5）
na_min <- rmin[src == "art", .N, by = caseid]; ids745 <- na_min[N >= 10]$caseid                                       # R0 规则：每分钟有创读数 ≥10 → 有创来源（同 U5 的 idsV）
chk745 <- length(ids745) == 745
POPS <- list(`主要人群（1,363）` = vid$caseid, `其中有动脉来源（Module A，745）` = ids745)
vt <- rbindlist(lapply(names(POPS), function(p) { ii <- POPS[[p]]; x <- cs[caseid %in% ii]; n <- length(ii)
  data.table(人群 = p, 字段 = TCOL, `有记录` = vapply(TCOL, function(k) pct(sum(!is.na(x[[k]])), n), "")) }))
vt <- dcast(vt, 字段 ~ 人群, value.var = "有记录")[order(match(字段, TCOL))]
gap <- function(ii) { x <- cs[caseid %in% ii]; data.table(间隔 = c("anestart − casestart", "opstart − anestart", "opend − opstart", "aneend − opend", "caseend − aneend"),
  `分钟：中位数 (IQR)` = c(q3((x$anestart - x$casestart) / 60), q3((x$opstart - x$anestart) / 60), q3((x$opend - x$opstart) / 60), q3((x$aneend - x$opend) / 60), q3((x$caseend - x$aneend) / 60))) }
gt <- merge(gap(vid$caseid), gap(ids745), by = "间隔", suffixes = c("（1,363）", "（745）"), sort = FALSE)
ord <- function(ii) { x <- cs[caseid %in% ii]; n <- nrow(x)                                                            # 哪个时间点最早／最晚（只用时间字段）
  c(pct(sum(x$anestart < x$casestart, na.rm = TRUE), n), pct(sum(x$caseend > x$aneend, na.rm = TRUE), n),
    pct(sum(pmin(x$casestart, x$anestart, x$opstart, na.rm = TRUE) == x$anestart, na.rm = TRUE), n), pct(sum(pmax(x$caseend, x$aneend, x$opend, na.rm = TRUE) == x$caseend, na.rm = TRUE), n)) }
ot <- data.table(项目 = c("anestart 早于 casestart（麻醉在记录开始之前就已开始）", "caseend 晚于 aneend（麻醉结束后仍在记录）", "anestart 是六个时间点中最早的（与其他并列也算）", "caseend 是六个时间点中最晚的（与其他并列也算）"),
                 `主要人群（1,363）` = ord(vid$caseid), `其中有动脉来源（745）` = ord(ids745))
SRC_ITEMS <- c("有 ART MAP 通道（Solar8000/ART_MBP）", "有 NIBP MAP 通道（Solar8000/NIBP_MBP）", "两个通道都有",
               "麻醉窗内有有效 ART MAP（20–200）", "麻醉窗内有有效 NIBP MAP（20–200）", "麻醉窗内两者都有")
src <- rbindlist(lapply(names(POPS), function(p) { ii <- POPS[[p]]; n <- length(ii)
  ch_a <- unique(rd[caseid %in% ii & src == "art"]$caseid); ch_n <- unique(rd[caseid %in% ii & src == "nibp"]$caseid)
  w_a <- unique(rw[caseid %in% ii & src == "art"]$caseid); w_n <- unique(rw[caseid %in% ii & src == "nibp"]$caseid)
  data.table(人群 = p, 项目 = SRC_ITEMS,
             人数 = c(pct(length(ch_a), n), pct(length(ch_n), n), pct(length(intersect(ch_a, ch_n)), n), pct(length(w_a), n), pct(length(w_n), n), pct(length(intersect(w_a, w_n)), n))) }))
src <- dcast(src, 项目 ~ 人群, value.var = "人数")[order(match(项目, SRC_ITEMS))]
nb <- rw[src == "nibp"][order(caseid, sec)][, g := c(diff(sec), NA) / 60, by = caseid][!is.na(g)]
nbc <- nb[, .(med = median(g), k = .N + 1L), by = caseid]
ivt <- rbindlist(lapply(names(POPS), function(p) { x <- nbc[caseid %in% POPS[[p]]]
  data.table(人群 = p, `纳入的手术（麻醉窗内 ≥2 次 NIBP）` = fn(nrow(x)), `每台相邻间隔中位数（分钟）：中位数 (IQR)` = q3(x$med), `每台 NIBP 次数：中位数 (IQR)` = q3(x$k, 0)) }))
co <- rmin[, .(art = any(src == "art"), nibp = any(src == "nibp")), by = .(caseid, sec)][art & nibp, .N, by = caseid]
cot <- rbindlist(lapply(names(POPS), function(p) { x <- co[caseid %in% POPS[[p]]]; n <- length(POPS[[p]])
  data.table(人群 = p, `至少一分钟同时有 ART 与 NIBP 的手术` = pct(nrow(x), n), `这类分钟数：中位数 (IQR)（在有并存的手术中）` = q3(x$N, 0)) }))

# ---------- 报告 ----------
say("写报告")
L <- c("# U27b：登记前的可行性核对（计数、覆盖率与字段）", "",
  sprintf("生成时间：%s　　脚本：`R/U27b_feasibility.R`（作者指令 2026-10-22 10:30）。", format(Sys.time(), "%Y-%m-%d %H:%M")),
  "没有读取、计算或连接人群 C 的任何真实结局；任何人群中都没有计算低血压分钟数、BP-03 状态或任何标记比例（「血压数据合格」只用读数个数与监测分钟重算）。计数 1–10 写 <11，0 写 0（MOVER 与 VitalDB 一律）；一组加总已知的计数中只有一格 <11 时，再隐藏一格。", "",
  "## 核对", "",
  sprintf("- 「血压数据合格」的重算（只用读数个数与监测分钟）在 R0 的 %s 台候选上与 03 逐台一致：合格标记相同，监测分钟最大差 %.1e。", fn(nrow(cand_r0)), chk_mon),
  "- 用同一重算按 r3 的流程（血压数据合格 → 无透析／终末期肾病 → 每名病人首次手术）从 r3 候选 2,010 台得到 1,776 / 1,733 / 1,690 台，最后一组与人群 C 的 LOG_ID 完全相同。",
  "- 把 r3 候选的名称、R0、减重、移植／供体、门诊、年龄条件逐条套到 1,966 台上，得到的正是 1,966 台与 r3 候选的交集。", "",
  "## 一、人群 C 与 U24b 可行性人群（1,966 台）的重叠（只看成员身份）", "",
  "### 1. 人群 C 中属于这 1,966 台的", "",
  "U24b 的 1,966 台是每名病人一台（按进手术室时间取第一台），人群 C 也是每名病人一台；两者对同一病人可能选了不同的手术，所以分别按「同一台手术（LOG_ID）」和「同一病人（MRN）」计。", "",
  mdt(ovt), "",
  "人群 C 与 1,966 台都有的手术，按 U24b 大类 × 人群 C 术式组：", "", mdt(xt), "",
  "### 2. 1,966 台中不在人群 C 的，按排除原因", "",
  "每台只计第一个不符合的条件，判断顺序：减重 → 移植或供体 → 门诊 → R0 病人 → 人群 C 的手术名称规则 → 年龄 → 血压数据合格 → 透析／终末期肾病 → 每名病人首次手术。前四项是按实质原因先判（例如袖状胃切除在人群 C 的建立流程中先被胃肠名称规则挡在候选之外，这里仍计为「减重」），其后按人群 C 的建立顺序。减重、移植／供体的判定用人群 C 的同一组正则（`R/UC0_lib.R::UC0_BARIATRIC`；`R/UC0b3_lib.R::uc0b3_candidates`）。", "",
  mdt(rt), "",
  if (nr[reason == "R0"]$N == 0) sprintf("- R0 为 0 的原因：U24b 的 1,966 台在建立时就排除了 R0 全部候选病人（cohort_candidates，%s 名）的 MRN，比人群 C 只排除 R0 的 730 名更宽。", fn(uniqueN(cand_r0$MRN))) else character(),
  if (nr[reason == "门诊"]$N == 0) "- 门诊为 0 的原因：U24b 只纳入住院类别（Hospital Inpatient Surgery、Inpatient Admission），人群 C 排除的是 Hospital Outpatient Surgery。" else character(),
  "- 「同一病人在人群 C 中入选的是另一台手术」：这台手术通过了人群 C 的前面各项条件，但人群 C 对这名病人选的是另一台（每名病人取首次符合全部条件的手术）。", "")
if (nrow(nm7)) L <- c(L, sprintf("**不符合人群 C 手术名称规则的手术，按手术名称（%s 台；共 %d 个名称；前 25 个）**", rt[排除原因 == RS[7]]$台数, nrow(nm7)), "", mdt(head(nm7, 25)[, .(手术名称, U24b大类, 台数 = fn(N))]), "")
if (nrow(nm9)) L <- c(L, "**「同一病人在人群 C 中入选的是另一台手术」按 U24b 大类**", "", mdt(nm9[, .(U24b大类, 台数 = comp(N))]), "")
L <- c(L, "### 3. U24b「按大类」汇总所用的分组定义（原文引用代码）", "",
  "定义写在 `R/U24b_lib.R`（`conf_category()`，按顺序判定，先命中的为准；`W24()` 为整词匹配），汇总表的大类顺序写在 `R/U24b_check_inputs.R`：", "",
  "```r", q24[i1:i2], q24b[j1], "```", "",
  "人群定义（`output_safe/U24b_input_check.md` 1.5 节原文）：MOVER 全库成人（≥18 岁）住院手术（PATIENT_CLASS_NM 为 Hospital Inpatient Surgery 或 Inpatient Admission），手术名称整词含上列 CONF_TERMS，或 HYSTERECTOMY 且含 RADICAL 或 ABDOMINAL；排除 R0 候选病人的 MRN；每人取第一台（按进手术室时间）。", "",
  "## 二、动脉线病人的定义", "",
  "时间窗同 03（进出手术室，缺失时用麻醉起止）；有效 = MAP 在 20–200 mmHg（直接记录的 MAP，或由收缩压／舒张压计算，`R_exposure_engine.R::prep_bp_rows`）；条数在同一时刻去重之前计（与 `bp_metrics()` 判定数据源时的计数相同）。", "",
  mdt(art), "",
  sprintf("- 核对：R0 按 ≥10 条为 %s 台，与 analysis_data 的 bp_source（有创动脉）%s 台一致：%s；人群 C 按 ≥10 条为 %s 台，与 C0b r3 输出的 art 列 %s 台一致：%s。",
          fn(art_chk[["R0_10"]]), fn(art_chk[["R0_src"]]), if (art_chk[["R0_10"]] == art_chk[["R0_src"]]) "是" else "**否**", fn(art_chk[["C_10"]]), fn(art_chk[["C_src"]]), if (art_chk[["C_10"]] == art_chk[["C_src"]]) "是" else "**否**"),
  sprintf("- 指令给出的参照：R0 ≥10 条应为 320、≥1 条应为 321（本次 %s、%s）；M_prep_coverage 中 r2（1,691 台）≥1 条为 534（本次 r3 为 %s）。",
          fn(art_chk[["R0_10"]]), fn(art_chk[["R0_1"]]), fn(art_chk[["C_1"]])), "",
  "## 三、VitalDB 中实现模块 M 的可行性（只看字段与覆盖率）", "",
  sprintf("人群：VitalDB 主要人群（`vitaldb_local/cohort_r2_ids.csv` 的 main，1,363 例），以及其中按 R0 规则（麻醉窗内每分钟有创读数 ≥10）选为有创来源的病例（%s 例；Module A 用的 745 例%s）。读数：`vitaldb_local/bp_readings_r2.parquet`（Solar8000/ART_MBP 原始约每 2 秒；Solar8000/NIBP_MBP 每 2 秒写一行、数值保持到下一次测量，已只保留数值改变的行，即每次测量一行）。",
          fn(length(ids745)), if (chk745) "，重现一致" else "，**重现不一致**"), "",
  "### 1. 时间字段", "", mdt(vt), "",
  "相邻时间点之间的分钟数（负数表示前一个时间点反而更早）：", "", mdt(gt), "",
  "时间点的先后：", "", mdt(ot), "",
  "- VitalDB 只有六个与 casestart 相对的秒数（casestart 固定为 0），没有「进手术室」「出手术室」字段。官方说明（`clinical_parameters.csv`）：casestart = Recording Start Time，caseend = Recording End Time，anestart／aneend = Anesthesia start／end time，opstart／opend = Operation start／end time。",
  "- **最接近「进手术室」的是 anestart，最接近「出手术室」的是 caseend。** 理由：进室一定早于记录到的任何事件，所以最早的那个时间点最接近进室；上表显示多数病例中 anestart 早于 casestart（麻醉开始后监护仪才开始记录，中位约早 12 分钟），是六个时间点中最早的。出室一定晚于记录到的任何事件；caseend 在多数病例中晚于 aneend，是最晚的。两者都只是近似：真正的进室早于 anestart、出室晚于 caseend，差多少无法从 VitalDB 得知。",
  "- **v2.0 的 VitalDB 暴露用的是 anestart–aneend（麻醉开始到麻醉结束）**：`U3b_vitaldb_cohort_r2.R` 第 107 行 `win_start = T0 + anestart, win_end = T0 + aneend`；Module A（`U5_moduleA_versions.R`）也在麻醉窗内取读数。", "",
  "### 2. 血压来源", "", mdt(src), "",
  "### 3. NIBP 的读数间隔（麻醉窗内）", "",
  "每台手术相邻两次 NIBP 读数间隔的中位数，再报告这些中位数在手术之间的分布。相邻两次读数数值相同时会被合并为一次（数值改变才保留），所以间隔略被高估（U3b 估计约 6% 的测量因此丢失）。", "",
  mdt(ivt), "",
  "### 4. ART 与 NIBP 同一分钟并存（麻醉窗内，按分钟取整）", "", mdt(cot), "",
  "### 5. Module A 的代码能否原样用于模块 M 的 8 种组合（只描述，没有运行模块 M）", "",
  "本机没有找到模块 M 8 种组合的逐项定义（v3.0 方案草稿不在两个仓库中），下面按指令给出的三个维度（来源规则、沿用时长、分辨率）逐项说明；若 8 种组合是这三个维度各两档的全组合，以下说明覆盖全部组合。", "",
  "| 维度 | 现有代码 | 能否原样用 | 需要新写的部分 |", "| --- | --- | --- | --- |",
  "| 来源规则 | `R_exposure_engine.R::bp_metrics()` 有两种：`mode = \"case\"`（整台有创读数 ≥10 则整台用有创，否则整台用袖带；R0 规则）与 `mode = \"hybrid\"`（每个时间点有有创就用有创，否则用袖带）；VitalDB 在 U3b、U5 中按 `case` 规则选来源 | MOVER 与 VitalDB 的每分钟序列都可以直接用这两种规则 | Module A 的区间引擎（`U_moduleA_engine.R::readings_to_iv()`）只接受单一来源的读数，没有来源选择；若模块 M 要在区间引擎上做逐分钟的来源切换（hybrid），需要在调用前先按 `hybrid` 规则合并读数（几行代码），或改用 `bp_metrics()` |",
  "| 沿用时长 | `bp_metrics(carry = )`（分钟）与 `readings_to_iv(carry = )`（秒）都是参数；R0 为 15 分钟，Module A 的 R-hi 为 10 秒、R1 为 2 分钟 | 可以，改参数即可 | 若模块 M 的沿用规则不是「延续到下一读数、最多 X 分钟、不超过窗口末端」这一种（例如 MPOG 式的固定沿用或不沿用），需要新写；`bp_metrics(cap_fixed = )` 已支持「每个读数最多代表固定分钟数」 |",
  "| 分辨率 | VitalDB：原始 ART 约 2 秒（Module A 的 R-hi）与每分钟中位数（R1，与窗口起点对齐；U3b、U5 的 `floor(sec / 60) * 60`）；MOVER 流程表本身约每分钟一条 | VitalDB 两种分辨率都已有现成写法 | MOVER 没有高于每分钟的分辨率；若模块 M 要求其他分辨率（如每 5 分钟取样），Module A 的 `sample_snapshots()`（D1／D2 取样）可以复用 |",
  "| 时间窗 | VitalDB 现有代码一律用 anestart–aneend；MOVER 用进出手术室（缺失时麻醉起止） | 若模块 M 在两个库都用「麻醉起止」或都用「进出手术室」，MOVER 两种时间点都有（M_prep_coverage 中覆盖 >98.5%） | VitalDB 没有进出手术室字段，只能用 casestart／caseend 近似（第 1 项），需要新写这一时间窗并说明其近似性 |",
  "| 输出 | Module A 的 `metrics_all()` 计算的是测量误差与低血压分钟的比较 | 不能原样用于模块 M 的结果定义 | 模块 M 的结果（BP-03 状态等）本批按规则没有计算，需要按 v3.0 方案的定义新写；本批没有运行任何这类计算 |", "")
# 第四部分：文献抓取的结果（R/U27b_literature.R 保存的索引；只列文件，不引用正文）
li <- file.path(OUT_DIR, "literature", "U27b_literature_index.rds")
if (file.exists(li)) { LI <- readRDS(li)
  L <- c(L, "## 四、文献抓取（只抓文本，没有改稿件）", "",
    sprintf("脚本 `R/U27b_literature.R`（NCBI E-utilities 与 Europe PMC REST）；抓取时间 %s；文件在 `output_safe/literature/`（output_safe 不进 git）。每篇一个 txt（题录与摘要）；有开放获取全文的另存 `*_fulltext.txt`（Europe PMC 全文 XML 去掉标签）。", LI$date), "",
    mdt(LI$index), "",
    sprintf("- Christensen AL 等，Anesth Analg 2021;133(2):445–54（稿件参考文献 16）：PubMed 检索式 `%s` 唯一命中 PMID %s；DOI **%s**（PubMed XML 的 ArticleId）。", 'Christensen AL[au] AND "Anesth Analg"[ta] AND 2021[dp] AND 445[pg]',
            paste(LI$christensen$pmid, collapse = ","), LI$christensen$doi),
    "- PMC12621648 与 PMID 39813323 在 PMC 中有免费全文（PMCID 见表），但 Europe PMC 标为非开放获取、没有可下载的全文 XML；按指令只保存开放获取全文，这两篇只保存了题录与摘要。",
    sprintf("- PubMed 检索：检索式 `%s`；检索日期 %s；命中 %s 条，少于 40 条，全部保存（排序 relevance，即 PubMed 网站默认的 Best Match）。", LI$query, LI$date, LI$count), "") }
L <- c(L, "## 五、其他", "", "- U26 表中「与 H4 相比 −2」一格：按作者指示不改。原因：复合结局和各成分的总数都要发表，重叠人数本来就能从总数推算出来；稿件按作者决定写精确数。已记入进度文件。", "")
writeLines(L, file.path(OUT_DIR, "U27b_feasibility.md"), useBytes = TRUE)
say("完成")
