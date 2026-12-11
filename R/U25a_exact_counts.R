# ============================================================
# U25a（2026-10-21）：稿件的精确计数（作者 2026-10-16 决定：稿件写精确数；<11 只是 output_safe 的内部规则）——只读，不拟合任何模型，不输出行级数据
# 来源：
#   1 U23、U24、U24b 正式运行（U14 双次运行 U23_real、U24_real、U24b_real）已保存的全精度结果 derived_local/U14_double/<名称>/run1|run2/<名称>_results.rds；
#     所用的每个值在两次运行中必须逐项相同，并先核对同表中已公开的数字（锚点）全部相符，否则停止
#   2 R0 时期两处（正文 [n]）：术中输血记录台数（05d_posthoc3.R D 节的写法）、无同器官肿瘤诊断的手术（R4_cohort_audit.R C 节的写法）；先重现已报告的 579 与 12
#   3 U25a 指令第 3c 步的三处事实：出血记录 579 与 493 的差别分解；非回家出院两种归类的差别（DISCH_DISP 取值）；恰好 15 分钟的病人数
# 口令：读取任何真实结局（已保存的真实结果、DISCH_DISP、死亡）之前须 U_REAL_OUTCOME=YES_AFTER_OSF_V2（只在运行命令的进程环境中设置）
# 输出：derived_local/U25a_exact_counts.rds（只有汇总数）与 manuscript/U25a_exact_counts_log.md（不放进 output_safe）
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
suppressPackageStartupMessages(library(arrow))
if (!identical(Sys.getenv("U_REAL_OUTCOME"), "YES_AFTER_OSF_V2")) stop("已拦截：未设置读取真实结局的口令")
OUT_RDS <- if (nzchar(Sys.getenv("U25A_OUT_RDS"))) Sys.getenv("U25A_OUT_RDS") else file.path(LOCAL_DIR, "U25a_exact_counts.rds")
anchor <- function(ok, what) if (!isTRUE(all(ok))) stop("锚点不符：", what)
same2 <- function(name, pick) { f <- function(k) pick(readRDS(file.path(LOCAL_DIR, "U14_double", name, paste0("run", k), sub("_real$", "_results.rds", name))))
  a <- f(1); b <- f(2); if (!identical(a, b)) stop("两次运行不一致：", name); a }
V <- list()

# ---------- 1. U23 P1（S17a、S17b、S17 数据质量句） ----------
P1 <- same2("U23_real", function(R) R$P1)
M <- P1$M; anchor(identical(rownames(M), c("0", ">0–5", ">5–15", ">15–30", ">30")) && identical(colnames(M), c("None", "Bolus only", "Infusion (any)")), "S17a 行列名")
anchor(c(rowSums(M) == c(149, 139, 171, 104, 167), M[3, ] == c(14, 142, 15), M[1, 1] == 84, M[2, 2] == 103, M[5, 2] == 115, colSums(M) == c(137, 508, 85)), "S17a 已公开格")
bd <- as.data.table(P1$by_drug)[match(c("Phenylephrine", "Norepinephrine", "Epinephrine", "Vasopressin", "Ephedrine"), drug)]
anchor(c(unlist(bd[1, .(bol_s, inf_s, bol_r, inf_r)]) == c(479, 75, 3546, 874), bd[2]$bol_r == 30, bd[2]$inf_r == 137, bd[3]$inf_r == 13,
         bd[4]$bol_s == 64, bd[4]$bol_r == 483, bd[4]$inf_r == 40, bd[5]$bol_s == 381, bd[5]$bol_r == 1333, P1$n_vaso == 593), "S17b 已公开格")
V$S17a <- M; V$S17b <- bd; V$S17_nounit <- P1$nounit; V$S17_nameonly <- P1$nameonly

# ---------- 2. U24（S18c、S18d、S18g、S19a、S19d） ----------
T3 <- same2("U24_real", function(R) R$T3[c("n", "ev", "dth")]); anchor(c(T3$n == 730, T3$ev == 729), "S18c n 与出院数"); V$S18c_deaths <- T3$dth
T4 <- same2("U24_real", function(R) lapply(R$T4, function(q) q[c("n", "p_full", "p_d3", "M")]))
anchor(c(vapply(T4, `[[`, 0, "n") == 320, abs(100 * vapply(T4, `[[`, 0, "p_full") - c(55.6, 9.7, 20.3)) < 0.05, abs(100 * vapply(T4, `[[`, 0, "p_d3") - c(49.7, 6.2, 15.3)) < 0.05), "S18d n 与百分比")
V$S18d <- lapply(T4, function(q) c(both = q$M[1, 1], full_only = q$M[1, 2], d3_only = q$M[2, 1], neither = q$M[2, 2]))
T7 <- as.data.table(same2("U24_real", function(R) R$T7))
pub7 <- data.table(lev = c("<65", "65–74", "≥75", "≥3", "Colorectal", "Pancreatic", "Open", "Laparoscopic or robotic"), gt30 = c(70, 53, 44, 157, 48, 102, 79, 88))
anchor(T7[match(pub7$lev, as.character(lev))]$gt30 == pub7$gt30, "S18g 已公开的 >30 分钟台数")
V$S18g <- T7[, .(grp, lev = as.character(lev), n, gt30)]
H1 <- same2("U24_real", function(R) R$H1$M[c("n", "ev1", "ev2", "grp", "cmp")])
anchor(c(H1$n == 120, H1$ev1 == 17, H1$grp$n == c(24, 51, 16, 29)), "S19a MOVER 可评估数、AKI 数与各组台数")
cm <- as.data.table(H1$cmp)[, .(n = .N, asa_hi = sum(asa_hi), colo = sum(proc == "结直肠"), nobase = sum(nobase), nopost = sum(nopost)), keyby = set]
anchor(c(cm["Included (evaluable)"]$n == 120, cm["Excluded"]$n == 610, cm["Included (evaluable)"]$asa_hi == 109, cm["Excluded"]$asa_hi == 507,
         cm["Included (evaluable)"]$colo == 58, cm["Excluded"]$colo == 371), "S19a 纳入／排除两组的已公开格")
V$S19a <- list(ev2 = H1$ev2, grp = as.data.table(H1$grp)[, .(g = as.character(g), n, ev)], cmp = cm[, .(set, n, nobase, nopost)])
H1b <- same2("U24_real", function(R) R$H1b$M[c("n", "ev", "full", "d3")]); anchor(H1b$n == 66, "S19a A-MOVER 可评估数")
V$S19a_A <- list(ev = H1b$ev, full = as.data.table(H1b$full)[, .(g = as.character(g), n, ev)], d3 = as.data.table(H1b$d3)[, .(g = as.character(g), n, ev)])
H4 <- same2("U24_real", function(R) R$H4$parts); anchor(c(H4[["reop"]] == 78, H4[["nonhome"]] == 62, H4[["any"]] == 127), "S19d 已公开的组成")
V$S19d <- H4

# ---------- 3. U24b X2（S20b 的肝胆组台数） ----------
sev <- as.data.table(same2("U24b_real", function(R) R$X2$sev))
pubs <- data.table(grp = c("ASA", "ASA", "Age", "Age", "Procedure", "Procedure", "Procedure", "Procedure", "Arterial line", "Arterial line"),
                   lev = c("≤2", "≥3", "<75", "≥75", "Colorectal", "Gastric", "Oesophageal", "Pancreatic", "No", "Yes"), n = c(71, 431, 392, 110, 264, 33, 35, 162, 252, 250))
anchor(sev[pubs, on = c("grp", "lev")]$n == pubs$n, "S20b 已公开的各组台数")
V$S20b_hepatobiliary <- sev[grp == "Procedure" & lev == "Hepatobiliary"][, .(n, m1, p5)]

# ---------- 4. R0 时期两处（正文 [n]） ----------
r0 <- pop_R0(FALSE); ids <- r0$LOG_ID; stopifnot(length(ids) == 730)
info <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% ids]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
win <- info[, .(LOG_ID, in_or, out_or)]
# 4a 05d_posthoc3.R D 节：flow_blood_parts，时间窗 [进手术室, 出手术室 + 1 小时]；出血量 QBL|EBL|Blood Loss（0–20,000）；输血 = FLO_NAME 含 Blood Administration 或显示名含 Transfus
parts <- list.files(file.path(LOCAL_DIR, "flow_blood_parts"), pattern = "\\.parquet$", full.names = TRUE); stopifnot(length(parts) == 19)
bl <- rbindlist(lapply(parts, function(p) as.data.table(read_parquet(p))), fill = TRUE)[LOG_ID %in% ids]
bl[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]; bl <- merge(bl, win, by = "LOG_ID")
intra <- bl[t >= in_or & t <= out_or + 3600]
qbl <- intra[grepl("QBL|EBL|[Bb]lood [Ll]oss", FLO_DISPLAY_NAME)][, val := suppressWarnings(as.numeric(MEAS_VALUE))]
n_ebl <- uniqueN(qbl[!is.na(val) & val >= 0 & val <= 20000]$LOG_ID); anchor(n_ebl == 579, "05d 出血量记录 579")
V$ms_transfusion <- uniqueN(intra[grepl("Blood Administration", FLO_NAME) | grepl("[Tt]ransfus", FLO_DISPLAY_NAME)]$LOG_ID)
# 4b R4_cohort_audit.R C 节（原样复制）
ana <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "proc_group"), colClasses = list(character = "LOG_ID"))
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
rd <- function(pattern) { f <- find_file(pattern); h <- names(fread(f, nrows = 0))
  x <- fread(f, select = h[tolower(h) %in% c("log_id", "mrn", "diagnosis_code", "dx_name")], colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE); setnames(x, tolower(names(x)))
  x[, code := toupper(gsub("[^A-Za-z0-9]", "", diagnosis_code))][is.na(code), code := ""]; x[, nm := tolower(dx_name)][is.na(nm), nm := ""]; x }
dv <- rd("patient_visit"); dh <- rd("patient_history")
gi_icd10 <- "^C(1[5-9]|2[0-6])"; gi_icd9 <- "^15[0-79]"
gi_name  <- paste0("malignant neoplasm.*(esoph|stomach|gastr|small intestine|duoden|colon|cecum|rect|sigmoid|anus|anal|liver|hepat|bile|biliary|gallbladder|pancrea|ampulla|appendix)",
                   "|hepatocellular carcinoma|cholangiocarcinoma", "|(adenocarcinoma|carcinoma|cancer) of (the )?(esoph|stomach|colon|rect|anus|liver|pancrea)")
gi_excl  <- "secondary|history of|family history|metasta.* to|benign|carcinoma in situ|neoplasm of uncertain"
is_gi <- function(x) (grepl(gi_icd10, x$code) | grepl(gi_icd9, x$code) | grepl(gi_name, x$nm)) & !grepl(gi_excl, x$nm)
site_of <- function(code, nm) { s <- rep(NA_character_, length(code))
  s[grepl("^C15|^150", code) | grepl("esoph", nm)] <- "食管"
  s[is.na(s) & (grepl("^C16|^151", code) | grepl("stomach|gastric", nm))] <- "胃"
  s[is.na(s) & (grepl("^C1[89]|^C2[01]|^15[34]", code) | grepl("colon|cecum|rect|sigmoid|anus|anal|appendix", nm))] <- "结直肠"
  s[is.na(s) & (grepl("^C2[234]|^15[56]", code) | grepl("liver|hepat|bile|biliary|gallbladder|cholangio", nm))] <- "肝胆"
  s[is.na(s) & (grepl("^C25|^157", code) | grepl("pancrea", nm))] <- "胰腺"
  s[is.na(s)] <- "其他消化道"; s }
gv <- dv[is_gi(dv)][, site := site_of(code, nm)]; gh <- dh[is_gi(dh)][, site := site_of(code, nm)]
A <- merge(ana[, .(LOG_ID, proc_group)], cand[, .(LOG_ID, MRN)], by = "LOG_ID"); stopifnot(nrow(A) == 730)
sites_any <- rbind(gv[, .(MRN = mrn, LOG_ID = log_id, site, s = "v")], gh[, .(MRN = mrn, LOG_ID = NA_character_, site, s = "h")], fill = TRUE)
A[, site_match := mapply(function(l, mr, pg) { ss <- sites_any[(LOG_ID %in% l) | (MRN %in% mr)]$site; pg %in% ss || (pg == "胰腺" && any(ss %in% c("肝胆"))) }, LOG_ID, MRN, proc_group)]
sm <- A[, .(n = .N, match = sum(site_match), nomatch = sum(!site_match)), keyby = proc_group]
anchor(c(sm["胰腺"]$n == 184, sm["胰腺"]$nomatch == 12, sm["结直肠"]$n == 429, sm["结直肠"]$match == 428, sm["食管"]$match == 50, sm["胃"]$match == 53, sm["肝胆"]$n == 14), "R4 部位对应表的已公开格")
V$ms_site <- sm; V$ms_other_nomatch <- sum(sm[proc_group != "胰腺"]$nomatch)

# ---------- 5. 指令第 3c 步的三处事实 ----------
# 5a 出血记录：579（05d／R7）与 493（U24b）的差别分解
win1 <- function(x) x[t >= in_or & t <= out_or + 3600]; win0 <- function(x) x[t >= in_or & t <= out_or]
bl[, val := suppressWarnings(as.numeric(MEAS_VALUE))]
nm_r7 <- grepl("QBL|EBL|[Bb]lood [Ll]oss", bl$FLO_DISPLAY_NAME); nm_qbl <- grepl("^QBL", toupper(bl$FLO_DISPLAY_NAME)); okv <- !is.na(bl$val) & bl$val >= 0 & bl$val <= 20000
cnt <- function(x) uniqueN(x$LOG_ID)
io <- as.data.table(read_parquet(file.path(LOCAL_DIR, "u24b_flow_io_r0.parquet")))[LOG_ID %in% ids]
io[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]; io <- merge(io, win, by = "LOG_ID")[!is.na(t)]; io[, val := suppressWarnings(as.numeric(MEAS_VALUE))]
iq <- io[grepl("^QBL", toupper(FLO_DISPLAY_NAME)) & !is.na(val)]
V$bloss <- data.table(定义 = c("05d／R7：flow_blood_parts；名称 QBL|EBL|Blood Loss；[进手术室, 出手术室 + 1 小时]；0–20,000 mL（已报告 579）",
                             "同上，但时间窗只到出手术室", "同上，名称 QBL|EBL|Blood Loss、0–20,000 mL，不限时间",
                             "flow_blood_parts；名称以 QBL 开头；[进手术室, 出手术室 + 1 小时]；0–20,000 mL", "flow_blood_parts；名称以 QBL 开头；[进手术室, 出手术室]；任何数值",
                             "U24b：u24b_flow_io_r0；名称以 QBL 开头；[进手术室, 出手术室]；任何数值（已报告 493）", "U24b 的提取，但时间窗到出手术室 + 1 小时"),
                    台数 = c(cnt(win1(bl[nm_r7 & okv])), cnt(win0(bl[nm_r7 & okv])), cnt(bl[nm_r7 & okv]), cnt(win1(bl[nm_qbl & okv])), cnt(win0(bl[nm_qbl & !is.na(val)])),
                           cnt(win0(iq)), cnt(win1(iq))))
anchor(c(V$bloss$台数[1] == 579, V$bloss$台数[6] == 493), "出血记录 579 与 493")
# 5b 非回家出院两种归类（存活者）：计划定义 = 不含 Home；R0 归类 = 不以 Home 开头
dd <- merge(fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "death"), colClasses = list(character = "LOG_ID"))[LOG_ID %in% ids],
            unique(fread(find_file("patient_information"), select = c("LOG_ID", "DISCH_DISP"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID"), by = "LOG_ID")
sv <- dd[death == 0 & !is.na(DISCH_DISP)]
anchor(c(sum(!grepl("Home", sv$DISCH_DISP)) == 62, sum(!grepl("^Home", sv$DISCH_DISP)) == 64), "非回家出院 62 与 64")
V$nonhome_diff <- sv[grepl("Home", DISCH_DISP) & !grepl("^Home", DISCH_DISP), .N, by = .(DISCH_DISP)]
# 5c 恰好 15 分钟
anchor(c(sum(r0$H1 >= 15) == 284, sum(r0$H1 > 15) == 271), "≥15 分钟 284、>15 分钟 271")
V$exact15 <- sum(r0$H1 == 15)

saveRDS(V, OUT_RDS)
message("完成：", OUT_RDS)
