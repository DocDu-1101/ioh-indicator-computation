# ============================================================
# U25c Table 1（稿件 v4，按 Claude 对 U25b 待决定 2、7 的决定）→ manuscript/tables_v4/Table1.md、Table1.csv（覆盖 U25b 版；U25b 版见 tag ms-draft-v4-pre）
#   在 R/U25b_table1.R（保留不动）的基础上只改三处：
#   1. 待决定 7：全文统一按「.5 进位」舍入——百分比与中位数（含四分位数）用 hu()，不用 sprintf / round（后两者对恰好 .5 的值按「取偶」舍入）；
#      发现队列手术时长的中位数 342.5 → 343，其余格不变
#   2. 待决定 2：VitalDB 的高血压、糖尿病用术前字段（preop_htn、preop_dm，经 vitaldb_covariates 为 htn、dm）显示；慢性肾病、贫血仍写「—」；脚注说明定义不同
#   3. 缺失值脚注加上 VitalDB 的 preop_htn、preop_dm
#   其余（队列、来源、行的顺序与文字）与 U25b 版相同；不打印任何行级数据
# ============================================================
# 只载入 Table 1 用到的文件（不载入 logistf：本机加载 logistf 及其依赖时多次出现环境错误，Table 1 也用不到它）
source("config.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U9b_lib.R"); source("U12_lib.R"); source("R/U28_data.R")
RUN1 <- file.path(LOCAL_DIR, "U29_real", "run1")
M <- function(p) fread(file.path(RUN1, sprintf("M_%s_cases.csv", p)), select = c("LOG_ID", "art", "eng_H", "eng_gt"), colClasses = list(character = "LOG_ID"))
# ---------- 三个队列 ----------
C <- load_C(); mc <- M("C")[match(C$LOG_ID, LOG_ID)]; stopifnot(nrow(C) == 1690, identical(as.numeric(mc$eng_H), as.numeric(C$H1)), identical(as.integer(mc$art), as.integer(C$art)))
C[, `:=`(dur = exp(log_dur), engH = mc$eng_H, eng15 = mc$eng_gt, artl = as.logical(mc$art))]
R0 <- r0_ids(); mr <- M("R0")[match(R0$LOG_ID, LOG_ID)]; stopifnot(nrow(R0) == 730, !anyNA(mr$eng_H))
R0[, `:=`(dur = case_min, engH = mr$eng_H, eng15 = mr$eng_gt, artl = as.logical(mr$art))]
v <- vdb_main(); stopifnot(nrow(v$ids) == 1363)
cv <- vitaldb_covariates(fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "age", "sex", "asa", "approach", "anestart", "aneend", "emop", "preop_htn", "preop_dm", "preop_cr", "preop_hb"),
                               na.strings = NA_STRINGS)[caseid %in% v$ids$caseid])
V <- merge(v$ids[, .(caseid, grp)], cv, by = "caseid", all.x = TRUE); V[, LOG_ID := as.character(caseid)]
mv <- M("VDB")[match(V$LOG_ID, LOG_ID)]; stopifnot(nrow(V) == 1363, !anyNA(mv$eng_H))
V[, `:=`(age = age_num, dur = dur_min, engH = mv$eng_H, eng15 = mv$eng_gt, artl = as.logical(mv$art))]
n_cc <- nrow(pop_VDB(FALSE))
# ---------- 结局总数 ----------
est <- fread(file.path(RUN1, "C1_estimates.csv")); oc <- function(h) est[hyp == h, .(e = events, n = n)]
O_C <- list(O1 = oc("CH1"), O2 = oc("CH3a"), O3 = oc("CH3b"), O4 = oc("O4"))
ro <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "primary", "death", "nonhome"), colClasses = list(character = "LOG_ID"))[match(R0$LOG_ID, LOG_ID)]
O_R0 <- list(O1 = data.table(e = sum(ro$primary == 1, na.rm = TRUE), n = sum(!is.na(ro$primary))), O2 = data.table(e = sum(ro$nonhome == 1 & ro$death != 1, na.rm = TRUE), n = sum(ro$death != 1 & !is.na(ro$nonhome))))
lsum <- function(p) { d <- fread(file.path(RUN1, sprintf("L_%s_primary_describe.csv", p)), encoding = "UTF-8"); m <- do.call(rbind, strsplit(d[["O1 风险"]], " / ", fixed = TRUE))
  data.table(e = sum(as.integer(m[, 1])), n = sum(as.integer(m[, 2]))) }
lr <- lsum("R0"); stopifnot(lr$e == O_R0$O1$e, lr$n == O_R0$O1$n)                        # R0 原定义的主要结局 = v3-real-r1 中模块 L 所用的 O1
O_V <- list(O1 = lsum("VDB"))
# ---------- 格式（.5 进位） ----------
hu <- function(v, d) sign(v) * floor(abs(v) * 10^d + 0.5 + 1e-9) / 10^d
p1 <- function(v) sprintf("%.1f", hu(v, 1))
pc <- function(k, n) sprintf("%s (%s)", format(k, big.mark = ","), p1(100 * k / n))
nq <- function(x) { x <- x[!is.na(x)]; q <- quantile(x, c(.5, .25, .75), names = FALSE); sprintf("%s (%s–%s)", format(hu(q[1], 0), big.mark = ","), format(hu(q[2], 0), big.mark = ","), format(hu(q[3], 0), big.mark = ",")) }
cnt <- function(d, expr) { x <- eval(expr, d); pc(sum(x, na.rm = TRUE), nrow(d)) }
miss <- function(d, v) if (v %in% names(d)) sum(is.na(d[[v]])) else 0L
DASH <- "—"
row <- function(lab, c, r, v) data.table(Characteristic = lab, `Confirmation cohort (MOVER)` = c, `Discovery cohort (MOVER)` = r, `VitalDB` = v)
EN8 <- c(结直肠 = "Colorectal", 上消化道 = "Upper gastrointestinal", 肝胆胰 = "Hepatopancreatobiliary", 膀胱切除 = "Cystectomy", 肾或肾输尿管切除 = "Nephrectomy or nephroureterectomy",
         前列腺切除 = "Prostatectomy", 子宫切除 = "Hysterectomy", `廓清/减灭/HIPEC` = "Exenteration, cytoreduction or HIPEC")
EN_R0 <- c(结直肠 = "Colorectal", 胰腺 = "Pancreatic", 胃 = "Gastric", 食管 = "Oesophageal", 肝胆 = "Hepatobiliary")
EN_V <- c(结直肠 = "Colorectal", 胃 = "Gastric", 胰腺 = "Pancreatic")
stopifnot(all(C$g8 %in% names(EN8)), all(as.character(R0$proc) %in% names(EN_R0)), all(V$grp %in% names(EN_V)), all(c("htn", "dm") %in% names(V)))
T <- rbind(
  row("Patients, n", format(nrow(C), big.mark = ","), format(nrow(R0), big.mark = ","), format(nrow(V), big.mark = ",")),
  row("Age, yr", nq(C$age), nq(R0$age), nq(V$age)),
  row("Sex", "", "", ""),
  row("  Female", cnt(C, quote(female == 1)), cnt(R0, quote(female == 1)), cnt(V, quote(female == 1))),
  row("  Male", cnt(C, quote(female == 0)), cnt(R0, quote(female == 0)), cnt(V, quote(female == 0))),
  row("ASA physical status", "", "", ""),
  row("  1–2", cnt(C, quote(asa3 == "1-2")), cnt(R0, quote(asa3 == "1-2")), cnt(V, quote(asa3 == "1-2"))),
  row("  3", cnt(C, quote(asa3 == "3")), cnt(R0, quote(asa3 == "3")), cnt(V, quote(asa3 == "3"))),
  row("  4–5", cnt(C, quote(asa3 == "4-5")), cnt(R0, quote(asa3 == "4-5")), cnt(V, quote(asa3 == "4-5"))),
  row("Procedure group, confirmation cohort", "", DASH, DASH),
  rbindlist(lapply(names(EN8), function(g) row(paste0("  ", EN8[[g]]), cnt(C, bquote(g8 == .(g))), DASH, DASH))),
  row("Procedure group, discovery cohort", DASH, "", DASH),
  rbindlist(lapply(names(EN_R0), function(g) row(paste0("  ", EN_R0[[g]]), DASH, cnt(R0, bquote(as.character(proc) == .(g))), DASH))),
  row("Procedure group, VitalDB", DASH, DASH, ""),
  rbindlist(lapply(names(EN_V), function(g) row(paste0("  ", EN_V[[g]]), DASH, DASH, cnt(V, bquote(grp == .(g)))))),
  row("Minimally invasive approach", cnt(C, quote(mis == 1)), cnt(R0, quote(mis == 1)), cnt(V, quote(mis == 1))),
  row("Case duration, min", nq(C$dur), nq(R0$dur), nq(V$dur)),
  row("Arterial line", cnt(C, quote(artl)), cnt(R0, quote(artl)), cnt(V, quote(artl))),
  row("Cumulative minutes with MAP <65 mmHg (engine)", nq(C$engH), nq(R0$engH), nq(V$engH)),
  row("More than 15 minutes with MAP <65 mmHg (engine)", cnt(C, quote(eng15)), cnt(R0, quote(eng15)), cnt(V, quote(eng15))),
  row("Hypertension", cnt(C, quote(dx_htn == 1)), cnt(R0, quote(dx_htn == 1)), cnt(V, quote(htn == 1))),
  row("Diabetes", cnt(C, quote(dx_dm == 1)), cnt(R0, quote(dx_dm == 1)), cnt(V, quote(dm == 1))),
  row("Chronic kidney disease", cnt(C, quote(dx_ckd == 1)), cnt(R0, quote(dx_ckd == 1)), DASH),
  row("Anaemia", cnt(C, quote(dx_anemia == 1)), cnt(R0, quote(dx_anemia == 1)), DASH),
  row("Outcomes", "", "", ""),
  row("  Prolonged stay or in-hospital death (O1)", pc(O_C$O1$e, O_C$O1$n), pc(O_R0$O1$e, O_R0$O1$n), pc(O_V$O1$e, O_V$O1$n)),
  row("  Non-home discharge among survivors (O2)", sprintf("%s / %s (%s)", O_C$O2$e, format(O_C$O2$n, big.mark = ","), p1(100 * O_C$O2$e / O_C$O2$n)),
      sprintf("%s / %s (%s)", O_R0$O2$e, format(O_R0$O2$n, big.mark = ","), p1(100 * O_R0$O2$e / O_R0$O2$n)), DASH),
  row("  Return to theatre (O3)", pc(O_C$O3$e, O_C$O3$n), DASH, DASH),
  row("  Composite of death, O2 or O3 (O4)", pc(O_C$O4$e, O_C$O4$n), DASH, DASH))
# 缺失（逐个变量）：写进脚注
MS <- rbindlist(lapply(list(C = C, R0 = R0, VDB = V), function(d) data.table(age = miss(d, "age"), female = miss(d, "female"), asa3 = miss(d, "asa3"), mis = miss(d, "mis"), dur = miss(d, "dur"),
                                                                       htn = miss(d, "htn"), dm = miss(d, "dm"))), idcol = "cohort")
msx <- function(k) { r <- MS[cohort == k]; v <- c(Age = r$age, Sex = r$female, ASA = r$asa3, Approach = r$mis, Duration = r$dur, preop_htn = r$htn, preop_dm = r$dm); v <- v[v > 0]
  if (!length(v)) "none" else paste(sprintf("%s %d", ifelse(startsWith(names(v), "preop_"), names(v), tolower(names(v))), v), collapse = ", ") }
FN <- c(
  "Values are n (%) or median (interquartile range). Percentages use all patients of the cohort as denominator unless stated. — not available or not applicable in that cohort.",
  "Confirmation cohort: population C of the registered protocol (osf.io/u49w2). Discovery cohort: R0, the 730 patients of the locally committed protocol. VitalDB: primary population of the registered supplementary plan v1.1 (osf.io/4dp58); 1,326 of 1,363 patients had complete covariates and were used in adjusted models.",
  "Procedure groups are those of each cohort's own analysis: eight groups in the confirmation cohort, five in the discovery cohort and three in VitalDB.",
  "Case duration: operating-room time (entry to exit, anaesthesia times when missing) in MOVER; anaesthesia time in VitalDB. Arterial line: at least 10 valid arterial records (the engine's condition for the invasive source). Cumulative minutes with MAP <65 mmHg: research engine, operating-room window, 15-minute carry-forward.",
  "Hypertension and diabetes: coded from diagnoses in MOVER, and taken from the preoperative fields preop_htn and preop_dm in VitalDB, so the definitions differ between databases. Chronic kidney disease and anaemia: coded from diagnoses in MOVER; not shown for VitalDB.",
  "Outcomes (totals only, not by exposure). O1: postoperative stay above the 75th percentile of the procedure group, or in-hospital death; in the discovery cohort this is the primary outcome of its local protocol (procedure types with fewer than 30 cases combined), and in VitalDB the primary outcome of plan v1.1. O2: discharge other than home among survivors with a recorded disposition (discovery cohort: its own classification). O3: return to theatre for a surgical procedure during the index admission. O4: death, O2 or O3.",
  sprintf("Missing values: confirmation cohort %s; discovery cohort %s; VitalDB %s.", msx("C"), msx("R0"), msx("VDB")))
stopifnot(n_cc == 1326)
od <- file.path("manuscript", "tables_v4"); dir.create(od, showWarnings = FALSE, recursive = TRUE)
fwrite(T, file.path(od, "Table1.csv"))
md <- c("**Table 1.** Characteristics of the three cohorts.", "",
        paste0("| ", paste(names(T), collapse = " | "), " |"), paste0("|", strrep("---|", ncol(T))), apply(as.matrix(T), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")), "",
        paste0("*", FN, "*"))
writeLines(md, file.path(od, "Table1.md"), useBytes = TRUE)
message("Table 1 written: ", nrow(T), " rows; women in confirmation cohort: ", T[Characteristic == "  Female"][[2]], "; R0 duration: ", T[Characteristic == "Case duration, min"][[3]])
