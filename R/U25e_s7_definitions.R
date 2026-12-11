# ============================================================
# U25e 第 2 项：补充材料 S7「Definitions by cohort」→ manuscript/_supp_parts/U25e_S7_definitions.md
#   只写事实；每格注明出处（方案 v3.0 的节号，或代码「文件:行」）。代码行号由本脚本按固定字符串在代码中查找（要求唯一），不手抄；
#   人数取自 Figure 1 读取的同一批汇总文件与 U25d 的计数报告（manuscript/flow_counts.md、output_safe/C0b_exposure_r3.md 第 2 节、
#   output_safe/vitaldb_flow_primary.csv、manuscript/_supp_parts/U25d_vdb_secondary_n_exact.md），以及补充材料 v4 S7 的事件数表；不读任何行级数据
#   运行：Rscript --vanilla R/U25e_s7_definitions.R
# ============================================================
rl <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
L <- function(f, a, b = NULL) {                                                  # 「文件:行」或「文件:起–止」；a、b 为固定字符串，各须唯一
  x <- rl(f); i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一（", length(i), "）：", f, " ", a)
  if (is.null(b)) return(sprintf("`%s:%d`", f, i))
  j <- grep(b, x, fixed = TRUE); if (length(j) != 1) stop("定位不唯一：", f, " ", b); stopifnot(j >= i); sprintf("`%s:%d–%d`", f, i, j) }
P <- function(...) paste0("protocol v3.0 ", paste(c(...), collapse = ", "))
src <- function(...) paste0(" (Source: ", paste(c(...), collapse = "; "), ")")      # 不加斜体：出处中有反引号代码时，斜体标记会被拆开、在 Word 中显示成星号
num <- function(s) as.numeric(gsub("[^0-9]", "", s))
fmt <- function(v) format(v, big.mark = ",", trim = TRUE)
# ---------- 人数（取自汇总文件） ----------
md_rows <- function(f, head, first) { x <- rl(f); i <- which(x == head); stopifnot(length(i) == 1); j <- i + 1; while (!grepl("^[|]", x[j])) j <- j + 1
  k <- j; while (k <= length(x) && grepl("^[|]", x[k])) k <- k + 1; r <- x[j:(k - 1)]; r <- r[!grepl("^[|][ -]*-", r)][-1]
  r <- lapply(strsplit(r, "|", fixed = TRUE), function(z) trimws(z[-1])); r[vapply(r, function(z) startsWith(z[1], first), TRUE)] }
fu <- md_rows("manuscript/flow_counts.md", "Upstream steps (from 02_feasibility.R):", "All surgical")[[1]]
fc <- md_rows("manuscript/flow_counts.md", "From candidate surgeries to the analysis cohort:", "Earliest")[[1]]
cr0 <- md_rows("output_safe/C0b_exposure_r3.md", "## 2. 人群流程（r3）", "腹盆腔大手术")[[1]]; cr1 <- md_rows("output_safe/C0b_exposure_r3.md", "## 2. 人群流程（r3）", "每名患者")[[1]]
vf <- utils::read.csv("output_safe/vitaldb_flow_primary.csv", stringsAsFactors = FALSE); stopifnot(nrow(vf) >= 2, names(vf) == c("step", "remaining"))
vs <- md_rows("manuscript/_supp_parts/U25d_vdb_secondary_n_exact.md", "**VitalDB, Module L secondary contrast: case counts (covariates and exposure summaries only; no outcome read; U25d).**", "")
vget <- function(lab) { r <- vs[vapply(vs, function(z) z[1] == lab, TRUE)]; stopifnot(length(r) == 1); num(r[[1]][2]) }
V <- c(all = vget("Module M VitalDB population"), cc = vget("with complete covariates (Module L primary contrast)"), art = vget("Arterial-line cases (art)"),
       artA = vget("Arterial cases complete on the Module A covariates (age, ASA, procedure group, approach, log duration; v1.1 §3.6)"),
       art_cc = vget("with complete covariates"), gap = vget("complete on the Module A covariates but not on the full set (missing chronic kidney disease or anaemia)"))
mv <- function(k) { x <- rl("manuscript/_supp_parts/U25d_vdb_secondary_n_exact.md"); i <- which(x == "Missing values in the whole Module M VitalDB population:"); stopifnot(length(i) == 1)
  r <- grep(sprintf("^[|] %s [|]", k), x[i:length(x)], value = TRUE); stopifnot(length(r) == 1); num(sub("^[|][^|]*[|]", "", r)) }
MV <- c(asa = mv("asa3"), ckd = mv("dx_ckd"), anaemia = mv("dx_anemia"))
x <- rl("manuscript/_supp_parts/U25d_vdb_secondary_n_exact.md"); i <- which(x == "Missing values among arterial cases excluded for incomplete covariates (a case can miss several):")
asa_art <- num(sub("^[|][^|]*[|]", "", grep("^[|] asa3 [|]", x[i:length(x)], value = TRUE)[1]))
stopifnot(V[["all"]] == 1363, V[["cc"]] == 1326, V[["art"]] == 745, V[["artA"]] == 738, V[["art_cc"]] == 725, V[["gap"]] == 13, V[["artA"]] + asa_art == V[["art"]])
s4 <- rl("manuscript/supplement_v4.md"); ev <- function(o) { r <- grep(sprintf("^[|] %s [|]", o), s4, value = TRUE)[1]; z <- trimws(strsplit(r, "|", fixed = TRUE)[[1]][-1]); c(n = num(z[2]), e = num(z[3])) }
EV <- sapply(c("O1", "O2", "O3", "O4"), ev); stopifnot(EV["n", "O1"] == 1690, EV["n", "O2"] %in% 1680:1689)
N <- list(C0 = c(num(cr0[2]), num(cr0[3])), C1 = num(cr1[3]), R00 = c(num(fu[2]), num(fu[3])), R01 = num(fc[3]), V0 = vf$remaining[1], V1 = vf$remaining[nrow(vf)])
stopifnot(N$C1 == 1690, N$R01 == 730, N$V1 == 1363)
# ---------- 代码出处 ----------
LM <- "R/U28_lib_m.R"; LC <- "R/U28_lib_c1.R"; LD <- "R/U28_data.R"
s_win_eng_r0 <- L("03_intraop_bp_exposure.R", "info[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)]", "info[!is.na(win_start) & !is.na(win_end) & win_end <= win_start")
s_win_eng_c <- L("R/UC0_lib.R", "d[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)]", "d[!is.na(win_start) & !is.na(win_end) & win_end <= win_start, c(\"win_start\", \"win_end\") := .(NA, NA)]")
s_win_eng_v <- L("U12_lib.R", "win <- cv[, .(LOG_ID = as.character(caseid), win_start = T0_U12 + as.numeric(anestart)")
s_tm_m <- sprintf("`%s:%d–%d`", LM, grep("m_tm_mover <- function", rl(LM), fixed = TRUE), grep("m_tm_mover <- function", rl(LM), fixed = TRUE) + 5)
s_tm_v <- L(LM, "m_tm_vitaldb <- function(caseid, casestart, caseend, anestart, aneend, t0 = 0) {")
s_mwin <- L(LM, "m_windows <- function(rd, tm) {")
s_spec_lo <- L(LM, "spec_lo = suppressWarnings(pmax(n(an_s), n(in_or), na.rm = TRUE))")
s_art <- L("R_exposure_engine.R", 'b[, n_art := sum(source == "有创动脉"), by = LOG_ID]', 'b <- b[(n_art >= art_min & source == "有创动脉") | (n_art < art_min & source == "无创袖带")]')
s_art_m <- L(LM, "art_case <- pp$nrec[src == \"art\" & n >= ART_MIN_N]$LOG_ID")
s_rng <- L(LM, "MAP_LO <- 20; MAP_HI <- 200"); s_rd_m <- L(LM, "bp <- bp[map >= MAP_LO & map <= MAP_HI]")
s_rd_v <- L(LM, "r <- rd[val >= MAP_LO & val <= MAP_HI, .(map = median(val)), by = .(LOG_ID = as.character(caseid), src, t = floor(sec / 60) * 60 + t0)]")
s_rd_v12 <- L("U12_lib.R", "rdm <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]")
s_floor <- L(LM, "if (floor_min) b[, t := floor(t / 60) * 60]"); s_comb <- L(LM, "b[, keep := is_map == max(is_map), by = .(LOG_ID, src, t)]")
s_comb_e <- L("R_exposure_engine.R", "b[, keep := is_map == max(is_map), by = .(LOG_ID, t)]")
s_carry <- L(LM, "pts[, cend := pmin(ng, g + L, we)]"); s_carry_e <- L("R_exposure_engine.R", "b[, t_stop := pmin(fifelse(is.na(t_next), win_end, t_next), t + cap * 60, win_end)]")
s_cconst <- L(LM, "CARRY_ENG <- 15; CARRY_SPEC <- 5"); s_d3c <- L(LM, "D3_LEN <- 300; D3_MINOBS <- 240; D3_R1_CARRY <- 120"); s_ph <- L(LM, "PHASES <- 0:4")
s_d3 <- L(LM, "m_d3 <- function(art_p, win, phase_min) {"); s_d3w <- L(LM, "winD3 <- if (floor_min) copy(win)[, ws := floor(ws / 60) * 60] else win")
s_d3seg <- L(LM, "m_segments_d3 <- function(Pc, IV, win, carry_min) {")
s_src <- L(LM, "pts <- Pt[, .(v = max(map)), by = .(LOG_ID, g = t)]")
s_HU <- L(LM, "h <- seg[, .(H = sum(len[v < THR]), H55 = sum(len[v < THR55]), cov = sum(len)), by = LOG_ID]"); s_U <- L(LM, "out[, U := pmax(dur - cov, 0)]")
s_bound <- L(LM, 'gt_bound = fifelse(H > FLAG_MIN, "flag", fifelse(H + U <= FLAG_MIN, "noflag", "indet")),')
s_los_c <- L(LC, "LOS_P <- 0.75; LOS_QTYPE <- 7"); s_p75_c <- L(LC, "p75 <- vapply(split(Q$stay_h, g8), function(x)"); s_o1_c <- L(LC, "O1 <- fifelse(Q$death == 1, 1L, fifelse(is.na(Q$stay_h), NA_integer_, as.integer(Q$stay_h > p75[g8])))")
s_stay_m <- L(LD, "x[, stay_h := as.numeric(difftime(disch, out_or, units = \"hours\"))][!(stay_h >= 0) %in% TRUE, stay_h := NA_real_]")
s_death_m <- L(LD, "x[, `:=`(death = as.integer(DISCH_DISP %in% \"Expired\"), dispo = fifelse(is.na(DISCH_DISP), NA_character_, fifelse(grepl(\"^Home\", DISCH_DISP), \"home\", \"nonhome\")),")
s_o24_c <- sprintf("`%s:%d–%d`", LC, grep("O2 <- fifelse(Q$death == 1 | is.na(Q$dispo)", rl(LC), fixed = TRUE)[1], grep("O2 <- fifelse(Q$death == 1 | is.na(Q$dispo)", rl(LC), fixed = TRUE)[1] + 2)
s_r0o <- L(LD, "r0_outcomes <- function(Q, proc_group) {"); s_r0p <- L(LD, "sd <- Q$stay_h / 24; p75 <- vapply(split(sd, lg), function(x)")
s_r0chk <- L("R/U28_l.R", "stopifnot(identical(r0_outcomes(Q, a$proc_group)$O1, as.integer(pr$primary)))")
s_r0orig <- L("04_outcomes_covariates.R", "a[, post_los := as.numeric(difftime(disch, out_or, units = \"days\"))]", "a[, primary := fifelse(death == 1, 1L, los_prolonged)]")
s_vq <- L(LD, "vdb_quantities <- function(caseids) {"); s_vo <- L(LD, "vdb_outcome1 <- function(Q, grp) {")
s_vorig <- L("U_vitaldb_prep.R", "d[, post_los := (as.numeric(dis) - as.numeric(opend)) / 86400]", "p75 <- d[!is.na(post_los), .(los_p75 = quantile(post_los, .75, names = FALSE)), by = los_grp]")
s_vchk <- L("R/U28_l.R", "o0 <- vdb_outcome1(Q, grp); stopifnot(identical(o0[match(pv$LOG_ID, Q$LOG_ID)], as.integer(pv$primary)))")
s_xf <- L(LC, "Xf <- model.matrix(~ age + female + asa3f + g8f + mis + log_dur + dx_htn + dx_dm + dx_ckd + dx_anemia + neo_any3 + nonelective, d)[, -1, drop = FALSE]", "Xc <- model.matrix(~ age + asa3f + log_dur + mis + big4, d)[, -1, drop = FALSE]")
s_lr0 <- L("R/U28_l.R", "X <- model.matrix(~ age + asa3 + log_dur + mis, a)[, -1, drop = FALSE]; rownames(X) <- a$LOG_ID; mover <- TRUE }")
s_lv <- L("R/U28_l.R", "X <- model.matrix(~ age + asa3 + proc + mis + log_dur, pv)[, -1, drop = FALSE]; rownames(X) <- pv$LOG_ID; mover <- FALSE }")
s_vcc <- L("U12_lib.R", "  d <- d[complete.cases(d)]"); s_r0cc <- L(LD, "a <- a[complete.cases(a[, COV_FULL, with = FALSE])]; stopifnot(nrow(a) == 730")
s_covfull <- L("U12_lib.R", 'COV_FULL <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")')
s_vadq <- L("U3b_vitaldb_cohort_r2.R", "e_min[, `:=`(coverage = monitored_min / win_min, adequate = n_readings >= 10 & monitored_min / win_min >= 0.5)]")
s_cadq <- L("R/UC0b3_exposure.R", "d[, coverage := monitored_min / case_min][, adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= 0.5) %in% TRUE]")
# ---------- 表 ----------
H <- function(t) sprintf("| **%s** | | | |", t)
R <- function(el, c, r, v) sprintf("| %s | %s | %s | %s |", el, c, r, v)
SAME <- "As in the confirmation cohort."
tab <- c("| Element | Confirmation cohort (MOVER) | Discovery cohort (MOVER) | VitalDB |", "|---|---|---|---|",
  H("1. Data, population flow and analysis numbers"),
  R("Data source", paste0("MOVER, Epic electronic health record and intraoperative flowsheets (University of California, Irvine); dates shifted per patient.", src(P("§2"))),
    SAME, paste0("VitalDB, PhysioNet version 1.0.0 (Seoul National University Hospital), as in plans v1.1 and v2.0.", src(P("§2")))),
  R("Population flow (Fig. 1)", paste0(sprintf("%s major abdominopelvic operations (%s patients) → %s patients (first eligible operation per patient; discovery-cohort patients excluded by record number).", fmt(N$C0[1]), fmt(N$C0[2]), fmt(N$C1)),
      src("`output_safe/C0b_exposure_r3.md` §2", P("§2"))),
    paste0(sprintf("%s MOVER surgical records (%s patients) → %s patients (first eligible operation per patient).", fmt(N$R00[1]), fmt(N$R00[2]), fmt(N$R01)), src("`manuscript/flow_counts.md`")),
    paste0(sprintf("%s VitalDB cases → %s cases (colorectal, gastric or pancreatic cancer resection; adequate blood-pressure data).", fmt(N$V0), fmt(N$V1)), src("`output_safe/vitaldb_flow_primary.csv`", P("§2")))),
  R("Adequate blood-pressure data", paste0("At least 10 readings and monitored time at least 50% of the case duration (rule of the discovery cohort).", src(s_cadq, P("§2"))), SAME,
    paste0("At least 10 per-minute values of the selected source and monitored time at least 50% of the anaesthesia window.", src(s_vadq, P("§2")))),
  R("Analysis numbers: all patients", paste0(sprintf("%s in Modules M, L and C1; the coding rules leave no missing covariate values.", fmt(N$C1)), src(P("§4 Covariates"))),
    paste0(sprintf("%s (complete on the full covariate set of the discovery analysis).", fmt(N$R01)), src(s_r0cc)),
    paste0(sprintf("%s in Module M; %s with complete covariates in the adjusted models of Module L. The %s excluded cases lacked ASA class (%s), chronic kidney disease (%s) or anaemia (%s) (a case can lack several).",
                   fmt(V[["all"]]), fmt(V[["cc"]]), fmt(V[["all"]] - V[["cc"]]), MV[["asa"]], MV[["ckd"]], MV[["anaemia"]]), src(s_vcc, "`manuscript/_supp_parts/U25d_vdb_secondary_n_exact.md`"))),
  R("Analysis numbers: arterial-line cases", paste0("534 (31.6%).", src(P("§2"))), paste0("320.", src(P("§2"))),
    paste0(sprintf("%s in Module M. Of these, %s were complete on the Module A covariates of plan v1.1 (ASA class missing in %s); this is the number written in the protocol. The complete-case selection of Module L used the full covariate set of plan v1.1, on which a further %s lacked chronic kidney disease or anaemia, leaving %s for the secondary contrast (deviation D-U29-4).",
                   fmt(V[["art"]]), fmt(V[["artA"]]), asa_art, V[["gap"]], fmt(V[["art_cc"]])), src(P("§2", "§6"), s_vcc, "`manuscript/_supp_parts/U25d_vdb_secondary_n_exact.md`"))),
  R("Analysis numbers: outcomes", paste0(sprintf("O1 %s; O2 %s (survivors; %s deaths excluded); O3 %s; O4 %s.", fmt(EV["n", "O1"]), fmt(EV["n", "O2"]), EV["n", "O1"] - EV["n", "O2"], fmt(EV["n", "O3"]), fmt(EV["n", "O4"])),
                                             src("event count, Supplementary Material S10.1 (tag c1-eventcount-r1)")),
    "O1 only in this study (Module L, post hoc).", "O1 only (Module L, post hoc)."),
  H("2. Engine window"),
  R("Start and end", paste0("Operating-room entry to exit (IN_OR_DTTM, OUT_OR_DTTM); when either is missing, anaesthesia start to stop (AN_START_DATETIME, AN_STOP_DATETIME). A window whose end is not after its start is undefined.",
      src(s_win_eng_c, P("§3"))), paste0("As in the confirmation cohort (the same rule, written in the discovery-cohort code).", src(s_win_eng_r0)),
    paste0("Anaesthesia start to end (anestart, aneend); VitalDB has no operating-room times.", src(s_win_eng_v, P("§2")))),
  H("3. Specification window"),
  R("Start", paste0("First valid reading of either source at or after the later of anaesthesia start and patient in room; if one of the two is missing, the other is used; if both are missing, the window is undefined and the case is left out of the specification-side comparisons and counted. Data-capture start is not available.",
      src(s_spec_lo, s_mwin, P("§3"))), SAME,
    paste0("First valid per-minute value of either source at or after the later of anaesthesia start and recording start (casestart).", src(s_tm_v, s_mwin, P("§3")))),
  R("End", paste0("Patient out of room; anaesthesia end when that time is missing.", src(s_tm_m, P("§3"))), SAME, paste0("Recording end (caseend).", src(s_tm_v, P("§3")))),
  H("4. Blood-pressure processing"),
  R("Readings and artefacts", paste0("MAP recorded directly or computed from systolic and diastolic pressure; values outside 20–200 mmHg removed, separately for each source.", src(s_rng, s_rd_m, P("§5 step 1"))), SAME,
    paste0("Native arterial and cuff mean pressures; values outside 20–200 mmHg removed.", src(s_rd_v, P("§5 step 1")))),
  R("One value per source per time point", paste0("Engine: exact timestamps kept; readings of one source at the same time combined (the directly recorded MAP when present, then the median). Specification: after the window is located on exact timestamps, each timestamp is assigned to the minute in which it falls (rounded down), then combined in the same way.",
      src(s_comb_e, s_floor, s_comb, P("§5 step 3"))), SAME,
    paste0("Each minute takes the median of the valid values of that source (engine and specification alike).", src(s_rd_v12, s_rd_v, P("§5 step 3")))),
  R("Source rule", paste0("Engine: the invasive source for the whole case when the arterial-line condition is met, otherwise the cuff. Specification: in each minute with both sources, the higher value; sources are combined before carry-forward (the other order is a sensitivity analysis).",
      src(s_art, s_src, P("§3", "§5 step 5"))), SAME, SAME),
  R("Carry-forward and counting", paste0("Each value is carried forward until the earliest of the next value, the limit (engine 15 minutes; specification 5 minutes) or the window end; time beyond the limit is uncovered; values before the window start are not carried into it. H and U are then counted (section 8 below).",
      src(s_carry_e, s_carry, s_cconst, P("§3", "§5 steps 6–7"))), SAME, SAME),
  R("Five-minute medians (processing experiment)", paste0("Arterial-line cases only; the arterial series alone is replaced (cuff values unchanged). A 5-minute window is valid if the arterial series is observed for at least 240 seconds of it (observed time from the interval engine of Module A in plan v1.1, each reading extending at most 120 seconds) and has at least one reading; each valid median covers only its own window and is not carried forward. Five window starts (0–4 minutes); the grid starts at the window start, rounded down to the minute on the specification side.",
      src(s_d3c, s_ph, s_d3, s_d3w, s_d3seg, P("§5 step 4"))), SAME, paste0("As in MOVER, applied to the per-minute arterial series.", src(s_d3, P("§5 step 4")))),
  H("5. Arterial-line cases"),
  R("Definition", paste0("At least 10 arterial records within the window with MAP of 20–200 mmHg, counted before records with the same timestamp are combined (the engine's condition for using the invasive source).", src(s_art, s_art_m, P("§2"))),
    paste0("As in the confirmation cohort (counting distinct timestamps instead gives the same 320 cases).", src(P("§2"))),
    paste0("Cases of the primary population with at least 10 arterial per-minute values within the anaesthesia window (the Module A population of plan v1.1).", src(P("§2")))),
  H("6. Outcomes"),
  R("O1: postoperative stay", paste0("From leaving the operating room (OUT_OR_DTTM) to hospital discharge (HOSP_DISCH_TIME); missing if the discharge time is missing or earlier than leaving the operating room. In-hospital death: discharge disposition Expired.",
      src(s_stay_m, s_death_m, P("§4 Outcomes"))), paste0("As in the confirmation cohort.", src(s_r0orig)),
    paste0("From operation end (opend) to discharge (dis); missing if negative; in-hospital death from death_inhosp.", src(s_vq, s_vorig))),
  R("O1: 75th percentile and event", paste0("75th percentile of postoperative stay within each of the eight procedure groups of the cohort, by R's default quantile algorithm (type 7) among patients with a computable stay, deaths included. Event: stay strictly greater than the percentile (a stay equal to it is not an event), or in-hospital death. A patient with an uncomputable stay counts as an event if they died and is otherwise excluded (0 and 0 patients).",
      src(s_los_c, s_p75_c, s_o1_c, P("§4 Outcomes"))),
    paste0("As in the confirmation cohort, but by procedure type within the 730 patients, with types of fewer than 30 patients combined; no patient had an uncomputable stay. Recomputed by the version 3.0 code and checked case by case against the discovery-cohort outcome.",
      src(s_r0o, s_r0p, s_r0chk)),
    paste0("As in MOVER, by procedure group (colorectal, gastric, pancreatic; groups of fewer than 30 patients combined) within the 1,363 cases of the primary population, deaths included; the primary outcome of plan v1.1, checked case by case.",
      src(s_vo, s_vorig, s_vchk))),
  R("O1: interpretation", "The percentile is computed within each database and procedure group, so O1 is prolonged stay relative to comparable patients of the same database, not a common absolute length of stay.", SAME, SAME),
  R("O2–O4", paste0("O2: discharge disposition not beginning with Home, among survivors with a recorded disposition. O3: return to the operating room for a surgical procedure during the index admission (name rules of U24b H2c; missing when the stay is uncomputable). O4: in-hospital death, O2 or O3; missing unless every component is known.",
      src(s_o24_c, P("§4 Outcomes"))), "Used only for the discovery-cohort reference values of the protocol (post hoc analogues).", "Not available."),
  H("7. Covariate sets"),
  R("Sets and use", paste0("Full set (19 degrees of freedom): age, sex, ASA class (1–2, 3, 4–5), eight procedure groups, approach, log case duration, hypertension, diabetes, chronic kidney disease, anaemia, any malignancy, non-elective status; used for O1 (CH1, CH2). Core set (8 degrees of freedom): age, ASA class, log case duration, approach, four broad procedure groups; used for O2 and O4 (45–199 events), for the exploratory O3 estimate and in Module L.",
      src(s_xf, P("§4 Covariates", "§4 Adjustment sets", "§6"))),
    paste0("Reference values: discovery-cohort models with the corresponding sets (protocol table). Module L: age, ASA class, log case duration and approach (the core-set analogue).", src(P("§4", "§6"), s_lr0)),
    paste0("Module L: age, ASA class, procedure group, approach and log case duration (the Module A covariates of plan v1.1); complete cases on the full covariate set of plan v1.1 (adds sex, hypertension, diabetes, chronic kidney disease and anaemia).", src(P("§6"), s_lv, s_covfull, s_vcc))),
  R("Complete cases", sprintf("All %s.", fmt(N$C1)), sprintf("All %s.", fmt(N$R01)), sprintf("%s of %s (primary contrast); %s of %s (secondary contrast).", fmt(V[["cc"]]), fmt(V[["all"]]), fmt(V[["art_cc"]]), fmt(V[["art"]]))),
  H("8. H, U and indeterminate cases"),
  R("Definitions", paste0("H: minutes with MAP below 65 mmHg under the rules in use. U: minutes within the measure window not covered by any valid value after carry-forward, counted once. Boundary >15 minutes: flagged regardless of the gaps if H > 15; not flagged regardless if H + U ≤ 15; otherwise indeterminate (≥15 minutes: H ≥ 15 and H + U < 15). H to H + U is not a bound on physiological hypotension and not a confidence interval; U may include time left uncovered because a source rule discards available cuff readings.",
      src(s_HU, s_U, s_bound, P("§5 item 4"))), SAME, SAME))
out <- c("Facts only: each cell gives the definition or number used in the analyses and its source (section of the registered protocol version 3.0, osf.io/u49w2, or file and line of the analysis code). Numbers are exact.", "", tab)
writeLines(out, file.path("manuscript", "_supp_parts", "U25e_S7_definitions.md"), useBytes = TRUE)
message("S7 written: ", length(tab) - 2, " rows")
