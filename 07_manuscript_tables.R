# ============================================================
# 第 7 步：论文用表（精确人数；合作者决定论文用精确人数，MOVER 协议无小格子条款）
# 输出到 manuscript/（不放 output_safe）：flow_counts.md、Table1.md、TableS_selection.md
# 只含汇总人数，不含任何个人记录
# ============================================================
source("config.R")
MS <- "manuscript"; dir.create(MS, showWarnings = FALSE)
md_table <- function(dt) {
  hdr <- paste0("| ", paste(names(dt), collapse = " | "), " |")
  sep <- paste0("|", paste(rep(" --- |", ncol(dt)), collapse = ""))
  rows <- apply(dt, 1, function(r) paste0("| ", paste(ifelse(is.na(r), "", r), collapse = " | "), " |"))
  paste(c(hdr, sep, rows), collapse = "\n")
}
fmtn <- function(n) format(n, big.mark = ",")

# ---------- STROBE 流程（与 04 相同的步骤与定义） ----------
cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
expo <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), colClasses = list(character = "LOG_ID"))
expo[, adequate := as.logical(adequate) %in% TRUE]
info <- fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
info <- unique(info, by = "LOG_ID")[LOG_ID %in% cand$LOG_ID]
d <- merge(cand, info[, .(LOG_ID, BIRTH_DATE, IN_OR_DTTM)], by = "LOG_ID")
d <- merge(d, expo[, .(LOG_ID, adequate)], by = "LOG_ID", all.x = TRUE)
d[is.na(adequate), adequate := FALSE]
d[, `:=`(age = suppressWarnings(as.numeric(BIRTH_DATE)), in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"))]
# 透析/ESRD 诊断（与 04 相同的定义）
rd <- function(pattern) { f <- find_file(pattern); h <- names(fread(f, nrows = 0))
  x <- fread(f, select = h[tolower(h) %in% c("log_id", "mrn", "diagnosis_code", "dx_name")], colClasses = "character",
             na.strings = NA_STRINGS, showProgress = FALSE); setnames(x, tolower(names(x)))
  x[, code := toupper(gsub("[^A-Za-z0-9]", "", diagnosis_code))][is.na(code), code := ""]
  x[, nm := tolower(dx_name)][is.na(nm), nm := ""]; x }
esrd_hit <- function(x) (grepl("^5856|^V4511|^V56|^N186|^Z992|^Z49", x$code) |
  grepl("end stage renal|end-stage renal|\\besrd\\b|dialysis status|dependence on (renal )?dialysis|hemodialysis|peritoneal dialysis|encounter for dialysis|renal dialysis", x$nm)) &
  !grepl("injur|accident|collision|occupant|rider|pedestrian|cyclist|without", x$nm) & !grepl("family history|\\bfh\\b", x$nm)
dv <- rd("patient_visit"); dh <- rd("patient_history")
d[, dx_esrd := LOG_ID %in% dv[esrd_hit(dv)]$log_id | MRN %in% dh[esrd_hit(dh)]$mrn]
steps <- list(); add <- function(lab, x) steps[[length(steps) + 1]] <<- data.table(Step = lab, Surgeries = nrow(x), Patients = uniqueN(x$MRN))
s0 <- d; add("Candidate surgeries (major GI resection + GI cancer diagnosis)", s0)
s1 <- s0[(age >= 18) %in% TRUE]; add("Age >= 18 years", s1)
s2 <- s1[adequate == TRUE]; add("Adequate intraoperative BP data (>=10 readings and >=50% coverage)", s2)
s3 <- s2[dx_esrd == FALSE]; add("No dialysis / end-stage renal disease diagnosis", s3)
setorder(s3, MRN, in_or); s4 <- s3[, .SD[1], by = MRN]; add("Earliest eligible surgery per patient (analysis cohort)", s4)
fl <- rbindlist(steps)
fl[, `Excluded surgeries` := c(NA, -diff(Surgeries))]; fl[, `Excluded patients` := c(NA, -diff(Patients))]
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
extra <- data.table(Item = c("Primary outcome events (prolonged postoperative LOS or in-hospital death)", "  of which in-hospital deaths",
                             "Non-home discharge (denominator: survivors)", "AKI-evaluable subset", "  AKI events"),
                    N = c(sprintf("%s / %s", fmtn(sum(a$primary, na.rm = TRUE)), fmtn(sum(!is.na(a$primary)))),
                          fmtn(sum(a$death)), sprintf("%s / %s", fmtn(sum(a$nonhome == 1, na.rm = TRUE)), fmtn(sum(!is.na(a$nonhome)))),
                          fmtn(sum(a$aki_eval == 1)), fmtn(sum(a$aki == 1, na.rm = TRUE))))
# 上游步骤（02_feasibility.R 导出的计数）：MOVER 全部手术 → 消化道大手术（按手术名称）→ 候选队列
up <- fread(file.path(OUT_DIR, "tables", "02_flow_upstream.csv"))
stopifnot(identical(up$step, c("all", "major_gi", "candidates")), up$surgeries[3] == fl$Surgeries[1], up$patients[3] == fl$Patients[1])
upt <- data.table(Step = c("All surgical records in MOVER (Epic)", "Major gastrointestinal resections (procedure-name rules)",
                           "With a gastrointestinal cancer diagnosis (candidate surgeries)"),
                  Surgeries = up$surgeries, Patients = up$patients)
upt[, `Excluded surgeries` := c(NA, -diff(Surgeries))]; upt[, `Excluded patients` := c(NA, -diff(Patients))]
writeLines(c("# STROBE flow counts (exact)", "", "Upstream steps (from 02_feasibility.R):", "",
             md_table(upt[, lapply(.SD, function(x) if (is.numeric(x)) fmtn(x) else x)]), "",
             "From candidate surgeries to the analysis cohort:", "",
             md_table(fl[, lapply(.SD, function(x) if (is.numeric(x)) fmtn(x) else x)]),
             "", md_table(extra)), file.path(MS, "flow_counts.md"))

# ---------- Figure 1：STROBE 流程图（精确人数，存 manuscript/figures/） ----------
dir.create(file.path(MS, "figures"), showWarnings = FALSE)
pl <- function(n_s, n_p) sprintf("%s surgeries (%s patients)", fmtn(n_s), fmtn(n_p))
main_box <- c(
  paste0("All surgical records in MOVER (Epic)\n", pl(upt$Surgeries[1], upt$Patients[1])),
  paste0("Major gastrointestinal resections\n(identified by procedure name)\n", pl(upt$Surgeries[2], upt$Patients[2])),
  paste0("Major gastrointestinal resections with a\ngastrointestinal cancer diagnosis\n", pl(fl$Surgeries[1], fl$Patients[1])),
  paste0("Adults with adequate intraoperative\nblood-pressure data\n", pl(fl$Surgeries[3], fl$Patients[3])),
  paste0("Without dialysis or end-stage\nrenal disease diagnosis\n", pl(fl$Surgeries[4], fl$Patients[4])),
  paste0("Analysis cohort (earliest eligible surgery per patient)\n", pl(fl$Surgeries[5], fl$Patients[5])))
side_box <- c(
  paste0("Excluded: not a major gastrointestinal\nresection (including bariatric procedures\nand stoma closures), ", fmtn(upt$`Excluded surgeries`[2]), " surgeries"),
  paste0("Excluded: no gastrointestinal cancer\ndiagnosis in the patient's record,\n", pl(upt$`Excluded surgeries`[3], upt$`Excluded patients`[3])),
  paste0("Excluded: age <18 years, ", fmtn(fl$`Excluded surgeries`[2]), " surgeries\nExcluded: inadequate blood-pressure data\n(<10 readings or <50% coverage),\n",
         pl(fl$`Excluded surgeries`[3], fl$`Excluded patients`[3])),
  paste0("Excluded: dialysis or end-stage\nrenal disease, ", pl(fl$`Excluded surgeries`[4], fl$`Excluded patients`[4])),
  paste0("Excluded: subsequent surgeries in the\nsame patients, ", fmtn(fl$`Excluded surgeries`[5]), " surgeries"))
fig1 <- function(path) {
  # 阶段 15（FIGURE_SPEC 总规则）：双栏 174 mm、pointsize 8 且文字 cex = 1（8 pt）、PDF（cairo）+ 600 dpi PNG、Okabe–Ito 浅天蓝底色
  w_in <- 174 / 25.4; h_in <- 170 / 25.4
  if (grepl("png$", path)) png(path, width = w_in, height = h_in, units = "in", res = 600, pointsize = 8, type = "cairo")
  else cairo_pdf(path, width = w_in, height = h_in, pointsize = 8)
  par(mar = c(0, 0, 0, 0), family = "sans", ps = 8, cex = 1)
  plot(NA, xlim = c(0, 10), ylim = c(0, 10), axes = FALSE, xlab = "", ylab = "")
  ys <- seq(9.45, 0.55, length.out = length(main_box)); xc <- 2.45; bw <- 2.3; bh <- 0.45
  for (i in seq_along(main_box)) {
    rect(xc - bw, ys[i] - bh, xc + bw, ys[i] + bh, border = "#000000", lwd = 1.2, col = if (i == length(main_box)) adjustcolor("#56B4E9", 0.3) else "white")
    text(xc, ys[i], main_box[i], col = "#000000")
    if (i < length(main_box)) arrows(xc, ys[i] - bh, xc, ys[i + 1] + bh, length = 0.08, lwd = 1.2)
  }
  for (j in seq_along(side_box)) {
    ym <- (ys[j] + ys[j + 1]) / 2
    segments(xc, ym, 5.45, ym, lwd = 1.2); arrows(5.45, ym, 5.6, ym, length = 0.06, lwd = 1.2)
    rect(5.6, ym - 0.5, 9.95, ym + 0.5, border = "#333333", lwd = 1)
    text(7.775, ym, side_box[j], col = "#000000")
  }
  dev.off()
}
if (MAKE_FIGURES) for (ext in c("png", "pdf")) fig1(file.path(MS, "figures", paste0("Figure1_flow.", ext)))

# ---------- Table 1（精确人数；与 05 相同的变量与分组） ----------
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"), labels = c("Colorectal", "Pancreatic", "Gastric", "Oesophageal", "Hepatobiliary"))]
a[, invasive := as.integer(bp_source == "有创动脉")]
a[, g := cut(min_below65, c(-Inf, 0, 5, 15, 30, Inf), labels = c("0 min", ">0-5 min", ">5-15 min", ">15-30 min", ">30 min"))]
lv <- levels(a$g)
smd_c <- function(x1, x2) (mean(x1, na.rm = TRUE) - mean(x2, na.rm = TRUE)) / sqrt((var(x1, na.rm = TRUE) + var(x2, na.rm = TRUE)) / 2)
smd_b <- function(x1, x2) { p1 <- mean(x1, na.rm = TRUE); p2 <- mean(x2, na.rm = TRUE); s <- sqrt((p1 * (1 - p1) + p2 * (1 - p2)) / 2); if (s == 0) 0 else (p1 - p2) / s }
maxsmd <- function(x, f) { o <- 0; for (i in seq_along(lv)) for (j in seq_along(lv)) if (i < j) o <- max(o, abs(f(x[a$g == lv[i]], x[a$g == lv[j]])), na.rm = TRUE); sprintf("%.2f", o) }
T1 <- list(c("N", sapply(lv, function(l) fmtn(sum(a$g == l))), fmtn(nrow(a)), ""))
cont <- function(v, lab, dig = 1) { x <- a[[v]]; f <- function(z) { q <- quantile(z, c(.25, .5, .75), na.rm = TRUE)
  sprintf(paste0("%.", dig, "f (%.", dig, "f-%.", dig, "f)"), q[2], q[1], q[3]) }
  T1[[length(T1) + 1]] <<- c(lab, sapply(lv, function(l) f(x[a$g == l])), f(x), maxsmd(x, smd_c)) }
bin <- function(v, lab) { x <- a[[v]]; f <- function(z) sprintf("%d (%.1f)", sum(z == 1, na.rm = TRUE), 100 * mean(z == 1, na.rm = TRUE))
  T1[[length(T1) + 1]] <<- c(lab, sapply(lv, function(l) f(x[a$g == l])), f(x), maxsmd(x, smd_b)) }
cat_ <- function(v, lab) { x <- a[[v]]; levs <- levels(x)
  sm <- max(sapply(levs, function(k) as.numeric(maxsmd(as.integer(x == k), smd_b))))
  T1[[length(T1) + 1]] <<- c(lab, rep("", length(lv) + 1), sprintf("%.2f", sm))
  for (k in levs) { f <- function(z) sprintf("%d (%.1f)", sum(z == k, na.rm = TRUE), 100 * mean(z == k, na.rm = TRUE))
    T1[[length(T1) + 1]] <<- c(paste0("&nbsp;&nbsp;", k), sapply(lv, function(l) f(x[a$g == l])), f(x), "") } }
cont("age", "Age, years, median (IQR)", 0); bin("female", "Female, n (%)"); cont("bmi", "BMI, kg/m<sup>2</sup>, median (IQR) [a]")
cat_("asa3", "ASA physical status, n (%)"); cat_("proc", "Procedure, n (%)"); bin("mis", "Laparoscopic or robotic, n (%)")
cont("case_min", "Case duration, min, median (IQR)", 0)   # 手术年份行已删除（日期平移，见 deviations.md 2026-10-10）
bin("dx_htn", "Hypertension, n (%)"); bin("dx_dm", "Diabetes, n (%)"); bin("dx_ckd", "Chronic kidney disease, n (%)")
bin("dx_anemia", "Anaemia, n (%)"); bin("dx_hf", "Heart failure, n (%) [b]")
# 2026-10-10 投稿前审查：急诊行删除（MOVER 无法识别急诊：无 ASA「E」后缀、术式名称通常不含 EMERGENT；见 deviations.md）
bin("invasive", "Arterial line monitoring, n (%)")
T1 <- as.data.table(do.call(rbind, T1)); setnames(T1, c("Characteristic", lv, "Overall", "Max SMD"))
writeLines(c("# Table 1. Baseline characteristics by cumulative minutes with MAP < 65 mmHg", "", md_table(T1), "",
             sprintf("[a] BMI missing in %d patients (%.1f%%); not included in the primary model (coverage < 90%%).", sum(is.na(a$bmi)), 100 * mean(is.na(a$bmi))),
             "[b] Not included in the model because of very few cases.",
             "Emergency status is not shown: MOVER has no emergency flag or ASA 'E' modifier, and procedure names rarely indicate emergency surgery, so emergency procedures could not be identified.",
             "Comorbidities were identified from diagnosis records (mostly from an undated past-history table); absence of a record was coded as absence of the condition.",
             "Max SMD: largest absolute standardised mean difference across all pairwise comparisons of exposure groups."),
           file.path(MS, "Table1.md"))

# ---------- 纳入 vs 排除（来自 05d 的精确表） ----------
sf <- file.path(LOCAL_DIR, "selection_table_exact.csv")
if (file.exists(sf)) {
  s <- fread(sf, colClasses = list(character = c("inc", "exc", "level")), na.strings = c("", "NA"))
  s[is.na(level), level := ""]
  en_lv <- c("结直肠" = "Colorectal", "胰腺" = "Pancreatic", "胃" = "Gastric", "食管" = "Oesophageal", "肝胆" = "Hepatobiliary")
  s[level %in% names(en_lv), level := en_lv[level]]
  s[, Included := fifelse(is.na(inc), sprintf("%d (%.1f)", inc_n, 100 * inc_n / N_included), inc)]
  s[, Excluded := fifelse(is.na(exc), sprintf("%d (%.1f)", exc_n, 100 * exc_n / (N_excluded - miss_exc)), exc)]   # 分母 = 非缺失数，与 SMD 一致
  s[, Characteristic := fifelse(level == "", paste0(var, fifelse(is.na(inc), ", n (%)", "")), paste0("&nbsp;&nbsp;", level))]
  # 分类变量前加标题行
  out <- rbindlist(lapply(unique(s$var), function(v) {
    x <- s[var == v]
    hdr <- if (any(x$level != "")) data.table(Characteristic = paste0(v, ", n (%)"), Included = "", Excluded = "", SMD = "") else NULL
    rbind(hdr, x[, .(Characteristic, Included, Excluded, SMD = sprintf("%.2f", smd))]) }))
  writeLines(c(sprintf("# Table S. Analysed surgeries (n = %d) vs surgeries excluded for inadequate intraoperative BP data (n = %d)",
                       s$N_included[1], s$N_excluded[1]), "", md_table(out), "",
               sprintf("Case duration missing for %d excluded surgeries (no operating-room times); ASA physical status missing for %d excluded surgeries. Percentages and SMDs use non-missing values.",
                       s[var %like% "duration"]$miss_exc[1], s[var %like% "ASA"]$miss_exc[1]),
               "Values are n (%) or median (IQR). SMD = included minus excluded."), file.path(MS, "TableS_selection.md"))
}
message("完成：manuscript/flow_counts.md、Table1.md、TableS_selection.md")
