# ============================================================
# U68 比较（计划 protocol/U68_plan.md 第 6 节；指令第 8 节）：程序值（output_safe/U68/，tag u68-program-r1）对期望值（manuscript/v4_input/U68_expected/，
#   封存文件 U68_expected_sealed.zip，在 tag u68-program-r1 之后才解压）。本脚本在 tag u68-program-r1 之后编写与首次提交
#   每个期望值行对应比较表的一行：相同 / 不符 / 未运行；不符的行写期望值、程序值、该病例的时间段、冻结代码中对应的行与初步归类
#     (a) 期望值算错；(b) 程序与文字规则不符；(c) 文字规则没有写到的细节（期望值的 basis 为 assumption）
#   初步归类：期望值标为 assumption 的行自动为 (c)；其余不符的行由 CLASS 表逐行给出（核对时间段之后写入；没有写入的标为「待归类」，V69d 不通过）
#   不改任何代码与期望值，不重跑程序。容差同指令第 8 节。只读合成数据的程序值与期望值
#   输出：output_safe/U68_comparison.md、output_safe/U68_comparison_rows.csv。运行：Rscript --vanilla R/U68_compare.R
# ============================================================
suppressPackageStartupMessages(library(data.table)); stopifnot(requireNamespace("jsonlite", quietly = TRUE))
md5 <- function(f) unname(tools::md5sum(f))
ZIP <- file.path("manuscript", "v4_input", "U68_expected_sealed.zip"); stopifnot(md5(ZIP) == "1949fd8544c879c3e8cbd0037e16b305")
EX <- file.path("manuscript", "v4_input", "U68_expected"); PG <- file.path("output_safe", "U68")
zl <- utils::unzip(ZIP, list = TRUE); zl <- zl[!grepl("/$", zl$Name), ]
zsame <- all(vapply(zl$Name, function(n) file.exists(file.path(EX, n)) && file.size(file.path(EX, n)) == zl$Length[zl$Name == n], TRUE))
rdc <- function(d, f) fread(file.path(d, f), colClasses = "character", na.strings = NULL, encoding = "UTF-8")
nul <- function(x) is.na(x) | x %in% c("", "NA", "NaN", "null", "NULL")
num <- function(x) { v <- suppressWarnings(as.numeric(x)); v[nul(x)] <- NA_real_; v }
lgl <- function(x) { y <- toupper(trimws(x)); fifelse(y %in% c("TRUE", "T", "1", "YES"), "TRUE", fifelse(y %in% c("FALSE", "F", "0", "NO"), "FALSE", NA_character_)) }
same_num <- function(e, p, tol) (is.na(e) & is.na(p)) | (!is.na(e) & !is.na(p) & abs(e - p) <= tol + 1e-12)
same_chr <- function(e, p) (is.na(e) & is.na(p)) | (!is.na(e) & !is.na(p) & e == p)
fmtv <- function(x) ifelse(is.na(x), "NA", as.character(x))
ROWS <- list(); add <- function(...) ROWS[[length(ROWS) + 1]] <<- data.table(...)
# 冻结代码中对应的位置（行号运行时查找）
fl <- function(f, pat) { x <- readLines(f, encoding = "UTF-8", warn = FALSE); i <- grep(pat, x)[1]; sprintf("%s 第 %d 行", f, i) }
LOC <- list(ENG = fl("R_exposure_engine.R", "^bp_metrics <- function"), win = fl("R/U28_lib_m.R", "^m_windows <- function"), tm = fl("R/U28_lib_m.R", "^m_tm_mover <- function"),
  pts = fl("R/U28_lib_m.R", "^m_points <- function"), seg = fl("R/U28_lib_m.R", "^m_segments <- function"), sep = fl("R/U28_lib_m.R", "^m_segments_separate <- function"),
  d3 = fl("R/U28_lib_m.R", "^m_d3 <- function"), segd3 = fl("R/U28_lib_m.R", "^m_segments_d3 <- function"), cnt = fl("R/U28_lib_m.R", "^m_count <- function"),
  run = fl("R/U28_lib_m.R", "^m_run <- function"), rdv = fl("R/U28_lib_m.R", "^m_readings_vitaldb <- function"), prep = fl("R_exposure_engine.R", "^prep_bp_rows <- function"),
  g2 = "R/U33_run.R 第 22、29–30、33–40 行", elm = "R/UC0b3_exposure.R 第 59 行", elv = "U3b_vitaldb_cohort_r2.R 第 107–115 行",
  out = fl("R/U28_lib_c1.R", "^c_outcomes <- function"), mq = fl("R/U28_data.R", "^mover_quantities <- function"), cov = fl("R/UC0_lib.R", "^uc0_covariates <- function"),
  dxdef = fl("R/UC0_lib.R", "^UC0_DX_DEF <- list"), hit = fl("R/UC0_lib.R", "^uc0_dx_hit <- function"), mal = fl("R/UC0b3_lib.R", "^uc0b3_any_malignancy <- function"),
  c1 = fl("R/U28_lib_c1.R", "^c1_analyze <- function"), ch2 = fl("R/U28_lib_c1.R", "^fit_ch2 <- function"), proc = fl("R/U28_lib_c1.R", "^c1_procedure <- function"),
  ev = fl("R/U28_lib_c1.R", "^evalue_row <- function"), pick = fl("R/U28_lib_c1.R", "^pick_set <- function"), la = fl("R/U28_lib_l.R", "^l_adjusted <- function"),
  lf = fl("R/U28_lib_l.R", "^l_flag_or <- function"), firth = fl("R/U28_lib_c1.R", "^est_firth <- function"))
IMPL_LOC <- c(ENG = "ENG", SPEC = "seg", SPEC_ORD2 = "sep", SPEC_CF15 = "seg", F_inv_5_full = "seg", F_inv_15_full = "seg", F_hi_5_med0 = "segd3", SPEC_G2 = "g2")
loc_of <- function(impl) { k <- IMPL_LOC[[impl]]; paste(c(LOC[[k]], if (impl == "F_hi_5_med0") LOC$d3, if (impl != "ENG") c(LOC$win, LOC$pts, LOC$cnt)), collapse = "；") }

# ---------- 初步归类（逐行；核对时间段与文字规则之后写入） ----------
CLASS <- list(
  `A-elig|H12` = c("c", "没有有效读数时 bp_metrics 不返回这一例，C0b3 的原式在合并（all.x）后得到 n_readings 为缺失（NA），合格为 FALSE；期望值写 0。文字规则（至少 10 个读数）没有写到没有读数的病例记为 0 还是缺失；合格的判定两者相同"),
  `C|CH3b_exploratory.beta` = c("c", "差 1.7e-7（相对 1.6e-5），超出容差。程序用 logistf 1.26.1 自己的收敛标准（方案 §4：logistf's own convergence criteria；默认 xconv 1e-4 等），期望值的脚本（stats_synth.py 第 114–140 行的 logit_fit）迭代到步长 <1e-12。文字规则没有要求更严格的收敛；差异来自收敛精度"),
  `C|CH3b_exploratory.se` = c("c", "程序：logistf 的 sqrt(diag(vcov()))（est_firth；方案 §4：the Wald-type SE from the penalised information matrix）；期望值：在 Firth 估计处的 (X'WX)^-1（stats_synth.py 第 137–140 行）。文字规则没有写明「penalised information matrix」的具体算法；两者相差约 1.1%"),
  `C|CH3b_exploratory.lo` = c("a", "方案 §4 的表中 CH3b 一行规定 penalised likelihood-ratio test and profile-likelihood CI；程序用 logistf 的 profile likelihood CI（pl = TRUE）。期望值是 Wald CI exp(beta ± 1.96 × se)（stats_synth.py 第 142–145 行的 wald()），与文字规则不符"),
  `C|CH3b_exploratory.hi` = c("a", "同上一行：期望值为 Wald CI，文字规则与程序为 profile likelihood CI"),
  `C|CH3b_exploratory.p` = c("a", "期望值没有算这一 P 值（stats_synth.py 第 183 行：penalised LR test is not reproduced here，写为 null）；文字规则（方案 §4 表中 CH3b 一行）要求惩罚似然比检验，程序给出 logistf 的惩罚似然比 P。这是期望值缺项，不是算错；暂归 (a)"),
  `C|CH3b_exploratory.set` = c("a", "两者说的不是同一件事：期望值把按事件数选择的结果（skip）写在这一估计的 set 一栏（stats_synth.py 第 182 行），而这一估计用的是核心集（同一脚本第 180 行；方案 §4：reported as exploratory, from Firth regression with the core set）；程序的 set 是所用模型的集（core），按事件数跳过另记为 skip_by_event_count = TRUE 与 sets[CH3b] = skip（adjustment_sets.O3 一行两者相同）。只是标签不符，暂归 (a)"))
cls_of <- function(id, basis) { if (!is.null(CLASS[[id]])) return(CLASS[[id]]); if (grepl("^assumption", basis)) return(c("c", "期望值标为 assumption（文字规则没有写到）")); c("待归类", "") }

# ---------- A：暴露 ----------
ee <- rdc(EX, "expected_exposure.csv"); pe <- rdc(PG, "U68_program_exposure.csv"); tr <- rdc(PG, "U68_program_traces.csv")
stopifnot(!anyDuplicated(ee[, .(case_id, impl)]), !anyDuplicated(pe[, .(case_id, impl)]))
m <- merge(ee, pe, by = c("case_id", "impl"), all.x = TRUE, suffixes = c("_e", "_p"), sort = FALSE)
NUMC <- c("W_min", "H_min", "NH_min", "U_min")
for (i in seq_len(nrow(m))) { r <- m[i]; id <- sprintf("A|%s|%s", r$case_id, r$impl)
  if (is.na(r$art_line_p)) { add(part = "A 暴露", row_id = id, result = "未运行", fields = "", expected = "", program = "（程序没有这一行）", class = "", basis = r$basis, note = r$notes_e, where = loc_of(r$impl)); next }
  if (startsWith(r$notes_p, "未运行")) { add(part = "A 暴露", row_id = id, result = "未运行", fields = "", expected = "", program = r$notes_p, class = "", basis = r$basis, note = r$notes_e, where = loc_of(r$impl)); next }
  ok <- c(art_line = same_chr(lgl(r$art_line_e), lgl(r$art_line_p)),
          setNames(vapply(NUMC, function(k) same_num(num(r[[paste0(k, "_e")]]), num(r[[paste0(k, "_p")]]), 0.01), TRUE), NUMC),
          class_gt15 = same_chr(fifelse(nul(r$class_gt15_e), NA_character_, r$class_gt15_e), fifelse(nul(r$class_gt15_p), NA_character_, r$class_gt15_p)),
          class_ge15 = same_chr(fifelse(nul(r$class_ge15_e), NA_character_, r$class_ge15_e), fifelse(nul(r$class_ge15_p), NA_character_, r$class_ge15_p)))
  show <- function(s) paste(sprintf("%s=%s", c("art_line", NUMC, "class_gt15", "class_ge15"), unlist(r[, paste0(c("art_line", NUMC, "class_gt15", "class_ge15"), s), with = FALSE])), collapse = "; ")
  res <- if (all(ok)) "相同" else "不符"; cl <- if (res == "不符") cls_of(id, r$basis) else c("", "")
  add(part = "A 暴露", row_id = id, result = res, fields = paste(names(ok)[!ok], collapse = ","), expected = show("_e"), program = show("_p"), class = cl[1], basis = r$basis,
      note = paste(c(if (nzchar(r$notes_e)) paste0("期望值注：", r$notes_e), if (nzchar(r$notes_p)) paste0("程序注：", r$notes_p), if (nzchar(cl[2])) paste0("归类理由：", cl[2])), collapse = "；"), where = loc_of(r$impl)) }
TRA <- function(cid, i_impl) { x <- tr[case_id == cid & impl == i_impl]; if (!nrow(x)) return("（没有时间段：程序没有给出结果）")
  paste(sprintf("%s–%s %s%s%s", x$start, x$end, x$state, ifelse(x$value == "", "", paste0(" ", x$value)), ifelse(x$origin == "", "", paste0(" [", x$origin, "]"))), collapse = "；") }

# ---------- A：纳入标准 ----------
el <- rdc(EX, "expected_eligibility.csv"); pl <- rdc(PG, "U68_program_eligibility.csv")
stopifnot(!anyDuplicated(el$case_id), !anyDuplicated(pl$case_id))
m2 <- merge(el, pl, by = "case_id", all.x = TRUE, suffixes = c("_e", "_p"), sort = FALSE)
alts <- function(s) { v <- regmatches(s, gregexpr("-?[0-9]+(\\.[0-9]+)?", s))[[1]]; as.numeric(v) }
for (i in seq_len(nrow(m2))) { r <- m2[i]; id <- sprintf("A-elig|%s", r$case_id); wh <- if (r$cohort %in% "VitalDB") LOC$elv else paste(LOC$elm, LOC$ENG, sep = "；")
  if (is.na(r$cohort)) { add(part = "A 纳入标准", row_id = id, result = "未运行", fields = "", expected = "", program = "（程序没有这一行）", class = "", basis = r$basis, note = "", where = wh); next }
  cond <- character()
  nr_e <- num(r$n_readings_e); nr_p <- num(r$n_readings_p)
  ok_n <- if (!is.na(nr_e) || nul(r$n_readings_e)) same_num(nr_e, nr_p, 0) else { a <- alts(r$n_readings_e); cond <- c(cond, sprintf("n_readings 的期望值是条件值「%s」", r$n_readings_e)); !is.na(nr_p) && nr_p %in% a }
  el_e <- lgl(r$eligible)
  ok_el <- if (!is.na(el_e) || nul(r$eligible)) same_chr(el_e, lgl(r$adequate)) else {
    parts <- strsplit(r$eligible, ";", fixed = TRUE)[[1]]; vals <- toupper(sub("^\\s*(TRUE|FALSE).*$", "\\1", parts)); labs <- trimws(sub("^\\s*(TRUE|FALSE)\\s*(if)?\\s*", "", parts))
    hit <- labs[vals == lgl(r$adequate)]
    cond <- c(cond, sprintf("eligible 的期望值是条件值「%s」；程序值 %s 对应「%s」", r$eligible, lgl(r$adequate), if (length(hit)) paste(hit, collapse = "、") else "（都不对应）"))
    length(hit) > 0 }
  ok <- c(n_readings = ok_n, monitored_min = same_num(num(r$monitored_min_e), num(r$monitored_min_p), 1e-9), case_min = same_num(num(r$case_min_e), num(r$case_min_p), 1e-9),
          coverage = same_chr(ifelse(is.na(num(r$coverage_e)), NA, sprintf("%.4f", num(r$coverage_e))), ifelse(is.na(num(r$coverage_p)), NA, sprintf("%.4f", num(r$coverage_p)))), eligible = ok_el)
  res <- if (all(ok)) "相同" else "不符"; cl <- if (res == "不符") cls_of(id, r$basis) else c("", "")
  add(part = "A 纳入标准", row_id = id, result = res, fields = paste(names(ok)[!ok], collapse = ","),
      expected = sprintf("n_readings=%s; monitored_min=%s; case_min=%s; coverage=%s; eligible=%s", r$n_readings_e, r$monitored_min_e, r$case_min_e, r$coverage_e, r$eligible),
      program = sprintf("n_readings=%s; monitored_min=%s; case_min=%s; coverage=%s; adequate=%s; bp_source=%s", r$n_readings_p, r$monitored_min_p, r$case_min_p, r$coverage_p, r$adequate, r$bp_source),
      class = cl[1], basis = r$basis, note = paste(c(cond, if (nzchar(cl[2])) paste0("归类理由：", cl[2])), collapse = "；"), where = wh) }

# ---------- B1：结局 ----------
oe <- rdc(EX, "outcome_expected.csv"); po <- rdc(PG, "U68_program_outcomes.csv")
m3 <- merge(oe, po, by = "pid", all.x = TRUE, suffixes = c("_e", "_p"), sort = FALSE)
for (i in seq_len(nrow(m3))) { r <- m3[i]; id <- sprintf("B1|%s", r$pid)
  if (is.na(r$procedure_group)) { add(part = "B1 结局", row_id = id, result = "未运行", fields = "", expected = "", program = "（程序没有这一行）", class = "", basis = "rule", note = "", where = LOC$out); next }
  ok <- c(stay_h = same_num(num(r$stay_h_e), num(r$stay_h_p), 1e-9), group_p75_h = same_num(num(r$group_p75_h), num(r$p75_group_h), 1e-9), death = same_num(num(r$death_e), num(r$death_p), 0),
          O1 = same_num(num(r$O1_e), num(r$O1_p), 0), O2 = same_num(num(r$O2_e), num(r$O2_p), 0), O4 = same_num(num(r$O4_e), num(r$O4_p), 0))
  res <- if (all(ok)) "相同" else "不符"; cl <- if (res == "不符") cls_of(id, "rule") else c("", "")
  add(part = "B1 结局", row_id = id, result = res, fields = paste(names(ok)[!ok], collapse = ","),
      expected = sprintf("stay_h=%s; p75=%s; death=%s; O1=%s; O2=%s; O4=%s", r$stay_h_e, r$group_p75_h, r$death_e, r$O1_e, r$O2_e, r$O4_e),
      program = sprintf("stay_h=%s; p75=%s; death=%s; O1=%s; O2=%s; O4=%s（dispo=%s；o3_given=%s；O3=%s）", r$stay_h_p, r$p75_group_h, r$death_p, r$O1_p, r$O2_p, r$O4_p, r$dispo, r$o3_given, r$O3),
      class = cl[1], basis = "rule", note = if (nzchar(cl[2])) paste0("归类理由：", cl[2]) else "", where = paste(LOC$mq, LOC$out, sep = "；")) }

# ---------- B2：协变量 ----------
ce <- rdc(EX, "covariate_expected.csv"); pc <- rdc(PG, "U68_program_covariates.csv")
m4 <- merge(ce, pc, by = "LOG_ID", all.x = TRUE, suffixes = c("_e", "_p"), sort = FALSE)
MAPC <- c(htn = "dx_htn", dm = "dx_dm", ckd = "dx_ckd", anemia = "dx_anemia", any_malignancy = "neo_any3")
for (i in seq_len(nrow(m4))) { r <- m4[i]; id <- sprintf("B2|%s", r$LOG_ID)
  if (is.na(r$MRN)) { add(part = "B2 协变量", row_id = id, result = "未运行", fields = "", expected = "", program = "（程序没有这一行）", class = "", basis = "rule", note = "", where = LOC$cov); next }
  ok <- c(setNames(vapply(names(MAPC), function(k) same_num(num(r[[k]]), num(r[[MAPC[[k]]]]), 0), TRUE), names(MAPC)),
          asa3 = same_chr(fifelse(nul(r$asa3_e), NA_character_, r$asa3_e), fifelse(nul(r$asa3_p), NA_character_, r$asa3_p)), mis = same_num(num(r$mis_e), num(r$mis_p), 0),
          case_min = same_num(num(r$case_min_e), num(r$case_min_p), 1e-9), log_case_min = same_num(num(r$log_case_min), num(r$log_dur), 1e-6))
  res <- if (all(ok)) "相同" else "不符"; bas <- if (r$LOG_ID == "Q11") "assumption（ASA 6）" else "rule"; cl <- if (res == "不符") cls_of(id, bas) else c("", "")
  add(part = "B2 协变量", row_id = id, result = res, fields = paste(names(ok)[!ok], collapse = ","),
      expected = sprintf("htn=%s; dm=%s; ckd=%s; anemia=%s; any_malignancy=%s; asa3=%s; mis=%s; case_min=%s; log=%s", r$htn, r$dm, r$ckd, r$anemia, r$any_malignancy, r$asa3_e, r$mis_e, r$case_min_e, r$log_case_min),
      program = sprintf("htn=%s; dm=%s; ckd=%s; anemia=%s; any_malignancy=%s; asa3=%s; mis=%s; case_min=%s; log=%s（asa=%s；proc_group=%s；g8=%s）", r$dx_htn, r$dx_dm, r$dx_ckd, r$dx_anemia, r$neo_any3, r$asa3_p, r$mis_p, r$case_min_p, r$log_dur, r$asa, r$proc_group, r$g8),
      class = cl[1], basis = bas, note = if (nzchar(cl[2])) paste0("归类理由：", cl[2]) else "", where = paste(LOC$cov, LOC$dxdef, LOC$hit, LOC$mal, sep = "；")) }

# ---------- C：统计（期望值 JSON 的每个叶子一行；label 不是数值，不比较） ----------
JE <- jsonlite::fromJSON(file.path(EX, "synthetic_stats_expected.json"), simplifyVector = FALSE)
JP <- jsonlite::fromJSON(file.path(PG, "U68_program_stats.json"), simplifyVector = TRUE)
leaves <- function(x, pre = character()) {
  if (is.list(x) && length(x)) { nm <- names(x); if (is.null(nm)) nm <- sprintf("[%d]", seq_along(x))
    return(do.call(c, lapply(seq_along(x), function(i) leaves(x[[i]], c(pre, nm[i]))))) }
  setNames(list(if (is.null(x) || is.list(x)) NULL else x), paste(pre, collapse = ".")) }
LE <- leaves(JE[setdiff(names(JE), "label")])
est <- as.data.table(JP$c1$est$rows); evl <- as.data.table(JP$c1$evalue$rows); sx <- as.data.table(JP$c1$secondary5_specexp$rows); ex33 <- as.data.table(JP$c1$secondary7_excl33$rows)
aic <- as.data.table(JP$c1$aic$rows); la <- as.data.table(JP$L$adjusted$rows); gs <- as.data.table(JP$L$gstd_point_all$rows); lfo <- as.data.table(JP$L$flag_or$rows)
G8EN <- c(colorectal = "结直肠", upper_gi = "上消化道", hpb = "肝胆胰", cystectomy = "膀胱切除", nephrectomy = "肾或肾输尿管切除", prostatectomy = "前列腺切除", hysterectomy = "子宫切除", exenteration = "廓清/减灭/HIPEC")
GRP <- c(conc_not = "一致未标记", conc_flag = "一致标记", ref_only = "只在参照规则下标记", cmp_only = "只在比较规则下标记")
OH <- c(O1 = "CH1", O2 = "CH3a", O3 = "CH3b", O4 = "O4")
NR <- function(why) list(nr = why)
er <- function(h, f) { x <- est[hyp == h]; if (nrow(x) != 1) return(NR("程序没有这一行"))
  switch(f, beta = list(v = log(x$or), src = sprintf("log(c1_analyze()$est[%s]$or)", h)), se = list(v = x$se_log, src = sprintf("$est[%s]$se_log", h)), OR = list(v = x$or, src = sprintf("$est[%s]$or", h)),
    lo = list(v = x$lo, src = sprintf("$est[%s]$lo", h)), hi = list(v = x$hi, src = sprintf("$est[%s]$hi", h)), p = list(v = x$p, src = sprintf("$est[%s]$p", h)),
    df_model = list(v = x$df, src = sprintf("$est[%s]$df（调整集列数 + 暴露项；不含截距）", h)), set = list(v = x$set, src = sprintf("$est[%s]$set", h)),
    firth = list(v = x$method == "Firth", src = sprintf("$est[%s]$method == \"Firth\"", h)), NR(sprintf("程序没有单独输出 %s", f))) }
sr <- function(x, f, lab) { if (nrow(x) != 1) return(NR("程序没有这一行"))
  switch(f, beta = list(v = log(x$or), src = paste0("log(", lab, "$or)")), OR = list(v = x$or, src = paste0(lab, "$or")), lo = list(v = x$lo, src = paste0(lab, "$lo")), hi = list(v = x$hi, src = paste0(lab, "$hi")),
    p = if ("p" %in% names(x)) list(v = x$p, src = paste0(lab, "$p")) else NR(paste0(lab, " 没有 P 值一列")), set = list(v = x$set, src = paste0(lab, "$set")),
    NR(sprintf("%s 没有单独输出 %s", lab, f))) }
pmap <- function(k) { pk <- strsplit(k, ".", fixed = TRUE)[[1]]
  if (k == "n") return(list(v = JP$meta$n, src = "meta$n"))
  if (pk[1] == "p75_hours") return(list(v = JP$outcomes$p75_by_g8_hours[[G8EN[[pk[2]]]]], src = sprintf("c_outcomes()$p75[%s]", G8EN[[pk[2]]])))
  if (pk[1] == "events") return(list(v = JP$outcomes$events[[pk[2]]][[if (pk[3] == "denominator") "n" else "events"]], src = sprintf("outcomes$events$%s（Y 的非缺失数与事件数）", pk[2])))
  if (k == "deaths") return(list(v = JP$outcomes$counts[["O2_dead"]], src = "c_outcomes()$cnt$O2_dead（= 院内死亡数）"))
  if (pk[1] == "adjustment_sets") return(list(v = JP$c1$sets$value[[OH[[pk[2]]]]], src = sprintf("c1_analyze()$sets[%s]", OH[[pk[2]]])))
  if (pk[1] %in% c("CH1", "CH3a", "O4")) return(er(pk[1], pk[2]))
  if (pk[1] == "CH3b_exploratory") return(er("CH3b", pk[2]))
  if (pk[1] == "CH2") { if (pk[2] == "LR") return(list(v = JP$c1$ch2_lr$value$lr, src = "fit_ch2()$lr")); if (pk[2] == "ge15_beta_model_b") return(list(v = JP$c1$ch2_models$model_b$i15$b, src = "est_logit（模型 b）的 i15 系数")); return(er("CH2", pk[2])) }
  if (pk[1] == "AIC") { a <- function(ind) aic[indicator == ind]$delta_aic
    return(switch(pk[2], AIC_ge15 = list(v = JP$c1$ch2_models$model_a$aic, src = "fit_logit（模型 a：完整集 + ≥15 指示）$aic"), dAIC_ge15_minus_linear = list(v = a("i15"), src = "c1_analyze()$aic[i15]$delta_aic"),
      dAIC_gt15_minus_linear = list(v = a("i15gt"), src = "c1_analyze()$aic[i15gt]$delta_aic"), NR(sprintf("程序只输出 AIC 差值（c1_analyze 的 aic1），没有单独输出 %s", pk[2])))) }
  if (pk[1] == "Holm") { j <- as.integer(gsub("[^0-9]", "", pk[2])); h <- JE$Holm[[j]]$hypothesis; x <- est[hyp == h]; if (nrow(x) != 1) return(NR("程序没有这一假设"))
    return(switch(pk[3], hypothesis = list(v = h, src = "（按假设名对应）"), p = list(v = x$p, src = sprintf("$est[%s]$p", h)), confirmed = list(v = x$state == "confirmed", src = sprintf("$est[%s]$state == \"confirmed\"（c1_procedure）", h)),
      NR(sprintf("c1_procedure 不单独输出 %s", pk[3])))) }
  if (pk[1] == "E_values") { x <- evl[outcome == pk[2]]; if (nrow(x) != 1) return(NR("程序没有这一行"))
    return(switch(pk[3], E = list(v = x$e_point, src = sprintf("$evalue[%s]$e_point", pk[2])), E_lower_limit = list(v = x$e_ci, src = sprintf("$evalue[%s]$e_ci", pk[2])), sqrt_transform = list(v = x$sqrt_transform, src = sprintf("$evalue[%s]$sqrt_transform", pk[2])), NR("?"))) }
  if (pk[1] == "SA5_CH1_spec_minutes") return(sr(sx[hyp == "CH1"], pk[2], "c1_analyze()$specexp[CH1]"))
  if (pk[1] %in% c("SA7_CH1", "SA7_CH2", "SA7_CH3a")) return(sr(ex33[hyp == sub("SA7_", "", pk[1])], pk[2], sprintf("c1_analyze()$excl33[%s]", sub("SA7_", "", pk[1]))))
  if (pk[1] == "L_groups") { x <- la[组 == GRP[[pk[2]]]]; return(if (pk[3] == "n") list(v = x$n, src = sprintf("l_adjusted()[%s]$n（O1 非缺失者）", pk[2])) else list(v = x$事件, src = sprintf("l_adjusted()[%s]$事件", pk[2]))) }
  if (pk[1] == "L_standardised_risk") { x <- gs[组 == GRP[[pk[2]]]]; return(list(v = x$标准化风险_点估计, src = sprintf("gstd()（l_adjusted 的点估计，不论是否报告）[%s]；l_adjusted 报告的值：%s", pk[2], fmtv(la[组 == GRP[[pk[2]]]]$标准化风险)))) }
  if (pk[1] == "L_reportable") { x <- la[组 == GRP[[pk[2]]]]; return(list(v = x$报告 == "报告", src = sprintf("l_adjusted()[%s]$报告 == \"报告\"（%s）", pk[2], x$报告))) }
  if (pk[1] == "L_flag_OR") return(switch(pk[2], ref_engine_gt15 = list(v = lfo$OR_参照, src = "l_flag_or()$OR_参照"), cmp_spec_gt15 = list(v = lfo$OR_比较, src = "l_flag_or()$OR_比较"), ratio_cmp_over_ref = list(v = lfo$OR_比, src = "l_flag_or()$OR_比"), NR("?")))
  NR("没有对应的程序值") }
DEC <- c("set", "firth", "rejected", "confirmed", "hypothesis", "sqrt_transform", "df_model")
for (k in names(LE)) { e <- LE[[k]]; pv <- pmap(k); id <- paste0("C|", k); leaf <- tail(strsplit(k, ".", fixed = TRUE)[[1]], 1)
  wh <- if (startsWith(k, "L_")) paste(LOC$la, LOC$lf, sep = "；") else if (startsWith(k, "E_")) LOC$ev else if (startsWith(k, "Holm")) LOC$proc else if (startsWith(k, "CH2")) LOC$ch2 else if (startsWith(k, "adjust")) LOC$pick else if (k %in% c("n", "deaths") || startsWith(k, "p75") || startsWith(k, "events")) LOC$out else LOC$c1
  if (!is.null(pv$nr)) { add(part = "C 统计", row_id = id, result = "未运行", fields = "", expected = fmtv(if (is.null(e)) NA else e), program = pv$nr, class = "", basis = "", note = "", where = wh); next }
  v <- pv$v; if (length(v) != 1) { add(part = "C 统计", row_id = id, result = "未运行", fields = "", expected = fmtv(if (is.null(e)) NA else e), program = sprintf("程序值不唯一（%d 个）", length(v)), class = "", basis = "", note = pv$src, where = wh); next }
  if (is.null(e)) ok <- is.na(v) || is.null(v) else if (is.logical(e) || leaf %in% DEC || is.character(e)) {
    ok <- if (is.character(e)) identical(tolower(as.character(e)), tolower(as.character(v))) else identical(as.character(e), as.character(if (is.numeric(v) && is.logical(e)) as.logical(v) else v))
  } else { ev <- as.numeric(e); pv2 <- suppressWarnings(as.numeric(v)); ok <- !is.na(pv2) && (abs(ev - pv2) <= 1e-8 || abs(ev - pv2) <= 1e-6 * abs(ev)) }
  res <- if (isTRUE(ok)) "相同" else "不符"; cl <- if (res == "不符") cls_of(id, "rule") else c("", "")
  add(part = "C 统计", row_id = id, result = res, fields = if (res == "不符") leaf else "", expected = if (is.null(e)) "null" else format(e, digits = 15), program = format(v, digits = 15),
      class = cl[1], basis = "rule", note = paste(c(paste0("程序值来源：", pv$src), if (nzchar(cl[2])) paste0("归类理由：", cl[2])), collapse = "；"), where = wh) }

# ---------- 输出 ----------
R <- rbindlist(ROWS); R[, row_id := as.character(row_id)]
fwrite(R, file.path("output_safe", "U68_comparison_rows.csv"))
NEXP <- c("A 暴露" = nrow(ee), "A 纳入标准" = nrow(el), "B1 结局" = nrow(oe), "B2 协变量" = nrow(ce), "C 统计" = length(LE))
S <- R[, .(行数 = .N, 相同 = sum(result == "相同"), 不符 = sum(result == "不符"), 未运行 = sum(result == "未运行"), 待归类 = sum(class == "待归类")), keyby = .(部分 = part)]
S[, 期望值行数 := NEXP[部分]]
mis <- R[result == "不符"]; nr <- R[result == "未运行"]
cnd <- R[grepl("条件值", note)]
L <- c("# U68：程序值与期望值的比较（R/U68_compare.R 自动生成）", "",
  sprintf("程序值：`output_safe/U68/`（tag u68-program-r1）。期望值：`manuscript/v4_input/U68_expected/`，由封存文件 `U68_expected_sealed.zip`（MD5 %s，与指令相同）在 tag 之后解压；解压的文件与压缩包中的清单（%d 个文件、大小）一致：%s。", md5(ZIP), nrow(zl), if (zsame) "是" else "**否**"),
  "不改任何代码与期望值，不重跑程序。每处不符的初步归类：(a) 期望值算错；(b) 程序与文字规则不符；(c) 文字规则没有写到的细节。由 Claude 逐条裁定。", "",
  "## 1. 各部分的行数", "", "| 部分 | 期望值行数 | 比较行数 | 相同 | 不符 | 未运行 | 待归类 |", "|---|---|---|---|---|---|---|",
  sprintf("| %s | %d | %d | %d | %d | %d | %d |", S$部分, S$期望值行数, S$行数, S$相同, S$不符, S$未运行, S$待归类),
  sprintf("| 合计 | %d | %d | %d | %d | %d | %d |", sum(S$期望值行数), sum(S$行数), sum(S$相同), sum(S$不符), sum(S$未运行), sum(S$待归类)), "",
  "- 容差：暴露 W、H、NH、U 0.01 分钟；类别与 art_line 完全相同；纳入标准 n_readings、monitored_min、case_min 完全相同，coverage 4 位小数，合格完全相同；结局与协变量完全相同（log 时长 <1e-6）；统计的数值相对 ≤1e-6 或绝对 ≤1e-8，判定完全相同。",
  "- 统计部分：期望值 JSON 的每个叶子一行（`label` 是说明文字，不比较）；程序值取自 `U68_program_stats.json` 中的冻结函数输出，来源写在每行的说明中。程序没有单独输出的量（如 Holm 的阈值、单独的 AIC、次要分析的 SE）记为「未运行」，没有另行计算。",
  "- 表示法的统一（不改变数值）：逻辑值 TRUE/FALSE/1/0 视为同一写法；空格、NA、null 视为缺失；字符判定不分大小写。", "",
  "## 2. 不符", "", if (!nrow(mis)) "无。" else unlist(lapply(seq_len(nrow(mis)), function(i) { r <- mis[i]; pp <- strsplit(r$row_id, "|", fixed = TRUE)[[1]]
    c(sprintf("### %s（%s）", r$row_id, r$part), "", sprintf("- 不同的项：%s", r$fields), sprintf("- 期望值：%s", r$expected), sprintf("- 程序值：%s", r$program),
      if (pp[1] == "A") sprintf("- 程序的时间段：%s", TRA(pp[2], pp[3])) else character(), if (pp[1] == "A-elig") sprintf("- 程序的 ENG 时间段：%s", TRA(pp[2], "ENG")) else character(),
      if (pp[1] %in% c("A", "A-elig")) sprintf("- 期望值的推算：`manuscript/v4_input/U68_expected/U68_worked_examples.md` 中「### %s.」一节", pp[2]) else character(),
      sprintf("- 冻结代码：%s", r$where), sprintf("- 期望值的 basis：%s", r$basis), sprintf("- 初步归类：**%s**", r$class), if (nzchar(r$note)) sprintf("- 说明：%s", r$note) else character(), "") })),
  "## 3. 未运行", "", if (!nrow(nr)) "无。" else c("| 行 | 期望值 | 原因 |", "|---|---|---|", sprintf("| %s | %s | %s |", nr$row_id, nr$expected, gsub("|", "/", nr$program, fixed = TRUE))), "",
  "## 4. 期望值为条件值的行（程序值属于其中一种时记为相同）", "", if (!nrow(cnd)) "无。" else sprintf("- %s：%s；程序值 %s（%s）", cnd$row_id, cnd$note, cnd$program, cnd$result), "",
  "## 5. 全部行", "", "见 `output_safe/U68_comparison_rows.csv`（列：part、row_id、result、fields、expected、program、class、basis、note、where）。")
writeLines(L, file.path("output_safe", "U68_comparison.md"), useBytes = TRUE)
cat(sprintf("U68 compare: %s\n", paste(sprintf("%s %d/%d/%d/%d", S$部分, S$相同, S$不符, S$未运行, S$待归类), collapse = "; ")))
