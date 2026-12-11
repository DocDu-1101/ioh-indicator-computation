# ============================================================
# 第 5d 步：第三批事后分析（2026-10-09 19:47 决定，见 deviations.md；地位低于预设分析）
#   A. 效应尺度：线性与样条模型各算 E 值、g 计算、IQR 对比、60 vs 0 对比
#   B. 规格曲线尺度统一：连续暴露每 IQR，二分暴露单列；500 次参数化自助零分布
#   C. 手术时长三分位分层与交互检验
#   D. 术中出血与输血（覆盖率审计；≥80% 才加入模型；可能是中介）
#   E. 血压来源（有创/无创）作为协变量
#   F. 选择偏倚：纳入 vs 因血压数据不足被排除者
#   G. 探索性：入室前 ≥2 小时读数定义的基线下降 ≥20%（仅用于提出假设）
# 用法：Rscript 05d_posthoc3.R [nnull=500]
# 输出：output_safe/05d_posthoc3.txt、tables/05d_*.csv、figures/Figure4*、FigureS_spec_binary*
# ============================================================
source("config.R")
suppressPackageStartupMessages({ library(rms); library(arrow); library(WeightIt) })
options(arrow.use_threads = FALSE)
args <- commandArgs(trailingOnly = TRUE)
N_NULL <- if (any(grepl("^nnull=", args))) as.integer(sub("^nnull=", "", grep("^nnull=", args, value = TRUE)[1])) else 500
SEED <- 20261009; N_BOOT <- 1000

rep_ <- open_report(file.path(OUT_DIR, "05d_posthoc3.txt"))
w <- rep_$w
w("第三批事后分析    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
w("以下全部为方案冻结后、看到 05/05b/05c 真实结果后决定的事后分析（2026-10-09 19:47，见 deviations.md）。")

# ---------- 数据准备（与 05 相同） ----------
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
a <- merge(a, cand, by = "LOG_ID")
info <- fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
info <- unique(info, by = "LOG_ID")[LOG_ID %in% cand$LOG_ID]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
a <- merge(a, info[, .(LOG_ID, in_or, out_or)], by = "LOG_ID")
setorder(a, LOG_ID)
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
a[, log_dur := log(case_min)]
a[, x10 := min_below65 / 10]
# 2026-10-10 投稿前审查：删除手术年份（日期按患者随机平移，见 deviations.md）
COVS <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")
fml <- function(lhs, expo, covs = COVS) as.formula(paste(lhs, "~", paste(c(expo, covs), collapse = " + ")))
m <- droplevels(a[complete.cases(a[, c("primary", "min_below65", COVS), with = FALSE])])
dd <- datadist(m); options(datadist = "dd")

fmt_p <- function(p) ifelse(is.na(p), "NA", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
coef_or <- function(b, se) { b <- unname(b); se <- unname(se)
  c(or = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se), p = 2 * pnorm(-abs(b / se))) }
fmt_ci <- function(r, lab = "OR") sprintf("%s %.2f（95%% CI %.2f–%.2f），P = %s", lab, r["or"], r["lo"], r["hi"], fmt_p(r["p"]))
glm_or <- function(g, term) coef_or(coef(g)[term], sqrt(diag(vcov(g)))[term])
fit_lin <- function(d, extra = character(0), expo = "x10")
  glm_or(glm(fml("primary", expo, c(COVS, extra)), data = d, family = binomial), expo)
pct_change <- function(r0, r1) sprintf("%+.0f%%", 100 * (log(r1["or"]) - log(r0["or"])) / log(r0["or"]))
cnt_pct <- function(n1, n) if (n1 < MIN_CELL) "<11" else if (n - n1 < MIN_CELL) paste0("≥", n - (MIN_CELL - 1)) else
  sprintf("%s (%.1f%%)", fmt_n(n1), 100 * n1 / n)
EST <- list()
add_est <- function(label, unit, r, n = NA, note = "") {
  r <- setNames(as.numeric(r), c("or", "lo", "hi", "p"))
  EST[[length(EST) + 1]] <<- data.table(section = "posthoc3", label = label, unit = unit, or = r["or"], lo = r["lo"],
                                        hi = r["hi"], p = r["p"], n = n, note = note) }
dir.create(file.path(OUT_DIR, "tables"), showWarnings = FALSE)

r_main <- fit_lin(m)
w("\n核对（应与 05 一致）：n = ", fmt_n(nrow(m)), "，每 10 分钟 ", fmt_ci(r_main))

# ============================================================
# A. 效应尺度：线性 vs 样条
# ============================================================
w("\n## A. 效应尺度统一（正文用线性模型，补充材料放样条模型）")
g_lin <- glm(fml("primary", "min_below65"), data = m, family = binomial)
f_spl <- lrm(fml("primary", "rcs(min_below65, 3)"), data = m, x = TRUE, y = TRUE)
an_s <- anova(f_spl)   # 2026-10-10：原来把 P 值写死在文字里，改为从模型计算
w(sprintf("预设主要推断：样条整体检验 P = %s；非线性检验 P = %s（与 05 应一致）",
          fmt_p(an_s[grep("^min_below65", rownames(an_s))[1], "P"]), fmt_p(an_s[grep("Nonlinear", rownames(an_s))[1], "P"])))
knots <- f_spl$Design$parms$min_below65
qq <- quantile(m$min_below65, c(.25, .75), names = FALSE)
lin_contrast <- function(delta) { b <- coef(g_lin)["min_below65"] * delta; se <- sqrt(vcov(g_lin)["min_below65", "min_below65"]) * abs(delta)
  coef_or(b, se) }
spl_contrast <- function(x1, x0) { ct <- contrast(f_spl, list(min_below65 = x1), list(min_below65 = x0))
  setNames(as.numeric(c(exp(ct$Contrast), exp(ct$Lower), exp(ct$Upper), ct$Pvalue)), c("or", "lo", "hi", "p")) }
ev <- function(r) { e <- EValue::evalues.OR(r["or"], r["lo"], r["hi"], rare = FALSE)
  ci <- e["E-values", c("lower", "upper")]
  sprintf("E 值 %.2f / %s", e["E-values", "point"], ifelse(all(is.na(ci)), "1.00", sprintf("%.2f", max(ci, na.rm = TRUE)))) }
ctr <- list(
  list(lab = "每 10 分钟", lin = lin_contrast(10), spl = spl_contrast(10, 0)),
  list(lab = sprintf("IQR 对比 %.0f vs %.0f 分钟", qq[2], qq[1]), lin = lin_contrast(qq[2] - qq[1]), spl = spl_contrast(qq[2], qq[1])),
  list(lab = "60 vs 0 分钟", lin = lin_contrast(60), spl = spl_contrast(60, 0)))
tabA <- rbindlist(lapply(ctr, function(c) data.table(
  对比 = c$lab, 线性模型 = sprintf("%.2f (%.2f–%.2f)；%s", c$lin["or"], c$lin["lo"], c$lin["hi"], ev(c$lin)),
  样条模型 = sprintf("%.2f (%.2f–%.2f)；%s", c$spl["or"], c$spl["lo"], c$spl["hi"], ev(c$spl)))))
w("  -- OR（95% CI）；E 值 = 点估计 / 置信区间端点（常见结局，rare = FALSE）")
w("  样条模型的「每 10 分钟」= 10 vs 0 分钟的对比（样条下每 10 分钟的 OR 随位置变化）")
w(table_text(tabA))

# g 计算：线性与样条
form_l <- fml("primary", "min_below65")
form_s <- as.formula(paste("primary ~ rcs(min_below65, knots) +", paste(COVS, collapse = " + ")))
X_LEVELS <- c(0, 15, 30, 60)
gcomp <- function(d, form) {
  f <- suppressWarnings(glm(form, data = d, family = binomial))
  pr <- function(nd) suppressWarnings(predict(f, nd, type = "response"))
  risk <- sapply(X_LEVELS, function(x) { nd <- copy(d); nd[, min_below65 := x]; mean(pr(nd)) })
  nd <- copy(d); nd[, min_below65 := min_below65 + 10]
  c(risk, risk[-1] - risk[1], mean(pr(nd) - pr(d)))
}
labs_g <- c(sprintf("平均风险：所有人 %d 分钟", X_LEVELS), sprintf("风险差：%d vs 0 分钟", X_LEVELS[-1]), "平均边际风险差：每增加 10 分钟")
G <- list()
for (mod in c("线性", "样条")) {
  form <- if (mod == "线性") form_l else form_s
  est <- gcomp(m, form)
  set.seed(SEED)
  bt <- t(replicate(N_BOOT, gcomp(m[sample(.N, replace = TRUE)], form)))
  ci <- apply(bt, 2, quantile, c(.025, .975))
  G[[mod]] <- data.table(model = mod, metric = labs_g, est = est, lo = ci[1, ], hi = ci[2, ])
}
GG <- rbindlist(G)
w("\n  -- g 计算（标准化绝对风险；", N_BOOT, " 次自助法百分位 CI；样条节点固定为主分析节点）")
w(table_text(dcast(GG[, .(metric, model, v = sprintf("%.1f%% (%.1f%% 至 %.1f%%)", 100 * est, 100 * lo, 100 * hi))],
                   metric ~ model, value.var = "v")[match(labs_g, metric)]))
fwrite(GG, file.path(OUT_DIR, "tables", "05d_gcomp.csv"))
fwrite(tabA, file.path(OUT_DIR, "tables", "05d_contrasts.csv"))

# ============================================================
# C. 手术时长三分位
# ============================================================
w("\n## C. 手术时长三分位分层（线性，每 10 分钟）")
cuts <- quantile(m$case_min, c(0, 1 / 3, 2 / 3, 1))
m[, dur_t := cut(case_min, cuts, include.lowest = TRUE, labels = c("T1", "T2", "T3"))]
for (tt in levels(m$dur_t)) {
  d <- droplevels(m[dur_t == tt])
  r <- tryCatch(fit_lin(d), error = function(e) c(or = NA, lo = NA, hi = NA, p = NA))
  w(sprintf("  %s（%.0f–%.0f 分钟，n = %s，事件 %s）：%s", tt, min(d$case_min), max(d$case_min), fmt_n(nrow(d)),
            fmt_n(sum(d$primary)), fmt_ci(r)))
  add_est(sprintf("Case duration tertile %s", tt), "per 10 min", r, nrow(d))
}
g0 <- glm(fml("primary", c("x10", "dur_t")), data = m, family = binomial)
g1 <- glm(fml("primary", c("x10", "dur_t", "x10:dur_t")), data = m, family = binomial)
w("暴露 × 时长三分位交互（似然比检验，2 自由度）：P = ", fmt_p(anova(g0, g1, test = "LRT")$`Pr(>Chi)`[2]))

# ============================================================
# E. 血压来源
# ============================================================
w("\n## E. 加入血压来源（有创 / 无创）作为协变量")
m[, invasive := as.integer(bp_source == "有创动脉")]
r_E <- fit_lin(m, "invasive")
w("每 10 分钟 ", fmt_ci(r_E), "；OR 变化 ", pct_change(r_main, r_E))
add_est("+ BP source (arterial vs cuff)", "per 10 min", r_E, nrow(m))

# ============================================================
# G. 探索性：入室前 ≥2 小时的基线
# ============================================================
w("\n## G. 探索性分析（看到相对阈值阴性结果后提出，仅用于提出假设）：入室前 24 至 2 小时 PRE-OP 读数定义基线")
bp <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), pattern = "\\.parquet$", full.names = TRUE),
                       function(p) as.data.table(read_parquet(p))), fill = TRUE)
bp <- bp[LOG_ID %in% m$LOG_ID]
nm <- bp$FLO_DISPLAY_NAME
bp[, is_map := grepl("MAP", nm)]
bp[, is_pair := !is_map & grepl("^BP$|^NIBP$|BP \\(ART\\)|BP-ART", nm)]
bp[, source := fifelse(grepl("ART|A-line", nm, ignore.case = TRUE), "有创动脉", "无创袖带")]
bp <- bp[is_map | is_pair]
v <- bp$MEAS_VALUE
sys <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*/.*$", "\\1", v)))
dia <- suppressWarnings(as.numeric(sub("^.*/\\s*([0-9.]+)\\s*$", "\\1", v)))
bp[, map := fifelse(is_map, suppressWarnings(as.numeric(v)), fifelse(grepl("/", v) & sys > dia, (sys + 2 * dia) / 3, NA_real_))]
bp[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]
bp <- bp[!is.na(map) & !is.na(t) & map >= 20 & map <= 200]
win <- m[, .(LOG_ID, in_or, out_or)]
bm2 <- merge(bp[RECORD_TYPE == "PRE-OP"], win, by = "LOG_ID")[t <= in_or - 2 * 3600 & t >= in_or - 24 * 3600,
                                                              .(base2 = median(map)), by = LOG_ID]
cov_g <- nrow(bm2) / nrow(m)
w("覆盖率：", cnt_pct(nrow(bm2), nrow(m)))
# 术中读数（与主暴露相同规则）
b <- merge(bp, win, by = "LOG_ID")[t >= in_or & t <= out_or]
b[, n_art := sum(source == "有创动脉"), by = LOG_ID]
b <- b[(n_art >= 10 & source == "有创动脉") | (n_art < 10 & source == "无创袖带")]
b[, keep := is_map == max(is_map), by = .(LOG_ID, t)]
b <- b[keep == TRUE, .(map = median(map)), by = .(LOG_ID, t, out_or)]
setorder(b, LOG_ID, t)
b[, t_next := shift(t, type = "lead"), by = LOG_ID]
b[, t_stop := pmin(fifelse(is.na(t_next), out_or, t_next), t + 15 * 60, out_or)]
b[, dur := pmax(as.numeric(difftime(t_stop, t, units = "mins")), 0)]
if (cov_g >= 0.5) {
  rel2 <- merge(b, bm2, by = "LOG_ID")[, .(rel2_min = sum(dur[map < 0.8 * base2])), by = LOG_ID]
  mg <- merge(m, merge(rel2, bm2, by = "LOG_ID"), by = "LOG_ID")
  q2 <- quantile(mg$base2, c(.25, .5, .75)); qr2 <- quantile(mg$rel2_min, c(.25, .5, .75))
  w(sprintf("基线 MAP 中位数 %.0f（IQR %.0f–%.0f）；暴露中位数 %.0f 分钟（IQR %.0f–%.0f），为 0 者 %s",
            q2[2], q2[1], q2[3], qr2[2], qr2[1], qr2[3], cnt_pct(sum(mg$rel2_min == 0), nrow(mg))))
  mg[, r10 := rel2_min / 10]; iq <- IQR(mg$rel2_min); mg[, riq := rel2_min / iq]
  r_G10 <- fit_lin(mg, expo = "r10"); r_Giq <- fit_lin(mg, expo = "riq")
  w("每 10 分钟 ", fmt_ci(r_G10), sprintf("；每 %.0f 分钟（IQR）", iq), fmt_ci(r_Giq))
  add_est("Exploratory: relative threshold, baseline >=2 h before OR entry (per IQR)", sprintf("per %.0f min (IQR)", iq), r_Giq, nrow(mg),
          "hypothesis-generating")
} else w("覆盖率 <50%，按预设规则不做该分析。")

# ============================================================
# D. 出血与输血
# ============================================================
w("\n## D. 术中出血与输血")
parts <- list.files(file.path(LOCAL_DIR, "flow_blood_parts"), pattern = "\\.parquet$", full.names = TRUE)
if (length(parts) < 19) {
  w("flowsheets 扫描尚未完成（", length(parts), "/19 个文件），本节跳过。")
} else {
  bl <- rbindlist(lapply(parts, function(p) as.data.table(read_parquet(p))), fill = TRUE)[LOG_ID %in% m$LOG_ID]
  bl[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]
  bl <- merge(bl, win, by = "LOG_ID")
  w("  -- 条目名称（FLO_NAME | FLO_DISPLAY_NAME）")
  w(table_text(safe_freq(paste(bl$FLO_NAME, "|", bl$FLO_DISPLAY_NAME), top = 30)))
  w("  -- RECORD_TYPE"); w(table_text(safe_freq(bl$RECORD_TYPE)))
  intra <- bl[t >= in_or & t <= out_or + 3600]   # 出室后 1 小时内补录也计入
  qbl <- intra[grepl("QBL|EBL|[Bb]lood [Ll]oss", FLO_DISPLAY_NAME)]
  qbl[, val := suppressWarnings(as.numeric(MEAS_VALUE))]
  w("  QBL/EBL 单位："); w(table_text(safe_freq(qbl$UNITS)))
  ebl <- qbl[!is.na(val) & val >= 0 & val <= 20000, .(ebl_ml = max(val)), by = LOG_ID]   # 记录多为累计值，取最大
  trans <- intra[grepl("Blood Administration", FLO_NAME) | grepl("[Tt]ransfus", FLO_DISPLAY_NAME), unique(LOG_ID)]
  cov_ebl <- nrow(ebl) / nrow(m)
  w("有术中出血量记录：", cnt_pct(nrow(ebl), nrow(m)), "；有术中输血记录：", cnt_pct(length(trans), nrow(m)))
  w("（输血按「有记录 = 输血」定义，无法区分「未输血」与「未记录」）")
  if (cov_ebl >= 0.8) {
    m <- merge(m, ebl, by = "LOG_ID", all.x = TRUE)
    m[, log_ebl := log1p(ebl_ml)]; m[, transfused := as.integer(LOG_ID %in% trans)]
    md <- m[!is.na(log_ebl)]
    q <- quantile(md$ebl_ml, c(.25, .5, .75))
    w(sprintf("出血量中位数 %.0f mL（IQR %.0f–%.0f）", q[2], q[1], q[3]))
    r_D0 <- fit_lin(md); r_D <- fit_lin(md, c("log_ebl", "transfused"))
    w("同一子集不加：", fmt_ci(r_D0))
    w("加入 log(1+出血量) 与是否输血：", fmt_ci(r_D), "；OR 变化 ", pct_change(r_D0, r_D))
    w("注意：出血与输血可能位于低血压与结局之间的路径上（中介），校正后可能低估总效应，解读需谨慎。")
    add_est("+ blood loss and transfusion (possible mediators)", "per 10 min", r_D, nrow(md), "possible mediators")
  } else w("出血量覆盖率 <80%，按预设规则不加入模型。")
}

# ============================================================
# F. 选择偏倚：纳入 vs 因血压数据不足被排除
# ============================================================
w("\n## F. 纳入分析者与因术中血压数据不足被排除者的比较")
expo <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), colClasses = list(character = "LOG_ID"))
ex <- merge(cand, info[, .(LOG_ID, BIRTH_DATE, SEX, ASA_RATING_C, PRIMARY_PROCEDURE_NM, in_or, out_or)], by = "LOG_ID")
ex <- merge(ex, expo[, .(LOG_ID, adequate = as.logical(adequate) %in% TRUE)], by = "LOG_ID", all.x = TRUE)
ex[is.na(adequate), adequate := FALSE]
ex[, age := suppressWarnings(as.numeric(BIRTH_DATE))]
ex <- ex[(age >= 18) %in% TRUE & adequate == FALSE]
ex <- merge(ex, unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, proc_group)]), by = "LOG_ID")
ex[, `:=`(female = as.integer(SEX == "Female"), asa = suppressWarnings(as.integer(as.numeric(ASA_RATING_C))),
          mis = as.integer(grepl("LAPAROSCOP|ROBOT", toupper(PRIMARY_PROCEDURE_NM)) & !grepl("LAPAROTOMY", toupper(PRIMARY_PROCEDURE_NM))),
          case_min = as.numeric(difftime(out_or, in_or, units = "mins")))]
ex[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
ex[, proc := factor(proc_group, levels = levels(a$proc))]
cmp <- rbind(m[, .(grp = "included", age, female, asa3, proc, mis, case_min)],
             ex[, .(grp = "excluded", age, female, asa3, proc, mis, case_min)])
smd_c <- function(x, g) { a1 <- x[g == "included"]; a0 <- x[g == "excluded"]
  (mean(a1, na.rm = TRUE) - mean(a0, na.rm = TRUE)) / sqrt((var(a1, na.rm = TRUE) + var(a0, na.rm = TRUE)) / 2) }
smd_b <- function(x, g) { p1 <- mean(x[g == "included"], na.rm = TRUE); p0 <- mean(x[g == "excluded"], na.rm = TRUE)
  s <- sqrt((p1 * (1 - p1) + p0 * (1 - p0)) / 2); if (s == 0) 0 else (p1 - p0) / s }
SEL <- list()
add_sel <- function(var, lab, type) {
  x <- cmp[[var]]; g <- cmp$grp
  if (type == "cont") {
    cell <- function(k) { q <- quantile(x[g == k], c(.25, .5, .75), na.rm = TRUE); sprintf("%.0f (%.0f–%.0f)", q[2], q[1], q[3]) }
    SEL[[length(SEL) + 1]] <<- data.table(var = lab, level = "", inc_n = NA, inc = cell("included"), exc_n = NA, exc = cell("excluded"),
                                          smd = smd_c(x, g), miss_exc = sum(is.na(x[g == "excluded"])))
  } else for (lv in if (type == "bin") 1 else levels(x)) {
    xi <- as.integer(x == lv)
    SEL[[length(SEL) + 1]] <<- data.table(var = lab, level = if (type == "bin") "" else lv,
      inc_n = sum(xi[g == "included"], na.rm = TRUE), inc = NA_character_, exc_n = sum(xi[g == "excluded"], na.rm = TRUE),
      exc = NA_character_, smd = smd_b(xi, g), miss_exc = sum(is.na(xi[g == "excluded"])))
  }
}
add_sel("age", "Age, years, median (IQR)", "cont"); add_sel("female", "Female", "bin")
add_sel("asa3", "ASA physical status", "cat"); add_sel("proc", "Procedure", "cat")
add_sel("mis", "Laparoscopic or robotic", "bin"); add_sel("case_min", "Case duration, min, median (IQR)", "cont")
SEL <- rbindlist(SEL)
n_inc <- nrow(m); n_exc <- nrow(ex)
SEL[, `:=`(N_included = n_inc, N_excluded = n_exc)]
fwrite(SEL, file.path(LOCAL_DIR, "selection_table_exact.csv"))     # 精确人数：只供 07 写入 manuscript/
w("被排除手术 ", fmt_n(n_exc), " 台；纳入 ", fmt_n(n_inc), " 台。各变量 SMD（纳入 − 排除）：")
w(table_text(SEL[, .(变量 = var, 水平 = level, SMD = round(smd, 2))]))
w("被排除者手术时长缺失（无手术室进出时间）：", cnt_pct(sum(is.na(ex$case_min)), n_exc))

# ============================================================
# B. 规格曲线尺度统一（最耗时，放最后）
# ============================================================
w("\n## B. 规格曲线尺度统一（连续暴露每 IQR；二分暴露单列）")
X <- model.matrix(as.formula(paste("~", paste(COVS, collapse = " + "))), data = m)
y_obs <- m$primary; ids <- m$LOG_ID
engine_rd <- function(rng, carry) {
  bb <- merge(bp[map >= rng[1] & map <= rng[2]], win, by = "LOG_ID")[t >= in_or & t <= out_or]
  bb[, n_art := sum(source == "有创动脉"), by = LOG_ID]
  bb <- bb[(n_art >= 10 & source == "有创动脉") | (n_art < 10 & source == "无创袖带")]
  bb[, keep := is_map == max(is_map), by = .(LOG_ID, t)]
  bb <- bb[keep == TRUE, .(map = median(map)), by = .(LOG_ID, t, out_or)]
  setorder(bb, LOG_ID, t)
  bb[, t_next := shift(t, type = "lead"), by = LOG_ID]
  bb[, t_stop := pmin(fifelse(is.na(t_next), out_or, t_next), t + carry * 60, out_or)]
  bb[, dur := pmax(as.numeric(difftime(t_stop, t, units = "mins")), 0)]
  bb[, .(LOG_ID, map, dur)]
}
THR <- list(abs55 = 55, abs60 = 60, abs65 = 65, abs70 = 70, rel20 = 0.8, rel30 = 0.7)
RNG <- list(loose = c(20, 200), strict = c(40, 160)); CARRY <- c(c5 = 5, c15 = 15)
SRC <- c("all", "invasive", "noninvasive"); METRIC <- c("minutes", "auc", "twa", "any5")
expo_l <- list()
for (rn in names(RNG)) for (cn in names(CARRY)) {
  rd <- engine_rd(RNG[[rn]], CARRY[[cn]])
  bmx <- merge(bp[RECORD_TYPE == "PRE-OP" & map >= RNG[[rn]][1] & map <= RNG[[rn]][2]], win, by = "LOG_ID")[
    t <= in_or & t >= in_or - 24 * 3600, .(base_map = median(map)), by = LOG_ID]
  for (tn in names(THR)) {
    thr_dt <- if (startsWith(tn, "abs")) data.table(LOG_ID = unique(rd$LOG_ID), thr = THR[[tn]]) else bmx[, .(LOG_ID, thr = THR[[tn]] * base_map)]
    x <- merge(rd, thr_dt, by = "LOG_ID")[, .(minutes = sum(dur[map < thr]), auc = sum(pmax(thr - map, 0) * dur), tot = sum(dur)), by = LOG_ID]
    x[, `:=`(twa = auc / tot, any5 = as.integer(minutes >= 5))]
    for (me in METRIC) expo_l[[paste(tn, me, rn, cn, sep = "|")]] <- x[[me]][match(ids, x$LOG_ID)]
  }
}
specs <- CJ(thr = names(THR), metric = METRIC, src = SRC, rng = names(RNG), carry = names(CARRY), model = c("logit", "ipw"), sorted = FALSE)
specs[, family := fifelse(model == "logit" & metric != "any5", "continuous (per IQR)", "binary")]
src_rows <- list(all = rep(TRUE, nrow(m)), invasive = m$bp_source == "有创动脉", noninvasive = m$bp_source == "无创袖带")
prep <- vector("list", nrow(specs)); specs[, scale_note := ""]
for (i in seq_len(nrow(specs))) {
  s <- specs[i]
  x <- expo_l[[paste(s$thr, s$metric, s$rng, s$carry, sep = "|")]]
  rows <- which(src_rows[[s$src]] & !is.na(x))
  Xs <- X[rows, , drop = FALSE]; Xs <- Xs[, c(TRUE, apply(Xs[, -1, drop = FALSE], 2, var) > 0), drop = FALSE]
  xr <- x[rows]
  if (s$model == "logit") {
    if (s$metric == "any5") z <- xr else {
      u <- IQR(xr); if (u == 0) { u <- sd(xr); specs[i, scale_note := "SD (IQR = 0)"] }
      z <- xr / u }
    prep[[i]] <- list(rows = rows, D = cbind(Xs, z = z), ok = length(unique(z)) > 1, type = "logit")
  } else {
    cutv <- quantile(xr, 0.67, names = FALSE)
    e <- if (cutv == 0) as.integer(xr > 0) else as.integer(xr >= cutv)
    ok <- length(unique(e)) > 1; wts <- NULL
    if (ok) { ps <- glm.fit(Xs, e, family = binomial())$fitted.values; wts <- e / ps + (1 - e) / (1 - ps) }
    prep[[i]] <- list(rows = rows, D = cbind(1, e = e), w = wts, ok = ok, type = "ipw")
  }
}
est_logit <- function(D, y) { f <- suppressWarnings(glm.fit(D, y, family = binomial()))
  r <- f$rank; piv <- f$qr$pivot[seq_len(r)]; V <- chol2inv(f$qr$qr[seq_len(r), seq_len(r), drop = FALSE])
  j <- which(colnames(D)[piv] == "z"); if (!length(j)) return(c(NA, NA)); c(f$coefficients["z"], sqrt(V[j, j])) }
est_ipw <- function(D, y, wts) { f <- suppressWarnings(glm.fit(D, y, weights = wts, family = quasibinomial()))
  mu <- f$fitted.values; A <- crossprod(D, D * (wts * mu * (1 - mu))); U <- D * (wts * (y - mu))
  Ai <- tryCatch(solve(A), error = function(e) NULL); if (is.null(Ai)) return(c(NA, NA))
  V <- Ai %*% crossprod(U) %*% Ai; c(f$coefficients[2], sqrt(V[2, 2])) }
run_specs <- function(y) t(vapply(prep, function(p) { if (!p$ok) return(c(NA_real_, NA_real_)); yy <- y[p$rows]
  if (p$type == "logit") est_logit(p$D, yy) else est_ipw(p$D, yy, p$w) }, numeric(2)))
stats_of <- function(es, idx) { ok <- idx & !is.na(es[, 1]) & !is.na(es[, 2]) & es[, 2] > 0
  b <- es[ok, 1]; z <- b / es[ok, 2]; med <- median(b); dom <- sign(med)
  c(median = med, n_sig = sum(abs(z) > 1.96 & sign(z) == dom), stouffer = sum(z) / sqrt(length(z)), k = length(z)) }
fam <- list(all = rep(TRUE, nrow(specs)), cont = specs$family != "binary", bin = specs$family == "binary")
obs <- run_specs(y_obs)
specs[, `:=`(est = obs[, 1], se = obs[, 2])]
specs[, `:=`(or = exp(est), lo = exp(est - 1.96 * se), hi = exp(est + 1.96 * se), p = 2 * pnorm(-abs(est / se)))]
S_obs <- lapply(fam, function(ix) stats_of(obs, ix))
p_hat <- glm.fit(X, y_obs, family = binomial())$fitted.values
set.seed(SEED)
S_null <- lapply(fam, function(ix) matrix(NA_real_, N_NULL, 4))
for (r in seq_len(N_NULL)) {
  es <- run_specs(rbinom(length(p_hat), 1, p_hat))
  for (k in names(fam)) S_null[[k]][r, ] <- stats_of(es, fam[[k]])
}
pv <- function(k) { so <- S_obs[[k]]; sn <- S_null[[k]]
  c(p_med = (sum(abs(sn[, 1]) >= abs(so["median"])) + 1) / (N_NULL + 1),
    p_sig = (sum(sn[, 2] >= so["n_sig"]) + 1) / (N_NULL + 1),
    p_z = (sum(abs(sn[, 3]) >= abs(so["stouffer"])) + 1) / (N_NULL + 1)) }
tabB <- rbindlist(lapply(names(fam), function(k) { so <- S_obs[[k]]; p <- pv(k)
  data.table(规格组 = c(all = "全部（混合尺度）", cont = "连续暴露（每 IQR）", bin = "二分暴露")[k], 规格数 = so["k"],
             中位OR = sprintf("%.2f", exp(so["median"])), P中位 = fmt_p(p["p_med"]),
             同向显著 = sprintf("%d (%.0f%%)", so["n_sig"], 100 * so["n_sig"] / so["k"]), P显著 = fmt_p(p["p_sig"]),
             合并Z = sprintf("%.2f", so["stouffer"]), PZ = fmt_p(p["p_z"])) }))
w("零分布模拟 ", N_NULL, " 次（参数化自助法）")
w(table_text(tabB))
# 2026-10-10：原来把重算前的数字写死在这里，删除年份后已过时；改为引用 05 的报告
w("重算前（05，连续暴露按标准差）的结果见 output_safe/05_speccurve.txt")
fwrite(rbindlist(lapply(names(fam), function(k) { so <- S_obs[[k]]; p <- pv(k)
  data.table(family = k, k = so["k"], median_or = exp(so["median"]), p_median = p["p_med"], n_sig = so["n_sig"],
             p_nsig = p["p_sig"], stouffer_z = so["stouffer"], p_z = p["p_z"], n_null = N_NULL, seed = SEED) })),
  file.path(OUT_DIR, "tables", "05d_speccurve_summary.csv"))
w("说明：P 值、显著个数和合并 Z 只取决于 z 统计量，不受暴露单位影响；改变尺度只影响 OR 的大小与「中位 OR」检验。")
if (any(specs$scale_note != "")) w("IQR 为 0、改用标准差的规格数：", sum(specs$scale_note != ""))
fwrite(specs, file.path(OUT_DIR, "05d_speccurve_specs.csv"))
fwrite(rbindlist(EST), file.path(OUT_DIR, "tables", "05d_estimates.csv"))
w("\n完成。")
rep_$close()
