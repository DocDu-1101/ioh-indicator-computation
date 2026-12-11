# ============================================================
# 第 5b 步：事后补充分析（方案冻结后、看到 05 真实结果后决定）
# 全部条目见 deviations.md「冻结后的事后补充」。地位低于预设分析，主分析结果不变。
#   1. 熵平衡（ebal）：MAP<65 ≥15 vs <15 分钟
#   2. 阴性对照暴露：MAP 65–100 mmHg 的累计分钟数
#   3. E 值：IQR 对比与 60 vs 0 分钟对比
#   4. 相对阈值（较术前基线下降 ≥20%）：按 IQR 报告，并描述分布
#   5. 标准化绝对风险（g 计算，1000 次自助法）
# 输出：output_safe/05b_posthoc.txt
# ============================================================
source("config.R")
suppressPackageStartupMessages({ library(rms); library(arrow); library(WeightIt); library(cobalt) })
options(arrow.use_threads = FALSE)
SEED <- 20261009
N_BOOT <- 1000

rep_ <- open_report(file.path(OUT_DIR, "05b_posthoc.txt"))
w <- rep_$w
w("事后补充分析    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
w("以下全部为方案冻结后、看到主分析结果后决定的事后分析（见 deviations.md），地位低于预设分析。")

# ---------- 数据准备（与 05_main_analysis.R 相同） ----------
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
a <- merge(a, cand, by = "LOG_ID")
info <- fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM"),
              colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
info <- unique(info, by = "LOG_ID")[LOG_ID %in% a$LOG_ID]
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
fmt_or <- function(or, lo, hi, p = NA) sprintf("%.2f（95%% CI %.2f–%.2f）%s", or, lo, hi,
                                               ifelse(is.na(p), "", paste0("，P = ", fmt_p(p))))
glm_or <- function(g, term) {
  b <- unname(coef(g)[term]); se <- unname(sqrt(diag(vcov(g)))[term])
  c(or = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se), p = 2 * pnorm(-abs(b / se)))
}
EST <- list()
add_est <- function(label, unit, or, lo, hi, p, note = "")
  EST[[length(EST) + 1]] <<- data.table(section = "posthoc", label = label, unit = unit, or = unname(or),
                                        lo = unname(lo), hi = unname(hi), p = unname(p), note = note)
cnt_pct <- function(n1, n) if (n1 < MIN_CELL) "<11" else if (n - n1 < MIN_CELL) paste0("≥", n - (MIN_CELL - 1)) else
  sprintf("%s (%.1f%%)", fmt_n(n1), 100 * n1 / n)

# 一致性核对：与 05 的主结果应完全相同
r_lin <- glm_or(glm(fml("primary", "x10"), data = m, family = binomial), "x10")
w("\n核对（应与 05 一致）：n = ", fmt_n(nrow(m)), "，每 10 分钟 OR ", fmt_or(r_lin["or"], r_lin["lo"], r_lin["hi"], r_lin["p"]))

# ---------- 1. 熵平衡 ----------
w("\n## 1. 熵平衡（ebal，ATE）：MAP<65 ≥15 vs <15 分钟")
m[, expo15 := as.integer(min_below65 >= 15)]
W2 <- weightit(as.formula(paste("expo15 ~", paste(COVS, collapse = " + "))), data = m, method = "ebal", estimand = "ATE")
bt2 <- bal.tab(W2, un = TRUE, stats = c("m", "v"), binary = "std", continuous = "std")
B <- bt2$Balance[rownames(bt2$Balance) != "prop.score", ]
bal <- data.table(协变量 = rownames(B), SMD加权前 = round(B$Diff.Un, 3), SMD加权后 = round(B$Diff.Adj, 3),
                  方差比加权前 = round(B$V.Ratio.Un, 2), 方差比加权后 = round(B$V.Ratio.Adj, 2))
w(table_text(bal))
w(sprintf("加权后最大 |SMD| = %.3f（熵平衡按构造使均值精确相等，所以另报方差比；方差比接近 1 表示分布离散程度也相近）",
          max(abs(B$Diff.Adj), na.rm = TRUE)))
ess2 <- summary(W2)$effective.sample.size
w("有效样本量（加权后）：", paste(sprintf("%s %.0f", colnames(ess2), ess2["Weighted", ]), collapse = "；"))
fw2 <- glm_weightit(primary ~ expo15, data = m, weightit = W2, family = binomial)
b2 <- coef(fw2)["expo15"]; se2 <- sqrt(diag(vcov(fw2)))["expo15"]
w("加权 OR：", fmt_or(exp(b2), exp(b2 - 1.96 * se2), exp(b2 + 1.96 * se2), 2 * pnorm(-abs(b2 / se2))))
add_est("Entropy balancing, >=15 vs <15 min", ">=15 vs <15 min", exp(b2), exp(b2 - 1.96 * se2), exp(b2 + 1.96 * se2), 2 * pnorm(-abs(b2 / se2)))

# ---------- 暴露引擎（与 05 相同） ----------
bp <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), pattern = "\\.parquet$", full.names = TRUE),
                       function(p) as.data.table(read_parquet(p))), fill = TRUE)
bp <- bp[LOG_ID %in% m$LOG_ID]
nm <- bp$FLO_DISPLAY_NAME
bp[, is_map  := grepl("MAP", nm)]
bp[, is_pair := !is_map & grepl("^BP$|^NIBP$|BP \\(ART\\)|BP-ART", nm)]
bp[, source  := fifelse(grepl("ART|A-line", nm, ignore.case = TRUE), "有创动脉", "无创袖带")]
bp <- bp[is_map | is_pair]
v <- bp$MEAS_VALUE
sys <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*/.*$", "\\1", v)))
dia <- suppressWarnings(as.numeric(sub("^.*/\\s*([0-9.]+)\\s*$", "\\1", v)))
bp[, map := fifelse(is_map, suppressWarnings(as.numeric(v)), fifelse(grepl("/", v) & sys > dia, (sys + 2 * dia) / 3, NA_real_))]
bp[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]
bp <- bp[!is.na(map) & !is.na(t), .(LOG_ID, RECORD_TYPE, t, map, is_map, source)]
win <- m[, .(LOG_ID, in_or, out_or)]
b <- merge(bp[map >= 20 & map <= 200], win, by = "LOG_ID")[t >= in_or & t <= out_or]
b[, n_art := sum(source == "有创动脉"), by = LOG_ID]
b <- b[(n_art >= 10 & source == "有创动脉") | (n_art < 10 & source == "无创袖带")]
b[, keep := is_map == max(is_map), by = .(LOG_ID, t)]
b <- b[keep == TRUE, .(map = median(map)), by = .(LOG_ID, t, out_or)]
setorder(b, LOG_ID, t)
b[, t_next := shift(t, type = "lead"), by = LOG_ID]
b[, t_stop := pmin(fifelse(is.na(t_next), out_or, t_next), t + 15 * 60, out_or)]
b[, dur := pmax(as.numeric(difftime(t_stop, t, units = "mins")), 0)]

# ---------- 2. 阴性对照暴露 ----------
w("\n## 2. 阴性对照暴露：术中 MAP 在 65–100 mmHg 之间的累计分钟数（与主模型相同的协变量）")
nc <- b[, .(nc_min = sum(dur[map >= 65 & map <= 100]), chk65 = sum(dur[map < 65])), by = LOG_ID]
m <- merge(m, nc, by = "LOG_ID", all.x = TRUE)
w(sprintf("核对：重算的 MAP<65 分钟与主暴露最大绝对差 = %.3f", max(abs(m$chk65 - m$min_below65), na.rm = TRUE)))
q <- quantile(m$nc_min, c(.25, .5, .75), na.rm = TRUE)
w(sprintf("阴性对照暴露分布：中位数 %.0f 分钟（IQR %.0f–%.0f）；与手术时长的 Spearman 相关 = %.2f；与 MAP<65 分钟的 Spearman 相关 = %.2f",
          q[2], q[1], q[3], cor(m$nc_min, m$case_min, method = "spearman", use = "complete.obs"),
          cor(m$nc_min, m$min_below65, method = "spearman", use = "complete.obs")))
iqr_nc <- IQR(m$nc_min, na.rm = TRUE)
m[, nc_s := nc_min / iqr_nc]
r_nc <- glm_or(glm(fml("primary", "nc_s"), data = m, family = binomial), "nc_s")
w(sprintf("每 %.0f 分钟（IQR）OR：%s", iqr_nc, fmt_or(r_nc["or"], r_nc["lo"], r_nc["hi"], r_nc["p"])))
add_est("Negative control: minutes with MAP 65-100", sprintf("per %.0f min (IQR)", iqr_nc), r_nc["or"], r_nc["lo"], r_nc["hi"], r_nc["p"])
w("解读提示：阴性对照暴露在理论上不应影响结局；若校正后仍有关联，提示模型对手术时长等因素的校正不充分。")

# ---------- 3. E 值 ----------
w("\n## 3. E 值（常见结局，OR→RR 按 rare = FALSE 换算）")
f_main <- lrm(fml("primary", "rcs(min_below65, 3)"), data = m, x = TRUE, y = TRUE)
qq <- quantile(m$min_below65, c(.25, .75), names = FALSE)
ev_line <- function(lab, or, lo, hi) {
  e <- EValue::evalues.OR(or, lo, hi, rare = FALSE)
  ci_e <- e["E-values", c("lower", "upper")]
  w(sprintf("%s：OR %s；E 值 点估计 %.2f，置信区间端点 %s", lab, fmt_or(or, lo, hi), e["E-values", "point"],
            ifelse(all(is.na(ci_e)), "1（区间含 1）", sprintf("%.2f", max(ci_e, na.rm = TRUE)))))
}
ev_line("每 10 分钟（线性模型，同 05）", r_lin["or"], r_lin["lo"], r_lin["hi"])
ct <- contrast(f_main, list(min_below65 = qq[2]), list(min_below65 = qq[1]))
ev_line(sprintf("IQR 对比 %.0f vs %.0f 分钟（样条模型）", qq[2], qq[1]), exp(ct$Contrast), exp(ct$Lower), exp(ct$Upper))
ct <- contrast(f_main, list(min_below65 = 60), list(min_below65 = 0))
ev_line("60 vs 0 分钟（样条模型）", exp(ct$Contrast), exp(ct$Lower), exp(ct$Upper))

# ---------- 4. 相对阈值 ----------
w("\n## 4. 相对阈值：较术前基线 MAP 下降 ≥20% 的累计分钟数")
bm <- merge(bp[RECORD_TYPE == "PRE-OP" & map >= 20 & map <= 200], win, by = "LOG_ID")[
  t <= in_or & t >= in_or - 24 * 3600, .(base_map = median(map)), by = LOG_ID]
rel <- merge(b, bm, by = "LOG_ID")[, .(rel20_min = sum(dur[map < 0.8 * base_map])), by = LOG_ID]
m <- merge(m, rel, by = "LOG_ID", all.x = TRUE)
m <- merge(m, bm, by = "LOG_ID", all.x = TRUE)
mr <- m[!is.na(rel20_min)]
qb <- quantile(mr$base_map, c(.1, .25, .5, .75, .9))
w(sprintf("有术前基线者 %s 台；术前基线 MAP（mmHg）：P10 %.0f，P25 %.0f，中位 %.0f，P75 %.0f，P90 %.0f",
          fmt_n(nrow(mr)), qb[1], qb[2], qb[3], qb[4], qb[5]))
qr <- quantile(mr$rel20_min, c(.25, .5, .75))
w(sprintf("暴露分布：中位数 %.0f 分钟（IQR %.0f–%.0f）；为 0 者 %s", qr[2], qr[1], qr[3], cnt_pct(sum(mr$rel20_min == 0), nrow(mr))))
iqr_r <- IQR(mr$rel20_min); unit_lab <- "IQR"
if (iqr_r == 0) { iqr_r <- sd(mr$rel20_min); unit_lab <- "SD（IQR 为 0）" }
mr[, rs := rel20_min / iqr_r]
r_r <- glm_or(glm(fml("primary", "rs"), data = mr, family = binomial), "rs")
w(sprintf("每 %.0f 分钟（%s）OR：%s（尺度变化不改变 P 值）", iqr_r, unit_lab, fmt_or(r_r["or"], r_r["lo"], r_r["hi"], r_r["p"])))
add_est("Relative: >=20% below baseline (per IQR)", sprintf("per %.0f min (IQR)", iqr_r), r_r["or"], r_r["lo"], r_r["hi"], r_r["p"])

# ---------- 5. g 计算：标准化绝对风险 ----------
w("\n## 5. 标准化绝对风险（g 计算；主样条模型，节点固定；", N_BOOT, " 次自助法百分位 CI）")
knots <- f_main$Design$parms$min_below65
form_g <- as.formula(paste("primary ~ rcs(min_below65, knots) +", paste(COVS, collapse = " + ")))
X_LEVELS <- c(0, 15, 30, 60)
gcomp <- function(d) {
  f <- suppressWarnings(glm(form_g, data = d, family = binomial))
  pr <- function(x) { nd <- copy(d); nd[, min_below65 := x]; mean(suppressWarnings(predict(f, nd, type = "response"))) }
  risk <- sapply(X_LEVELS, pr)
  nd <- copy(d); nd[, min_below65 := min_below65 + 10]
  ame <- mean(suppressWarnings(predict(f, nd, type = "response")) - suppressWarnings(predict(f, d, type = "response")))
  c(risk, risk[-1] - risk[1], ame)
}
est <- gcomp(m)
set.seed(SEED)
boot <- t(replicate(N_BOOT, gcomp(m[sample(.N, replace = TRUE)])))
ci <- apply(boot, 2, quantile, c(.025, .975))
labs <- c(sprintf("平均风险：所有人 %d 分钟", X_LEVELS), sprintf("风险差：%d vs 0 分钟", X_LEVELS[-1]), "平均边际风险差：每增加 10 分钟")
w(table_text(data.table(指标 = labs, 估计 = sprintf("%.1f%%", 100 * est),
                        `95% CI` = sprintf("%.1f%% 至 %.1f%%", 100 * ci[1, ], 100 * ci[2, ]))))
w("（观察到的总体结局发生率：", sprintf("%.1f%%", 100 * mean(m$primary)), "）")
dir.create(file.path(OUT_DIR, "tables"), showWarnings = FALSE)
fwrite(rbindlist(EST), file.path(OUT_DIR, "tables", "05b_estimates.csv"))
fwrite(data.table(metric = c(sprintf("risk_%d", X_LEVELS), sprintf("rd_%d_vs_0", X_LEVELS[-1]), "ame_per10"),
                  est = est, lo = ci[1, ], hi = ci[2, ]), file.path(OUT_DIR, "tables", "05b_gcomp.csv"))

w("\n完成。")
rep_$close()
