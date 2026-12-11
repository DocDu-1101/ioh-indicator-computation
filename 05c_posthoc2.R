# ============================================================
# 第 5c 步：第二批事后分析（方案冻结后、看到结果后决定；见 deviations.md）
#   A. 椎管内麻醉/硬膜外导管：覆盖率审计、定义、加入主模型
#   B. 术前基线 MAP 加入主模型；C. 两者同时加入
#   D. 时间-事件：活着出院为事件、院内死亡为竞争事件（病因别 Cox、Fine-Gray）
#   E. 主模型校准（rms::calibrate，自助法 200 次）与 Hosmer-Lemeshow 检验
#   F. 影响点（dfbetas）；G. 暴露在第 99 百分位截尾
# 输出：output_safe/05c_posthoc2.txt、tables/05c_estimates.csv、tables/05c_calibration.csv、05c_calibration_stats.csv
# ============================================================
source("config.R")
need_pkgs(c("cmprsk", "survival"))   # 2026-10-10：不再自动安装（见 config.R）
suppressPackageStartupMessages({ library(rms); library(arrow); library(survival); library(cmprsk) })
options(arrow.use_threads = FALSE)
SEED <- 20261009

rep_ <- open_report(file.path(OUT_DIR, "05c_posthoc2.txt"))
w <- rep_$w
w("第二批事后分析    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
w("以下全部为方案冻结后、看到主分析结果后决定的事后分析（见 deviations.md），地位低于预设分析。")

# ---------- 数据准备（与 05 / 05b 相同） ----------
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
a <- merge(a, cand, by = "LOG_ID")
info <- fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM", "PRIMARY_ANES_TYPE_NM"),
              colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)
info <- unique(info, by = "LOG_ID")[LOG_ID %in% a$LOG_ID]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
a <- merge(a, info[, .(LOG_ID, in_or, out_or, anes = PRIMARY_ANES_TYPE_NM)], by = "LOG_ID")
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
fmt_ci <- function(r, lab = "OR") sprintf("%s %.2f（95%% CI %.2f–%.2f），P = %s", lab, r["or"], r["lo"], r["hi"], fmt_p(r["p"]))
coef_or <- function(b, se) { b <- unname(b); se <- unname(se)
  c(or = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se), p = 2 * pnorm(-abs(b / se))) }
glm_or <- function(g, term) coef_or(unname(coef(g)[term]), unname(sqrt(diag(vcov(g)))[term]))
cnt_pct <- function(n1, n) if (n1 < MIN_CELL) "<11" else if (n - n1 < MIN_CELL) paste0("≥", n - (MIN_CELL - 1)) else
  sprintf("%s (%.1f%%)", fmt_n(n1), 100 * n1 / n)
EST <- list()
add_est <- function(label, unit, r, n = NA, note = "")
  EST[[length(EST) + 1]] <<- data.table(section = "posthoc2", label = label, unit = unit, or = unname(r["or"]),
                                        lo = unname(r["lo"]), hi = unname(r["hi"]), p = unname(r["p"]), n = n, note = note)
fit_lin <- function(d, extra = character(0), expo = "x10")
  glm_or(glm(fml("primary", expo, c(COVS, extra)), data = d, family = binomial), expo)
pct_change <- function(r0, r1) sprintf("%+.0f%%", 100 * (log(r1["or"]) - log(r0["or"])) / log(r0["or"]))

r_main <- fit_lin(m)
w("\n核对（应与 05 一致）：n = ", fmt_n(nrow(m)), "，每 10 分钟 ", fmt_ci(r_main))
w("「OR 变化」= 暴露 log OR 的相对变化百分比（相对于同一样本中不加该变量的模型）")

# ---------- A. 椎管内麻醉 / 硬膜外导管 ----------
w("\n## A. 椎管内麻醉或硬膜外导管")
w("  -- 覆盖率审计：PRIMARY_ANES_TYPE_NM（主麻醉方式）")
w(table_text(safe_freq(m$anes)))
w("主麻醉方式缺失：", cnt_pct(sum(is.na(m$anes)), nrow(m)))
lda <- fread(find_file("patient_lda"), select = c("MRN", "flo_meas_name", "Line_Group_Name", "placement_instant"),
             colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE)[MRN %in% m$MRN]
w("LDA 表中有任何记录的患者：", cnt_pct(uniqueN(lda$MRN), uniqueN(m$MRN)))
epi <- lda[grepl("EPIDURAL", flo_meas_name, ignore.case = TRUE) | grepl("Epidural", Line_Group_Name, ignore.case = TRUE)]
w("  -- 硬膜外类 LDA 记录的类别（flo_meas_name × Line_Group_Name）")
w(table_text(safe_freq(paste(epi$flo_meas_name, "|", epi$Line_Group_Name))))
epi[, t := parse_dt(placement_instant, "placement_instant")]
epi <- merge(epi, m[, .(MRN, LOG_ID, in_or, out_or)], by = "MRN")
w("硬膜外类记录放置时间缺失：", cnt_pct(sum(is.na(epi$t)), nrow(epi)), "（行）")
epi_ok <- epi[t >= in_or - 7 * 86400 & t <= out_or, unique(LOG_ID)]   # 入室前 7 天内至出室前放置
m[, neur_anes := as.integer(anes %in% c("Epidural", "Spinal", "Regional"))]
m[, neur_lda := as.integer(LOG_ID %in% epi_ok)]
m[, neuraxial := as.integer(neur_anes == 1 | neur_lda == 1)]
w("来源 1（主麻醉方式为 Epidural/Spinal/Regional）：", cnt_pct(sum(m$neur_anes), nrow(m)))
w("来源 2（入室前 7 天至出室前放置的硬膜外类导管）：", cnt_pct(sum(m$neur_lda), nrow(m)))
n_extra <- sum(m$neuraxial) - sum(m$neur_anes)
w("两者都有：", cnt_pct(sum(m$neur_anes & m$neur_lda), nrow(m)), "；合并定义（任一）：",
  if (n_extra < MIN_CELL) "与来源 1 相差 <11 例（不单列人数）" else cnt_pct(sum(m$neuraxial), nrow(m)))
w("注意：Regional 与「EPIDURAL/NERVE CATHETER」可能包含外周神经阻滞，存在误分类可能。")
r_A <- fit_lin(m, "neuraxial")
w("主模型 + 椎管内麻醉：每 10 分钟 ", fmt_ci(r_A), "；OR 变化 ", pct_change(r_main, r_A))
add_est("+ neuraxial anesthesia", "per 10 min", r_A, nrow(m))

# ---------- B. 术前基线 MAP ----------
w("\n## B. 术前基线 MAP（入室前 24 小时 PRE-OP MAP 中位数）")
bp <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), pattern = "\\.parquet$", full.names = TRUE),
                       function(p) as.data.table(read_parquet(p))), fill = TRUE)
bp <- bp[LOG_ID %in% m$LOG_ID & RECORD_TYPE == "PRE-OP"]
nm <- bp$FLO_DISPLAY_NAME; v <- bp$MEAS_VALUE
is_map <- grepl("MAP", nm); is_pair <- !is_map & grepl("^BP$|^NIBP$|BP \\(ART\\)|BP-ART", nm)
sys <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*/.*$", "\\1", v)))
dia <- suppressWarnings(as.numeric(sub("^.*/\\s*([0-9.]+)\\s*$", "\\1", v)))
bp[, map := fifelse(is_map, suppressWarnings(as.numeric(v)), fifelse(is_pair & grepl("/", v) & sys > dia, (sys + 2 * dia) / 3, NA_real_))]
bp[, t := parse_dt(RECORDED_TIME, "RECORDED_TIME")]
bm <- merge(bp[!is.na(map) & map >= 20 & map <= 200], m[, .(LOG_ID, in_or)], by = "LOG_ID")[
  t <= in_or & t >= in_or - 24 * 3600, .(base_map = median(map)), by = LOG_ID]
m <- merge(m, bm, by = "LOG_ID", all.x = TRUE)
mb <- m[!is.na(base_map)]
w("有基线 MAP：", cnt_pct(nrow(mb), nrow(m)), "；基线 MAP 中位数 ", sprintf("%.0f mmHg（IQR %.0f–%.0f）",
  median(mb$base_map), quantile(mb$base_map, .25), quantile(mb$base_map, .75)))
r_B0 <- fit_lin(mb); r_B <- fit_lin(mb, "base_map")
w("同一子集、不加基线 MAP：每 10 分钟 ", fmt_ci(r_B0))
w("同一子集、加基线 MAP（连续）：每 10 分钟 ", fmt_ci(r_B), "；OR 变化 ", pct_change(r_B0, r_B))
add_est("+ preoperative baseline MAP", "per 10 min", r_B, nrow(mb))

# ---------- C. 两者同时 ----------
w("\n## C. 同时加入椎管内麻醉与基线 MAP")
r_C <- fit_lin(mb, c("neuraxial", "base_map"))
w("每 10 分钟 ", fmt_ci(r_C), "；相对同一子集不加两者的 OR 变化 ", pct_change(r_B0, r_C))
add_est("+ neuraxial + baseline MAP", "per 10 min", r_C, nrow(mb))

# ---------- D. 时间-事件分析 ----------
w("\n## D. 时间-事件：活着出院为事件，院内死亡为竞争事件（时间起点 = 出手术室）")
mt <- m[!is.na(post_los) & post_los > 0]
mt[, status := fifelse(death == 1, 2L, 1L)]   # 所有人都有出院去向，无删失
n_d <- sum(mt$status == 2)
w("纳入 ", fmt_n(nrow(mt)), " 台；院内死亡 ", fmt_n(n_d), "，其余均为活着出院",
  if (n_d < MIN_CELL) "（不单列出院人数，避免相减得出死亡人数）" else paste0("（", fmt_n(nrow(mt) - n_d), "）"))
w("解读：风险比（HR）<1 表示出院速度更慢（恢复更差）。")
cs <- coxph(as.formula(paste("Surv(post_los, status == 1) ~", paste(c("x10", COVS), collapse = " + "))), data = mt)
r_cs <- coef_or(coef(cs)["x10"], sqrt(vcov(cs)["x10", "x10"]))
w("病因别 Cox（出院）：每 10 分钟 ", fmt_ci(r_cs, "HR"))
add_est("Cause-specific Cox for discharge alive (HR)", "per 10 min", r_cs, nrow(mt), "HR<1 = slower discharge")
zp <- cox.zph(cs)
w(sprintf("比例风险检验（Schoenfeld 残差）：暴露 P = %s；全局 P = %s", fmt_p(zp$table["x10", "p"]), fmt_p(zp$table["GLOBAL", "p"])))
viol <- rownames(zp$table)[zp$table[, "p"] < 0.05 & rownames(zp$table) != "GLOBAL"]
w("P <0.05 的项：", if (length(viol)) paste(viol, collapse = ", ") else "无")
Xfg <- model.matrix(as.formula(paste("~", paste(c("x10", COVS), collapse = " + "))), data = mt)[, -1]
fg <- crr(mt$post_los, mt$status, Xfg, failcode = 1, cencode = 0)
r_fg <- coef_or(fg$coef["x10"], sqrt(fg$var[which(colnames(Xfg) == "x10"), which(colnames(Xfg) == "x10")]))
w("Fine-Gray（出院的子分布风险）：每 10 分钟 ", fmt_ci(r_fg, "sHR"))
add_est("Fine-Gray for discharge alive (sHR)", "per 10 min", r_fg, nrow(mt), "sHR<1 = slower discharge")

# ---------- E. 校准 ----------
w("\n## E. 主模型校准（样条模型；自助法 200 次）")
f_main <- lrm(fml("primary", "rcs(min_below65, 3)"), data = m, x = TRUE, y = TRUE)
set.seed(SEED)
cal <- calibrate(f_main, B = 200)
p_hat <- predict(f_main, type = "fitted")
cal_at <- approx(cal[, "predy"], cal[, "calibrated.corrected"], xout = p_hat, rule = 2)$y   # 与 rms 的算法相同
err <- abs(cal_at - p_hat)
w(sprintf("校正过拟合后的校准误差：平均绝对误差 %.3f，第 90 百分位 %.3f，最大 %.3f（预测风险范围 %.2f–%.2f）",
          mean(err), quantile(err, .9), max(err), min(p_hat), max(p_hat)))
dir.create(file.path(OUT_DIR, "figures"), showWarnings = FALSE)
# 校准图（补充图 S1）自阶段 15 起由 06_figures.R 根据下方导出的 tables/05c_calibration.csv 绘制
p_hat <- predict(f_main, type = "fitted")
dec <- cut(p_hat, quantile(p_hat, 0:10 / 10), include.lowest = TRUE)
obs <- tapply(m$primary, dec, sum); expd <- tapply(p_hat, dec, sum); nn <- tapply(p_hat, dec, length)
hl <- sum((obs - expd)^2 / (expd * (1 - expd / nn)))
w(sprintf("Hosmer-Lemeshow：χ² = %.2f，自由度 8，P = %s（按预测风险十分位分组；分组明细含小格子，不输出）",
          hl, fmt_p(pchisq(hl, 8, lower.tail = FALSE))))
# 阶段 15：校准曲线导出为汇总表，供 06_figures.R 作补充图 S1（只含 rms::calibrate 的 50 个预测风险格点，不含患者行）
fwrite(data.table(predy = cal[, "predy"], apparent = cal[, "calibrated.orig"], corrected = cal[, "calibrated.corrected"]),
       file.path(OUT_DIR, "tables", "05c_calibration.csv"))
fwrite(data.table(B = 200, mae_corrected = mean(err), hl_chisq = hl, hl_df = 8, hl_p = pchisq(hl, 8, lower.tail = FALSE)),
       file.path(OUT_DIR, "tables", "05c_calibration_stats.csv"))
w("校准曲线：tables/05c_calibration.csv（补充图 S1 由 06_figures.R 绘制）")

# ---------- F. 影响点 ----------
w("\n## F. 影响点（线性模型中暴露系数的 dfbetas）")
g_lin <- glm(fml("primary", "x10"), data = m, family = binomial)
dfb <- dfbetas(g_lin)[, "x10"]
cut_dfb <- 2 / sqrt(nrow(m))
flag <- abs(dfb) > cut_dfb
w(sprintf("|dfbetas| 最大值 %.3f；超过 2/√n = %.3f 的病例 %s", max(abs(dfb)), cut_dfb, cnt_pct(sum(flag), nrow(m))))
r_F <- fit_lin(m[!flag])
w("去掉这些病例后：每 10 分钟 ", fmt_ci(r_F))
add_est("Excluding influential cases (|dfbetas| > 2/sqrt(n))", "per 10 min", r_F, sum(!flag))
r_F1 <- fit_lin(m[-which.max(abs(dfb))])
w("只去掉影响最大的 1 例：每 10 分钟 ", fmt_ci(r_F1))

# ---------- G. 截尾 ----------
w("\n## G. 暴露在第 99 百分位截尾（winsorize）")
p99 <- quantile(m$min_below65, 0.99, names = FALSE)
m[, x99 := pmin(min_below65, p99)]
m[, x99_10 := x99 / 10]
w(sprintf("P99 = %.0f 分钟；超过 P99 被截尾的病例 %s", p99, cnt_pct(sum(m$min_below65 > p99), nrow(m))))
r_G <- fit_lin(m, expo = "x99_10")
w("线性模型：每 10 分钟 ", fmt_ci(r_G))
add_est("Exposure winsorized at P99", "per 10 min", r_G, nrow(m))
dd <- datadist(m); options(datadist = "dd")
fG <- lrm(fml("primary", "rcs(x99, 3)"), data = m)
anG <- anova(fG)
w("样条模型：整体 P = ", fmt_p(anG[grep("^x99", rownames(anG))[1], "P"]), "；非线性 P = ", fmt_p(anG[grep("Nonlinear", rownames(anG))[1], "P"]))

fwrite(rbindlist(EST), file.path(OUT_DIR, "tables", "05c_estimates.csv"))
w("\n完成。")
rep_$close()
