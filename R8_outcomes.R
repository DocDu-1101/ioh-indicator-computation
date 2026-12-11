# ============================================================
# 投稿前审查 阶段 8：结局
# A. 出院时间字段、术后住院天数分布、≤0 天与极端值、死亡与出院去向的编码（描述）
# B. AKI 窗口核对（描述）
# C. 【post hoc，投稿前审查时新增，结果已知后制定；定义已于运行前写入 deviations.md（commit 166430a）】
#    排除肝胆组；P90 阈值；log(术后住院天数) 线性回归；Cox 比例风险（tt() 与分段）
# 只输出汇总：output_safe/R8_outcomes.txt、tables/R8_estimates.csv
# ============================================================
source("config.R")
need_pkgs(c("rms", "survival"))
suppressPackageStartupMessages({ library(rms); library(survival) })
rep_ <- open_report(file.path(OUT_DIR, "R8_outcomes.txt"))
w <- rep_$w
w("结局审计（投稿前审查阶段 8）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% a$LOG_ID]
info[, `:=`(adm = parse_dt(HOSP_ADMSN_TIME), disch = parse_dt(HOSP_DISCH_TIME), in_or = parse_dt(IN_OR_DTTM), out_or = parse_dt(OUT_OR_DTTM))]
a <- merge(a, info[, .(LOG_ID, adm, disch, in_or, out_or, DISCH_DISP, LOS)], by = "LOG_ID")

# ---------- A ----------
w("\n## A. 出院时间与住院天数")
w("出院时间字段：patient_information.HOSP_DISCH_TIME（医院出院时间）；术后住院 = HOSP_DISCH_TIME − OUT_OR_DTTM（出手术室）")
w("出院时间缺失：", fmt_n(sum(is.na(a$disch))), "；出院早于出手术室（术后住院 <0，04 中设为缺失）：", fmt_n(sum(a$disch < a$out_or, na.rm = TRUE)))
w("出院早于入院：", fmt_n(sum(a$disch < a$adm, na.rm = TRUE)), "；出手术室晚于出院：", fmt_n(sum(a$out_or > a$disch, na.rm = TRUE)))
pl <- a$post_los
q <- quantile(pl, c(0, .01, .05, .25, .5, .75, .95, .99, 1), na.rm = TRUE)
w("术后住院天数分位数：", paste(sprintf("%s=%.2f", c("min", "P1", "P5", "P25", "P50", "P75", "P95", "P99", "max"), q), collapse = " "))
w("术后住院 ≤0 天：", fmt_n(sum(pl <= 0, na.rm = TRUE)), "；<1 天：", fmt_n(sum(pl < 1, na.rm = TRUE)), "；>30 天：", fmt_n(sum(pl > 30, na.rm = TRUE)), "；>60 天：", fmt_n(sum(pl > 60, na.rm = TRUE)))
los_num <- suppressWarnings(as.numeric(a$LOS))
tot <- as.numeric(difftime(a$disch, a$adm, units = "days"))
w(sprintf("核对：MOVER 的 LOS 字段与「出院−入院」天数的相关 %.3f；LOS 中位 %.1f，出院−入院中位 %.1f；术后住院 > 出院−入院 的手术：%s",
          cor(los_num, tot, use = "complete.obs"), median(los_num, na.rm = TRUE), median(tot, na.rm = TRUE), fmt_n(sum(pl > tot + 1e-6, na.rm = TRUE))))
w("\n  -- 出院去向（DISCH_DISP）全部类别及归类（Home 开头 = 回家；Expired = 院内死亡；其余 = 非回家）")
dd0 <- a[, .N, by = DISCH_DISP][order(-N)]
dd0[, 归类 := fifelse(DISCH_DISP %in% "Expired", "院内死亡（主要结局；非回家出院分析中排除）",
                 fifelse(grepl("^Home", DISCH_DISP), "回家", fifelse(is.na(DISCH_DISP), "缺失", "非回家")))]
w(table_text(dd0[, .(出院去向 = fifelse(is.na(DISCH_DISP), "(缺失)", DISCH_DISP), 手术数 = fmt_n(N), 归类)]))
w("死亡编码：death = DISCH_DISP == \"Expired\"；院内死亡 ", fmt_n(sum(a$death)), " 例")

# ---------- B. AKI ----------
w("\n## B. AKI 窗口（代码核对，见 04 第 181–195、271–280 行）")
w("基线 = 入室前 30 天内（不含术中）最近一次肌酐，且 <4.0 mg/dL；48 小时 / 7 天窗口 = 出手术室后 (0, 48 h] / (0, 7 d]；",
  "绝对升高 ≥0.3 mg/dL（48 小时内最大值 − 基线）或 7 天内最大值 ≥1.5 倍基线；不使用尿量。")
ak <- a[aki_eval == 1]
w("AKI 可评估：", fmt_n(nrow(ak)), "；AKI ", fmt_n(sum(ak$aki == 1)), "；基线距入室（天）见 04 报告")

# ---------- C. post hoc ----------
w("\n## C. 【post hoc，投稿前审查时新增，结果已知后制定】")
a[, asa3 := factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
a[, proc := factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆"))]
a[, `:=`(log_dur = log(case_min), x10 = min_below65 / 10)]
COVS <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia")
EST <- list()
add <- function(lab, unit, r, n, ev, ps = NA, note = "") {
  w(sprintf("  %s：n = %s，事件 %s，%s %.2f（%.2f–%.2f），P = %.3f%s", lab, fmt_n(n), if (is.na(ev)) "—" else fmt_n(ev), unit, r[1], r[2], r[3], r[4],
            if (!is.na(ps)) sprintf("；样条整体 P = %.3f", ps) else ""))
  EST[[length(EST) + 1]] <<- data.table(section = "R8_posthoc", label = lab, unit = unit, or = r[1], lo = r[2], hi = r[3], p = r[4], n = n, events = ev,
                                        p_spline = ps, note = paste("post hoc (pre-submission review)", note)) }
ci <- function(b, se) c(exp(b), exp(b - 1.96 * se), exp(b + 1.96 * se), 2 * pnorm(-abs(b / se)))
logit_fit <- function(d, y = "primary") {
  d <- droplevels(d); g <- glm(as.formula(paste(y, "~ x10 +", paste(COVS, collapse = " + "))), data = d, family = binomial)
  assign("ddist", datadist(d), envir = .GlobalEnv); options(datadist = "ddist")
  f <- lrm(as.formula(paste(y, "~ rcs(min_below65, 3) +", paste(COVS, collapse = " + "))), data = d); an <- anova(f)
  list(r = ci(unname(coef(g)["x10"]), sqrt(vcov(g)["x10", "x10"])), ps = an[grep("^min_below65", rownames(an))[1], "P"], n = nrow(d), ev = sum(d[[y]])) }
f0 <- logit_fit(a); add("主模型（核对）", "OR per 10 min", f0$r, f0$n, f0$ev, f0$ps)
f1 <- logit_fit(a[proc_group != "肝胆"]); add("(1) 排除肝胆组", "OR per 10 min", f1$r, f1$n, f1$ev, f1$ps)
p90 <- a[!is.na(post_los), .(p90 = quantile(post_los, .9, names = FALSE)), by = los_grp]
a <- merge(a, p90, by = "los_grp")
a[, primary90 := fifelse(death == 1, 1L, as.integer(post_los > p90))]
w("  P90 阈值（天）：", paste(sprintf("%s %.1f", p90$los_grp, p90$p90), collapse = "；"))
f2 <- logit_fit(a[!is.na(primary90)], "primary90"); add("(2) 阈值改为各术式 P90", "OR per 10 min", f2$r, f2$n, f2$ev, f2$ps)
dl <- droplevels(a[death == 0 & !is.na(post_los) & post_los > 0])
gl <- lm(as.formula(paste("log(post_los) ~ x10 +", paste(COVS, collapse = " + "))), data = dl)
add("(3) log(术后住院天数) 线性回归（排除院内死亡）", "ratio of geometric means per 10 min",
    ci(unname(coef(gl)["x10"]), sqrt(vcov(gl)["x10", "x10"])), nrow(dl), NA)
w(sprintf("     残差 SD %.2f（log 尺度）；R² %.3f", sigma(gl), summary(gl)$r.squared))
# Cox
mt <- droplevels(a[!is.na(post_los) & post_los > 0])
mt[, status := fifelse(death == 1, 2L, 1L)]
fcs <- as.formula(paste("Surv(post_los, status == 1) ~ x10 +", paste(COVS, collapse = " + ")))
cs <- coxph(fcs, data = mt)
zp <- cox.zph(cs)
w(sprintf("\n  (4) 病因别 Cox（活着出院；死亡删失）：HR %.2f；比例风险检验 暴露 P = %.4f，全局 P = %.4f",
          exp(coef(cs)["x10"]), zp$table["x10", "p"], zp$table["GLOBAL", "p"]))
viol <- rownames(zp$table)[zp$table[, "p"] < 0.05 & rownames(zp$table) != "GLOBAL"]
w("     P <0.05 的项：", paste(viol, collapse = ", "))
ctt <- coxph(as.formula(paste("Surv(post_los, status == 1) ~ x10 + tt(x10) +", paste(COVS, collapse = " + "))),
             data = mt, tt = function(x, t, ...) x * log(t))
b <- coef(ctt)[c("x10", "tt(x10)")]; V <- vcov(ctt)[c("x10", "tt(x10)"), c("x10", "tt(x10)")]
w(sprintf("     tt() 模型：log HR = %.3f + %.3f × log(天)；交互 P = %.4f", b[1], b[2], 2 * pnorm(-abs(b[2] / sqrt(V[2, 2])))))
for (d0 in c(2, 5, 10)) { l <- c(1, log(d0)); est <- sum(l * b); se <- sqrt(drop(t(l) %*% V %*% l))
  add(sprintf("(4) Cox tt()：第 %d 天的出院 HR", d0), "HR per 10 min", ci(est, se), nrow(mt), sum(mt$status == 1), note = "HR<1 = slower discharge") }
mt[, ev := as.integer(status == 1)]
sp <- as.data.table(survSplit(as.data.frame(mt), cut = c(5, 10), end = "post_los", event = "ev", start = "tstart", episode = "seg"))
sp[, seg := factor(seg, levels = 1:3, labels = c("0-5", "5-10", ">10"))]
cpw <- coxph(as.formula(paste("Surv(tstart, post_los, ev) ~ x10:seg +", paste(COVS, collapse = " + "))), data = sp)
for (k in levels(sp$seg)) { nm <- paste0("x10:seg", k); add(sprintf("(4) Cox 分段：%s 天", k), "HR per 10 min",
  ci(unname(coef(cpw)[nm]), sqrt(vcov(cpw)[nm, nm])), uniqueN(sp[seg == k]$LOG_ID), sum(sp[seg == k]$ev), note = "HR<1 = slower discharge") }
w("     解读：HR <1 表示出院更慢。若早期 HR 明显 <1 而后期接近或 >1，说明低血压主要与「早出院的机会」降低有关，而不是整个住院期间恒定的效应。")
# (5) 数据质量：排除术后住院 <1 天（疑为出院时间错误；阈值不重算）——定义见 deviations.md（commit 3863171）
s1 <- a[post_los < 1]
w(sprintf("\n  (5) 术后住院 <1 天：%s 台；术后住院中位 %.1f 小时；入院到出院中位 %.1f 小时；出院去向为 Home Routine 的 %s",
          fmt_n(nrow(s1)), 24 * median(s1$post_los), median(as.numeric(difftime(s1$disch, s1$adm, units = "hours"))),
          fmt_n(sum(s1$DISCH_DISP %in% "Home Routine"))))
f5 <- logit_fit(a[!(post_los < 1) %in% TRUE]); add("(5) 排除术后住院 <1 天", "OR per 10 min", f5$r, f5$n, f5$ev, f5$ps)
fwrite(rbindlist(EST), file.path(OUT_DIR, "tables", "R8_estimates.csv"))
rep_$close()
