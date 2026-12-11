# ============================================================
# 模块 D：E 值的基准比较（补充方案 §6）——默认试跑：结局整体随机打乱、数值遮蔽（U_outcome_guard.R）
# 对主模型中的每个测得协变量（二分化：连续变量按中位数；ASA 3–5 vs 1–2；术式组 非结直肠 vs 结直肠）：
#   与暴露的关联：≥15 vs <15 分钟的粗风险比 RR_EC；与结局的关联：修正 Poisson（log 链接）RR_CY，校正其余协变量与暴露（每 10 分钟）
#   两者都取 ≥1 的方向；偏倚因子 B = RR_EC × RR_CY / (RR_EC + RR_CY − 1)（Ding & VanderWeele）
#   与线性每 10 分钟 OR 及 60 vs 0 分钟对比的 E 值并列（EValue 包，结局非罕见：rare = FALSE）
# E 值不被解读为排除了混杂。
# ============================================================
source("config.R")
need_pkgs(c("rms", "EValue"))
suppressPackageStartupMessages(library(rms))
source("U_vitaldb_prep.R")
source("U_outcome_guard.R")
options(width = 200)
source("U_retry.R")
# 原有的 retry()（3 次后停止）改用共用的 retry_or_stop()：同样最多 3 次、3 次失败停止，另恢复 .Random.seed 并累计重试统计
retry <- function(f) retry_or_stop(f)
mdt <- function(d) { cols <- names(d); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                                          apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }

bench <- function(d, xvar, covs, bin_def, label) {
  d <- d[complete.cases(d[, c("primary", xvar, covs), with = FALSE])]
  d[, xx := get(xvar)]
  KN <<- Hmisc::rcspline.eval(MOVER_X, nk = 3, knots.only = TRUE)   # 全局：rms 在全局环境中求值 rcs()
  dd <<- datadist(as.data.frame(d[, c("xx", covs), with = FALSE])); options(datadist = "dd")
  f <- retry(function() lrm(as.formula(paste("primary ~ rcs(xx, KN) +", paste(covs, collapse = " + "))), data = d, x = TRUE, y = TRUE))
  ct <- retry(function() contrast(f, list(xx = 60), list(xx = 0)))
  g <- retry(function() glm(as.formula(paste("primary ~ I(xx / 10) +", paste(covs, collapse = " + "))), data = d, family = binomial))
  b <- coef(summary(g))[2, 1:2]
  ev_lin <- suppressMessages(EValue::evalues.OR(exp(b[1]), exp(b[1] - 1.96 * b[2]), exp(b[1] + 1.96 * b[2]), rare = FALSE))
  ev_60 <- suppressMessages(EValue::evalues.OR(exp(ct$Contrast), exp(ct$Lower), exp(ct$Upper), rare = FALSE))
  d[, E := as.integer(xx >= 15)]
  rows <- rbindlist(lapply(names(bin_def), function(cn) {
    d[, C := as.integer(eval(bin_def[[cn]]))]
    if (length(unique(d$C)) < 2) return(NULL)
    rr_ec <- mean(d$E[d$C == 1]) / mean(d$E[d$C == 0])
    others <- setdiff(names(bin_def), cn)
    pf <- retry(function() glm(as.formula(paste("primary ~ C + I(xx / 10) +", paste(sapply(others, function(o) paste0("I(", deparse(bin_def[[o]]), ")")), collapse = " + "))),
                               data = d, family = poisson(link = "log")))
    rr_cy <- exp(coef(pf)["C"])
    a <- max(rr_ec, 1 / rr_ec); bb <- max(rr_cy, 1 / rr_cy)
    data.table(协变量 = cn, RR_与暴露 = fx(a), RR_与结局 = fx(bb), 偏倚因子B = fx(a * bb / (a + bb - 1)), .a = a, .bb = bb)   # .a/.bb 只存内部，不进报告
  }))
  list(label = label, n = nrow(d), ev_lin = ev_lin, ev_60 = ev_60, rows = rows, b = unname(b), ct = c(ct$Contrast, ct$Lower, ct$Upper))
}
ev_txt <- function(e) if (!U_REAL) "▪（CI 界限 ▪）" else sprintf("%.2f（CI 界限 %s）", e["E-values", "point"], ifelse(is.na(e["E-values", "lower"]) & is.na(e["E-values", "upper"]), "—",
                                                       sprintf("%.2f", na.omit(c(e["E-values", "lower"], e["E-values", "upper"]))[1])))

# ---------- MOVER ----------
am <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"),
            select = c("LOG_ID", "min_below65", "age", "female", "asa", "proc_group", "mis", "case_min", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia", "primary"))
am[, `:=`(asa3 = factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5")),
          proc = factor(proc_group, levels = c("结直肠", "胰腺", "胃", "食管", "肝胆")), log_dur = log(case_min))]
MOVER_X <- am$min_below65
am <- guard_outcome(am, "primary")
binM <- list(年龄高于中位 = quote(age >= median(age)), 女性 = quote(female == 1), ASA3至5 = quote(asa3 != "1-2"), 非结直肠 = quote(proc != "结直肠"),
             腔镜或机器人 = quote(mis == 1), 时长高于中位 = quote(log_dur >= median(log_dur)), 高血压 = quote(dx_htn == 1), 糖尿病 = quote(dx_dm == 1),
             慢性肾病 = quote(dx_ckd == 1), 贫血 = quote(dx_anemia == 1))
RM <- bench(am, "min_below65", c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia"), binM, "MOVER（R0 主模型）")

# ---------- VitalDB（模块 B 主要人群与主模型） ----------
need_pkgs("arrow"); suppressPackageStartupMessages(library(arrow)); source("R_exposure_engine.R")
ids <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)[caseid %in% ids$caseid]
vv <- vitaldb_outcome(merge(vitaldb_covariates(cs), ids[, .(caseid, grp)], by = "caseid"), "grp")
T0 <- as.POSIXct("2000-01-01", tz = "UTC")
rd <- as.data.table(read_parquet(file.path("vitaldb_local", "bp_readings_r2.parquet")))[caseid %in% ids$caseid]
rdm <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
ex <- bp_metrics(rdm[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE, source = fifelse(src == "art", "有创动脉", "无创袖带"))],
                 cs[, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))], carry = 15)
vv <- merge(vv, ex[, .(caseid = as.integer(LOG_ID), x = min_below)], by = "caseid")
vv[, proc := factor(grp, levels = c("结直肠", "胃", "胰腺"))]
vv <- guard_outcome(vv, c("primary", "death", "post_los", "los_prolonged", "day14"))
binV <- list(年龄高于中位 = quote(age_num >= median(age_num)), 女性 = quote(female == 1), ASA3至5 = quote(asa3 != "1-2"), 非结直肠 = quote(proc != "结直肠"),
             腔镜或机器人 = quote(mis == 1), 时长高于中位 = quote(log_dur >= median(log_dur)), 高血压 = quote(htn == 1), 糖尿病 = quote(dm == 1),
             eGFR低于60 = quote(ckd == 1), 贫血_化验 = quote(anemia == 1))
RV <- bench(vv, "x", c("age_num", "female", "asa3", "proc", "mis", "log_dur", "htn", "dm", "ckd", "anemia"), binV, "VitalDB（模块 B 主模型）")

md <- c(u_header("U6 模块 D：E 值的基准比较（方案 §6）"),
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U6_moduleD_evalue.R`"), "")
for (R in list(RM, RV)) md <- c(md, paste0("## ", R$label, "（n = ", fmt_n(R$n), "）"), "",
  paste0("- 线性每 10 分钟 OR 的 E 值：", ev_txt(R$ev_lin)), paste0("- 60 vs 0 分钟对比的 E 值：", ev_txt(R$ev_60)), "",
  "测得协变量的强度（风险比尺度，均取 ≥1 的方向）：", "", mdt(R$rows[, !c(".a", ".bb")]), "")
md <- c(md, "说明：偏倚因子 B 是一个与暴露、结局的关联强度分别等于该协变量的未测混杂因素最多能造成的风险比偏倚；与 E 值对照，只用于直观比较，不说明不存在混杂。")
md <- c(md, "", with(retry_summary(), sprintf("运行时错误重试（U_retry.R，同一输入最多 3 次）：调用 %d 次，重试总次数 %d，单次最多 %d，3 次都失败 %d 次（3 次失败即停止运行）。", 调用次数, 重试总次数, 单次调用最多重试, 三次都失败的调用)))
keep <- function(R) list(n = R$n, ev_lin = R$ev_lin, ev_60 = R$ev_60, b = R$b, ct = R$ct, rr = R$rows[, .(协变量, .a, .bb)])
u_save_internal("moduleD", list(MOVER = keep(RM), VitalDB = keep(RV)))
writeLines(md, u_report_path("U6_moduleD_evalue.md"))
message("完成：", u_report_path("U6_moduleD_evalue.md"))
