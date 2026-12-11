# ============================================================
# 模块 A 关联比较（补充方案 v1.1 §3.6）——默认试跑：结局整体随机打乱、数值遮蔽（U_outcome_guard.R）
# 模型（同一队列内各版本相同）：logistic，暴露线性项（每 10 分钟）+ 年龄、ASA（1–2/3/4–5）、术式组、入路、log 时长
# 主要估计量（每个队列一个）：D3 对参照（MOVER：R1；VitalDB：R-hi）的每 10 分钟 OR 之比，
#   = 起点 0–4 各自的 log OR 之差的平均值再取指数；95% CI 来自配对患者 bootstrap（每次重抽样在同一批患者中重拟合全部版本与起点）
# 次要：D1（起点 0–2）、D2、D4（起点 0–4）及 VitalDB 的 R1（单一版本）的同样的起点平均 OR 之比；
#   各版本「≥15 vs <15 分钟」的 OR；每增加 10 分钟的平均标准化风险差（线性模型的 g 计算：mean[P(x+1) − P(x)]，x 以 10 分钟为单位），
#   以及其与参照之差（起点平均，配对 bootstrap CI）
# 各起点的结果放补充材料（第 3 节表）
# 解释规则（预先固定）：CI 不含 1 → 处理改变了估计；含 1 且落在 0.95–1.05 内 → 可忽略；否则 → 不确定
# 失败规则：某次重抽样中该版本任一起点或参照拟合失败（不收敛、分离警告；瞬时软件错误最多重试 3 次）即计为失败；>5% → 不稳定
# bootstrap 次数：环境变量 U6_NBOOT（默认 2000）。种子 20261009。
# ============================================================
source("config.R")
source("U_vitaldb_prep.R")
source("U_outcome_guard.R")
options(width = 200)
SEED <- 20261009; NBOOT <- as.integer(Sys.getenv("U6_NBOOT", "2000"))
COVR <- "age + asa3 + proc + mis + log_dur"

source("U_retry.R")
# glm 拟合（不收敛或分离警告 → bad；与冻结代码 8c3a057 的 safe_glm 判定相同）
glm_core <- function(fml, d) {
  warn <- FALSE
  f <- withCallingHandlers(glm(fml, data = d, family = binomial), warning = function(w) { warn <<- TRUE; invokeRestart("muffleWarning") })
  attr(f, "bad") <- !f$converged || warn || is.na(coef(f)["x"]); f
}
# 一次拟合返回：线性 log OR、每 10 分钟平均风险差（g 计算）。glm 与两次 predict 作为一个整体经 retry_call 重试（最多 3 次）；
# 3 次都失败或拟合 bad → NA（模块 A：该次重抽样计为失败，B5）
fit_core <- function(dd) {
  f <- glm_core(as.formula(paste("primary ~ x +", COVR)), dd)
  if (attr(f, "bad")) return(c(b = NA_real_, ame = NA_real_))
  p0 <- predict(f, dd, type = "response"); p1 <- predict(f, copy(dd)[, x := x + 1], type = "response")
  c(b = unname(coef(f)["x"]), ame = mean(p1 - p0))
}
fit_one <- function(d, v) {
  dd <- copy(d)[, x := get(v) / 10]
  r <- retry_call(fit_core, dd)
  if (is_retry_fail(r)) c(b = NA_real_, ame = NA_real_) else r
}
fit_bin <- function(d, v) { dd <- copy(d)[, x := as.integer(get(v) >= 15)]
  r <- retry_call(function(z) { f <- glm_core(as.formula(paste("primary ~ x +", COVR)), z); if (attr(f, "bad")) NA_real_ else unname(coef(f)["x"]) }, dd)
  if (is_retry_fail(r)) NA_real_ else r }

build <- function(cohort) {
  if (cohort == "MOVER") {
    met <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds"))$metrics
    a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"),
               select = c("LOG_ID", "age", "asa", "proc_group", "mis", "case_min", "primary"))
    a[, `:=`(asa3 = factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5")),
             proc = factor(proc_group), log_dur = log(case_min))]
    a <- guard_outcome(a, "primary")                       # 试跑：在任何模型之前打乱结局
    ref <- "R1"
  } else {
    met <- readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds"))$metrics
    ids <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]
    cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)[caseid %in% ids$caseid]
    v <- vitaldb_outcome(merge(vitaldb_covariates(cs), ids[, .(caseid, grp)], by = "caseid"), "grp")   # P75 在主分析人群内计算
    a <- v[, .(LOG_ID = as.character(caseid), age = age_num, asa3, proc = factor(grp, levels = c("结直肠", "胃", "胰腺")), mis, log_dur, primary)]
    a <- guard_outcome(a, "primary")
    ref <- "Rhi"
  }
  wide <- dcast(met, LOG_ID ~ paste(version, phase, sep = "_"), value.var = "min_below")
  d <- merge(a, wide, by = "LOG_ID")
  d <- d[complete.cases(d[, .(primary, age, asa3, proc, mis, log_dur)])]
  vcols <- setdiff(grep("_[0-9]+$", setdiff(names(wide), "LOG_ID"), value = TRUE), paste0(ref, "_0"))
  list(d = d, n_built = nrow(wide), ref = paste0(ref, "_0"), fams = split(vcols, sub("_[0-9]+$", "", vcols)))   # n_built：版本构建人数（U4b A1）
}

analyse <- function(cohort) {
  B <- build(cohort); d <- B$d; ref <- B$ref; fams <- B$fams
  all_v <- c(ref, unlist(fams, use.names = FALSE))
  PT <- sapply(all_v, function(v) fit_one(d, v))                                   # 2 × 版本
  set.seed(SEED)
  idx <- replicate(NBOOT, sample.int(nrow(d), replace = TRUE))
  BT <- lapply(seq_len(NBOOT), function(r) { di <- d[idx[, r]]; sapply(all_v, function(v) fit_one(di, v)) })
  bt_b <- do.call(rbind, lapply(BT, function(m) m["b", ])); bt_a <- do.call(rbind, lapply(BT, function(m) m["ame", ]))   # NBOOT × 版本
  cls_of <- function(fail, ci) if (fail > 0.05) "不稳定（失败 >5%）" else if (any(is.na(ci))) "无法估计" else
    if (ci[1] > 1 || ci[2] < 1) "处理改变了估计" else if (ci[1] >= 0.95 && ci[2] <= 1.05) "可忽略" else "不确定"
  qci <- function(x) if (sum(!is.na(x)) > 1) quantile(x, c(.025, .975), na.rm = TRUE, names = FALSE) else c(NA, NA)
  AVG <- rbindlist(lapply(names(fams), function(f) {
    vs <- fams[[f]]
    lr_pt <- mean(PT["b", vs] - PT["b", ref])
    lr_bt <- rowMeans(bt_b[, vs, drop = FALSE] - bt_b[, ref])                      # 任一起点或参照失败 → NA
    fail <- mean(is.na(lr_bt)); ci <- exp(qci(lr_bt))
    ame_v <- mean(PT["ame", vs]); ame_bt <- rowMeans(bt_a[, vs, drop = FALSE]); dame_bt <- ame_bt - bt_a[, ref]
    data.table(队列 = cohort, 版本 = f, 起点 = paste(sub(".*_", "", vs), collapse = ","), 构建人数与完整病例人数 = paste(fmt_n(B$n_built), "/", fmt_n(nrow(d))),
               估计量地位 = if (f == "D3") "主要" else "次要",
               OR之比_起点平均_CI = fci(exp(lr_pt), ci[1], ci[2], 3), 解释 = flab(cls_of(fail, ci)), bootstrap失败比例 = sprintf("%.1f%%", 100 * fail),
               每10分钟平均风险差_版本 = fci(ame_v, qci(ame_bt)[1], qci(ame_bt)[2], 4),
               每10分钟平均风险差_参照 = fci(PT["ame", ref], qci(bt_a[, ref])[1], qci(bt_a[, ref])[2], 4),
               风险差之差_CI = fci(ame_v - PT["ame", ref], qci(dame_bt)[1], qci(dame_bt)[2], 4))
  }))
  BIN <- vapply(all_v, function(v) fit_bin(d, v), numeric(1))     # ≥15 vs <15 分钟的 log OR（点估计）
  PH <- rbindlist(lapply(unlist(fams, use.names = FALSE), function(v) {
    lr_bt <- bt_b[, v] - bt_b[, ref]; ci <- exp(qci(lr_bt))
    data.table(队列 = cohort, 版本 = sub("_.*", "", v), 起点 = as.integer(sub(".*_", "", v)),
               每10分钟OR_版本 = fx(exp(PT["b", v])), 每10分钟OR_参照 = fx(exp(PT["b", ref])),
               OR之比_CI = fci(exp(PT["b", v] - PT["b", ref]), ci[1], ci[2], 3), bootstrap失败比例 = sprintf("%.1f%%", 100 * mean(is.na(lr_bt))),
               至少15分钟OR_版本 = fx(exp(BIN[v])), 至少15分钟OR_参照 = fx(exp(BIN[ref])))
  }))
  list(avg = AVG, ph = PH, internal = list(PT = PT, BIN = BIN, bt_b = bt_b, bt_a = bt_a, n = nrow(d), n_built = B$n_built))
}
RM <- analyse("MOVER"); RV <- analyse("VitalDB")
# 内部数值结果（点估计 PT、bootstrap 系数与风险差）与重试统计存本地（derived_local/U6_internal/）
u_save_internal("moduleA", list(MOVER = RM$internal, VitalDB = RV$internal, nboot = NBOOT))
AVG <- rbind(RM$avg, RV$avg)[order(队列, 估计量地位 != "主要", 版本)]
PH <- rbind(RM$ph, RV$ph)

mdt <- function(d) { cols <- names(d); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                                          apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
md <- c(u_header("U6 模块 A：记录方式对关联估计的影响（方案 v1.1 §3.6）"),
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U6_moduleA_assoc.R`　　bootstrap 次数：", NBOOT, "（种子 20261009）"), "",
  "参照：MOVER 为 R1，VitalDB 为 R-hi。OR 之比 = 起点平均的 exp(mean(log OR_版本,起点 − log OR_参照))。",
  "风险差 = 线性 logistic 模型的 g 计算，每增加 10 分钟的平均风险差（起点平均）；「风险差之差」= 版本 − 参照。", "",
  "## 1. 主要与次要估计量（起点平均）", "", mdt(AVG), "",
  "## 2. 解释规则（方案 §3.6，预先固定）", "",
  "- 95% CI 不含 1：处理改变了估计；含 1 且落在 0.95–1.05 内：可忽略；其余：不确定（不声称「没有影响」）。",
  "- bootstrap 失败比例 >5%：判为不稳定，不因结果更换模型。", "",
  "## 3. 各起点的结果（补充材料）", "", mdt(PH), "",
  "说明：可选的 D5（加入袖带型误差）没有实现（方案标为可选）。", "",
  "## 4. 运行时错误重试（U_retry.R；本机 R 瞬时错误，同一输入最多 3 次）", "",
  with(retry_summary(), sprintf("拟合调用 %s 次；重试总次数 %d；单次调用最多重试 %d 次；3 次都失败的调用 %d 次（按 B5 计为失败的重抽样已含在上表的失败比例中）。",
                                format(调用次数, big.mark = ","), 重试总次数, 单次调用最多重试, 三次都失败的调用)))
writeLines(md, u_report_path("U6_moduleA_assoc.md"))
message("完成：", u_report_path("U6_moduleA_assoc.md"))
