# ============================================================
# 模块 A 精度模拟（补充方案 §3.6「真实分析之前的精度检查」）——只用模拟结局，不读取任何真实结局
# 人群与暴露：模块 A 的真实人群（A-MOVER 320 例、A-VitalDB 745 例）、真实协变量、真实的各暴露版本（起点 0）
# 模拟结局：logit P(Y=1) = a + 协变量线性项（固定的假设系数，见下）+ β × 参照版本暴露（每 10 分钟）
#   情形 (i) β = 0（无关联）；情形 (ii) β = log(1.10)
#   a 按目标结局比例校准：MOVER 有创子集 32.5%（R0 已报告：320 例中事件 104）；VitalDB 26%（P75 定义约 25% + 院内死亡）
# 每种情形 500 次（种子 20261009）。每次用与真实分析相同的简化模型（年龄、ASA 三分类、术式组、入路、log 时长 + 暴露线性项）
#   分别拟合参照与各版本，得到 log OR 之差（版本 − 参照）。
# 报告：log(OR 之比) 在 500 次中的标准差 → 预期 95% CI 宽度；平均 OR 之比（情形 ii 中反映衰减）；不收敛/分离比例；
#   另在情形 (ii) 的前 20 次中做配对 bootstrap（200 次）核对：bootstrap 标准误与 500 次的经验标准差是否接近。
# 输出：output_safe/U5_precision_simulation.md（明确标注为模拟）
# ============================================================
source("config.R")
source("U_vitaldb_prep.R")
options(width = 200)
SEED <- 20261009; NSIM <- as.integer(Sys.getenv("U5_NSIM", "500")); NB_CHECK <- as.integer(Sys.getenv("U5_NBCHECK", "200")); N_CHECK <- as.integer(Sys.getenv("U5_NCHECK", "20"))
# 假设的协变量效应（OR），不由任何真实结局估计
B_COV <- c(age10 = log(1.2), asa3 = log(1.5), asa45 = log(2.0), proc = log(1.3), mis = log(0.7), log_dur = log(1.5))

prep <- function(dt) {
  dt <- dt[complete.cases(dt[, .(age, asa3, proc, mis, log_dur)])]
  dt[, lp_cov := B_COV["age10"] * (age - 60) / 10 + B_COV["asa3"] * (asa3 == "3") + B_COV["asa45"] * (asa3 == "4-5") +
                 B_COV["proc"] * (proc != levels(proc)[1]) + B_COV["mis"] * mis + B_COV["log_dur"] * (log_dur - mean(log_dur))]
  dt
}
calib <- function(lp, target) uniroot(function(a) mean(plogis(a + lp)) - target, c(-10, 10))$root
# 本机 R 4.6.1 偶发瞬时错误（如 locked binding，见 deviations.md 2026-10-10 运行记录）：同一数据最多重试 3 次；
# 仍出错的计为「运行错误」（RUN_ERR），与不收敛分开统计
RUN_ERR <- 0L
fit_b <- function(y, x, d) {
  for (k in 1:3) {
    warn <- FALSE
    f <- tryCatch(withCallingHandlers(glm(y ~ x + age + asa3 + proc + mis + log_dur, data = d, family = binomial),
                                      warning = function(w) { warn <<- TRUE; invokeRestart("muffleWarning") }),
                  error = function(e) NULL)
    if (!is.null(f)) return(if (!f$converged || warn || is.na(coef(f)["x"])) NA_real_ else unname(coef(f)["x"]))
  }
  RUN_ERR <<- RUN_ERR + 1L
  NA_real_
}
run_cohort <- function(d, X, ref, target, label) {
  vers <- setdiff(names(X), ref)
  res <- list()
  for (sc in c("无关联", "OR 1.10")) {
    beta <- if (sc == "无关联") 0 else log(1.10)
    a <- calib(d$lp_cov + beta * X[[ref]], target)
    p <- plogis(a + d$lp_cov + beta * X[[ref]])
    set.seed(SEED)
    est <- t(replicate(NSIM, { y <- rbinom(nrow(d), 1, p); b <- vapply(names(X), function(v) fit_b(y, X[[v]], d), numeric(1)); b }))
    for (v in vers) {
      lr <- est[, v] - est[, ref]
      ok <- !is.na(lr)
      res[[length(res) + 1]] <- data.table(队列 = label, 情形 = sc, 版本 = v, 参照 = ref, 模拟次数 = NSIM,
        失败比例 = sprintf("%.1f%%", 100 * mean(!ok)), 平均OR之比 = sprintf("%.3f", exp(mean(lr[ok]))),
        logOR之比_SD = sprintf("%.4f", sd(lr[ok])),
        预期95CI = sprintf("%.3f–%.3f", exp(mean(lr[ok]) - 1.96 * sd(lr[ok])), exp(mean(lr[ok]) + 1.96 * sd(lr[ok]))),
        预期CI宽度_比值尺度 = sprintf("%.3f", exp(1.96 * sd(lr[ok])) - exp(-1.96 * sd(lr[ok]))),
        参照每10分钟OR_平均 = sprintf("%.3f", exp(mean(est[, ref], na.rm = TRUE))),
        sd_num = sd(lr[ok]))
    }
    if (sc == "OR 1.10") {   # 配对 bootstrap 核对（前 N_CHECK 次模拟）
      set.seed(SEED + 1)
      chk <- rbindlist(lapply(seq_len(N_CHECK), function(r) {
        y <- rbinom(nrow(d), 1, p)
        bs <- t(replicate(NB_CHECK, { i <- sample.int(nrow(d), replace = TRUE); di <- d[i]
          vapply(c(ref, vers), function(v) fit_b(y[i], X[[v]][i], di), numeric(1)) }))
        data.table(版本 = vers, se = vapply(vers, function(v) sd(bs[, v] - bs[, ref], na.rm = TRUE), numeric(1)))
      }))
      bcheck <- chk[, .(bootstrap_SE中位 = median(se)), by = 版本]
      res[[length(res) + 1]] <- merge(rbindlist(res)[情形 == sc & 队列 == label, .(版本, 经验SD = sd_num)], bcheck, by = "版本")[, 队列 := label]
    }
  }
  res
}

# ---------- A-MOVER ----------
mm <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds"))$metrics[phase == 0]
cov_m <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"),
               select = c("LOG_ID", "age", "asa", "proc_group", "mis", "case_min"))
cov_m[, `:=`(asa3 = factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5")),
             proc = factor(proc_group), log_dur = log(case_min))]
wide_m <- dcast(mm, LOG_ID ~ version, value.var = "min_below")
dM <- prep(merge(cov_m, wide_m, by = "LOG_ID"))
XM <- lapply(c(R1 = "R1", D1 = "D1", D2 = "D2", D3 = "D3", D4 = "D4"), function(v) dM[[v]] / 10)
resM <- run_cohort(dM, XM, "R1", 104 / 320, "MOVER")

# ---------- A-VitalDB ----------
mv <- readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds"))$metrics[phase == 0]
ids <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)[caseid %in% ids$caseid]
cv <- vitaldb_covariates(cs)
cv <- merge(cv, ids[, .(caseid, grp)], by = "caseid")
cov_v <- cv[, .(LOG_ID = as.character(caseid), age = age_num, asa3, proc = factor(grp, levels = c("结直肠", "胃", "胰腺")), mis, log_dur)]
wide_v <- dcast(mv, LOG_ID ~ version, value.var = "min_below")
dV <- prep(merge(cov_v, wide_v, by = "LOG_ID"))
XV <- lapply(c(Rhi = "Rhi", R1 = "R1", D1 = "D1", D2 = "D2", D3 = "D3", D4 = "D4"), function(v) dV[[v]] / 10)
resV <- run_cohort(dV, XV, "Rhi", 0.26, "VitalDB")

MAIN <- rbindlist(Filter(function(x) "情形" %in% names(x), c(resM, resV)))[, sd_num := NULL]
CHK  <- rbindlist(Filter(function(x) !"情形" %in% names(x), c(resM, resV)))
mdt <- function(d) { cols <- names(d); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                                          apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
md <- c("# U5：模块 A 精度模拟（**模拟结果，不是研究发现**）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U5_precision_sim.R`　　方案：§3.6「真实分析之前的精度检查」"), "",
  "> **本文件所有数字都来自模拟结局**：结局由假设的模型随机生成，没有读取或使用任何真实结局。它们只说明「在给定样本量、协变量和暴露版本下，OR 之比能被估计得多精确」，不能作为任何关联的证据，也不在论文中作为结果报告。", "",
  "## 设定", "",
  sprintf("- 人群：模块 A 的真实人群（A-MOVER %d 例、A-VitalDB %d 例，协变量完整者），真实协变量与真实的各暴露版本（起点 0；MAP<65 累计分钟，每 10 分钟为单位）。", nrow(dM), nrow(dV)),
  "- 模拟模型：logit P(Y=1) = a + 协变量项 + β × 参照版本暴露。协变量项用**假设的** OR：年龄每 10 岁 1.2、ASA 3 为 1.5、ASA 4–5 为 2.0、非参照术式组 1.3、腔镜/机器人 0.7、log 时长每单位 1.5（不由任何真实结局估计）。",
  "- a 按目标结局比例校准：MOVER 32.5%（R0 已报告的有创子集事件 104 / 320），VitalDB 26%（P75 定义约 25% 加院内死亡）。",
  sprintf("- 情形：(i) β = 0；(ii) 参照版本每 10 分钟 OR 1.10。每种情形 %d 次，种子 20261009。", NSIM),
  "- 每次模拟用与真实分析相同的简化模型分别拟合参照与各版本，计算 log(OR 之比) = 版本系数 − 参照系数。预期 95% CI = exp(均值 ± 1.96 × 500 次间的标准差)；宽度 = 上限 − 下限（以 1 附近为基准）。",
  "- 失败 = 不收敛、拟合概率为 0/1 的警告或系数缺失（方案 §3.6 失败规则：超过 5% 时视为不稳定）。", sprintf("- 本机 R 偶发的瞬时运行错误（重试 3 次仍失败，计入失败）：%d 次拟合。", RUN_ERR), "",
  "## 结果（模拟）", "", mdt(MAIN), "",
  "## bootstrap 核对（模拟，情形 ii 前 20 次，每次配对 bootstrap 200 次）", "",
  "真实分析将用配对 bootstrap（2,000 次）给出 OR 之比的 CI。下表比较 bootstrap 标准误（20 次的中位数）与 500 次模拟的经验标准差，二者接近说明上面的预期宽度可以代表真实分析中 bootstrap CI 的宽度。", "",
  mdt(CHK[, .(队列, 版本, 经验SD = sprintf("%.4f", 经验SD), bootstrap_SE中位 = sprintf("%.4f", bootstrap_SE中位))]), "",
  "## 如何读", "",
  "- 「平均 OR 之比」在情形 (i) 应接近 1；在情形 (ii) 偏离 1 的程度反映：如果参照版本的真实 OR 为 1.10，该版本的估计平均会偏多少（如衰减）。",
  "- 「预期 CI 宽度」决定方案 §3.6 的解释规则能否得出「可忽略（CI 落在 0.95–1.05 内）」的结论：宽度明显大于 0.10 时，即使没有差异，也大概率只能判为「不确定」。")
writeLines(md, file.path(OUT_DIR, "U5_precision_simulation.md"))
