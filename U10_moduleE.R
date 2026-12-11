# ============================================================
# 方案 v2 草稿模块 E（§2）的代码（2026-10-12，方案 v2 登记之前；只在置换结局或模拟结局下运行）
# 人群：A-MOVER（320）、A-VitalDB（协变量完整 738）；版本：参照（MOVER R1；VitalDB R-hi）、D1–D4、VitalDB R1；起点同 v1.1
# 模型：logistic，暴露为限制性立方样条，节点固定 1.00 / 15.00 / 73.90 分钟（R0 位置）；协变量同 v1.1 §3.6（年龄、ASA 三类、术式组、入路、log 时长）
# 估计量（参照点 r = 5 分钟，见 deviations.md 2026-10-12；比较点 c = 30、60）：
#   E1：c 对 r 的样条 OR 之比（版本 / 参照），log 比值按起点平均
#   E2：g 计算的标准化风险（全体设为 r、设为 c）；风险差 (c − r)；版本减参照（起点平均），百分点
#   E3：版本减参照的 log OR 曲线（相对 r）在 r 至 60 分钟、每 1 分钟网格上的最大绝对差（曲线先按起点平均）
#   E5：κ = θ_版本 / θ_参照，θ 为线性模型每 10 分钟的 log OR（版本取起点平均）
# 推断：配对患者 bootstrap（每次重抽样在同一批患者上重拟合全部版本与起点），种子 20261009；失败规则同 v1.1（不收敛或分离警告 → 该次失败）
# 运行模式（U10_outcome_guard.R）：
#   permuted（默认）：真实结局在患者间整体置换，全部数值打码，只报告能否运行与 bootstrap 失败比例；
#   simulated：不读取真实结局。结局按「参照版本线性 OR 1.10 / 10 分钟」生成，边际风险约 0.25；协变量效应 γ 暂取 0
#     （R0 主模型的协变量系数不在 R0 输出中，取得需在真实结局上重新拟合，本批不做；见 U10_待决定.md）；
#     重复 U10E_NSIM 次（默认 200），每次 bootstrap U10E_NBOOT_SIM 次（默认 200），报告 CI 的期望宽度；
#   real：须 U_REAL_OUTCOME=YES_AFTER_OSF_V2（方案 v2 登记之后），本批不运行
# 输出：permuted → output_safe/U10_moduleE_dryrun.md；simulated → output_safe/U10_moduleE_precision.md（表格存 output_safe/U9_tables/）
# ============================================================
source("config.R"); source("U_vitaldb_prep.R"); source("U_retry.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U10_outcome_guard.R")
MODE <- u10_mode()
KNOTS <- c(1, 15, 73.9); R_PT <- 5; CS <- c(30, 60); GRID <- R_PT:60
NBOOT <- as.integer(Sys.getenv("U10E_NBOOT", "2000")); NSIM <- as.integer(Sys.getenv("U10E_NSIM", "200")); NBOOT_SIM <- as.integer(Sys.getenv("U10E_NBOOT_SIM", "200"))
SEED <- 20261009; SEED_SIM <- 20261013
basis <- function(x) Hmisc::rcspline.eval(x, knots = KNOTS, inclx = TRUE)

# ---------- 人群（只读需要的列；非真实 / 置换模式下断言不读取结局） ----------
build_pop <- function(cohort, with_outcome) {
  if (cohort == "MOVER") {
    met <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds"))$metrics; ref <- "R1"
    cols <- c("LOG_ID", "age", "asa", "proc_group", "mis", "case_min", if (with_outcome) "primary")
    if (!with_outcome) assert_no_outcome(cols, OUTCOME_COLS_ANALYSIS)
    a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = cols, colClasses = list(character = "LOG_ID"))
    a[, `:=`(asa3 = factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5")), proc = factor(proc_group), log_dur = log(case_min))]
  } else {
    met <- readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds"))$metrics; ref <- "Rhi"
    ids <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]
    cols <- c("caseid", "age", "sex", "asa", "approach", "anestart", "aneend", "emop", "preop_htn", "preop_dm", "preop_cr", "preop_hb",
              if (with_outcome) c("dis", "opend", "death_inhosp"))
    if (!with_outcome) assert_no_outcome(cols, OUTCOME_FIELDS_VITAL)
    cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = cols, na.strings = NA_STRINGS)[caseid %in% ids$caseid]
    v <- merge(vitaldb_covariates(cs), ids[, .(caseid, grp)], by = "caseid")
    if (with_outcome) v <- vitaldb_outcome(v, "grp")
    a <- v[, c(list(LOG_ID = as.character(caseid), age = age_num, asa3 = asa3, proc = factor(grp, levels = c("结直肠", "胃", "胰腺")), mis = mis, log_dur = log_dur),
               if (with_outcome) list(primary = primary))]
  }
  wide <- dcast(met, LOG_ID ~ paste(version, phase, sep = "_"), value.var = "min_below")
  d <- merge(a, wide, by = "LOG_ID")
  d <- d[complete.cases(d[, c("age", "asa3", "proc", "mis", "log_dur", if (with_outcome) "primary"), with = FALSE])]
  vcols <- setdiff(grep("_[0-9]+$", names(wide), value = TRUE), paste0(ref, "_0"))
  list(cohort = cohort, d = d, ref = paste0(ref, "_0"), fams = split(vcols, sub("_[0-9]+$", "", vcols)),
       Z = model.matrix(~ age + asa3 + proc + mis + log_dur, data = d))
}

# ---------- 拟合（glm.fit；不收敛或任何警告 → 失败，同 v1.1） ----------
# 与 v1.1 相同：只有暴露项系数为 NA 才算失败；重抽样中某协变量水平缺失造成的 NA 系数相当于删去该列，按 0 处理
fit1 <- function(X, y, n_expo) { warn <- FALSE
  f <- withCallingHandlers(glm.fit(X, y, family = binomial()), warning = function(w) { warn <<- TRUE; invokeRestart("muffleWarning") })
  cf <- f$coefficients; k <- (length(cf) - n_expo + 1):length(cf)
  if (!f$converged || warn || anyNA(cf[k])) return(NULL)
  cf[is.na(cf)] <- 0; cf }
# 一组患者（行号 i）上的全部估计量；任一拟合失败 → NA（该次重抽样计为失败）
prep_design <- function(P) {
  cols <- c(P$ref, unlist(P$fams, use.names = FALSE))
  list(Bs = lapply(setNames(cols, cols), function(v) basis(P$d[[v]])), Xl = lapply(setNames(cols, cols), function(v) P$d[[v]] / 10),
       Bc = basis(c(R_PT, CS)), Bg = basis(GRID), pz = ncol(P$Z))
}
estimate <- function(P, DS, y, i, linear = TRUE) {
  Z <- P$Z[i, , drop = FALSE]; yy <- y[i]; pz <- DS$pz
  one <- function(v) {
    cs <- fit1(cbind(Z, DS$Bs[[v]][i, , drop = FALSE]), yy, 2); if (is.null(cs)) return(NULL)
    bz <- cs[seq_len(pz)]; bs <- cs[-seq_len(pz)]; eta <- drop(Z %*% bz)
    lor <- drop((DS$Bc[-1, , drop = FALSE] - matrix(DS$Bc[1, ], length(CS), 2, byrow = TRUE)) %*% bs)          # log OR(c vs r)
    risk <- vapply(seq_len(nrow(DS$Bc)), function(k) mean(plogis(eta + sum(DS$Bc[k, ] * bs))), numeric(1))     # g 计算：r, c1, c2
    curve <- drop((DS$Bg - matrix(DS$Bc[1, ], length(GRID), 2, byrow = TRUE)) %*% bs)
    th <- if (linear) { cl <- fit1(cbind(Z, DS$Xl[[v]][i]), yy, 1); if (is.null(cl)) return(NULL); cl[pz + 1] } else NA_real_
    list(lor = lor, rd = risk[-1] - risk[1], curve = curve, th = th)
  }
  R <- one(P$ref); if (is.null(R)) return(NULL)
  out <- list(ref = c(setNames(R$lor, paste0("lor_ref_", CS)), setNames(100 * R$rd, paste0("rd_ref_", CS)), th_ref = R$th))
  for (f in names(P$fams)) {
    E <- lapply(P$fams[[f]], one); if (any(vapply(E, is.null, logical(1)))) return(NULL)
    lor <- rowMeans(sapply(E, `[[`, "lor")); rd <- rowMeans(sapply(E, `[[`, "rd")); curve <- rowMeans(sapply(E, `[[`, "curve")); th <- mean(sapply(E, `[[`, "th"))
    out[[f]] <- c(setNames(lor - R$lor, paste0("E1_logratio_", CS)), setNames(100 * (rd - R$rd), paste0("E2_rddiff_pp_", CS)),
                  setNames(100 * rd, paste0("rd_ver_", CS)), E3_maxabs = max(abs(curve - R$curve)), E5_kappa = th / R$th)
  }
  unlist(out)
}
boot_run <- function(P, DS, y, nboot, seed, linear = TRUE) {
  pt <- retry_call(estimate, P, DS, y, seq_len(nrow(P$d)), linear)
  set.seed(seed); n <- nrow(P$d); idx <- matrix(sample.int(n, n * nboot, replace = TRUE), n, nboot)
  bt <- lapply(seq_len(nboot), function(b) { r <- retry_call(estimate, P, DS, y, idx[, b], linear); if (is_retry_fail(r) || is.null(r)) NULL else r })
  ok <- !vapply(bt, is.null, logical(1))
  BT <- if (any(ok)) do.call(rbind, bt[ok]) else NULL
  list(pt = if (is_retry_fail(pt)) NULL else pt, bt = BT, fail = mean(!ok), nboot = nboot)
}
ci_of <- function(BT, nm) quantile(BT[, nm], c(.025, .975), na.rm = TRUE, names = FALSE)

# ================= 运行 =================
COH <- c("MOVER", "VitalDB")
if (MODE == "permuted") {
  RES <- lapply(setNames(COH, COH), function(co) { P <- build_pop(co, with_outcome = TRUE)
    y <- P$d$primary; set.seed(20261011); y <- y[sample.int(length(y))]           # 结局在患者间整体置换（同 U_outcome_guard 的做法）
    DS <- prep_design(P); r <- boot_run(P, DS, y, NBOOT, SEED); r$n <- nrow(P$d); r$fams <- names(P$fams); r })
  rows <- rbindlist(lapply(COH, function(co) data.table(队列 = co, 例数 = RES[[co]]$n, 版本 = paste(RES[[co]]$fams, collapse = "、"),
    bootstrap次数 = RES[[co]]$nboot, 失败比例 = sprintf("%.1f%%", 100 * RES[[co]]$fail), 点估计 = if (is.null(RES[[co]]$pt)) "失败" else "已算出（打码）",
    E1_D3_c60 = "▪ (▪–▪)", E2_D3_c60 = "▪ (▪–▪)", E3_D3 = "▪", E5_D3 = "▪")))
  md <- c("# U10 模块 E：置换结局试跑（全部数值打码）", "", "**模式：置换结局**（真实结局在患者间整体随机置换；所有估计值都没有意义，已打码）", "",
    paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U10_moduleE.R`　　bootstrap ", NBOOT, " 次（种子 20261009）　　节点 1.00 / 15.00 / 73.90；r = 5；c = 30、60"), "",
    "目的只是确认代码能在两个队列的全部版本与起点上运行，并记录 bootstrap 失败比例（失败规则同 v1.1：不收敛或分离警告）。", "", mdt(rows), "",
    with(retry_summary(), sprintf("运行时错误重试：调用 %d 次，重试 %d 次，3 次都失败 %d 次。", 调用次数, 重试总次数, 三次都失败的调用)))
  writeLines(md, file.path(OUT_DIR, "U10_moduleE_dryrun.md")); message("完成：output_safe/U10_moduleE_dryrun.md")
} else if (MODE == "simulated") {
  sim_one <- function(co) {
    P <- build_pop(co, with_outcome = FALSE); DS <- prep_design(P); x <- P$d[[P$ref]]
    beta <- log(1.10) / 10; gam <- rep(0, ncol(P$Z) - 1)                         # γ 暂取 0（见文件头）
    lin0 <- drop(P$Z[, -1, drop = FALSE] %*% gam) + beta * x
    alpha <- uniroot(function(a) mean(plogis(a + lin0)) - 0.25, c(-10, 5))$root
    pr <- plogis(alpha + lin0)
    # 每次模拟的结果（CI 端点与失败比例，均为汇总数字）单独保存，可断点续跑（本机 R 进程偶有无报错退出）
    PD <- file.path(U9_DIR, "U10E_sim_parts"); dir.create(PD, showWarnings = FALSE)
    W <- list(); F <- numeric(); t0 <- Sys.time()
    for (s in seq_len(NSIM)) {
      pf <- file.path(PD, sprintf("%s_%03d.rds", co, s))
      if (file.exists(pf) && is.null(tryCatch(readRDS(pf), error = function(e) NULL))) unlink(pf)   # 进程中断留下的空文件或残缺文件视为未完成
      if (!file.exists(pf) && identical(Sys.getenv("U10E_AGG_ONLY"), "1")) next          # 只汇总已完成的模拟（重试次数用完时出部分结果）
      if (!file.exists(pf)) {
        set.seed(SEED_SIM + s); y <- rbinom(length(pr), 1, pr)
        r <- boot_run(P, DS, y, NBOOT_SIM, SEED_SIM + 100000 + s, linear = FALSE)
        w <- if (is.null(r$pt) || is.null(r$bt)) NULL else rbindlist(lapply(names(P$fams), function(f) rbindlist(lapply(CS, function(cc) {
          e1 <- exp(ci_of(r$bt, paste0(f, ".E1_logratio_", cc))); e2 <- ci_of(r$bt, paste0(f, ".E2_rddiff_pp_", cc))
          data.table(sim = s, 版本 = f, c = cc, e1_lo = e1[1], e1_hi = e1[2], e2_lo = e2[1], e2_hi = e2[2], e1_pt = exp(r$pt[[paste0(f, ".E1_logratio_", cc)]])) }))))
        saveRDS(list(w = w, fail = r$fail), paste0(pf, ".tmp")); file.rename(paste0(pf, ".tmp"), pf)   # 写完再改名，中断不留残缺文件
        if (s %% 20 == 0) message(format(Sys.time(), "%H:%M:%S"), " ", co, " 模拟 ", s, " / ", NSIM)
      }
      x <- readRDS(pf); F[s] <- x$fail; if (!is.null(x$w)) W[[length(W) + 1]] <- x$w
    }
    list(W = rbindlist(W), fail = F, n = nrow(P$d), alpha = alpha, secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))
  }
  S <- lapply(setNames(COH, COH), sim_one)
  TAB <- rbindlist(lapply(COH, function(co) S[[co]]$W[, .(队列 = co, 有效模拟次数 = .N,
    E1_CI宽度_期望 = mean(e1_hi - e1_lo), E1_CI宽度_MCSE = sd(e1_hi - e1_lo) / sqrt(.N), E1_CI宽度_中位 = median(e1_hi - e1_lo),
    E1_CI落在0.95至1.05内的比例 = mean(e1_lo >= 0.95 & e1_hi <= 1.05), E1_CI落在0.90至1.11内的比例 = mean(e1_lo >= 0.90 & e1_hi <= 1.11),
    E2_CI宽度_期望_百分点 = mean(e2_hi - e2_lo), E2_CI宽度_MCSE = sd(e2_hi - e2_lo) / sqrt(.N), E2_CI落在正负1内的比例 = mean(e2_lo >= -1 & e2_hi <= 1)), by = .(版本, c)]))
  setcolorder(TAB, c("队列", "版本", "c")); fwrite(TAB, file.path(U9_DIR, "U10_moduleE_precision.csv"))
  f4 <- function(d) { d <- copy(d); for (cc in names(d)) if (is.numeric(d[[cc]]) && !cc %in% c("c", "有效模拟次数")) set(d, j = cc, value = sprintf("%.3f", d[[cc]])); d }
  md <- c("# U10 模块 E：精度估计（模拟结局，不使用真实结局）", "",
    paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U10_moduleE.R`（U10E_MODE=simulated）"), "",
    sprintf("**设定**：人群为 A-MOVER（%d）与 A-VitalDB（%d，协变量完整），暴露与协变量为真实值，结局为模拟：logit P = α + γ'Z + log(1.10) × 参照暴露/10；α 使边际风险为 0.25（MOVER α = %.3f，VitalDB α = %.3f）。", S$MOVER$n, S$VitalDB$n, S$MOVER$alpha, S$VitalDB$alpha),
    "**γ 暂取 0**：用户要求协变量效应取 R0 主模型系数，但 R0 输出中只有暴露项的估计、没有协变量系数；取得这些系数需要在真实结局上重新拟合 R0 模型，本批规定不使用真实结局，因此暂取 0，见 U10_待决定.md。协变量对结局的效应会略微改变 CI 宽度，本表应视为近似。", "",
    sprintf("模拟 %d 次（种子 20261013 + 序号），每次配对 bootstrap %d 次（正式分析为 2,000 次；CI 宽度的期望值对此不敏感，但单次 CI 的端点有额外的蒙特卡洛误差）；样条节点 1.00 / 15.00 / 73.90；r = 5；c = 30、60。E1 宽度在 OR 之比尺度上（上限 − 下限）；主要界限 0.95–1.05 的宽度为 0.10，敏感性界限 0.90–1.11 的宽度为 0.21。E2 宽度单位为百分点，草稿界限 ±1 个百分点（宽度 2）。",
            NSIM, NBOOT_SIM), "",
    sprintf("**实际完成的模拟**：MOVER %d / %d，VitalDB %d / %d%s。", uniqueN(S$MOVER$W$sim), NSIM, uniqueN(S$VitalDB$W$sim), NSIM,
            if (identical(Sys.getenv("U10E_AGG_ONLY"), "1")) "（本机 R 进程反复无报错退出，重试次数用完后先汇总已完成的部分；其余可断点续跑补齐，见 U10_待决定.md）" else ""), "",
    "## 期望 CI 宽度", "", mdt(f4(TAB)), "",
    sprintf("bootstrap 失败比例（各次模拟的平均）：MOVER %.2f%%，VitalDB %.2f%%。用时：MOVER %.0f 分钟，VitalDB %.0f 分钟。", 100 * mean(S$MOVER$fail), 100 * mean(S$VitalDB$fail), S$MOVER$secs / 60, S$VitalDB$secs / 60), "",
    "读法：方案草稿 §2.4 规定，若 c = 60 的期望 CI 宽度超过界限宽度，则事先说明「无法判断」很可能出现，判定规则不变。")
  writeLines(md, file.path(OUT_DIR, "U10_moduleE_precision.md")); message("完成：output_safe/U10_moduleE_precision.md")
} else stop("real 模式在方案 v2 登记之前不运行")
