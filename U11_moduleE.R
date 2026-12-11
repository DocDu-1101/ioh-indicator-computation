# ============================================================
# 方案 v2 第 2 稿模块 E（§2）的设计计算：精度估计（U11 第 6 项；2026-10-12，方案 v2 登记之前；只用模拟结局）
# 在 U10_moduleE.R 的基础上（模型、节点、协变量、bootstrap 做法、失败规则都不变），改动：
#   (1) 协变量效应 γ 改用方案第 2 稿 §3.2 的事先确定值，唯一定义在 U11_gamma.R（与模块 F 共用）；
#   (2) 参照点 r = 5、10、15 在同一次拟合里一起算（§2.3：r 由本计算选定）；
#   (3) 增加每个版本自身样条对比（c 对 r，log OR）的 CI 宽度及其与参照版本之比（相对效率，§3.5 的同一指标）。
# 人群：A-MOVER（320）、A-VitalDB（协变量完整 738）；版本：参照（MOVER R1；VitalDB R-hi）、D1–D4、VitalDB R1；起点同 v1.1
# 模拟：logit P = α + γ'Z + log(1.10) × 参照暴露 / 10；α 使边际风险为 0.25。每个队列 U11E_NSIM 次（默认 200），每次配对 bootstrap U11E_NBOOT_SIM 次（默认 200）
# 种子与 U10 相同：模拟 20261013 + 序号；bootstrap 20261013 + 100000 + 序号
# 只运行模拟模式；不读取真实结局（build_pop 断言）。每次模拟的汇总结果单独保存在 output_safe/U9_tables/U11E_sim_parts/，可断点续跑
# 输出：output_safe/U11_moduleE_precision.md；表 output_safe/U9_tables/U11_moduleE_precision.csv、U11_moduleE_releff.csv、U11_moduleE_r_choice.csv
# U12 改动（方案第 3 稿 §2.3；不影响模拟模式已保存的结果，E3 不在模拟汇总中）：
#   (4) E3 的网格改为 0–60 分钟，每条曲线相对于它在 r 的值（原为 r–60 分钟）；
#   (5) 增加置换结局试跑模式（U10E_MODE=permuted，默认；同 U10_moduleE.R：结局在患者间整体置换，全部数值打码，bootstrap U11E_NBOOT 次，默认 2,000）
#       → output_safe/U12_moduleE_dryrun.md；real 模式在方案 v2 登记之前不运行；
#   (6) U11E_LIB_ONLY=1 时只定义函数、不运行（供 tests/test_U12.R 检查 E3）
# ============================================================
source("config.R"); source("U_vitaldb_prep.R"); source("U_retry.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U11_gamma.R"); source("U15_stability.R")
LIB_ONLY <- identical(Sys.getenv("U11E_LIB_ONLY"), "1")
MODE <- if (LIB_ONLY) "lib" else u10_mode()
# U15：real 模式已实现（结局保护见 U10_outcome_guard.R::u10_mode，须 U_REAL_OUTCOME=YES_AFTER_OSF_V2）
KNOTS <- c(1, 15, 73.9); R_PTS <- c(5, 10, 15); CS <- c(30, 60); GRID <- 0:60                       # U12：E3 网格 0–60 分钟（原为 min(R_PTS):60）
NBOOT <- as.integer(Sys.getenv("U11E_NBOOT", "2000")); SEED <- 20261009
# U13 分段运行（方案第 4 稿 §3.7）：U11E_CHUNK=1 时只计算 U11E_COHORTS（逗号分隔）中模拟序号 U11E_SIM_FROM–U11E_SIM_TO 的部分并保存，
# 已存在的部分不重算，不汇总、不写报告；汇总另用 U11E_AGG_ONLY=1。每次模拟的种子只由模拟序号决定（20261013 + 序号），与分段方式无关
CHUNK <- identical(Sys.getenv("U11E_CHUNK"), "1")
CHUNK_COH <- strsplit(Sys.getenv("U11E_COHORTS", "MOVER,VitalDB"), ",")[[1]]
SIM_FROM <- as.integer(Sys.getenv("U11E_SIM_FROM", "1")); SIM_TO <- as.integer(Sys.getenv("U11E_SIM_TO", "0"))
if (CHUNK && (!all(CHUNK_COH %in% c("MOVER", "VitalDB")) || is.na(SIM_FROM) || is.na(SIM_TO) || SIM_FROM < 1 || SIM_TO < SIM_FROM)) stop("分段参数不对")
NSIM <- as.integer(Sys.getenv("U11E_NSIM", "200")); NBOOT_SIM <- as.integer(Sys.getenv("U11E_NBOOT_SIM", "200"))
SEED_SIM <- 20261013
basis <- function(x) Hmisc::rcspline.eval(x, knots = KNOTS, inclx = TRUE)
RC <- CJ(r = R_PTS, c = CS); RC[, key := sprintf("r%d_c%d", r, c)]

# ---------- 人群（只读需要的列；断言不读取结局） ----------
build_pop <- function(cohort, with_outcome = FALSE) {                        # with_outcome 只在置换模式下为 TRUE（U12，同 U10_moduleE.R）
  if (cohort == "MOVER") {
    met <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds"))$metrics; ref <- "R1"
    cols <- c("LOG_ID", "age", "asa", "proc_group", "mis", "case_min", if (with_outcome) "primary"); if (!with_outcome) assert_no_outcome(cols, OUTCOME_COLS_ANALYSIS)
    a <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = cols, colClasses = list(character = "LOG_ID"))
    a[, `:=`(asa3 = factor(fcase(asa <= 2, "1-2", asa == 3, "3", asa >= 4, "4-5"), levels = c("1-2", "3", "4-5")), proc = factor(proc_group), log_dur = log(case_min))]
  } else {
    met <- readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds"))$metrics; ref <- "Rhi"
    ids <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]
    cols <- c("caseid", "age", "sex", "asa", "approach", "anestart", "aneend", "emop", "preop_htn", "preop_dm", "preop_cr", "preop_hb", if (with_outcome) c("dis", "opend", "death_inhosp"))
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

# ---------- 拟合（同 U10_moduleE.R：不收敛或任何警告 → 失败；只有暴露项系数为 NA 才算失败） ----------
fit1 <- function(X, y, n_expo) { warn <- FALSE
  f <- withCallingHandlers(glm.fit(X, y, family = binomial()), warning = function(w) { warn <<- TRUE; invokeRestart("muffleWarning") })
  cf <- f$coefficients; k <- (length(cf) - n_expo + 1):length(cf)
  if (!f$converged || warn || anyNA(cf[k])) { note_v11_fail(); return(NULL) }
  if (!stab_ok(X, y, cf, k)) return(NULL)                                          # U15：稳定性检查（U15_stability.R）
  cf[is.na(cf)] <- 0; cf }
prep_design <- function(P) {
  cols <- c(P$ref, unlist(P$fams, use.names = FALSE)); pts <- c(R_PTS, CS)
  Bp <- basis(pts)
  list(Bs = lapply(setNames(cols, cols), function(v) basis(P$d[[v]])), Bp = Bp,
       D = Bp[match(RC$c, pts), , drop = FALSE] - Bp[match(RC$r, pts), , drop = FALSE],     # 每个 (r, c) 的基函数之差
       Bg = basis(GRID), pz = ncol(P$Z))
}
# 一组患者（行号 i）上的全部估计量；任一拟合失败 → NULL（该次重抽样计为失败）
estimate <- function(P, DS, y, i) {
  Z <- P$Z[i, , drop = FALSE]; yy <- y[i]; pz <- DS$pz; pts <- c(R_PTS, CS)
  one <- function(v) {
    cs <- fit1(cbind(Z, DS$Bs[[v]][i, , drop = FALSE]), yy, 2); if (is.null(cs)) return(NULL)
    bs <- cs[-seq_len(pz)]; eta <- drop(Z %*% cs[seq_len(pz)])
    risk <- vapply(seq_along(pts), function(k) mean(plogis(eta + sum(DS$Bp[k, ] * bs))), numeric(1))           # g 计算：全体设为各点
    c0 <- drop(DS$Bg %*% bs)
    list(lor = drop(DS$D %*% bs), rd = risk[match(RC$c, pts)] - risk[match(RC$r, pts)],
         curve = lapply(R_PTS, function(r) c0 - sum(DS$Bp[match(r, pts), ] * bs)))                       # U12：0–60 分钟全程，相对于该曲线在 r 的值
  }
  R <- one(P$ref); if (is.null(R)) return(NULL)
  out <- list(ref = c(setNames(R$lor, paste0("lor_ref_", RC$key)), setNames(100 * R$rd, paste0("rd_ref_", RC$key))))
  for (f in names(P$fams)) {
    E <- lapply(P$fams[[f]], one); if (any(vapply(E, is.null, logical(1)))) return(NULL)
    lor <- rowMeans(sapply(E, `[[`, "lor")); rd <- rowMeans(sapply(E, `[[`, "rd"))
    e3 <- vapply(seq_along(R_PTS), function(k) max(abs(Reduce(`+`, lapply(E, function(e) e$curve[[k]])) / length(E) - R$curve[[k]])), numeric(1))
    out[[f]] <- c(setNames(lor - R$lor, paste0("E1_logratio_", RC$key)), setNames(100 * (rd - R$rd), paste0("E2_rddiff_pp_", RC$key)),
                  setNames(lor, paste0("lor_ver_", RC$key)), setNames(100 * rd, paste0("rd_ver_", RC$key)), setNames(e3, paste0("E3_maxabs_r", R_PTS)))
  }
  unlist(out)
}
boot_run <- function(P, DS, y, nboot, seed) {
  pt <- retry_call(estimate, P, DS, y, seq_len(nrow(P$d)))
  set.seed(seed); n <- nrow(P$d); idx <- matrix(sample.int(n, n * nboot, replace = TRUE), n, nboot)
  bt <- lapply(seq_len(nboot), function(b) { r <- retry_call(estimate, P, DS, y, idx[, b]); if (is_retry_fail(r) || is.null(r)) NULL else r })
  ok <- !vapply(bt, is.null, logical(1))
  list(pt = if (is_retry_fail(pt)) NULL else pt, bt = if (any(ok)) do.call(rbind, bt[ok]) else NULL, fail = mean(!ok))
}
ci_of <- function(BT, nm) quantile(BT[, nm], c(.025, .975), na.rm = TRUE, names = FALSE)

COH <- c("MOVER", "VitalDB")
source("U15_moduleE_full.R", local = TRUE)                                                   # U15：完整分析（E1–E5、节点敏感性分析、分类与报告）
# ================= 置换结局试跑与真实结局（U15：完整分析，分段 bootstrap） =================
# 阶段（U11E_STAGE）：chunk = 计算一个队列（U11E_COHORTS）第 U11E_BOOT_FROM–U11E_BOOT_TO 次重抽样（0 = 全样本）并存文件；
#   assemble = 汇总两个队列的全部分段并写报告；all（默认）= 在一个进程中做完全部（只供小规模检查，正式运行用分段）
# 分段目录：U11E_BOOT_DIR；未设置时，双次运行中为 <U14_RESULT_DIR>/boot_parts，否则为 derived_local/U15E_boot/<模式>
STAGE <- Sys.getenv("U11E_STAGE", "all")
BOOT_DIR <- { d <- Sys.getenv("U11E_BOOT_DIR"); if (nzchar(d)) d else if (nzchar(Sys.getenv("U14_RESULT_DIR"))) file.path(Sys.getenv("U14_RESULT_DIR"), "boot_parts") else file.path(LOCAL_DIR, "U15E_boot", MODE) }
OUTP <- c(permuted = "U15_moduleE_dryrun", real = "U15_moduleE_results")
y_of <- function(P) { y <- P$d$primary; if (MODE == "permuted") { set.seed(20261011); y <- y[sample.int(length(y))] }; y }   # 置换：整体置换（同 U10 / U12）
meta_of <- function(P, DS) list(n = nrow(P$d), fams = names(P$fams), fam_cols = P$fams, own = DS$own, ref = P$ref,
                                n_ge = setNames(vapply(CS, function(cc) sum(P$d[[P$ref]] >= cc), numeric(1)), paste0("c", CS)))
run_chunk_E <- function(co, b_from, b_to) {
  dir.create(BOOT_DIR, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(BOOT_DIR, sprintf("%s_b%04d-%04d.rds", co, b_from, b_to)); if (file.exists(f)) return(invisible(FALSE))
  P <- build_pop(co, with_outcome = TRUE); DS <- prep_full(P); y <- y_of(P)
  res <- boot_chunk_E(P, DS, y, b_from, b_to)
  saveRDS(list(meta = meta_of(P, DS), res = res), paste0(f, ".tmp")); file.rename(paste0(f, ".tmp"), f); invisible(TRUE)
}
assemble_report_E <- function() {
  RES <- lapply(setNames(COH, COH), function(co) assemble_E(BOOT_DIR, co))
  SUP <- lapply(RES, function(X) as.list(X$meta$n_ge)); RS <- results_E(RES, SUP); E4 <- e4_table()
  u14_save(list(RS = RS, E4 = E4, pt = lapply(RES, `[[`, "pt"), fail = lapply(RES, `[`, c("fail", "fail_stab", "fail_v11", "fail_err"))), "moduleE_full")
  report_E(RS, E4, SUP, MODE, file.path(OUT_DIR, paste0(OUTP[[MODE]], ".md")), fig = file.path(OUT_DIR, paste0(OUTP[[MODE]], "_E3.png")), csv = file.path(OUT_DIR, paste0(OUTP[[MODE]], "_E3.csv")))
  message("完成：", OUTP[[MODE]], ".md")
}
if (MODE %in% c("permuted", "real")) {
  if (STAGE == "chunk") { cos <- strsplit(Sys.getenv("U11E_COHORTS", ""), ",")[[1]]; bf <- as.integer(Sys.getenv("U11E_BOOT_FROM")); bt <- as.integer(Sys.getenv("U11E_BOOT_TO"))
    if (length(cos) != 1 || !cos %in% COH || anyNA(c(bf, bt)) || bf < 0 || bt > NBOOT_E || bt < bf) stop("分段参数不对（U11E_COHORTS 一个队列；U11E_BOOT_FROM / TO 在 0–2000）")
    t0 <- Sys.time(); run_chunk_E(cos, bf, bt); message(sprintf("CHUNK_DONE %s b%d-%d %.1f 秒", cos, bf, bt, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  } else if (STAGE == "assemble") assemble_report_E()
  else if (STAGE == "all") { for (co in COH) run_chunk_E(co, 0, NBOOT_E); assemble_report_E() }
  else stop("U11E_STAGE 只能是 chunk、assemble 或 all")
}
# ================= 模拟 =================
# ================= 模拟检查（U15 第 9 项）：U10E_MODE=simulated 且 U11E_SIMCHECK=1 =================
# U11E_STAGE=chunk：计算模拟序号 U11E_SIM_FROM–U11E_SIM_TO（两个队列）；assemble：汇总 U11E_NSIM_CHECK 次并写报告
SIMCHECK <- identical(Sys.getenv("U11E_SIMCHECK"), "1")
if (MODE == "simulated" && SIMCHECK) {
  NSIM_CHECK <- as.integer(Sys.getenv("U11E_NSIM_CHECK", "20")); NB_CHECK <- as.integer(Sys.getenv("U11E_NBOOT_CHECK", "200"))
  CK_DIR <- file.path(U9_DIR, Sys.getenv("U11E_CHECK_DIR", "U15E_simcheck"))
  CK_OUT <- Sys.getenv("U11E_CHECK_OUT", "U15_moduleE_simcheck")                     # U16：输出文件名前缀（默认同 U15）
  st <- Sys.getenv("U11E_STAGE", "all")
  if (st == "chunk") { t0 <- Sys.time(); simcheck_chunk(SIM_FROM, SIM_TO, NB_CHECK, CK_DIR); message(sprintf("CHUNK_DONE simcheck %d-%d %.1f 秒", SIM_FROM, SIM_TO, as.numeric(difftime(Sys.time(), t0, units = "secs")))) }
  else if (st == "assemble") { simcheck_report(CK_DIR, NSIM_CHECK, file.path(OUT_DIR, paste0(CK_OUT, ".md")), file.path(OUT_DIR, paste0(CK_OUT, "_E3.png"))); message("完成：", CK_OUT, ".md") }
  else { simcheck_chunk(1, NSIM_CHECK, NB_CHECK, CK_DIR); simcheck_report(CK_DIR, NSIM_CHECK, file.path(OUT_DIR, paste0(CK_OUT, ".md")), file.path(OUT_DIR, paste0(CK_OUT, "_E3.png"))) }
}
if (MODE == "simulated" && !SIMCHECK) {
sim_one <- function(co) {
  P <- build_pop(co); DS <- prep_design(P); x <- P$d[[P$ref]]
  gam <- gamma_for(colnames(P$Z)[-1])                                                    # 方案第 2 稿 §3.2（U11_gamma.R）
  beta <- log(1.10) / 10; lin0 <- drop(P$Z[, -1, drop = FALSE] %*% gam) + beta * x
  alpha <- uniroot(function(a) mean(plogis(a + lin0)) - 0.25, c(-15, 10), tol = 1e-10)$root
  pr <- plogis(alpha + lin0)
  PD <- file.path(U9_DIR, Sys.getenv("U11E_PARTS", "U11E_sim_parts")); dir.create(PD, showWarnings = FALSE)
  W <- list(); F <- numeric(); t0 <- Sys.time()
  rng <- if (CHUNK) seq(SIM_FROM, SIM_TO) else seq_len(NSIM)                      # U13 分段：只算本段的模拟序号
  for (s in rng) {
    pf <- file.path(PD, sprintf("%s_%03d.rds", co, s))
    if (file.exists(pf) && !identical(tryCatch(readRDS(pf)$nboot, error = function(e) NULL), NBOOT_SIM)) unlink(pf)   # 中断留下的残缺文件、或 bootstrap 次数不同的文件视为未完成
    if (!file.exists(pf) && identical(Sys.getenv("U11E_AGG_ONLY"), "1")) next
    if (!file.exists(pf)) {
      set.seed(SEED_SIM + s); y <- rbinom(length(pr), 1, pr)
      r <- boot_run(P, DS, y, NBOOT_SIM, SEED_SIM + 100000 + s)
      w <- if (is.null(r$pt) || is.null(r$bt)) NULL else rbindlist(lapply(names(P$fams), function(f) rbindlist(lapply(seq_len(nrow(RC)), function(k) { kk <- RC$key[k]
        e1 <- exp(ci_of(r$bt, paste0(f, ".E1_logratio_", kk))); e2 <- ci_of(r$bt, paste0(f, ".E2_rddiff_pp_", kk))
        lv <- ci_of(r$bt, paste0(f, ".lor_ver_", kk)); lr <- ci_of(r$bt, paste0("ref.lor_ref_", kk))
        data.table(sim = s, 版本 = f, r = RC$r[k], c = RC$c[k], e1_lo = e1[1], e1_hi = e1[2], e2_lo = e2[1], e2_hi = e2[2], e1_pt = exp(r$pt[[paste0(f, ".E1_logratio_", kk)]]),
                   lv_lo = lv[1], lv_hi = lv[2], lr_lo = lr[1], lr_hi = lr[2], lv_pt = r$pt[[paste0(f, ".lor_ver_", kk)]], lr_pt = r$pt[[paste0("ref.lor_ref_", kk)]]) }))))
      saveRDS(list(w = w, fail = r$fail, nboot = NBOOT_SIM), paste0(pf, ".tmp")); file.rename(paste0(pf, ".tmp"), pf)   # 写完再改名
      if (s %% 10 == 0) message(format(Sys.time(), "%H:%M:%S"), " ", co, " 模拟 ", s, " / ", NSIM)
    }
    x2 <- readRDS(pf); F[s] <- x2$fail; if (!is.null(x2$w)) W[[length(W) + 1]] <- x2$w
  }
  list(W = rbindlist(W), fail = F, n = nrow(P$d), alpha = alpha, gam = gam, secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}
if (CHUNK) {                                                                      # U13 分段模式：只保存本段，不汇总、不写报告
  t0c <- Sys.time(); invisible(lapply(CHUNK_COH, sim_one))
  message(sprintf("CHUNK_DONE %s %d-%d %.1f 秒", paste(CHUNK_COH, collapse = ","), SIM_FROM, SIM_TO, as.numeric(difftime(Sys.time(), t0c, units = "secs"))))
} else {
S <- lapply(setNames(COH, COH), sim_one)

# ---------- 汇总 ----------
TAB <- rbindlist(lapply(COH, function(co) S[[co]]$W[, .(队列 = co, 有效模拟次数 = .N,
  E1_CI宽度_期望 = mean(e1_hi - e1_lo), E1_CI宽度_MCSE = sd(e1_hi - e1_lo) / sqrt(.N), E1_CI宽度_中位 = median(e1_hi - e1_lo),
  E1_CI落在0.95至1.05内的比例 = mean(e1_lo >= 0.95 & e1_hi <= 1.05), E1_CI落在0.90至1.11内的比例 = mean(e1_lo >= 0.90 & e1_hi <= 1.11),
  E2_CI宽度_期望_百分点 = mean(e2_hi - e2_lo), E2_CI宽度_MCSE = sd(e2_hi - e2_lo) / sqrt(.N), E2_CI落在正负1内的比例 = mean(e2_lo >= -1 & e2_hi <= 1)), by = .(版本, r, c)]))
setcolorder(TAB, c("队列", "版本", "r", "c")); fwrite(TAB, file.path(U9_DIR, "U11_moduleE_precision.csv"))
# 相对效率：版本自身样条对比（log OR，c 对 r，起点平均）的 CI 宽度与参照版本之比；另报各次模拟点估计的经验 SE 之比（与模块 F 的定义相同）
emp_ratio_mcse <- function(a, b, B = 500, seed = 20261402) { set.seed(seed); n <- length(a)
  sd(replicate(B, { i <- sample.int(n, n, replace = TRUE); sd(a[i]) / sd(b[i]) })) }
REF <- rbindlist(lapply(COH, function(co) S[[co]]$W[, .(队列 = co, 有效模拟次数 = .N, 版本CI宽度_log = mean(lv_hi - lv_lo), 参照CI宽度_log = mean(lr_hi - lr_lo),
  CI宽度之比 = mean(lv_hi - lv_lo) / mean(lr_hi - lr_lo), CI宽度之比_MCSE = sd((lv_hi - lv_lo) / (lr_hi - lr_lo)) / sqrt(.N),
  经验SE之比 = sd(lv_pt) / sd(lr_pt), 经验SE之比_MCSE = emp_ratio_mcse(lv_pt, lr_pt)), by = .(版本, r, c)]))
setcolorder(REF, c("队列", "版本", "r", "c")); fwrite(REF, file.path(U9_DIR, "U11_moduleE_releff.csv"))
# 按 §2.3 选 r：两个队列 D3、c = 60 的 E1 期望 CI 宽度的平均值最小者
CH <- TAB[版本 == "D3" & c == 60, .(队列, r, w = E1_CI宽度_期望, mcse = E1_CI宽度_MCSE)]
CHW <- dcast(CH, r ~ 队列, value.var = "w"); CHW[, 两队列平均 := (MOVER + VitalDB) / 2]
CHW[, 平均_MCSE := CH[, .(m = sqrt(sum(mcse^2)) / 2), by = r][match(CHW$r, r)]$m]
R_SEL <- CHW[which.min(两队列平均)]$r; CHW[, 选中 := ifelse(r == R_SEL, "是", "")]
fwrite(CHW, file.path(U9_DIR, "U11_moduleE_r_choice.csv"))

f3 <- function(d) { d <- copy(d); for (cc in names(d)) if (is.numeric(d[[cc]]) && !cc %in% c("r", "c", "有效模拟次数")) set(d, j = cc, value = sprintf("%.3f", d[[cc]])); d }
md <- c("# U11 模块 E：精度估计与参照点 r 的选择（模拟结局，不使用真实结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U11_moduleE.R`（γ 在 `U11_gamma.R`，与模块 F 共用）"), "",
  sprintf("**设定**：人群为 A-MOVER（%d）与 A-VitalDB（%d，协变量完整），暴露与协变量为真实值，结局为模拟：logit P = α + γ'Z + log(1.10) × 参照暴露/10；α 使边际风险为 0.25（MOVER α = %.3f，VitalDB α = %.3f）。",
          S$MOVER$n, S$VitalDB$n, S$MOVER$alpha, S$VitalDB$alpha),
  sprintf("**γ（方案第 2 稿 §3.2，每单位 log OR）**：%s。", paste(sprintf("%s %.4f", names(S$MOVER$gam), S$MOVER$gam), collapse = "；")), "",
  sprintf("模拟 %d 次（种子 20261013 + 序号，与 U10 相同），每次配对 bootstrap %d 次；样条节点 1.00 / 15.00 / 73.90；r = 5、10、15 在同一次拟合中计算；c = 30、60。E1 宽度在 OR 之比尺度上（上限 − 下限）：主要界限 0.95–1.05 宽 0.10，敏感性界限 0.90–1.11 宽 0.21。E2 宽度单位为百分点（草稿界限 ±1，宽 2）。", NSIM, NBOOT_SIM), "",
  sprintf("**实际完成的模拟**：MOVER %d / %d，VitalDB %d / %d%s。", uniqueN(S$MOVER$W$sim), NSIM, uniqueN(S$VitalDB$W$sim), NSIM,
          if (identical(Sys.getenv("U11E_AGG_ONLY"), "1")) "（只汇总已完成的部分）" else ""), "",
  "## 参照点 r 的选择（方案第 2 稿 §2.3）", "",
  "规则：取两个队列 D3、c = 60 的 E1 期望 CI 宽度的平均值，最小的那个 r。", "", mdt(f3(CHW)), "",
  sprintf("**选出 r = %d 分钟。**", R_SEL), "",
  "## E1、E2 期望 CI 宽度（全部版本、r、c）", "", mdt(f3(TAB[order(队列, r, c, 版本)])), "",
  "## 版本自身样条对比的 CI 宽度与相对效率", "",
  "log OR（c 对 r）尺度。CI 宽度之比 = 版本 CI 宽度的期望 ÷ 参照 CI 宽度的期望；经验 SE 之比 = 各次模拟点估计的标准差之比（模块 F 的相对效率定义）。> 1 表示版本的剂量反应曲线更不精确。", "",
  mdt(f3(REF[order(队列, r, c, 版本)])), "",
  sprintf("bootstrap 失败比例（各次模拟的平均）：MOVER %.2f%%，VitalDB %.2f%%。本次运行用时：MOVER %.0f 分钟，VitalDB %.0f 分钟（断点续跑时只计本次）。", 100 * mean(S$MOVER$fail), 100 * mean(S$VitalDB$fail), S$MOVER$secs / 60, S$VitalDB$secs / 60))
writeLines(md, file.path(OUT_DIR, "U11_moduleE_precision.md")); message("完成：output_safe/U11_moduleE_precision.md；r = ", R_SEL)
}
}
