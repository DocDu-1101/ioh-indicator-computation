# ============================================================
# U28 模块 L 驱动（OSF v3.0 §6）：Rscript R/U28_l.R <C|R0|VDB>；计算在 R/U28_lib_l.R::l_population 中（单元测试用合成数据调用同一函数）
#   结局：masked 模式下病人层面的结局量在病人之间整体打乱后才形成；R0 与 VitalDB 先核对（不打乱时）重建的 O1 与已知的主要结局逐台相同，不符即停止
#   协变量：人群 C 核心集（8 df）；R0 为 U26 的核心集对应模型（年龄、ASA、log 手术时长、入路）；VitalDB 为模块 A 的协变量（年龄、ASA、术式组、入路、log 手术时长），完整病例 1,326
#   读同一 U28_OUT 目录中的 M_<pop>_cases.csv；输出 L_<pop>_*.csv、L_<pop>.md；不报 P 值
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/U24b_lib.R")
source("R/U28_lib_m.R"); source("R/U28_lib_c1.R"); source("R/U28_lib_l.R"); source("R/U28_data.R")
mode <- u28_mode(); pop <- commandArgs(TRUE)[1]; stopifnot(pop %in% c("R0", "C", "VDB"))
M <- fread(u28_out(sprintf("M_%s_cases.csv", pop)), colClasses = list(character = "LOG_ID"))
if (pop == "C") { d <- load_C(); Q <- mover_quantities(d$LOG_ID); if (mode == "masked") Q <- c_permute(Q)
  Y <- c_outcomes(Q, d$g8)$Y[, LOG_ID := d$LOG_ID]; X <- c_design(d)$Xc; rownames(X) <- d$LOG_ID; mover <- TRUE }
if (pop == "R0") { a <- r0_ids(); Q <- mover_quantities(a$LOG_ID)
  pr <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "primary"), colClasses = list(character = "LOG_ID"))[match(a$LOG_ID, LOG_ID)]
  stopifnot(identical(r0_outcomes(Q, a$proc_group)$O1, as.integer(pr$primary)))      # 不打乱时重建的 O1 = R0 的主要结局（逐台）
  if (mode == "masked") Q <- c_permute(Q)
  Y <- r0_outcomes(Q, a$proc_group)[, LOG_ID := a$LOG_ID]; X <- model.matrix(~ age + asa3 + log_dur + mis, a)[, -1, drop = FALSE]; rownames(X) <- a$LOG_ID; mover <- TRUE }
if (pop == "VDB") { v <- vdb_main(); pv <- pop_VDB(TRUE); Q <- vdb_quantities(v$ids$caseid); grp <- v$ids$grp
  o0 <- vdb_outcome1(Q, grp); stopifnot(identical(o0[match(pv$LOG_ID, Q$LOG_ID)], as.integer(pv$primary)))   # 不打乱时重建的 O1 = v1.1 主要结局（完整病例 1,326 例）
  if (mode == "masked") Q <- c_permute(Q)
  Y <- data.table(LOG_ID = Q$LOG_ID, O1 = vdb_outcome1(Q, grp)); X <- model.matrix(~ age + asa3 + proc + mis + log_dur, pv)[, -1, drop = FALSE]; rownames(X) <- pv$LOG_ID; mover <- FALSE }
R <- l_population(M, Y, X, mover, NBOOT, SEED_BOOT)
for (nm in names(R)) fwrite(R[[nm]], u28_out(sprintf("L_%s_%s.csv", pop, nm)))
writeLines(c(sprintf("# 模块 L：%s（%s 模式）", pop, mode), "", "结果见同目录的 CSV（描述、调整风险、标记的 OR）。不报 P 值。"), u28_out(sprintf("L_%s.md", pop)))
u28_done(paste0("L_", pop))
