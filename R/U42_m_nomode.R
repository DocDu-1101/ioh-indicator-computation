# U42 夜间续跑（2026-10-30）：R/U28_m.R 的副本，只去掉 u28_mode() 与 M_<人群>.md 中的模式标注。模块 M 只用暴露数据；作者不在，今晚不使用真实结局的口令，
#   而 u28_mode() 在真实模式下要求口令。先例：R/U30_aggregation.R、R/U35_run.R（读法与 R/U28_m.R 相同，不调用 u28_mode，因为不涉及结局）。其余逐字相同
# ============================================================
# U28 模块 M 驱动（OSF v3.0 §5）：Rscript R/U28_m.R <R0|C|VDB>；只用暴露数据
#   读数据后调用 R/U28_lib_m.R::m_population（计算全部在函数中，单元测试 tests/test_U28_pipeline.R 用合成数据调用同一函数）
#   输出（U28_OUT 目录；登记前只在遮蔽演练中运行，输出不看）：M_<pop>_cases.csv（每台一行）、M_<pop>_<项>.csv、M_<pop>.md
#   确定性核对（不符即停止）：引擎组合逐台重现冻结的引擎分钟数（R0：exposure_ioh；人群 C：c0b-exposure-r3 的 H1；VitalDB：v1.1 的每分钟序列 + bp_metrics），动脉线台数 320 / 534 / 745
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
source("R/U28_lib_m.R"); source("R/U28_lib_c1.R"); source("R/U28_data.R")
pop <- commandArgs(TRUE)[1]; stopifnot(pop %in% c("R0", "C", "VDB"))
if (pop == "C") { d <- load_C(); ids <- d$LOG_ID; rd <- m_readings_mover(raw_C(ids)); it <- info_times(ids)
  tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e); art_ref <- d[art == 1]$LOG_ID; eng_ref <- d[, .(LOG_ID, Href = H1)]; n_art <- 534L; fl <- TRUE }
if (pop == "R0") { a <- r0_ids(); ids <- a$LOG_ID; rd <- m_readings_mover(raw_R0(ids)); it <- info_times(ids)
  tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e); art_ref <- a[bp_source == "有创动脉"]$LOG_ID
  eng_ref <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), select = c("LOG_ID", "min_below65"), colClasses = list(character = "LOG_ID"))[LOG_ID %in% ids, .(LOG_ID, Href = min_below65)]; n_art <- 320L; fl <- TRUE }
if (pop == "VDB") { v <- vdb_main(); rd <- m_readings_vitaldb(v$rd)
  tm <- m_tm_vitaldb(v$cs$caseid, v$cs$casestart, v$cs$caseend, v$cs$anestart, v$cs$aneend)
  T0 <- as.POSIXct("2000-01-01", tz = "UTC")                                        # v1.1 的写法（U12_lib.R 第 50–52 行）作为引擎参照
  ev <- bp_metrics(rd[, .(LOG_ID, t = T0 + t, map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))], tm[!is.na(eng_ws), .(LOG_ID, win_start = T0 + eng_ws, win_end = T0 + eng_we)], carry = 15)
  eng_ref <- ev[, .(LOG_ID, Href = min_below)]; art_ref <- ev[bp_source == "有创动脉"]$LOG_ID; n_art <- 745L; fl <- FALSE }
stopifnot(length(art_ref) == n_art)
R <- m_population(rd, tm, art_ref, eng_ref, fl, NBOOT, SEED_BOOT)
for (nm in names(R)) fwrite(R[[nm]], u28_out(sprintf("M_%s_%s.csv", pop, nm)))
writeLines(c(sprintf("# 模块 M：%s（U42 夜间续跑：不调用 u28_mode 的包装）", pop), "", "引擎组合逐台重现冻结的引擎分钟数，动脉线台数相符（核对通过才写出本文件）。各项结果见同目录的 CSV。"), u28_out(sprintf("M_%s.md", pop)))
u28_done(paste0("M_", pop))
