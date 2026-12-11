# ============================================================
# U27 r2 worker（2026-10-22 18:00）：与 R/U27_power.R（tag u27-power-r1）相同，只改两处：载入 R/U27r2_lib.R（核心集改用登记方案的四大类），输出写到 derived_local/u27r2_<mode>/
#   用法：Rscript R/U27r2_power.R <time|full|full2> <情景编号，如 S01> <起始重复> <结束重复>
#   人群 C（tag c0b-exposure-r3 的 derived_local/C0b3_confirm_exposure.parquet）只读暴露与协变量列（R/U27_lib.R::C_COLS）；结局全部模拟
#   系数：derived_local/U27_r0_coefs.rds（与 r1 相同）
#   输出：derived_local/u27r2_<mode>/<情景>_<起>_<止>.rds（每次重复一行的模拟结果，不含任何病人行级数据）；已存在则跳过
# ============================================================
source("config.R"); source("R/U27r2_lib.R")
a <- commandArgs(TRUE); stopifnot(length(a) == 4, a[1] %in% c("time", "full", "full2"), a[2] %in% SCEN$id)   # full2：用同样的种子把正式运行完整重做一遍（双次运行一致性）
mode <- a[1]; sid <- a[2]; r0 <- as.integer(a[3]); r1 <- as.integer(a[4]); stopifnot(r0 >= 1, r1 >= r0, r1 <= 1000)
od <- file.path(LOCAL_DIR, paste0("u27r2_", mode)); dir.create(od, showWarnings = FALSE)
fo <- file.path(od, sprintf("%s_%04d_%04d.rds", sid, r0, r1))
if (file.exists(fo)) { message("已存在，跳过：", basename(fo)); quit(save = "no", status = 0) }
CF <- readRDS(file.path(LOCAL_DIR, "U27_r0_coefs.rds"))
stopifnot(identical(unname(CF$check), c("1.10 (1.04–1.17)", "1.12 (1.05–1.20)", "1.14 (1.04–1.23)")))
DS <- make_design(load_C(file.path(LOCAL_DIR, "C0b3_confirm_exposure.parquet")))
sc <- SCEN[SCEN$id == sid]; PR <- scen_probs(DS, CF, sc)
t0 <- proc.time()[["elapsed"]]
R <- rbindlist(lapply(r0:r1, function(r) { x <- one_rep(DS, PR, rep_seed(sc$s, r)); x[, rep := r] }), use.names = TRUE)
sec <- proc.time()[["elapsed"]] - t0
R[, scen := sid]
out <- list(R = R, sec = sec, retries = N_RETRY, a1 = PR$a1, a2 = PR$a2, a3 = PR$a3, mp = c(p1 = mean(PR$p1), p2 = mean(PR$p2), p3 = mean(PR$p3)),
            r_version = R.version.string, logistf = as.character(packageVersion("logistf")), rng = RNGkind(), date = Sys.time())
tmp <- paste0(fo, ".tmp"); saveRDS(out, tmp)
chk <- readRDS(tmp); stopifnot(isTRUE(all.equal(chk$R, R, tolerance = 0)))           # 读回核对（逐列内容；data.table 的内部指针属性读回后必然不同，不能用 identical）后再改名，避免留下半截文件
stopifnot(file.rename(tmp, fo))
message(sprintf("完成 %s 重复 %d–%d：%.1f 秒（每次 %.3f 秒）；运行错误重试 %d 次", sid, r0, r1, sec, sec / (r1 - r0 + 1), N_RETRY))
