# ============================================================
# U27 第 1 步（2026-10-21 夜）：在 R0 中按原模型重新拟合，取得模拟用的协变量系数（作者指令「没有的话，可以在 R0 中按原模型重新拟合，并写明」）
#   已有结果文件只保存了暴露系数，没有完整系数向量，因此重拟合：
#   O1 = R0 主分析完整模型（主要结局，COV_FULL，fit_glm）；O2 = U24 H3 的 R0 归类版本（存活者，COV_FULL）；O3 = U24b H2c（logistf 1.26.1，COV_FULL）
#   三个暴露 OR 须重现已报告值（1.10 (1.04–1.17)、1.12 (1.05–1.20)、1.14 (1.04–1.23)），不符即停止
# 读取 R0 真实结局（早已分析过）：须设置 U_REAL_OUTCOME=YES_AFTER_OSF_V2（只在运行命令的进程环境中设置），否则在读取任何数据之前停止
# 不碰人群 C 的任何结局。输出 derived_local/U27_r0_coefs.rds（只有系数，不含任何行级数据）
# ============================================================
if (!identical(Sys.getenv("U_REAL_OUTCOME"), "YES_AFTER_OSF_V2")) stop("已拦截：未设置读取真实结局的口令")
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/U24b_lib.R")
suppressPackageStartupMessages({ library(arrow); library(logistf) })
stopifnot(as.character(packageVersion("logistf")) == "1.26.1")
Z975 <- qnorm(0.975); f2 <- function(x) formatC(x, format = "f", digits = 2)
must <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) stop("步骤重试 3 次仍失败：", r$msg); r }
vc <- function(f) { W <- f$mu * (1 - f$mu); solve(crossprod(f$X, f$X * W)) }
# R0 数据（与 R/U26_composite.R 相同的写法）
dM <- pop_R0(TRUE)
ex <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "death"), colClasses = list(character = "LOG_ID"))
dM <- merge(dM, ex, by = "LOG_ID")
inf <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "DISCH_DISP"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
dM <- merge(dM, inf[LOG_ID %in% dM$LOG_ID], by = "LOG_ID")
rp <- as.data.table(read_parquet(file.path(LOCAL_DIR, "u24_reop_mover.parquet"))); rp[, keep2 := h2c_keep(rp)]
dM[, reop_c := as.integer(LOG_ID %in% rp[keep2 == TRUE]$LOG_ID)]
dM[, nh_r0 := fifelse(death == 0 & !is.na(DISCH_DISP), as.integer(!grepl("^Home", DISCH_DISP)), NA_integer_)]
setorder(dM, LOG_ID); stopifnot(nrow(dM) == 730)
lin_all <- function(d, y) { d <- droplevels(d); Z <- zmat(d, COV_FULL); X <- cbind(Z, x10 = d$H1 / 10); f <- must(function() fit_glm(X, d[[y]]))
  if (is.null(f)) stop("拟合失败：", y); k <- ncol(X); se <- sqrt(vc(f)[k, k]); list(coef = setNames(f$coef, colnames(X)), b = f$coef[k], se = se, n = nrow(d), ev = sum(d[[y]])) }
o1 <- lin_all(dM, "primary"); o2 <- lin_all(dM[death == 0 & !is.na(nh_r0)], "nh_r0")
fd <- as.data.frame(dM[, c("reop_c", COV_FULL, "H1"), with = FALSE]); fd$x10 <- fd$H1 / 10
ff <- must(function() logistf(as.formula(paste("reop_c ~ x10 +", paste(COV_FULL, collapse = " + "))), data = fd))
o3 <- list(coef = coef(ff), b = unname(coef(ff)["x10"]), lo = unname(ff$ci.lower["x10"]), hi = unname(ff$ci.upper["x10"]), n = nrow(fd), ev = sum(fd$reop_c))
chk <- c(O1 = sprintf("%s (%s–%s)", f2(exp(o1$b)), f2(exp(o1$b - Z975 * o1$se)), f2(exp(o1$b + Z975 * o1$se))),
         O2 = sprintf("%s (%s–%s)", f2(exp(o2$b)), f2(exp(o2$b - Z975 * o2$se)), f2(exp(o2$b + Z975 * o2$se))),
         O3 = sprintf("%s (%s–%s)", f2(exp(o3$b)), f2(exp(o3$lo)), f2(exp(o3$hi))))
if (!identical(unname(chk), c("1.10 (1.04–1.17)", "1.12 (1.05–1.20)", "1.14 (1.04–1.23)"))) stop("没有重现已报告值：", paste(chk, collapse = "；"))
# 模拟用的共有协变量（与人群 C 共有：年龄、性别、ASA 两个哑变量、入路、log 手术时长、高血压、糖尿病、慢性肾病、贫血）
SH <- c(age = "age", female = "female", asa3_3 = "asa33", asa3_45 = "asa34-5", mis = "mis", log_dur = "log_dur", dx_htn = "dx_htn", dx_dm = "dx_dm", dx_ckd = "dx_ckd", dx_anemia = "dx_anemia")
pick <- function(cf) { stopifnot(all(SH %in% names(cf))); setNames(unname(cf[SH]), names(SH)) }
out <- list(O1 = pick(o1$coef), O2 = pick(o2$coef), O3 = pick(o3$coef), check = chk, n_ev = c(O1n = o1$n, O1e = o1$ev, O2n = o2$n, O2e = o2$ev, O3n = o3$n, O3e = o3$ev),
            all_names = list(O1 = names(o1$coef), O3 = names(o3$coef)), date = Sys.time())
saveRDS(out, file.path(LOCAL_DIR, "U27_r0_coefs.rds"))
message("完成：", paste(names(chk), chk, collapse = "；"))
