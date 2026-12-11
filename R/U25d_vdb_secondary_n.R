# ============================================================
# U25d 第 1 项（Claude 对 U25c 待决定 3 的决定）：查明 VitalDB 模块 L 次要对比为 725 例而不是方案 §6 所写的 738 例的原因
#   方案 v3.0 第 81、442 行：VitalDB 动脉线人群 745 例，其中 738 例协变量完整，「738 of the 745 arterial cases for the secondary contrast」
#   模块 L 次要对比（R/U28_lib_l.R::l_population）= 动脉线（M_VDB_cases 的 art）且规格时间窗有定义（spec_defined），再取 pop_VDB 的完整病例（rownames(X)）
#   这里只读协变量（pop_VDB 的同一套构建，去掉最后的 complete.cases 一步；函数内断言不含结局字段）与 v3-real-r1 的暴露汇总（M_VDB_cases.csv 的 art、spec_defined），不读任何结局
#   输出：output_safe/U25d_vdb_secondary_n.md（计数 1–10 显示为 <11）；manuscript/_supp_parts/U25d_vdb_secondary_n_exact.md（精确数，供 deviations D-U29-4）
# ============================================================
source("config.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U9b_lib.R"); source("U12_lib.R"); source("R/U28_data.R")
src <- deparse(pop_VDB); i <- grep("complete.cases(d)", src, fixed = TRUE); stopifnot(length(i) == 1); src <- src[-i]
pop_VDB_all <- eval(parse(text = src)); pa <- pop_VDB_all(FALSE)
stopifnot(!any(c("dis", "opend", "death_inhosp", "primary") %in% names(pa)), nrow(pop_VDB(FALSE)) == 1326)
mc <- fread(file.path(LOCAL_DIR, "U29_real", "run1", "M_VDB_cases.csv"), select = c("LOG_ID", "art", "spec_defined"), colClasses = list(character = "LOG_ID"))
COVS <- c("age", "female", "asa3", "proc", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia", "H1", "H4", "H5")
d <- merge(mc, pa, by = "LOG_ID", all.x = TRUE); d[, complete := complete.cases(d[, COVS, with = FALSE])]
nL2 <- sum(fread(file.path(LOCAL_DIR, "U29_real", "run1", "L_VDB_secondary_adjusted.csv"), encoding = "UTF-8")$n)
A <- d[art == TRUE]
A[, `:=`(complete_A = complete.cases(A[, c(COV_A, "H1"), with = FALSE]), complete_MIN = complete.cases(A[, c(COV_MIN, "H1"), with = FALSE]))]   # 模块 A 模型（v1.1 §3.6）与共同最小模型的协变量
N <- c(art_complete_covA = sum(A$complete_A), art_complete_covMIN = sum(A$complete_MIN), covA_but_not_full = sum(A$complete_A & !A$complete),all = nrow(d), complete_all = sum(d$complete), art = nrow(A), art_complete = sum(A$complete), art_spec = sum(A$spec_defined), art_spec_complete = sum(A$spec_defined & A$complete),
       art_excl = sum(!(A$spec_defined & A$complete)), excl_spec_only = sum(!A$spec_defined & A$complete), excl_cov_only = sum(A$spec_defined & !A$complete), excl_both = sum(!A$spec_defined & !A$complete))
stopifnot(N[["all"]] == 1363, N[["complete_all"]] == 1326, N[["art_spec_complete"]] == nL2)
miss <- vapply(COVS, function(v) sum(is.na(A[[v]]) & !A$complete), 0); miss <- miss[miss > 0]
miss_all <- vapply(COVS, function(v) sum(is.na(d[[v]])), 0); miss_all <- miss_all[miss_all > 0]
lab <- c(art_complete_covA = "Arterial cases complete on the Module A covariates (age, ASA, procedure group, approach, log duration; v1.1 §3.6)",
         art_complete_covMIN = "Arterial cases complete on the common minimal covariates (Module A set plus sex, hypertension, diabetes)",
         covA_but_not_full = "  complete on the Module A covariates but not on the full set (missing chronic kidney disease or anaemia)", all = "Module M VitalDB population", complete_all = "  with complete covariates (Module L primary contrast)", art = "Arterial-line cases (art)", art_complete = "  with complete covariates",
         art_spec = "  with the specification window defined", art_spec_complete = "  with both (Module L secondary contrast)", art_excl = "Arterial cases not in the secondary contrast",
         excl_spec_only = "  specification window undefined only", excl_cov_only = "  incomplete covariates only", excl_both = "  both")
fm <- function(v, mask) if (mask && v >= 1 && v <= 10) "<11" else format(v, big.mark = ",")
out <- function(mask) c("| Quantity | n |", "|---|---|", sprintf("| %s | %s |", lab[names(N)], vapply(N, fm, "", mask = mask)), "",
  "Missing values among arterial cases excluded for incomplete covariates (a case can miss several):", "", "| Covariate | n |", "|---|---|",
  if (length(miss)) sprintf("| %s | %s |", names(miss), vapply(miss, fm, "", mask = mask)) else "| (none) | 0 |", "",
  "Missing values in the whole Module M VitalDB population:", "", "| Covariate | n |", "|---|---|", sprintf("| %s | %s |", names(miss_all), vapply(miss_all, fm, "", mask = mask)))
writeLines(c("# U25d：VitalDB 模块 L 次要对比的人数（output_safe 版：计数 1–10 显示为 <11）", "", "只读协变量与暴露汇总，不读任何结局。", "", out(TRUE)), file.path(OUT_DIR, "U25d_vdb_secondary_n.md"), useBytes = TRUE)
writeLines(c("**VitalDB, Module L secondary contrast: case counts (covariates and exposure summaries only; no outcome read; U25d).**", "", out(FALSE)), file.path("manuscript", "_supp_parts", "U25d_vdb_secondary_n_exact.md"), useBytes = TRUE)
cat(sprintf("%s=%d", names(N), N), "\n"); cat("missing among excluded arterial:", sprintf("%s=%d", names(miss), miss), "\n"); cat("missing in all:", sprintf("%s=%d", names(miss_all), miss_all), "\n")
