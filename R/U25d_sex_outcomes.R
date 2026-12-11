# ============================================================
# U25d 第 2 项：补充材料 S7 新增的描述性表——人群 C（确认队列）按性别（女、男）列出 O1–O4 的人数与发生率（%）
#   事后、描述性（post hoc, descriptive；按 BJA 的 sex and gender reporting 要求）：只是汇总计数，不涉及任何暴露，不拟合任何模型
#   结局按登记的冻结代码构建（R/U28_data.R::load_C、mover_quantities；R/U28_lib_c1.R::c_outcomes；冻结文件只调用、不修改），性别为 load_C 的 female
#   锚点：各结局的事件数与分母须与 v3-real-r1 的 C1_estimates.csv 相同（O1 = CH1，O2 = CH3a，O3 = CH3b，O4），女性人数须与 Table 1 相同（1,070），否则停止
#   口令只在运行命令的进程中设置（U28_MODE=real、U_REAL_OUTCOME=YES_AFTER_OSF_V3、U28_OUT 指向临时目录；本脚本不写 U28_OUT）
#   输出（参数 OUTDIR 缺省为项目目录）：manuscript/_supp_parts/U25d_sex_outcomes_exact.md（精确数，稿件用）；output_safe/U25d_sex_outcomes.md（1–10 显示为 <11，
#     同一结局中一个性别被遮蔽时另一性别也遮蔽，以免由合计相减还原）。用法：Rscript R/U25d_sex_outcomes.R [OUTDIR]（两个独立进程各运行一次并比较）
# ============================================================
OD <- commandArgs(TRUE)[1]; if (is.na(OD)) OD <- "."
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R"); source("R/U24b_lib.R")
source("R/U28_lib_c1.R"); source("R/U28_data.R")
stopifnot(u28_mode() == "real")
d <- load_C(); Q <- mover_quantities(d$LOG_ID); Y <- c_outcomes(Q, d$g8)$Y
est <- fread(file.path(LOCAL_DIR, "U29_real", "run1", "C1_estimates.csv")); HYP <- c(O1 = "CH1", O2 = "CH3a", O3 = "CH3b", O4 = "O4")
for (o in names(HYP)) stopifnot(sum(Y[[o]] == 1L, na.rm = TRUE) == est[hyp == HYP[[o]]]$events, sum(!is.na(Y[[o]])) == est[hyp == HYP[[o]]]$n)
stopifnot(sum(d$female == 1L) == 1070, sum(d$female == 0L) == 620, !anyNA(d$female))
LAB <- c(O1 = "O1: prolonged stay or in-hospital death", O2 = "O2: non-home discharge among survivors", O3 = "O3: return to theatre", O4 = "O4: composite of death, O2 or O3")
T <- rbindlist(lapply(names(LAB), function(o) { y <- Y[[o]]; f <- function(s) { k <- !is.na(y) & s; c(e = sum(y[k] == 1L), n = sum(k)) }
  data.table(o = o, fe = f(d$female == 1L)[["e"]], fn = f(d$female == 1L)[["n"]], me = f(d$female == 0L)[["e"]], mn = f(d$female == 0L)[["n"]], ae = f(TRUE)[["e"]], an = f(TRUE)[["n"]]) }))
stopifnot(all(T$fe + T$me == T$ae), all(T$fn + T$mn == T$an))
n1 <- function(v) format(v, big.mark = ",", trim = TRUE); pc <- function(e, n) sprintf("%.1f", sign(e / n) * floor(abs(100 * e / n) * 10 + 0.5 + 1e-9) / 10)   # .5 进位
cell <- function(e, n, hide = FALSE) if (hide) "<11" else sprintf("%s / %s (%s)", n1(e), n1(n), pc(e, n))
tab <- function(mask) { hide <- if (mask) (T$fe >= 1 & T$fe <= 10) | (T$me >= 1 & T$me <= 10) else rep(FALSE, nrow(T))
  c("| Outcome | Female, events / n (%) | Male, events / n (%) | All, events / n (%) |", "|---|---|---|---|",
    vapply(seq_len(nrow(T)), function(i) sprintf("| %s | %s | %s | %s |", LAB[[T$o[i]]], cell(T$fe[i], T$fn[i], hide[i]), cell(T$me[i], T$mn[i], hide[i]), cell(T$ae[i], T$an[i])), "")) }
CAP <- "**Outcomes by sex in the confirmation cohort (post hoc, descriptive; reported following the journal's sex and gender reporting guidance).**"
NOTE <- c("*Counts and percentages only: no exposure was used and no model was fitted. Sex as recorded in the MOVER patient information (SEX field): 1,070 female and 620 male patients. Outcomes as defined in the registered protocol (Module C1); denominators exclude patients for whom an outcome was undefined (O2: in-hospital deaths and missing disposition).*")
dir.create(file.path(OD, "manuscript", "_supp_parts"), showWarnings = FALSE, recursive = TRUE); dir.create(file.path(OD, "output_safe"), showWarnings = FALSE)
writeLines(c(CAP, "", tab(FALSE), "", NOTE), file.path(OD, "manuscript", "_supp_parts", "U25d_sex_outcomes_exact.md"), useBytes = TRUE)
writeLines(c("# U25d：人群 C 按性别的 O1–O4（事后、描述性；output_safe 版：计数 1–10 显示为 <11）", "", "锚点核对通过：各结局的事件数与分母与 v3-real-r1 的 C1_estimates.csv 相同；女性 1,070、男性 620 与 Table 1 相同。", "", tab(TRUE)),
           file.path(OD, "output_safe", "U25d_sex_outcomes.md"), useBytes = TRUE)
cat("written to", OD, "\n")
