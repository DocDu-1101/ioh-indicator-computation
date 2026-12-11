# ============================================================
# U42 第 3 步的检查（计划 protocol/U42_plan.md 第 3 节）：更正后的合成测例结果与 U41 A（冻结版本）的结果比较（全部是合成数据）
#   条件：只有 T10 SPEC_med_s3 一行可以改变，并且应为 H 5、NH 18、U 7，两种分类不变；它的时间段只在 08:13–08:18 改变，应为 U；
#   其余 131 行与它们的时间段逐字相同。不符就停下（写进待决定），不调整更正去凑结果
#   输出：output_safe/U42_acceptance_rerun.md（并把 run1 的结果复制为 output_safe/U42_program_results_d3fix.csv、U42_program_traces_d3fix.csv）
# ============================================================
suppressPackageStartupMessages(library(data.table))
R1 <- file.path("output_safe", "U42", "runs", "A_run1"); R2 <- file.path("output_safe", "U42", "runs", "A_run2")
f <- c("results.csv", "traces.csv", "run.md"); m1 <- unname(tools::md5sum(file.path(R1, f))); m2 <- unname(tools::md5sum(file.path(R2, f))); RUNS_SAME <- identical(m1, m2)
rd <- function(p) fread(p, colClasses = "character", na.strings = NULL)
o <- rd(file.path("output_safe", "U41_program_results.csv")); n <- rd(file.path(R1, "results.csv"))
ot <- rd(file.path("output_safe", "U41_program_traces.csv")); nt <- rd(file.path(R1, "traces.csv"))
TARGET <- c(case_id = "T10", impl = "SPEC_med_s3")
key <- function(d) paste(d$case_id, d$impl)
stopifnot(identical(key(o), key(n)))
same_row <- vapply(seq_len(nrow(o)), function(i) identical(unlist(o[i]), unlist(n[i])), TRUE)
chg <- which(!same_row); tk <- paste(TARGET, collapse = " ")
ck1 <- length(chg) == 1 && key(o)[chg] == tk
nr <- n[case_id == TARGET[["case_id"]] & impl == TARGET[["impl"]]]; orow <- o[case_id == TARGET[["case_id"]] & impl == TARGET[["impl"]]]
ck2 <- nr$H_min == "5.00" && nr$NH_min == "18.00" && nr$U_min == "7.00" && nr$class_gt15 == orow$class_gt15 && nr$class_ge15 == orow$class_ge15
# 时间段：除目标外每组逐字相同；目标组在 08:13–08:18 之外逐秒相同，08:13–08:18 为 U
grp_same <- vapply(unique(key(ot)), function(k) identical(ot[key(ot) == k], nt[key(nt) == k]), TRUE)
ck3 <- all(grp_same[names(grp_same) != tk]) && setequal(names(grp_same), unique(key(nt)))
sec <- function(x) { h <- as.integer(substr(x, 1, 2)); m <- as.integer(substr(x, 4, 5)); s <- as.integer(substr(x, 7, 8)); h * 3600 + m * 60 + s }
expand <- function(d) { d <- d[key(d) == tk]; rbindlist(lapply(seq_len(nrow(d)), function(i) data.table(s = seq(sec(d$start[i]), sec(d$end[i]) - 1), st = d$state[i], v = d$value[i], og = d$origin[i]))) }
eo <- expand(ot); en <- expand(nt); stopifnot(identical(eo$s, en$s))
dif <- which(eo$st != en$st | eo$v != en$v | eo$og != en$og)
w0 <- sec("08:13:00"); w1 <- sec("08:18:00")
ck4 <- length(dif) > 0 && all(eo$s[dif] >= w0 & eo$s[dif] < w1) && all(en$st[dif] == "U")
rng <- if (length(dif)) sprintf("%02d:%02d:%02d–%02d:%02d:%02d", (min(eo$s[dif]) %/% 3600), (min(eo$s[dif]) %% 3600) %/% 60, min(eo$s[dif]) %% 60, ((max(eo$s[dif]) + 1) %/% 3600), ((max(eo$s[dif]) + 1) %% 3600) %/% 60, (max(eo$s[dif]) + 1) %% 60) else "—"
win_new <- en[s >= w0 & s < w1, paste(unique(st), collapse = ",")]
ALL_OK <- RUNS_SAME && ck1 && ck2 && ck3 && ck4
yn <- function(x) if (isTRUE(x)) "是" else "**否**"
L <- c("# U42 第 3 步：用更正后的 `m_segments_d3` 重跑 U41 A 的合成测例", "",
  "脚本 `R/U42_acceptance_rerun.R`（`R/U41_acceptance_run.R` 的副本，只改冻结文件表中 `R/U28_lib_m.R` 一行，改为 tag `u42-d3fix-code-r1` 中更正后的版本，MD5 1afd9ab1…；其他冻结文件照旧）。比较对象为 U41 A 的 `output_safe/U41_program_results.csv`、`U41_program_traces.csv`（冻结版本）。全部是合成数据。", "",
  "## 检查条件（指令第 3 步第 3 条）", "", "| 条件 | 结果 |", "|---|---|",
  sprintf("| 132 行中只有 T10 SPEC_med_s3 一行改变 | %s（改变的行：%s） |", yn(ck1), if (length(chg)) paste(key(o)[chg], collapse = "、") else "无"),
  sprintf("| 这一行为 H 5、NH 18、U 7，两种分类不变 | %s（冻结：H %s、NH %s、U %s，%s / %s；更正：H %s、NH %s、U %s，%s / %s） |", yn(ck2), orow$H_min, orow$NH_min, orow$U_min, orow$class_gt15, orow$class_ge15, nr$H_min, nr$NH_min, nr$U_min, nr$class_gt15, nr$class_ge15),
  sprintf("| 它的时间段只在 08:13–08:18 改变，改变的部分为 U | %s（改变的时段 %s；更正后 08:13–08:18 的状态：%s） |", yn(ck4), rng, win_new),
  sprintf("| 其余 131 行与它们的时间段逐字相同 | %s（其余各组时间段 %d 组中 %d 组逐字相同） |", yn(ck3 && ck1), length(grp_same) - 1L, sum(grp_same[names(grp_same) != tk])),
  sprintf("| 两个独立 R 进程的输出逐字节相同 | %s（results.csv %s；traces.csv %s；run.md %s） |", yn(RUNS_SAME), m1[1], m1[2], m1[3]), "",
  sprintf("**结论：%s。**", if (ALL_OK) "全部条件满足" else "有条件不满足——停止，写进 U42_待决定.md"), "",
  sprintf("时间段：冻结 %d 行，更正 %d 行（T10 SPEC_med_s3 中原来 08:13–08:17 的 H 段与其后的 U 段合并为一段 U）。", nrow(ot), nrow(nt)), "",
  "正式文件：`output_safe/U42_program_results_d3fix.csv`、`output_safe/U42_program_traces_d3fix.csv`（run1 的副本）；两次运行在 `output_safe/U42/runs/A_run1`、`A_run2`。")
writeLines(L, file.path("output_safe", "U42_acceptance_rerun.md"), useBytes = TRUE)
if (ALL_OK) { file.copy(file.path(R1, "results.csv"), file.path("output_safe", "U42_program_results_d3fix.csv"), overwrite = FALSE); file.copy(file.path(R1, "traces.csv"), file.path("output_safe", "U42_program_traces_d3fix.csv"), overwrite = FALSE) }
cat(sprintf("U42 step 3: all conditions %s (changed rows %d; target ok %s; others same %s; traces window ok %s; runs same %s)\n", ALL_OK, length(chg), ck2, ck3, ck4, RUNS_SAME))
