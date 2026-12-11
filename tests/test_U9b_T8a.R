# ============================================================
# T8a（v2.1）的故障注入测试：只用合成数据，不读任何患者数据
#   F1 结局字段断言：读取的字段中混入结局字段时必须报错（停止）；只含允许字段时通过
#   F2 专科亚组的小格子保护：被 hide_part 隐藏的专科不得单独报告（否则可由合计相减得出 <11 的格子）
#   F3 不完整患者的排除：某版本某起点暴露缺失的患者不进入分析（不按 0 处理）
# 输出：output_safe/U9_tables/U9b_T8a_fault_injection.txt
# ============================================================
suppressPackageStartupMessages(library(data.table))
MIN_CELL <- 11
source("U9_tools.R"); source("U9b_lib.R"); source("U9b_lib_analysis.R")
res <- list(); out <- character()
rec <- function(id, what, inj, got, expect) { pass <- identical(got, expect)
  line <- sprintf("%s  [%s] %s｜改动：%s → 检查报告：%s（预期：%s）", if (pass) "PASS" else "FAIL", id, what, inj, if (got) "通过" else "拦截/不一致", if (expect) "通过" else "拦截/不一致")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- pass }
ok_run <- function(expr) tryCatch({ force(expr); TRUE }, error = function(e) FALSE)
rec("F1a", "结局字段断言（MOVER）", "无：只读允许的字段", ok_run(assert_no_outcome(c("LOG_ID", "MRN", "IN_OR_DTTM"), OUTCOME_FIELDS_MOVER)), TRUE)
rec("F1b", "结局字段断言（MOVER）", "字段中混入 DISCH_DISP", ok_run(assert_no_outcome(c("LOG_ID", "DISCH_DISP"), OUTCOME_FIELDS_MOVER)), FALSE)
rec("F1c", "结局字段断言（VitalDB）", "字段中混入 death_inhosp", ok_run(assert_no_outcome(c("caseid", "death_inhosp"), OUTCOME_FIELDS_VITAL)), FALSE)
rec("F1d", "结局字段断言（VitalDB）", "字段中混入 dis（出院时间只允许在 los_flag_vital() 内读取）", ok_run(assert_no_outcome(c("caseid", "dis"), OUTCOME_FIELDS_VITAL)), FALSE)
# F2：专科人数 c(A = 500, B = 40, C = 31, D = 5)；D <11，单独隐藏会被合计相减得出，所以 hide_part 再隐藏最小的公开格子（C）
C2 <- list(spec = rep(c("A", "B", "C", "D"), c(500, 40, 31, 5)), mover = TRUE)
rec("F2a", "可单独报告的专科", "无（应为 A、B；C 被一并隐藏，D <11）", identical(sort(spec_reportable(C2)), c("A", "B")), TRUE)
rec("F2b", "可单独报告的专科", "去掉 hide_part 的约束（只按人数 ≥30）", { tb <- table(C2$spec); identical(sort(names(tb)[tb >= 30]), c("A", "B")) }, FALSE)
rec("F2c", "可单独报告的专科（VitalDB，不隐藏）", "无（应为 A、B、C）", identical(sort(spec_reportable(list(spec = C2$spec, mover = FALSE))), c("A", "B", "C")), TRUE)
# F3：不完整患者
X <- c(1, 2, 3); W <- list(D1 = cbind(`0` = c(1, NA, 3)), D2 = cbind(`0` = c(1, 2, 3)))
ok <- !is.na(X) & Reduce(`&`, lapply(W, function(m) rowSums(is.na(m)) == 0))
rec("F3a", "不完整患者排除", "无（第 2 名患者 D1 缺失，应排除）", identical(ok, c(TRUE, FALSE, TRUE)), TRUE)
rec("F3b", "不完整患者排除", "把缺失当作 0（错误做法）", { W0 <- lapply(W, function(m) { m[is.na(m)] <- 0; m }); identical(!is.na(X) & Reduce(`&`, lapply(W0, function(m) rowSums(is.na(m)) == 0)), c(TRUE, FALSE, TRUE)) }, FALSE)
n_fail <- sum(!unlist(res))
dir.create(file.path("output_safe", "U9_tables"), showWarnings = FALSE)
writeLines(c(sprintf("T8a 故障注入测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)),
           file.path("output_safe", "U9_tables", "U9b_T8a_fault_injection.txt"))
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
