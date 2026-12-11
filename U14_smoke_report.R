# ============================================================
# U14 第 7–8 项：模块 F 冒烟测试的报告与准备步骤的可重复性检查（只报告能否跑通、用时与是否逐位相同；不打印任何数值结果）
# 用的是第 3 次冒烟测试（U14F_smoke3）：叠加数据上的拟合加入稳定性检查之后重做
# 冒烟测试：情形 18（P3–M1）、34（P4–M1）的设定，P3、P4 各随机 300 人，真值叠加 5 份，2 次重复（目录 U14F_smoke3）
# 可重复性：情形 18 的第 1–2 步（β 校准、参照列线性真值）在新进程中重做到 U14F_smoke3_repro，与原结果逐位比较（identical）
# 输出：output_safe/U14_smoke_report.md
# ============================================================
source("config.R"); source("U9b_lib.R")                                 # mdt()
A <- file.path("output_safe", "U9_tables", "U14F_smoke3"); B <- file.path("output_safe", "U9_tables", "U14F_smoke3_repro")
st <- rbindlist(lapply(c(18, 34), function(s) { fs <- list.files(A, sprintf("^S%02d_step_[0-9]{3}[.]done$", s), full.names = TRUE)
  rbindlist(lapply(fs, function(f) { x <- strsplit(readLines(f), "\t")[[1]]; data.table(情形 = s, 步骤 = as.integer(sub(".*_step_([0-9]+)[.]done$", "\\1", f)), 类型 = x[1], 秒 = as.numeric(x[3])) })) }))
rp <- rbindlist(lapply(c(18, 34), function(s) { f <- file.path(A, sprintf("S%02d_0001-0002.rds", s)); ok <- file.exists(f)
  r <- if (ok) readRDS(f)$reps else list()
  data.table(情形 = s, 重复结果文件 = ok, 重复数 = length(r), 线性模型失败 = sum(vapply(r, `[[`, logical(1), "fail_lin")), 样条模型失败 = sum(vapply(r, `[[`, logical(1), "fail_sp")),
             准备结果已汇总 = file.exists(file.path(A, sprintf("S%02d_setup.rds", s)))) }))
LA <- file.path(LOCAL_DIR, "U14F_smoke3"); LB <- file.path(LOCAL_DIR, "U14F_smoke3_repro")
cal_a <- sort(list.files(A, "^S18_cal_.*[.]rds$")); cal_b <- sort(list.files(B, "^S18_cal_.*[.]rds$"))
same_cal <- identical(cal_a, cal_b) && all(vapply(cal_a, function(f) identical(readRDS(file.path(A, f)), readRDS(file.path(B, f))), logical(1)))
tf <- list.files(LB, "^S18_truth_lin_.*[.]rds$")
same_truth <- length(tf) == 1 && identical(readRDS(file.path(LA, tf)), readRDS(file.path(LB, tf)))
lab <- c(cal = "β 校准", lin = "线性真值", bin = "二分真值", spl = "样条真值")
sm <- st[, .(步骤数 = .N, 合计秒 = sprintf("%.1f", sum(秒)), 最长一步秒 = sprintf("%.1f", max(秒))), by = .(情形, 类型)][, 类型 := lab[类型]]
md <- c("# U14 模块 F 冒烟测试与准备步骤的可重复性（不报告任何数值结果）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U14_smoke_report.R`"), "",
  "冒烟测试只为确认 P3、P4 的代码能跑通：情形 18（P3–M1）与 34（P4–M1）的设定，各随机取 300 人，β 校准照常（叠加 100 份），真值只叠加 5 份，2 次重复。不是正式情形，也不是正式计时试跑。", "",
  "## 能否跑通", "", mdt(rp[, .(情形, 重复结果文件 = ifelse(重复结果文件, "有", "无"), 重复数, 线性模型失败, 样条模型失败, 准备结果已汇总 = ifelse(准备结果已汇总, "是", "否"))]), "",
  "## 各类步骤的用时（每步一次模型拟合；β 校准一步内含若干次求值，求值逐次缓存）", "", mdt(sm), "",
  "## 可重复性检查（§3.7）", "",
  sprintf("情形 18 的第 1–2 步（β 校准的全部求值缓存 %d 个文件；参照列的线性真值拟合 1 个文件）在新的 R 进程中重做到单独目录：β 校准缓存 **%s**，线性真值 **%s**。",
          length(cal_a), if (same_cal) "逐位相同" else "不同", if (same_truth) "逐位相同" else "不同"))
writeLines(md, file.path("output_safe", "U14_smoke_report.md")); cat("完成；校准", same_cal, "；真值", same_truth, "\n")
