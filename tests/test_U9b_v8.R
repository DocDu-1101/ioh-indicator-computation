# ============================================================
# 99_verify V8（稿件数字能否在 R0 输出中找到）的故障注入测试（2026-10-12；校验脚本修改，不涉及分析）
# 取出 99_verify.R 中 V8 的原代码段，在独立环境中运行：稿件文字用内存中的副本，V8 写出的 R14_number_check.csv 被截住不写，
# 不改动任何真实的 R0 文件。
#   F1：稿件副本不变 → V8 PASS
#   F2：稿件副本中加入一个 R0 输出里没有的数字 → V8 必须 FAIL
#   F3：把一个 U 模块的 CSV 临时复制进 output_safe/tables/（文件中含有 F2 注入的数字）→ V8 的结果不受影响（仍 FAIL；
#       F1 的情形仍 PASS，且逐数对照表不变）；对照：去掉新加的两行（旧的扫描范围）时，该 CSV 会使 F2 变成 PASS
# 输出：output_safe/U9_tables/U9b_v8_fault_injection.txt
# ============================================================
source("config.R")
v <- readLines("99_verify.R", encoding = "UTF-8")
a <- grep("^# ---------- V8 正文数字", v); b <- grep("^# ---------- V9", v) - 1
V8 <- v[a:b]
new_lines <- grep("v8_r0", V8)
stopifnot(length(new_lines) == 2)
MS <- "manuscript"
ms <- readLines(file.path(MS, "manuscript.md"), encoding = "UTF-8", warn = FALSE)
sp0 <- readLines(file.path(MS, "supplement.md"), encoding = "UTF-8", warn = FALSE)
body0 <- ms[seq_len(grep("^## References", ms) - 1)]
run_v8 <- function(body, code = V8) {
  env <- new.env(); env$RES <- NULL; env$ms_body <- body; env$sp <- sp0; env$MS <- MS; env$OUT_DIR <- OUT_DIR
  env$fwrite <- function(x, file, ...) if (grepl("R14_number_check", file)) assign("NUMTAB", x, envir = env) else data.table::fwrite(x, file, ...)
  env$chk <- function(id, desc, ok, detail = "") assign("RES", list(ok = isTRUE(ok), detail = detail), envir = env)
  eval(parse(text = code, encoding = "UTF-8"), envir = env)
  list(ok = env$RES$ok, detail = env$RES$detail, tab = env$NUMTAB)
}
INJ <- "Injected test sentence: OR 8.6413 (95% CI 8.1357-9.0429)."   # 4 位小数，不在任何 R0 输出中（F1 之后另行确认）
body_inj <- c(body0, INJ)
out <- character(); res <- list()
rec <- function(id, change, got_ok, expect_ok, detail) {
  pass <- identical(got_ok, expect_ok)
  line <- sprintf("%s  [%s] 改动：%s → V8 报告：%s（预期：%s）；%s", if (pass) "PASS" else "FAIL", id, change, if (got_ok) "PASS" else "FAIL", if (expect_ok) "PASS" else "FAIL", detail)
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- pass
}
r1 <- run_v8(body0); rec("F1", "无（稿件原文）", r1$ok, TRUE, r1$detail)
r2 <- run_v8(body_inj); rec("F2", paste0("稿件副本末尾加入「", INJ, "」"), r2$ok, FALSE, r2$detail)
# F3：临时把一个 U 模块的 CSV 复制进 tables/，并在其中写入注入的数字
src_u <- file.path(OUT_DIR, "tables", "U5_moduleA_measurement.csv")
tmp_u <- file.path(OUT_DIR, "tables", "U9b_v8_faultinj_tmp.csv")
stopifnot(file.exists(src_u), !file.exists(tmp_u))
invisible(file.copy(src_u, tmp_u)); cat("\n8.6413,8.1357,9.0429\n", file = tmp_u, append = TRUE)   # 先换行：复制来的 csv 末尾可能没有换行
r3a <- tryCatch(run_v8(body0), finally = NULL); r3b <- run_v8(body_inj)
old_code <- V8[-new_lines]; r3c <- run_v8(body_inj, old_code)
unlink(tmp_u)
stopifnot(!file.exists(tmp_u))
rec("F3a", "U 模块 CSV（含注入数字）临时放入 tables/，稿件原文", r3a$ok, TRUE, sprintf("逐数对照表与 F1 相同：%s", identical(r3a$tab, r1$tab)))
res[[length(res)]] <- res[[length(res)]] && identical(r3a$tab, r1$tab)
rec("F3b", "同上，稿件副本含注入数字", r3b$ok, FALSE, r3b$detail)
rec("F3c（对照）", "同上，但去掉新加的两行（旧扫描范围：整个文件夹）", r3c$ok, TRUE, paste0(r3c$detail, "；旧扫描范围会被 U 模块 CSV 中的数字「找到」，说明限定范围是必要的"))
n_fail <- sum(!unlist(res))
dir.create(file.path(OUT_DIR, "U9_tables"), showWarnings = FALSE)
writeLines(c(sprintf("99_verify V8 故障注入测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)),
           file.path(OUT_DIR, "U9_tables", "U9b_v8_fault_injection.txt"))
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
