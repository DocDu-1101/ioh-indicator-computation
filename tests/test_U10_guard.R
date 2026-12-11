# ============================================================
# 方案 v2 结局保护（U10_outcome_guard.R）的故障注入测试：没有正确口令时，模块 E 的 real 模式必须被拦截
# 每项在独立子进程中运行（环境变量互不影响），只检查 u10_mode() 是放行还是拦截，不读取任何数据
# 输出：output_safe/U9_tables/U10_guard_tests.txt
# ============================================================
R <- file.path(R.home("bin"), "Rscript")
# Windows 上 system2(env = ) 不起作用：在父进程中设置环境变量，子进程继承；每项之后恢复为未设置
probe <- function(phrase, mode) {
  code <- 'source("U10_outcome_guard.R"); m <- tryCatch(u10_mode(), error = function(e) "BLOCKED"); cat("RESULT=", m, "\n", sep = "")'
  tf <- tempfile(fileext = ".R"); writeLines(code, tf)
  if (is.na(phrase)) Sys.unsetenv("U_REAL_OUTCOME") else Sys.setenv(U_REAL_OUTCOME = phrase)
  if (is.na(mode)) Sys.unsetenv("U10E_MODE") else Sys.setenv(U10E_MODE = mode)
  out <- suppressWarnings(system2(R, tf, stdout = TRUE, stderr = TRUE))
  Sys.unsetenv(c("U_REAL_OUTCOME", "U10E_MODE"))
  r <- sub("^RESULT=", "", grep("^RESULT=", out, value = TRUE)[1]); if (is.na(r)) "NO_RESULT" else r
}
cases <- list(
  list("G1", "未设置口令，real 模式", NA, "real", "BLOCKED"),
  list("G2", "v1.1 的口令 YES_AFTER_OSF，real 模式", "YES_AFTER_OSF", "real", "BLOCKED"),
  list("G3", "大小写不对 yes_after_osf_v2，real 模式", "yes_after_osf_v2", "real", "BLOCKED"),
  list("G4", "口令后多一个空格，real 模式", "YES_AFTER_OSF_V2 ", "real", "BLOCKED"),
  list("G5", "正确口令 YES_AFTER_OSF_V2，real 模式（只检查放行，不运行）", "YES_AFTER_OSF_V2", "real", "real"),
  list("G6", "正确口令，但模式为 permuted（口令不改变置换模式）", "YES_AFTER_OSF_V2", "permuted", "permuted"),
  list("G7", "未设置模式（默认）", NA, NA, "permuted"),
  list("G8", "未知模式名", NA, "realx", "BLOCKED"))
out <- character(); res <- logical()
for (cs in cases) { got <- probe(cs[[3]], cs[[4]]); pass <- identical(got, cs[[5]])
  line <- sprintf("%s  [%s] %s → %s（预期：%s）", if (pass) "PASS" else "FAIL", cs[[1]], cs[[2]], if (identical(got, "BLOCKED")) "拦截" else paste0("放行（", got, "）"),
                  if (cs[[5]] == "BLOCKED") "拦截" else paste0("放行（", cs[[5]], "）"))
  out <- c(out, line); res <- c(res, pass); cat(line, "\n") }
dir.create(file.path("output_safe", "U9_tables"), showWarnings = FALSE)
writeLines(c(sprintf("方案 v2 结局保护的故障注入测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), sum(!res))),
           file.path("output_safe", "U9_tables", "U10_guard_tests.txt"))
if (any(!res)) stop(sum(!res), " 项失败")
cat("全部通过：", length(res), "项\n")
