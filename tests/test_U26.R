# ============================================================
# U26 的单元测试：分段运行器 U13_chunk_run.ps1 的口令白名单加入 U26_composite.R（作者夜间任务，2026-10-21）。不读取任何数据或结局
#   做法同 tests/test_U24c.R：测试替身只报告「U_REAL_OUTCOME 是否存在」，测试用的取值是占位字符串，不是真实口令
#   G0 代码检查：运行器中只有一处处理 U_REAL_OUTCOME，白名单恰好是 U11_moduleE.R、U23_posthoc_clinical.R、U24_clinical_impact.R、U24b_explore.R、U24c_compare.R 与 U26_composite.R（区分大小写）
#   G1–G6 这六个脚本（测试替身）→ 口令传到子进程
#   G7 U13_T5_run.R、other_script.R、大小写不同的 u26_composite.R → 口令被清除
#   G8 调用方没有设置口令、或取值不对时，真正的 R/U26_composite.R（U26_MODE=real）被结局保护拦截，运行器退出码 4
#   （test_U24c.R 的 G0 按旧白名单逐字检查代码行，U26 改动后由本测试的 G0 取代；test_U24c.R 不改）
# 输出：output_safe/U9_tables/U26_tests.txt
# ============================================================
source("config.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
TMP <- file.path(tempdir(), "u26t"); unlink(TMP, recursive = TRUE); dir.create(TMP)
LD <- file.path(TMP, "runlog")
PS <- function(script) suppressWarnings(system2("powershell.exe", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", "U13_chunk_run.ps1",
  "-Script", shQuote(script, "cmd"), "-FromVar", "U26T_A", "-ToVar", "U26T_B", "-First", "1", "-Last", "1", "-Size", "1",
  "-PartPattern", shQuote(file.path(TMP, "never_{0}.rds"), "cmd"), "-TimeoutSec", "600", "-RetryWaitSec", "1", "-LogDir", shQuote(LD, "cmd")), stdout = TRUE, stderr = TRUE))
NST <- 0L
stub <- function(name) { NST <<- NST + 1L; d <- file.path(TMP, sprintf("stub%d", NST)); dir.create(d); f <- file.path(d, name); o <- file.path(d, "seen.txt")
  writeLines(sprintf('writeLines(if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) "存在" else "不存在", "%s")', gsub("\\\\", "/", o)), f); list(script = f, seen = o) }
seen_after <- function(name) { s <- stub(name); o <- PS(s$script); if (file.exists(s$seen)) readLines(s$seen, encoding = "UTF-8") else "没有运行" }
code <- sub("#.*$", "", readLines("U13_chunk_run.ps1", encoding = "UTF-8")); hit <- grep("U_REAL_OUTCOME", code, value = TRUE)
rec("G0", "代码检查：运行器只有一处处理 U_REAL_OUTCOME，白名单为 U11_moduleE.R、U23_posthoc_clinical.R、U24_clinical_impact.R、U24b_explore.R、U24c_compare.R 与 U26_composite.R（区分大小写）",
    length(hit) == 1 && grepl('@("U11_moduleE.R", "U23_posthoc_clinical.R", "U24_clinical_impact.R", "U24b_explore.R", "U24c_compare.R", "U26_composite.R") -cnotcontains [IO.Path]::GetFileName($Script)', hit, fixed = TRUE) &&
      grepl("Remove-Item Env:U_REAL_OUTCOME", hit, fixed = TRUE), sprintf("处理口令的代码行 %d 行", length(hit)))
Sys.setenv(U_REAL_OUTCOME = "U26_PRESENCE_TEST_ONLY")
WL <- c(U11 = "U11_moduleE.R", U23 = "U23_posthoc_clinical.R", U24 = "U24_clinical_impact.R", U24b = "U24b_explore.R", U24c = "U24c_compare.R", U26 = "U26_composite.R")
g <- vapply(WL, seen_after, "")
g2 <- c(T5 = seen_after("U13_T5_run.R"), other = seen_after("other_script.R"), lower = seen_after("u26_composite.R"))
Sys.unsetenv("U_REAL_OUTCOME")
for (i in seq_along(WL)) rec(paste0("G", i), paste0(WL[[i]], "（测试替身）→ 口令传到子进程"), identical(unname(g[i]), "存在"), g[i])
rec("G7", "U13_T5_run.R、other_script.R、u26_composite.R（大小写不同）→ 口令被清除", all(g2 == "不存在"), paste(names(g2), g2, collapse = "；"))
code_of <- function(o) { s <- attr(o, "status"); if (is.null(s)) 0L else s }
Sys.setenv(U26_MODE = "real"); Sys.unsetenv("U_REAL_OUTCOME"); o8a <- PS("R/U26_composite.R")
Sys.setenv(U_REAL_OUTCOME = "U26_WRONG_VALUE"); o8b <- PS("R/U26_composite.R")
Sys.unsetenv(c("U_REAL_OUTCOME", "U26_MODE"))
rec("G8", "U26_MODE=real 而没有口令、或口令取值不对 → 被结局保护拦截（运行器退出码 4，不重试）",
    code_of(o8a) == 4 && code_of(o8b) == 4 && any(grepl("BLOCKED", o8a)) && any(grepl("BLOCKED", o8b)), sprintf("退出码 %d / %d", code_of(o8a), code_of(o8b)))
n_ok <- sum(unlist(res)); n <- length(res)
writeLines(c(paste0("U26 单元测试（", format(Sys.time(), "%Y-%m-%d %H:%M"), "）"), out, sprintf("合计 %d 项，通过 %d 项，失败 %d 项", n, n_ok, n - n_ok)),
           file.path(OUT_DIR, "U9_tables", "U26_tests.txt"), useBytes = TRUE)
if (n_ok < n) quit(status = 1)
