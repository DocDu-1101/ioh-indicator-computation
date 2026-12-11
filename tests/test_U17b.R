# ============================================================
# U17b 的单元测试：分段运行器 U13_chunk_run.ps1 的口令白名单（作者确认，U17 待决定第 1 项 (a)）。不读取任何数据或结局
#   测试替身只报告「U_REAL_OUTCOME 是否存在」，不打印其取值；测试用的取值是一个占位字符串，不是真实口令（真实口令不写进任何文件）
#   G0 代码检查：运行器中只有一处处理 U_REAL_OUTCOME，且是「文件名不是 U11_moduleE.R（区分大小写）就清除」
#   G1 -Script <临时目录>\U11_moduleE.R（测试替身）→ 口令传到了子进程
#   G2 -Script <临时目录>\U13_T5_run.R（测试替身）→ 口令被清除
#   G3 任意其他脚本名（other_script.R；大小写不同的 u11_modulee.R）→ 口令被清除
#   G4 调用方没有设置口令时，真正的 U11_moduleE.R（U10E_MODE=real，分段模式）被结局保护拦截，运行器退出码 4；口令取值不对时同样拦截
# 输出：output_safe/U9_tables/U17b_tests.txt
# ============================================================
source("config.R"); source("U9_tools.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
TMP <- file.path(tempdir(), "u17b"); unlink(TMP, recursive = TRUE); dir.create(TMP)
LD <- file.path(TMP, "runlog")
PS <- function(script, extra = character()) suppressWarnings(system2("powershell.exe", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", "U13_chunk_run.ps1",
  "-Script", shQuote(script, "cmd"), "-FromVar", "U17B_A", "-ToVar", "U17B_B", "-First", "1", "-Last", "1", "-Size", "1",
  "-PartPattern", shQuote(file.path(TMP, "never_{0}.rds"), "cmd"), "-TimeoutSec", "300", "-RetryWaitSec", "1", "-LogDir", shQuote(LD, "cmd"), extra), stdout = TRUE, stderr = TRUE))
# 测试替身：把「口令是否存在」写进一个结果文件（只写「存在 / 不存在」）
NST <- 0L                                                                          # 每个替身单独的目录（Windows 文件名不分大小写）
stub <- function(name) { NST <<- NST + 1L; d <- file.path(TMP, sprintf("stub%d", NST)); dir.create(d); f <- file.path(d, name); o <- file.path(d, "seen.txt")
  writeLines(sprintf('writeLines(if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) "存在" else "不存在", "%s")', gsub("\\\\", "/", o)), f); list(script = f, seen = o) }
seen_after <- function(name) { s <- stub(name); o <- PS(s$script); list(run = o, seen = if (file.exists(s$seen)) readLines(s$seen, encoding = "UTF-8") else "没有运行") }
# ---------- G0 代码检查 ----------
code <- sub("#.*$", "", readLines("U13_chunk_run.ps1", encoding = "UTF-8")); hit <- grep("U_REAL_OUTCOME", code, value = TRUE)
okG0 <- length(hit) == 1 && grepl('[IO.Path]::GetFileName($Script) -cne "U11_moduleE.R"', hit, fixed = TRUE) && grepl("Remove-Item Env:U_REAL_OUTCOME", hit, fixed = TRUE)
rec("G0", "代码检查：运行器只有一处处理 U_REAL_OUTCOME，文件名不是 U11_moduleE.R（区分大小写）就清除", okG0, sprintf("处理口令的代码行 %d 行", length(hit)))
# ---------- G1–G3 白名单 ----------
Sys.setenv(U_REAL_OUTCOME = "U17B_PRESENCE_TEST_ONLY")                              # 占位取值，只检查是否存在
g1 <- seen_after("U11_moduleE.R"); g2 <- seen_after("U13_T5_run.R"); g3a <- seen_after("other_script.R"); g3b <- seen_after("u11_modulee.R")
Sys.unsetenv("U_REAL_OUTCOME")
rec("G1", "-Script U11_moduleE.R（测试替身）→ 口令传到了子进程", any(grepl("ALL_OK", g1$run)) && identical(g1$seen, "存在"), paste("子进程看到：", g1$seen))
rec("G2", "-Script U13_T5_run.R（测试替身）→ 口令被清除", any(grepl("ALL_OK", g2$run)) && identical(g2$seen, "不存在"), paste("子进程看到：", g2$seen))
rec("G3", "其他脚本名（other_script.R、大小写不同的 u11_modulee.R）→ 口令被清除",
    any(grepl("ALL_OK", g3a$run)) && identical(g3a$seen, "不存在") && any(grepl("ALL_OK", g3b$run)) && identical(g3b$seen, "不存在"),
    sprintf("other_script.R：%s；u11_modulee.R：%s", g3a$seen, g3b$seen))
# ---------- G4 没有口令或口令不对时，模块 E 被结局保护拦截 ----------
Sys.setenv(U10E_MODE = "real", U11E_STAGE = "chunk", U11E_COHORTS = "MOVER", U11E_BOOT_DIR = file.path(TMP, "boot_parts"))
code_of <- function(o) { a <- attr(o, "status"); if (is.null(a)) 0L else a }
Sys.unsetenv("U_REAL_OUTCOME"); o4a <- PS("U11_moduleE.R"); c4a <- code_of(o4a)
Sys.setenv(U_REAL_OUTCOME = "U17B_WRONG_VALUE"); o4b <- PS("U11_moduleE.R"); c4b <- code_of(o4b)    # 取值不对
Sys.unsetenv(c("U_REAL_OUTCOME", "U10E_MODE", "U11E_STAGE", "U11E_COHORTS", "U11E_BOOT_DIR"))
okG4 <- c4a == 4 && any(grepl("BLOCKED", o4a)) && c4b == 4 && any(grepl("BLOCKED", o4b)) && length(list.files(file.path(TMP, "boot_parts"))) == 0
rec("G4", "没有口令（或取值不对）时，模块 E（U10E_MODE=real，分段模式）被结局保护拦截，运行器退出码 4，不产生分段文件", okG4,
    sprintf("没有口令：退出码 %s；取值不对：退出码 %s", c4a, c4b))
unlink(TMP, recursive = TRUE)
n_fail <- sum(!unlist(res))
writeLines(c(sprintf("U17b 单元测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)), file.path(U9_DIR, "U17b_tests.txt"))
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
