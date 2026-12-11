# ============================================================
# U42（2026-10-31，Claude 答复第 3 条）：J1 真实模式中模块 M 的输出与 J1m（无口令包装）逐字节相同，只差 M_<人群>.md 第一行的模式标注
#   比较 C:/mover/repro_20261027/u42-J1 与 u42-J1m 的 derived_local/U29_real/run1、run2 中的 M_* 与 M6_* 文件；只报文件名与是否相同，不读出内容
#   用法：Rscript --vanilla R/U42_j1_vs_j1m.R → output_safe/U42_J1_vs_J1m.md
# ============================================================
ROOT <- "C:/mover/repro_20261027"; SRC <- "C:/mover/mover_gi_project"
md5 <- function(f) unname(tools::md5sum(f))
rows <- character(); bad <- 0L
for (k in c("run1", "run2")) { a <- file.path(ROOT, "u42-J1", "derived_local/U29_real", k); b <- file.path(ROOT, "u42-J1m", "derived_local/U29_real", k)
  fa <- sort(list.files(a, "^(M_|M6_)")); fb <- sort(list.files(b, "^(M_|M6_)"))
  if (!identical(fa, fb)) { bad <- bad + 1L; rows <- c(rows, sprintf("| %s | 文件集合 | **不同**（J1 %d 个，J1m %d 个） |", k, length(fa), length(fb))); next }
  for (f in fa) { x <- file.path(a, f); y <- file.path(b, f)
    if (grepl("^M_[A-Z0-9]+[.]md$", f)) { lx <- readLines(x, encoding = "UTF-8", warn = FALSE); ly <- readLines(y, encoding = "UTF-8", warn = FALSE)
      ok <- identical(lx[-1], ly[-1]); res <- if (md5(x) == md5(y)) "逐字节相同" else if (ok) "只差第一行（模式标注）" else "**不同**"
    } else { ok <- md5(x) == md5(y); res <- if (ok) "逐字节相同" else "**不同**" }
    if (!ok) bad <- bad + 1L; rows <- c(rows, sprintf("| %s | `%s` | %s |", k, f, res)) } }
writeLines(c("# U42：J1 真实模式中的模块 M 与 J1m（无口令包装）的比较", "", "脚本 `R/U42_j1_vs_j1m.R`；Claude 答复（`manuscript/v4_input/U42_待决定_Claude答复_20261031.md`）第 3 条的条件：逐字节相同，只差 `M_<人群>.md` 第一行的模式标注。", "",
             sprintf("**结论：%s。**", if (bad == 0L) "满足（包装与登记驱动给出相同的模块 M 结果）" else sprintf("不满足（%d 处不同）——停下报告", bad)), "",
             "| 运行 | 文件 | 比较 |", "|---|---|---|", rows), file.path(SRC, "output_safe", "U42_J1_vs_J1m.md"), useBytes = TRUE)
cat(sprintf("U42 J1 vs J1m: %d files, %d differ\n", length(rows), bad))
