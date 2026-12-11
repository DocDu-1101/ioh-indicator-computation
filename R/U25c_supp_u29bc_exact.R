# ============================================================
# U25c 第 2 项（Claude 对 U25b 待决定 5 的决定）：补充材料 S8.2（U29b）与 S9.2（U29c）改为精确计数
#   → manuscript/_supp_parts/U29b_checks_exact.md、U29c_lboot_diag_exact.md；核对 → output_safe/U25c_supp_exact_check_<b|c>.txt
#   做法同 R/U25b_supp_u29_exact.R（生成 S7–S9 主表）：读入原报告脚本 R/U29b_checks.R、R/U29c_lboot_diag.R（不改），只替换后原样执行：
#     1. 遮蔽函数 mk() 改为照写计数；2. 报告中说明计数口径的那一句；3. 输出路径（U29c 的 reproduction.csv 也改写到 _supp_parts/U29c_exact/，不覆盖 output_safe）
#   U29c 用同一种子重跑 bootstrap：脚本内的第 3 步断言重现的失败次数、点估计与 CI 与 v3-real-r1 逐格相同，否则停止、不写报告
#     （需在本进程中设 U28_MODE=real、U_REAL_OUTCOME=YES_AFTER_OSF_V3；不做新的结局分析，只重跑已登记结果的诊断）
#   生成后断言：与 output_safe 版逐行比较——除生成时间与计数口径那一行外，每一行把 output_safe 版中的「<11」换成「1–10 的整数」后须与精确版完全匹配
#   用法：Rscript R/U25c_supp_u29bc_exact.R b ；U28_MODE=real U_REAL_OUTCOME=YES_AFTER_OSF_V3 Rscript R/U25c_supp_u29bc_exact.R c
# ============================================================
which_ <- commandArgs(TRUE)[1]; stopifnot(which_ %in% c("b", "c"))
SP <- file.path("manuscript", "_supp_parts"); dir.create(SP, showWarnings = FALSE)
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
MK0 <- 'mk <- function(v) ifelse(is.na(v), "—", ifelse(v >= 1 & v <= 10, "<11", format(v, big.mark = ",", trim = TRUE)))'
MK1 <- 'mk <- function(v) ifelse(is.na(v), "—", format(v, big.mark = ",", trim = TRUE))'
if (which_ == "b") {
  src <- readLines("R/U29b_checks.R", encoding = "UTF-8", warn = FALSE)
  src <- rep1(src, MK0, MK1)
  src <- rep1(src, '计数 1–10 显示为 <11（0 照写）。"', '计数为精确值（稿件惯例；U25c 由 R/U25c_supp_u29bc_exact.R 生成）。"')
  src <- rep1(src, 'writeLines(L, file.path(OUT_DIR, "U29b_checks.md"), useBytes = TRUE)', 'writeLines(L, file.path("manuscript", "_supp_parts", "U29b_checks_exact.md"), useBytes = TRUE)')
  EX <- file.path(SP, "U29b_checks_exact.md"); MS <- file.path("output_safe", "U29b_checks.md"); SKIP <- "生成时间："
} else {
  src <- readLines("R/U29c_lboot_diag.R", encoding = "UTF-8", warn = FALSE)
  src <- rep1(src, MK0, MK1)
  src <- rep1(src, '"人数与事件数 1–10 显示为 <11；失败次数是重抽的次数（每项 2,000 次），不是人数，照写。"',
              '"人数与事件数为精确值（稿件惯例；U25c 由 R/U25c_supp_u29bc_exact.R 生成）；失败次数是重抽的次数（每项 2,000 次），不是人数。"')
  src <- rep1(src, 'od <- file.path(OUT_DIR, "U29c"); dir.create(od, showWarnings = FALSE)', 'od <- file.path("manuscript", "_supp_parts", "U29c_exact"); dir.create(od, showWarnings = FALSE, recursive = TRUE)')
  src <- rep1(src, 'writeLines(L, file.path(OUT_DIR, "U29c_lboot_diag.md"), useBytes = TRUE)', 'writeLines(L, file.path("manuscript", "_supp_parts", "U29c_lboot_diag_exact.md"), useBytes = TRUE)')
  src <- rep1(src, 'message("written: ", file.path(OUT_DIR, "U29c_lboot_diag.md"))', 'message("written: manuscript/_supp_parts/U29c_lboot_diag_exact.md")')
  EX <- file.path(SP, "U29c_lboot_diag_exact.md"); MS <- file.path("output_safe", "U29c_lboot_diag.md"); SKIP <- c("生成时间：", "人数与事件数")
}
if (file.exists(EX)) file.remove(EX)
eval(parse(text = src, encoding = "UTF-8"), envir = globalenv())
# ---------- 断言：只有原来遮蔽的格不同 ----------
ex <- readLines(EX, encoding = "UTF-8", warn = FALSE); ms <- readLines(MS, encoding = "UTF-8", warn = FALSE)
esc <- function(s) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", s)
skip <- Reduce(`|`, lapply(SKIP, function(k) grepl(k, ms, fixed = TRUE)))
same_len <- length(ex) == length(ms)
bad <- integer(0); n_cells <- 0L; n_lines <- 0L
if (same_len) for (i in which(!skip)) { if (ex[i] == ms[i]) next
  if (!grepl("<11", ms[i], fixed = TRUE)) { bad <- c(bad, i); next }
  pat <- paste0("^", gsub("<11", "(?:[1-9]|10)", esc(ms[i]), fixed = TRUE), "$")
  if (grepl(pat, ex[i], perl = TRUE)) { n_lines <- n_lines + 1L; n_cells <- n_cells + lengths(regmatches(ms[i], gregexpr("<11", ms[i], fixed = TRUE))) } else bad <- c(bad, i) }
ok <- same_len && length(bad) == 0 && !any(grepl("<11", ex[!skip], fixed = TRUE))
writeLines(c(sprintf("U25c：%s 精确版与 output_safe 版的比较（%s）", basename(EX), format(Sys.time(), "%Y-%m-%d %H:%M")),
             sprintf("行数：精确版 %d，output_safe 版 %d；不比较的行（生成时间、计数口径）%d 行", length(ex), length(ms), sum(skip)),
             sprintf("只因遮蔽不同的行 %d 行（原来显示 <11 的格 %d 个，精确版中都是 1–10 的整数）；其他不同的行 %d 行%s", n_lines, n_cells, length(bad), if (length(bad)) paste0("（第 ", paste(head(bad, 20), collapse = "、"), " 行）") else ""),
             sprintf("精确版中残留的 <11：%d 处", sum(grepl("<11", ex[!skip], fixed = TRUE))), sprintf("结论：%s", if (ok) "PASS" else "FAIL")),
           file.path("output_safe", sprintf("U25c_supp_exact_check_%s.txt", which_)), useBytes = TRUE)
message(sprintf("%s: masked lines %d, masked cells %d, other differences %d -> %s", basename(EX), n_lines, n_cells, length(bad), if (ok) "PASS" else "FAIL"))
if (!ok) quit(status = 1)
