# ============================================================
# U29 两次真实运行的比较（2026-10-23）：derived_local/U29_real/run1 与 run2 的结果文件逐项比较（不含 logs/ 与完成标记）
#   CSV：列名、行数相同；数值列缺失位置相同且最大绝对差 ≤ 1e-12；其余列完全相同。说明文件（.md）逐行相同
#   输出 output_safe/U29/compare.txt：每个文件一行（文件名、行列数、数值列数、最大绝对差、是否逐字节相同、结论），不含任何取值；有任何一项不通过即以状态 1 退出
# ============================================================
source("config.R")
A <- file.path(LOCAL_DIR, "U29_real", "run1"); B <- file.path(LOCAL_DIR, "U29_real", "run2"); TOL <- 1e-12
lf <- function(d) sort(grep("^logs/", list.files(d, recursive = TRUE), value = TRUE, invert = TRUE))
fa <- lf(A); fb <- lf(B)
same_set <- identical(fa, fb)
cmp1 <- function(f) {
  pa <- file.path(A, f); pb <- file.path(B, f); byte <- unname(tools::md5sum(pa) == tools::md5sum(pb))
  if (!grepl("[.]csv$", f)) { ok <- identical(readLines(pa, warn = FALSE), readLines(pb, warn = FALSE))
    return(data.table(file = f, rows = NA_integer_, cols = NA_integer_, num_cols = NA_integer_, max_abs_diff = NA_real_, byte_identical = byte, ok = ok)) }
  a <- fread(pa); b <- fread(pb)
  if (!identical(names(a), names(b)) || nrow(a) != nrow(b)) return(data.table(file = f, rows = nrow(a), cols = ncol(a), num_cols = NA_integer_, max_abs_diff = NA_real_, byte_identical = byte, ok = FALSE))
  num <- names(a)[vapply(a, is.numeric, TRUE) & vapply(b, is.numeric, TRUE)]
  d <- vapply(num, function(v) { x <- as.numeric(a[[v]]); y <- as.numeric(b[[v]])
    if (!identical(is.na(x), is.na(y))) return(Inf); k <- !is.na(x); if (!any(k)) 0 else max(abs(x[k] - y[k])) }, 0)
  oth <- setdiff(names(a), num); same_oth <- all(vapply(oth, function(v) identical(as.character(a[[v]]), as.character(b[[v]])), TRUE))
  mx <- if (length(d)) max(d) else 0
  data.table(file = f, rows = nrow(a), cols = ncol(a), num_cols = length(num), max_abs_diff = mx, byte_identical = byte, ok = same_oth && mx <= TOL) }
R <- rbindlist(lapply(intersect(fa, fb), cmp1))
od <- file.path(OUT_DIR, "U29"); dir.create(od, showWarnings = FALSE)
L <- c(sprintf("U29 两次真实运行的比较（%s）：run1 与 run2，容差 1e-12（绝对差）", format(Sys.time(), "%Y-%m-%d %H:%M")),
       sprintf("文件集合相同：%s（run1 %d 个，run2 %d 个）", if (same_set) "是" else "否", length(fa), length(fb)),
       sprintf("逐字节相同的文件：%d / %d；通过的文件：%d / %d；最大绝对差：%s", sum(R$byte_identical), nrow(R), sum(R$ok), nrow(R), format(max(R$max_abs_diff, 0, na.rm = TRUE), digits = 3)),
       sprintf("结论：%s", if (same_set && all(R$ok)) "两次运行一致" else "**不一致**"), "",
       "file,rows,cols,num_cols,max_abs_diff,byte_identical,ok", apply(R[, .(file, rows, cols, num_cols, format(max_abs_diff, digits = 3), byte_identical, ok)], 1, paste, collapse = ","))
writeLines(L, file.path(od, "compare.txt"), useBytes = TRUE); cat(L[1:4], sep = "\n")
if (!(same_set && all(R$ok))) quit(status = 1)
