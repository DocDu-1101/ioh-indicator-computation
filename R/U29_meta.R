# ============================================================
# U29 结果文件的结构（2026-10-23）：derived_local/U29_real/run1 中每个 CSV 的行数、列名与列类型 → output_safe/U29/meta.txt
#   只写元数据（不写任何取值），供编写报告脚本使用；*_cases.csv 是每台一行的病例文件，只列列名与行数
# ============================================================
source("config.R")
A <- file.path(LOCAL_DIR, "U29_real", "run1")
fs <- sort(list.files(A, "[.]csv$"))
L <- unlist(lapply(fs, function(f) { x <- fread(file.path(A, f), nrows = if (grepl("_cases[.]csv$", f)) 0L else -1L)
  n <- if (grepl("_cases[.]csv$", f)) length(readLines(file.path(A, f))) - 1L else nrow(x)
  c(sprintf("## %s（%d 行 × %d 列）", f, n, ncol(x)), paste(sprintf("%s:%s", names(x), vapply(x, function(v) class(v)[1], "")), collapse = ", "), "") }))
od <- file.path(OUT_DIR, "U29"); dir.create(od, showWarnings = FALSE)
writeLines(L, file.path(od, "meta.txt"), useBytes = TRUE); cat(length(fs), "files\n")
