# ============================================================
# U25g 第 1 项：Table 1 v7 → manuscript/tables_v7/（Table1.md、Table1.csv、TableS8_9a_groups.csv）
#   同 v6（R/U25f_table1.R 的输出，不改），只删去 Table1.md 脚注中的「; plan protocol/U32_plan.md」（指令第 1 节）；其余逐字节相同（断言）
#   运行：Rscript --vanilla R/U25g_table1.R
# ============================================================
I <- file.path("manuscript", "tables_v6"); O <- file.path("manuscript", "tables_v7"); dir.create(O, showWarnings = FALSE)
fs <- c("Table1.md", "Table1.csv", "TableS8_9a_groups.csv"); stopifnot(all(file.exists(file.path(I, fs))))
x <- readLines(file.path(I, "Table1.md"), encoding = "UTF-8", warn = FALSE)
OLD <- "(added post hoc for STROBE item 14(c); plan protocol/U32_plan.md)"; NEW <- "(added post hoc for STROBE item 14(c))"
i <- grep(OLD, x, fixed = TRUE); stopifnot(length(i) == 1, sum(grepl("U32_plan", x, fixed = TRUE)) == 1)
y <- x; y[i] <- sub(OLD, NEW, y[i], fixed = TRUE)
stopifnot(sum(x != y) == 1, !any(grepl("protocol/|derived_local|output_safe", y)))
writeLines(y, file.path(O, "Table1.md"), useBytes = TRUE)
for (f in fs[-1]) { stopifnot(file.copy(file.path(I, f), file.path(O, f), overwrite = TRUE)); stopifnot(unname(tools::md5sum(file.path(I, f))) == unname(tools::md5sum(file.path(O, f)))) }
cat("tables_v7 written: Table1.md (footnote path removed), Table1.csv and TableS8_9a_groups.csv identical to v6\n")
