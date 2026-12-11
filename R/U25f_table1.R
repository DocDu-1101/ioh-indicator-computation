# ============================================================
# U25f 第 1 项：Table 1 v6 → manuscript/tables_v6/（Table1.md、Table1.csv、TableS8_9a_groups.csv）
#   以 v5 的表为底（manuscript/tables_v5/，不改），只在 Outcomes 区块末尾（O4 之后）加入 U32 第 4b 项的两行，并把它的脚注放在「Missing values」脚注之前；
#   两行与脚注逐字取自 manuscript/_supp_parts/U32_table1_los_exact.md（由 R/U32_finalize.R 从两次逐字节相同的运行写出）；其余各行与脚注不变（断言）
#   运行：Rscript --vanilla R/U25f_table1.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
V5 <- file.path("manuscript", "tables_v5"); V6 <- file.path("manuscript", "tables_v6"); dir.create(V6, showWarnings = FALSE)
P <- rd(file.path("manuscript", "_supp_parts", "U32_table1_los_exact.md"))
rows <- P[grepl("^[|]   ", P)]; fnote <- P[grepl("^[*]Postoperative length of stay", P)]; stopifnot(length(rows) == 2, length(fnote) == 1)
# ---------- Table1.md ----------
md <- rd(file.path(V5, "Table1.md"))
i <- which(md == "|   Composite of death, O2 or O3 (O4) | 97 (5.7) | — | — |"); j <- which(startsWith(md, "*Missing values:")); stopifnot(length(i) == 1, length(j) == 1, i < j)
md6 <- c(md[1:i], rows, md[(i + 1):(j - 1)], fnote, md[j:length(md)])
stopifnot(identical(md6[!md6 %in% c(rows, fnote)], md))
writeLines(md6, file.path(V6, "Table1.md"), useBytes = TRUE)
# ---------- Table1.csv ----------
suppressPackageStartupMessages(library(data.table)); cs <- as.data.frame(fread(file.path(V5, "Table1.csv"), encoding = "UTF-8", colClasses = "character", strip.white = FALSE))
k <- which(cs[[1]] == "  Composite of death, O2 or O3 (O4)"); stopifnot(length(k) == 1, k == nrow(cs))
cl <- lapply(strsplit(rows, "|", fixed = TRUE), function(z) trimws(z[-1]))
add <- as.data.frame(do.call(rbind, lapply(cl, function(z) c(paste0("  ", z[1]), z[2:4]))), stringsAsFactors = FALSE); names(add) <- names(cs)
cs6 <- rbind(cs, add)
fwrite(cs6, file.path(V6, "Table1.csv"))
stopifnot(file.copy(file.path(V5, "TableS8_9a_groups.csv"), file.path(V6, "TableS8_9a_groups.csv"), overwrite = TRUE))
cat(sprintf("Table 1 v6: %d rows (v5 %d + %d); footnotes %d\n", nrow(cs6), nrow(cs), nrow(add), sum(grepl("^[*][^*]", md6))))
