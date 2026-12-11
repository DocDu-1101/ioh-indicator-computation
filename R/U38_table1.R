# ============================================================
# U38a 第 1.2 节第 1 项：Table 1 v8c → manuscript/tables_v8c/（Table1.md、Table1.csv、TableS8_9a_groups.csv）
#   同 v8（R/U36_table1.R 的输出，不改），两处改动：行名「Anaemia」→「Anemia」；脚注末尾加指令给出的一句（逐字）。
#   表题中与脚注第一句重复的一句由 R/U38_manuscript.R 从表题中删去（脚注保留）。Table1.csv 与 TableS8_9a_groups.csv 逐字节同 v8
#   运行：Rscript --vanilla R/U38_table1.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
I <- file.path("manuscript", "tables_v8"); O <- file.path("manuscript", "tables_v8c"); dir.create(O, showWarnings = FALSE)
x <- rd(file.path(I, "Table1.md"))
ia <- which(startsWith(x, "| Anaemia |")); stopifnot(length(ia) == 1); x[ia] <- sub("| Anaemia |", "| Anemia |", x[ia], fixed = TRUE)
fi <- which(grepl("^[*][^*]", x)); stopifnot(length(fi) == 1, endsWith(x[fi], "Missing values: VitalDB ASA 13.*"))
ADD <- "—, not available or not applicable in that cohort; outcomes O3 and O4 were not computed for the discovery cohort under the confirmation-cohort definitions (Supplementary Material S7)."
x[fi] <- sub("Missing values: VitalDB ASA 13.*", paste("Missing values: VitalDB ASA 13.", ADD, "*", sep = " "), x[fi], fixed = TRUE); x[fi] <- sub(" [*]$", "*", x[fi])
stopifnot(endsWith(x[fi], paste0(ADD, "*")), !any(grepl("Anaemia", x)))
writeLines(x, file.path(O, "Table1.md"), useBytes = TRUE)
for (f in c("Table1.csv", "TableS8_9a_groups.csv")) { stopifnot(file.copy(file.path(I, f), file.path(O, f), overwrite = TRUE)); stopifnot(unname(tools::md5sum(file.path(I, f))) == unname(tools::md5sum(file.path(O, f)))) }
cat("tables_v8c written: Anemia; footnote sentence added\n")
