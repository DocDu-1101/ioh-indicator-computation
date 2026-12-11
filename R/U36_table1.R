# ============================================================
# U36 第 2 项：Table 1 v8 → manuscript/tables_v8/（Table1.md、Table1.csv、TableS8_9a_groups.csv）；原脚注 → manuscript/_supp_parts/U36_S7_table1_footnote.md（移入 S7）
#   同 v7（R/U25g_table1.R 的输出，不改）。两处改动：
#   1. 脚注整段换成指令第 2 节给出的段落（从指令文件中逐字读取）；段中的数字（1,326、730、1,680–1,689、729、1,355、13、10）与原脚注逐一核对，不同就停下
#   2. 行名「Return to theatre (O3)」改为「Return to the operating room (O3)」（指令第 0 节第 6 条的词表；正文的美式拼写）
#   原脚注逐字移入补充材料 S7（指令：原脚注中的详细定义已在 S7；S7 缺少的就把原文移过去）：为不遗漏，整段原文都移入，由 R/U36_supplement.R 放在 S7 的表后
#   Table1.csv 与 TableS8_9a_groups.csv 逐字节同 v7（数据文件，行名不改；V8c 按它核对数字）
#   运行：Rscript --vanilla R/U36_table1.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
INS <- file.path("manuscript", "v4_input", "U36_图表与格式修订_r13重建_给ClaudeCode的指令.md"); stopifnot(unname(tools::md5sum(INS)) == "8728f219fcc9faa0787975af773d0026")
I <- file.path("manuscript", "tables_v7"); O <- file.path("manuscript", "tables_v8"); dir.create(O, showWarnings = FALSE)
x <- rd(file.path(I, "Table1.md"))
NEWFN <- sub("^> ", "", grep("^> Values are n [(]%[)] or median", rd(INS), value = TRUE)); stopifnot(length(NEWFN) == 1)
fi <- which(grepl("^[*][^*]", x)); stopifnot(length(fi) == 9, all(diff(fi) == 1), fi[length(fi)] == length(x))
OLD <- x[fi]
# ---------- 1. 数字核对：新段落中的每个数字都在原脚注中 ----------
num <- function(s) regmatches(s, gregexpr("(?<![0-9A-Za-z.])[0-9]{1,3}(,[0-9]{3})*(?![0-9])", s, perl = TRUE))[[1]]
nn <- setdiff(unique(num(gsub("osf[.]io/[a-z0-9]+|v1[.]1|O[1-4]|<65|MAP <65", "", NEWFN))), character(0))
REQ <- c("1,326", "730", "1,680–1,689", "729", "1,355", "13", "10")                       # 指令第 2 节列出的数字
stopifnot(all(REQ %in% nn))
oldn <- unique(num(paste(OLD, collapse = " ")))
miss <- setdiff(nn, c(oldn, "65"))                                                  # 65 是阈值（MAP <65 mmHg），原脚注中写作「MAP <65 mmHg」
if (length(miss)) stop("新脚注中的数字不在原脚注中：", paste(miss, collapse = ", "))
stopifnot(grepl("osf.io/u49w2", paste(OLD, collapse = " "), fixed = TRUE), grepl("osf.io/4dp58", paste(OLD, collapse = " "), fixed = TRUE),
          grepl("VitalDB asa 13", OLD[9], fixed = TRUE), grepl("at least 10 valid arterial records", OLD[4], fixed = TRUE),
          grepl("(confirmation cohort 1,680–1,689, discovery cohort 729, VitalDB 1,355)", OLD[8], fixed = TRUE), grepl("1,326 of 1,363", OLD[2], fixed = TRUE), grepl("the 730 patients", OLD[2], fixed = TRUE))
# ---------- 2. 行名的拼写 ----------
i3 <- which(x == "|   Return to theatre (O3) | 30 (1.8) | — | — |"); stopifnot(length(i3) == 1)
y <- x; y[i3] <- "|   Return to the operating room (O3) | 30 (1.8) | — | — |"
y <- c(y[seq_len(fi[1] - 1)], paste0("*", NEWFN, "*"))
stopifnot(!any(grepl("protocol/|derived_local|output_safe", y)), sum(grepl("^[|]", y)) == sum(grepl("^[|]", x)))
writeLines(y, file.path(O, "Table1.md"), useBytes = TRUE)
for (f in c("Table1.csv", "TableS8_9a_groups.csv")) { stopifnot(file.copy(file.path(I, f), file.path(O, f), overwrite = TRUE)); stopifnot(unname(tools::md5sum(file.path(I, f))) == unname(tools::md5sum(file.path(O, f)))) }
# ---------- 原脚注 → S7 ----------
S7 <- c("**Former footnote of Table 1 (draft v7).** In draft v8 the footnote of Table 1 was shortened for the journal format; its full text is kept here (spelling as in the rest of this file).", "",
        paste0("- ", sub("[*]$", "", sub("^[*]", "", OLD))))
writeLines(S7, file.path("manuscript", "_supp_parts", "U36_S7_table1_footnote.md"), useBytes = TRUE)
cat(sprintf("tables_v8 written: footnote replaced (numbers %s all in the old footnote), O3 row relabelled; old footnote (%d lines) -> _supp_parts/U36_S7_table1_footnote.md\n", paste(REQ, collapse = " "), length(OLD)))
