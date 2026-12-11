# ============================================================
# U49（R19 第 4 节）：V8c（正文 v10，r19）。同 R/U48_number_check.R：读入 R/U46_number_check.R（不改）的代码，只换核对对象 → manuscript_v10.md、supplement_v10.md；
#   替换记录写到 _v10_build；清单为 R/U46_number_check_list.R、R/U48_number_check_list.R，之后 R/U49_number_check_list.R（r19 改写的句子：P4、P6 等的预期文字，算法不变）。
#   报告照旧写到 output_safe/U25b_number_check.*（v9b 的报告先另存为 *_v9b.*）
#   运行：Rscript R/U49_number_check.R（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
for (e in c("csv", "txt")) { a <- file.path("output_safe", paste0("U25b_number_check.", e)); b <- file.path("output_safe", paste0("U25b_number_check_v9b.", e)); if (!file.exists(b)) stopifnot(file.copy(a, b)) }
z <- readLines("R/U46_number_check.R", encoding = "UTF-8", warn = FALSE); z <- z[!grepl("^for [(]e in c[(]\"csv\", \"txt\"[)][)]", z)]          # v8c 报告的另存只在 U46 做一次
s1 <- function(a, b) { n <- sum(grepl(a, z, fixed = TRUE)); stopifnot(n >= 1); z <<- gsub(a, b, z, fixed = TRUE) }
s1("c('\"manuscript_v8c.md\"', '\"manuscript_v9.md\"')", "c('\"manuscript_v8c.md\"', '\"manuscript_v10.md\"')"); s1("c('\"supplement_v8c.md\"', '\"supplement_v9.md\"')", "c('\"supplement_v8c.md\"', '\"supplement_v10.md\"')")
s1("file.path('manuscript', '_v9_build', 'U46_number_check_swaps.txt')", "file.path('manuscript', '_v10_build', 'U49_number_check_swaps.txt')")
k <- grep("paste(readLines('R/U46_number_check_list.R'", z, fixed = TRUE); stopifnot(length(k) == 1)
L49 <- if (file.exists("R/U49_number_check_list.R")) ", readLines('R/U49_number_check_list.R', encoding = 'UTF-8', warn = FALSE)" else ""
z[k] <- sub("paste(readLines('R/U46_number_check_list.R', encoding = 'UTF-8', warn = FALSE), collapse = '\\\\n')",
            paste0("paste(c(readLines('R/U46_number_check_list.R', encoding = 'UTF-8', warn = FALSE), readLines('R/U48_number_check_list.R', encoding = 'UTF-8', warn = FALSE)", L49, "), collapse = '\\\\n')"), z[k], fixed = TRUE)
stopifnot(grepl("R/U48_number_check_list.R", z[k], fixed = TRUE), !any(grepl("manuscript_v9[.]md|supplement_v9[.]md", z[!startsWith(z, "#")])))   # 注释行除外
eval(parse(text = z, encoding = "UTF-8"))
