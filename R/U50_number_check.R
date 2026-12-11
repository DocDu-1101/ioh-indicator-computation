# ============================================================
# U50（R20，J4 第 4 条）：V8c（正文 v11，r20）。同 R/U49_number_check.R：读入 R/U46_number_check.R（不改）的代码，只换核对对象 → manuscript_v11.md、supplement_v11.md；
#   替换记录写到 _v11_build；清单为 R/U46_number_check_list.R、R/U48_number_check_list.R、R/U49_number_check_list.R，之后 R/U50_number_check_list.R（r20 的句子，算法不变；删去的两处数字的核对项删去）。
#   报告照旧写到 output_safe/U25b_number_check.*（v10 的报告先另存为 *_v10.*）
#   运行：Rscript R/U50_number_check.R（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
for (e in c("csv", "txt")) { a <- file.path("output_safe", paste0("U25b_number_check.", e)); b <- file.path("output_safe", paste0("U25b_number_check_v10.", e)); if (!file.exists(b)) stopifnot(file.copy(a, b)) }
z <- readLines("R/U46_number_check.R", encoding = "UTF-8", warn = FALSE); z <- z[!grepl("^for [(]e in c[(]\"csv\", \"txt\"[)][)]", z)]          # v8c 报告的另存只在 U46 做一次
s1 <- function(a, b) { n <- sum(grepl(a, z, fixed = TRUE)); stopifnot(n >= 1); z <<- gsub(a, b, z, fixed = TRUE) }
s1("c('\"manuscript_v8c.md\"', '\"manuscript_v9.md\"')", "c('\"manuscript_v8c.md\"', '\"manuscript_v11.md\"')"); s1("c('\"supplement_v8c.md\"', '\"supplement_v9.md\"')", "c('\"supplement_v8c.md\"', '\"supplement_v11.md\"')")
s1("file.path('manuscript', '_v9_build', 'U46_number_check_swaps.txt')", "file.path('manuscript', '_v11_build', 'U50_number_check_swaps.txt')")
k <- grep("paste(readLines('R/U46_number_check_list.R'", z, fixed = TRUE); stopifnot(length(k) == 1)
L50 <- if (file.exists("R/U50_number_check_list.R")) ", readLines('R/U50_number_check_list.R', encoding = 'UTF-8', warn = FALSE)" else ""
z[k] <- sub("paste(readLines('R/U46_number_check_list.R', encoding = 'UTF-8', warn = FALSE), collapse = '\\\\n')",
            paste0("paste(c(readLines('R/U46_number_check_list.R', encoding = 'UTF-8', warn = FALSE), readLines('R/U48_number_check_list.R', encoding = 'UTF-8', warn = FALSE), readLines('R/U49_number_check_list.R', encoding = 'UTF-8', warn = FALSE)", L50, "), collapse = '\\\\n')"), z[k], fixed = TRUE)
stopifnot(grepl("R/U49_number_check_list.R", z[k], fixed = TRUE), !any(grepl("manuscript_v9[.]md|supplement_v9[.]md", z[!startsWith(z, "#")])))   # 注释行除外
eval(parse(text = z, encoding = "UTF-8"))
