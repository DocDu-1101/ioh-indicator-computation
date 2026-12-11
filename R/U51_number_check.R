# ============================================================
# U51（R20b）：V8c（正文 v11b，与 r20 相同）。由 R/U50_number_check.R 只换核对对象（manuscript_v11b.md、supplement_v11b.md）、替换记录（_v11b_build）与另存名（*_v11.*）得到；清单同 U50
#   运行：Rscript R/U51_number_check.R（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
for (e in c("csv", "txt")) { a <- file.path("output_safe", paste0("U25b_number_check.", e)); b <- file.path("output_safe", paste0("U25b_number_check_v11.", e)); if (!file.exists(b)) stopifnot(file.copy(a, b)) }
z <- readLines("R/U46_number_check.R", encoding = "UTF-8", warn = FALSE); z <- z[!grepl("^for [(]e in c[(]\"csv\", \"txt\"[)][)]", z)]          # v8c 报告的另存只在 U46 做一次
s1 <- function(a, b) { n <- sum(grepl(a, z, fixed = TRUE)); stopifnot(n >= 1); z <<- gsub(a, b, z, fixed = TRUE) }
s1("c('\"manuscript_v8c.md\"', '\"manuscript_v9.md\"')", "c('\"manuscript_v8c.md\"', '\"manuscript_v11b.md\"')"); s1("c('\"supplement_v8c.md\"', '\"supplement_v9.md\"')", "c('\"supplement_v8c.md\"', '\"supplement_v11b.md\"')")
s1("file.path('manuscript', '_v9_build', 'U46_number_check_swaps.txt')", "file.path('manuscript', '_v11b_build', 'U51_number_check_swaps.txt')")
k <- grep("paste(readLines('R/U46_number_check_list.R'", z, fixed = TRUE); stopifnot(length(k) == 1)
L50 <- if (file.exists("R/U50_number_check_list.R")) ", readLines('R/U50_number_check_list.R', encoding = 'UTF-8', warn = FALSE)" else ""
z[k] <- sub("paste(readLines('R/U46_number_check_list.R', encoding = 'UTF-8', warn = FALSE), collapse = '\\\\n')",
            paste0("paste(c(readLines('R/U46_number_check_list.R', encoding = 'UTF-8', warn = FALSE), readLines('R/U48_number_check_list.R', encoding = 'UTF-8', warn = FALSE), readLines('R/U49_number_check_list.R', encoding = 'UTF-8', warn = FALSE)", L50, "), collapse = '\\\\n')"), z[k], fixed = TRUE)
stopifnot(grepl("R/U49_number_check_list.R", z[k], fixed = TRUE), !any(grepl("manuscript_v9[.]md|supplement_v9[.]md", z[!startsWith(z, "#")])))   # 注释行除外
eval(parse(text = z, encoding = "UTF-8"))
