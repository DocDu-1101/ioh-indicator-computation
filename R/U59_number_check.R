# ============================================================
# U59（R21 第 4 节）：V8c（正文 v12，r21）。读入 R/U51_number_check.R（不改）的代码，只换核对对象（manuscript_v12.md、supplement_v12.md）、替换记录（_v12_build）与另存名（*_v11b.*）；
#   清单为 U46、U48、U49、U50 的清单，之后 R/U59_number_check_list.R（只为 r21 改写的句子重新定位：Q1b、Q2a、Q2b、A1、D1、D2、D3b、D7、K1–K3；数字的定义、来源与算法不变）
#   报告照旧写到 output_safe/U25b_number_check.*（v11b 的报告先另存为 *_v11b.*）
#   运行：Rscript R/U59_number_check.R（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
w <- readLines("R/U51_number_check.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s59 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N59 <- c(s59('paste0("U25b_number_check_v11.", e)', 'paste0("U25b_number_check_v11b.", e)'), s59("manuscript_v11b.md", "manuscript_v12.md"), s59("supplement_v11b.md", "supplement_v12.md"),
  s59("file.path('manuscript', '_v11b_build', 'U51_number_check_swaps.txt')", "file.path('manuscript', '_v12_build', 'U59_number_check_swaps.txt')"))
stopifnot(N59 == c(1, 1, 1, 1))
k <- which(startsWith(w, "L50 <- ")); stopifnot(length(k) == 1)
w <- append(w, r"---(L50 <- paste0(L50, if (file.exists("R/U59_number_check_list.R")) ", readLines('R/U59_number_check_list.R', encoding = 'UTF-8', warn = FALSE)" else ""))---", after = k)
stopifnot(!any(grepl("_v11b[.]md|_v11b_build", w[!startsWith(w, "#")])))
eval(parse(text = w, encoding = "UTF-8"))
