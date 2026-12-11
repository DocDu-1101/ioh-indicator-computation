# ============================================================
# U60（R22b 指令第 3 步）：V8c（正文 v13）。同 R/U59_number_check.R：读入 R/U51_number_check.R（不改）的代码，只换核对对象（manuscript_v13.md、supplement_v13.md）、替换记录（_v13_build）与另存名（*_v12.*）；
#   清单为 U46、U48、U49、U50 的清单，之后 R/U59_number_check_list.R（R21 的两条；不含其末尾写 U59_v8c_anchor.txt 的记录段，以免改写 v12 的记录），之后 R/U60_number_check_list.R
#   （只为 r22 / r22b 改写的句子重新定位：数字的定义、来源与算法不变）
#   报告照旧写到 output_safe/U25b_number_check.*（v12 的报告先另存为 *_v12.*）
#   运行：Rscript R/U60_number_check.R（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
w <- readLines("R/U51_number_check.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s60 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N60 <- c(s60('paste0("U25b_number_check_v11.", e)', 'paste0("U25b_number_check_v12.", e)'), s60("manuscript_v11b.md", "manuscript_v13.md"), s60("supplement_v11b.md", "supplement_v13.md"),
  s60("file.path('manuscript', '_v11b_build', 'U51_number_check_swaps.txt')", "file.path('manuscript', '_v13_build', 'U60_number_check_swaps.txt')"))
stopifnot(N60 == c(1, 1, 1, 1))
l59 <- readLines("R/U59_number_check_list.R", encoding = "UTF-8", warn = FALSE); n59 <- which(startsWith(l59, "# 记录：r21 的 20 处新句")); stopifnot(length(n59) == 1)
k <- which(startsWith(w, "L50 <- ")); stopifnot(length(k) == 1)
w <- append(w, c(sprintf(r"---(L50 <- paste0(L50, ", head(readLines('R/U59_number_check_list.R', encoding = 'UTF-8', warn = FALSE), %d)"))---", n59 - 1),
  r"---(L50 <- paste0(L50, if (file.exists("R/U60_number_check_list.R")) ", readLines('R/U60_number_check_list.R', encoding = 'UTF-8', warn = FALSE)" else ""))---"), after = k)
stopifnot(!any(grepl("_v11b[.]md|_v11b_build", w[!startsWith(w, "#")])))
# r22 改了方法 Q1 的小节标题，并新增单段子节 Software and code checks（原在方法 Q3 第 2 段末的 R 版本、写代码与交叉核验）：在 U46 的替换表 SW 中加两行，
#   m1 换成新标题，并加一节 msw，使这一节的数字也要逐个对上（核对规则不变）；替换后断言新节名都在
ins60 <- r"-----(SW <- rbind(SW, c('m1 = "Q1: the indicator under two sets of rules",', 'm1 = "Q1: computation rules and determinability", msw = "Software and code checks",')))-----"
k2 <- which(startsWith(w, "eval(parse(text = z")); stopifnot(length(k2) == 1)
w <- append(w, c(r"---(kz <- which(startsWith(z, "x <- c(x[-k], \"N46 <- ")); stopifnot(length(kz) == 1))---", r"---(z <- append(z, ins60, after = kz - 1))---",
  r"---(kz2 <- which(startsWith(z, "eval(parse(text = x")); stopifnot(length(kz2) == 1))---",
  r"---(z <- append(z, r"--(x <- append(x, "stopifnot(sum(grepl('m1 = \"Q1: computation rules and determinability\", msw = \"Software and code checks\",', src, fixed = TRUE)) == 1)", after = length(x) - 1))--", after = kz2 - 1))---"), after = k2 - 1)
eval(parse(text = w, encoding = "UTF-8"))
