# ============================================================
# U69（R26 指令第 7 步）：V8c（正文 v17）。由 R/U66_number_check.R 复制，只换核对对象（manuscript_v17.md、supplement_v17.md）、替换记录（_v17_build）与另存名（*_v16.*）；读入 R/U51_number_check.R（不改）的代码
#   清单：U46、U48、U49、U50，R/U59、U60、U62、U64、U66_number_check_list.R（都不含末尾写记录的一段），之后 R/U69_number_check_list.R（存在时；只为 r26b 改写的句子重新定位）
#   （数字的定义、来源与算法不变；r26b 新出现的数字与来源见 R26_修改记录「新出现的数字与来源」，写在 R/U69_number_check_list.R 中）
#   报告照旧写到 output_safe/U25b_number_check.*（v16 的报告先另存为 *_v16.*；v16 另有副本 U66_v8c_check.txt）
#   运行：Rscript R/U69_number_check.R（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
w <- readLines("R/U51_number_check.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s69 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N69 <- c(s69('paste0("U25b_number_check_v11.", e)', 'paste0("U25b_number_check_v16.", e)'), s69("manuscript_v11b.md", "manuscript_v17.md"), s69("supplement_v11b.md", "supplement_v17.md"),
  s69("file.path('manuscript', '_v11b_build', 'U51_number_check_swaps.txt')", "file.path('manuscript', '_v17_build', 'U69_number_check_swaps.txt')"))
stopifnot(N69 == c(1, 1, 1, 1))
l59 <- readLines("R/U59_number_check_list.R", encoding = "UTF-8", warn = FALSE); n59 <- which(startsWith(l59, "# 记录：r21 的 20 处新句")); stopifnot(length(n59) == 1)
l60 <- readLines("R/U60_number_check_list.R", encoding = "UTF-8", warn = FALSE); n60 <- which(startsWith(l60, "# 记录：新 id 与被替换的原 id")); stopifnot(length(n60) == 1, n60 == length(l60) - 1L)
l62 <- readLines("R/U62_number_check_list.R", encoding = "UTF-8", warn = FALSE); n62 <- which(startsWith(l62, "# 记录：新 id 与被替换的原 id")); stopifnot(length(n62) == 1, n62 == length(l62) - 1L)
l64 <- readLines("R/U64_number_check_list.R", encoding = "UTF-8", warn = FALSE); n64 <- which(startsWith(l64, "# 记录：新 id 与被替换的原 id")); stopifnot(length(n64) == 1, n64 == length(l64) - 1L)
l66 <- readLines("R/U66_number_check_list.R", encoding = "UTF-8", warn = FALSE); n66 <- which(startsWith(l66, "# 记录：新 id 与被替换的原 id")); stopifnot(length(n66) == 1, n66 == length(l66) - 1L)
k <- which(startsWith(w, "L50 <- ")); stopifnot(length(k) == 1)
w <- append(w, c(sprintf(r"---(L50 <- paste0(L50, ", head(readLines('R/U59_number_check_list.R', encoding = 'UTF-8', warn = FALSE), %d)"))---", n59 - 1),
  sprintf(r"---(L50 <- paste0(L50, ", head(readLines('R/U60_number_check_list.R', encoding = 'UTF-8', warn = FALSE), %d)"))---", n60 - 1),
  sprintf(r"---(L50 <- paste0(L50, ", head(readLines('R/U62_number_check_list.R', encoding = 'UTF-8', warn = FALSE), %d)"))---", n62 - 1),
  sprintf(r"---(L50 <- paste0(L50, ", head(readLines('R/U64_number_check_list.R', encoding = 'UTF-8', warn = FALSE), %d)"))---", n64 - 1),
  sprintf(r"---(L50 <- paste0(L50, ", head(readLines('R/U66_number_check_list.R', encoding = 'UTF-8', warn = FALSE), %d)"))---", n66 - 1),
  r"---(L50 <- paste0(L50, if (file.exists("R/U69_number_check_list.R")) ", readLines('R/U69_number_check_list.R', encoding = 'UTF-8', warn = FALSE)" else ""))---"), after = k)
stopifnot(!any(grepl("_v11b[.]md|_v11b_build", w[!startsWith(w, "#")])))
# 同 U64、U66：r22 改了方法 Q1 的小节标题并新增单段子节 Software and code checks，在 U46 的替换表 SW 中加两行（核对规则不变）
ins60 <- r"-----(SW <- rbind(SW, c('m1 = "Q1: the indicator under two sets of rules",', 'm1 = "Q1: computation rules and determinability", msw = "Software and code checks",')))-----"
k2 <- which(startsWith(w, "eval(parse(text = z")); stopifnot(length(k2) == 1)
w <- append(w, c(r"---(kz <- which(startsWith(z, "x <- c(x[-k], \"N46 <- ")); stopifnot(length(kz) == 1))---", r"---(z <- append(z, ins60, after = kz - 1))---",
  r"---(kz2 <- which(startsWith(z, "eval(parse(text = x")); stopifnot(length(kz2) == 1))---",
  r"---(z <- append(z, r"--(x <- append(x, "stopifnot(sum(grepl('m1 = \"Q1: computation rules and determinability\", msw = \"Software and code checks\",', src, fixed = TRUE)) == 1)", after = length(x) - 1))--", after = kz2 - 1))---"), after = k2 - 1)
dir.create(file.path("manuscript", "_v17_build"), showWarnings = FALSE)
eval(parse(text = w, encoding = "UTF-8"))
