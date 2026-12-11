# ============================================================
# U46（R18 指令第 4 节 S3、第 6 节第 2 项）：V8c（正文 v9，r18）。读入 R/U38_number_check.R（不改）拼出的源代码，只换读入的文件：
#   核对对象 manuscript_v8c.md → manuscript_v9.md、supplement_v8c.md → supplement_v9.md（Table 1 仍为 tables_v8c，r18 没有改它）；
#   结果文件改读 U42 更正后的版本（定位表 G4）：v3-real-r1 的 run1 → u42-J1 克隆的 run1（模块 M 更正后重跑；C1 与模块 L 与原运行逐字节相同，见 output_safe/U42_regression.md）；
#   _supp_parts 的 U29d、U30、U31F、U33、U34、U35 精确数版 → _supp_parts/U42_rerun/J*/…_d3fix
#   报告照 v8c 写到 output_safe/U25b_number_check.*（99_verify 的 V8c 读它们）；v8c 的报告先另存为 output_safe/U25b_number_check_v8c.*（只在还没有另存时）
#   运行：Rscript R/U46_number_check.R（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
RUN1M <- file.path(dirname(normalizePath(".", winslash = "/")), "repro_20261027", "u42-J1", "derived_local", "U29_real", "run1"); stopifnot(dir.exists(RUN1M))
for (e in c("csv", "txt")) { a <- file.path("output_safe", paste0("U25b_number_check.", e)); b <- file.path("output_safe", paste0("U25b_number_check_v8c.", e)); if (!file.exists(b)) stopifnot(file.copy(a, b)) }
x <- readLines("R/U38_number_check.R", encoding = "UTF-8", warn = FALSE)
k <- grep("^eval\\(parse\\(text = src", x); stopifnot(length(k) == 1, k == length(x))
P <- 'file.path("manuscript", "_supp_parts", "U42_rerun", "%s", "%s")'
SW <- rbind(
  c('RUN1 <- file.path(LOCAL_DIR, "U29_real", "run1")', sprintf('RUN1 <- "%s"', RUN1M)),
  c('"manuscript_v8c.md"', '"manuscript_v9.md"'), c('"supplement_v8c.md"', '"supplement_v9.md"'),
  c('file.path("manuscript", "_supp_parts", "U29d_results_exact.md")', sprintf(P, "J4", "U29d_results_exact_d3fix.md")),
  c('file.path("manuscript", "_supp_parts", "U30_results_exact.md")', sprintf(P, "J5", "U30_results_exact_d3fix.md")),
  c('file.path("manuscript", "_supp_parts", "U31F_results_exact.md")', sprintf(P, "J7", "U31F_results_exact_d3fix.md")),
  c('file.path("manuscript", "_supp_parts", "U31F_full_exact.csv")', sprintf(P, "J7", "U31F_full_exact_d3fix.csv")),
  c('file.path("manuscript", "_supp_parts", "U33_results_exact.md")', sprintf(P, "J8", "U33_results_exact_d3fix.md")),
  c('file.path("manuscript", "_supp_parts", "U33_full_exact.csv")', sprintf(P, "J8", "U33_full_exact_d3fix.csv")),
  c('file.path("manuscript", "_supp_parts", "U34_results_exact.md")', sprintf(P, "J9", "U34_results_exact_d3fix.md")),
  c('file.path("manuscript", "_supp_parts", "U35_results_exact.md")', sprintf(P, "J10", "U35_results_exact_d3fix.md")),
  # U34、U35 的逐例结果（V8c 由它们重算，不读报告）：改读 U42 更正后的重跑（u42-J9、u42-J10 克隆的 derived_local）
  c('file.path(LOCAL_DIR, "U34", "run1", ', sprintf('file.path("%s", "U34", "run1", ', sub("/u42-J1/.*$", "/u42-J9/derived_local", RUN1M))),
  c('assign("R1", file.path("derived_local", "U35", "run1"), envir = e35)', sprintf('assign("R1", "%s", envir = e35)', sub("/u42-J1/.*$", "/u42-J10/derived_local/U35/run1", RUN1M))),
  # Box S1 第 3 版（R18 S5）：核对范围取第 3 版的 Box（表题到末段）；第 2 版的 6 项停用，第 3 版的各项见 R/U46_number_check_list.R
  c('bx0 <- which(startsWith(SPV5, "**Box S1.** Before comparing")); stopifnot(length(bx0) == 1); bx1 <- bx0 + 2; while (grepl("^[0-9]+[.] ", SPV5[bx1 + 1])) bx1 <- bx1 + 1',
    'bx0 <- which(startsWith(SPV5, "**Box S1. Two kinds of uncertainty")); bx1 <- which(startsWith(SPV5, "\\"Flagged\\", \\"not flagged regardless\\" and \\"indeterminate\\" refer to")); stopifnot(length(bx0) == 1, length(bx1) == 1, bx0 < bx1)'),
  c('lab("box_list", ', '(function(...) NULL)("box_list", '), c('add("box_res", ', '(function(...) NULL)("box_res", '), c('add("box_ord", ', '(function(...) NULL)("box_ord", '),
  c('add("box_art", ', '(function(...) NULL)("box_art", '), c('add("box_unc", ', '(function(...) NULL)("box_unc", '), c('add("box_mod", ', '(function(...) NULL)("box_mod", '))
x <- c(x[-k], "N46 <- integer(nrow(SW)); for (j in seq_len(nrow(SW))) { N46[j] <- sum(lengths(regmatches(src, gregexpr(SW[j, 1], src, fixed = TRUE)))); src <- gsub(SW[j, 1], SW[j, 2], src, fixed = TRUE) }",
  "writeLines(sprintf('%d\t%s', N46, SW[, 1]), file.path('manuscript', '_v9_build', 'U46_number_check_swaps.txt'), useBytes = TRUE); stopifnot(N46[c(1:3, 12:19)] >= 1)",
  "km <- grep('# ---------- 运行核对 ----------', src, fixed = TRUE); stopifnot(length(km) == 1, lengths(regmatches(src[km], gregexpr('# ---------- 运行核对 ----------', src[km], fixed = TRUE))) == 1); src[km] <- sub('# ---------- 运行核对 ----------', paste(readLines('R/U46_number_check_list.R', encoding = 'UTF-8', warn = FALSE), collapse = '\\n'), src[km], fixed = TRUE)",
  "stopifnot(!any(grepl('manuscript_v8c[.]md|supplement_v8c[.]md', src)))", x[k])
eval(parse(text = x, encoding = "UTF-8"))
