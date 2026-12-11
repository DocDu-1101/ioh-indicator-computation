# ============================================================
# U25g 第 0 项：V8c（正文 v7 的每个数字对应到结果文件的一格）。读入 R/U25f_number_check.R 拼出的源代码（U25b 原脚本 + U25d、U25e、U25f 的替换；都不改），再做 U25g 的替换：
#   1. 核对对象改为 manuscript/manuscript_v7.md（r11）、manuscript/tables_v7/Table1.csv 与 supplement_v7.md；「Key Points」的小标题按 r11
#   2. 核对范围加上补充材料 v7 的 Box S1（S11.7，由 r11 的「Checklist for Supplementary Material S11」一节移入，正文的一部分）
#   3. r11 改写或删去的句子、r11 新增的数字（U34、U35、队列层面、P4P 计分档等）：R/U25g_number_check_list.R（插入到 U25f 清单之后、「运行核对」之前）
#   4. 被核对文件加上 U34、U35 的精确数版结果
#   报告仍写到 output_safe/U25b_number_check.*（99_verify 的 V8c 读这些文件），末尾记录被核对文件的 MD5。运行：Rscript R/U25g_number_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
w <- readLines("R/U25f_number_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", w[length(w)])); eval(parse(text = w[-length(w)], encoding = "UTF-8"))   # 得到 U25f 替换之后的 src（不运行）
src <- rep1(src, 'x <- readLines(file.path("manuscript", "manuscript_v6.md"), encoding = "UTF-8", warn = FALSE)', 'x <- readLines(file.path("manuscript", "manuscript_v7.md"), encoding = "UTF-8", warn = FALSE)')
src <- rep1(src, 'T1 <- fread(file.path("manuscript", "tables_v6", "Table1.csv"), encoding = "UTF-8")', 'T1 <- fread(file.path("manuscript", "tables_v7", "Table1.csv"), encoding = "UTF-8")')
src <- rep1(src, 'SPV5 <- readLines(file.path("manuscript", "supplement_v6.md"), encoding = "UTF-8", warn = FALSE)', 'SPV5 <- readLines(file.path("manuscript", "supplement_v7.md"), encoding = "UTF-8", warn = FALSE)')
src <- rep1(src, 'kp = "Editor\'s key points"', 'kp = "Key Points"')
src <- rep1(src, 'CKF <- c(file.path("manuscript", "manuscript_v6.md"), file.path("manuscript", "tables_v6", "Table1.csv"), file.path("manuscript", "supplement_v6.md"),',
            'CKF <- c(file.path("manuscript", "manuscript_v7.md"), file.path("manuscript", "tables_v7", "Table1.csv"), file.path("manuscript", "supplement_v7.md"), file.path("manuscript", "_supp_parts", "U34_results_exact.md"), file.path("manuscript", "_supp_parts", "U35_results_exact.md"),')
# Box S1（S11.7）作为一个「节」加入核对范围（做法同 U25e 加入 S3–S5 的说明段）
src <- rep1(src, 'SECS <- c(SECS, s3p = "Supplementary Material S3 (paragraph)", s4p = "Supplementary Material S4 (paragraph)", s5p = "Supplementary Material S5 (paragraph)"); TXT <- c(TXT, SUPP)',
  paste('bx0 <- which(startsWith(SPV5, "**Box S1.** Before comparing")); stopifnot(length(bx0) == 1); bx1 <- bx0 + 2; while (grepl("^[0-9]+[.] ", SPV5[bx1 + 1])) bx1 <- bx1 + 1',
        'SUPP <- c(SUPP, box = paste(SPV5[bx0:bx1][nzchar(SPV5[bx0:bx1])], collapse = "\\n"))',
        'SECS <- c(SECS, s3p = "Supplementary Material S3 (paragraph)", s4p = "Supplementary Material S4 (paragraph)", s5p = "Supplementary Material S5 (paragraph)", box = "Supplementary Material S11.7 (Box S1)"); TXT <- c(TXT, SUPP)', sep = "\n"))
if (file.exists("R/U25g_number_check_list.R")) src <- rep1(src, "# ---------- 运行核对 ----------", paste(readLines("R/U25g_number_check_list.R", encoding = "UTF-8", warn = FALSE), collapse = "\n"))
eval(parse(text = src, encoding = "UTF-8"))
