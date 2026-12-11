# ============================================================
# U25f 第 6 项：V8c（正文 v6 的每个数字对应到结果文件的一格）。读入 R/U25e_number_check.R 拼出的源代码（U25b 原脚本 + U25d、U25e 的替换；都不改），再做 U25f 的替换：
#   1. 核对对象改为 manuscript/manuscript_v6.md（r8）、manuscript/tables_v6/Table1.csv 与 supplement_v6.md（S3–S5 的说明段同 v5）
#   2. r8 改写或删去的句子：在 R/U25f_number_check_list.R 中删去旧预设、按 r8 的写法重写（数值的算法与来源不变）；r8 新增的数字（U30、U32、U33 的结果，
#      伦理批准编号、公开版规格的日期等）各加一条核对，来源写在核对表中
#   报告仍写到 output_safe/U25b_number_check.*（99_verify 的 V8c 读这些文件），末尾记录被核对文件的 MD5。运行：Rscript R/U25f_number_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
w <- readLines("R/U25e_number_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", w[length(w)])); eval(parse(text = w[-length(w)], encoding = "UTF-8"))   # 得到 U25e 替换之后的 src（不运行）
src <- rep1(src, 'x <- readLines(file.path("manuscript", "manuscript_v5.md"), encoding = "UTF-8", warn = FALSE)', 'x <- readLines(file.path("manuscript", "manuscript_v6.md"), encoding = "UTF-8", warn = FALSE)')
src <- rep1(src, 'T1 <- fread(file.path("manuscript", "tables_v5", "Table1.csv"), encoding = "UTF-8")', 'T1 <- fread(file.path("manuscript", "tables_v6", "Table1.csv"), encoding = "UTF-8")')
src <- rep1(src, 'SPV5 <- readLines(file.path("manuscript", "supplement_v5.md"), encoding = "UTF-8", warn = FALSE)', 'SPV5 <- readLines(file.path("manuscript", "supplement_v6.md"), encoding = "UTF-8", warn = FALSE)')
src <- rep1(src, 'CKF <- c(file.path("manuscript", "manuscript_v5.md"), file.path("manuscript", "tables_v5", "Table1.csv"), file.path("manuscript", "supplement_v5.md"),',
            'CKF <- c(file.path("manuscript", "manuscript_v6.md"), file.path("manuscript", "tables_v6", "Table1.csv"), file.path("manuscript", "supplement_v6.md"),')
if (file.exists("R/U25f_number_check_list.R")) src <- rep1(src, "# ---------- 运行核对 ----------", paste(readLines("R/U25f_number_check_list.R", encoding = "UTF-8", warn = FALSE), collapse = "\n"))
eval(parse(text = src, encoding = "UTF-8"))
