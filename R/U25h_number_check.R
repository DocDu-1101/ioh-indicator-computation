# ============================================================
# U25h 第 2 项：V8c（正文 v7，r12）。读入 R/U25g_number_check.R 拼出的源代码（U25b 原脚本 + U25d–U25g 的替换与清单；都不改），
#   再把 R/U25h_number_check_list.R 插入到 U25g 清单之后、「运行核对」之前（r12 改写的 4 条预设按 r12 重写，数值与来源不变）
#   核对对象（manuscript_v7.md 等）与 U25g 相同。报告仍写到 output_safe/U25b_number_check.*（99_verify 的 V8c 读这些文件）。运行：Rscript R/U25h_number_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
w <- readLines("R/U25g_number_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", w[length(w)])); eval(parse(text = w[-length(w)], encoding = "UTF-8"))   # 得到 U25g 替换之后的 src（不运行）
src <- rep1(src, "# ---------- 运行核对 ----------", paste(readLines("R/U25h_number_check_list.R", encoding = "UTF-8", warn = FALSE), collapse = "\n"))
eval(parse(text = src, encoding = "UTF-8"))
