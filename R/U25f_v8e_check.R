# ============================================================
# U25f 第 6 项：V8e（稿件 v6 的补充编号）→ output_safe/U25b_v8e_check.txt（99_verify 的 V8e 读这个文件）
#   读入 R/U25e_v8e_check.R（不改），只替换：核对对象改为 manuscript_v6.md、supplement_v6.md、online_archive_v6.md；
#   r8 改写后提示语或关键语句变了的预设按 r8 与 v6 改写，r8 新增的引用各加一条预设（U25F_EXP，列在下面）；报告标题注明 U25f、稿件 v6
#   E1–E9 的检查本身不变。运行：Rscript --vanilla R/U25f_v8e_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25e_v8e_check.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, 'MSF <- file.path("manuscript", "manuscript_v5.md"); SPF <- file.path("manuscript", "supplement_v5.md"); ARF <- file.path("manuscript", "online_archive_v5.md");',
            'MSF <- file.path("manuscript", "manuscript_v6.md"); SPF <- file.path("manuscript", "supplement_v6.md"); ARF <- file.path("manuscript", "online_archive_v6.md");')
src <- rep1(src, 'EX <- data.frame(j = seq_along(EXP),', 'if (file.exists("R/U25f_v8e_exp.R")) source("R/U25f_v8e_exp.R", local = TRUE, encoding = "UTF-8")   # U25f：按 r8 改写或新增的预设（修改 EXP）\nEX <- data.frame(j = seq_along(EXP),')
src <- rep1(src, '(?=[A-Z])", ms[i], perl = TRUE)[[1]]', '(?=[A-Z\\\\[])", ms[i], perl = TRUE)[[1]]   # U25f：作者占位「[…]」之前也是句界（r8 的 Methods 末段两处 S2 引用之间隔着占位）')
src <- rep1(src, 'sprintf("V8e 补充编号核对（%s；U25e，稿件 v5：R/U25e_v8e_check.R）"', 'sprintf("V8e 补充编号核对（%s；U25f，稿件 v6：R/U25f_v8e_check.R，包装 R/U25e_v8e_check.R）"')
src <- rep1(src, '在 v5 正文或补充材料中都确实存在', '在 v6 正文或补充材料中都确实存在')
eval(parse(text = src, encoding = "UTF-8"))
