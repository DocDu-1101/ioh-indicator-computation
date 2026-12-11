# ============================================================
# U25g 第 2 项：V8e（稿件 v7 的补充编号）→ output_safe/U25b_v8e_check.txt（99_verify 的 V8e 读这个文件）
#   读入 R/U25f_v8e_check.R 拼出的源代码（R/U25e_v8e_check.R + U25f 的替换；都不改），再做 U25g 的替换：
#   1. 核对对象改为 manuscript_v7.md、supplement_v7.md、online_archive_v7.md，清单位置改为 manuscript/checklists/checklist_locations_v7.csv
#   2. 预设：U25f 的增改之后再读入 R/U25g_v8e_exp.R（r11 改写或新增的引用）
#   3. E6（首次引用的顺序）只统计 Abstract 之后的正文：补充材料第 3 行写的是「in the order in which the main text first cites them」，
#      A&A 的标题页（登记、表图数）不是正文；标题页上的引用仍要逐条对上预设（E3）、关键语句逐字找到（E4）
#   4. E9 增加「Title page (X)」一类位置：Abstract 之前有「**X:**」开头的一行
#   E1–E5、E7、E8 不变。运行：Rscript --vanilla R/U25g_v8e_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
w <- readLines("R/U25f_v8e_check.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", w[length(w)])); eval(parse(text = w[-length(w)], encoding = "UTF-8"))   # 得到 U25f 替换之后的 src（不运行）
src <- rep1(src, 'MSF <- file.path("manuscript", "manuscript_v6.md"); SPF <- file.path("manuscript", "supplement_v6.md"); ARF <- file.path("manuscript", "online_archive_v6.md"); CLF <- file.path("manuscript", "checklists", "checklist_locations.csv")',
            'MSF <- file.path("manuscript", "manuscript_v7.md"); SPF <- file.path("manuscript", "supplement_v7.md"); ARF <- file.path("manuscript", "online_archive_v7.md"); CLF <- file.path("manuscript", "checklists", "checklist_locations_v7.csv")')
src <- rep1(src, 'if (file.exists("R/U25f_v8e_exp.R")) source("R/U25f_v8e_exp.R", local = TRUE, encoding = "UTF-8")',
            'if (file.exists("R/U25f_v8e_exp.R")) source("R/U25f_v8e_exp.R", local = TRUE, encoding = "UTF-8"); source("R/U25g_v8e_exp.R", local = TRUE, encoding = "UTF-8")')
src <- rep1(src, 'first <- unique(CIT$s)', 'ABS0 <- which(ms == "## Abstract"); stopifnot(length(ABS0) == 1); first <- unique(CIT$s[CIT$line > ABS0])   # U25g：标题页不是正文')
src <- rep1(src, 'ck("E6", "S1–S12 按正文首次引用的顺序编号"', 'ck("E6", "S1–S12 按正文（Abstract 之后）首次引用的顺序编号"')
src <- rep1(src, '  if (l == "Title") return(grepl("^# ", ms[1]))',
            '  if (l == "Title") return(grepl("^# ", ms[1]))\n  if (grepl("^Title page \\\\(", l)) { k <- sub("^Title page \\\\((.*)\\\\)$", "\\\\1", l); return(any(grepl(sprintf("^\\\\*\\\\*%s:\\\\*\\\\*", k), ms[seq_len(which(ms == "## Abstract") - 1)]))) }   # U25g：标题页上的项')
src <- rep1(src, '在 v6 正文或补充材料中都确实存在', '在 v7 正文或补充材料中都确实存在')
src <- rep1(src, 'sprintf("V8e 补充编号核对（%s；U25f，稿件 v6：R/U25f_v8e_check.R，包装 R/U25e_v8e_check.R）"', 'sprintf("V8e 补充编号核对（%s；U25g，稿件 v7：R/U25g_v8e_check.R，包装 R/U25f_v8e_check.R 与 R/U25e_v8e_check.R）"')
eval(parse(text = src, encoding = "UTF-8"))
