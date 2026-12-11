# ============================================================
# U36 第 4 项：最终一致性检查（V8g）按 r13（稿件 v8）重跑 → output_safe/U25g_consistency.md（99_verify 的 V8g 读这个文件）
#   读入 R/U25h_consistency.R 拼出的代码（R/U25g_consistency.R + U25h 的替换；都不改），只做与 r13 和 v8 对应的替换（检查的内容与判断规则不变）：
#   1. 核对对象改为 manuscript_v8.md、supplement_v8.md、online_archive_v8.md
#   2. 查找用的写法按 r13 与 v8 的美式拼写更新（数值的算法不变）
#   3. 加两项（指令第 4 节）：正文不再出现「most sensitive」；正文中的英式拼写为 0（参考文献除外）——R/U36_consistency_add.R；词表之外的英式拼写只报告
#   运行：Rscript R/U36_consistency.R
# ============================================================
u <- readLines("R/U25h_consistency.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = y", u[length(u)])); eval(parse(text = u[-length(u)], encoding = "UTF-8"))   # 得到 U25h 替换之后的 y（不运行）
s1 <- function(y, a, b) { n <- lengths(regmatches(y, gregexpr(a, y, fixed = TRUE))); if (n != 1) stop("定位不唯一（", n, " 处）：", a); sub(a, b, y, fixed = TRUE) }
y <- s1(y, 'MSF <- file.path("manuscript", "manuscript_v7.md"); SPF <- file.path("manuscript", "supplement_v7.md"); ARF <- file.path("manuscript", "online_archive_v7.md")',
           'MSF <- file.path("manuscript", "manuscript_v8.md"); SPF <- file.path("manuscript", "supplement_v8.md"); ARF <- file.path("manuscript", "online_archive_v8.md")')
y <- s1(y, 'sprintf("%s adult anaesthetics in MOVER and %s cases"', 'sprintf("%s adult anesthetics in MOVER and %s cases"')
if (file.exists("R/U36_consistency_fix.R")) source("R/U36_consistency_fix.R", local = TRUE)   # 运行中发现的其他写法更新
y <- s1(y, "# ---------- 报告 ----------", paste(c(readLines("R/U36_consistency_add.R", encoding = "UTF-8", warn = FALSE), "# ---------- 报告 ----------"), collapse = "\n"))
y <- s1(y, '"# U25g 最终一致性检查（V8g；指令第 4 节）——U25h 按 r12 重跑"', '"# U25g 最终一致性检查（V8g；指令第 4 节）——U36 按 r13（稿件 v8）重跑"')
y <- s1(y, '脚本 `R/U25h_consistency.R`（包装 `R/U25g_consistency.R`）。', '脚本 `R/U36_consistency.R`（包装 `R/U25h_consistency.R` 与 `R/U25g_consistency.R`）。')
stopifnot(!grepl("(manuscript|supplement|online_archive)_v7[.]md", y))
eval(parse(text = y, encoding = "UTF-8"))
