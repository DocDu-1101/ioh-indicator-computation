# ============================================================
# U37 第 4 项：最终一致性检查（V8g）按稿件 v8b 重跑 → output_safe/U25g_consistency.md（99_verify 的 V8g 读这个文件）
#   读入 R/U36_consistency.R 拼出的代码（都不改），只把补充材料与在线档案换成 v8b（正文仍为 manuscript_v8.md）；检查的内容与判断规则不变
#   运行：Rscript R/U37_consistency.R
# ============================================================
u <- readLines("R/U36_consistency.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = y", u[length(u)])); eval(parse(text = u[-length(u)], encoding = "UTF-8"))   # 得到 U36 替换之后的 y（不运行）
y <- s1(y, 'SPF <- file.path("manuscript", "supplement_v8.md"); ARF <- file.path("manuscript", "online_archive_v8.md")', 'SPF <- file.path("manuscript", "supplement_v8b.md"); ARF <- file.path("manuscript", "online_archive_v8b.md")')
y <- s1(y, '——U36 按 r13（稿件 v8）重跑"', '——U37 按稿件 v8b（正文同 v8；核心补充材料与在线档案 v8b）重跑"')
y <- s1(y, '脚本 `R/U36_consistency.R`（包装 `R/U25h_consistency.R` 与 `R/U25g_consistency.R`）。', '脚本 `R/U37_consistency.R`（包装 `R/U36_consistency.R`、`R/U25h_consistency.R` 与 `R/U25g_consistency.R`）。')
eval(parse(text = y, encoding = "UTF-8"))
