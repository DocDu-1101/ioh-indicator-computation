# ============================================================
# U38a 第 1.3 节：最终一致性检查（V8g）按稿件 v8c 重跑 → output_safe/U25g_consistency.md（99_verify 的 V8g 读这个文件）
#   读入 R/U37_consistency.R 拼出的代码（都不改），只改：核对对象换成 manuscript_v8c.md、supplement_v8c.md、online_archive_v8c.md；S11.5 的新节标题；
#   第 8 项「正文中的英式拼写为 0」改用 R/U38_spelling2.R 的词表（U36 的词表加上 9 个词表外的词，Claude 对 U36 待决定第 2、3 条的决定）；检查的内容与判断规则不变
#   运行：Rscript R/U38_consistency.R
# ============================================================
u <- readLines("R/U37_consistency.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = y", u[length(u)])); eval(parse(text = u[-length(u)], encoding = "UTF-8"))   # 得到 U37 替换之后的 y（不运行）
y <- s1(y, 'MSF <- file.path("manuscript", "manuscript_v8.md"); SPF <- file.path("manuscript", "supplement_v8b.md"); ARF <- file.path("manuscript", "online_archive_v8b.md")',
           'MSF <- file.path("manuscript", "manuscript_v8c.md"); SPF <- file.path("manuscript", "supplement_v8c.md"); ARF <- file.path("manuscript", "online_archive_v8c.md")')
y <- s1(y, 'S115 <- sec_txt(sp, "### S11.5 Minutes needed to change indeterminate classifications, and intervals between readings (post hoc)")', 'S115 <- sec_txt(sp, "### S11.5 Distance from the 15-minute limit in indeterminate cases, and intervals between readings (post hoc)")')
y <- s1(y, 'source("R/U36_spelling.R", local = TRUE)', 'source("R/U38_spelling2.R", local = TRUE)')
y <- s1(y, '词表同指令第 0 节第 6 条：anaesthesia、anaesthetic(s)、artefact(s)、standardised、randomised、centre、programme(s)、summarised、analysed、labelled 及其词形，return to theatre）', '词表同 U36 指令第 0 节第 6 条，加 U38 的 9 个词：anaemia、oesophag-、haemoglobin、tumour、grey、colour、generalised、gynaecological、licence）')
y <- s1(y, '——U37 按稿件 v8b（正文同 v8；核心补充材料与在线档案 v8b）重跑"', '——U38 按稿件 v8c（r14）重跑"')
y <- s1(y, '脚本 `R/U37_consistency.R`（包装', '脚本 `R/U38_consistency.R`（包装 `R/U37_consistency.R`、')
eval(parse(text = y, encoding = "UTF-8"))
