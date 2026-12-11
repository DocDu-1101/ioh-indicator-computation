# ============================================================
# U38a 第 1 步：正文 v8c → manuscript/manuscript_v8c.md 与 manuscript/_v8c_build/wordcount.txt（manuscript_v4_draft_r14.md，MD5 断言）
#   读入 R/U36_manuscript.R（不改），只替换：输入 r13 → r14；Table 1 用 tables_v8c；Box S1 与补充材料清单用 supplement_v8c.md；
#   Table 1 的表题删去与脚注第一句重复的一句（指令第 1.2 节第 1 项）；Supplementary File 2 的说明改为指令第 1.2 节第 2 项的写法；输出 v8c
#   运行：Rscript --vanilla R/U38_manuscript.R（先运行 R/U38_table1.R 与 R/U38_supplement.R）
# ============================================================
x <- readLines("R/U36_manuscript.R", encoding = "UTF-8", warn = FALSE)
sw <- function(a, b, n = NULL) { k <- sum(grepl(a, x, fixed = TRUE)); stopifnot(k >= 1, is.null(n) || k == n); x <<- gsub(a, b, x, fixed = TRUE) }
sw("manuscript_v4_draft_r13.md", "manuscript_v4_draft_r14.md"); sw("e3ff7e7b6818954ef0eaaa2ad916575e", "c6c6fa829523e29592d97d27d5de9005")
sw('"tables_v8"', '"tables_v8c"'); sw('"supplement_v8.md"', '"supplement_v8c.md"'); sw("supplement_v8.md S11.7", "supplement_v8c.md S11.7", 1)
sw('file.path("manuscript", "manuscript_v8.md")', 'file.path("manuscript", "manuscript_v8c.md")', 1); sw('"_v8_build"', '"_v8c_build"', 1)
sw('cap <- sub(" *\\\\[CC:[^]]*\\\\]", "", cap)', 'cap <- sub(" *\\\\[CC:[^]]*\\\\]", "", cap); cap <- sub(" Values are n (%) or median (interquartile range). Sex is shown as female and male n (%).", "", cap, fixed = TRUE); stopifnot(cap == "**Table 1.** Characteristics of the three cohorts.")', 1)
sw('"**Supplementary File 2** (online archive, for reviewers). The full deviation log, verbatim historical text and internal reports."',
   '"**Supplementary File 2** (online archive, for reviewers). The full deviation log, verbatim historical text, internal reports, and the full text of subsections moved from Supplementary File 1 (section A12)."', 1)
sw('cat(sprintf("manuscript_v8.md: ', 'cat(sprintf("manuscript_v8c.md: ', 1)
stopifnot(!any(grepl("r13[.]md|e3ff7e7b|tables_v8\"|supplement_v8[.]md|manuscript_v8[.]md|_v8_build", sub("   # .*$", "", x[!grepl("^#", x)]))))
eval(parse(text = x, encoding = "UTF-8"))
