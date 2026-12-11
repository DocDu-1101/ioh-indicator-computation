# ============================================================
# U59（R21 第 3 节）：STROBE / RECORD 清单与补充材料 S1 按 r21（v12）新出。读入 R/U51_checklists.R（不改；它读入 U48 → U36 → U25g → U25e），只替换：
#   输入正文 r20 → r21（MD5 断言）；「draft v11」→「draft v12」；输出改用 v12 的文件名（v11 的文件不动）：
#   manuscript/checklists/STROBE_cohort_v12_completed.docx、RECORD_v12_completed.docx、checklist_locations_v12.csv；manuscript/_supp_parts/U59_S1_checklist.md
#   位置不变：r21 的段落结构与 r20 相同（R/U59_text.R 断言各节段数相同），U51 对 STROBE 16(a)、16(c) 的改动（Results, Q2, paragraphs 1–2）照旧
#   运行：Rscript --vanilla R/U59_checklists.R
# ============================================================
w <- readLines("R/U51_checklists.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s59 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N59 <- c(s59('"manuscript_v4_draft_r20.md")', '"manuscript_v4_draft_r21.md")'), s59('"da61b40414cf5d5ce497a22e839240bb"', '"f5e6161244262ca5d70c8a4a89737aec"'),
  s59("draft v11", "draft v12"), s59("_v11_completed", "_v12_completed"), s59('"U51_S1_checklist.md"', '"U59_S1_checklist.md"'),
  s59('"checklist_locations_v11.csv"', '"checklist_locations_v12.csv"'), s59('"RECORD_document_v11.xml"', '"RECORD_document_v12.xml"'))
stopifnot(N59 == c(1, 1, 3, 2, 1, 1, 1), !any(grepl("r20[.]md|draft v11|_v11_completed|U51_S1_checklist|_v11[.]csv|_v11[.]xml", w[code])))
stopifnot(unname(tools::md5sum(file.path("manuscript", "v4_input", "manuscript_v4_draft_r21.md"))) == "f5e6161244262ca5d70c8a4a89737aec")
eval(parse(text = w, encoding = "UTF-8"))
