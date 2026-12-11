# ============================================================
# U60（R22b 补充 01：待决定第 7 条的答复）：STROBE / RECORD 清单与补充材料 S1 按 r22b（v13）新出。同 R/U59_checklists.R：读入 R/U51_checklists.R（不改；它读入 U48 → U36 → U25g → U25e），只替换：
#   输入正文 r20 → r22b（MD5 断言）；「draft v11」→「draft v13」；输出改用 v13 的文件名（v12 的文件不动）：
#   manuscript/checklists/STROBE_cohort_v13_completed.docx、RECORD_v13_completed.docx、checklist_locations_v13.csv；manuscript/_supp_parts/U60_S1_checklist.md
#   位置不变：r22b 各小节的段数与 r21 相同（output_safe/U60_text.md），U51 对 STROBE 16(a)、16(c) 的改动（Results, Q2, paragraphs 1–2）照旧
#   运行：Rscript --vanilla R/U60_checklists.R
# ============================================================
w <- readLines("R/U51_checklists.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s60 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N60 <- c(s60('"manuscript_v4_draft_r20.md")', '"manuscript_v4_draft_r22b_20261104.md")'), s60('"da61b40414cf5d5ce497a22e839240bb"', '"67770b2661d67e60d429a0d64e60f994"'),
  s60("draft v11", "draft v13"), s60("_v11_completed", "_v13_completed"), s60('"U51_S1_checklist.md"', '"U60_S1_checklist.md"'),
  s60('"checklist_locations_v11.csv"', '"checklist_locations_v13.csv"'), s60('"RECORD_document_v11.xml"', '"RECORD_document_v13.xml"'))
stopifnot(N60 == c(1, 1, 3, 2, 1, 1, 1), !any(grepl("r20[.]md|draft v11|_v11_completed|U51_S1_checklist|_v11[.]csv|_v11[.]xml", w[code])))
stopifnot(unname(tools::md5sum(file.path("manuscript", "v4_input", "manuscript_v4_draft_r22b_20261104.md"))) == "67770b2661d67e60d429a0d64e60f994")
eval(parse(text = w, encoding = "UTF-8"))
