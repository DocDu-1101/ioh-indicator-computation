# ============================================================
# U62（R23 指令第 8 步）：STROBE / RECORD 清单与补充材料 S1 按 r23（v14）新出。同 R/U60_checklists.R：读入 R/U51_checklists.R（不改；它读入 U48 → U36 → U25g → U25e），只替换：
#   输入正文 r20 → r23（MD5 断言）；「draft v11」→「draft v14」（"Completed for draft v14"）；输出改用 v14 的文件名（v13 的文件不动）：
#   manuscript/checklists/STROBE_cohort_v14_completed.docx、RECORD_v14_completed.docx、checklist_locations_v14.csv；manuscript/_supp_parts/U62_S1_checklist.md
#   位置不变：r23 各小节的段数与 r22b 相同（output_safe/U62_text.md），U51 对 STROBE 16(a)、16(c) 的改动（Results, Q2, paragraphs 1–2）照旧
#   运行：Rscript --vanilla R/U62_checklists.R
# ============================================================
w <- readLines("R/U51_checklists.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s62 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N62 <- c(s62('"manuscript_v4_draft_r20.md")', '"manuscript_v4_draft_r23_20261104.md")'), s62('"da61b40414cf5d5ce497a22e839240bb"', '"6b68674f1930e44adc35d9974c1b10a1"'),
  s62("draft v11", "draft v14"), s62("_v11_completed", "_v14_completed"), s62('"U51_S1_checklist.md"', '"U62_S1_checklist.md"'),
  s62('"checklist_locations_v11.csv"', '"checklist_locations_v14.csv"'), s62('"RECORD_document_v11.xml"', '"RECORD_document_v14.xml"'))
stopifnot(N62 == c(1, 1, 3, 2, 1, 1, 1), !any(grepl("r20[.]md|draft v11|_v11_completed|U51_S1_checklist|_v11[.]csv|_v11[.]xml", w[code])))
stopifnot(unname(tools::md5sum(file.path("manuscript", "v4_input", "manuscript_v4_draft_r23_20261104.md"))) == "6b68674f1930e44adc35d9974c1b10a1")
eval(parse(text = w, encoding = "UTF-8"))
