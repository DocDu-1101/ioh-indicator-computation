# ============================================================
# U64（R24 指令第 6 步）：STROBE / RECORD 清单与补充材料 S1 按 r24（v15）新出。同 R/U62_checklists.R：读入 R/U51_checklists.R（不改；它读入 U48 → U36 → U25g → U25e），只替换：
#   输入正文 r20 → r24（MD5 断言）；「draft v11」→「draft v15」（"Completed for draft v15"）；输出改用 v15 的文件名（v14 的文件不动）：
#   manuscript/checklists/STROBE_cohort_v15_completed.docx、RECORD_v15_completed.docx、checklist_locations_v15.csv；manuscript/_supp_parts/U64_S1_checklist.md
#   位置不变：r24 各小节的段数与 r23b 相同（output_safe/U64_text.md），U51 对 STROBE 16(a)、16(c) 的改动（Results, Q2, paragraphs 1–2）照旧
#   运行：Rscript --vanilla R/U64_checklists.R
# ============================================================
w <- readLines("R/U51_checklists.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s64 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N64 <- c(s64('"manuscript_v4_draft_r20.md")', '"manuscript_v4_draft_r24_20261105.md")'), s64('"da61b40414cf5d5ce497a22e839240bb"', '"99a1fff8aa21ac6e7a57ad24c36e8762"'),
  s64("draft v11", "draft v15"), s64("_v11_completed", "_v15_completed"), s64('"U51_S1_checklist.md"', '"U64_S1_checklist.md"'),
  s64('"checklist_locations_v11.csv"', '"checklist_locations_v15.csv"'), s64('"RECORD_document_v11.xml"', '"RECORD_document_v15.xml"'))
stopifnot(N64 == c(1, 1, 3, 2, 1, 1, 1), !any(grepl("r20[.]md|draft v11|_v11_completed|U51_S1_checklist|_v11[.]csv|_v11[.]xml", w[code])))
stopifnot(unname(tools::md5sum(file.path("manuscript", "v4_input", "manuscript_v4_draft_r24_20261105.md"))) == "99a1fff8aa21ac6e7a57ad24c36e8762")
eval(parse(text = w, encoding = "UTF-8"))
