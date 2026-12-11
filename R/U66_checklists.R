# ============================================================
# U66（R25 指令第 7 步）：STROBE / RECORD 清单与补充材料 S1 按 r25b（v16）新出。由 R/U64_checklists.R 复制，只换输入与版本名：读入 R/U51_checklists.R（不改；它读入 U48 → U36 → U25g → U25e），只替换：
#   输入正文 r20 → r25b（补充 02；MD5 断言）；「draft v11」→「draft v16」（"Completed for draft v16"）；输出改用 v16 的文件名（v15 的文件不动）：
#   manuscript/checklists/STROBE_cohort_v16_completed.docx、RECORD_v16_completed.docx、checklist_locations_v16.csv；manuscript/_supp_parts/U66_S1_checklist.md
#   位置不变：r25b 各小节的段数与 v15 相同（output_safe/U66_text.md），U51 对 STROBE 16(a)、16(c) 的改动（Results, Q2, paragraphs 1–2）照旧
#   运行：Rscript --vanilla R/U66_checklists.R
# ============================================================
w <- readLines("R/U51_checklists.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s66 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N66 <- c(s66('"manuscript_v4_draft_r20.md")', '"manuscript_v4_draft_r25b_20261107.md")'), s66('"da61b40414cf5d5ce497a22e839240bb"', '"97a2f56dc4f2e09595fd8ea601721312"'),
  s66("draft v11", "draft v16"), s66("_v11_completed", "_v16_completed"), s66('"U51_S1_checklist.md"', '"U66_S1_checklist.md"'),
  s66('"checklist_locations_v11.csv"', '"checklist_locations_v16.csv"'), s66('"RECORD_document_v11.xml"', '"RECORD_document_v16.xml"'))
stopifnot(N66 == c(1, 1, 3, 2, 1, 1, 1), !any(grepl("r20[.]md|draft v11|_v11_completed|U51_S1_checklist|_v11[.]csv|_v11[.]xml", w[code])))
stopifnot(unname(tools::md5sum(file.path("manuscript", "v4_input", "manuscript_v4_draft_r25b_20261107.md"))) == "97a2f56dc4f2e09595fd8ea601721312")
eval(parse(text = w, encoding = "UTF-8"))
