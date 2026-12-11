# ============================================================
# U69（R26 指令第 8 步）：STROBE / RECORD 清单与补充材料 S1 按 r26b（v17）新出。由 R/U66_checklists.R 复制，只换输入与版本名：读入 R/U51_checklists.R（不改；它读入 U48 → U36 → U25g → U25e），只替换：
#   输入正文 r20 → r26b（补充 01；MD5 断言）；「draft v11」→「draft v17」（"Completed for draft v17"）；输出改用 v17 的文件名（v16 的文件不动）：
#   manuscript/checklists/STROBE_cohort_v17_completed.docx、RECORD_v17_completed.docx、checklist_locations_v17.csv；manuscript/_supp_parts/U69_S1_checklist.md
#   位置照 v16 不变（指令只要求新出一套）：方法、结果各小节的段数与 v16 相同；讨论由 7 段变为 9 段，涉及讨论段号的各格见 R26_待决定.md；U51 对 STROBE 16(a)、16(c) 的改动照旧
#   运行：Rscript --vanilla R/U69_checklists.R
# ============================================================
w <- readLines("R/U51_checklists.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s69 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
N69 <- c(s69('"manuscript_v4_draft_r20.md")', '"manuscript_v4_draft_r26b_20261107.md")'), s69('"da61b40414cf5d5ce497a22e839240bb"', '"391421e1f63082f071ce89cc4463f226"'),
  s69("draft v11", "draft v17"), s69("_v11_completed", "_v17_completed"), s69('"U51_S1_checklist.md"', '"U69_S1_checklist.md"'),
  s69('"checklist_locations_v11.csv"', '"checklist_locations_v17.csv"'), s69('"RECORD_document_v11.xml"', '"RECORD_document_v17.xml"'))
stopifnot(N69 == c(1, 1, 3, 2, 1, 1, 1), !any(grepl("r20[.]md|draft v11|_v11_completed|U51_S1_checklist|_v11[.]csv|_v11[.]xml", w[code])))
stopifnot(unname(tools::md5sum(file.path("manuscript", "v4_input", "manuscript_v4_draft_r26b_20261107.md"))) == "391421e1f63082f071ce89cc4463f226")
eval(parse(text = w, encoding = "UTF-8"))
