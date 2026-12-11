# ============================================================
# U48（R18b，补充 02 第 1 节第 7 条）：STROBE / RECORD 清单与补充材料 S1 按 r18b 更新。读入 R/U36_checklists.R（不改；它读入 U25g → U25e），只替换：
#   输入正文 r13 → r18b（MD5 断言）；「draft v8」→「draft v9b」；输出改用 v9b 的文件名（旧文件不覆盖）：
#   manuscript/checklists/STROBE_cohort_v9b_completed.docx、RECORD_v9b_completed.docx、checklist_locations_v9b.csv；manuscript/_supp_parts/U48_S1_checklist.md
#   位置：r15–r18 改动了两节的段落：结果 Q1 由 4 段合为 3 段（v8 第 2–4 段 → r18b 第 1–3 段），讨论由 5 段变为 7 段（v8 第 1、2、3、4、5 段 → r18b 第 1、2、4、5、7 段；
#   r18b 第 3 段为可判定性，第 6 段为后续工作）。因此改 STROBE 9、17、19、20、21 与 RECORD 19.1 的段号；其余各节的段数与 v8 相同，位置照旧
#   运行：Rscript --vanilla R/U48_checklists.R
# ============================================================
x <- readLines("R/U36_checklists.R", encoding = "UTF-8", warn = FALSE)
sw <- function(a, b) { n <- sum(grepl(a, x, fixed = TRUE)); stopifnot(n >= 1); x <<- gsub(a, b, x, fixed = TRUE) }
sw("manuscript_v4_draft_r13.md", "manuscript_v4_draft_r18b.md"); sw("e3ff7e7b6818954ef0eaaa2ad916575e", "e8c3ba3d92f64daecd98d5617d01d686")
sw("Locations refer to sections of draft v8", "Locations refer to sections of draft v9b"); sw("associations with postoperative outcomes (draft v8).", "associations with postoperative outcomes (draft v9b).")
sw("Completed for draft v8 of:", "Completed for draft v9b of:")
sw("STROBE_cohort_v8_completed", "STROBE_cohort_v9b_completed"); sw("RECORD_v8_completed", "RECORD_v9b_completed")
sw("U36_S1_checklist.md", "U48_S1_checklist.md"); sw("checklist_locations_v8.csv", "checklist_locations_v9b.csv"); sw("RECORD_document_v8.xml", "RECORD_document_v9b.xml")
LOC <- c(
  r"---(src <- rep1(src, '`9` = "Methods, Ethics and registration, paragraph 2; Methods, Q3, paragraph 2; Discussion, paragraph 4; Supplementary Material S2"', '`9` = "Methods, Ethics and registration, paragraph 2; Methods, Q3, paragraph 2; Discussion, paragraph 5; Supplementary Material S2"'))---",
  r"---(src <- rep1(src, '`17` = "Results, Q1, paragraphs 1–4;', '`17` = "Results, Q1, paragraphs 1–3;'))---",
  r"---(src <- rep1(src, '`19` = "Discussion, paragraph 4"', '`19` = "Discussion, paragraph 5"'))---",
  r"---(src <- rep1(src, '`20` = "Discussion, paragraphs 2–3; Discussion, paragraph 5"', '`20` = "Discussion, paragraphs 2–4; Discussion, paragraph 7"'))---",
  r"---(src <- rep1(src, '`21` = "Discussion, paragraph 4"', '`21` = "Discussion, paragraph 5"'))---",
  r"---(src <- rep1(src, '`R19.1` = "Discussion, paragraph 4"', '`R19.1` = "Discussion, paragraph 5"'))---")
k <- grep("^eval[(]parse[(]text = x", x); stopifnot(length(k) == 1)
y <- x[k]; x <- x[-k]
k2 <- grep("^eval[(]parse[(]text = src", x); stopifnot(length(k2) == 0)                                     # U36 的 src 替换写在 x 中，在 U25g 的 eval 之前插入
k3 <- grep("^x <- append[(]x, 'src <- rep1[(]src, \"each database was analysed separately", x); stopifnot(length(k3) == 1)
x <- append(x, sprintf("x <- append(x, %s, after = k - 1)", paste(deparse(LOC, width.cutoff = 500L), collapse = "")), after = k3)
stopifnot(!any(grepl("r13[.]md|draft v8\\b|_v8_completed|U36_S1_checklist|_v8[.]csv|_v8[.]xml", sub("   # .*$", "", x[!grepl("^#", x)]))))
eval(parse(text = c(x, y), encoding = "UTF-8"))
