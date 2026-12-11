# ============================================================
# U36：STROBE / RECORD 清单与补充材料 S1 按 v8 更新。读入 R/U25g_checklists.R（不改；它再读入 R/U25e_checklists.R），只替换：
#   输入正文 r11 → r13（MD5 断言；参考文献的编号与 r11 相同，脚本仍从表中读出）；「draft v7」→「draft v8」；输出改用 v8 的文件名（旧文件不覆盖）
#   位置：r13 各节的段落数与 r12 相同（r13 的新内容都写在原有段落中，见 U36_progress），各条位置照旧；
#   位置说明中本研究自己的文字按美式拼写（RECORD 1.3「analysed」→「analyzed」）；STROBE 条目原文与题目（如 Generalisability）是逐字照录，不改
#   运行：Rscript --vanilla R/U36_checklists.R
# ============================================================
x <- readLines("R/U25g_checklists.R", encoding = "UTF-8", warn = FALSE)
sw <- function(a, b) { n <- sum(grepl(a, x, fixed = TRUE)); stopifnot(n >= 1); x <<- gsub(a, b, x, fixed = TRUE) }
sw("manuscript_v4_draft_r11.md", "manuscript_v4_draft_r13.md"); sw("f27ba519afee8d380de983d54e468b4c", "e3ff7e7b6818954ef0eaaa2ad916575e")
sw("Locations refer to sections of draft v7", "Locations refer to sections of draft v8"); sw("associations with postoperative outcomes (draft v7).", "associations with postoperative outcomes (draft v8).")
sw("Completed for draft v7 of:", "Completed for draft v8 of:")
sw("STROBE_cohort_v7_completed", "STROBE_cohort_v8_completed"); sw("RECORD_v7_completed", "RECORD_v8_completed")
sw("U25g_S1_checklist.md", "U36_S1_checklist.md"); sw("checklist_locations_v7.csv", "checklist_locations_v8.csv"); sw("RECORD_document_v7.xml", "RECORD_document_v8.xml")
k <- grep("^eval[(]parse[(]text = src", x); stopifnot(length(k) == 1)
x <- append(x, 'src <- rep1(src, "each database was analysed separately.", "each database was analyzed separately.")   # U36：本研究自己的文字按美式拼写', after = k - 1)
stopifnot(!any(grepl("r11[.]md|draft v7|_v7_completed|U25g_S1_checklist|_v7[.]csv|_v7[.]xml", sub("   # .*$", "", x[!grepl("^#", x)]))))
eval(parse(text = x, encoding = "UTF-8"))
