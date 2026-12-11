# ============================================================
# U51（R20b，R20 补充 02 第 1 节）：STROBE / RECORD 清单与补充材料 S1 按 r20（v11）新出。读入 R/U48_checklists.R（不改；它读入 U36 → U25g → U25e），只替换：
#   输入正文 r18b → r20（MD5 断言）；「draft v9b」→「draft v11」；输出改用 v11 的文件名（v9b 的文件不动）：
#   manuscript/checklists/STROBE_cohort_v11_completed.docx、RECORD_v11_completed.docx、checklist_locations_v11.csv；manuscript/_supp_parts/U51_S1_checklist.md
#   位置：r20 的结果 Q2 由 3 段变为 2 段（原第 3 段并入第 2 段），STROBE 16(a)、16(c) 的「Results, Q2, paragraphs 1–3」→「paragraphs 1–2」；其余各格照旧（补充 02 第 1 节已逐格对照）
#   运行：Rscript --vanilla R/U51_checklists.R
# ============================================================
z <- readLines("R/U48_checklists.R", encoding = "UTF-8", warn = FALSE)
s51 <- function(a, b) { n <- sum(grepl(a, z, fixed = TRUE)); stopifnot(n >= 1); z <<- gsub(a, b, z, fixed = TRUE) }
s51('sw("manuscript_v4_draft_r13.md", "manuscript_v4_draft_r18b.md")', 'sw("manuscript_v4_draft_r13.md", "manuscript_v4_draft_r20.md")')
s51('"e8c3ba3d92f64daecd98d5617d01d686"', '"da61b40414cf5d5ce497a22e839240bb"')
s51('"Locations refer to sections of draft v9b"', '"Locations refer to sections of draft v11"'); s51('"associations with postoperative outcomes (draft v9b)."', '"associations with postoperative outcomes (draft v11)."')
s51('"Completed for draft v9b of:"', '"Completed for draft v11 of:"')
s51('"STROBE_cohort_v9b_completed"', '"STROBE_cohort_v11_completed"'); s51('"RECORD_v9b_completed"', '"RECORD_v11_completed"'); s51('"U48_S1_checklist.md"', '"U51_S1_checklist.md"')
s51('"checklist_locations_v9b.csv"', '"checklist_locations_v11.csv"'); s51('"RECORD_document_v9b.xml"', '"RECORD_document_v11.xml"')
k <- which(startsWith(z, 'k <- grep("^eval[(]parse[(]text = x", x)')); stopifnot(length(k) == 1)                    # LOC 定义之后、U48 拼接代码之前
ins <- r"-----(LOC <- c(LOC, r"---(src <- rep1(src, '`16a` = "Results, Q2, paragraphs 1–3;', '`16a` = "Results, Q2, paragraphs 1–2;'))---", r"---(src <- rep1(src, '`16c` = "Results, Q2, paragraphs 1–3;', '`16c` = "Results, Q2, paragraphs 1–2;'))---"))-----"
z <- append(z, ins, after = k - 1)
stopifnot(!any(grepl("r18b[.]md|draft v9b|_v9b_completed|U48_S1_checklist|_v9b[.]csv|_v9b[.]xml", z[!grepl("^#", z)])))
eval(parse(text = z, encoding = "UTF-8"))
