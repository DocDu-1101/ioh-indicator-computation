# ============================================================
# U25g 第 2 项：STROBE / RECORD 清单与补充材料 S1 按 v7 更新。读入 R/U25e_checklists.R（不改），只替换：
#   位置：STROBE 14(c) → Table 1；16(a) 加 Supplementary Material S10.6；22 → Title page (Disclosures)；17（Results Q1 第 1–4 段）、RECORD 12.1 与 22.1
#     （Declarations (Data availability)）在 v7 中存在，照旧；
#   S1 说明句：STROBE、RECORD 的文献编号从 r11 的参考文献表读出（不写死）；「draft v5」→「draft v7」；清单 docx 中的「draft v5」同样改为 v7
#   输出改用新文件名（旧文件不覆盖）：manuscript/checklists/STROBE_cohort_v7_completed.docx、RECORD_v7_completed.docx、checklist_locations_v7.csv；
#     manuscript/_supp_parts/U25g_S1_checklist.md。运行：Rscript --vanilla R/U25g_checklists.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
R11 <- readLines(file.path("manuscript", "v4_input", "manuscript_v4_draft_r11.md"), encoding = "UTF-8", warn = FALSE)
stopifnot(unname(tools::md5sum(file.path("manuscript", "v4_input", "manuscript_v4_draft_r11.md"))) == "f27ba519afee8d380de983d54e468b4c")
refno <- function(pat) { l <- grep(pat, R11, value = TRUE); l <- l[grepl("^[0-9]+\\. ", l)]; stopifnot(length(l) == 1); as.integer(sub("^([0-9]+)\\. .*$", "\\1", l)) }
nS <- refno("^[0-9]+\\. von Elm E, Altman DG"); nR <- refno("^[0-9]+\\. Benchimol EI, Smeeth L")
src <- readLines("R/U25e_checklists.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, '`14c` = "Methods, Q2, paragraph 1; Methods, Q3, paragraph 1",', '`14c` = "Table 1",')
src <- rep1(src, '`16a` = "Results, Q2, paragraphs 1–3; Results, Q3, paragraph 1; Methods, Q3, paragraph 2; Fig. 3; Fig. 4",', '`16a` = "Results, Q2, paragraphs 1–3; Results, Q3, paragraph 1; Methods, Q3, paragraph 2; Fig. 3; Fig. 4; Supplementary Material S10.6",')
src <- rep1(src, '`22` = "Declarations (Funding)",', '`22` = "Title page (Disclosures)",')
src <- rep1(src, "STROBE: von Elm et al. (reference 15 of the main text); RECORD: Benchimol et al. (reference 16). Locations refer to sections of draft v5 and to sections of this file;",
            sprintf("STROBE: von Elm et al. (reference %d of the main text); RECORD: Benchimol et al. (reference %d). Locations refer to sections of draft v7 and to sections of this file;", nS, nR))
src <- rep1(src, "associations with postoperative outcomes (draft v5).", "associations with postoperative outcomes (draft v7).")
src <- rep1(src, "Completed for draft v5 of:", "Completed for draft v7 of:")
src <- gsub("STROBE_cohort_v5_completed", "STROBE_cohort_v7_completed", src, fixed = TRUE)
src <- gsub("RECORD_v5_completed", "RECORD_v7_completed", src, fixed = TRUE)
src <- rep1(src, 'file.path("manuscript", "_supp_parts", "U25e_S1_checklist.md")', 'file.path("manuscript", "_supp_parts", "U25g_S1_checklist.md")')
src <- rep1(src, 'file.path(OUTD, "checklist_locations.csv")', 'file.path(OUTD, "checklist_locations_v7.csv")')
src <- rep1(src, 'xml_out <- file.path(B, "RECORD_document.xml")', 'xml_out <- file.path(B, "RECORD_document_v7.xml")')   # 中间文件也用新文件名（v5 的不覆盖）
stopifnot(!any(grepl("draft v5|_v5_completed|U25e_S1_checklist|\"checklist_locations.csv\"", src[!grepl("^#", src)])))   # 注释行中的旧文件名不影响运行
eval(parse(text = src, encoding = "UTF-8"))
cat(sprintf("STROBE reference %d, RECORD reference %d (from r11)\n", nS, nR))
