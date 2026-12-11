# ============================================================
# U72（v18 试组装第 6 步）：STROBE / RECORD 清单与补充材料 S1 按 v18-pre 新出。照 R/U69_checklists.R 另存：读入 R/U51_checklists.R（不改；它读入 U48 → U36 → U25g → U25e），做 U69 的同样替换（换成 v18 的值）：
#   输入正文 → manuscript/manuscript_v18pre.md（MD5 断言；只用来取 STROBE、RECORD 两篇文献的编号，仍为 18、19）；「draft v17」→「draft v18」（"Completed for draft v18"）；
#   输出用 v18 的文件名（v17 的文件不动）：manuscript/checklists/STROBE_cohort_v18_completed.docx、RECORD_v18_completed.docx、checklist_locations_v18.csv；manuscript/_supp_parts/U72_S1_checklist.md
#   位置按 v18-pre 重定（v18 指令第 6 步）。v18-pre 与 v17 的段数：方法 Q1 由 2 段变为 5 段（v17 第 1 段 → v18 第 1–2 段：研究引擎与规格近似；v17 第 2 段 → v18 第 3–5 段：析因、H 与 U 及统计、事后病例池与遮蔽压力测试）；
#     结果 Q1 由 3 段变为 7 段（全部七段都是 Q1 的结果）；结果 Q3 由 1 段变为 2 段（第 1 段确认性假设，第 2 段比值、ΔAIC 与未校正估计）；讨论仍为 9 段，但内容重排：
#     第 7 段为局限（单一机构、择期、事后知情、残余混杂、病程长短、无法核实低读数与算法），第 8 段为建议与记录完整性，第 2–6 段为解释
#   改动的格（键：v17 → v18）：7、8、11、12a、12e、16b、R12.2（方法 Q1 的段号）；16a（结果 Q3 第 1–2 段；改动稿 S-12 (b)：Fig. 4 → Figure S10.2a）；17（结果 Q1 第 1–7 段、Q3 第 1–2 段）；
#     9、19、21（讨论第 5 段 → 第 7 段）；20（讨论第 2–4、7 段 → 第 2–6、8 段）；R19.1（讨论第 5 段 → 第 7–8 段）
#   最后照改动稿 S-25 把各格中的 "Supplementary Material S" 改为 "Supplement S"
#   运行：Rscript --vanilla R/U72_checklists.R
# ============================================================
w <- readLines("R/U51_checklists.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(w, "#")
s72 <- function(a, b) { n <- sum(lengths(regmatches(w[code], gregexpr(a, w[code], fixed = TRUE)))); stopifnot(n >= 1); w[code] <<- gsub(a, b, w[code], fixed = TRUE); n }
M18 <- file.path("manuscript", "manuscript_v18pre.md"); stopifnot(unname(tools::md5sum(M18)) == "975ae09dc779f1fab1158911b3530fdf")
N72 <- c(s72('"manuscript_v4_draft_r20.md")', '"../manuscript_v18pre.md")'), s72('"da61b40414cf5d5ce497a22e839240bb"', '"975ae09dc779f1fab1158911b3530fdf"'),
  s72("draft v11", "draft v18"), s72("_v11_completed", "_v18_completed"), s72('"U51_S1_checklist.md"', '"U72_S1_checklist.md"'),
  s72('"checklist_locations_v11.csv"', '"checklist_locations_v18.csv"'), s72('"RECORD_document_v11.xml"', '"RECORD_document_v18.xml"'))
stopifnot(N72 == c(1, 1, 3, 2, 1, 1, 1), !any(grepl("r20[.]md|draft v11|_v11_completed|U51_S1_checklist|_v11[.]csv|_v11[.]xml", w[code])))
# ---------- v18 的位置（在 U51 加的 16a、16c 两条之后再加；每条 rep1 断言原文恰好一次） ----------
CH <- rbind(
  c("7", "Methods, Q1, paragraphs 1–2; Methods, Q2, paragraph 1; Methods, Q3, paragraphs 1–2; Supplementary Material S7; Supplementary Material S8", "Methods, Q1, paragraphs 1–5; Methods, Q2, paragraph 1; Methods, Q3, paragraphs 1–2; Supplementary Material S7; Supplementary Material S8"),
  c("8", "Methods, Data and cohorts, paragraph 1; Methods, Q1, paragraph 1; Supplementary Material S7; Supplementary Material S8.7–S8.8", "Methods, Data and cohorts, paragraph 1; Methods, Q1, paragraphs 1–2; Supplementary Material S7; Supplementary Material S8.7–S8.8"),
  c("9", "Methods, Ethics and registration, paragraph 2; Methods, Q3, paragraph 2; Discussion, paragraph 5; Supplementary Material S2", "Methods, Ethics and registration, paragraph 2; Methods, Q3, paragraph 2; Discussion, paragraph 7; Supplementary Material S2"),
  c("11", "Methods, Q1, paragraph 2; Methods, Q3, paragraphs 1–2; Supplementary Material S7", "Methods, Q1, paragraphs 3–5; Methods, Q3, paragraphs 1–2; Supplementary Material S7"),
  c("12a", "Methods, Q1, paragraph 2; Methods, Q2, paragraph 1; Methods, Q3, paragraphs 1–2", "Methods, Q1, paragraphs 3–5; Methods, Q2, paragraph 1; Methods, Q3, paragraphs 1–2"),
  c("12e", "Methods, Q1, paragraph 1; Methods, Q2, paragraph 1; Methods, Q3, paragraph 2; Supplementary Material S10; Supplementary Material S12", "Methods, Q1, paragraphs 1–2; Methods, Q2, paragraph 1; Methods, Q3, paragraph 2; Supplementary Material S10; Supplementary Material S12"),
  c("16a", "Results, Q2, paragraphs 1–2; Results, Q3, paragraph 1; Methods, Q3, paragraph 2; Fig. 3; Fig. 4; Supplementary Material S10.6", "Results, Q2, paragraphs 1–2; Results, Q3, paragraphs 1–2; Methods, Q3, paragraph 2; Fig. 3; Figure S10.2a; Supplementary Material S10.6"),
  c("16b", "Methods, Q1, paragraph 1; Methods, Q3, paragraph 1; Results, Q3, paragraph 1", "Methods, Q1, paragraphs 1–2; Methods, Q3, paragraph 1; Results, Q3, paragraph 1"),
  c("17", "Results, Q1, paragraphs 1–3; Results, Q3, paragraph 1; Table 2; Fig. 2; Supplementary Material S10; Supplementary Material S11; Supplementary Material S12", "Results, Q1, paragraphs 1–7; Results, Q3, paragraphs 1–2; Table 2; Fig. 2; Supplementary Material S10; Supplementary Material S11; Supplementary Material S12"),
  c("19", "Discussion, paragraph 5", "Discussion, paragraph 7"),
  c("20", "Discussion, paragraphs 2–4; Discussion, paragraph 7", "Discussion, paragraphs 2–6; Discussion, paragraph 8"),
  c("21", "Discussion, paragraph 5", "Discussion, paragraph 7"),
  c("R12.2", "Methods, Q1, paragraph 1; Supplementary Material S7; Supplementary Material S8.7–S8.8", "Methods, Q1, paragraphs 1–2; Supplementary Material S7; Supplementary Material S8.7–S8.8"),
  c("R19.1", "Discussion, paragraph 5", "Discussion, paragraphs 7–8"))
stopifnot(!any(grepl("'", CH)), !anyDuplicated(CH[, 1]))
L72 <- c(sprintf("src <- rep1(src, '`%s` = \"%s\"', '`%s` = \"%s\"')", CH[, 1], CH[, 2], CH[, 1], CH[, 3]),
         "src <- gsub('Supplementary Material S', 'Supplement S', src, fixed = TRUE)")                   # 改动稿 S-25：最后一步
ins72 <- paste0("LOC <- c(LOC, ", paste(sprintf("r\"---(%s)---\"", L72), collapse = ", "), ")")
ka <- which(w == "z <- append(z, ins, after = k - 1)"); stopifnot(length(ka) == 1)
w <- append(w, sprintf("z <- append(z, %s, after = k)   # U72：v18 的位置，接在 U51 的两条之后", paste(deparse(ins72, width.cutoff = 500L), collapse = "")), after = ka)
writeLines(c(sprintf("%s\t%s\t%s", CH[, 1], CH[, 2], CH[, 3])), file.path("manuscript", "_v18_build", "U72_checklist_changes.tsv"), useBytes = TRUE)
eval(parse(text = w, encoding = "UTF-8"))
