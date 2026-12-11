# ============================================================
# U25f 第 2、3 项：补充材料 v6 与在线档案 v6 → manuscript/supplement_v6.md、manuscript/online_archive_v6.md
#   以 v5（MD5 断言）为底，只在指定位置增加内容；v5 的其余文字逐字保留（脚本核对：v5 的每一行都按原顺序出现在 v6 中，只有 S2.5 的 AI 说明一句按指令替换）
#   补充材料（编号仍为 S1–S12）：
#     S2.2 标签表：加入 u29d-r1 之后的新 tag（提交号与日期从仓库读出，按时间排列）
#     S2.5：AI 说明改为 output_safe/U31_ai_use_audit.md 第 4 节的英文事实陈述（逐字照录），再加一句作者事后复核的记录位置（指令第 2 节）
#     S2.7：偏离摘要加 deviations 第 283–287 行（U31F、U30、U32、VitalDB 血压信号的来源、U33），每条一句
#     S7：在「Data source」一行之后补一行 VitalDB 的数据来源（出处 deviations 第 286 行）
#     S10.6：_supp_parts/U32_S10_unadjusted_exact.md；S11.3、S11.4：_supp_parts/U25f_S11_3.md、U25f_S11_4.md（R/U25f_s11_parts.R）
#   在线档案（Supplementary File 2）：
#     开头的内容清单加条目；A2 的完整偏离记录加第 283–287 行的译文（manuscript/_supp_parts/en/deviations_en.md）
#     A7 加各次运行的记录；新增 A8（U31F 全文与 U30、U32、U33 的位置）、A9（AI 使用核查的英译）、A10（许可原文）、A11（作者事后复核表的位置，待作者填写）
#   运行：Rscript --vanilla R/U25f_supplement.R（先运行 R/U25f_s11_parts.R 与 R/U25f_reports_en.R）
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
MS <- "manuscript"; PP <- file.path(MS, "_supp_parts"); EN <- file.path(PP, "en")
S5 <- rd(file.path(MS, "supplement_v5.md")); A5 <- rd(file.path(MS, "online_archive_v5.md"))
stopifnot(unname(tools::md5sum(file.path(MS, "supplement_v5.md"))) == "190f1cc7dc3d77d70da49a774861a7cb", unname(tools::md5sum(file.path(MS, "online_archive_v5.md"))) == "83179cfd983fdabee357fdd48e1acbee")
one <- function(x, pred) { i <- which(pred); stopifnot(length(i) == 1); i }
ins_after <- function(x, i, new) c(x[seq_len(i)], new, x[-seq_len(i)])
git <- function(...) system2("git", c(...), stdout = TRUE)
# ---------- 补充材料 ----------
S <- S5
# S2.2 标签表
NEW <- c(`ms-draft-v5-pre` = "Manuscript draft v5 (content to be completed by the authors not yet filled in)",
         `u30-plan-r1` = "Decomposition of the aggregation effect (U30): plan before running", `u31f-plan-r1` = "Exploratory scenario on an unverified description of the BP-03 exclusions (U31F): plan before running",
         `u32-plan-r1` = "Unadjusted estimates and length of stay (U32): plan before running", `u31f-r1` = "Exploratory scenario U31F: results (Supplementary File 2)",
         `u30-r1` = "Decomposition of the aggregation effect: results (S11.3)", `u32-r1` = "Unadjusted estimates and length of stay: results (S10.6, Table 1)",
         `u32-reproduce-r1` = "One-command re-run package for the authors, with a dry run", `u32-release-r1` = "Source of the draft public code package",
         `u33-plan-r1` = "Compatibility with the 2020 public version of BP-03 (U33): plan before running", `u33-r1` = "Compatibility with the 2020 public version of BP-03: results (S11.4)")
tg <- do.call(rbind, lapply(names(NEW), function(t) { z <- strsplit(git("log", "-1", "--format=%h|%ci", paste0(t, "^{commit}")), "|", fixed = TRUE)[[1]]; data.frame(tag = t, commit = z[1], time = z[2], stringsAsFactors = FALSE) }))
tg <- tg[order(tg$time), ]
rows_tag <- sprintf("| `%s` | %s | %s | %s |", tg$tag, tg$commit, substr(tg$time, 1, 10), NEW[tg$tag])
S <- ins_after(S, one(S, startsWith(S, "| `u29d-r1` | fda48ba | 2026-10-24 |")), rows_tag)
# S2.5 AI 说明
AUD <- rd(file.path("output_safe", "U31_ai_use_audit.md")); h4 <- one(AUD, startsWith(AUD, "## 4. ")); stmt <- AUD[(h4 + 1):length(AUD)]; stmt <- stmt[nzchar(stmt)]; stopifnot(length(stmt) == 1, startsWith(stmt, "Analysis code was written"))
OLD_AI <- "Code was written and run with Claude (Anthropic) through Claude Code on the author's computer. To comply with the data use agreement, the tool was configured not to read row-level patient records; only aggregate outputs were inspected and shared."
i_ai <- one(S, S == OLD_AI)
S[i_ai] <- paste(stmt, "The authors' post hoc review of the decisions proposed by the AI tool is recorded in Supplementary File 2.")
# S2.7 偏离摘要
DEV7 <- c(
  "- U31F (post hoc, plan committed before running): module M was recomputed under an unverified description of the BP-03 exclusions found as a search-engine excerpt (ASA 5–6 and organ procurement; baseline MAP below 60 mmHg). The scenario is exploratory and is reported only in Supplementary File 2.",
  "- U30 (post hoc, plan committed before running): the effect of five-minute median aggregation was decomposed by case, minute and cause, using exposure data only (Supplementary Material S11.3).",
  "- U32 (post hoc, plan committed before running, after a STROBE self-check): unadjusted estimates (Supplementary Material S10.6) and postoperative length of stay (Table 1) were added.",
  "- Protocol §2 gives the VitalDB source as PhysioNet version 1.0.0. The clinical tables came from PhysioNet version 1.0.0, but the blood-pressure tracks were downloaded through the VitalDB Web API, as in plans v1.1 and v2.0; whether they are identical to the PhysioNet tracks was not checked.",
  "- U33 (post hoc, plan committed before running): module M was recomputed under the baseline exclusion and artefact rule of the 2020 public version of BP-03 (Supplementary Material S11.4).")
S <- ins_after(S, one(S, startsWith(S, "- U29d (post hoc, plan committed before running)")), DEV7)
# S7 数据来源
ROW7 <- "| Data source: VitalDB blood-pressure tracks | — | — | Clinical tables from PhysioNet version 1.0.0; blood-pressure tracks (ART_MBP, NIBP_MBP) downloaded through the VitalDB Web API (api.vitaldb.net), as in plans v1.1 and v2.0; not checked against the tracks of the PhysioNet version. (Source: `deviations.md` line 286) |"
S <- ins_after(S, one(S, startsWith(S, "| Data source | MOVER, Epic")), ROW7)
# S10.6、S11.3、S11.4
P106 <- rd(file.path(PP, "U32_S10_unadjusted_exact.md")); stopifnot(startsWith(P106[1], "### S10.6 "))
P113 <- rd(file.path(PP, "U25f_S11_3.md")); P114 <- rd(file.path(PP, "U25f_S11_4.md"))
i11 <- one(S, S == "## S11. Published-specification recomputation: full results"); S <- c(S[seq_len(i11 - 1)], P106, "", S[i11:length(S)])
i12 <- one(S, S == "## S12. Reclassification and outcome: full results"); S <- c(S[seq_len(i12 - 1)], P113, P114, S[i12:length(S)])
# 核对：v5 的每一行（除 S2.5 被替换的一句）按原顺序出现在 v6 中
keep5 <- S5[-which(S5 == OLD_AI)]; pos <- match(keep5, S); stopifnot(!anyNA(pos))
j <- 0L; for (l in keep5) { k <- which(S == l); k <- k[k > j]; stopifnot(length(k) >= 1); j <- k[1] }
writeLines(S, file.path(MS, "supplement_v6.md"), useBytes = TRUE)
# ---------- 在线档案 ----------
A <- A5
A <- ins_after(A, one(A, A == "- a summary of the run and retry records."), c(
  "- added for draft v6: the deviation-log entries written after draft v5; the exploratory scenario U31F, reported only here; pointers to the post hoc analyses U30, U32 and U33, which are reproduced verbatim in Supplementary File 1; the fact check of AI use; the check of public material for VitalDB case-level information; the licence texts as read on 24 October 2026; and the place of the authors' review of decisions proposed by the AI tool."))
A <- ins_after(A, one(A, startsWith(A, "Sections written as a record of their time are marked")), c("", "Sections A8–A11, added for draft v6 (25 October 2026), use the numbering of Supplementary File 1 of draft v6."))
DV <- rd(file.path(EN, "deviations_en.md")); nr <- DV[283:287]; stopifnot(all(startsWith(nr, "| 2026-10-24 | ")))
A <- ins_after(A, one(A, startsWith(A, "*Entries added after draft v4 (3) are appended at the end of the last table")), c("", "*Entries added after draft v5 (5) are appended after them; the log then has 240 dated entries.*"))
last_dev <- max(which(startsWith(A, "| 2026-10-24 | [U25e (U32 item 1, Claude's decisions on the U25e pending items)"))); stopifnot(startsWith(A[last_dev + 1], "")); A <- ins_after(A, last_dev, nr)
stopifnot(sum(grepl("^[|] 20[0-9]{2}-[0-9]{2}-[0-9]{2} [|]", A)) == 240)
# A7 运行记录
A7 <- c("- **Decomposition of the aggregation effect (U30):** run once in each of two independent processes, with byte-identical output; run 1 needed three attempts after environment errors and run 2 two; completed populations were carried over through saved partial results.",
  "- **Exploratory scenario U31F:** run once in each of two independent processes per cohort, with all 54 output files byte-identical; several attempts ended with locked-binding errors and were rerun as they stood, completed variants being carried over.",
  "- **Unadjusted estimates and length of stay (U32):** run once in each of two independent processes, with byte-identical outputs; attempt 1 of run 2 was an environment error while loading packages.",
  "- **Compatibility with the 2020 public version (U33):** run once in each of two independent processes per cohort, with all 49 output files byte-identical; attempt 1 of the confirmation cohort in run 1 was an environment error.",
  "- **One-command re-run package (dry run by Claude Code, 24 October 2026):** a clone from the git bundle reran the registered analyses and the post hoc analyses U29d, U30, U31F and U32; all 139 result files were byte-identical to the original runs. Two earlier attempts failed because of the package environment and a script encoding, and were corrected before the successful run.")
A <- c(A, A7)
demote <- function(x) { x <- x[!grepl("^# ", x)]; while (length(x) && !nzchar(x[1])) x <- x[-1]; sub("^## ", "#### ", x) }   # 报告的一级标题由档案的节标题代替，二级标题降为四级
AUD_EN <- demote(rd(file.path(EN, "U31_ai_use_audit_en.md"))); REV_EN <- demote(rd(file.path(EN, "U33_vitaldb_caseid_scan_review_en.md")))
F31 <- rd(file.path(PP, "U31F_results_exact.md")); LIC <- rd(file.path("protocol", "external", "licence_texts_20261024.txt"))
NOTE31 <- "Exploratory scenario based on an unverified description of the BP-03 exclusions (a search-engine excerpt of a login-only document). It does not support any conclusion about the official specification; see Supplementary Material S11.4 for the check against the 2020 public version."
A <- c(A, "",
  "## A8. Post hoc analyses after draft v5 (U30, U31F, U32 and U33)", "",
  "- U30, decomposition of the aggregation effect: reproduced verbatim in Supplementary Material S11.3 (tags u30-plan-r1 and u30-r1).",
  "- U32, unadjusted estimates and postoperative length of stay: reproduced verbatim in Supplementary Material S10.6 and in Table 1 (tags u32-plan-r1 and u32-r1).",
  "- U33, compatibility with the 2020 public version of BP-03: reproduced verbatim in Supplementary Material S11.4 (tags u33-plan-r1 and u33-r1). Its section on the source of the VitalDB tracks is the deviation-log entry of 24 October 2026 (line 286), and its check of public material is A8.2.", "",
  "### A8.1 Exploratory scenario U31F (post hoc; tags u31f-plan-r1 and u31f-r1)", "",
  paste0("*", NOTE31, "*"), "", F31, "",
  "### A8.2 Check of public material for VitalDB case-level information (U33, section 4)", "",
  REV_EN, "",
  "## A9. Fact check of AI use (part two of U31)", "",
  "*Translated line by line from the internal report (output_safe/U31_ai_use_audit.md); the numbers of every line were checked against the original. The user name in the paths of the session records is replaced by <user>.*", "",
  AUD_EN, "",
  "## A10. Licence texts as read on 24 October 2026", "",
  "*Text of the data agreement on the MOVER download page and of the Data Use Agreement on the VitalDB dataset page, read by Claude Science on 24 October 2026 and stored by Claude in the repository (protocol/external/licence_texts_20261024.txt; MD5 07cf78a54cab2145cba454bebdaa6872). Reproduced verbatim.*", "",
  unlist(lapply(LIC, function(l) if (nzchar(l)) c(paste0("> ", l), "") else NULL)),
  "## A11. Authors' post hoc review of decisions proposed by the AI tool", "",
  "[AUTHOR: the authors' review of the decisions made or proposed by the AI tool (review date, reviewer, conclusion, reason, and whether the related results had been seen; dated as actually reviewed, not backdated) is to be completed in the review table of the repository and inserted here in English.]")
keepA <- A5; j <- 0L; for (l in keepA) { k <- which(A == l); k <- k[k > j]; stopifnot(length(k) >= 1); j <- k[1] }   # v5 的每一行按原顺序保留
writeLines(A, file.path(MS, "online_archive_v6.md"), useBytes = TRUE)
cat(sprintf("supplement_v6.md %d lines (v5 %d); online_archive_v6.md %d lines (v5 %d); new tags %d; deviation entries 240\n", length(S), length(S5), length(A), length(A5), nrow(tg)))
