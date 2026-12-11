# ============================================================
# U25g 第 2、3 项：补充材料 v7 与在线档案 v7 → manuscript/supplement_v7.md、manuscript/online_archive_v7.md
#   以 v6（MD5 断言）为底，只按指令第 2、3 节修改与增加；v6 中没有被指定修改的行逐字保留（脚本核对：按原顺序出现在 v7 中）
#   补充材料：
#     第 3 行的版本与日期；S1 改用 R/U25g_checklists.R 的输出（STROBE、RECORD 的文献编号由 r11 的参考文献表读出）；
#     S2.2 加 u34-plan-r1、u34-r1、u35-plan-r1、u35-r1 与本次的 ms-draft-v7-pre；S2.5 末尾补半句（指向在线档案 A9 的局限）；
#     S2.7 中 VitalDB 一条改为一句，并加 U34、U35 各一句；S3.4 的 Lipsitch 改为完整著录；S7 的 MOVER 数据来源格加一句；
#     S11.1 第 6 项的表后补总括句（由表重新计数，与 74、10 相符才写）；S11.4 的文献编号按 v7，表 S11.4a 的 U31F 计数后补出处、加「Attribution」一行；
#     新增 S11.5（U34 精确数版全文）、S11.6（U35 精确数版全文与表注）、S11.7（Box S1，取自 r11，无中文）；
#     内部路径：文件在公开代码包中的写成「public code repository: <path>」，不在的删去路径（逐处列在下面）；图片引用（![](…)）与代码块不改
#   在线档案：开头清单与编号说明各加一句；A2 加 deviations 第 288、289 行的英译（manuscript/_supp_parts/en/deviations_en.md）；
#     A8 加两条指引与 A8.3–A8.7 完整报告（manuscript/_supp_parts/en/U25g_A8_reports_en.md）；A11 不改
#   运行：Rscript --vanilla R/U25g_supplement.R（先运行 R/U25g_checklists.R）
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
MS <- "manuscript"; PP <- file.path(MS, "_supp_parts"); EN <- file.path(PP, "en")
S6 <- rd(file.path(MS, "supplement_v6.md")); A6 <- rd(file.path(MS, "online_archive_v6.md"))
stopifnot(unname(tools::md5sum(file.path(MS, "supplement_v6.md"))) == "b1b3204836a5b1f5f90278537e5427a9", unname(tools::md5sum(file.path(MS, "online_archive_v6.md"))) == "d3637329b6b8cb29f8fe7f888c0bef31")
R11F <- file.path(MS, "v4_input", "manuscript_v4_draft_r11.md"); stopifnot(unname(tools::md5sum(R11F)) == "f27ba519afee8d380de983d54e468b4c"); R11 <- rd(R11F)
one <- function(x, pred) { i <- which(pred); stopifnot(length(i) == 1); i }
ins_after <- function(x, i, new) c(x[seq_len(i)], new, x[-seq_len(i)])
sub1 <- function(x, old, new) { i <- grep(old, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", old); x[i] <- sub(old, new, x[i], fixed = TRUE); x }
git <- function(...) system2("git", c(...), stdout = TRUE)
refno <- function(pat) { l <- R11[grepl("^[0-9]+\\. ", R11) & grepl(pat, R11, fixed = TRUE)]; stopifnot(length(l) == 1); as.integer(sub("^([0-9]+)\\. .*$", "\\1", l)) }
HAN <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
S <- S6; MOD <- character()                                                          # MOD：被指定修改的 v6 原行（核对时排除）
chg <- function(old, new) { i <- grep(old, S, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", old); MOD <<- c(MOD, S[i]); S[i] <<- sub(old, new, S[i], fixed = TRUE) }
# ---------- 1. 第 3 行 ----------
chg("Supplementary File 1, draft v5 (U25e, 24 October 2026).", "Supplementary File 1, draft v7 (U25g, 25 October 2026).")
# ---------- 2. S1（R/U25g_checklists.R 的输出替换整段与表） ----------
P1 <- rd(file.path(PP, "U25g_S1_checklist.md")); P1o <- rd(file.path(PP, "U25e_S1_checklist.md"))
i1 <- one(S, startsWith(S, "This section gives the locations of the completed STROBE checklist")); i2 <- one(S, S == "## S2. Study history, registration and integrity")
old_blk <- S[i1:(i2 - 1)]; stopifnot(identical(old_blk[seq_along(P1o)], P1o), all(!nzchar(old_blk[-seq_along(P1o)])), length(P1) == length(P1o))
MOD <- c(MOD, setdiff(P1o, P1)); S <- c(S[seq_len(i1 - 1)], P1, old_blk[-seq_along(P1o)], S[i2:length(S)])
# ---------- 3. S2.2 tag ----------
NEW <- c(`u34-plan-r1` = "Minutes needed to change indeterminate classifications, and intervals between readings (U34): plan before running",
         `u34-r1` = "Minutes needed to change indeterminate classifications, and intervals between readings: results (S11.5)",
         `u35-plan-r1` = "Database-wide pass rates by implementation (U35): plan before running", `u35-r1` = "Database-wide pass rates by implementation: results (S11.6)")
tg <- do.call(rbind, lapply(names(NEW), function(t) { z <- strsplit(git("log", "-1", "--format=%h|%ci", paste0(t, "^{commit}")), "|", fixed = TRUE)[[1]]; data.frame(tag = t, commit = z[1], time = z[2], stringsAsFactors = FALSE) }))
tg <- tg[order(tg$time), ]
rows_tag <- c(sprintf("| `%s` | %s | %s | %s |", tg$tag, tg$commit, substr(tg$time, 1, 10), NEW[tg$tag]),
              "| `ms-draft-v7-pre` | this draft | 2026-10-25 | Manuscript draft v7 (content to be completed by the authors not yet filled in) |")
S <- ins_after(S, one(S, startsWith(S, "| `u33-r1` | aa9fef1 | 2026-10-24 |")), rows_tag)
# ---------- 4. S2.5 末尾补半句（在线档案 A9 的局限） ----------
chg("The authors' post hoc review of the decisions proposed by the AI tool is recorded in Supplementary File 2.",
    "The authors' post hoc review of the decisions proposed by the AI tool is recorded in Supplementary File 2, as are the limits of the identifier search (A9: identifiers stored as numbers could not be found, and deleted sessions and records on other computers were not covered).")
# ---------- 5. S2.7 ----------
chg("- Protocol §2 gives the VitalDB source as PhysioNet version 1.0.0. The clinical tables came from PhysioNet version 1.0.0, but the blood-pressure tracks were downloaded through the VitalDB Web API, as in plans v1.1 and v2.0; whether they are identical to the PhysioNet tracks was not checked.",
    "- Protocol §2 gives the VitalDB source as PhysioNet version 1.0.0, but only the clinical tables came from PhysioNet; the blood-pressure tracks were downloaded through the VitalDB Web API, as in plans v1.1 and v2.0, and were not checked against the PhysioNet tracks.")
DEV7 <- c("- U34 (post hoc, plan committed before running): for indeterminate cases, the minutes of hypotension in the uncovered time that would change the classification, and the relation of indeterminate classification to the intervals between readings and to MPOG's gap measure BP-02, were described from exposure data only (Supplementary Material S11.5).",
          "- U35 (post hoc, plan committed before running): BP-03 pass rates under six implementations were computed from exposure data in all eligible adult anaesthetics in MOVER and in VitalDB cases with an arterial channel (Supplementary Material S11.6).")
S <- ins_after(S, one(S, startsWith(S, "- U33 (post hoc, plan committed before running): module M was recomputed under the baseline exclusion")), DEV7)
# ---------- 6. S3.4 Lipsitch（DOI 由 R/U25g_ref_check.R 用 Crossref 只读核对） ----------
chg("(Lipsitch et al., reference 31 of the main text)",
    "(Lipsitch M, Tchetgen Tchetgen E, Cohen T. Negative controls: a tool for detecting confounding and bias in observational studies. Epidemiology. 2010;21(3):383-8. doi:10.1097/EDE.0b013e3181d61eeb)")
# ---------- 7. S7 ----------
chg("dates shifted per patient. (Source: protocol v3.0 §2) | As in the confirmation cohort. |",
    "dates shifted per patient. (Source: protocol v3.0 §2) The MOVER data descriptor and website do not state whether intraoperative flowsheet pressures were reviewed or edited before storage. | As in the confirmation cohort. |")
# ---------- 8. S11.1 第 6 项：由表重新计数 ----------
h6 <- one(S, startsWith(S, "##### Item 6: the databases side by side")); t0 <- h6 + which(startsWith(S[(h6 + 1):length(S)], "| Item | Comparison | Subset | Same direction, R0 and VitalDB |"))[1]
t1 <- t0 + 1; while (startsWith(S[t1 + 1], "|")) t1 <- t1 + 1
T6 <- do.call(rbind, lapply(strsplit(S[(t0 + 2):t1], "|", fixed = TRUE), function(z) trimws(z[5:6]))); stopifnot(all(T6 %in% c("Yes", "No")))
n_cmp <- length(T6); n_diff <- sum(T6 == "No"); SUM6 <- n_cmp == 74 && n_diff == 10
if (SUM6) S <- ins_after(S, t1, c("", "Of the 74 cross-database comparisons, 10 differed in direction."))
# ---------- 9. S11.4 ----------
nPub <- refno("Standardized Data File, Appendix 2: measure specifications, version 2020")
chg("Source: reference 19 of the main text, the most recent public specification", sprintf("Source: reference %d of the main text, the most recent public specification", nPub))
chg("All three cohorts are adults (count 0 in U31F)", "All three cohorts are adults (count 0 in U31F; Supplementary File 2, A8.1)")
chg("Not excluded; count 0 in U31F |", "Not excluded; count 0 in U31F (Supplementary File 2, A8.1) |")
chg("count 0 by name rules in U31F |", "count 0 by name rules in U31F (Supplementary File 2, A8.1) |")
PDFT <- pdftools::pdf_text(file.path("protocol", "external", "MPOG_SDF_MeasureAppendix2020.pdf"))   # 原文核对：BP-03 一节（PDF 第 16 页，文档页码 14）
QRP <- "All providers for a given case whose individual cumulative MAP < 65mmHG exceeds the 15-minute timeframe."
p16 <- gsub("[[:space:]]+", " ", PDFT[16]); stopifnot(grepl(paste("Responsible Provider", QRP), p16, fixed = TRUE), grepl("Last Updated: 09/20/2021", p16, fixed = TRUE), grepl(" 14 ", p16, fixed = TRUE))
S <- ins_after(S, one(S, startsWith(S, "| Window end | Patient out of room, else data-capture end, else anaesthesia end |")),
  sprintf("| Attribution | \"Responsible Provider: %s\" (document page 14) | Minutes counted per case (this study) | Different unit: case-level results, not per-clinician attribution |", QRP))
# ---------- 10. S11.5–S11.7 ----------
U34 <- rd(file.path(PP, "U34_results_exact.md")); U35 <- rd(file.path(PP, "U35_results_exact.md"))
stopifnot(startsWith(U34[1], "**Minutes needed to change the classification of indeterminate cases"), startsWith(U35[1], "**Database-wide BP-03 pass rates by implementation (U35"), !any(grepl("<11", c(U34, U35), fixed = TRUE)))
b0 <- one(R11, startsWith(R11, "**Box S1.** Before comparing a 15-minute hypotension indicator")); b1 <- b0 + 2; while (grepl("^[0-9]+\\. ", R11[b1 + 1])) b1 <- b1 + 1
BOX <- R11[b0:b1]; BOX <- BOX[!grepl(HAN, BOX)]; stopifnot(length(BOX) == 8, sum(grepl("^[0-9]+\\. ", BOX)) == 6)
N35 <- "*VitalDB sample restricted to cases with an arterial channel; the difference between MOVER and VitalDB is not a quality comparison; these case-level computations are not official clinician or institutional scores, rankings or payments.*"
P115 <- c("### S11.5 Minutes needed to change indeterminate classifications, and intervals between readings (post hoc)", "",
          "Post hoc and descriptive, using exposure data only (plan protocol/U34_plan.md, committed before running; tags u34-plan-r1 and u34-r1; two independent runs byte-identical). The registered results (S11.1) are unchanged.", "", U34, "")
P116 <- c("### S11.6 Database-wide pass rates by implementation (post hoc)", "",
          "Post hoc and descriptive, using exposure data only (plan protocol/U35_plan.md, committed before running; tags u35-plan-r1 and u35-r1; two independent runs byte-identical). The registered results (S11.1) are unchanged.", "", U35, "", N35, "")
P117 <- c("### S11.7 Checklist before comparing the indicator across sites or record systems", "", BOX, "")
i12 <- one(S, S == "## S12. Reclassification and outcome: full results"); S <- c(S[seq_len(i12 - 1)], P115, P116, P117, S[i12:length(S)])
# ---------- 11. 不在公开代码包中的路径：逐处删去 ----------
chg("See `TableS_selection.md`. The comparison is at the surgery level", "The comparison is at the surgery level")
chg("The file `S_spec_details.csv` (576 rows; aggregate values only) lists", "The specification-details file (576 rows; aggregate values only) lists")
chg("The post hoc spline extension (216 specifications) is in `R9_extension_spline.csv`.", "The post hoc spline extension (216 specifications) is in a separate file of the same form.")
chg("(Source: `deviations.md` line 286)", "(Source: deviation log, Supplementary File 2)")
local({ old <- "; `manuscript/_supp_parts/U25d_vdb_secondary_n_exact.md`)"; i <- grep(old, S, fixed = TRUE); stopifnot(length(i) == 2)   # S7 的两行各一处
  MOD <<- c(MOD, S[i]); S[i] <<- sub(old, ")", S[i], fixed = TRUE) })
chg("English summary of `output_safe/U27_power_v2_r2.md` (U27 r2,", "English summary of the internal report of the power simulation (U27 r2,")
chg("(\"cases with records not on whole minutes\" in `M_<population>_meta.csv`)", "(\"cases with records not on whole minutes\" in the summary table of the registered run)")
chg(" (output_safe/U29_results.md, section 3).", ".")
local({ i <- grep("plan protocol/", S, fixed = TRUE); stopifnot(length(i) >= 8)   # 「plan protocol/…」→「plan, protocol/…」，再由下一步加「public code repository: 」
  MOD <<- c(MOD, S[i]); S[i] <<- gsub("plan protocol/", "plan, protocol/", S[i], fixed = TRUE) })
# ---------- 12. 在公开代码包中的路径：「public code repository: <path>」 ----------
gl <- git("ls-files")
KEEP <- "^[^/]+[.](R|ps1|sh)$|^R/[^/]+[.](R|ps1|sh)$|^tests/[^/]+[.]R$|^reproduce/[^/]+$|^(renv[.]lock|renv_v4[.]lock|[.]Rprofile|[.]renvignore|[.]gitignore)$|^renv/(activate[.]R|settings[.]json|[.]gitignore)$|^protocol_frozen_v1[.]md$|^protocol/|^manuscript/tables_v4/Table1[.]md$|^manuscript/flow_counts[.]md$|^manuscript/figures_v4/figure_sources[.]md$|^output_safe/V2_moduleE_results_E3[.]csv$|^output_safe/U9_tables/V2_moduleF_[^/]+[.]csv$|^output_safe/C0b_exposure_r3[.]md$|^output_safe/vitaldb_flow_primary[.]csv$"
DROP <- "^protocol/U10_protocol_v2_draft|^protocol/U28_instruction[.]md$|^protocol/external/[^/]+[.](pdf|txt)$|^R/U25c_env_diag_addendum[.]R$|^R/U25c_release_draft[.]R$|^R/U25c_release_scan[.]R$|^R/U25d_release_draft[.]R$|^R/U29_attempts[.]R$"   # 后五个：扫描中含用户目录、不放入的文件（U25f_release_scan.md 第 4 节）
REL <- gl[grepl(KEEP, gl) & !grepl(DROP, gl)]
PATHLIKE <- "^(?:(?:R|protocol|tests|reproduce|output_safe|manuscript|derived_local|vitaldb_local)/[^ ]+|[A-Za-z0-9][A-Za-z0-9_.-]*[.](?:R|ps1|sh|csv|md|txt|rds|parquet|zip|json|lock|pdf|docx))$"
base_of <- function(c) sub("(:[0-9][0-9,–-]*)$", "", c)
fence <- cumsum(grepl("^```", S)) %% 2 == 1
NOTREL <- character()
for (i in which(!fence & !grepl("^!\\[", S))) {
  l <- S[i]
  bt <- gregexpr("`[^`]+`", l)[[1]]; bp <- if (bt[1] > 0) data.frame(st = as.integer(bt), en = as.integer(bt) + attr(bt, "match.length") - 1L) else data.frame(st = integer(), en = integer())
  bp$p <- if (nrow(bp)) base_of(substring(l, bp$st + 1, bp$en - 1)) else character()
  mask <- l; for (k in seq_len(nrow(bp))) substr(mask, bp$st[k], bp$en[k]) <- strrep("x", bp$en[k] - bp$st[k] + 1)
  br <- gregexpr("(?<![A-Za-z0-9_./-])(?:(?:R|protocol|tests|reproduce|output_safe|manuscript|derived_local)/[A-Za-z0-9_./-]*[A-Za-z0-9_]|[A-Za-z0-9][A-Za-z0-9_.-]*[.](?:R|ps1|sh))(?![A-Za-z0-9_])", mask, perl = TRUE)[[1]]
  bb <- if (br[1] > 0) data.frame(st = as.integer(br), en = as.integer(br) + attr(br, "match.length") - 1L) else data.frame(st = integer(), en = integer())
  bb$p <- if (nrow(bb)) substring(l, bb$st, bb$en) else character()
  P <- rbind(bp, bb); P <- P[grepl(PATHLIKE, P$p, perl = TRUE), , drop = FALSE]; if (!nrow(P)) next
  P <- P[order(P$st), , drop = FALSE]; P$rel <- P$p %in% REL
  NOTREL <- c(NOTREL, sprintf("%d: %s", i, P$p[!P$rel]))
  P$head <- P$rel
  for (k in seq_len(nrow(P))[-1]) if (P$rel[k] && P$rel[k - 1] && grepl("^(:[0-9][0-9,–-]*)?`?( line [0-9]+| lines [0-9–-]+)?(; |, | and )`?$", substring(l, P$en[k - 1] + 1, P$st[k] - 1))) P$head[k] <- FALSE
  for (k in rev(which(P$head))) l <- paste0(substr(l, 1, P$st[k] - 1), "public code repository: ", substr(l, P$st[k], nchar(l)))
  if (!identical(l, S[i])) { MOD <- c(MOD, S[i]); S[i] <- l }
}
if (length(NOTREL)) stop("仍有不在公开代码包中的路径：", paste(NOTREL, collapse = "；"))
# ---------- 核对 ----------
keep6 <- S6[!S6 %in% MOD]; j <- 0L; for (l in keep6) { k <- which(S == l); k <- k[k > j]; stopifnot(length(k) >= 1); j <- k[1] }   # 未被指定修改的 v6 行按原顺序保留
stopifnot(!any(grepl(HAN, S)), !any(grepl("draft v5 (U25e", S, fixed = TRUE)), !any(grepl("reference 31 of the main text", S, fixed = TRUE)))
stopifnot(sum(grepl("^## S[0-9]+[.] ", S)) == 12, all(c("### S11.5", "### S11.6", "### S11.7") %in% substr(S, 1, 9)))
writeLines(S, file.path(MS, "supplement_v7.md"), useBytes = TRUE)
# ---------- 在线档案 ----------
A <- A6
A <- ins_after(A, one(A, startsWith(A, "- added for draft v6: the deviation-log entries written after draft v5;")),
  "- added for draft v7: the deviation-log entries written after draft v6, and the full reports of the post hoc analyses U30, U32, U33, U34 and U35 (plan, implementation checks, comparison of the two runs, deviations and related items of the decision log).")
A <- ins_after(A, one(A, A == "Sections A8–A11, added for draft v6 (25 October 2026), use the numbering of Supplementary File 1 of draft v6."),
  c("", "Sections A8.3–A8.7, added for draft v7 (25 October 2026), use the numbering of Supplementary File 1 of draft v7."))
DV <- rd(file.path(EN, "deviations_en.md")); nr <- DV[288:289]; stopifnot(length(DV) == 289, all(startsWith(nr, "| 2026-10-25 | ")), !any(grepl(HAN, nr)))
A <- ins_after(A, one(A, startsWith(A, "*Entries added after draft v5 (5) are appended after them")), c("", "*Entries added after draft v6 (2) are appended after them; the log then has 242 dated entries.*"))
last_dev <- one(A, startsWith(A, "| 2026-10-24 | [U33: module M items 1, 2 and 4 recomputed under the rules of the most recent public version")); A <- ins_after(A, last_dev, nr)
stopifnot(sum(grepl("^[|] 20[0-9]{2}-[0-9]{2}-[0-9]{2} [|]", A)) == 242)
A <- ins_after(A, one(A, startsWith(A, "- U33, compatibility with the 2020 public version of BP-03: reproduced verbatim in Supplementary Material S11.4")), c(
  "- U34, minutes needed to change indeterminate classifications and intervals between readings: reproduced verbatim in Supplementary Material S11.5 (tags u34-plan-r1 and u34-r1).",
  "- U35, database-wide pass rates by implementation: reproduced verbatim in Supplementary Material S11.6 (tags u35-plan-r1 and u35-r1).",
  "- Full reports of U30, U32, U33, U34 and U35 (plan, implementation checks, comparison of the two runs, deviations and the items of the decision log that concern the results): A8.3–A8.7; tables reproduced verbatim in Supplementary File 1 are not repeated."))
RPT <- rd(file.path(EN, "U25g_A8_reports_en.md")); stopifnot(startsWith(RPT[1], "### A8.3 "), !any(grepl(HAN, RPT)))
i9 <- one(A, A == "## A9. Fact check of AI use (part two of U31)"); A <- c(A[seq_len(i9 - 1)], RPT, "", A[i9:length(A)])
j <- 0L; for (l in A6) { k <- which(A == l); k <- k[k > j]; stopifnot(length(k) >= 1); j <- k[1] }   # v6 的每一行按原顺序保留
stopifnot(!any(grepl(HAN, A)), sum(grepl("^### A8[.][0-9] ", A)) == 7)
writeLines(A, file.path(MS, "online_archive_v7.md"), useBytes = TRUE)
cat(sprintf("supplement_v7.md %d lines (v6 %d; v6 lines modified %d); online_archive_v7.md %d lines (v6 %d); S11.1 recount %d comparisons, %d different -> sentence %s; new tags %d; references: STROBE/RECORD from checklist, BP-03 2020 = %d\n",
            length(S), length(S6), length(unique(MOD)), length(A), length(A6), n_cmp, n_diff, if (SUM6) "written" else "NOT written", nrow(tg), nPub))
