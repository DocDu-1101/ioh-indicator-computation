# ============================================================
# U57（夜间任务 11-04 补充 01 的 J9）：公开代码包 r5（只在本机生成，不上传、不建远程仓库、不推送）→ C:/mover/release/public_release_r5/；扫描报告 → output_safe/U57_release_scan.md
#   读入 R/U45_release_draft.R（不改；它包装 R/U38c_release_draft.R → U37 → U36 → U25h → U25g → U25f → U32 → U29d → U25d），只换：
#   1. tag u45-release-r4 → u57-release-r5（含 r4 之后新增的 U46–U51 稿件组装与核对脚本、清单生成器 R/U51_checklists.R 与 U50、U57 的脚本；选取规则同 r4）；
#   2. 草稿目录 public_release_r4 → public_release_r5（r4 的目录不动）；报告名 U45_release_scan.md、U45_release_post.md → U57_*；
#   3. README 在 U42–U44 一节之后再加一节「Manuscript assembly, checks and source map (draft v11b)」：稿件组装与核对的脚本，以及正文每张表、每张图与摘要主要数字的来源
#      （脚本与结果文件；不写任何结果数字）；需要在草稿中出现的文件另加 U46–U51 与 U57 的脚本
#   扫描规则同 r4（R/U25c_release_scan.R；标识符取值来自 MOVER patient_information 的 LOG_ID 与 MRN，只在内存中比对；不用 EPIC_MRN_PAT_ID.csv）。不读取、不输出任何逐行数据
#   运行：Rscript R/U57_release_draft.R u57-release-r5（在打 tag 之后）
# ============================================================
z <- readLines("R/U45_release_draft.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(z, "#")
SW <- c("public_release_r4" = "public_release_r5", "u45-release-r4" = "u57-release-r5", "U45_release_scan.md" = "U57_release_scan.md", "U45_release_post.md" = "U57_release_post.md",
  "U45：公开代码包 r4 的扫描" = "U57：公开代码包 r5 的扫描", "U45：公开代码包 r4 生成之后的核对" = "U57：公开代码包 r5 生成之后的核对",
  "脚本 `R/U45_release_draft.R`（包装 `R/U38c_release_draft.R`、" = "脚本 `R/U57_release_draft.R`（包装 `R/U45_release_draft.R`、`R/U38c_release_draft.R`、",
  "脚本 `R/U45_release_draft.R`（tag `%s`）" = "脚本 `R/U57_release_draft.R`（包装 `R/U45_release_draft.R`；tag `%s`）",
  "rd <- append(rd, U4X, after = kr - 1);" = "rd <- append(rd, U4X, after = kr - 1); rd <- append(rd, U5X, after = which(rd == \"## Registrations\") - 1);",
  '"protocol/U44_presentation_commitment.md")' = '"protocol/U44_presentation_commitment.md", U5NEED)',
  'cat(sprintf("U45 release r4:' = 'cat(sprintf("U57 release r5:')
for (s in names(SW)) { n <- sum(lengths(regmatches(z[code], gregexpr(s, z[code], fixed = TRUE)))); if (n < 1) stop("找不到：", s); z[code] <- gsub(s, SW[[s]], z[code], fixed = TRUE) }
stopifnot(!any(grepl("public_release_r4|u45-release-r4", z[code])))
U5NEED <- system2("git", c("-c", "core.quotepath=off", "ls-tree", "-r", "--name-only", "u57-release-r5"), stdout = TRUE)
U5NEED <- U5NEED[grepl("^R/U(4[6-9]|5[0-1])b?_[^/]+[.](R|ps1)$|^R/U57_[^/]+[.]R$", U5NEED)]
U5X <- c("## Manuscript assembly, checks and source map (draft v11b)", "",
  "The manuscript drafts were assembled and checked by scripts; the wording itself was written separately (see the deviation log). This section lists where each table and figure of the main text and the main numbers of the abstract come from. Result files under `derived_local/` are not in this package (they are produced from row-level data); the scripts that produce them are.", "",
  "| Item of the main text | Produced by | Result files read |", "|---|---|---|",
  "| Table 1 | `R/U25b_table1.R`, then formatting and wording only through `R/U25c_table1.R`, `R/U25d_table1.R`, `R/U25e_table1.R`, `R/U25f_table1.R`, `R/U36_table1.R` and `R/U38_table1.R` | Local analysis datasets of the three cohorts |",
  "| Table 2 | Module M: `R/U28_lib_m.R` and `R/U28_m.R`, run by `R/U29_real.sh` (tag `v3-real-r1`); the five-minute median side rerun after the U42 correction (`R/U42_rerun.sh`) | `M_<cohort>_item1.csv`, `M_<cohort>_item2.csv` |",
  "| Figure 1 | `R/U46_figures.R` (wrapping `R/U38_figures.R` and `R/U36_figures.R`) | Git tags; `deviations.md`; `manuscript/flow_counts.md`; `output_safe/C0b_exposure_r3.md`; `output_safe/vitaldb_flow_primary.csv` |",
  "| Figure 2 | `R/U46_figures.R` | `M_<cohort>_item4.csv` (rerun after U42); table B of the U35 results (`R/U35_run.R`, `R/U35_finalize.R`; rerun after U42) |",
  "| Figure 3 | `R/U46_figures.R` | Module L (`R/U28_lib_l.R`, `R/U28_l.R`; tag `v3-real-r1`): `L_<cohort>_<primary|secondary>_adjusted.csv` |",
  "| Figure 4 | `R/U46_figures.R` | Module C1 (`R/U28_lib_c1.R`, `R/U28_c1.R`; tag `v3-real-r1`): `C1_estimates.csv`, `C1_spec_exposure.csv`; R0 reference values in protocol version 3.0, section 4 |",
  "| Abstract: agreement of specification and engine, effects of aggregation and of source order, indeterminate share | Module M | `M_<cohort>_item1.csv`, `M_<cohort>_item2.csv`, `M_<cohort>_item4.csv` |",
  "| Abstract: keeping one reading every 5 minutes | U30 (`R/U30_aggregation.R`, `R/U30_finalize.R`; rerun after U42) | U30 results |",
  "| Abstract: broader case pools | U35 (`R/U35_run.R`, `R/U35_finalize.R`; rerun after U42) | U35 results |",
  "| Abstract: risk of patients who lost the flag on aggregation | Module L | `L_<cohort>_secondary_adjusted.csv` |",
  "| Abstract: odds ratios and P values of the confirmatory hypotheses | Module C1 | `C1_estimates.csv` |", "",
  "- **Number check:** every number of the main text is matched to a cell of a result file by `R/U25b_number_check.R` with the lists `R/U46_number_check_list.R`, `R/U48_number_check_list.R`, `R/U49_number_check_list.R` and `R/U50_number_check_list.R` (latest run: `R/U51_number_check.R`). The list gives the result file and cell of each number.",
  "- **Assembly scripts by draft:** `R/U46_*` (draft v9), `R/U48_*` (v9b), `R/U49_*` (v10), `R/U50_*` and `R/U50b_text.R` (v11), `R/U51_*` (v11b). Each wraps the previous version's scripts without editing them.",
  "- **Checklists:** `R/U51_checklists.R` (STROBE and RECORD for draft v11; wraps `R/U48_checklists.R`).", "")
eval(parse(text = z, encoding = "UTF-8"))
stopifnot(DRAFT == "C:/mover/release/public_release_r5", TAG == "u57-release-r5")
P2 <- readLines(file.path(OUT_DIR, "U57_release_post.md"), encoding = "UTF-8", warn = FALSE)
writeLines(c(P2, "", sprintf("- U57：README 在 U42–U44 一节之后另加「Manuscript assembly, checks and source map (draft v11b)」一节（%d 行；只写脚本与结果文件的名称，不写结果数字）；U46–U51 与 U57 的脚本 %d 个都在草稿中：%s。",
  length(U5X), length(U5NEED), if (all(U5NEED %in% list.files(DRAFT, recursive = TRUE))) "是" else "**否**")), file.path(OUT_DIR, "U57_release_post.md"), useBytes = TRUE)
