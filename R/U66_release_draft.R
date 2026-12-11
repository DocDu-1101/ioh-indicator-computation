# ============================================================
# U66（R25 补充 04 第 1 节）：公开代码包 r6（只在本机生成，不上传、不建远程仓库、不推送）→ C:/mover/release/public_release_r6/；扫描报告 → output_safe/U66_release_scan.md、U66_release_post.md
#   读入 R/U57_release_draft.R（不改；它包装 R/U45_release_draft.R → R/U38c_release_draft.R → U37 → U36 → U25h → U25g → U25f → U32 → U29d → U25d），只换：
#   1. tag u57-release-r5 → u66-release-r6（含 r5 之后新增的 U58–U66 的脚本与 protocol/U65_plan.md；选取规则同 r4、r5，代码、测例、合成示例与 protocol/ 按规则自动进入）；
#   2. 草稿目录 public_release_r5 → public_release_r6（r5 及更早的目录都不动）；报告名 U57_release_scan.md、U57_release_post.md → U66_*；
#   3. README 在 U42–U44 与稿件组装两节之后再加一节「Post hoc description of indeterminate classifications and draft v16 assembly (U65, R25)」：做法、脚本、运行方式与 tag，不写任何结果数字；
#      需要在草稿中出现的文件另加 U65 的计划与脚本、R25 的新图 3 作图脚本与 S12.0 核对脚本（与 R/U66_* 的其余组装、核对脚本）
#   代码包的规则照旧：不含任何数据、derived_local、output_safe 的逐例文件。扫描规则同 r4（R/U25c_release_scan.R；标识符取值来自 MOVER patient_information 的 LOG_ID 与 MRN，只在内存中比对；
#   不用 EPIC_MRN_PAT_ID.csv）。不读取、不输出任何逐行数据
#   运行：Rscript R/U66_release_draft.R u66-release-r6（在打 tag 之后）
# ============================================================
y <- readLines("R/U57_release_draft.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(y, "#")
SW6 <- c("public_release_r5" = "public_release_r6", "u57-release-r5" = "u66-release-r6", "U57_release_scan.md" = "U66_release_scan.md", "U57_release_post.md" = "U66_release_post.md",
  "U57：公开代码包 r5 的扫描" = "U66：公开代码包 r6 的扫描", "U57：公开代码包 r5 生成之后的核对" = "U66：公开代码包 r6 生成之后的核对",
  "脚本 `R/U57_release_draft.R`（包装 `R/U45_release_draft.R`、`R/U38c_release_draft.R`、" = "脚本 `R/U66_release_draft.R`（包装 `R/U57_release_draft.R`、`R/U45_release_draft.R`、`R/U38c_release_draft.R`、",
  "脚本 `R/U57_release_draft.R`（包装 `R/U45_release_draft.R`；tag `%s`）" = "脚本 `R/U66_release_draft.R`（包装 `R/U57_release_draft.R`、`R/U45_release_draft.R`；tag `%s`）",
  "rd <- append(rd, U5X, after = which(rd == \\\"## Registrations\\\") - 1);" = "rd <- append(rd, U5X, after = which(rd == \\\"## Registrations\\\") - 1); rd <- append(rd, U6X, after = which(rd == \\\"## Registrations\\\") - 1);",
  "U5NEED)'" = "U5NEED, U6NEED)'", 'cat(sprintf("U57 release r5:' = 'cat(sprintf("U66 release r6:')
N6 <- vapply(names(SW6), function(s) { n <- sum(lengths(regmatches(y[code], gregexpr(s, y[code], fixed = TRUE)))); if (n < 1) stop("找不到：", s); y[code] <<- gsub(s, SW6[[s]], y[code], fixed = TRUE); n }, 0)
stopifnot(!any(grepl("public_release_r5|u57-release-r5", y[!startsWith(y, "#")])), commandArgs(TRUE)[1] == "u66-release-r6")
U6NEED <- system2("git", c("-c", "core.quotepath=off", "ls-tree", "-r", "--name-only", "u66-release-r6"), stdout = TRUE)
U6NEED <- U6NEED[grepl("^R/U6[5-6]_[^/]+[.](R|ps1)$|^protocol/U65_plan[.]md$", U6NEED)]
stopifnot(all(c("protocol/U65_plan.md", "R/U65_run.R", "R/U65_finalize.R", "R/U66_figure3.R", "R/U66_figure3_check.R", "R/U66_s12_0_cells.R", "R/U66_s12_0_check.R", "R/U66_release_draft.R") %in% U6NEED))
U6X <- c("## Post hoc description of indeterminate classifications and draft v16 assembly (U65, R25)", "",
  "U65 uses exposure data and the non-outcome variables of Table 1 only; no outcome data are read. Results are reported in the Supplementary Material (S11.9); this README gives methods and run instructions only.", "",
  "| Stage | What it does | Scripts | Tags |", "|---|---|---|---|",
  "| Indeterminate classifications (U65, post hoc, descriptive; plan `protocol/U65_plan.md`, committed before running) | Describes indeterminate classifications by their transitions under five-minute median aggregation, by record coverage and by patient, operative and monitoring characteristics, using the corrected per-case Module M results and the exposure data | `R/U65_run.R` (one process per cohort; two independent runs), `R/U65_finalize.R` (compares the two runs and writes the report) | `u65-plan-r1`, `u65-r1` |",
  "| Draft v16 assembly (R25) | Draws the six-panel Figure 3 from the registered Module L results (tag `v3-real-r1`) and checks it against Supplementary Material S12.1; checks the summary tables across cohorts (Supplementary Material S12.0) cell by cell against the Module L result files | `R/U66_figure3.R` (wrapping `R/U46_figures.R`), `R/U66_figure3_check.R`, `R/U66_s12_0_cells.R`, `R/U66_s12_0_check.R`; the other `R/U66_*` scripts assemble and check the manuscript files of draft v16 | `u66-release-r6` |", "",
  "- **Running U65** (data access needed): `U65_OUT=derived_local/U65/run1 Rscript R/U65_run.R <R0|C|VDB>`, one process per cohort, and again with `derived_local/U65/run2`; then `Rscript --vanilla R/U65_finalize.R` compares the two runs and writes the report. Adapt the project and R paths to the local setup.", "")
eval(parse(text = y, encoding = "UTF-8"))
stopifnot(DRAFT == "C:/mover/release/public_release_r6", TAG == "u66-release-r6")
P3 <- readLines(file.path(OUT_DIR, "U66_release_post.md"), encoding = "UTF-8", warn = FALSE); fin6 <- list.files(DRAFT, recursive = TRUE)
writeLines(c(P3, sprintf("- U66：README 在稿件组装一节之后另加「Post hoc description of indeterminate classifications and draft v16 assembly (U65, R25)」一节（%d 行；只写做法、脚本、运行方式与 tag，不写结果数字）；U65 与 U66 的文件 %d 个都在草稿中：%s；其中补充材料 S11.9 写成 public code repository 的 protocol/U65_plan.md 在草稿中：%s。",
  length(U6X), length(U6NEED), if (all(U6NEED %in% fin6)) "是" else "**否**", if ("protocol/U65_plan.md" %in% fin6) "是" else "**否**")), file.path(OUT_DIR, "U66_release_post.md"), useBytes = TRUE)
cat(sprintf("U66 release r6: U6NEED %d present %s\n", length(U6NEED), all(U6NEED %in% fin6)))
