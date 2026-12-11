# ============================================================
# U69（R26 指令第 6 步与补充 01 第 8 节）：公开代码包 r7（只在本机生成，不上传、不建远程仓库、不推送）→ C:/mover/release/public_release_r7/；报告 → output_safe/U69_release_scan.md、U69_release_post.md
#   1. 照 R25 补充 04 生成 r6 的办法：读入 R/U66_release_draft.R（不改；它包装 R/U57_release_draft.R → R/U45_release_draft.R → …），只换版本名：tag u66-release-r6 → u69-release-r7，
#      草稿目录 public_release_r6 → public_release_r7（r6 及更早的目录都不动），报告名 U66_release_* → U69_release_*；选取规则同 r4–r6（代码、测例、合成示例与 protocol/ 按规则自动进入，含 U67、U68 的计划与脚本）
#   2. 之后（同 U45 加节的做法）：README 在「## Registrations」之前再加一节「U67, U68 and draft v17 assembly (R26)」（做法、脚本、运行方式与 tag，不写任何结果数字）；
#      按补充 01 第 8 节另放入 U68 的合成输入与期望值（manuscript/v4_input/U68_cases/、U68_expected/）、程序结果与比较（output_safe/U68/ 9 个文件、U68_runs_compare.md、U68_comparison.md、U68_comparison_rows.csv）、
#      图中数值（manuscript/_supp_parts/U68_figure_data/ 11 个 CSV），内容取自 tag u69-release-r7（git show，逐字节）；不放入 _u68_build 的 dev1–dev3 与 figure_rerun（未提交）
#   3. 重算 MANIFEST.md5，对整个草稿再扫描（同 r4–r6 的规则：R/U25c_release_scan.R；标识符取值来自 MOVER patient_information 的 LOG_ID 与 MRN，只在内存中比对；不用 EPIC_MRN_PAT_ID.csv）；
#      核对 U67 的计划与脚本、补充 01 第 8 节所列的 U68 文件都在草稿中。不读取、不输出任何逐行数据
#   运行：Rscript R/U69_release_draft.R u69-release-r7（在打 tag 之后）
# ============================================================
y7 <- readLines("R/U66_release_draft.R", encoding = "UTF-8", warn = FALSE); code7 <- !startsWith(y7, "#")
SW7 <- c("public_release_r6" = "public_release_r7", "u66-release-r6" = "u69-release-r7", "U66_release_scan.md" = "U69_release_scan.md", "U66_release_post.md" = "U69_release_post.md",
  "U66：公开代码包 r6 的扫描" = "U69：公开代码包 r7 的扫描", "U66：公开代码包 r6 生成之后的核对" = "U69：公开代码包 r7 生成之后的核对", 'cat(sprintf("U66 release r6:' = 'cat(sprintf("U69 release r7 (base):')
N7 <- vapply(names(SW7), function(s) { n <- sum(lengths(regmatches(y7[code7], gregexpr(s, y7[code7], fixed = TRUE)))); if (n < 1) stop("找不到：", s); y7[code7] <<- gsub(s, SW7[[s]], y7[code7], fixed = TRUE); n }, 0)
stopifnot(!any(grepl("public_release_r6|u66-release-r6", y7[!startsWith(y7, "#")])), commandArgs(TRUE)[1] == "u69-release-r7")
eval(parse(text = y7, encoding = "UTF-8"))                                                      # r6 的做法（版本名换为 r7）：生成草稿、扫描、写 U69_release_post.md
stopifnot(DRAFT == "C:/mover/release/public_release_r7", TAG == "u69-release-r7")
gl7 <- function(...) system2("git", c("-c", "core.quotepath=off", ...), stdout = TRUE)
INTAG <- gl7("ls-tree", "-r", "--name-only", TAG)
# ---------- 2. U67、U68 的文件与 README 的一节 ----------
U7NEED <- c("protocol/U67_plan.md", "R/U67_run.R", "R/U67_finalize.R", "manuscript/_u67_build/U67_run.sh",
  "protocol/U68_plan.md", "R/U68_run_A.R", "R/U68_run_B.R", "R/U68_run_C.R", "R/U68_finalize.R", "R/U68_compare.R", "R/U68_figure_data.R", "manuscript/_u68_build/U68_run.sh")
X7 <- INTAG[grepl("^manuscript/v4_input/U68_(cases|expected)/[^/]+$|^output_safe/U68/[^/]+$|^output_safe/U68_(runs_compare|comparison)[.]md$|^output_safe/U68_comparison_rows[.]csv$|^manuscript/_supp_parts/U68_figure_data/[^/]+[.]csv$", INTAG)]
stopifnot(all(U7NEED %in% INTAG), sum(grepl("^manuscript/v4_input/U68_cases/", X7)) == 10, sum(grepl("^manuscript/v4_input/U68_expected/", X7)) == 8, sum(grepl("^output_safe/U68/", X7)) == 9,
  sum(grepl("^manuscript/_supp_parts/U68_figure_data/", X7)) == 11, all(c("output_safe/U68_runs_compare.md", "output_safe/U68_comparison.md", "output_safe/U68_comparison_rows.csv") %in% X7), !any(grepl("_u68_build/(dev|figure_rerun)", X7)))
for (f in X7) { dst <- file.path(DRAFT, f); dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE); stopifnot(system2("git", c("show", paste0(TAG, ":", f)), stdout = dst) == 0) }
for (f in setdiff(U7NEED, list.files(DRAFT, recursive = TRUE))) { dst <- file.path(DRAFT, f); dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE); stopifnot(system2("git", c("show", paste0(TAG, ":", f)), stdout = dst) == 0) }
U7X <- c("## Cases excluded for inadequate blood-pressure data, test cases with expected values, and draft v17 assembly (U67, U68, R26)", "",
  "U67 uses exposure data and the non-outcome variables of Table 1 only; no outcome data are read. U68 uses synthetic data only. Results are reported in the Supplementary Material (S11.10 and S2.8); this README gives methods and run instructions only.", "",
  "| Stage | What it does | Scripts | Tags |", "|---|---|---|---|",
  "| Cases excluded for inadequate blood-pressure data (U67, post hoc, descriptive; plan `protocol/U67_plan.md`, committed before running) | Rebuilds each cohort's selection to the step that requires adequate blood-pressure data, counts the excluded cases by reason, classifies all cases at this step with the frozen Module M functions and compares excluded and included cases on non-outcome variables | `R/U67_run.R`, `R/U67_finalize.R`, `manuscript/_u67_build/U67_run.sh` | `u67-plan-r1`, `u67-r1` |",
  "| Test cases with expected values derived from the written rules (U68, method check, synthetic data only; plan `protocol/U68_plan.md`, committed before the code was written) | Runs the frozen exposure, outcome, covariate and statistical functions on synthetic test cases twice; compares the program values, committed before the sealed expected values were opened, with the expected values; exports the values plotted in Figures 1–4 | `R/U68_run_A.R`, `R/U68_run_B.R`, `R/U68_run_C.R`, `R/U68_finalize.R`, `R/U68_compare.R`, `R/U68_figure_data.R`, `manuscript/_u68_build/U68_run.sh` | `u68-plan-r1`, `u68-program-r1`, `u68-r1` |",
  "| Draft v17 assembly (R26) | Assembles the main text, Supplementary Material and online archive of draft v17; adds the excluded counts to the blood-pressure boxes of Figure 1B; checks the assembly | `R/U69_*.R`, `R/U69_*.ps1` | `ms-draft-v17-pre` |", "",
  "- **Running U67** (data access needed): `U67_OUT=derived_local/U67/run1 Rscript R/U67_run.R <R0|VDB|C>`, one process per cohort, and again with `derived_local/U67/run2`; then `Rscript --vanilla R/U67_finalize.R` compares the two runs and writes the report. Adapt the project and R paths to the local installation.",
  "- **Running U68** (no data access needed): `Rscript R/U68_run_<A|B|C>.R derived_local/U68/run1` and again with `run2`, then `Rscript --vanilla R/U68_finalize.R` and `Rscript --vanilla R/U68_compare.R`. The synthetic inputs are in `manuscript/v4_input/U68_cases/`; the expected values, their derivations and the supervisor's check scripts are in `manuscript/v4_input/U68_expected/`. The two archives were `U68_cases.zip` (MD5 2cf385e4c3500efbc3f7daf65c3fca6c) and `U68_expected_sealed.zip` (MD5 1949fd8544c879c3e8cbd0037e16b305); the expected values were opened only after the program results had been committed (tag `u68-program-r1`). Program results and the comparison are in `output_safe/U68/`, `output_safe/U68_runs_compare.md`, `output_safe/U68_comparison.md` and `output_safe/U68_comparison_rows.csv`; the values plotted in Figures 1–4 are in `manuscript/_supp_parts/U68_figure_data/`.", "")
rd7 <- readLines(RD, encoding = "UTF-8", warn = FALSE); kr7 <- which(rd7 == "## Registrations"); stopifnot(length(kr7) == 1, !any(startsWith(rd7, "## Cases excluded for inadequate blood-pressure data, test cases")))
rd7 <- append(rd7, U7X, after = kr7 - 1); con <- file(RD, "wb"); writeLines(enc2utf8(rd7), con, sep = "\n", useBytes = TRUE); close(con)
# ---------- 3. MANIFEST、再扫描与核对 ----------
fin7 <- list.files(DRAFT, recursive = TRUE, all.files = TRUE, no.. = TRUE); fin7 <- setdiff(fin7, "MANIFEST.md5")
writeLines(sprintf("%s  %s", unname(tools::md5sum(file.path(DRAFT, fin7))), fin7), file.path(DRAFT, "MANIFEST.md5"), useBytes = TRUE)
S7 <- release_scan(DRAFT); S7$prob <- S7$hits[!ALLOW(S7$hits), ]; S7$allow <- S7$hits[ALLOW(S7$hits), ]
fin7b <- list.files(DRAFT, recursive = TRUE, all.files = TRUE, no.. = TRUE)
same7 <- vapply(X7, function(f) { tf <- tempfile(); on.exit(unlink(tf)); stopifnot(system2("git", c("show", paste0(TAG, ":", f)), stdout = tf) == 0); unname(tools::md5sum(tf)) == unname(tools::md5sum(file.path(DRAFT, f))) }, TRUE)
bad7 <- fin7b[grepl("^(derived_local|vitaldb_local|data)/", fin7b)]; os7 <- fin7b[grepl("^output_safe/", fin7b)]
yn7 <- function(b) if (isTRUE(b)) "是" else "**否**"
P7 <- readLines(file.path(OUT_DIR, "U69_release_post.md"), encoding = "UTF-8", warn = FALSE)
writeLines(c(P7, "", "## U69：r7 另加的内容（R26 指令第 6 步、补充 01 第 8 节）", "",
  sprintf("- README 在「## Registrations」之前另加一节「%s」（%d 行；只写做法、脚本、运行方式与 tag，不写结果数字）。", sub("^## ", "", U7X[1]), length(U7X)),
  sprintf("- U67 的计划与脚本、U68 的计划与脚本（%d 个）都在草稿中：%s。", length(U7NEED), yn7(all(U7NEED %in% fin7b))),
  sprintf("- 另放入补充 01 第 8 节所列的 U68 文件 %d 个（合成输入 10 个、期望值 8 个、output_safe/U68 9 个、比较报告 3 个、图中数值 11 个），取自 tag `%s`，与 tag 中的文件逐字节相同：%s。", length(X7), TAG, yn7(all(same7))),
  sprintf("- 重算 MANIFEST.md5（%d 个文件）；对整个草稿再扫描：**问题 %d 处**；已知、允许 %d 处。", length(fin7), nrow(S7$prob), nrow(S7$allow)),
  sprintf("- 草稿中没有 `derived_local/`、`vitaldb_local/` 或数据文件夹：%s。`output_safe/` 中的文件 %d 个（含本轮放入的 U68 合成数据的结果与比较 12 个）。", yn7(!length(bad7)), length(os7)),
  if (nrow(S7$prob)) c("", "**再扫描的问题：**", sprintf("- `%s`｜%s / %s 第 %s 行", S7$prob$file, S7$prob$cat, S7$prob$rule, S7$prob$line)) else NULL), file.path(OUT_DIR, "U69_release_post.md"), useBytes = TRUE)
cat(sprintf("U69 release r7: %d files; U68 extra %d (identical %s); U7NEED present %s; second-pass problems %d\n", length(fin7b), length(X7), all(same7), all(U7NEED %in% fin7b), nrow(S7$prob)))
