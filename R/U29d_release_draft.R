# ============================================================
# U29d 第 4 项：公开代码包草稿同步更新（只在本机整理，不上传、不建远程仓库、不推送）→ C:/mover/public_release_draft/；扫描报告 → output_safe/U29d_release_scan.md
#   读入 R/U25d_release_draft.R（不改），只替换：tag 改为 u29d-r1；候选加入 output_safe/vitaldb_flow_primary.csv（U29d 第 0 项，VitalDB 流程表）；
#   README 中 Figure 1 的汇总输入与作图脚本改为 U29d 的写法；报告的文件名与标题。扫描规则与判断同 U25d（口令取值与通用路径为已知、允许）
#   运行：Rscript R/U29d_release_draft.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25d_release_draft.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, 'TAG <- "ms-draft-v4-pre3";', 'TAG <- "u29d-r1";')
src <- rep1(src, '|^output_safe/U3_vitaldb_cohort[.]md$"))', '|^output_safe/vitaldb_flow_primary[.]csv$"))')
src <- rep1(src, '"output_safe/C0b_exposure_r3.md" %in% cand)', '"output_safe/C0b_exposure_r3.md" %in% cand, "output_safe/vitaldb_flow_primary.csv" %in% cand)')
src <- rep1(src, "(flow of the confirmation cohort; an internal report written in Chinese, read by `R/U25b_figures.R`). The corresponding VitalDB report (`output_safe/U3_vitaldb_cohort.md`) is not yet included (**[AUTHOR]** pending decision).",
            "(flow of the confirmation cohort; an internal report written in Chinese) and `output_safe/vitaldb_flow_primary.csv` (flow of the VitalDB cohort: steps and remaining cases), both read by `R/U29d_figures.R`.")
src <- rep1(src, "`R/U25d_figures.R` (builds on `R/U25b_figures.R`; PDF with embedded fonts and 500-dpi TIFF)",
            "`R/U29d_figures.R` (builds on `R/U25b_figures.R` and `R/U25d_figures.R`; reads the VitalDB flow from `output_safe/vitaldb_flow_primary.csv`; PDF with embedded fonts and 500-dpi TIFF)")
src <- rep1(src, '"- `output_safe/U3_vitaldb_cohort.md` 因含 1–10 的计数没有加入仓库（U25d 待决定 1），不在 tag 中，所以没有放入。",',
            '"- VitalDB 流程改由 `output_safe/vitaldb_flow_primary.csv` 提供（U29d 第 0 项，按 Claude 对 U25d 待决定 1 的决定 (b)）；内部中文工作记录 `U3_vitaldb_cohort.md` 不在仓库中，也不放入。",')
src <- rep1(src, '"# U25d 第 4 项：公开代码包草稿的扫描（按 Claude 对 U25c 待决定 7 的决定）"', '"# U29d：公开代码包草稿的扫描（同步更新；规则同 U25d，按 Claude 对 U25c 待决定 7 的决定）"')
src <- rep1(src, 'writeLines(L, file.path(OUT_DIR, "U25d_release_scan.md"), useBytes = TRUE)', 'writeLines(L, file.path(OUT_DIR, "U29d_release_scan.md"), useBytes = TRUE)')
src <- rep1(src, "脚本 `R/U25d_release_draft.R`（扫描函数在 `R/U25c_release_scan.R`）", "脚本 `R/U29d_release_draft.R`（包装 `R/U25d_release_draft.R`；扫描函数在 `R/U25c_release_scan.R`）")
eval(parse(text = src, encoding = "UTF-8"))
