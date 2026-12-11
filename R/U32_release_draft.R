# ============================================================
# U32 第 6 项：公开代码包草稿再次同步（只在本机整理，不上传、不建远程仓库、不推送）→ C:/mover/public_release_draft/；扫描报告 → output_safe/U32_release_scan.md
#   在 U25d → U29d 的草稿脚本上再包一层（两者都不改）：先按 R/U29d_release_draft.R 的替换得到源代码，再只替换：
#   1. tag 改为本项完成后的 tag（参数，默认 u32-release-r1）；
#   2. 候选加入 reproduce/ 下的全部文件（复跑脚本、说明与参照哈希表；作者复跑说明的文件名是中文，单独豁免文件名必须为 ASCII 的断言）；
#   3. README：结构表加 reproduce/，阶段表加 U29d、U30、U31F、U32 的事后分析与复跑包，tag 表加相应的 tag；
#   4. 报告的文件名与标题；另加「全部不放入的文件与原因」一节（逐个列出）
#   扫描规则与判断同 U25d（口令取值与通用路径为已知、允许）。运行：Rscript R/U32_release_draft.R [tag]
# ============================================================
TAG_U32 <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else "u32-release-r1"
w <- readLines("R/U29d_release_draft.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", w[length(w)])); eval(parse(text = w[-length(w)], encoding = "UTF-8"))   # 得到 U29d 替换之后的 src（不运行）
src <- rep1(src, 'TAG <- "u29d-r1";', sprintf('TAG <- "%s";', TAG_U32))
src <- rep1(src, 'KEEP <- c(code = "^[^/]+[.](R|ps1|sh)$|^R/[^/]+[.](R|ps1|sh)$|^tests/[^/]+[.]R$",', 'KEEP <- c(code = "^[^/]+[.](R|ps1|sh)$|^R/[^/]+[.](R|ps1|sh)$|^tests/[^/]+[.]R$|^reproduce/[^/]+$",')
src <- rep1(src, 'stopifnot(!any(grepl("[^ -~]", cand)),', 'stopifnot(!any(grepl("[^ -~]", setdiff(cand, "reproduce/README_作者复跑.md"))), "reproduce/U32_reproduce_all.sh" %in% cand,')
src <- rep1(src, '"| `tests/` | Unit tests |",', '"| `tests/` | Unit tests |", "| `reproduce/` | One-command re-run of the registered analyses and the later post hoc analyses from a fresh clone, with a PASS/FAIL hash comparison (instructions for the authors in Chinese: `README_作者复跑.md`) |",')
src <- rep1(src, '| this draft |", "",',
  paste0('| this draft |", "| Post hoc analyses after the registered runs | S9–S12 | `R/U29d_lboot_sens.R` (bootstrap sensitivity of Module L); `R/U30_aggregation.R` (decomposition of the aggregation effect); `R/U31F_run.R` (robustness check against an unverified description of the BP-03 exclusions); `R/U32_poststrobe.R` (unadjusted estimates and length of stay); each with two independent runs and a finalize script | `u29d-r1`, `u30-r1`, `u31f-r1`, `u32-r1` |", ',
         '"| Independent re-run | — | `reproduce/U32_reproduce_all.sh` (clone from the bundle, restore `renv_v4.lock`, re-run every tag above, compare the MD5 of every result file with the original run) | this draft |", "",'))
src <- rep1(src, '"v3-prereal-freeze-r2", "v3-registered", "v3-real-r1", "u29b-checks-r1", "u29c-diag-r1", TAG)', '"v3-prereal-freeze-r2", "v3-registered", "v3-real-r1", "u29b-checks-r1", "u29c-diag-r1", intersect(c("u29d-r1", "u30-r1", "u31f-r1", "u32-r1"), git("tag")), TAG)')
src <- rep1(src, '"# U29d：公开代码包草稿的扫描（同步更新；规则同 U25d，按 Claude 对 U25c 待决定 7 的决定）"', '"# U32 第 6 项：公开代码包草稿的扫描（再次同步：加入 U29d、U30、U31F、U32 与 reproduce/；规则同 U25d）"')
src <- rep1(src, 'writeLines(L, file.path(OUT_DIR, "U29d_release_scan.md"), useBytes = TRUE)',
  'L <- c(L, "## 8. 全部不放入的文件与原因（逐个）", "", "| 文件 | 原因 |", "|---|---|", sprintf("| `%s` | %s |", SEL$file[is.na(SEL$cat)], SEL$why[is.na(SEL$cat)]), if (length(PROB)) sprintf("| `%s` | 扫描有问题（见第 4 节） |", PROB), ""); writeLines(L, file.path(OUT_DIR, "U32_release_scan.md"), useBytes = TRUE)')
src <- rep1(src, "脚本 `R/U29d_release_draft.R`（包装 `R/U25d_release_draft.R`；", "脚本 `R/U32_release_draft.R`（包装 `R/U29d_release_draft.R` 与 `R/U25d_release_draft.R`；")
eval(parse(text = src, encoding = "UTF-8"))
