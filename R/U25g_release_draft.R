# ============================================================
# U25g 第 5 项：公开代码包草稿再次同步（只在本机整理，不上传、不建远程仓库、不推送）→ C:/mover/public_release_draft/；扫描报告 → output_safe/U25g_release_scan.md
#   在 U25f → U32 → U29d → U25d 的草稿脚本上再包一层（都不改）：先按 R/U25f_release_draft.R 的替换得到源代码，再只替换：
#   1. README：阶段表在 U33 一行之后加 U34、U35 两行（两者都还不在 reproduce/ 的复跑范围内，写明）；tag 表加 u34-r1、u35-r1；
#   2. 报告的文件名与标题。protocol/external/ 仍只放 SOURCES.md 与 BP-03_2020_public_rules.md（U25f 的规则，不放 MPOG 的 PDF）
#   扫描规则与判断同 U25d。tag 由命令行给出（含本脚本的提交）。运行：Rscript R/U25g_release_draft.R u25g-release-r1
# ============================================================
stopifnot(length(commandArgs(TRUE)) == 1, commandArgs(TRUE)[1] == "u25g-release-r1")
v <- readLines("R/U25f_release_draft.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", v[length(v)])); eval(parse(text = v[-length(v)], encoding = "UTF-8"))   # 得到 U25f 替换之后的 src（不运行）；TAG 取命令行的 u25g-release-r1
src <- rep1(src, '`u33-r1` (not yet included in `reproduce/`) |", "",',
  paste0('`u33-r1` (not yet included in `reproduce/`) |", ',
         '"| Post hoc description of indeterminate classifications and intervals between readings | S11.5 | `R/U34_run.R` (two independent runs) and `R/U34_finalize.R` | `u34-r1` (not yet included in `reproduce/`) |", ',
         '"| Post hoc database-wide pass rates by implementation | S11.6 | `R/U35_run.R` (two independent runs, in blocks with completion markers) and `R/U35_finalize.R` | `u35-r1` (not yet included in `reproduce/`) |", "",'))
src <- rep1(src, 'intersect(c("u29d-r1", "u30-r1", "u31f-r1", "u32-r1", "u33-r1"), git("tag"))', 'intersect(c("u29d-r1", "u30-r1", "u31f-r1", "u32-r1", "u33-r1", "u34-r1", "u35-r1"), git("tag"))')
src <- rep1(src, '"# U25f 第 5 项：公开代码包草稿的扫描（再次同步：加入 U33；protocol/external/ 只放 SOURCES.md 与 BP-03_2020_public_rules.md，不放 MPOG 的 PDF 与许可原文的转存；规则同 U25d）"',
  '"# U25g 第 5 项：公开代码包草稿的扫描（再次同步：加入 U34、U35 与 U25g 的组装与核对脚本；protocol/external/ 只放 SOURCES.md 与 BP-03_2020_public_rules.md，不放 MPOG 的 PDF 与许可原文的转存；规则同 U25d）"')
src <- rep1(src, 'file.path(OUT_DIR, "U25f_release_scan.md")', 'file.path(OUT_DIR, "U25g_release_scan.md")')
src <- rep1(src, "脚本 `R/U25f_release_draft.R`（包装 `R/U32_release_draft.R`、`R/U29d_release_draft.R` 与 `R/U25d_release_draft.R`；", "脚本 `R/U25g_release_draft.R`（包装 `R/U25f_release_draft.R`、`R/U32_release_draft.R`、`R/U29d_release_draft.R` 与 `R/U25d_release_draft.R`；")
eval(parse(text = src, encoding = "UTF-8"))
