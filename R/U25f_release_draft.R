# ============================================================
# U25f 第 5 项：公开代码包草稿再次同步（只在本机整理，不上传、不建远程仓库、不推送）→ C:/mover/public_release_draft/；扫描报告 → output_safe/U25f_release_scan.md
#   在 U32 → U29d → U25d 的草稿脚本上再包一层（都不改）：先按 R/U32_release_draft.R 的替换得到源代码，再只替换：
#   1. tag 默认值改为 u25f-release-r1（含本脚本的提交）；
#   2. protocol/external/ 只放 SOURCES.md 与 BP-03_2020_public_rules.md：MPOG 的 PDF（按 U33 待决定 1 的决定）与许可原文的转存（*.txt）不放入，
#      各写明原因；断言候选中 protocol/external/ 恰好是这两个文件；
#   3. README：protocol/ 一行注明 external/ 的内容（不含 PDF）；阶段表在复跑一行之后加 U33 一行（u33-r1 还不在 reproduce/ 的复跑范围内，写明）；tag 表加 u33-r1；
#   4. 报告的文件名与标题
#   扫描规则与判断同 U25d（口令取值与通用路径为已知、允许）。运行：Rscript R/U25f_release_draft.R [tag]
# ============================================================
u <- readLines("R/U32_release_draft.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = src", u[length(u)]))
i <- grep('else "u32-release-r1"', u, fixed = TRUE); stopifnot(length(i) == 1); u[i] <- sub('else "u32-release-r1"', 'else "u25f-release-r1"', u[i], fixed = TRUE)
eval(parse(text = u[-length(u)], encoding = "UTF-8"))   # 得到 U32 替换之后的 src（不运行）
src <- rep1(src, 'DROP_PROTO <- "^protocol/U10_protocol_v2_draft|^protocol/U28_instruction[.]md$"', 'DROP_PROTO <- "^protocol/U10_protocol_v2_draft|^protocol/U28_instruction[.]md$|^protocol/external/[^/]+[.](pdf|txt)$"')
src <- rep1(src, 'WHY <- c("^manuscript/(archive_v1_pre_review)/" = "旧版稿件存档",',
  paste0('WHY <- c("^protocol/external/[^/]+[.]pdf$" = "第三方文件（MPOG 2020 公开版说明的 PDF；转载许可不明，按 U33 待决定 1 的决定不放入，只放来源记录 SOURCES.md 与逐条清单）", ',
         '"^protocol/external/[^/]+[.]txt$" = "第三方许可原文的转存记录（内部；protocol/external/ 只放 SOURCES.md 与逐条清单）", "^manuscript/(archive_v1_pre_review)/" = "旧版稿件存档",'))
src <- rep1(src, '"reproduce/U32_reproduce_all.sh" %in% cand,',
  '"reproduce/U32_reproduce_all.sh" %in% cand, identical(sort(grep("^protocol/external/", cand, value = TRUE)), c("protocol/external/BP-03_2020_public_rules.md", "protocol/external/SOURCES.md")),')
src <- rep1(src, '"| `protocol/` | Registered protocols, implementation notes, post hoc plans and the registration copy with the frozen code package |"',
  '"| `protocol/` | Registered protocols, implementation notes, post hoc plans and the registration copy with the frozen code package; `protocol/external/` holds the source record (address and SHA-256) and an itemised summary of the 2020 public MPOG specification, not the source PDF itself |"')
src <- rep1(src, 'compare the MD5 of every result file with the original run) | this draft |", "",',
  paste0('compare the MD5 of every result file with the original run) | this draft |", ',
         '"| Post hoc check against the 2020 public BP-03 specification | S11.4 | `R/U33_run.R` (two independent runs) and `R/U33_finalize.R`; `R/U33_vdb_scan.R` (checks that no VitalDB case-level identifiers appear in the public materials) | `u33-r1` (not yet included in `reproduce/`) |", "",'))
src <- rep1(src, 'intersect(c("u29d-r1", "u30-r1", "u31f-r1", "u32-r1"), git("tag"))', 'intersect(c("u29d-r1", "u30-r1", "u31f-r1", "u32-r1", "u33-r1"), git("tag"))')
src <- rep1(src, '"# U32 第 6 项：公开代码包草稿的扫描（再次同步：加入 U29d、U30、U31F、U32 与 reproduce/；规则同 U25d）"',
  '"# U25f 第 5 项：公开代码包草稿的扫描（再次同步：加入 U33；protocol/external/ 只放 SOURCES.md 与 BP-03_2020_public_rules.md，不放 MPOG 的 PDF 与许可原文的转存；规则同 U25d）"')
src <- rep1(src, 'file.path(OUT_DIR, "U32_release_scan.md")', 'file.path(OUT_DIR, "U25f_release_scan.md")')
src <- rep1(src, "脚本 `R/U32_release_draft.R`（包装 `R/U29d_release_draft.R` 与 `R/U25d_release_draft.R`；", "脚本 `R/U25f_release_draft.R`（包装 `R/U32_release_draft.R`、`R/U29d_release_draft.R` 与 `R/U25d_release_draft.R`；")
eval(parse(text = src, encoding = "UTF-8"))
