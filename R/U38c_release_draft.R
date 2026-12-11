# ============================================================
# U38c（第 3 步）：公开代码包 r3（只在本机生成，不上传、不建远程仓库、不推送）→ C:/mover/public_release_draft/；扫描报告 → output_safe/U38c_release_scan.md
#   读入 R/U37_release_draft.R 拼出的代码（不改；它包装 U36 → U25h → U25g → U25f → U32 → U29d → U25d 的草稿脚本），只做：
#   1. tag 改为 u38-release-r3（含本脚本、合成示例与 U38 的脚本）；报告的文件名与标题
#   2. 放入 examples/synthetic_bp/（合成数据的最小可复现示例）与 manuscript/figures_v8c/figure_sources.md（每张图读取的结果文件）
#   3. README 加两节：「Tables and figures」（每张表、每张图对应的脚本、tag 与结果文件）、「Synthetic example」；「Licence」一节指向占位文件
#   4. 许可证：作者还没有选，只放 LICENSE_待作者选择.md 占位（不再放 LICENSE），不替作者选
#   扫描规则同 U25c（标识符取值 104,039 个只在内存中比对；密钥；绝对路径）；问题 0 处才打 tag（由运行者核对报告后再打）
#   运行：Rscript R/U38c_release_draft.R u38-release-r3
# ============================================================
u <- readLines("R/U37_release_draft.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = h", u[length(u)])); eval(parse(text = u[-length(u)], encoding = "UTF-8"))   # 得到 U37 替换之后的 h（不运行）
h <- s1(h, 'commandArgs(TRUE)[1] == "u37-release-r1")', 'commandArgs(TRUE)[1] == "u38-release-r3")')
h <- s1(h, "U37_release_scan.md", "U38c_release_scan.md")
h <- s1(h, "加入 U34、U35 与 U25g、U25h、U36、U37 的组装与核对脚本；", "加入 U34、U35 与 U25g–U38 的组装与核对脚本，以及合成数据的最小可复现示例；")
h <- s1(h, "脚本 `R/U37_release_draft.R`（包装", "脚本 `R/U38c_release_draft.R`（包装 `R/U37_release_draft.R`、")
h <- s1(h, "U37 第 5 项：公开代码包草稿的扫描", "U38c 第 3 步：公开代码包 r3 的扫描")
TF <- c("## Tables and figures", "",
  "Every number in the tables and figures is read by script from the result files of a tagged run; nothing is typed in by hand. Draft v8c of the manuscript (tag `ms-draft-v8c-pre`).", "",
  "| Item | Script | Results read (tag) |", "|---|---|---|",
  "| Table 1 | `R/U25b_table1.R` (counts), with the later layout steps `R/U25c_table1.R`, `R/U25f_table1.R`, `R/U25g_table1.R`, `R/U36_table1.R` and `R/U38_table1.R` | `v3-real-r1` (module M per-case files and C1 estimates; module L descriptions), `c0b-exposure-r3` (confirmation-cohort covariates), `u32-r1` (postoperative stay) |",
  "| Table 2 | Numbers written in the manuscript text; checked against the result files by `R/U38_number_check.R` | `v3-real-r1` (module M items 1–6) |",
  "| Figure 1 | `R/U38_figures.R` (built on `R/U25b_figures.R`, `R/U25e_figures.R` and `R/U36_figures.R`) | dates of git tags and of the deviation log; population flow counts (`c0b-exposure-r3`, `manuscript/flow_counts.md`, VitalDB cohort report) |",
  "| Figure 2 | `R/U38_figures.R` with `R/U38_figures_new.R` | `v3-real-r1` (module M item 4); `u35-r1` (Table B of the database-wide pass rates) |",
  "| Figure 3 | `R/U38_figures.R` with `R/U38_figures_new.R` | `v3-real-r1` (module L) |",
  "| Figure 4 | `R/U38_figures.R` | `v3-real-r1` (C1 estimates); discovery-cohort references from the protocol table (`u26-real-r1`) |",
  "| Supplementary Figures S10.5a, S11.1a, S11.6a, S12.1a | `R/U38_figures.R` | `v3-real-r1`; `u35-r1` |", "",
  "The result files read for each figure are listed in `manuscript/figures_v8c/figure_sources.md`. All numbers in the main text are matched to a result file by `R/U38_number_check.R` (report V8c).", "",
  "## Synthetic example", "",
  "`examples/synthetic_bp/` runs the exposure engine, the approximation of the published specification and the classification by H and U on six made-up cases, and checks every result against hand-worked values. It needs no data: `Rscript examples/synthetic_bp/run_example.R` from the repository root (see the README in that folder).", "")
U38C <- c(
  "src <- rep1(src, 'KEEP <- c(code = \"^[^/]+[.](R|ps1|sh)$|^R/[^/]+[.](R|ps1|sh)$|^tests/[^/]+[.]R$|^reproduce/[^/]+$\",', 'KEEP <- c(code = \"^[^/]+[.](R|ps1|sh)$|^R/[^/]+[.](R|ps1|sh)$|^tests/[^/]+[.]R$|^reproduce/[^/]+$|^examples/synthetic_bp/[^/]+$|^manuscript/figures_v8c/figure_sources[.]md$\",')",
  "src <- rep1(src, '\"## Registrations\", \"\",', paste0(paste(sprintf(\"%s\", deparse(TF)), collapse = \"\"), ', \"## Registrations\", \"\",'))",
  "src <- rep1(src, '\"## Licence\", \"\", \"See `LICENSE` (placeholder; **[AUTHOR]** to choose).\", \"\",', '\"## Licence\", \"\", \"No licence has been chosen yet: see `LICENSE_待作者选择.md` (placeholder; **[AUTHOR]** to choose). Until a licence is added, no licence is granted.\", \"\",')",
  "src <- rep1(src, 'file.path(DRAFT, \"LICENSE\")', 'file.path(DRAFT, \"LICENSE_待作者选择.md\")')")
k <- grep("^v <- s1\\(v, ", h); stopifnot(length(k) >= 1)
h <- append(h, "v <- append(v, U38C, after = grep('^eval[(]parse[(]text = src', v)[1] - 1)   # U38c：在 U25g 的源代码运行之前加入 r3 的改动", after = max(k))
eval(parse(text = h, encoding = "UTF-8"))
