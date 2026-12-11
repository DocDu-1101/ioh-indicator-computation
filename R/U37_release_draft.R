# ============================================================
# U37 第 5 项：公开代码包草稿再次同步（只在本机整理，不上传、不建远程仓库、不推送）→ C:/mover/public_release_draft/；扫描报告 → output_safe/U37_release_scan.md
#   读入 R/U36_release_draft.R 拼出的代码（不改；它包装 U25h → U25g → U25f → U32 → U29d → U25d 的草稿脚本），只换 tag（u37-release-r1，含本脚本与 U37 的分层与核对脚本）、
#   报告的文件名与标题；选取、README 与扫描规则同 U25g
#   运行：Rscript R/U37_release_draft.R u37-release-r1
# ============================================================
u <- readLines("R/U36_release_draft.R", encoding = "UTF-8", warn = FALSE)
stopifnot(grepl("^eval\\(parse\\(text = h", u[length(u)])); eval(parse(text = u[-length(u)], encoding = "UTF-8"))   # 得到 U36 替换之后的 h（不运行）
h <- s1(h, 'commandArgs(TRUE)[1] == "u36-release-r2")', 'commandArgs(TRUE)[1] == "u37-release-r1")')
h <- s1(h, "U36_release_scan.md", "U37_release_scan.md")
h <- s1(h, "加入 U34、U35 与 U25g、U25h、U36 的组装与核对脚本；", "加入 U34、U35 与 U25g、U25h、U36、U37 的组装与核对脚本；")
h <- s1(h, "脚本 `R/U36_release_draft.R`（包装 `R/U25h_release_draft.R`、", "脚本 `R/U37_release_draft.R`（包装 `R/U36_release_draft.R`、`R/U25h_release_draft.R`、")
h <- s1(h, "U36 第 4 项：公开代码包草稿的扫描", "U37 第 5 项：公开代码包草稿的扫描")
eval(parse(text = h, encoding = "UTF-8"))
