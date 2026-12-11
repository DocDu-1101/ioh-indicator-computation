# ============================================================
# U36 第 4 项：公开代码包草稿再次同步（只在本机整理，不上传、不建远程仓库、不推送）→ C:/mover/public_release_draft/；扫描报告 → output_safe/U36_release_scan.md
#   读入 R/U25h_release_draft.R（不改；它包装 U25g → U25f → U32 → U29d → U25d 的草稿脚本），只换 tag（u36-release-r2，含本脚本与 U36 的组装与核对脚本）、报告的文件名与标题；
#   选取、README 与扫描规则同 U25g
#   运行：Rscript R/U36_release_draft.R u36-release-r2（u36-release-r1 指向的提交中，本脚本有一处定位写错、无法运行；按「不改已有 tag」另打 r2）
# ============================================================
h <- readLines("R/U25h_release_draft.R", encoding = "UTF-8", warn = FALSE)
s1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
h <- s1(h, "'commandArgs(TRUE)[1] == \"u25h-release-r1\")')", "'commandArgs(TRUE)[1] == \"u36-release-r2\")')")
h <- s1(h, "\"file.path(OUT_DIR, \\\"U25h_release_scan.md\\\")')\")", "\"file.path(OUT_DIR, \\\"U36_release_scan.md\\\")')\")")
h <- s1(h, '"加入 U34、U35 与 U25g、U25h 的组装与核对脚本；")', '"加入 U34、U35 与 U25g、U25h、U36 的组装与核对脚本；")')
h <- s1(h, '"脚本 `R/U25h_release_draft.R`（包装 `R/U25g_release_draft.R`、`R/U25f_release_draft.R`、")', '"脚本 `R/U36_release_draft.R`（包装 `R/U25h_release_draft.R`、`R/U25g_release_draft.R`、`R/U25f_release_draft.R`、")')
h <- s1(h, '"U25h 第 3 项：公开代码包草稿的扫描", v, fixed = TRUE)', '"U36 第 4 项：公开代码包草稿的扫描", v, fixed = TRUE)')
eval(parse(text = h, encoding = "UTF-8"))
