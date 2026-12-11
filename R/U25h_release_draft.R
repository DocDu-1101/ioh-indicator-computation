# ============================================================
# U25h 第 3 项：公开代码包草稿再次同步（只在本机整理，不上传、不建远程仓库、不推送）→ C:/mover/public_release_draft/；扫描报告 → output_safe/U25h_release_scan.md
#   读入 R/U25g_release_draft.R（不改），只换 tag（u25h-release-r1，含本脚本与 U25h 的核对脚本）、报告的文件名与标题；选取、README 与扫描规则同 U25g
#   运行：Rscript R/U25h_release_draft.R u25h-release-r1
# ============================================================
v <- readLines("R/U25g_release_draft.R", encoding = "UTF-8", warn = FALSE)
s1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
v <- s1(v, 'commandArgs(TRUE)[1] == "u25g-release-r1")', 'commandArgs(TRUE)[1] == "u25h-release-r1")')
v <- s1(v, "file.path(OUT_DIR, \"U25g_release_scan.md\")')", "file.path(OUT_DIR, \"U25h_release_scan.md\")')")
v <- s1(v, "加入 U34、U35 与 U25g 的组装与核对脚本；", "加入 U34、U35 与 U25g、U25h 的组装与核对脚本；")
v <- s1(v, "脚本 `R/U25g_release_draft.R`（包装 `R/U25f_release_draft.R`、", "脚本 `R/U25h_release_draft.R`（包装 `R/U25g_release_draft.R`、`R/U25f_release_draft.R`、")
v <- sub("U25g 第 5 项：公开代码包草稿的扫描", "U25h 第 3 项：公开代码包草稿的扫描", v, fixed = TRUE)
eval(parse(text = v, encoding = "UTF-8"))
