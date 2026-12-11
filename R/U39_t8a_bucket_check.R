# ============================================================
# U39：T8a 克隆中模块 A 的分块结果（derived_local/U9b_mover_moduleA/*.rds，克隆自己的输出，不链接）逐个试读。
#   续跑时报「ReadItem: unknown type 0」：某次 R 崩溃时正在写的分块文件损坏，之后每次续跑读到它都失败。
#   读不出的分块改名为 <名>.rds.corrupt（不删除；脚本按 .rds 判断分块是否已完成，改名后会重新计算这一块）。
#   另试读脚本从原项目（经硬链接）读取的 U5_moduleA_mover.rds，只报告可读与否，不改动。只输出文件名，不输出内容
#   用法：Rscript --vanilla R/U39_t8a_bucket_check.R <T8a 克隆>
# ============================================================
a <- commandArgs(TRUE); d <- file.path(a[1], "derived_local", "U9b_mover_moduleA")
bad_read <- function(x) inherits(tryCatch(readRDS(x), error = function(e) e), "error")
f <- list.files(d, "[.]rds$", full.names = TRUE)
bad <- f[vapply(f, bad_read, TRUE)]
cat(sprintf("分块 %d 个，读不出 %d 个：%s\n", length(f), length(bad), if (length(bad)) paste(basename(bad), collapse = ", ") else "无"))
for (x in bad) cat(sprintf("改名 %s → %s：%s\n", basename(x), paste0(basename(x), ".corrupt"), if (file.rename(x, paste0(x, ".corrupt"))) "完成" else "失败"))
u5 <- file.path(a[1], "derived_local", "U5_moduleA_mover.rds")
cat(sprintf("U5_moduleA_mover.rds（原项目的文件，经硬链接）：%s\n", if (!file.exists(u5)) "不存在" else if (bad_read(u5)) "读不出" else "可读"))
