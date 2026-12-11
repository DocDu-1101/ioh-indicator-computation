# ============================================================
# U29 运行前核对（2026-10-23）：只执行 99_verify.R 中 V28d 所在的代码块（原样取出，不改写），核对工作区中附录 E 所列的分析文件与冻结 tag 逐一相同
#   用法：Rscript R/U29_v28d.R <步骤名>；结果追加到 output_safe/U29_v28d_log.txt；V28d 不通过时以状态 1 退出（调用方据此停止）
#   不读取任何数据
# ============================================================
source("config.R")
step <- commandArgs(TRUE)[1]; if (is.na(step)) step <- "（未写步骤名）"
ex <- parse("99_verify.R", encoding = "UTF-8")
blk <- Filter(function(e) any(grepl('chk("V28d"', deparse(e, width.cutoff = 500L), fixed = TRUE)), as.list(ex))
stopifnot(length(blk) == 1)
RES <- list()
chk <- function(id, desc, ok, detail = "") RES[[length(RES) + 1]] <<- data.table(id = id, result = if (isTRUE(ok)) "PASS" else "FAIL", detail = detail)
eval(blk[[1]], envir = globalenv())
r <- rbindlist(RES)[id == "V28d"]; stopifnot(nrow(r) == 1)
line <- sprintf("%s  %s  [%s] V28d —— %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), step, r$result, r$detail)
cat(line, "\n"); write(line, file.path(OUT_DIR, "U29_v28d_log.txt"), append = TRUE)
if (r$result != "PASS") quit(status = 1)
