# ============================================================
# U29 事件清点日志的 output_safe 副本（2026-10-23）：冻结的 R/U28_eventcount.R 把日志写在 derived_local/U29_eventcount/（真实模式）
#   这里逐行复制到 output_safe/U29/，只做一件事：CSV 行中取值为 1–10 的整数格显示为 <11（output_safe 的规则；0 照写）；其余文字与数字不变
#   另在第一行注明这是副本。不读取任何逐行数据
# ============================================================
source("config.R")
src <- list.files(file.path(LOCAL_DIR, "U29_eventcount"), "^eventcount_[0-9-]+[.]log$", full.names = TRUE); stopifnot(length(src) == 1)
x <- readLines(src, encoding = "UTF-8", warn = FALSE)
mask <- function(l) { if (!grepl(",", l, fixed = TRUE)) return(l)
  f <- strsplit(l, ",", fixed = TRUE)[[1]]; i <- grepl("^[0-9]+$", f) & suppressWarnings(as.numeric(f)) %in% 1:10; f[i] <- "<11"; paste(f, collapse = ",") }
y <- vapply(x, mask, "", USE.NAMES = FALSE)
od <- file.path(OUT_DIR, "U29"); dir.create(od, showWarnings = FALSE)
fo <- file.path(od, basename(src))
writeLines(c(sprintf("（output_safe 副本，由 R/U29_eventcount_safe.R 从 derived_local/U29_eventcount/%s 逐行复制；计数 1–10 显示为 <11，共 %d 格）", basename(src), sum(x != y)), y), fo, useBytes = TRUE)
cat("written:", fo, "; masked lines:", sum(x != y), "\n")
