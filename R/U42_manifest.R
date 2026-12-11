# ============================================================
# U42 第 5 步：主项目原输出的清单（路径、大小、修改时间），每个重跑任务的前后各列一次，必须相同（原输出不被覆盖）
#   范围：derived_local、vitaldb_local、output_safe、manuscript/_supp_parts 中的全部文件；不含 U42 自己写的（derived_local/U42、output_safe/U42、output_safe/U42_*、*_d3fix*）
#   只列文件名、大小与修改时间，不读内容。用法：Rscript --vanilla R/U42_manifest.R <输出文件>
# ============================================================
out <- commandArgs(TRUE)[1]; stopifnot(!is.na(out))
D <- c("derived_local", "vitaldb_local", "output_safe", file.path("manuscript", "_supp_parts"))
f <- unlist(lapply(D, function(d) list.files(d, recursive = TRUE, all.files = TRUE, full.names = TRUE, no.. = TRUE)))
f <- f[!grepl("^derived_local/U42(/|$)|^output_safe/U42(/|_)|_d3fix|U42_impact_counts_exact", f)]
# 2026-10-31（作者同意 U43 与重跑并行）：另外只排除 R/U42_manifest_U43_paths.txt 逐个列出的 U43 文件（具体路径，逐字比较；不用目录或通配规则）
x43 <- if (file.exists("R/U42_manifest_U43_paths.txt")) grep("^#", readLines("R/U42_manifest_U43_paths.txt", encoding = "UTF-8", warn = FALSE), value = TRUE, invert = TRUE) else character()
f <- f[!(f %in% x43)]
i <- file.info(f)
writeLines(sprintf("%s\t%.0f\t%s", f, i$size, format(i$mtime, "%Y-%m-%d %H:%M:%OS6")), out, useBytes = TRUE)
cat(sprintf("manifest %d files\n", length(f)))
