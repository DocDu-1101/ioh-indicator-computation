# ============================================================
# U10 第 6 项：检查 U9b 时误写进 derived_local/ 的运行日志（只报告文件名、大小、行数，以及是否含患者标识或逐行数据：有 / 没有）
# 不打印任何内容；不删除文件。判断规则（任一命中即「有」）：
#   - 患者标识：含 LOG_ID / MRN 字样后接取值，或像 LOG_ID 的长十六进制 / 长数字串（≥8 位）
#   - 逐行数据：日期时间形如 mm/dd/yy 或 yyyy-mm-dd hh:mm（真实时间）、多列逗号或制表符分隔的数据行、血压读数样式（数值/数值）
# 本次运行的日志只应含脚本自己的进度信息（如「hh:mm:ss 扫描 …」）与 R 的报错信息
# 输出：output_safe/U9_tables/U10_stray_log_check.txt
# ============================================================
fs <- list.files("derived_local", pattern = "\\.log$", full.names = TRUE)
res <- vapply(fs, function(f) {
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  id_hit <- any(grepl("(LOG_ID|MRN)\\s*[:=]\\s*\\S", x) | grepl("\\b[0-9A-Fa-f]{12,}\\b", x) | grepl("\\b[0-9]{8,}\\b", x))
  row_hit <- any(grepl("\\b[0-9]{1,2}/[0-9]{1,2}/[0-9]{2,4}\\b", x) | grepl("\\b20[0-9]{2}-[0-9]{2}-[0-9]{2}[ T][0-9]{2}:[0-9]{2}", x) |
                 grepl("^[^,]*(,[^,]*){4,}$", x) | grepl("\t.*\t.*\t", x) | grepl("\\b[0-9]{2,3}/[0-9]{2,3}\\b", x))
  sprintf("%s　大小 %d 字节　行数 %d　患者标识：%s　逐行数据：%s", basename(f), file.size(f), length(x), if (id_hit) "有" else "没有", if (row_hit) "有" else "没有")
}, "")
out <- c(sprintf("U10 第 6 项：derived_local/ 中的日志文件检查    %s", format(Sys.time(), "%Y-%m-%d %H:%M")),
         sprintf("derived_local/ 中的 .log 文件共 %d 个（未删除）：", length(fs)), unname(res))
writeLines(out, file.path("output_safe", "U9_tables", "U10_stray_log_check.txt")); cat(out, sep = "\n")
