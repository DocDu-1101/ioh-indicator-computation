# ============================================================
# U25d 第 1 项（Claude 对 U25c 待决定 6 的决定）：output_safe/U3_vitaldb_cohort.md 加入仓库之前，核对其中有没有 1–10 的计数格
#   表格：逐格检查，单元格的值是 1–10 的整数（可带千分位逗号），或单元格中写有「k 人 / 例 / 台 / 例手术」且 k 为 1–10
#   正文：检查「k 人 / 例 / 台 / 例手术」与「（k 人」一类写法（k 为 1–10）；时长、百分比、分位数、倍数等不算计数
#   只读这份汇总报告（output_safe），不读任何数据。输出 → output_safe/U25d_u3_check.md（结论 PASS 才加入仓库）
# ============================================================
F <- file.path("output_safe", "U3_vitaldb_cohort.md"); x <- readLines(F, encoding = "UTF-8", warn = FALSE)
CNT <- "(?<![0-9.,≥≤<>])(?<![≥≤<>] )([1-9]|10) ?(人|例手术|例|台)"   # 「≥2 例」一类阈值不算计数
hits <- list(); add <- function(i, where, what) hits[[length(hits) + 1]] <<- data.frame(line = i, where = where, what = what, stringsAsFactors = FALSE)
hdr <- NULL; sec <- ""
for (i in seq_along(x)) { s <- x[i]
  if (grepl("^#", s)) sec <- sub("^#+ ", "", s)
  if (grepl("^[|]", s)) { cells <- gsub("^ +| +$", "", strsplit(sub("^[|]", "", sub("[|] *$", "", s)), "|", fixed = TRUE)[[1]])
    if (i < length(x) && grepl("^[|] *:?-", x[i + 1])) { hdr <- cells; next }
    if (grepl("^[|] *:?-", s)) next
    for (j in seq_along(cells)) { v <- cells[j]; num <- gsub(",", "", gsub("\\*", "", v))
      if ((length(hdr) >= j && hdr[j] == "文本数")) next   # 白名单中诊断或手术文本的条数，不是病例数
      if (grepl("^([1-9]|10)$", num) || grepl(CNT, v, perl = TRUE)) add(i, sprintf("表格（%s）｜行「%s」｜列「%s」", sec, substr(cells[1], 1, 50), if (length(hdr) >= j) hdr[j] else "?"), v) } }
  else { m <- regmatches(s, gregexpr(CNT, s, perl = TRUE))[[1]]; for (t in m) add(i, sprintf("正文（%s）", sec), t) } }
H <- if (length(hits)) do.call(rbind, hits) else data.frame(line = integer(), where = character(), what = character())
L <- c("# U25d：U3_vitaldb_cohort.md 加入仓库前的小格子核对", "", sprintf("生成时间：%s。脚本 `R/U25d_u3_check.R`。文件 MD5 `%s`，%d 行。", format(Sys.time(), "%Y-%m-%d %H:%M"), unname(tools::md5sum(F)), length(x)), "",
       sprintf("- 1–10 的计数格（表格单元格或正文中的「k 人 / 例 / 台」）：**%d 处**", nrow(H)), "",
       if (nrow(H)) c("| 行号 | 位置 | 内容 |", "|---|---|---|", sprintf("| %d | %s | %s |", H$line, H$where, H$what), "") else NULL,
       "说明：这份报告的数字全部是 VitalDB（公开数据）的病例数；第二轮（R2-3 起）按当时写入 UPGRADE_RULES.md 的「小格子披露规则：MOVER 与 VitalDB 不同」改为报告 VitalDB 流程的实际数字。", "",
       sprintf("结论：%s", if (nrow(H) == 0) "PASS（没有 1–10 的计数格，可以加入）" else "FAIL（有 1–10 的计数格，按决定不加入，记进待决定）"))
writeLines(L, file.path("output_safe", "U25d_u3_check.md"), useBytes = TRUE)
cat("hits:", nrow(H), "\n"); if (nrow(H)) print(H)
