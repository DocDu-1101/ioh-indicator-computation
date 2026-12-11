# ============================================================
# U25f 第 0 项（补充）：r8 新增文献的 DOI 核对 → output_safe/U25f_ref_check.md
#   对 r8 新增的 4 篇期刊文献（文献 11、12、25、27），用 Crossref 公开 API（api.crossref.org/works/<DOI>，只读、不登录）取回题目、期刊、年、卷、页与第一作者姓氏，
#   与 r8 参考文献表中的写法并列；文献 19 是 MPOG 网站上的 PDF，已下载核对（protocol/external/SOURCES.md），不在此列
#   只比较书目信息，不涉及任何数据。运行：Rscript --vanilla R/U25f_ref_check.R
# ============================================================
ms <- readLines(file.path("manuscript", "v4_input", "manuscript_v4_draft_r8.md"), encoding = "UTF-8", warn = FALSE)
refs <- ms[grepl("^(11|12|25|27)[.] ", ms)]; stopifnot(length(refs) == 4)
doi <- sub("^.*doi:([^ ]+)$", "\\1", refs)
g <- function(x, p) { m <- regmatches(x, regexpr(p, x, perl = TRUE)); if (length(m)) sub(p, "\\1", m, perl = TRUE) else NA_character_ }
one <- function(d) { tf <- tempfile(fileext = ".json"); st <- system2("curl.exe", c("-s", "--max-time", "30", "-o", shQuote(tf), shQuote(paste0("https://api.crossref.org/works/", d))))
  if (st != 0 || !file.exists(tf)) return(rep(NA_character_, 7)); x <- paste(readLines(tf, warn = FALSE, encoding = "UTF-8"), collapse = "")
  c(title = g(x, '"title":\\["([^"]*)"'), journal = g(x, '"container-title":\\["([^"]*)"'), year = g(x, '"published":\\{"date-parts":\\[\\[([0-9]{4})'),
    print_year = g(x, '"published-print":\\{"date-parts":\\[\\[([0-9]{4})'), volume = g(x, '"volume":"([^"]*)"'), page = g(x, '"page":"([^"]*)"'), first_author = g(x, '"family":"([^"]*)"')) }
R <- t(vapply(doi, one, character(7)))
num <- sub("^([0-9]+)[.].*$", "\\1", refs)
yr_ok <- mapply(function(r, y, yp) grepl(paste0(y, ";"), r, fixed = TRUE) || (!is.na(yp) && grepl(paste0(yp, ";"), r, fixed = TRUE)), refs, R[, "year"], R[, "print_year"])   # 最早出版年或印刷版年份之一
ok <- !is.na(R[, "title"]) & mapply(function(r, a) grepl(a, r, fixed = TRUE), refs, R[, "first_author"]) & yr_ok & mapply(function(r, v) grepl(paste0(";", v, "("), r, fixed = TRUE) || grepl(paste0(";", v, ":"), r, fixed = TRUE), refs, R[, "volume"])
L <- c("# U25f：r8 新增文献的 DOI 核对（Crossref 公开 API，只读）", "", sprintf("生成时间：%s。脚本 `R/U25f_ref_check.R`。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
       "| 文献 | DOI | Crossref 题目 | 期刊 | 最早出版年 | 印刷版年份 | 卷 | 页 | 第一作者 | r8 中的第一作者、年份、卷相符 |", "|---|---|---|---|---|---|---|---|---|---|",
       sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s | %s |", num, doi, R[, "title"], R[, "journal"], R[, "year"], R[, "print_year"], R[, "volume"], R[, "page"], R[, "first_author"], ifelse(ok, "是", "**否**")), "",
       sprintf("结论：%s", if (all(ok)) "4 篇的 DOI 都能在 Crossref 查到，第一作者、年份（最早出版年或印刷版年份）与卷与 r8 相符" else "有文献不相符，见上表"))
writeLines(L, file.path("output_safe", "U25f_ref_check.md"), useBytes = TRUE); cat(L[7:10], sep = "\n"); cat(L[length(L)], "\n")
