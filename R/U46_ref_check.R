# ============================================================
# U46（R18 指令第 6 节第 2 项）：r18 新增文献的核对 → output_safe/U46_ref_check.md（只比较书目信息，不涉及任何数据；不登录、不绕过）
#   做法同 R/U25g_ref_check.R：DOI 用 Crossref 公开 API（api.crossref.org/works/<DOI>）只读查询一次，核对题目、期刊、年、卷、期、页（或文章号）、第一作者，
#   与稿件中的著录比较：正文第 21 篇 Li 2026（manuscript_v9.md）；补充材料 S11.8 的 Poette 2026、Ross 2026（supplement_v9.md）
#   另：正文参考文献表 1–35 号连续，上标中的编号都在 1–35 之内
#   运行：Rscript --vanilla R/U46_ref_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
ms <- rd(file.path("manuscript", "manuscript_v9.md")); sp <- rd(file.path("manuscript", "supplement_v9.md"))
g <- function(x, p) { m <- regmatches(x, regexpr(p, x, perl = TRUE)); if (length(m)) sub(p, "\\1", m, perl = TRUE) else NA_character_ }
REF <- list(
  Li = list(doi = "10.1007/s10916-026-02472-4", where = "manuscript_v9.md, reference 21", txt = ms[startsWith(ms, "21. Li G, Freundlich RE")],
            want = c(title = "Leveraging high-frequency postoperative ICU arterial blood pressure data from electronic health records for research: a brief report", journal = "J Med Syst", year = "2026", volume = "50", page = "147", first_author = "Li")),
  Poette = list(doi = "10.1038/s41598-026-39035-z", where = "supplement_v9.md, S11.8", txt = sp[grepl("Poette M, Mouysset S", sp, fixed = TRUE)],
            want = c(title = "Benchmarking imputation strategies for missing time-series data in critical care using real-world-inspired scenarios", journal = "Sci Rep", year = "2026", volume = "16", page = "8116", first_author = "Poette")),
  Ross = list(doi = "10.1097/EDE.0000000000001917", where = "supplement_v9.md, S11.8", txt = sp[grepl("Ross RK, Fox MP", sp, fixed = TRUE)],
            want = c(title = "Using measurement error parameters from validation data", journal = "Epidemiology", year = "2026", volume = "37", issue = "1", page = "67-72", first_author = "Ross")))
ROWS <- character(); allok <- TRUE
for (nm in names(REF)) { r <- REF[[nm]]; stopifnot(length(r$txt) == 1, grepl(r$doi, r$txt, fixed = TRUE))
  tf <- tempfile(fileext = ".json"); st <- system2("curl.exe", c("-s", "--max-time", "30", "-o", shQuote(tf), shQuote(paste0("https://api.crossref.org/works/", r$doi))))
  x <- if (st == 0 && file.exists(tf)) paste(readLines(tf, warn = FALSE, encoding = "UTF-8"), collapse = "") else ""; unlink(tf)
  tt0 <- g(x, '"title":\\["([^"]*)"'); stt <- g(x, '"subtitle":\\["([^"]*)"')
  cr <- c(title = if (is.na(stt)) tt0 else paste0(tt0, ": ", stt), journal = g(x, '"short-container-title":\\["([^"]*)"'), journal_full = g(x, '"container-title":\\["([^"]*)"'),
          year = g(x, '"published":\\{"date-parts":\\[\\[([0-9]{4})'), print_year = g(x, '"published-print":\\{"date-parts":\\[\\[([0-9]{4})'), volume = g(x, '"volume":"([^"]*)"'), issue = g(x, '"issue":"([^"]*)"'), page = g(x, '"page":"([^"]*)"'), artno = g(x, '"article-number":"([^"]*)"'), first_author = g(x, '"family":"([^"]*)"'))
  # 期刊：没有简称时用全称；年：同 U25g，网络首发年与印刷年任一相同即可（Ross 2026 网络首发于 2025 年，卷期为 2026;37(1)）
  w <- r$want; got <- c(title = cr[["title"]], journal = if (!is.na(cr[["journal"]])) cr[["journal"]] else cr[["journal_full"]], year = if (!is.na(cr[["print_year"]]) && cr[["print_year"]] == w[["year"]]) cr[["print_year"]] else cr[["year"]], volume = cr[["volume"]], issue = cr[["issue"]], page = if (!is.na(cr[["page"]])) cr[["page"]] else cr[["artno"]], first_author = cr[["first_author"]])
  for (f in names(w)) { gv <- got[[f]]; okf <- !is.na(gv) && (tolower(gsub("[[:space:].]", "", gv)) == tolower(gsub("[[:space:].]", "", w[[f]])) || (f == "journal" && identical(tolower(cr[["journal_full"]]), tolower(w[[f]]))))
    ink <- grepl(w[[f]], r$txt, fixed = TRUE)                                      # 稿件中的著录含这一项
    allok <- allok && okf && ink; ROWS <- c(ROWS, sprintf("| %s | %s | %s | %s | %s | %s |", nm, f, w[[f]], ifelse(is.na(gv), "（Crossref 无此项或查询失败）", gv), ifelse(okf, "相同", "**不同**"), ifelse(ink, "是", "**否**"))) } }
# 正文参考文献表与上标
rl <- grep("^[0-9]+\\. ", ms, value = TRUE); rn <- as.integer(sub("^([0-9]+)\\..*$", "\\1", rl)); r0 <- which(ms == "## References")
rn <- as.integer(sub("^([0-9]+)\\..*$", "\\1", ms[(r0 + 1):length(ms)][grepl("^[0-9]+\\. ", ms[(r0 + 1):length(ms)])]))
sup <- unlist(regmatches(ms, gregexpr("<sup>[^<]*</sup>", ms))); nums <- unlist(lapply(gsub("</?sup>", "", sup), function(s) unlist(lapply(strsplit(s, ",")[[1]], function(p) { q <- as.integer(strsplit(trimws(p), "[-–]")[[1]]); if (length(q) == 2) q[1]:q[2] else q }))))
ok2 <- identical(rn[seq_len(min(35, length(rn)))], 1:35) && all(nums %in% 1:35) && all(1:35 %in% nums)
writeLines(c("# U46：r18 新增文献的核对（R/U46_ref_check.R 自动生成；Crossref 公开 API，每篇只读查询一次）", "",
  sprintf("生成：%s。结论：%s", format(Sys.time(), "%Y-%m-%d %H:%M"), if (allok && ok2) "PASS" else "FAIL"), "",
  "| 文献 | 项 | 稿件中的著录 | Crossref | 比较 | 著录含这一项 |", "|---|---|---|---|---|---|", ROWS, "",
  sprintf("- 正文参考文献表：%d 条，编号 %s；上标 %d 组，展开后的编号都在 1–35 之内：%s；1–35 每篇都被引用：%s", length(rn), if (identical(rn, 1:35)) "1–35 连续" else "**不连续**", length(sup), all(nums %in% 1:35), all(1:35 %in% nums)),
  "- Ross 2026 在 R18 英文文本中注有「全文只读了摘要，作者投稿前读全文」；补充材料中不放这条中文说明（汉字核对），见 R18_待决定。"), file.path("output_safe", "U46_ref_check.md"), useBytes = TRUE)
cat(sprintf("ref check %s (crossref %s; numbering %s)\n", if (allok && ok2) "PASS" else "FAIL", allok, ok2))
