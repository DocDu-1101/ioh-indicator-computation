# ============================================================
# U72（v18 试组装第 8 步「文献」）：读入 R/U46_ref_check.R（不改）的代码，换成 v18-pre 后求值 → output_safe/U72_ref_check.md
#   替换（每处断言次数）：稿件 *_v9.md → *_v18pre.md；报告名；正文参考文献由 35 条变为 38 条（R27 加了三篇），编号范围 1–35 → 1–38；
#   另加 R27 新增的三篇（正文第 27、36、37 篇：Epstein 2018、Epstein 2017、Sessler 2021），比较的项与做法同原有三篇。
#   期刊：稿件用 NLM 简称（Anesth Analg、Br J Anaesth），Crossref 没有简称或简称为全称时，与该刊全称比较（jfull；Crossref 的 &amp; 按 & 读）；题目中的弯撇号（U+2019）按直撇号比较。
#   Crossref：本会话中命令行的网络不通（curl.exe 退出码 56，另开网络的请求未获准），六篇的 Crossref 记录由 Claude 在应用内浏览器只读打开 https://api.crossref.org/works/<DOI>，
#   取出比较所需的字段（题目、副题、期刊简称与全称、首发与印刷日期、卷、期、页、文章号、第一作者姓）原样存为 manuscript/_v18_build/crossref/<DOI 中 / 换为 _>.json；本脚本读这些文件（不存在时照旧用 curl.exe 查询）
#   运行：Rscript --vanilla R/U72_ref_check.R
# ============================================================
z <- readLines("R/U46_ref_check.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(z, "#")
sz <- function(a, b, n = 1) { k <- sum(lengths(regmatches(z[code], gregexpr(a, z[code], fixed = TRUE)))); if (k != n) stop("次数不是 ", n, "：", a, "（", k, "）"); z[code] <<- gsub(a, b, z[code], fixed = TRUE) }
sz('"manuscript_v9.md"', '"manuscript_v18pre.md"'); sz('"supplement_v9.md"', '"supplement_v18pre.md"')
sz('"manuscript_v9.md, reference 21"', '"manuscript_v18pre.md, reference 21"'); sz('"supplement_v9.md, S11.8"', '"supplement_v18pre.md, S11.8"', 2)
sz('file.path("output_safe", "U46_ref_check.md")', 'file.path("output_safe", "U72_ref_check.md")')
sz("1:35", "1:38", 6); sz("min(35, ", "min(38, "); sz("1–35", "1–38", 3)
sz('st <- system2("curl.exe", ', 'cf <- file.path("manuscript", "_v18_build", "crossref", paste0(gsub("/", "_", r$doi, fixed = TRUE), ".json")); st <- if (file.exists(cf)) { stopifnot(file.copy(cf, tf, overwrite = TRUE)); 0L } else system2("curl.exe", ')
sz('page = "67-72", first_author = "Ross")))', paste0('page = "67-72", first_author = "Ross")),
  Epstein2018 = list(doi = "10.1213/ANE.0000000000002098", where = "manuscript_v18pre.md, reference 27", txt = ms[startsWith(ms, "27. Epstein RH, Dexter F, Hofer IS")], jfull = "Anesthesia & Analgesia",
            want = c(title = "Perioperative temperature measurement considerations relevant to reporting requirements for national quality programs using data from anesthesia information management systems", journal = "Anesth Analg", year = "2018", volume = "126", issue = "2", page = "478-486", first_author = "Epstein")),
  Epstein2017 = list(doi = "10.1093/bja/aex153", where = "manuscript_v18pre.md, reference 36", txt = ms[startsWith(ms, "36. Epstein RH, Dexter F, Schwenk ES")], jfull = "British Journal of Anaesthesia",
            want = c(title = "Hypotension during induction of anaesthesia is neither a reliable nor a useful quality measure for comparison of anaesthetists', "'", ' performance", journal = "Br J Anaesth", year = "2017", volume = "119", issue = "1", page = "106-114", first_author = "Epstein")),
  Sessler2021 = list(doi = "10.1213/ANE.0000000000005198", where = "manuscript_v18pre.md, reference 37", txt = ms[startsWith(ms, "37. Sessler DI, Khan MZ")], jfull = "Anesthesia & Analgesia",
            want = c(title = "Blood pressure management by anesthesia professionals: evaluating clinician skill from electronic medical records", journal = "Anesth Analg", year = "2021", volume = "132", issue = "4", page = "946-956", first_author = "Sessler")))'))
sz('(f == "journal" && identical(tolower(cr[["journal_full"]]), tolower(w[[f]])))',
   '(f == "journal" && (identical(tolower(cr[["journal_full"]]), tolower(w[[f]])) || (!is.null(r$jfull) && identical(tolower(gsub("&amp;", "&", cr[["journal_full"]], fixed = TRUE)), tolower(r$jfull)))))')
sz('tolower(gsub("[[:space:].]", "", gv))', sprintf('tolower(gsub("[[:space:].]", "", gsub("%s", "\'", gv, fixed = TRUE)))', intToUtf8(0x2019)))
sz('"# U46：r18 新增文献的核对（R/U46_ref_check.R 自动生成；Crossref 公开 API，每篇只读查询一次）"',
   '"# U72：v18-pre 的文献核对（R/U72_ref_check.R 读入 R/U46_ref_check.R 的代码后自动生成；r18 新增的三篇与 R27 新增的三篇；Crossref 公开 API 的记录，见下）"')
sz('"- Ross 2026 在 R18 英文文本中注有',
   'sprintf("- Crossref 记录：本会话中命令行的网络不通（curl.exe 退出码 56），六篇由 Claude 在应用内浏览器只读打开 api.crossref.org/works/<DOI>（2026-11-15），比较所需字段原样存为 manuscript/_v18_build/crossref/*.json：%s", paste(sprintf("`%s` %s", basename(CF), unname(tools::md5sum(CF))), collapse = "；")), "- Ross 2026 在 R18 英文文本中注有')
CF <- list.files(file.path("manuscript", "_v18_build", "crossref"), pattern = "[.]json$", full.names = TRUE); stopifnot(length(CF) == 6)
eval(parse(text = z, encoding = "UTF-8"))
