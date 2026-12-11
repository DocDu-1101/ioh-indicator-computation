# ============================================================
# U25g：文献核对 → output_safe/U25g_ref_check.md（只比较书目信息与网址能否打开，不涉及任何数据；不登录、不绕过）
#   1. 补充材料 S3.4 的 Lipsitch 2010（指令第 2 节第 3 条）：DOI 用 Crossref 公开 API（api.crossref.org/works/<DOI>）只读核对题目、期刊、年、卷、期、页、第一作者
#   2. r11 新增的 3 篇（指令第 4 节第 6 条）：网址各只读访问一次（curl，跟随跳转，只记录 HTTP 状态、最终地址、类型、大小与页面标题，不保存内容）
#      - 文献 26 ASPIRE 计分卡：https://mpog.org/p4p/；文献 28 CMS165v14：https://ecqi.healthit.gov/ecqm/ec/2026/cms0165v14
#      - 文献 8 CMS 2027 拟议规则：参考文献中没有网址，用联邦公报的引文地址 https://www.federalregister.gov/citation/91-FR-43842（由著录中的卷与起始页构成）
#   运行：Rscript --vanilla R/U25g_ref_check.R
# ============================================================
ms <- readLines(file.path("manuscript", "manuscript_v7.md"), encoding = "UTF-8", warn = FALSE)
g <- function(x, p) { m <- regmatches(x, regexpr(p, x, perl = TRUE)); if (length(m)) sub(p, "\\1", m, perl = TRUE) else NA_character_ }
# ---------- 1. Crossref ----------
DOI <- "10.1097/EDE.0b013e3181d61eeb"; tf <- tempfile(fileext = ".json")
st <- system2("curl.exe", c("-s", "--max-time", "30", "-o", shQuote(tf), shQuote(paste0("https://api.crossref.org/works/", DOI))))
x <- if (st == 0 && file.exists(tf)) paste(readLines(tf, warn = FALSE, encoding = "UTF-8"), collapse = "") else ""
tt0 <- g(x, '"title":\\["([^"]*)"'); stt <- g(x, '"subtitle":\\["([^"]*)"')   # Crossref 把主标题与副标题分开存放
cr <- c(title = if (is.na(stt)) tt0 else paste0(tt0, ": ", stt), journal = g(x, '"container-title":\\["([^"]*)"'), year = g(x, '"published":\\{"date-parts":\\[\\[([0-9]{4})'),
        print_year = g(x, '"published-print":\\{"date-parts":\\[\\[([0-9]{4})'), volume = g(x, '"volume":"([^"]*)"'), issue = g(x, '"issue":"([^"]*)"'), page = g(x, '"page":"([^"]*)"'), first_author = g(x, '"family":"([^"]*)"'))
want <- c(title = "Negative controls: a tool for detecting confounding and bias in observational studies", journal = "Epidemiology", year = "2010", volume = "21", issue = "3", page = "383-388", first_author = "Lipsitch")
ok1 <- !is.na(cr[["title"]]) && tolower(cr[["title"]]) == tolower(want[["title"]]) && cr[["journal"]] == want[["journal"]] && (cr[["year"]] == want[["year"]] || identical(cr[["print_year"]], want[["year"]])) &&
       cr[["volume"]] == want[["volume"]] && cr[["issue"]] == want[["issue"]] && cr[["page"]] == want[["page"]] && cr[["first_author"]] == want[["first_author"]]
# ---------- 2. 网址（各一次） ----------
U <- c(`8` = "https://www.federalregister.gov/citation/91-FR-43842", `26` = "https://mpog.org/p4p/", `28` = "https://ecqi.healthit.gov/ecqm/ec/2026/cms0165v14")
for (k in c("26", "28")) stopifnot(any(grepl(U[[k]], ms[grepl(sprintf("^%s[.] ", k), ms)], fixed = TRUE)))   # 26、28 的网址就是参考文献中写的
OLD <- if (file.exists(file.path("output_safe", "U25g_ref_check.md"))) readLines(file.path("output_safe", "U25g_ref_check.md"), encoding = "UTF-8", warn = FALSE) else character()
OW <- OLD[grepl("^[|] (8|26|28) [|] https://", OLD)]                                  # 已访问过：沿用第一次的记录，不再访问（各只访问一次）
web <- if (length(OW) == 3) { z <- do.call(rbind, lapply(strsplit(OW, " | ", fixed = TRUE), function(v) trimws(gsub("^[|] | [|]$", "", v))))
  data.frame(ref = z[, 1], url = z[, 2], status = z[, 3], final = z[, 4], type = z[, 5], bytes = z[, 6], title = z[, 7], stringsAsFactors = FALSE) } else do.call(rbind, lapply(names(U), function(k) { hf <- tempfile(fileext = ".html")
  w <- suppressWarnings(system2("curl.exe", c("-s", "-L", "--max-time", "45", "-o", shQuote(hf), "-w", shQuote("%{http_code}|%{url_effective}|%{content_type}|%{size_download}"), shQuote(U[[k]])), stdout = TRUE))
  w <- strsplit(paste(w, collapse = ""), "|", fixed = TRUE)[[1]]; length(w) <- 4
  h <- if (file.exists(hf)) paste(readLines(hf, warn = FALSE, encoding = "UTF-8"), collapse = " ") else ""; unlink(hf)
  tt <- trimws(gsub("[[:space:]]+", " ", g(h, "(?is)<title[^>]*>(.*?)</title>")))
  data.frame(ref = k, url = U[[k]], status = w[1], final = w[2], type = w[3], bytes = w[4], title = if (is.na(tt)) "（没有页面标题）" else substr(tt, 1, 160), stringsAsFactors = FALSE) }))
web$opened <- web$status == "200"
L <- c("# U25g：文献核对（Crossref 与网址，只读、各访问一次、不登录）", "", sprintf("生成时间：%s。脚本 `R/U25g_ref_check.R`。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
       "## 1. 补充材料 S3.4 的 Lipsitch 2010（Crossref）", "", "| 项 | Crossref | 补充材料中的写法 | 相符 |", "|---|---|---|---|",
       sprintf("| %s | %s | %s | %s |", names(want), cr[names(want)], want, ifelse(mapply(function(a, b, n) !is.na(a) && (tolower(a) == tolower(b) || (n == "year" && identical(cr[["print_year"]], b))), cr[names(want)], want, names(want)), "是", "**否**")), "",
       sprintf("结论：%s", if (ok1) sprintf("DOI %s 在 Crossref 中查到，题目、期刊、年、卷、期、页与第一作者都与补充材料中的著录相符（页写作 383-8）", DOI) else "有不相符的项，见上表"), "",
       "## 2. r11 新增文献的网址（各只读访问一次）", "", "| 文献 | 访问的网址 | HTTP 状态 | 最终地址 | 类型 | 字节 | 页面标题 | 能否打开 |", "|---|---|---|---|---|---|---|---|",
       sprintf("| %s | %s | %s | %s | %s | %s | %s | %s |", web$ref, web$url, web$status, web$final, web$type, web$bytes, gsub("\\|", "/", web$title), ifelse(web$opened, "能", "**不能**")), "",
       "说明：文献 8 的著录中没有网址，访问的是由卷与起始页构成的联邦公报引文地址；没有登录，没有绕过任何验证；不能打开的照实记录。")
writeLines(L, file.path("output_safe", "U25g_ref_check.md"), useBytes = TRUE)
cat(sprintf("Lipsitch Crossref: %s; web: %s\n", if (ok1) "OK" else "MISMATCH", paste(sprintf("ref %s %s", web$ref, web$status), collapse = "; ")))
