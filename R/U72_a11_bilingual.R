# ============================================================
# U72（v18 试组装补充 02 第三节）：A11 理由的中英对照，供作者核对译文 → manuscript/_v18_build/U72_A11_bilingual.md，复制到 manuscript/submission/10_records_internal/A11_理由英译_待作者核对.md
#   三列：行号；作者的中文理由（已签名的作者复核表 U70 v11「复核表」页 M 列，读法同 R/U72_a11.R）；英译（manuscript/_v18_build/U72_A11_reasons_en.md，即在线档案 A11 中的写法）
#   只读工作簿与译文，不改任何稿件。运行：Rscript --vanilla R/U72_a11_bilingual.R
# ============================================================
md5 <- function(f) unname(tools::md5sum(f)); HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
FX <- file.path("manuscript", "submission", "10_records_internal", "U70_作者复核表_v11_已签名_20261112.xlsx"); TRF <- file.path("manuscript", "_v18_build", "U72_A11_reasons_en.md")
OUT <- file.path("manuscript", "_v18_build", "U72_A11_bilingual.md"); DST <- file.path("manuscript", "submission", "10_records_internal", "A11_理由英译_待作者核对.md")
stopifnot(tolower(md5(FX)) == "ecac40a7bd8f4dcb71b9aad39d05f9cf")
rdx <- function(f) { x <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(x) <- "UTF-8"; x }
unent <- function(t) gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", gsub("&quot;", "\"", gsub("&apos;", "'", t, fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE)
td <- tempfile("u72b_"); dir.create(td); utils::unzip(FX, files = c("xl/sharedStrings.xml", "xl/worksheets/sheet2.xml", "xl/workbook.xml"), exdir = td)
stopifnot(grepl("<sheet name=\"复核表\" sheetId=\"2\"", rdx(file.path(td, "xl", "workbook.xml")), fixed = TRUE))
ss <- rdx(file.path(td, "xl", "sharedStrings.xml")); si <- regmatches(ss, gregexpr("(?s)<si>.*?</si>", ss, perl = TRUE))[[1]]
SI <- vapply(si, function(s) unent(paste(sub("(?s)^<t[^>]*>(.*)</t>$", "\\1", regmatches(s, gregexpr("(?s)<t[^>]*>.*?</t>", s, perl = TRUE))[[1]], perl = TRUE), collapse = "")), "", USE.NAMES = FALSE)
sh <- rdx(file.path(td, "xl", "worksheets", "sheet2.xml")); rows <- regmatches(sh, gregexpr("(?s)<row [^>]*>.*?</row>", sh, perl = TRUE))[[1]]
cellv <- function(r) { cs <- regmatches(r, gregexpr("(?s)<c r=\"[A-Z]+[0-9]+\"[^>]*?(?:/>|>.*?</c>)", r, perl = TRUE))[[1]]; v <- list()
  for (c in cs) { col <- sub("^<c r=\"([A-Z]+)[0-9]+\".*$", "\\1", c, perl = TRUE); x <- ""
    if (grepl("<v>", c, fixed = TRUE)) x <- sub("(?s)^.*<v>(.*?)</v>.*$", "\\1", c, perl = TRUE)
    if (grepl("t=\"s\"", sub(">.*$", "", c), fixed = TRUE)) x <- SI[as.integer(x) + 1L] else if (grepl("<is>", c, fixed = TRUE)) x <- unent(sub("(?s)^.*<t[^>]*>(.*?)</t>.*$", "\\1", c, perl = TRUE))
    v[[col]] <- x }; v }
V <- lapply(rows, cellv); stopifnot(V[[1]][["A"]] == "#", V[[1]][["L"]] == "结论", V[[1]][["M"]] == "理由")
V <- V[-1]; g <- function(k) vapply(V, function(z) if (is.null(z[[k]])) "" else z[[k]], "")
X <- data.frame(n = as.integer(g("A")), L = g("L"), M = g("M"), stringsAsFactors = FALSE); X <- X[order(X$n), ]
stopifnot(nrow(X) == 108, identical(X$n, 1:108), all(nzchar(X$M)), all(X$L %in% c("接受", "修改")))
T <- readLines(TRF, encoding = "UTF-8", warn = FALSE); T <- T[grepl("^[0-9]+\\. ", T)]; TN <- as.integer(sub("^([0-9]+)\\. .*$", "\\1", T)); TT <- sub("^[0-9]+\\. ", "", T)
stopifnot(identical(TN, 1:108), !any(grepl(HANX, TT)))
ARC <- readLines(file.path("manuscript", "online_archive_v18pre.md"), encoding = "UTF-8", warn = FALSE); inarc <- vapply(TT, function(s) any(grepl(s, ARC, fixed = TRUE)), TRUE)   # 英译与在线档案 A11 中的写法相同
cl <- function(s) gsub("|", "／", gsub("[\r\n]+", " ", s), fixed = TRUE)
L <- c("# A11：作者理由的英译（待作者核对）", "",
  sprintf("Claude Code 生成（R/U72_a11_bilingual.R），%s。v18 试组装补充 02 第三节。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  sprintf("- 中文：已签名的作者复核表 `U70_作者复核表_v11_已签名_20261112.xlsx`（MD5 %s）「复核表」页 M 列（理由）；L 列结论只作对照（接受 %d、修改 %d）。", tolower(md5(FX)), sum(X$L == "接受"), sum(X$L == "修改")),
  sprintf("- 英译：`manuscript/_v18_build/U72_A11_reasons_en.md`（MD5 %s），由 Claude Code 在 v18 试组装时翻译；在线档案 v18-pre 的 A11 用的就是这些英译（108 条中 %d 条在在线档案中逐字出现）。", md5(TRF), sum(inarc)),
  "- 请作者逐行核对：英译是否照您的意思；要改的地方，直接在第三列旁写出您的改法。核对后照您的话写进 A11，在线档案 A14.5 中的 [P11] 随之删去。",
  sprintf("- 英式拼写（只列出，供核对时一并改）：%s。", { kb <- which(grepl("\\b(analys(e|ed|ing)|behaviour|judgement|labelled|modelled|recognis[a-z]*|summaris[a-z]*|standardis[a-z]*|organis[a-z]*)\\b", TT, perl = TRUE)); if (length(kb)) paste(sprintf("第 %d 行「%s」", kb, vapply(kb, function(i) regmatches(TT[i], regexpr("\\b(analys(e|ed|ing)|behaviour|judgement|labelled|modelled|recognis[a-z]*|summaris[a-z]*|standardis[a-z]*|organis[a-z]*)\\b", TT[i], perl = TRUE)), "")), collapse = "、") else "没有" }), "",
  "| 行号 | 结论 | 作者的理由（中文） | 英译（在线档案 A11） |", "|---|---|---|---|",
  sprintf("| %d | %s | %s | %s |", X$n, X$L, cl(X$M), cl(TT)))
stopifnot(all(inarc))
writeLines(L, OUT, useBytes = TRUE); stopifnot(file.copy(OUT, DST, overwrite = TRUE), md5(OUT) == md5(DST))
cat(sprintf("A11 bilingual: %d rows; in archive %d; %s\n", nrow(X), sum(inarc), md5(DST)))
