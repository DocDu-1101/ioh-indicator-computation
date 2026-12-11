# ============================================================
# U72（v18 试组装第 5 步；由 R/U72_archive.R 读入）：在线档案 A11 = U70 决定一览 v3 英文版（manuscript/v4_input/U70_Claude_decisions_author_review_v3_en.md，tag u70-r1）的两组表，
#   填入已签名的作者复核表 v11（manuscript/submission/10_records_internal/U70_作者复核表_v11_已签名_20261112.xlsx，「复核表」页）的复核日期（J）、复核者（K）、结论（L）、理由（M）与复核时是否已看到相关结果（N）
#   （改动稿 S-9 补 2 第 3 版：J、L、M 列；K、N 两列也是作者填写的，一并写入；Claude 的再核对 T、U 列与 O–S 列不进 A11）
#   理由由 Claude Code 译成英文（manuscript/_v18_build/U72_A11_reasons_en.md），待作者核对；复核者写 "First author"；结论：接受 → Accept，修改 → Modify；是 → Yes
#   断言：工作簿 MD5；108 行，# 为 1–108 各一次；K 列只有一个值；L 只有接受、修改（82、26），与 A14.5 相同；英文表 108 行的复核各格原为空；译文 108 条
#   只读：工作簿解压到 R 的临时目录后按 XML 读取，不写回
# ============================================================
local({
  rdx <- function(f) { x <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(x) <- "UTF-8"; x }
  unent <- function(t) gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", gsub("&quot;", "\"", gsub("&apos;", "'", t, fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE)
  stopifnot(tolower(unname(tools::md5sum(FX))) == "ecac40a7bd8f4dcb71b9aad39d05f9cf")
  td <- tempfile("u72x_"); dir.create(td); utils::unzip(FX, files = c("xl/sharedStrings.xml", "xl/worksheets/sheet2.xml", "xl/workbook.xml"), exdir = td)
  stopifnot(grepl("<sheet name=\"复核表\" sheetId=\"2\"", rdx(file.path(td, "xl", "workbook.xml")), fixed = TRUE))
  ss <- rdx(file.path(td, "xl", "sharedStrings.xml")); si <- regmatches(ss, gregexpr("(?s)<si>.*?</si>", ss, perl = TRUE))[[1]]
  SI <- vapply(si, function(s) unent(paste(sub("(?s)^<t[^>]*>(.*)</t>$", "\\1", regmatches(s, gregexpr("(?s)<t[^>]*>.*?</t>", s, perl = TRUE))[[1]], perl = TRUE), collapse = "")), "", USE.NAMES = FALSE)
  sh <- rdx(file.path(td, "xl", "worksheets", "sheet2.xml")); rows <- regmatches(sh, gregexpr("(?s)<row [^>]*>.*?</row>", sh, perl = TRUE))[[1]]
  cellv <- function(r) { cs <- regmatches(r, gregexpr("(?s)<c r=\"[A-Z]+[0-9]+\"[^>]*?(?:/>|>.*?</c>)", r, perl = TRUE))[[1]]; v <- list()
    for (c in cs) { col <- sub("^<c r=\"([A-Z]+)[0-9]+\".*$", "\\1", c, perl = TRUE); x <- ""
      if (grepl("<v>", c, fixed = TRUE)) x <- sub("(?s)^.*<v>(.*?)</v>.*$", "\\1", c, perl = TRUE)
      if (grepl("t=\"s\"", sub(">.*$", "", c), fixed = TRUE)) x <- SI[as.integer(x) + 1L] else if (grepl("<is>", c, fixed = TRUE)) x <- unent(sub("(?s)^.*<t[^>]*>(.*?)</t>.*$", "\\1", c, perl = TRUE))
      v[[col]] <- x }; v }
  V <- lapply(rows, cellv); stopifnot(V[[1]][["A"]] == "#", V[[1]][["J"]] == "复核日期", V[[1]][["K"]] == "复核者", V[[1]][["L"]] == "结论", V[[1]][["M"]] == "理由", V[[1]][["N"]] == "复核时是否已看到相关结果")
  V <- V[-1]; g <- function(k) vapply(V, function(z) if (is.null(z[[k]])) "" else z[[k]], "")
  X <- data.frame(n = as.integer(g("A")), J = g("J"), K = g("K"), L = g("L"), M = g("M"), N = g("N"), stringsAsFactors = FALSE)
  stopifnot(nrow(X) == 108, setequal(X$n, 1:108), !anyDuplicated(X$n), length(unique(X$K)) == 1, all(grepl("^2026-11-(09|12)$", X$J)), all(X$L %in% c("接受", "修改")), all(X$N == "是"), all(nzchar(X$M)))
  NL <- table(X$L); stopifnot(NL[["接受"]] == 82, NL[["修改"]] == 26)
  TRF <- file.path("manuscript", "_v18_build", "U72_A11_reasons_en.md"); T <- readLines(TRF, encoding = "UTF-8", warn = FALSE); T <- T[grepl("^[0-9]+\\. ", T)]
  TN <- as.integer(sub("^([0-9]+)\\. .*$", "\\1", T)); TT <- sub("^[0-9]+\\. ", "", T); stopifnot(identical(TN, 1:108), !any(grepl(HANX, TT)), !any(grepl("|", TT, fixed = TRUE)))
  E <- readLines(file.path("manuscript", "v4_input", "U70_Claude_decisions_author_review_v3_en.md"), encoding = "UTF-8", warn = FALSE)
  stopifnot(unname(tools::md5sum(file.path("manuscript", "v4_input", "U70_Claude_decisions_author_review_v3_en.md"))) == "4476fb03d2a37a10a3b349f779d831b4",
    system2("git", c("diff", "--quiet", "u70-r1", "--", "manuscript/v4_input/U70_Claude_decisions_author_review_v3_en.md")) == 0)
  g1 <- which(E == "## Group one: decisions affecting the registered analyses or the main results"); g2 <- which(E == "## Group two: decisions concerning only procedures, checks, software environment and manuscript layout")
  g3 <- which(E == "## Section three: counts"); g4 <- which(startsWith(E, "## Section four")); stopifnot(length(g1) == 1, length(g2) == 1, length(g3) == 1, length(g4) == 1, g1 < g2, g2 < g3, g3 < g4)
  B <- E[g1:(g3 - 1)]; RX <- "^\\| ([0-9]+) \\|"; rr <- grep(RX, B); stopifnot(length(rr) == 108)
  for (i in rr) { n <- as.integer(sub(paste0(RX, ".*$"), "\\1", B[i])); x <- X[X$n == n, ]; stopifnot(grepl("\\|( *\\|){5}$", B[i]))
    B[i] <- sub("\\|( *\\|){5}$", sprintf("| %s | First author | %s | %s | %s |", x$J, if (x$L == "接受") "Accept" else "Modify", TT[n], if (x$N == "是") "Yes" else "No"), B[i]) }
  B <- sub("^## ", "### ", B)
  CNT <- E[g3:(g4 - 1)]; CNT <- CNT[seq_len(max(which(startsWith(CNT, "| Total |"))))]; CNT[1] <- "### Counts"
  INTRO <- c("[v18：A11 由 Claude Code 照 U70 v11（已签名，2026-11-12）「复核表」页的 J、K、L、M、N 列写入；理由由中文译成英文，复核者写 First author；待作者核对译文]", "",
    paste("This section reproduces the log of the decisions made or proposed by the AI tools (U70, table v3, 108 entries; English version, tag u70-r1) with the first author's post hoc review from the signed review table (version 11, 12 November 2026):",
      "review date, reviewer, conclusion, reason (translated from the Chinese original) and whether the related results had been seen at review. The first author reviewed all 108 entries after the analyses: on 9 November 2026 the first author recorded a judgment on each, with ChatGPT assisting in drafting,",
      "and on 12 November 2026 resolved the seven entries first marked as having insufficient evidence (A14.5). Conclusions: accept 82, modify 26, reject 0. The column \"Author approval\" of the table was not used. The dates and content of the original decisions are unchanged."), "")
  A11_EN <<- c(INTRO, B, CNT)
  stopifnot(!any(grepl(HANX, A11_EN[-1])))
  A11_INFO <<- list(n = nrow(X), L = c(accept = NL[["接受"]], modify = NL[["修改"]]), dates = table(X$J), xlsx_md5 = "ecac40a7bd8f4dcb71b9aad39d05f9cf")
})
