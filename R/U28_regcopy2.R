# ============================================================
# U28 登记用文件（OSF v3.0 §7 第 3 步「Registration copy」）第 2 版：方案正文 + 附录 A–E → protocol/registration/OSF_protocol_v3.0_registration_copy.{md,html,pdf}
#   冻结之后新增；R/U28_regcopy.R 是冻结文件（附录 E 列有它的哈希），不改。与它相比只改五处，都只影响登记用文件的排版与报告，不涉及分析：
#   1. 各部分之间不再插入「\newpage」：pandoc 关闭了 raw_tex，它在 PDF 中成为字面文字；每部分都以一级标题开头，由 CSS 在一级标题前分页
#   2. 用 pagetitle 代替 title：title 会在第 1 页另生成一个与方案正文一级标题重复的标题块
#   3. 页数按字节匹配 /Type /Page 并断言等于页树根的 /Count：第 1 版在二进制内容上做正则匹配，遇到非 UTF-8 字节时匹配失败、报 1 页
#   4. 读入格式加 lists_without_preceding_blankline：方案原文的列表紧接在段落之后（没有空行），pandoc 的 markdown 默认把它们并进上一段
#   5. 代码块（附录 A、B 的代码原文）自动换行、不裁剪：pandoc 的代码高亮样式在屏幕上设为不换行并裁掉溢出部分
#   登记用文件 r3（U28b，2026-10-22，在 v3-prereal-freeze-r2 之前修改，作者确认）只改排版：
#   6. 每页页脚「Page x of y」：用 CSS 的 @page 页边距区域；Chrome 自带的页眉页脚仍然关闭（--no-pdf-header-footer），所以页眉页脚里没有本机路径或文件名
#   7. 表格行不跨页（tr、th、td 的 break-inside: avoid），表头在续页重复（thead 为 table-header-group）
#   另：方案按 §9 所记修订后，断言的方案 MD5 改为 75d246995ae832be0421c96b4f201829
#   Markdown → HTML：RStudio 自带的 pandoc；HTML → PDF：Chrome 无头模式打印（本机没有 LaTeX）
#   输出 PDF 的页数与 SHA-256 写到 protocol/registration/registration_copy_info.txt
# ============================================================
source("config.R")
suppressPackageStartupMessages(library(digest))
OD <- "protocol/registration"; dir.create(OD, showWarnings = FALSE)
# 附录 C：作者提供的 protocol/appendix_C_fallback.md，原样放入，不改文字（MPOG 页面要求登录，无法存档）。原 MD5 44a9a6641dd5e5e95cdf145e1c464e9b；
#   2026-10-22 标题更正为「(text record)」（Claude，只涉及文档），MD5 96e6bbfae2e9af6ce628e654afb1daec
parts <- c("protocol/OSF_protocol_v3.0_registration.md", "protocol/appendix/Appendix_A.md", "protocol/appendix/Appendix_B.md", "protocol/appendix_C_fallback.md",
           "protocol/appendix/Appendix_D.md", "protocol/appendix/Appendix_E.md")
stopifnot(all(file.exists(parts)), unname(tools::md5sum("protocol/appendix_C_fallback.md")) == "96e6bbfae2e9af6ce628e654afb1daec",
          unname(tools::md5sum("protocol/OSF_protocol_v3.0_registration.md")) == "75d246995ae832be0421c96b4f201829")
txt <- lapply(parts, function(f) readLines(f, encoding = "UTF-8", warn = FALSE))
stopifnot(vapply(txt, function(x) grepl("^# ", x[nzchar(x)][1]), TRUE))             # 每部分以一级标题开头（CSS 在此分页）
fmd <- file.path(OD, "OSF_protocol_v3.0_registration_copy.md"); writeLines(unlist(lapply(txt, c, "")), fmd, useBytes = TRUE)
pandoc <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools/pandoc.exe"; stopifnot(file.exists(pandoc))
css <- file.path(OD, "print.css")
writeLines(c("body { font-family: 'Segoe UI', 'Microsoft YaHei', sans-serif; font-size: 10.5pt; line-height: 1.4; max-width: 100%; }",
             "table { border-collapse: collapse; font-size: 8.5pt; } th, td { border: 1px solid #999; padding: 2px 4px; vertical-align: top; }",
             "pre, code { font-family: Consolas, 'Microsoft YaHei', monospace; font-size: 7.5pt; white-space: pre-wrap; word-break: break-all; }",
             "div.sourceCode { overflow: visible !important; } pre > code.sourceCode, pre.sourceCode { white-space: pre-wrap !important; word-break: break-all; }",
             "h1 { page-break-before: always; } h1:first-of-type { page-break-before: avoid; }",
             "tr, th, td { page-break-inside: avoid; break-inside: avoid; } thead { display: table-header-group; }",
             '@page { size: A4; margin: 16mm 14mm 18mm 14mm; @bottom-center { content: "Page " counter(page) " of " counter(pages); font-family: "Segoe UI", sans-serif; font-size: 8.5pt; color: #555; } }'), css)
fhtml <- file.path(OD, "OSF_protocol_v3.0_registration_copy.html")
st <- system2(pandoc, c(shQuote(fmd), "-f", "markdown+lists_without_preceding_blankline-tex_math_dollars-raw_tex", "-t", "html5", "-s", "--metadata", shQuote("pagetitle=Supplementary protocol v3.0 (registration copy)"),
                        "--embed-resources", "--css", shQuote(css), "-o", shQuote(fhtml)), stdout = TRUE, stderr = TRUE)
stopifnot(file.exists(fhtml))
h <- readLines(fhtml, encoding = "UTF-8", warn = FALSE)
stopifnot(!any(grepl("newpage", h, fixed = TRUE)), sum(grepl("<h1", h, fixed = TRUE)) == length(parts), !any(grepl("^\\|", h)))   # 没有字面残留；每部分一个一级标题；表格都已转换
chrome <- "C:/Program Files/Google/Chrome/Application/chrome.exe"; fpdf <- normalizePath(file.path(OD, "OSF_protocol_v3.0_registration_copy.pdf"), mustWork = FALSE)
prof <- file.path(tempdir(), "chprof"); dir.create(prof, showWarnings = FALSE)
if (file.exists(fpdf)) file.remove(fpdf)
system2(chrome, c("--headless=new", "--disable-gpu", "--no-first-run", paste0("--user-data-dir=", shQuote(prof)), "--no-pdf-header-footer",
                  paste0("--print-to-pdf=", shQuote(fpdf)), shQuote(paste0("file:///", gsub("\\\\", "/", normalizePath(fhtml))))), stdout = FALSE, stderr = FALSE, timeout = 300)
stopifnot(file.exists(fpdf))
raw <- readBin(fpdf, "raw", file.size(fpdf)); s <- rawToChar(raw[raw != as.raw(0)]); Encoding(s) <- "bytes"   # PDF 是二进制，按字节匹配
pages <- sum(gregexpr("/Type\\s*/Page(?!s)", s, perl = TRUE, useBytes = TRUE)[[1]] > 0)
cnt <- max(as.integer(sub("/Count ", "", regmatches(s, gregexpr("/Count [0-9]+", s, useBytes = TRUE))[[1]], useBytes = TRUE)))
stopifnot(pages > 1, pages == cnt)                                                   # 页对象数 = 页树根的 /Count
info <- c(sprintf("file: %s", basename(fpdf)), sprintf("pages: %d", pages), sprintf("sha256: %s", digest(file = fpdf, algo = "sha256")),
          sprintf("source parts: %s", paste(parts, collapse = ", ")), "generated by: R/U28_regcopy2.R")
writeLines(info, file.path(OD, "registration_copy_info.txt")); cat(info, sep = "\n")
