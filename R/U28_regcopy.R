# ============================================================
# U28 登记用文件（OSF v3.0 §7 第 3 步「Registration copy」）：方案正文 + 附录 A–E → protocol/registration/OSF_protocol_v3.0_registration_copy.{md,html,pdf}
#   Markdown → HTML：RStudio 自带的 pandoc；HTML → PDF：Chrome 无头模式打印（本机没有 LaTeX）
#   输出 PDF 的页数与 SHA-256 写到 protocol/registration/registration_copy_info.txt
# ============================================================
source("config.R")
suppressPackageStartupMessages(library(digest))
OD <- "protocol/registration"; dir.create(OD, showWarnings = FALSE)
# 附录 C：作者提供的 protocol/appendix_C_fallback.md，原样放入，不改文字（MD5 44a9a6641dd5e5e95cdf145e1c464e9b；MPOG 页面要求登录，无法存档）
parts <- c("protocol/OSF_protocol_v3.0_registration.md", "protocol/appendix/Appendix_A.md", "protocol/appendix/Appendix_B.md", "protocol/appendix_C_fallback.md",
           "protocol/appendix/Appendix_D.md", "protocol/appendix/Appendix_E.md")
stopifnot(all(file.exists(parts)), unname(tools::md5sum("protocol/appendix_C_fallback.md")) == "44a9a6641dd5e5e95cdf145e1c464e9b")
txt <- unlist(lapply(parts, function(f) c(readLines(f, encoding = "UTF-8", warn = FALSE), "", "\\newpage", "")))
fmd <- file.path(OD, "OSF_protocol_v3.0_registration_copy.md"); writeLines(txt, fmd, useBytes = TRUE)
pandoc <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools/pandoc.exe"; stopifnot(file.exists(pandoc))
css <- file.path(OD, "print.css")
writeLines(c("body { font-family: 'Segoe UI', 'Microsoft YaHei', sans-serif; font-size: 10.5pt; line-height: 1.4; max-width: 100%; }",
             "table { border-collapse: collapse; font-size: 8.5pt; } th, td { border: 1px solid #999; padding: 2px 4px; vertical-align: top; }",
             "pre, code { font-family: Consolas, 'Microsoft YaHei', monospace; font-size: 7.5pt; white-space: pre-wrap; word-break: break-all; }",
             "h1 { page-break-before: always; } h1:first-of-type { page-break-before: avoid; }", "@page { size: A4; margin: 16mm 14mm; }"), css)
fhtml <- file.path(OD, "OSF_protocol_v3.0_registration_copy.html")
st <- system2(pandoc, c(shQuote(fmd), "-f", "markdown-tex_math_dollars-raw_tex", "-t", "html5", "-s", "--metadata", shQuote("title=Supplementary protocol v3.0 (registration copy)"),
                        "--embed-resources", "--css", shQuote(css), "-o", shQuote(fhtml)), stdout = TRUE, stderr = TRUE)
stopifnot(file.exists(fhtml))
chrome <- "C:/Program Files/Google/Chrome/Application/chrome.exe"; fpdf <- normalizePath(file.path(OD, "OSF_protocol_v3.0_registration_copy.pdf"), mustWork = FALSE)
prof <- file.path(tempdir(), "chprof"); dir.create(prof, showWarnings = FALSE)
system2(chrome, c("--headless=new", "--disable-gpu", "--no-first-run", paste0("--user-data-dir=", shQuote(prof)), "--no-pdf-header-footer",
                  paste0("--print-to-pdf=", shQuote(fpdf)), shQuote(paste0("file:///", gsub("\\\\", "/", normalizePath(fhtml))))), stdout = FALSE, stderr = FALSE, timeout = 300)
stopifnot(file.exists(fpdf))
raw <- readBin(fpdf, "raw", file.size(fpdf)); s <- rawToChar(raw[raw != as.raw(0)])
pages <- length(gregexpr("/Type\\s*/Page[^s]", s, perl = TRUE)[[1]])
info <- c(sprintf("file: %s", basename(fpdf)), sprintf("pages: %d", pages), sprintf("sha256: %s", digest(file = fpdf, algo = "sha256")),
          sprintf("source parts: %s", paste(parts, collapse = ", ")))
writeLines(info, file.path(OD, "registration_copy_info.txt")); cat(info, sep = "\n")
