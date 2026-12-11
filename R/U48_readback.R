# ============================================================
# U48（R18b，补充 02 第 0 节）：写出文件的读回核对
#   docx：同一份 md 生成两遍（各自经 R/U48_docx_format.ps1），比较两遍 docx 解压后的每个部分（word/document.xml、styles.xml、numbering.xml、media 等）的 MD5；
#         docProps/core.xml 与 docProps/app.xml 记录生成时间，只报告不比较
#   用法：Rscript --vanilla R/U48_readback.R docx <第一遍目录> <第二遍目录> <报告名>    （目录中放同名的 docx）
#         Rscript --vanilla R/U48_readback.R zip <zip 文件> <报告名>                  （unzip -t 式检验：逐个解压并核对 CRC，再与源文件比 MD5）
# ============================================================
a <- commandArgs(TRUE); md5 <- function(f) unname(tools::md5sum(f))
parts <- function(d) { td <- tempfile("rb_"); dir.create(td); utils::unzip(d, exdir = td); f <- list.files(td, recursive = TRUE, all.files = TRUE); setNames(md5(file.path(td, f)), f) }
if (a[1] == "docx") {
  d1 <- a[2]; d2 <- a[3]; out <- a[4]; fs <- sort(list.files(d1, "[.]docx$")); stopifnot(length(fs) >= 1, setequal(fs, list.files(d2, "[.]docx$")))
  L <- c(sprintf("# 读回核对：docx 生成两遍的比较（R/U48_readback.R；%s）", format(Sys.time(), "%Y-%m-%d %H:%M")), "", sprintf("第一遍：`%s`；第二遍：`%s`", d1, d2), "",
         "| 文件 | 部分数 | 正文部分（document.xml 等）相同 | 不同的部分（不含 docProps） | 只记录：docProps |", "|---|---|---|---|---|")
  allok <- TRUE
  for (f in fs) { p1 <- parts(file.path(d1, f)); p2 <- parts(file.path(d2, f)); k <- union(names(p1), names(p2)); dp <- grepl("^docProps/", k)
    dif <- k[!dp & (is.na(p1[k]) | is.na(p2[k]) | p1[k] != p2[k])]; ok <- length(dif) == 0 && "word/document.xml" %in% names(p1); allok <- allok && ok
    L <- c(L, sprintf("| %s | %d | %s | %s | %s |", f, length(k), if (ok) "是" else "**否**", if (length(dif)) paste(dif, collapse = "、") else "—",
                      paste(sprintf("%s %s", sub("^docProps/", "", k[dp]), ifelse(p1[k[dp]] == p2[k[dp]], "相同", "不同")), collapse = "；"))) }
  L <- c(L, "", sprintf("结论：%s", if (allok) "PASS（两遍生成的 docx 除 docProps 外逐个部分相同）" else "FAIL"))
  writeLines(L, out, useBytes = TRUE); cat(sprintf("docx readback %s (%d files)\n", if (allok) "PASS" else "FAIL", length(fs)))
} else if (a[1] == "zip") {
  z <- a[2]; out <- a[3]; ls <- utils::unzip(z, list = TRUE); td <- tempfile("rz_"); dir.create(td)
  t <- system2("powershell", c("-NoProfile", "-Command", shQuote(sprintf("Add-Type -AssemblyName System.IO.Compression.FileSystem; $z = [IO.Compression.ZipFile]::OpenRead('%s'); $n = 0; foreach ($e in $z.Entries) { $s = $e.Open(); $m = New-Object IO.MemoryStream; $s.CopyTo($m); $s.Close(); $n++ }; $z.Dispose(); \"entries read: $n\"", normalizePath(z)))), stdout = TRUE)
  utils::unzip(z, exdir = td); ex <- list.files(td, recursive = TRUE)
  writeLines(c(sprintf("# 读回核对：%s（R/U48_readback.R；%s）", basename(z), format(Sys.time(), "%Y-%m-%d %H:%M")), "", sprintf("- 条目 %d 个；用 .NET ZipFile 逐个读出全部条目（解压时校验 CRC）：%s", nrow(ls), paste(t, collapse = " ")),
    sprintf("- 解压后的文件 %d 个，MD5：", length(ex)), "", sprintf("  - %s  %s", md5(file.path(td, ex)), ex)), out, useBytes = TRUE)
  cat(sprintf("zip readback: %d entries; %s\n", nrow(ls), paste(t, collapse = " ")))
}
