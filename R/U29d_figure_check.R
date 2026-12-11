# ============================================================
# U29d 第 0 项：作图改读 output_safe/vitaldb_flow_primary.csv 之后的 Figure 1–4 与上一版（git HEAD，U25d 输出）比较 → output_safe/U29d_figure_check.md
#   PNG、TIFF：逐字节；PDF：每页文字（cairo_pdf 每次写入新的生成时间，字节不同属正常）。运行：Rscript R/U29d_figure_check.R
# ============================================================
suppressPackageStartupMessages(library(pdftools))
OD <- file.path("manuscript", "figures_v4"); md5 <- function(f) unname(tools::md5sum(f))
old <- function(f) { t <- tempfile(fileext = paste0(".", tools::file_ext(f))); system2("git", c("show", paste0("HEAD:", f)), stdout = t); t }
R <- do.call(rbind, lapply(sprintf("Figure%d", 1:4), function(n) { f <- file.path(OD, paste0(n, c(".png", ".tif", ".pdf")))
  data.frame(fig = n, png = md5(f[1]) == md5(old(f[1])), tif = md5(f[2]) == md5(old(f[2])), pdf_text = identical(pdf_text(f[3]), pdf_text(old(f[3]))), fonts_embedded = all(pdf_fonts(f[3])$embedded)) }))
ok <- all(R$png, R$tif, R$pdf_text, R$fonts_embedded); yn <- function(v) ifelse(v, "是", "**否**")
writeLines(c("# U29d：Figure 1–4 改读 vitaldb_flow_primary.csv 后与上一版的比较", "", sprintf("生成时间：%s。图由 `R/U29d_figures.R` 输出；上一版为 git HEAD 中由 `R/U25d_figures.R` 输出的文件。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  "| 图 | PNG 逐字节相同 | TIFF 逐字节相同 | PDF 每页文字相同 | PDF 字体全部嵌入 |", "|---|---|---|---|---|", sprintf("| %s | %s | %s | %s | %s |", R$fig, yn(R$png), yn(R$tif), yn(R$pdf_text), yn(R$fonts_embedded)), "",
  sprintf("结论：%s（Figure 1 中 VitalDB 的数字与上一版逐像素相同）", if (ok) "PASS" else "FAIL")), file.path("output_safe", "U29d_figure_check.md"), useBytes = TRUE)
print(R)
