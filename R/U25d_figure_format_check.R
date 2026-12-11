# ============================================================
# U25d 第 3 项：Figure 1–4 输出格式核对 → output_safe/U25d_figure_format_check.md
#   PDF：pdftools::pdf_fonts（与 pdffonts 同一 poppler 库）列出每个字体与 embedded；每页文字与上一版（git HEAD 中由 pdf() 设备输出的版本）比较：
#        原样比较一次；再把上一版的两个编码问题归一后比较一次——pdf() 把连字符编码为 U+2212（减号），并因缺 Symbol 字形把「≥」印成「=」
#   PNG：与 git HEAD 中的上一版逐字节比较（内容不变）
#   TIFF：读文件头的 IFD——像素宽高、XResolution / YResolution（每英寸）、Compression（5 = LZW），宽高须为英寸尺寸 × 500
#   运行：Rscript R/U25d_figure_format_check.R
# ============================================================
suppressPackageStartupMessages(library(pdftools))
OD <- file.path("manuscript", "figures_v4"); md5 <- function(f) unname(tools::md5sum(f))
old <- function(f) { t <- tempfile(fileext = paste0(".", tools::file_ext(f))); system2("git", c("show", paste0("HEAD:", f)), stdout = t); t }
txt <- function(p) gsub("[[:space:]]+", " ", paste(pdf_text(p), collapse = " "))
MINUS <- intToUtf8(0x2212); GE <- intToUtf8(0x2265)
nrm <- function(s) gsub(GE, "=", gsub(MINUS, "-", s, fixed = TRUE), fixed = TRUE)
cnt <- function(s, ch) lengths(regmatches(s, gregexpr(ch, s, fixed = TRUE)))
tif_info <- function(f) { b <- readBin(f, "raw", file.info(f)$size); le <- identical(b[1:2], charToRaw("II"))
  u <- function(p, n) { v <- as.integer(b[p:(p + n - 1)]); if (!le) v <- rev(v); sum(v * 256^(seq_along(v) - 1)) }
  ifd <- u(5, 4) + 1; ne <- u(ifd, 2); tags <- list()
  for (k in seq_len(ne)) { e <- ifd + 2 + 12 * (k - 1); tag <- u(e, 2); typ <- u(e + 2, 2); val <- if (typ == 3) u(e + 8, 2) else u(e + 8, 4)
    if (typ == 5) { p <- val + 1; val <- u(p, 4) / u(p + 4, 4) }; tags[[as.character(tag)]] <- val }
  list(w = tags[["256"]], h = tags[["257"]], comp = tags[["259"]], xres = tags[["282"]], yres = tags[["283"]], unit = tags[["296"]]) }
SIZE <- list(Figure1 = c(9, 9.5), Figure2 = c(9, 4.2), Figure3 = c(9, 4.6), Figure4 = c(9, 7.5))
R <- do.call(rbind, lapply(names(SIZE), function(n) { p <- file.path(OD, paste0(n, ".pdf")); g <- file.path(OD, paste0(n, ".png")); t <- file.path(OD, paste0(n, ".tif"))
  ft <- pdf_fonts(p); tn <- txt(p); to <- txt(old(p)); ti <- tif_info(t); want <- round(SIZE[[n]] * 500)
  data.frame(fig = n, fonts = paste(unique(ft$name), collapse = "、"), n_fonts = nrow(ft), embedded = all(ft$embedded), text_raw = identical(tn, to), text_same = identical(nrm(tn), nrm(to)),
             old_minus = cnt(to, MINUS), old_eq_for_ge = cnt(tn, GE), png_same = md5(g) == md5(old(g)), tif_px = sprintf("%d × %d", ti$w, ti$h), tif_px_ok = ti$w == want[1] && ti$h == want[2],
             tif_dpi = sprintf("%g × %g", ti$xres, ti$yres), tif_dpi_ok = isTRUE(ti$xres == 500 && ti$yres == 500 && ti$unit == 2), tif_lzw = isTRUE(ti$comp == 5), stringsAsFactors = FALSE) }))
ok <- all(R$embedded, R$text_same, R$png_same, R$tif_px_ok, R$tif_dpi_ok, R$tif_lzw)
yn <- function(v) ifelse(v, "是", "**否**")
F3 <- file.path(OD, paste0(rep(names(SIZE), each = 3), c(".pdf", ".png", ".tif")))
L <- c("# U25d：Figure 1–4 输出格式核对", "", sprintf("生成时间：%s。脚本 `R/U25d_figure_format_check.R`；图由 `R/U25d_figures.R` 输出（PDF 用 cairo_pdf，另出 TIFF 500 dpi、LZW）。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  "| 图 | PDF 字体 | 字体全部嵌入 | PDF 文字与上一版相同（原样 / 归一后） | 上一版的 U+2212 连字符 / 新版的 ≥ | PNG 与上一版逐字节相同 | TIFF 像素（应为英寸 × 500） | TIFF 分辨率（dpi） | TIFF LZW 压缩 |",
  "|---|---|---|---|---|---|---|---|---|",
  sprintf("| %s | %s（%d 个） | %s | %s / %s | %d / %d | %s | %s（%s） | %s（%s） | %s |", R$fig, R$fonts, R$n_fonts, yn(R$embedded), ifelse(R$text_raw, "是", "否"), yn(R$text_same), R$old_minus, R$old_eq_for_ge,
          yn(R$png_same), R$tif_px, yn(R$tif_px_ok), R$tif_dpi, yn(R$tif_dpi_ok), yn(R$tif_lzw)), "",
  paste("说明：上一版 PDF 由 pdf() 设备输出，字体（Helvetica）没有嵌入；cairo_pdf 把实际用到的字体子集（ArialMT）嵌入 PDF。原样比较不同，只因上一版的两个编码问题：",
        "连字符被编码为 U+2212（减号）；「≥」因 pdf() 缺 Symbol 字形被印成「=」（上一版 PDF 中的 ≥18、≥2、≥15-min 显示为 =18、=2、=15-min；PNG 一直是正确的 ≥，新版 PDF 也已正确）。",
        "把这两类字符归一后，每张图的文字完全相同；图中数值由 V8d 另行核对。"), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "", "被核对文件：", sprintf("MD5 %s %s", md5(F3), F3))
writeLines(L, file.path("output_safe", "U25d_figure_format_check.md"), useBytes = TRUE)
print(R[, c("fig", "embedded", "text_raw", "text_same", "old_minus", "old_eq_for_ge", "png_same", "tif_px_ok", "tif_dpi_ok", "tif_lzw")])
