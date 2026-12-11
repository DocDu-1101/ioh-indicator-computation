# ============================================================
# U25d 第 3 项：Figure 1–4 重新输出 → manuscript/figures_v4/Figure1–4.png（不变）、.pdf（全部字体嵌入）、.tif（500 dpi，LZW 压缩）
#   读入 R/U25b_figures.R（不改），只替换保存函数 save_fig 的输出设备：PDF 由 pdf() 改为 cairo_pdf()（cairo 把用到的字体子集嵌入 PDF），
#   另加 tiff(res = 500, compression = "lzw")；作图代码、尺寸与 PNG（300 dpi）不变，图中数值与内容不变
#   u25d_fig_src() 供 R/U25d_v8d_check.R 复用同一套替换。运行：Rscript R/U25d_figures.R
# ============================================================
u25d_fig_src <- function(src) {
  a <- '  pdf(file.path(OD, paste0(name, ".pdf")), width = w, height = h); draw(); dev.off() }'
  b <- paste0('  cairo_pdf(file.path(OD, paste0(name, ".pdf")), width = w, height = h); draw(); dev.off()\n',
              '  tiff(file.path(OD, paste0(name, ".tif")), width = w, height = h, units = "in", res = 500, compression = "lzw"); draw(); dev.off() }')
  i <- grep(a, src, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：save_fig 的 pdf()"); src[i] <- sub(a, b, src[i], fixed = TRUE); src }
if (!exists("U25D_FIG_NO_RUN")) eval(parse(text = u25d_fig_src(readLines("R/U25b_figures.R", encoding = "UTF-8", warn = FALSE)), encoding = "UTF-8"))
