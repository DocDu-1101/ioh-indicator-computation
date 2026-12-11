# ============================================================
# U39 第 3 步：v8c 图的 PDF 只差元数据吗？（只用 R 的基础函数，不安装任何包）
#   U38b 中 ms-draft-v8c-pre 的复跑：8 个 PDF 与原文件不同（PNG、TIFF 相同）。这里把两边的 PDF 逐字节读入（readBin），
#   把下列元数据与随之变化的偏移量换成固定占位，再逐字节比较：
#     /CreationDate (D:…)、/ModDate (D:…)；字体子集前缀（/ABCDEF+ 六个大写字母加「+」）；
#     交叉引用表的偏移（xref 中的「0000012345 00000 n」行）与 startxref 的数值（日期或前缀长度不同时，后面对象的偏移随之移动）
#   规范化之后相同 = 只差元数据；仍不同的报告不同的字节数。不显示文件内容
#   用法：Rscript --vanilla R/U39_pdf_meta.R <原项目> <复跑克隆> → C:/mover/repro_20261027/U39_pdf_meta.tsv
# ============================================================
a <- commandArgs(TRUE); src <- a[1]; dest <- a[2]; D <- "manuscript/figures_v8c"
f <- list.files(file.path(dest, D), "[.]pdf$"); stopifnot(length(f) >= 1)
norm <- function(p) { r <- readBin(p, "raw", file.info(p)$size); r[r == as.raw(0)] <- as.raw(1)    # 把 NUL 换成 0x01，才能当作字符串做替换（两边同样处理）
  s <- rawToChar(r)
  s <- gsub("/CreationDate *\\(D:[^)]*\\)", "/CreationDate (D:X)", s, useBytes = TRUE)
  s <- gsub("/ModDate *\\(D:[^)]*\\)", "/ModDate (D:X)", s, useBytes = TRUE)
  s <- gsub("/[A-Z]{6}\\+", "/XXXXXX+", s, useBytes = TRUE)
  s <- gsub("[0-9]{10} [0-9]{5} ([nf])", "XREF \\1", s, useBytes = TRUE)
  gsub("startxref[\r\n]+[0-9]+", "startxref N", s, useBytes = TRUE) }
rows <- lapply(f, function(x) { ps <- file.path(src, D, x); pd <- file.path(dest, D, x)
  raw_same <- unname(tools::md5sum(ps)) == unname(tools::md5sum(pd))
  a1 <- norm(ps); a2 <- norm(pd); same <- identical(a1, a2)
  nb <- if (same) 0L else { b1 <- charToRaw(a1); b2 <- charToRaw(a2); n <- min(length(b1), length(b2)); sum(b1[seq_len(n)] != b2[seq_len(n)]) + abs(length(b1) - length(b2)) }
  data.frame(file = x, size_src = file.info(ps)$size, size_clone = file.info(pd)$size, byte_identical = raw_same, same_after_meta = same, bytes_still_different = nb) })
R <- do.call(rbind, rows)
write.table(R, "C:/mover/repro_20261027/U39_pdf_meta.tsv", sep = "\t", quote = FALSE, row.names = FALSE)
cat(sprintf("PDF: %d files; byte-identical %d; identical after removing metadata %d; still different %d\n", nrow(R), sum(R$byte_identical), sum(R$same_after_meta), sum(!R$same_after_meta)))
