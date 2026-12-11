# ============================================================
# U28b 附录 E（2026-10-22，作者确认的写法）：用冻结的 R/U28_appendixE.R 从 tag v3-prereal-freeze-r2 重新生成 protocol/appendix/Appendix_E.md
#   R/U28_appendixE.R 是附录 E 所列的冻结文件，不改；这里读入它的代码，运行前只替换两个常量：
#     TAG：v3-prereal-freeze → v3-prereal-freeze-r2
#     冻结提交中方案文件的 MD5：893fa6ddcf3932190a55c39aef724060 → 75d246995ae832be0421c96b4f201829（方案按 §9 所记修订之后）
#   其余代码（文件清单的展开、哈希的算法、演练状态的核对、附录 E 的文字）原样执行；不读取任何数据
# ============================================================
src <- readLines("R/U28_appendixE.R", encoding = "UTF-8", warn = FALSE)
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); stopifnot(length(i) == 1); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- rep1(src, 'TAG <- "v3-prereal-freeze"', 'TAG <- "v3-prereal-freeze-r2"')
src <- rep1(src, '"893fa6ddcf3932190a55c39aef724060"', '"75d246995ae832be0421c96b4f201829"')
eval(parse(text = src, encoding = "UTF-8"), envir = globalenv())
