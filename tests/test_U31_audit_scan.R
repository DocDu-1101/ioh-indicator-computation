# U31 第二部分：标识符扫描（R/U31_ai_audit.R 的 count_text）的单元测试，只用合成数据：转义后的数字、非 UTF-8 字节之后的内容、块边界；运行：Rscript --vanilla tests/test_U31_audit_scan.R
ex <- parse("R/U31_ai_audit.R", encoding = "UTF-8")
for (e in ex) if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% c("is_al", "hits_raw", "count_text", "hits_in")) eval(e)
IDS <- c("123456", "abc999x")
f <- tempfile(fileext = ".jsonl")
con <- file(f, "wb")
writeBin(charToRaw('{"t":"x\\n123456 and \\u4e2d123456? abc999X, 1234567, z123456"}\n'), con)   # 2 个 123456（\n 后、\u 后）+ abc999x = 3；1234567、z123456 不算
writeBin(as.raw(c(0xff, 0xfe, 0x20)), con)                                                    # 非 UTF-8 字节，之后的内容仍须扫描
writeBin(charToRaw(" 123456\n"), con); close(con)
r <- count_text(f); print(r); stopifnot(r[["hits"]] == 4, r[["lines"]] == 2)
# 块边界：用很小的块重复同一测试
body(count_text) <- parse(text = gsub("8e[+]?0?6", "7", deparse(body(count_text))))[[1]]
r2 <- count_text(f); print(r2); stopifnot(r2[["hits"]] == 4)
cat("scan unit test passed\n")
