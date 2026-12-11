# ============================================================
# U25a 第 6.4 步（2026-10-21）：正文各部分词数（Abstract、Introduction、Methods、Results、Discussion），不含参考文献与表格
# 计数规则：去掉 Markdown 表格行（以 | 开头）、标题行、上标引文号、图片与 Markdown 记号后，按「字母数字串（含撇号）」计词，与 build_v3.py 的近似统计相同
# Discussion 计到 Limitations／Conclusions 小节之前（若它们是二级标题则分别另计）
# ============================================================
s <- rawToChar(readBin("manuscript/manuscript.md", "raw", file.size("manuscript/manuscript.md"))); Encoding(s) <- "UTF-8"
L <- strsplit(gsub("\r\n", "\n", s, fixed = TRUE), "\n", fixed = TRUE)[[1]]
h2 <- grep("^## ", L); nm <- sub("^## ", "", L[h2]); end <- c(h2[-1] - 1, length(L))
wc <- function(x) { x <- x[!grepl("^\\s*\\|", x) & !grepl("^#", x)]; x <- gsub("<sup>[^<]*</sup>", " ", x); x <- gsub("!\\[[^]]*\\]\\([^)]*\\)", " ", x)
  sum(lengths(regmatches(x, gregexpr("[A-Za-z0-9]+(?:['’][A-Za-z]+)?", x, perl = TRUE)))) }
res <- data.frame(section = nm, words = vapply(seq_along(h2), function(i) wc(L[(h2[i] + 1):end[i]]), 0))
print(res, row.names = FALSE)
main <- c("Abstract", "Introduction", "Methods", "Results", "Discussion")
cat("正文主体（Introduction + Methods + Results + Discussion）：", sum(res$words[res$section %in% main[-1]]), "\n")
