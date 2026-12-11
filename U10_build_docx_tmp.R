# ============================================================
# U10 第 1 项：用 08_build_docx.R 生成一份临时 docx（不覆盖现有 manuscript/ 下的任何文件），与现有 manuscript.docx 比较文本
# 做法：读取 08_build_docx.R 的原代码，只替换两处输出路径（中间 md 目录、docx 输出位置）为 output_safe/U10_tmp/，其余原样执行
# 比较：两份 docx 的正文段落（含图注、标题）与表格单元格文字逐一比较（文字层面；格式由 08_docx_format.ps1 另行处理，不在比较范围）
# 输出：output_safe/U10_tmp/manuscript.docx、supplement.docx；output_safe/U10_tmp/U10_docx_compare.txt
# ============================================================
TMP <- file.path("output_safe", "U10_tmp"); dir.create(file.path(TMP, "_build"), showWarnings = FALSE, recursive = TRUE)
code <- readLines("08_build_docx.R", encoding = "UTF-8")
s1 <- 'MS <- "manuscript"; B <- file.path(MS, "_build"); dir.create(B, showWarnings = FALSE)'
s2 <- 'output = file.path(proj, MS, paste0(nm, ".docx")), options = c("--resource-path", proj))'
stopifnot(sum(grepl(s1, code, fixed = TRUE)) == 1, sum(grepl(s2, code, fixed = TRUE)) == 1)
code <- sub(s1, 'MS <- "manuscript"; B <- file.path("output_safe", "U10_tmp", "_build"); dir.create(B, showWarnings = FALSE)', code, fixed = TRUE)
code <- sub(s2, 'output = file.path(proj, "output_safe", "U10_tmp", paste0(nm, ".docx")), options = c("--resource-path", proj))', code, fixed = TRUE)
md5_before <- tools::md5sum(c("manuscript/manuscript.docx", "manuscript/supplement.docx", list.files("manuscript/_build", full.names = TRUE)))
eval(parse(text = code, encoding = "UTF-8"), envir = new.env())
md5_after <- tools::md5sum(names(md5_before))
stopifnot(identical(unname(md5_before), unname(md5_after)))      # manuscript/ 下的文件未被改动

source("U9_docx_text.R")
all_text <- function(f) { x <- docx_xml(f)
  ps <- regmatches(x, gregexpr("<w:p[ >].*?</w:p>", x, perl = TRUE))[[1]]
  # 取段落中全部文字（包括上标的引用编号）：两份 docx 的上标表示方式不同（现有文件经过格式后处理），只比较文字本身
  t <- vapply(ps, function(p) paste(unesc(gsub("<[^>]+>", "", regmatches(p, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", p, perl = TRUE))[[1]])), collapse = ""), "", USE.NAMES = FALSE)
  t[nzchar(trimws(t))] }
cmp <- function(nm) {
  a <- all_text(file.path("manuscript", paste0(nm, ".docx"))); b <- all_text(file.path(TMP, paste0(nm, ".docx")))
  same <- identical(a, b)
  d <- if (same) character() else { k <- seq_len(max(length(a), length(b))); i <- k[vapply(k, function(j) !identical(a[j], b[j]), logical(1))]
    sprintf("第 %d 段：现有「%s」｜临时「%s」", i, substr(a[i], 1, 200), substr(b[i], 1, 200)) }
  c(sprintf("%s.docx：现有 %d 段，临时 %d 段；文字%s", nm, length(a), length(b), if (same) "完全相同" else sprintf("有 %d 处不同", length(d))), head(d, 50))
}
out <- c(sprintf("U10 第 1 项：临时 docx 与现有 docx 的文字比较    %s", format(Sys.time(), "%Y-%m-%d %H:%M")),
         "临时 docx 由 08_build_docx.R 的原代码生成（只改输出路径），现有 manuscript/ 下的文件生成前后 MD5 不变。", cmp("manuscript"), cmp("supplement"))
writeLines(out, file.path(TMP, "U10_docx_compare.txt"))
cat(out, sep = "\n")
