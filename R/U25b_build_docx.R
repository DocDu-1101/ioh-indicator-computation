# ============================================================
# U25b 第 7 步：manuscript/manuscript_v4.md、supplement_v4.md → manuscript/manuscript_v4.docx、supplement_v4.docx（pandoc，RStudio 自带）
#   做法同 08_build_docx.R（R0 已跟踪文件，不修改）：HTML 上标转 pandoc 上标、管道表按内容设列宽、加粗标签行各自成段；字体、行距、行号由
#   R/U25b_docx_format.ps1 后处理，表格、页码、页数与 PDF 由 R/U25b_docx_word.ps1（Word）完成，核对由 R/U25b_docx_check.R 完成
#   正文（BJA 格式）：参考文献移到 Table 1 之前（顺序：…Declarations → References → Table 1 → Table 2 → Figure legends）；图不嵌入（另附
#     manuscript/figures_v4/Figure1–4）；摘要、引言、参考文献、每张表与图注各从新页开始；分节用的「---」不输出；表注各自成段
#   补充材料：图片路径改为绝对路径（图在各自图注之后，同 v3）；表注各自成段
#   只改排版，不改任何文字与数字；中间文件写入 manuscript/_v4_build/
# ============================================================
#   运行：Rscript --vanilla R/U25b_build_docx.R（只用 base R，直接调用 pandoc 程序，不载入 renv 与 rmarkdown：本机载包时反复出现环境错误）
pandoc <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools/pandoc.exe"
if (!file.exists(pandoc)) stop("找不到 pandoc：", pandoc)
MS <- "manuscript"; B <- file.path(MS, "_v4_build"); dir.create(B, showWarnings = FALSE)
proj <- normalizePath(".", winslash = "/")
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
# 原文中会被 pandoc 当作语法的字符先转义（代码块与行内代码除外），再把 HTML 上标转为 pandoc 上标；pandoc 关闭会改动文字的扩展（见下方 FROM）：
#   「^」（否则两个 ^ 之间成为上标）；<sup> 以外的「<」（否则如 <时间> 被当作 HTML 标签丢掉）；段首或列表项开头的「(a) 」（否则成为自动编号，字母不在正文中）；
#   「_」（否则两个下划线之间成为斜体、下划线丢失）
#   「*」：只有成对的斜体标记（前为空白、行首或左括号，后接非空白；配对的「*」后为空白、行尾或英文标点）与「**」保留，其余单个星号是文字（如 U24_*、*.R、1.090*）
EMPH <- "(?<![^\\s(])\\*(?=[^\\s*])[^*]*?(?<=[^\\s*])\\*(?![^\\s.,;:)\\]])"
esc_star <- function(s) { s <- gsub("**", "\001", s, fixed = TRUE); m <- gregexpr(EMPH, s, perl = TRUE)[[1]]
  if (m[1] > 0) for (q in seq_along(m)) { a <- m[q]; b <- a + attr(m, "match.length")[q] - 1; substr(s, a, a) <- "\002"; substr(s, b, b) <- "\002" }
  s <- gsub("*", "\\*", s, fixed = TRUE); s <- gsub("\002", "*", s, fixed = TRUE); gsub("\001", "**", s, fixed = TRUE) }
esc_md <- function(x) { f <- fence(x); x[!f] <- vapply(x[!f], function(l) { p <- strsplit(l, "`", fixed = TRUE)[[1]]; if (!length(p)) return(l)
  k <- seq(1, length(p), by = 2); p[k] <- gsub("^", "\\^", p[k], fixed = TRUE); p[k] <- gsub("<(?!/?sup>)", "\\\\<", p[k], perl = TRUE)
  if (!startsWith(l, "![")) p[k] <- gsub("_", "\\_", p[k], fixed = TRUE)          # 下划线都是文字（文件名等），不作斜体标记（如「_E3.png、_E3.csv」）
  p[k] <- vapply(p[k], esc_star, "", USE.NAMES = FALSE)
  p[1] <- sub("^((?:[-*+] )?)\\(([A-Za-z])\\) ", "\\1\\\\(\\2) ", p[1], perl = TRUE)
  out <- paste(p, collapse = "`"); if (endsWith(l, "`")) paste0(out, "`") else out }, "", USE.NAMES = FALSE); x }
sup <- function(x) gsub("<sup>([^<]+)</sup>", "^\\1^", esc_md(x))
FROM <- paste0("markdown+pipe_tables+superscript+raw_attribute",
               "-smart-tex_math_dollars-raw_tex-latex_macros-subscript-strikeout-citations-example_lists")   # 不做智能引号与破折号，不解析 $…$、\命令、~下标~、@引用
PB <- c("", "```{=openxml}", '<w:p><w:r><w:br w:type="page"/></w:r></w:p>', "```", "")          # 分页
fix_widths <- function(x) {                                                                       # 同 08_build_docx.R
  is_sep <- grepl("^\\|( *:?-+:? *\\|)+ *$", x)
  for (i in which(is_sep)) {
    j0 <- i - 1; j1 <- i + 1
    while (j1 <= length(x) && startsWith(x[j1], "|")) j1 <- j1 + 1
    rows <- x[c(j0, (i + 1):(j1 - 1))]
    cells <- lapply(strsplit(sub("^\\|", "", sub("\\| *$", "", rows)), "\\|"), function(z) nchar(trimws(gsub("&nbsp;", " ", z))))
    k <- max(lengths(cells)); w <- sapply(seq_len(k), function(c) max(sapply(cells, function(z) if (c <= length(z)) z[c] else 0)))
    w <- pmax(6, pmin(w, 60))
    x[i] <- paste0("|", paste(strrep("-", round(w)), collapse = "|"), "|")
  }
  x
}
eq_widths <- function(x) {                                                                        # 正文的表：第一列按内容（上限 45），其余各列等宽（三个队列列宽相同）
  x <- fix_widths(x)
  for (i in which(grepl("^\\|( *:?-+:? *\\|)+ *$", x))) { w <- nchar(strsplit(sub("^\\|", "", sub("\\| *$", "", x[i])), "|", fixed = TRUE)[[1]])
    w <- c(min(w[1], 45), rep(min(max(w[-1]), 40), length(w) - 1)); x[i] <- paste0("|", paste(strrep("-", w), collapse = "|"), "|") }
  x
}
indent_rows <- function(x) sub("^[|] {3}(?=[^ |])", "| &nbsp;&nbsp;&nbsp;&nbsp;", x, perl = TRUE)   # 表中以两个空格开头的子项（如 Table 1 的 Female）保留缩进
fence <- function(x) cumsum(grepl("^```", x)) %% 2 == 1 | grepl("^```", x)
own_para <- function(x) {                                                                          # 加粗标签行、斜体表注各自成段（代码块外）
  f <- fence(x); hit <- !f & (grepl("^\\*\\*[A-Z][^*]*:\\*\\*", x) | grepl("^\\*[^* ].*\\*$", x))
  unlist(lapply(seq_along(x), function(i) if (hit[i]) c(x[i], "") else x[i]))
}
# ---------- 正文 ----------
m <- rd(file.path(MS, "manuscript_v4.md")); m <- m[!grepl("^<!--", m)]
at <- function(h) { i <- which(m == h); if (length(i) != 1) stop("定位不唯一：", h); i }
r0 <- at("## References"); refs <- m[r0:length(m)]; m <- m[seq_len(r0 - 1)]
t1 <- at("## Table 1"); m <- c(m[seq_len(t1 - 1)], refs, "", m[t1:length(m)])                  # 参考文献移到 Table 1 之前
m <- m[m != "---"]                                                                                # 分节线不输出（以分页代替）
for (h in c("## Abstract", "## Introduction", "## References", "## Table 1", "## Table 2", "## Figure legends")) { i <- at(h); m <- append(m, PB, after = i - 1) }
stopifnot(!any(grepl("^!\\[", m)))                                                                # 正文不嵌入图
m <- indent_rows(own_para(m))
writeLines(sup(eq_widths(m)), file.path(B, "manuscript_v4_build.md"), useBytes = TRUE)
# ---------- 补充材料 ----------
s <- rd(file.path(MS, "supplement_v4.md"))
im <- grepl("^!\\[\\]\\(\\.\\./", s) & !fence(s)
s[im] <- sub("^!\\[\\]\\(\\.\\./", sprintf("![](%s/", proj), s[im])
miss <- sub("^!\\[\\]\\(([^)]+)\\).*$", "\\1", s[im]); miss <- miss[!file.exists(miss)]; if (length(miss)) stop("缺少图文件：", paste(miss, collapse = ", "))
s <- own_para(s)
writeLines(sup(fix_widths(s)), file.path(B, "supplement_v4_build.md"), useBytes = TRUE)
# ---------- pandoc ----------
for (nm in c("manuscript_v4", "supplement_v4")) {
  st <- system2(pandoc, c(shQuote(normalizePath(file.path(B, paste0(nm, "_build.md")), winslash = "/")), "--from", FROM, "--to", "docx",
                          "--resource-path", shQuote(proj), "--output", shQuote(file.path(proj, MS, paste0(nm, ".docx")))))
  if (st != 0) stop("pandoc 出错：", nm)
  message("生成：", file.path(MS, paste0(nm, ".docx")))
}
message("pandoc ", system2(pandoc, "--version", stdout = TRUE)[1])
message(sprintf("supplement figures embedded: %d", sum(im)))
