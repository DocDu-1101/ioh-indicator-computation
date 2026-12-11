# ============================================================
# 第 8 步：生成供合作者审阅的 Word 版（manuscript.docx、supplement.docx）
# 用 RStudio 自带的 pandoc；字体、行距、行号由 08_docx_format.ps1 后处理设置
# ============================================================
pandoc_dir <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools"
Sys.setenv(RSTUDIO_PANDOC = pandoc_dir)
if (!rmarkdown::pandoc_available()) stop("找不到 pandoc：", pandoc_dir)

MS <- "manuscript"; B <- file.path(MS, "_build"); dir.create(B, showWarnings = FALSE)
proj <- normalizePath(".", winslash = "/")
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
img <- function(path, width = "6.3in") sprintf("![](%s/%s){width=%s}", proj, path, width)
sup <- function(x) gsub("<sup>([^<]+)</sup>", "^\\1^", x)          # HTML 上标转 pandoc 上标
drop_h1 <- function(x) x[!grepl("^# ", x)]
# 管道表的列宽：按每列最长内容设置分隔线的横杠数（pandoc 据此分配相对列宽），避免等宽列挤断文字
fix_widths <- function(x) {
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

# ---------- 正文 ----------
m <- rd(file.path(MS, "manuscript.md"))
m <- m[!grepl("^<!--", m)]
# Table 1 插在「Outcomes」小节之前（结果中首次提到 Table 1 的段落之后）
t1 <- rd(file.path(MS, "Table1.md"))
t1_caption <- sub("^# ", "", t1[grepl("^# ", t1)][1])
t1_block <- c("", paste0("**", t1_caption, "**"), "", drop_h1(t1)[-1], "")
res <- which(m == "## Results")[1]                          # 方法部分也有「### Outcomes」，只找结果部分的
pos <- res + which(m[(res + 1):length(m)] == "### Outcomes")[1]
m <- append(m, t1_block, after = pos - 1)
# 「**Authors:**」「**Ethics:**」等加粗标签行各自成段（markdown 相邻行会被合并）
m <- unlist(lapply(m, function(l) if (grepl("^\\*\\*[A-Z][^*]*:\\*\\*", l)) c(l, "") else l))
# 图：插在各自图注之后
figs <- c("**Figure 1.**" = "manuscript/figures/Figure1_flow.png|6.5in",
          "**Figure 2.**" = "output_safe/figures/Figure2_dose_response.png|3.35in",
          "**Figure 3.**" = "output_safe/figures/Figure3_forest.png|6.5in",
          "**Figure 4.**" = "output_safe/figures/Figure4_spec_curve.png|6.5in")
for (k in names(figs)) {
  i <- which(startsWith(m, k))[1]
  if (is.na(i)) stop("找不到图注：", k)
  pw <- strsplit(figs[[k]], "|", fixed = TRUE)[[1]]
  if (!file.exists(pw[1])) stop("缺少图文件：", pw[1])
  m <- append(m, c("", img(pw[1], pw[2]), ""), after = i)
}
writeLines(sup(fix_widths(m)), file.path(B, "manuscript_build.md"), useBytes = TRUE)

# ---------- 补充材料：S1–S10 合并，补充图在文末 ----------
s <- rd(file.path(MS, "supplement.md"))
section <- function(lines, head) { i <- which(startsWith(lines, head)); if (!length(i)) stop("缺少：", head); i }
replace_pointer <- function(lines, head, new_body) {
  i <- section(lines, head); j <- i + 1
  while (j <= length(lines) && !startsWith(lines[j], "## ")) j <- j + 1
  c(lines[seq_len(i)], "", new_body, "", if (j <= length(lines)) lines[j:length(lines)])
}
s <- replace_pointer(s, "## S2.", drop_h1(rd(file.path(MS, "supplement_S2_checklists.md"))))
sel <- rd(file.path(MS, "TableS_selection.md"))
s3_note <- s[section(s, "## S3.") + 2]                       # 保留原有的一句说明
s <- replace_pointer(s, "## S3.", c(s3_note, "", paste0("**", sub("^# ", "", sel[1]), "**"), drop_h1(sel)))
s <- replace_pointer(s, "## S7.", sub("^## S7\\.", "### S7.", drop_h1(rd(file.path(MS, "supplement_S7_codes.md")))))
s <- replace_pointer(s, "## S8.", drop_h1(rd(file.path(MS, "supplement_S8_coverage.md"))))
s <- replace_pointer(s, "## S9.", drop_h1(rd(file.path(MS, "supplement_S9_fields.md"))))
# 补充图：图注以 supplement.md「Supplementary figure captions」一节为准（阶段 15），图插在各自图注之后；
# 这一节移到文末（S10 之后），标题改为「Supplementary figures」
sfig <- c("**Supplementary Figure S1.**" = "output_safe/figures/FigureS1_calibration.png|3.35in",
          "**Supplementary Figure S2.**" = "output_safe/figures/FigureS2_spec_curve_grouped.png|6.5in",
          "**Supplementary Figure S3.**" = "output_safe/figures/FigureS3_dag.png|6.5in",
          "**Supplementary Figure S4.**" = "output_safe/figures/FigureS4_spline_extension.png|6.5in",
          "**Supplementary Figure S5.**" = "output_safe/figures/FigureS5_posthoc_forest.png|6.5in")
i0 <- section(s, "## Supplementary figure captions"); i1 <- i0 + 1
while (i1 <= length(s) && !startsWith(s[i1], "## ")) i1 <- i1 + 1
capsec <- s[(i0 + 1):(i1 - 1)]; s <- s[-(i0:(i1 - 1))]
for (k in names(sfig)) {
  j <- which(startsWith(capsec, k)); if (length(j) != 1) stop("找不到补充图注：", k)
  pw <- strsplit(sfig[[k]], "|", fixed = TRUE)[[1]]
  if (!file.exists(pw[1])) stop("缺少图文件：", pw[1])
  capsec <- append(capsec, c("", img(pw[1], pw[2]), ""), after = j)
}
s <- c(s, "", "## Supplementary figures", capsec)
writeLines(sup(fix_widths(s)), file.path(B, "supplement_build.md"), useBytes = TRUE)

for (nm in c("manuscript", "supplement")) {
  rmarkdown::pandoc_convert(normalizePath(file.path(B, paste0(nm, "_build.md"))), to = "docx",
                            from = "markdown+pipe_tables+superscript",
                            output = file.path(proj, MS, paste0(nm, ".docx")), options = c("--resource-path", proj))
  message("生成：", file.path(MS, paste0(nm, ".docx")))
}
