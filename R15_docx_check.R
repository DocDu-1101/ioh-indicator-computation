# ============================================================
# 阶段 15：Word 文档核对（只读 manuscript/*.docx 与 *.md，不读患者数据）
#  - 每个图注段落之后紧接一张图片（正文 Figure 1–4，补充材料 Supplementary Figure S1–S5），图片数量正确
#  - docx 中图注文字与 markdown 源逐字一致
#  - 正文与补充材料中引用的 Figure / Supplementary Figure / Table / Supplementary Material 编号都存在
#  - 标题与各级标题样式为黑色
#  - 补充材料含 S1–S10 全部小节，S9 已展开为表格内容
# 输出：output_safe/R15_docx_check.txt；不通过时以非零状态退出
# ============================================================
source("config.R")
rep_ <- open_report(file.path(OUT_DIR, "R15_docx_check.txt")); w <- rep_$w
w("Word 文档核对（阶段 15）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
RES <- list()
ok <- function(id, desc, pass, detail = "") { RES[[length(RES) + 1]] <<- data.table(id = id, pass = isTRUE(pass))
  w(sprintf("[%s] %s  %s%s", if (isTRUE(pass)) "PASS" else "FAIL", id, desc, if (nzchar(detail)) paste0(" —— ", detail) else "")) }
xml_of <- function(docx, part) { td <- tempfile(); dir.create(td); unzip(docx, files = part, exdir = td)
  paste(readLines(file.path(td, part), warn = FALSE, encoding = "UTF-8"), collapse = "") }
paras <- function(x) {   # 段落：文字（合并 w:t）与是否含图片
  p <- regmatches(x, gregexpr("<w:p[ >].*?</w:p>", x, perl = TRUE))[[1]]
  txt <- vapply(p, function(s) { t <- regmatches(s, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", s, perl = TRUE))[[1]]
    t <- gsub("<[^>]+>", "", t); t <- gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", gsub("&quot;", "\"", t)))); paste(t, collapse = "") }, "")
  data.table(txt = unname(txt), img = grepl("<a:blip ", p))
}
md_plain <- function(s) { s <- gsub("\\*\\*", "", s); s <- gsub("<sup>([^<]+)</sup>", "\\1", s); s }
check_doc <- function(nm, keys) {
  docx <- file.path("manuscript", paste0(nm, ".docx"))
  x <- xml_of(docx, "word/document.xml"); P <- paras(x)
  md <- readLines(file.path("manuscript", paste0(nm, ".md")), encoding = "UTF-8", warn = FALSE)
  ok(paste0(nm, ".nimg"), sprintf("%s：图片数 = %d", nm, length(keys)), sum(P$img) == length(keys), sprintf("实际 %d", sum(P$img)))
  for (k in keys) {
    i <- which(startsWith(P$txt, paste0(k, ".")))
    nxt <- if (length(i) == 1) { j <- i + 1; while (j <= nrow(P) && !P$img[j] && !nzchar(trimws(P$txt[j]))) j <- j + 1; j } else NA
    ok(paste0(nm, ".", k), sprintf("%s：图注之后紧接图片", k), length(i) == 1 && !is.na(nxt) && nxt <= nrow(P) && P$img[nxt])
    src <- md_plain(md[startsWith(md, paste0("**", k, ".**"))])
    ok(paste0(nm, ".", k, ".txt"), sprintf("%s：docx 图注与 markdown 一致", k), length(i) == 1 && length(src) == 1 && trimws(P$txt[i]) == trimws(src))
  }
  st <- xml_of(docx, "word/styles.xml")
  hs <- regmatches(st, gregexpr('<w:style [^>]*>(?:(?!</w:style>).)*?<w:name w:val="(heading [1-6]|Title)"/?>.*?</w:style>', st, perl = TRUE))[[1]]
  ok(paste0(nm, ".color"), sprintf("%s：标题样式为黑色", nm), length(hs) > 0 && all(grepl('<w:color w:val="000000"', hs)), sprintf("%d 个标题样式", length(hs)))
  list(P = P, txt = paste(P$txt, collapse = "\n"))
}
M <- check_doc("manuscript", paste0("Figure ", 1:4))
S <- check_doc("supplement", paste0("Supplementary Figure S", 1:5))
# 交叉引用
refs <- function(t, pat) unique(regmatches(t, gregexpr(pat, t, perl = TRUE))[[1]])
all_txt <- paste(M$txt, S$txt)
fr <- refs(all_txt, "(?<!Supplementary )Figure [0-9]+"); sfr <- refs(all_txt, "Supplementary Figure S[0-9]+")
ok("xref.fig", "正文图引用均有图注", all(vapply(fr, function(f) any(startsWith(M$P$txt, paste0(f, "."))), TRUE)), paste(sort(fr), collapse = ", "))
ok("xref.sfig", "补充图引用均有图注", all(vapply(sfr, function(f) any(startsWith(S$P$txt, paste0(f, "."))), TRUE)), paste(sort(sfr), collapse = ", "))
tr <- refs(all_txt, "Table [0-9]+")
ok("xref.table", "表引用（Table 1、Table 2）在正文中都有对应表", all(vapply(tr, function(t) any(grepl(paste0("^", t, "[.:]"), M$P$txt)), TRUE)), paste(sort(tr), collapse = ", "))
smr <- refs(all_txt, "Supplementary Material S(10|[1-9])")   # 编号后可能紧跟上标引文号（如 S5 后的 18），只取 S1–S10
ok("xref.sm", "Supplementary Material 引用的小节在补充材料中存在",
   all(vapply(sub("Supplementary Material ", "", smr), function(s) any(startsWith(S$P$txt, paste0(s, ". "))), TRUE)), paste(sort(smr), collapse = ", "))
ok("sup.S9", "补充材料 S9 已展开（含变量表的表头）", grepl("Source table and field", S$txt, fixed = TRUE) && !grepl("See `supplement_S9_fields.md`", S$txt, fixed = TRUE) &&
     !grepl("See supplement_S9_fields.md", S$txt, fixed = TRUE))
ok("sup.S10", "补充材料含 S10 小节", any(startsWith(S$P$txt, "S10. ")))
# Table 1：9 pt，按内容定列宽后不超过页面可用宽度（08_docx_check.ps1 在 Word 中测量并写入 R15_table1_fit.txt）
tf <- file.path(OUT_DIR, "R15_table1_fit.txt")
tft <- if (file.exists(tf)) readLines(tf, warn = FALSE) else ""
ok("tab1.fit", "Table 1 为 9 pt 且单元格不换行（表宽 ≤ 可用宽度）；测量晚于本次 docx 构建",
   any(grepl("9 pt;.*fits without wrapping=True", tft)) && file.exists(tf) &&
     file.info(tf)$mtime >= file.info(file.path("manuscript", "_build", "manuscript_build.md"))$mtime, tft[1])
dx <- xml_of("manuscript/manuscript.docx", "word/document.xml")
ok("tab1.text", "Table 1 使用英式拼写与上标单位（Oesophageal、Anaemia、kg/m²）",
   grepl("Oesophageal", M$txt, fixed = TRUE) && grepl("Anaemia, n (%)", M$txt, fixed = TRUE) && !grepl("Esophageal|Anemia, n", M$txt) &&
     grepl("kg/m</w:t>.{0,300}?superscript.{0,200}?>2</w:t>", dx, perl = TRUE))
R <- rbindlist(RES)
w(sprintf("\n合计：%d 项；PASS %d；FAIL %d", nrow(R), sum(R$pass), sum(!R$pass)))
w("结论：", if (all(R$pass)) "PASS" else "FAIL")
rep_$close()
if (!all(R$pass)) quit(save = "no", status = 1)
