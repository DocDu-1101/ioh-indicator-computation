# ============================================================
# U25d 第 3 项：STROBE 与 RECORD 清单 → manuscript/for_review/STROBE_RECORD_checklist_v4.docx（中间文件 manuscript/_v4_build/STROBE_RECORD_checklist_v4.md）
#   条目与「Where addressed」取自补充材料 S2（转述的条目）。官方条目原文需要官方清单文件（下载须先问），按指令先不下载，用 S2 的转述，并记进 U25d 待决定
#   页码：在 Word 由最终 docx 导出的 PDF（manuscript/_v4_build/manuscript_v4.pdf、supplement_v4.pdf，与 manuscript_v4_20261024b.docx、supplement_v4_20261024b.docx 同一次生成）
#         中查每个位置的定位短语（节标题或该段开头的文字）所在的页；Figure 1–4 为单独的图文件，给出图注所在页
#   核对：每个定位短语在 PDF 中都恰好能找到（找不到即停止）；docx 由 pandoc（RStudio 自带）生成。运行：Rscript R/U25d_strobe_checklist.R
# ============================================================
suppressPackageStartupMessages(library(pdftools))
B <- file.path("manuscript", "_v4_build"); FR <- file.path("manuscript", "for_review")
stopifnot(identical(unname(tools::md5sum(file.path("manuscript", "manuscript_v4.docx"))), unname(tools::md5sum(file.path(FR, "manuscript_v4_20261024b.docx")))),
          file.info(file.path(B, "manuscript_v4.pdf"))$mtime >= file.info(file.path("manuscript", "manuscript_v4.docx"))$mtime - 600)
norm <- function(s) gsub("[[:space:]]+", " ", gsub("[‐‑–—−]", "-", s))
PM <- norm(gsub("\n *[0-9]+ ", "\n", pdf_text(file.path(B, "manuscript_v4.pdf")))); PS <- norm(gsub("\n *[0-9]+ ", "\n", pdf_text(file.path(B, "supplement_v4.pdf"))))   # 去掉行号
pg <- function(P, s) { k <- which(grepl(norm(s), P, fixed = TRUE)); if (!length(k)) stop("PDF 中找不到：", s); k[1] }
M <- function(lab, s) sprintf("%s, p. %d", lab, pg(PM, s)); S <- function(lab, s) sprintf("Supplement %s, p. %d", lab, pg(PS, s))
A <- list(
  title = M("Title page", "Measurement robustness and outcome validity"), abstract = M("Abstract", "Quality measures flag surgical cases"),
  intro12 = local({ a <- pg(PM, "Intraoperative hypotension is associated with organ injury"); b <- pg(PM, "A case-level indicator of this kind"); if (a == b) sprintf("Introduction, paragraphs 1–2, p. %d", a) else sprintf("Introduction, paragraphs 1–2, pp. %d–%d", a, b) }),
  intro3 = M("Introduction, paragraph 3", "In a discovery cohort, cumulative minutes below 65 mmHg were associate"),
  ethics = M("Methods, Ethics and registration", "Ethics and registration"), data = M("Methods, Data and cohorts", "Data and cohorts"),
  q1m = M("Methods, Q1", "Q1: the indicator under two sets of rules"), q2m = M("Methods, Q2", "Q2: reclassification and outcome"), q3m = M("Methods, Q3", "Q3: confirmatory hypotheses"),
  res1 = M("Results, first paragraph", "The confirmation cohort comprised 1,690 patients"),
  q1r = M("Results, Q1", "Q1: is the indicator measured consistently?"), q2r = M("Results, Q2", "Q2: do reclassified patients differ in outcome risk?"), q3r = M("Results, Q3", "Q3: do the findings"),
  disc1 = M("Discussion, paragraph 1", "An approximation of the written BP-03 rules changed few classifications"), limit = M("Discussion, limitations paragraph", "The study has limitations."),
  concl = M("Discussion, final paragraph", "In conclusion, the 15-minute indicator depended"), decl = M("Declarations", "Data availability:"),
  t1 = M("Table 1", "Table 1. Characteristics of the three cohorts"), t2 = M("Table 2", "Table 2. Agreement of the 15-minute indicator"),
  fig = M("Figure legends (Figs 1–4 are separate files)", "Figure 1. Study design and cohorts"),
  s1 = S("S1", "S1. Protocol deviations and post hoc decisions"), s3 = S("S3", "S3. Study history and integrity measures"), s41 = S("S4.1", "S4.1 Methods (draft v3a)"),
  s43 = S("S4.3", "S4.3 Analysed surgeries versus surgeries excluded"), s7 = S("S7", "S7. Confirmation cohort: Module C1, complete results"), s9 = S("S9", "S9. Module L: complete results"),
  s10 = S("S10", "S10. Power simulation for the confirmatory hypotheses"), s12 = S("S12", "S12. Codes and algorithms"), s13 = S("S13", "S13. Data-completeness audit"),
  s14 = S("S14", "S14. Variable sources and handling of missing"))
J <- function(...) paste(unlist(A[c(...)]), collapse = "; ")
PAGES <- c(J("title", "abstract", "data"), J("intro12"), J("intro3", "q3m"), J("ethics", "fig"), J("data", "res1", "fig"), J("data", "s12", "s41", "limit"), J("q1m", "q2m", "q3m", "s12"),
           J("q1m", "q3m", "s13", "s14"), J("ethics", "q3m", "s1", "s3"), J("q3m", "s10", "res1", "fig"), J("q1m", "q3m"), J("q2m", "q3m", "t1"), J("data", "q1m", "s12", "s13", "s14"),
           "Not applicable", J("res1", "fig", "s43"), J("t1"), J("res1", "t1"), J("q2r", "q3r", "fig"), J("q1r", "q2r", "q3r", "t2", "fig", "s7", "s9"), J("disc1"), J("limit"), J("concl"), J("limit"), J("decl", "s3"))
sp <- readLines(file.path("manuscript", "supplement_v4.md"), encoding = "UTF-8", warn = FALSE)
a <- which(sp == "| Item | Recommendation (abbreviated) | Where addressed (draft v4) |"); stopifnot(length(a) == 1)
rows <- sp[(a + 2):length(sp)]; rows <- rows[seq_len(which(!grepl("^[|]", rows))[1] - 1)]; stopifnot(length(rows) == length(PAGES))
cells <- lapply(strsplit(sub("^[|] *", "", sub(" *[|]$", "", rows)), " | ", fixed = TRUE), trimws); stopifnot(all(lengths(cells) == 3))
md <- c("---", "title: \"STROBE and RECORD checklist (draft v4)\"", "---", "",
  "Measurement robustness and outcome validity of the 15-minute intraoperative hypotension quality indicator: a registered study in two perioperative databases.", "",
  "Page numbers refer to manuscript_v4_20261024b.docx and supplement_v4_20261024b.docx (Word pagination). Figures 1–4 are supplied as separate files; their legends are listed after the tables in the manuscript.", "",
  "**Note for the authors:** the item wording below is the abbreviated wording of Supplementary Material S2, not the official checklist text. Before submission, transfer the page numbers to the official STROBE (cohort studies) and RECORD checklists (see the pending-decision file).", "",
  "| Item (STROBE / RECORD) | Recommendation (abbreviated) | Where addressed | Page |", "|---|---|---|---|",
  vapply(seq_along(rows), function(i) sprintf("| %s | %s | %s | %s |", cells[[i]][1], cells[[i]][2], cells[[i]][3], PAGES[i]), ""))
mdf <- file.path(B, "STROBE_RECORD_checklist_v4.md"); writeLines(md, mdf, useBytes = TRUE)
pandoc <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools/pandoc.exe"; stopifnot(file.exists(pandoc))
out <- file.path(FR, "STROBE_RECORD_checklist_v4.docx")
stopifnot(system2(pandoc, c(shQuote(mdf), "-f", "markdown+pipe_tables-smart", "-o", shQuote(out))) == 0, file.exists(out))
cat(sprintf("checklist: %d items; pages filled %d; written %s\n", length(rows), sum(PAGES != "Not applicable"), out))
