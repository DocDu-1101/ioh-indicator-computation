# ============================================================
# U25e 补充（STROBE 与 RECORD 官方清单，作者 2026-10-24 14:08 同意下载）：填写官方清单的「位置」栏
#   输入（manuscript/checklists/official/，来源与哈希见 SOURCES.md；外部文件只用 pdftools 与 XML 文本读取，不用 Word 打开）：
#     STROBE-checklist-v4-cohort.pdf：官方地址返回旧二进制 .doc，按补充文件第 2 节不打开、不转换，改用同页的 PDF；
#       条目原文逐字照录（本脚本逐条核对原文出现在 PDF 文字中），表格由本脚本重建 → STROBE_cohort_v5_completed.docx（pandoc）
#     RECORD Checklist.docx：只在两列「Location in manuscript where items are reported」中填字，表头前加一句说明，条目原文、编号与格式不改
#       → RECORD_v5_completed.docx（复制官方文件，只替换 word/document.xml）
#   另写 manuscript/_supp_parts/U25e_S1_checklist.md（补充材料 S1 的表：条目编号、简短条目名、位置）与
#   manuscript/checklists/checklist_locations.csv（V8e 的 E 项逐个核对位置是否存在）
#   位置写到 v5 正文的节与段（段 = 该节标题下的非空正文段落），或补充材料的节号；页码排版后再补
#   运行：Rscript --vanilla R/U25e_checklists.R
# ============================================================
OFF <- file.path("manuscript", "checklists", "official"); OUTD <- file.path("manuscript", "checklists"); B <- file.path(OUTD, "_build"); dir.create(B, showWarnings = FALSE, recursive = TRUE)
SHA <- c("STROBE-checklist-v4-cohort.pdf" = "5b8e6ca8057e9698af28745727a638a645049265aa030805671e51a51094ade6", "RECORD Checklist.docx" = "451fb94f87f4e266abf6018bf1ca7204730ecf30d257fd7edbd2e1a0d711a53c")
sha256 <- function(f) { r <- system2("certutil", c("-hashfile", shQuote(normalizePath(f)), "SHA256"), stdout = TRUE); tolower(gsub(" ", "", r[2])) }
for (f in names(SHA)) stopifnot(sha256(file.path(OFF, f)) == SHA[[f]])            # 与 SOURCES.md 记录的文件相同
pandoc <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools/pandoc.exe"
# ---------- 位置（STROBE 与 RECORD 共用；一处位置写一条，用「; 」分隔） ----------
LOC <- list(
  `1a` = "Title", `1b` = "Abstract",
  `2` = "Introduction, paragraphs 1–2", `3` = "Introduction, paragraph 3; Methods, Q3, paragraph 1",
  `4` = "Methods, Ethics and registration, paragraph 2; Fig. 1",
  `5` = "Methods, Data and cohorts, paragraph 1; Results, paragraph 1; Fig. 1; Supplementary Material S7",
  `6a` = "Methods, Data and cohorts, paragraph 1; Methods, Q2, paragraph 1; Methods, Q3, paragraph 1; Supplementary Material S7; Supplementary Material S8",
  `6b` = "Not applicable: no matching was used.",
  `7` = "Methods, Q1, paragraphs 1–2; Methods, Q2, paragraph 1; Methods, Q3, paragraphs 1–2; Supplementary Material S7; Supplementary Material S8",
  `8` = "Methods, Data and cohorts, paragraph 1; Methods, Q1, paragraph 1; Supplementary Material S7; Supplementary Material S8.7–S8.8",
  `9` = "Methods, Ethics and registration, paragraph 2; Methods, Q3, paragraph 2; Discussion, paragraph 4; Supplementary Material S2",
  `10` = "Methods, Q3, paragraphs 1–2; Results, paragraph 1; Fig. 1; Supplementary Material S9",
  `11` = "Methods, Q1, paragraph 2; Methods, Q3, paragraphs 1–2; Supplementary Material S7",
  `12a` = "Methods, Q1, paragraph 2; Methods, Q2, paragraph 1; Methods, Q3, paragraphs 1–2",
  `12b` = "Methods, Q3, paragraph 2; Supplementary Material S10",
  `12c` = "Table 1; Supplementary Material S7",
  `12d` = "Not applicable: outcomes refer to the index admission and were taken from the hospital record of every patient; patients without a computable outcome are counted in Supplementary Material S7.",
  `12e` = "Methods, Q1, paragraph 1; Methods, Q2, paragraph 1; Methods, Q3, paragraph 2; Supplementary Material S10; Supplementary Material S12",
  `13a` = "Results, paragraph 1; Fig. 1; Supplementary Material S7", `13b` = "Fig. 1", `13c` = "Fig. 1",
  `14a` = "Table 1", `14b` = "Table 1", `14c` = "Methods, Q2, paragraph 1; Methods, Q3, paragraph 1",
  `15` = "Results, paragraph 1; Table 1",
  `16a` = "Results, Q2, paragraphs 1–3; Results, Q3, paragraph 1; Methods, Q3, paragraph 2; Fig. 3; Fig. 4",
  `16b` = "Methods, Q1, paragraph 1; Methods, Q3, paragraph 1; Results, Q3, paragraph 1",
  `16c` = "Results, Q2, paragraphs 1–3; Fig. 3",
  `17` = "Results, Q1, paragraphs 1–4; Results, Q3, paragraph 1; Table 2; Fig. 2; Supplementary Material S10; Supplementary Material S11; Supplementary Material S12",
  `18` = "Discussion, paragraph 1", `19` = "Discussion, paragraph 4", `20` = "Discussion, paragraphs 2–3; Discussion, paragraph 5", `21` = "Discussion, paragraph 4",
  `22` = "Declarations (Funding)",
  `R1.1` = "Title; Abstract, Methods", `R1.2` = "Methods, Data and cohorts, paragraph 1",
  `R1.3` = "Not applicable: no linkage between databases; each database was analysed separately.",
  `R6.1` = "Methods, Data and cohorts, paragraph 1; Supplementary Material S7; Supplementary Material S8", `R6.2` = "Supplementary Material S8",
  `R6.3` = "Not applicable: no linkage of databases.",
  `R7.1` = "Supplementary Material S7; Supplementary Material S8",
  `R12.1` = "Methods, Ethics and registration, paragraph 1; Declarations (Data availability)",
  `R12.2` = "Methods, Q1, paragraph 1; Supplementary Material S7; Supplementary Material S8.7–S8.8",
  `R12.3` = "Not applicable: no linkage across databases; MOVER tables were joined by case and patient identifiers within the database.",
  `R13.1` = "Methods, Data and cohorts, paragraph 1; Fig. 1; Supplementary Material S7",
  `R19.1` = "Discussion, paragraph 4", `R22.1` = "Declarations (Data availability); Supplementary Material S2")
# ---------- STROBE：条目原文（逐字取自官方 PDF） ----------
S <- data.frame(topic = c("Title and abstract", "", "Introduction: Background/rationale", "Introduction: Objectives", "Methods: Study design", "Methods: Setting", "Methods: Participants", "",
                          "Methods: Variables", "Methods: Data sources/ measurement", "Methods: Bias", "Methods: Study size", "Methods: Quantitative variables", "Methods: Statistical methods", "", "", "", "",
                          "Results: Participants", "", "", "Results: Descriptive data", "", "", "Results: Outcome data", "Results: Main results", "", "", "Results: Other analyses",
                          "Discussion: Key results", "Discussion: Limitations", "Discussion: Interpretation", "Discussion: Generalisability", "Other information: Funding"),
  no = c("1", "", "2", "3", "4", "5", "6", "", "7", "8*", "9", "10", "11", "12", "", "", "", "", "13*", "", "", "14*", "", "", "15*", "16", "", "", "17", "18", "19", "20", "21", "22"),
  key = c("1a", "1b", "2", "3", "4", "5", "6a", "6b", "7", "8", "9", "10", "11", "12a", "12b", "12c", "12d", "12e", "13a", "13b", "13c", "14a", "14b", "14c", "15", "16a", "16b", "16c", "17", "18", "19", "20", "21", "22"),
  rec = c("(a) Indicate the study’s design with a commonly used term in the title or the abstract", "(b) Provide in the abstract an informative and balanced summary of what was done and what was found",
          "Explain the scientific background and rationale for the investigation being reported", "State specific objectives, including any prespecified hypotheses",
          "Present key elements of study design early in the paper", "Describe the setting, locations, and relevant dates, including periods of recruitment, exposure, follow-up, and data collection",
          "(a) Give the eligibility criteria, and the sources and methods of selection of participants. Describe methods of follow-up", "(b) For matched studies, give matching criteria and number of exposed and unexposed",
          "Clearly define all outcomes, exposures, predictors, potential confounders, and effect modifiers. Give diagnostic criteria, if applicable",
          "For each variable of interest, give sources of data and details of methods of assessment (measurement). Describe comparability of assessment methods if there is more than one group",
          "Describe any efforts to address potential sources of bias", "Explain how the study size was arrived at",
          "Explain how quantitative variables were handled in the analyses. If applicable, describe which groupings were chosen and why",
          "(a) Describe all statistical methods, including those used to control for confounding", "(b) Describe any methods used to examine subgroups and interactions", "(c) Explain how missing data were addressed",
          "(d) If applicable, explain how loss to follow-up was addressed", "(e) Describe any sensitivity analyses",
          "(a) Report numbers of individuals at each stage of study—eg numbers potentially eligible, examined for eligibility, confirmed eligible, included in the study, completing follow-up, and analysed",
          "(b) Give reasons for non-participation at each stage", "(c) Consider use of a flow diagram",
          "(a) Give characteristics of study participants (eg demographic, clinical, social) and information on exposures and potential confounders", "(b) Indicate number of participants with missing data for each variable of interest",
          "(c) Summarise follow-up time (eg, average and total amount)", "Report numbers of outcome events or summary measures over time",
          "(a) Give unadjusted estimates and, if applicable, confounder-adjusted estimates and their precision (eg, 95% confidence interval). Make clear which confounders were adjusted for and why they were included",
          "(b) Report category boundaries when continuous variables were categorized", "(c) If relevant, consider translating estimates of relative risk into absolute risk for a meaningful time period",
          "Report other analyses done—eg analyses of subgroups and interactions, and sensitivity analyses", "Summarise key results with reference to study objectives",
          "Discuss limitations of the study, taking into account sources of potential bias or imprecision. Discuss both direction and magnitude of any potential bias",
          "Give a cautious overall interpretation of results considering objectives, limitations, multiplicity of analyses, results from similar studies, and other relevant evidence",
          "Discuss the generalisability (external validity) of the study results",
          "Give the source of funding and the role of the funders for the present study and, if applicable, for the original study on which the present article is based"), stringsAsFactors = FALSE)
S_TITLE <- "STROBE Statement—Checklist of items that should be included in reports of cohort studies"
S_FOOT <- "*Give information separately for exposed and unexposed groups."
S_NOTE <- "Note: An Explanation and Elaboration article discusses each checklist item and gives methodological background and published examples of transparent reporting. The STROBE checklist is best used in conjunction with this article (freely available on the Web sites of PLoS Medicine at http://www.plosmedicine.org/, Annals of Internal Medicine at http://www.annals.org/, and Epidemiology at http://www.epidem.com/). Information on the STROBE Initiative is available at http://www.strobe-statement.org."
# 逐字核对：每条原文的词按顺序出现在 PDF 文字中（PDF 两栏排版，左栏的节名与编号可能夹在中间：允许每条至多 4 个夹入的词）
tok <- function(s) strsplit(gsub("[[:space:]]+", " ", trimws(s)), " ", fixed = TRUE)[[1]]
pt <- tok(paste(pdftools::pdf_text(file.path(OFF, "STROBE-checklist-v4-cohort.pdf")), collapse = " "))
in_pdf <- function(s) { w <- tok(s); for (st in which(pt == w[1])) { j <- st; gap <- 0; ok <- TRUE
  for (k in 2:length(w)) { m <- which(pt[(j + 1):min(length(pt), j + 6)] == w[k])[1]; if (is.na(m)) { ok <- FALSE; break }; gap <- gap + m - 1; j <- j + m }
  if (ok && gap <= 4) return(TRUE) }; FALSE }
vb <- vapply(c(S$rec, S_TITLE, S_FOOT, S_NOTE), in_pdf, TRUE); if (!all(vb)) stop("与 PDF 原文不符：", paste(names(vb)[!vb], collapse = " | "))
stopifnot(all(S$key %in% names(LOC)))
# ---------- STROBE：重建的表 → docx ----------
esc <- function(s) gsub("([*_|])", "\\\\\\1", s)
smd <- c(paste0("# ", S_TITLE), "", "Completed for: Measurement robustness of the 15-minute intraoperative hypotension quality indicator and its associations with postoperative outcomes (draft v5).", "",
  "Locations refer to sections; page numbers will be added after typesetting.", "",
  "Item wording reproduced verbatim from the official STROBE checklist for cohort studies (PDF version, strobe-statement.org); the table was rebuilt because the official Word file is in the binary .doc format, which was not opened.", "",
  "| Section/topic | Item No | Recommendation | Location in manuscript |", "|---|---|---|---|",
  sprintf("| %s | %s | %s | %s |", esc(S$topic), esc(S$no), esc(S$rec), esc(unlist(LOC[S$key]))), "", esc(S_FOOT), "", S_NOTE)
writeLines(smd, file.path(B, "STROBE_cohort_v5_completed.md"), useBytes = TRUE)
st <- system2(pandoc, c(shQuote(file.path(B, "STROBE_cohort_v5_completed.md")), "--from", "markdown", "--to", "docx", "--output", shQuote(file.path(OUTD, "STROBE_cohort_v5_completed.docx")))); stopifnot(st == 0)
# ---------- RECORD：只在位置列填字 ----------
xesc <- function(s) { s <- gsub("&", "&amp;", s, fixed = TRUE); s <- gsub("<", "&lt;", s, fixed = TRUE); gsub(">", "&gt;", s, fixed = TRUE) }
runs <- function(parts) paste(vapply(seq_along(parts), function(i) paste0(if (i > 1) "<w:r><w:br/></w:r>" else "", '<w:r><w:t xml:space="preserve">', xesc(parts[i]), "</w:t></w:r>"), ""), collapse = "")
td <- file.path(tempdir(), "rec"); dir.create(td, showWarnings = FALSE); utils::unzip(file.path(OFF, "RECORD Checklist.docx"), files = "word/document.xml", exdir = td)
X <- paste(readLines(file.path(td, "word", "document.xml"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
txt <- function(s) gsub("[[:space:]]+", " ", paste(regmatches(s, gregexpr("(?<=<w:t>|<w:t xml:space=\"preserve\">)[^<]*", s, perl = TRUE))[[1]], collapse = ""))
rows <- regmatches(X, gregexpr("<w:tr[ >].*?</w:tr>", X))[[1]]; stopifnot(length(rows) == 32)
# 行（按 STROBE 条目编号或 RECORD 条目定位）→ 两个位置列的内容
lab <- function(keys, pre) { v <- vapply(keys, function(k) LOC[[k]], ""); if (length(keys) == 1 && !nzchar(pre[1])) v else paste0(pre, v) }
FILL <- list(
  `1` = list(s = lab(c("1a", "1b"), c("(a) ", "(b) ")), r = lab(c("R1.1", "R1.2", "R1.3"), c("RECORD 1.1: ", "RECORD 1.2: ", "RECORD 1.3: "))),
  `2` = list(s = LOC[["2"]]), `3` = list(s = LOC[["3"]]), `4` = list(s = LOC[["4"]]), `5` = list(s = LOC[["5"]]),
  `6` = list(s = lab(c("6a", "6b"), c("(a) Cohort study: ", "(b) ")), r = lab(c("R6.1", "R6.2", "R6.3"), c("RECORD 6.1: ", "RECORD 6.2: ", "RECORD 6.3: "))),
  `7` = list(s = LOC[["7"]], r = paste0("RECORD 7.1: ", LOC[["R7.1"]])), `8` = list(s = LOC[["8"]]), `9` = list(s = LOC[["9"]]), `10` = list(s = LOC[["10"]]), `11` = list(s = LOC[["11"]]),
  `12` = list(s = lab(c("12a", "12b", "12c", "12d", "12e"), c("(a) ", "(b) ", "(c) ", "(d) Cohort study: ", "(e) "))),
  `R12.1` = list(r = lab(c("R12.1", "R12.2"), c("RECORD 12.1: ", "RECORD 12.2: "))), `R12.3` = list(r = paste0("RECORD 12.3: ", LOC[["R12.3"]])),
  `13` = list(s = lab(c("13a", "13b", "13c"), c("(a) ", "(b) ", "(c) ")), r = paste0("RECORD 13.1: ", LOC[["R13.1"]])),
  `14` = list(s = lab(c("14a", "14b", "14c"), c("(a) ", "(b) ", "(c) Cohort study: "))), `15` = list(s = paste0("Cohort study: ", LOC[["15"]])),
  `16` = list(s = lab(c("16a", "16b", "16c"), c("(a) ", "(b) ", "(c) "))), `17` = list(s = LOC[["17"]]), `18` = list(s = LOC[["18"]]),
  `19` = list(s = LOC[["19"]], r = paste0("RECORD 19.1: ", LOC[["R19.1"]])), `20` = list(s = LOC[["20"]]), `21` = list(s = LOC[["21"]]), `22` = list(s = LOC[["22"]]),
  `R22.1` = list(r = paste0("RECORD 22.1: ", LOC[["R22.1"]])))
row_key <- function(r) { cells <- regmatches(r, gregexpr("<w:tc>.*?</w:tc>", r))[[1]]; if (length(cells) != 6) return(NA_character_)
  no <- trimws(txt(cells[2])); if (nzchar(no) && no != "Item No.") return(no); rr <- txt(cells[5]); m <- regmatches(rr, regexpr("RECORD [0-9]+[.][0-9]+", rr)); if (length(m)) paste0("R", sub("RECORD ", "", m)) else NA_character_ }
fill_cell <- function(cell, parts) { stopifnot(!nzchar(trimws(txt(cell))))
  i <- max(gregexpr("</w:p>", cell, fixed = TRUE)[[1]])
  if (i > 0) return(paste0(substr(cell, 1, i - 1), runs(parts), substr(cell, i, nchar(cell))))
  m <- gregexpr("<w:p( [^>]*)?/>", cell, perl = TRUE)[[1]]; stopifnot(m[1] > 0); j <- m[length(m)]; L <- attr(m, "match.length")[length(m)]   # 空段落写成 <w:p …/>
  p <- substr(cell, j, j + L - 1); paste0(substr(cell, 1, j - 1), sub("/>$", ">", p), runs(parts), "</w:p>", substr(cell, j + L, nchar(cell))) }
done <- character()
for (k in seq_along(rows)) { key <- row_key(rows[k]); if (is.na(key) || !key %in% names(FILL)) next
  cells <- regmatches(rows[k], gregexpr("<w:tc>.*?</w:tc>", rows[k]))[[1]]; new <- cells
  if (!is.null(FILL[[key]]$s)) new[4] <- fill_cell(cells[4], FILL[[key]]$s)
  if (!is.null(FILL[[key]]$r)) new[6] <- fill_cell(cells[6], FILL[[key]]$r)
  r2 <- rows[k]; regmatches(r2, gregexpr("<w:tc>.*?</w:tc>", r2)) <- list(new)                     # 按位置替换六个格（空格的 XML 可能彼此相同）
  X <- sub(rows[k], r2, X, fixed = TRUE); done <- c(done, key) }
stopifnot(setequal(done, names(FILL)), length(done) == length(FILL))
note <- '<w:p><w:r><w:t xml:space="preserve">Locations refer to sections; page numbers will be added after typesetting. Completed for draft v5 of: Measurement robustness of the 15-minute intraoperative hypotension quality indicator and its associations with postoperative outcomes.</w:t></w:r></w:p>'
stopifnot(lengths(regmatches(X, gregexpr("<w:tbl>", X, fixed = TRUE))) == 1); X <- sub("<w:tbl>", paste0(note, "<w:tbl>"), X, fixed = TRUE)
xml_out <- file.path(B, "RECORD_document.xml"); con <- file(xml_out, "wb"); writeBin(charToRaw(enc2utf8(X)), con); close(con)
ps <- sprintf(paste0("Add-Type -AssemblyName System.IO.Compression, System.IO.Compression.FileSystem; Copy-Item -LiteralPath '%s' -Destination '%s' -Force; ",
  "$z = [System.IO.Compression.ZipFile]::Open('%s', 'Update'); $z.GetEntry('word/document.xml').Delete(); $e = $z.CreateEntry('word/document.xml'); ",
  "$s = $e.Open(); $b = [System.IO.File]::ReadAllBytes('%s'); $s.Write($b, 0, $b.Length); $s.Close(); $z.Dispose()"),
  normalizePath(file.path(OFF, "RECORD Checklist.docx")), file.path(normalizePath(OUTD), "RECORD_v5_completed.docx"), file.path(normalizePath(OUTD), "RECORD_v5_completed.docx"), normalizePath(xml_out))
stopifnot(system2("powershell", c("-NoProfile", "-Command", shQuote(ps, type = "cmd"))) == 0)
# 核对：除位置列与表头前的说明外，与官方文件逐字相同（去掉填入的 run 后 document.xml 与原文相同）
td2 <- file.path(tempdir(), "rec2"); dir.create(td2, showWarnings = FALSE); utils::unzip(file.path(OUTD, "RECORD_v5_completed.docx"), files = "word/document.xml", exdir = td2)
Y <- paste(readLines(file.path(td2, "word", "document.xml"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); Y0 <- paste(readLines(file.path(td, "word", "document.xml"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
Yb <- gsub("<w:p( [^>]*)?></w:p>", "<w:p\\1/>", gsub("<w:r><w:br/></w:r>", "", gsub("<w:r><w:t xml:space=\"preserve\">[^<]*</w:t></w:r>", "", sub(note, "", Y, fixed = TRUE))), perl = TRUE)
Y0b <- gsub('<w:r><w:br/></w:r>', "", gsub('<w:r><w:t xml:space="preserve">[^<]*</w:t></w:r>', "", Y0))
stopifnot(identical(Yb, Y0b))
# ---------- S1 的表与 V8e 用的位置清单 ----------
SHORT <- c(`1a` = "Design in title or abstract", `1b` = "Informative abstract", `2` = "Background/rationale", `3` = "Objectives", `4` = "Study design", `5` = "Setting", `6a` = "Participants: eligibility and selection",
  `6b` = "Participants: matching", `7` = "Variables", `8` = "Data sources/measurement", `9` = "Bias", `10` = "Study size", `11` = "Quantitative variables", `12a` = "Statistical methods", `12b` = "Subgroups and interactions",
  `12c` = "Missing data", `12d` = "Loss to follow-up", `12e` = "Sensitivity analyses", `13a` = "Participants: numbers at each stage", `13b` = "Participants: reasons for non-participation", `13c` = "Participants: flow diagram",
  `14a` = "Descriptive data", `14b` = "Missing data per variable", `14c` = "Follow-up time", `15` = "Outcome data", `16a` = "Main results: unadjusted and adjusted estimates", `16b` = "Main results: category boundaries",
  `16c` = "Main results: absolute risk", `17` = "Other analyses", `18` = "Key results", `19` = "Limitations", `20` = "Interpretation", `21` = "Generalisability", `22` = "Funding",
  R1.1 = "Type of data and databases in title or abstract", R1.2 = "Region and time frame in title or abstract", R1.3 = "Database linkage in title or abstract", R6.1 = "Methods of population selection (codes, algorithms)",
  R6.2 = "Validation of selection codes", R6.3 = "Linkage flow diagram", R7.1 = "Codes and algorithms for exposures, outcomes and confounders", R12.1 = "Access to the database population",
  R12.2 = "Data cleaning", R12.3 = "Data linkage", R13.1 = "Selection of the study population", R19.1 = "Implications of routinely collected data", R22.1 = "Access to protocol, data and code")
stopifnot(setequal(names(SHORT), names(LOC)))
ord <- c(S$key, grep("^R", names(LOC), value = TRUE))
itm <- function(k) if (startsWith(k, "R")) paste("RECORD", sub("^R", "", k)) else paste("STROBE", sub("^([0-9]+)([a-e])$", "\\1(\\2)", k))
s1 <- c("This section gives the locations of the completed STROBE checklist for cohort studies and of the completed RECORD checklist, both provided as separate files. Sources: STROBE checklist for cohort studies, version 4 (PDF, www.strobe-statement.org; the item wording is reproduced verbatim in the completed checklist); RECORD checklist (Word file, www.record-statement.org; licensed under CC BY 4.0). STROBE: von Elm et al. (reference 15 of the main text); RECORD: Benchimol et al. (reference 16). Locations refer to sections of draft v5 and to sections of this file; page numbers will be added after typesetting. For STROBE items 8 and 13–15, which ask for information separately for exposed and unexposed groups: exposure was analysed as a continuous measure; characteristics are given by cohort.", "",
  "| Item | Topic | Location |", "|---|---|---|", sprintf("| %s | %s | %s |", vapply(ord, itm, ""), SHORT[ord], unlist(LOC[ord])))
writeLines(s1, file.path("manuscript", "_supp_parts", "U25e_S1_checklist.md"), useBytes = TRUE)
write.csv(data.frame(item = vapply(ord, itm, ""), location = unlist(LOC[ord])), file.path(OUTD, "checklist_locations.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("checklists written: STROBE ", nrow(S), " rows; RECORD rows filled ", length(done), "; S1 rows ", length(ord))
