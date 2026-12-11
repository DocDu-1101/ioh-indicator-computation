# ============================================================
# U27b 第四部分（作者指令 2026-10-22 10:30）：文献抓取——只抓文本，不改稿件
#   NCBI E-utilities（esearch／esummary：JSON；efetch：纯文本摘要，或 XML 只用于取 DOI）与 Europe PMC REST（题录、开放获取标记、全文 XML）
#   每篇一个 txt（题录 + 摘要）；有开放获取全文的另存一个 *_fulltext.txt（由 Europe PMC 的全文 XML 去掉标签得到）
#   PubMed 检索：前 40 条（排序 = relevance，即 PubMed 网站默认的 Best Match），保存 PMID、题目、期刊、年份与摘要；检索式与检索日期写进文件
# 不读取任何病人数据。请求中不带任何个人信息。输出：output_safe/literature/（output_safe 不进 git）
# ============================================================
source("config.R")
suppressPackageStartupMessages({ library(curl); library(jsonlite) })
OD <- file.path(OUT_DIR, "literature"); dir.create(OD, showWarnings = FALSE)
EU <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/"; EP <- "https://www.ebi.ac.uk/europepmc/webservices/rest/"
TODAY <- format(Sys.time(), "%Y-%m-%d %H:%M %Z")
LOG <- character(); say <- function(...) { m <- paste0(...); LOG <<- c(LOG, m); message(m) }
get <- function(url) { for (a in 1:4) { r <- tryCatch(curl_fetch_memory(url, handle = new_handle(timeout = 60, useragent = "mover_gi_project literature fetch (R curl)")), error = function(e) NULL)
    if (!is.null(r) && r$status_code == 200) { Sys.sleep(0.4); return(rawToChar(r$content)) }
    if (!is.null(r) && r$status_code == 404) return(NULL); Sys.sleep(2 * a) }
  NULL }
enc <- function(x) curl_escape(x)
efetch_txt <- function(pmid) get(sprintf("%sefetch.fcgi?db=pubmed&id=%s&rettype=abstract&retmode=text&tool=mover_gi_project", EU, pmid))
epmc <- function(q) { j <- get(sprintf("%ssearch?query=%s&resultType=core&format=json", EP, enc(q))); if (is.null(j)) return(NULL); r <- fromJSON(j)$resultList$result; if (is.null(r) || !NROW(r)) NULL else r[1, ] }
strip_xml <- function(x) { x <- gsub("</(p|title|sec|caption|ref|article-title)>", "\n", x); x <- gsub("<[^>]+>", "", x)
  ents <- c("&amp;" = "&", "&lt;" = "<", "&gt;" = ">", "&quot;" = "\"", "&apos;" = "'", "&#x2013;" = "–", "&#x2014;" = "—", "&#xa0;" = " ")
  for (k in names(ents)) x <- gsub(k, ents[[k]], x, fixed = TRUE)
  x <- gsub("[ \t]+", " ", x); x <- gsub("\n\\s*\n+", "\n\n", x); trimws(x) }
fulltext <- function(pmcid) { if (is.null(pmcid) || is.na(pmcid) || !nzchar(pmcid)) return(NULL); x <- get(sprintf("%s%s/fullTextXML", EP, pmcid)); if (is.null(x)) NULL else strip_xml(x) }
hdr <- function(title, src) c(paste0("# ", title), paste0("# 抓取时间：", TODAY), paste0("# 来源：", src), "")
save_one <- function(key, label, pmid = NULL, pmcid = NULL) {
  r <- if (!is.null(pmid)) epmc(sprintf("EXT_ID:%s AND SRC:MED", pmid)) else epmc(sprintf("PMCID:%s", pmcid))
  if (is.null(pmid) && !is.null(r) && !is.null(r$pmid) && !is.na(r$pmid)) pmid <- r$pmid
  pmc <- if (!is.null(pmcid)) pmcid else if (!is.null(r) && !is.null(r$pmcid)) r$pmcid else NA
  ab <- if (!is.null(pmid)) efetch_txt(pmid) else NULL
  if (is.null(ab) && !is.null(r)) ab <- paste(r$title, r$journalInfo$journal$medlineAbbreviation, r$pubYear, "", strip_xml(if (is.null(r$abstractText)) "" else r$abstractText), sep = "\n")
  meta <- if (is.null(r)) "（Europe PMC 没有返回记录）" else sprintf("PMID: %s | PMCID: %s | DOI: %s | 开放获取: %s | 年份: %s", if (is.null(pmid)) "—" else pmid, if (is.na(pmc)) "—" else pmc,
                                                               if (is.null(r$doi) || is.na(r$doi)) "—" else r$doi, if (is.null(r$isOpenAccess)) "—" else r$isOpenAccess, r$pubYear)
  f1 <- file.path(OD, paste0(key, ".txt"))
  writeLines(c(hdr(label, if (!is.null(pmid)) "NCBI efetch（pubmed，rettype=abstract，retmode=text）；元数据 Europe PMC search" else "Europe PMC search（resultType=core）"), meta, "", if (is.null(ab)) "（没有拿到摘要）" else ab), f1, useBytes = TRUE)
  ft <- fulltext(pmc); f2 <- NA_character_
  if (!is.null(ft)) { f2 <- file.path(OD, paste0(key, "_fulltext.txt")); writeLines(c(hdr(paste(label, "（全文）"), sprintf("Europe PMC %s/fullTextXML，去掉 XML 标签", pmc)), ft), f2, useBytes = TRUE) }
  say(sprintf("%s：摘要 %s；全文 %s", key, if (is.null(ab)) "没有" else "有", if (is.null(ft)) "没有（不是开放获取或 Europe PMC 没有全文）" else "有"))
  data.table(文件 = basename(f1), 全文文件 = if (is.na(f2)) "—" else basename(f2), PMID = if (is.null(pmid)) "—" else as.character(pmid), PMCID = if (is.na(pmc)) "—" else pmc,
             DOI = if (is.null(r) || is.null(r$doi) || is.na(r$doi)) "—" else r$doi, 摘要 = if (is.null(ab)) "否" else "是", 全文 = if (is.null(ft)) "否" else "是") }

IDX <- list()
IDX[[1]] <- save_one("PMID42325441", "Accuracy of Quantifying Hypotension During Surgery Using Physiological Sensor Data (IEEE J Transl Eng Health Med 2026)", pmid = "42325441")
IDX[[2]] <- save_one("PMC12621648", "Intraoperative Blood Pressure and Hypotension in Two Public Anesthesiology Datasets", pmcid = "PMC12621648")
IDX[[3]] <- save_one("PMID39813323", "Intraoperative Blood Pressure Misclassification Due to Inaccuracy of Noninvasive Oscillometric Cuff-Measured Blood Pressure", pmid = "39813323")
# Christensen AL 等，Anesth Analg 2021;133(2):445–54（稿件参考文献 16）：检索 PMID，再从 PubMed XML 取 DOI
tq <- 'Christensen AL[au] AND "Anesth Analg"[ta] AND 2021[dp] AND 445[pg]'
sj <- get(sprintf("%sesearch.fcgi?db=pubmed&term=%s&retmode=json&tool=mover_gi_project", EU, enc(tq))); cp <- if (is.null(sj)) character() else fromJSON(sj)$esearchresult$idlist
doi <- NA_character_
if (length(cp) == 1) { x <- get(sprintf("%sefetch.fcgi?db=pubmed&id=%s&retmode=xml&tool=mover_gi_project", EU, cp))
  m <- regmatches(x, regexpr('<ArticleId IdType="doi">[^<]+</ArticleId>', x)); if (length(m)) doi <- sub('<ArticleId IdType="doi">([^<]+)</ArticleId>', "\\1", m) }
say(sprintf("Christensen 2021：检索到 PMID %s；DOI %s", if (length(cp)) paste(cp, collapse = ",") else "无", doi))
IDX[[4]] <- if (length(cp) == 1) { z <- save_one("Christensen2021_AnesthAnalg", "Christensen AL et al. Anesth Analg 2021;133(2):445–54（稿件参考文献 16）", pmid = cp)
  if (!is.na(doi)) { z$DOI <- doi; f <- file.path(OD, "Christensen2021_AnesthAnalg.txt"); writeLines(c(readLines(f, encoding = "UTF-8"), "", paste0("DOI（PubMed XML 的 ArticleId）：", doi), paste0("检索式：", tq)), f, useBytes = TRUE) }; z
} else data.table(文件 = "—", 全文文件 = "—", PMID = "未唯一检索到", PMCID = "—", DOI = "—", 摘要 = "否", 全文 = "否")

# PubMed 检索：前 40 条
Q <- '("intraoperative hypotension"[tiab] OR "intraoperative blood pressure"[tiab]) AND (sampling[tiab] OR resolution[tiab] OR "data processing"[tiab] OR misclassification[tiab] OR downsampl*[tiab] OR "quality measure"[tiab] OR "quality metric"[tiab]) AND 2018:2026[dp]'
sj <- get(sprintf("%sesearch.fcgi?db=pubmed&term=%s&retmax=40&sort=relevance&retmode=json&tool=mover_gi_project", EU, enc(Q))); es <- fromJSON(sj)$esearchresult
ids <- es$idlist; say(sprintf("PubMed 检索：共 %s 条，取前 %d 条", es$count, length(ids)))
sm <- fromJSON(get(sprintf("%sesummary.fcgi?db=pubmed&id=%s&retmode=json&tool=mover_gi_project", EU, paste(ids, collapse = ","))))$result
got <- logical(length(ids))
recs <- unlist(lapply(seq_along(ids), function(i) { p <- ids[i]; s <- sm[[p]]; ab <- efetch_txt(p); got[i] <<- !is.null(ab)
  c(sprintf("===== %d / %d =====", i, length(ids)), paste0("PMID: ", p), paste0("题目: ", s$title), paste0("期刊: ", s$fulljournalname, "（", s$source, "）"),
    paste0("年份: ", substr(s$pubdate, 1, 4)), "摘要（NCBI efetch，rettype=abstract，retmode=text）:", if (is.null(ab)) "（没有拿到）" else ab, "") }))
writeLines(c(hdr("PubMed 检索：前 40 条（供 Claude 筛选）", "NCBI esearch（sort=relevance，即 PubMed 网站默认的 Best Match；retmax=40）、esummary、efetch"),
             paste0("检索式：", Q), paste0("检索日期：", TODAY), paste0("命中总数：", es$count), paste0("排序：relevance（Best Match）"), "", recs), file.path(OD, "PubMed_search_top40.txt"), useBytes = TRUE)
IDX[[5]] <- data.table(文件 = "PubMed_search_top40.txt", 全文文件 = "—", PMID = sprintf("%d 条（命中 %s）", length(ids), es$count), PMCID = "—", DOI = "—", 摘要 = sprintf("%d / %d", sum(got), length(ids)), 全文 = "—")
ix <- rbindlist(IDX, fill = TRUE)
saveRDS(list(index = ix, log = LOG, date = TODAY, query = Q, count = es$count, christensen = list(pmid = cp, doi = doi)), file.path(OD, "U27b_literature_index.rds"))
message("完成")
