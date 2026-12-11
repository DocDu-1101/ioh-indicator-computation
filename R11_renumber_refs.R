# ============================================================
# 投稿前审查 阶段 11：参考文献重新编号（按正文首次引用顺序）并更新文献条目
# 只处理 manuscript/manuscript.md 的文本；不涉及数据。
# 引用格式：<sup>1</sup>、<sup>3,5</sup>、<sup>2-4</sup>；新增文献用占位符 <sup>ZHANG</sup>、<sup>LIU</sup>
# 文献信息均已核实（Europe PMC / Crossref，2026-10-10；见 output_safe/R11_literature.md）
# ============================================================
f <- "manuscript/manuscript.md"
txt <- readLines(f, encoding = "UTF-8", warn = FALSE)
ref_start <- grep("^## References", txt)
body <- txt[seq_len(ref_start)]
refs_old <- txt[(ref_start + 1):length(txt)]
refs_old <- refs_old[grepl("^[0-9]+\\. ", refs_old)]
old_text <- setNames(sub("^[0-9]+\\. ", "", refs_old), sub("^([0-9]+)\\..*", "\\1", refs_old))

# ---- 条目更新（核实后的 DOI / PMID / 页码） ----
upd <- list(
  "1"  = "Bijker JB, van Klei WA, Kappen TH, van Wolfswinkel L, Moons KGM, Kalkman CJ. Incidence of intraoperative hypotension as a function of the chosen definition: literature definitions applied to a retrospective cohort using automated data collection. Anesthesiology. 2007;107(2):213-20. doi:10.1097/01.anes.0000270724.40897.8e",
  "2"  = "Walsh M, Devereaux PJ, Garg AX, Kurz A, Turan A, Rodseth RN, Cywinski J, Thabane L, Sessler DI. Relationship between intraoperative mean arterial pressure and clinical outcomes after noncardiac surgery: toward an empirical definition of hypotension. Anesthesiology. 2013;119(3):507-15. doi:10.1097/ALN.0b013e3182a10e26",
  "5"  = "Stapelfeldt WH, Khanna AK, Shaw AD, Shenoy AV, Hwang S, Stevens M, Smischney NJ. Association of perioperative hypotension with subsequent greater healthcare resource utilization. J Clin Anesth. 2021;75:110516. doi:10.1016/j.jclinane.2021.110516",
  "9"  = "von Elm E, Altman DG, Egger M, Pocock SJ, Gøtzsche PC, Vandenbroucke JP. The Strengthening the Reporting of Observational Studies in Epidemiology (STROBE) statement: guidelines for reporting observational studies. Lancet. 2007;370(9596):1453-7. doi:10.1016/S0140-6736(07)61602-X",
  "11" = "Harrell FE. Regression Modeling Strategies: With Applications to Linear Models, Logistic and Ordinal Regression, and Survival Analysis. 2nd ed. Cham: Springer; 2015. doi:10.1007/978-3-319-19425-7",
  "15" = "Fine JP, Gray RJ. A proportional hazards model for the subdistribution of a competing risk. J Am Stat Assoc. 1999;94(446):496-509. doi:10.1080/01621459.1999.10474144",
  "16" = "Lipsitch M, Tchetgen Tchetgen E, Cohen T. Negative controls: a tool for detecting confounding and bias in observational studies. Epidemiology. 2010;21(3):383-8. doi:10.1097/EDE.0b013e3181d61eeb",
  "17" = "Salmasi V, Maheshwari K, Yang D, Mascha EJ, Singh A, Sessler DI, Kurz A. Relationship between intraoperative hypotension, defined by either reduction from baseline or absolute thresholds, and acute kidney and myocardial injury after noncardiac surgery: a retrospective cohort analysis. Anesthesiology. 2017;126(1):47-65. doi:10.1097/ALN.0000000000001432",
  "22" = "Futier E, Lefrant JY, Guinot PG, et al. Effect of individualized vs standard blood pressure management strategies on postoperative organ dysfunction among high-risk patients undergoing major surgery: a randomized clinical trial. JAMA. 2017;318(14):1346-57. doi:10.1001/jama.2017.14172",
  "ZHANG" = "Zhang Y, Li S, Li Z, Chen J, Tan H. Intraoperative diastolic hypotension-prolonged postoperative hospital stay in patients with gastric cancer: a retrospective cohort study with propensity score matching. Int J Gen Med. 2022;15:8467-79. doi:10.2147/IJGM.S393358",
  "LIU" = "Liu Z, Wang N, Chen M, Wang H. Association between cumulative intraoperative hypotension and postoperative ICU admission after gastrointestinal lumen cancer surgery: a retrospective cohort study using the INSPIRE database. Front Med (Lausanne). 2026;13:1916589. doi:10.3389/fmed.2026.1916589")
for (k in names(upd)) old_text[k] <- upd[[k]]

# ---- 首次引用顺序 ----
expand <- function(s) unlist(lapply(strsplit(s, ",")[[1]], function(p) {
  p <- trimws(p); if (grepl("^[0-9]+-[0-9]+$", p)) { r <- as.integer(strsplit(p, "-")[[1]]); as.character(seq(r[1], r[2])) } else p }))
cit_re <- "<sup>([-0-9A-Z, ]+)</sup>"
all_cits <- unlist(lapply(regmatches(body, gregexpr(cit_re, body)), function(m) sub(cit_re, "\\1", m)))
order_keys <- unique(unlist(lapply(all_cits, expand)))
missing <- setdiff(order_keys, names(old_text))
if (length(missing)) stop("引用了但文献表中没有：", paste(missing, collapse = ", "))
unused <- setdiff(names(old_text), order_keys)
newnum <- setNames(seq_along(order_keys), order_keys)
compress <- function(v) { v <- sort(unique(v)); out <- c(); i <- 1
  while (i <= length(v)) { j <- i; while (j < length(v) && v[j + 1] == v[j] + 1) j <- j + 1
    out <- c(out, if (j - i >= 2) paste0(v[i], "-", v[j]) else if (j > i) paste(v[i:j], collapse = ",") else v[i]); i <- j + 1 }
  paste(out, collapse = ",") }
body2 <- vapply(body, function(line) {
  m <- gregexpr(cit_re, line); regmatches(line, m) <- list(vapply(regmatches(line, m)[[1]], function(s)
    paste0("<sup>", compress(newnum[expand(sub(cit_re, "\\1", s))]), "</sup>"), character(1))); line }, character(1), USE.NAMES = FALSE)
refs_new <- paste0(seq_along(order_keys), ". ", old_text[order_keys])
out <- c(body2, "", refs_new, "")
con <- file(f, open = "w", encoding = "UTF-8"); writeLines(out, con); close(con)
cat("文献数：", length(order_keys), "；未被引用而删除的旧文献：", if (length(unused)) paste(unused, collapse = ", ") else "无", "\n")
cat("旧编号 → 新编号：", paste(sprintf("%s→%d", names(newnum), newnum), collapse = "  "), "\n")
writeLines(sprintf("%s\t%d", names(newnum), newnum), file.path("output_safe", "R11_ref_mapping.tsv"))
