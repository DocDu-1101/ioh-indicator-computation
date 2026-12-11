# ============================================================
# U36 第 0 项：r12 → r13 的改动是否都在指令第 0 节的范围内 → manuscript/_v8_build/r12_r13_diff.md
#   1. 先把 r12 的正文（参考文献除外）按指令第 0 节第 6 条的词表换成美式拼写、「return to theatre」换成「return to the operating room」，与 r13 逐行比较；
#      剩下的差异行逐行列出（所在节、改动的词语），由本脚本按指令第 0 节的 1–5 类归类，归不进去的列为「范围外」
#   2. 参考文献：编号、顺序与身份（第一作者、年份、DOI 或网址）不变（第 7 条只改格式）
#   运行：Rscript --vanilla R/U36_diff.R
# ============================================================
A <- "manuscript/v4_input/manuscript_v4_draft_r12.md"; B <- "manuscript/v4_input/manuscript_v4_draft_r13.md"
stopifnot(unname(tools::md5sum(A)) == "f9a486bd337d83cf1819b2e85a75691f", unname(tools::md5sum(B)) == "e3ff7e7b6818954ef0eaaa2ad916575e")
a <- readLines(A, encoding = "UTF-8", warn = FALSE); b <- readLines(B, encoding = "UTF-8", warn = FALSE); stopifnot(length(a) == length(b))
ra <- which(a == "## References"); rb <- which(b == "## References"); stopifnot(ra == rb)
SP <- c(anaesthesia = "anesthesia", Anaesthesia = "Anesthesia", anaesthetics = "anesthetics", anaesthetic = "anesthetic", artefacts = "artifacts", artefact = "artifact", Artefacts = "Artifacts", Artefact = "Artifact",
        standardised = "standardized", randomised = "randomized", Randomised = "Randomized", centre = "center", programmes = "programs", programme = "program", summarised = "summarized",
        analysed = "analyzed", labelled = "labeled", `return to theatre` = "return to the operating room", `Return to theatre` = "Return to the operating room")
an <- a; cnt <- setNames(integer(length(SP)), names(SP))
for (k in names(SP)) { body <- seq_len(ra - 1); cnt[k] <- sum(lengths(regmatches(an[body], gregexpr(paste0("\\b", k, "\\b"), an[body], perl = TRUE)))); an[body] <- gsub(paste0("\\b", k, "\\b"), SP[[k]], an[body], perl = TRUE) }
sec <- character(length(b)); cur <- ""; for (i in seq_along(b)) { if (grepl("^#+ ", b[i])) cur <- sub("^#+ ", "", b[i]); sec[i] <- cur }
wd <- function(x, y) { X <- strsplit(x, " ", fixed = TRUE)[[1]]; Y <- strsplit(y, " ", fixed = TRUE)[[1]]
  i <- 1; while (i <= min(length(X), length(Y)) && X[i] == Y[i]) i <- i + 1
  j <- 0; while (j < min(length(X), length(Y)) - i + 1 && X[length(X) - j] == Y[length(Y) - j]) j <- j + 1
  c(old = paste(X[seq_len(length(X) - j)][-seq_len(i - 1)], collapse = " "), new = paste(Y[seq_len(length(Y) - j)][-seq_len(i - 1)], collapse = " ")) }
D <- which(an[seq_len(rb - 1)] != b[seq_len(rb - 1)])
CAT <- function(i, s, d) {
  if (s == "Introduction" && grepl("primary hypothesis", d[["new"]])) return("1 引言末段：主要假设")
  if (s == "Q1: the indicator under two sets of rules" && grepl("Wilson intervals", d[["new"]])) return("2 Methods：U35 的区间方法")
  if (s == "Q3: confirmatory hypotheses" && grepl("E-values for the OR per 10 minutes|labeled post hoc throughout", d[["new"]])) return("2 Methods：E 值的尺度；事后分析的集中交代")
  if (s %in% c("Q1: is the indicator measured consistently?", "Q2: do reclassified patients differ in outcome risk?") && grepl("Fig[.] [23]|Table 2|45[.]3%|no failed resamples|^[(](Table|Fig)|^3A[)]", d[["new"]])) return("3 Results：图的引用、U35 的 45.3%、bootstrap 的写法")
  if (s == "Discussion" && (grepl("comparisons between record systems are the most sensitive", d[["old"]]) || grepl("raised the pass rate", d[["new"]]))) return("4 Discussion：删去「most sensitive」；末尾加半句")
  if (s == "Figure legends") return("5 图注")
  "范围外" }
rows <- do.call(rbind, lapply(D, function(i) { d <- wd(an[i], b[i]); data.frame(line = i, sec = sec[i], cat = CAT(i, sec[i], d), old = substr(d[["old"]], 1, 300), new = substr(d[["new"]], 1, 400), stringsAsFactors = FALSE) }))
# 参考文献：身份不变
ref <- function(x, r) { z <- x[(r + 1):length(x)]; z <- z[grepl("^[0-9]+[.] ", z)]
  data.frame(n = as.integer(sub("^([0-9]+)[.] .*$", "\\1", z)), first = sub("^[0-9]+[.] ([^ ,.]+).*$", "\\1", z),
             id = vapply(z, function(s) { m <- regmatches(s, regexpr("doi:[^ ]+|https?://[^ ]+", s)); if (length(m)) sub("[.]$", "", m) else NA_character_ }, "", USE.NAMES = FALSE),
             yr = vapply(z, function(s) { m <- regmatches(s, regexpr("(19|20)[0-9]{2}", s)); if (length(m)) m else NA_character_ }, "", USE.NAMES = FALSE), stringsAsFactors = FALSE) }
R1 <- ref(a, ra); R2 <- ref(b, rb)
ref_ok <- nrow(R1) == 32 && nrow(R2) == 32 && identical(R1$n, R2$n) && identical(R1$first, R2$first) && identical(R1$id, R2$id) && identical(R1$yr, R2$yr)
out <- c("# r12 → r13 逐行比较（U36 第 0 项）", "",
         sprintf("r12 与 r13 都是 %d 行。先把 r12 正文（参考文献之前）按指令第 0 节第 6 条的词表改为美式拼写：%s。", length(a), paste(sprintf("%s %d 处", names(cnt)[cnt > 0], cnt[cnt > 0]), collapse = "、")),
         "", sprintf("之后仍不同的正文行 %d 行；归类：%s。", nrow(rows), paste(sprintf("%s %d 行", names(table(rows$cat)), table(rows$cat)), collapse = "；")), "",
         "| r13 行 | 所在节 | 归类 | r12 中的词语（拼写统一后） | r13 中的词语 |", "|---|---|---|---|---|",
         sprintf("| %d | %s | %s | %s | %s |", rows$line, rows$sec, rows$cat, gsub("\\|", "/", rows$old), gsub("\\|", "/", rows$new)), "",
         sprintf("参考文献：r12 %d 篇、r13 %d 篇；编号、第一作者、年份与 DOI 或网址%s（第 7 条只改格式）。", nrow(R1), nrow(R2), if (ref_ok) "逐条相同" else "**有不同**"))
dir.create("manuscript/_v8_build", showWarnings = FALSE); writeLines(out, "manuscript/_v8_build/r12_r13_diff.md", useBytes = TRUE)
cat(sprintf("spelling changes %d; differing lines %d; out of scope %d; references identical %s\n", sum(cnt), nrow(rows), sum(rows$cat == "范围外"), ref_ok))
if (any(rows$cat == "范围外") || !ref_ok) stop("r13 有超出指令第 0 节范围的改动（见 manuscript/_v8_build/r12_r13_diff.md）")
