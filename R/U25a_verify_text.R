# verify_text_revision.py 的 R 改写（本机无 Python）：表格数字指纹、历史文件 SHA256、38 条文献与引用、措辞。
# 只有「从另一目录重新构建、逐字节一致」一项无法用 R 重做（需要运行 build_v3.py），不跑
.libPaths(c("C:/mover/mover_gi_project/renv/library/windows/R-4.6/x86_64-w64-mingw32", .libPaths()))
suppressPackageStartupMessages({ library(jsonlite); library(digest) })
HERE <- commandArgs(TRUE)[1]
rd <- function(f) { x <- readBin(f, "raw", file.size(f)); s <- rawToChar(x); Encoding(s) <- "UTF-8"; s }
sha <- function(f) digest(file = f, algo = "sha256")
num_re <- "[+\\-\u2212]?\\d+(?:,\\d{3})*(?:\\.\\d+)?(?:[eE][+\\-]?\\d+)?"
fingerprints <- function(text) {
  lines <- c(strsplit(gsub("\r\n?", "\n", text), "\n", fixed = TRUE)[[1]], ""); out <- list(); cur <- character()
  for (ln in lines) {
    if (startsWith(ln, "|")) { cur <- c(cur, ln) } else if (length(cur)) {
      if (length(cur) < 3) stop("Incomplete Markdown table")
      rows <- cur[-(1:2)]
      tok <- lapply(rows, function(r) regmatches(r <- gsub("\\bBP-\\d+\\b", "BP-ID", r, perl = TRUE), gregexpr(num_re, r, perl = TRUE))[[1]])
      blob <- paste0("[", paste(vapply(tok, function(t) paste0("[", paste0("\"", t, "\"", collapse = ","), "]"), ""), collapse = ","), "]")
      blob <- gsub("[\"\"]", "[]", blob, fixed = TRUE)                              # 空行：Python 输出 []
      out[[length(out) + 1]] <- list(rows = length(rows), numeric_sha256 = digest(enc2utf8(blob), algo = "sha256", serialize = FALSE))
      cur <- character() } }
  out }
bl <- fromJSON(file.path(HERE, "text_revision_baseline.json"), simplifyVector = FALSE)
for (f in names(bl$tables)) {
  act <- fingerprints(rd(file.path(HERE, f))); exp <- bl$tables[[f]]
  ok <- length(act) == length(exp) && all(mapply(function(a, e) a$rows == e$rows && a$numeric_sha256 == e$numeric_sha256, act, exp))
  if (!ok) stop("FAIL: table numerical content changed in ", f)
  cat(sprintf("PASS: unchanged numerical content in %d tables: %s\n", length(act), f)) }
for (f in names(bl$unchanged_files)) { if (sha(file.path(HERE, f)) != bl$unchanged_files[[f]]) stop("FAIL: historical input changed: ", f); cat("PASS: historical file unchanged:", f, "\n") }
ms <- rd(file.path(HERE, "manuscript_v3.md")); ms <- gsub("\r\n", "\n", ms, fixed = TRUE)
parts <- strsplit(ms, "## References\n", fixed = TRUE)[[1]]; body <- parts[1]; refs <- paste(parts[-1], collapse = "## References\n")
m <- regmatches(refs, gregexpr("(?m)^(\\d+)\\. (.+)$", refs, perl = TRUE))[[1]]
ids <- as.integer(sub("^(\\d+)\\. .*$", "\\1", m)); ent <- setNames(sub("^\\d+\\. ", "", m), ids)
if (!setequal(ids, 1:38) || length(ids) != 38) stop("FAIL: expected exactly 38 consecutively numbered references")
grp <- regmatches(body, gregexpr("<sup>([0-9,\\-\u2013\\s]+)</sup>", body, perl = TRUE))[[1]]
cited <- integer()
for (g in gsub("</?sup>", "", grp)) for (p in strsplit(g, ",", fixed = TRUE)[[1]]) { b <- as.integer(strsplit(trimws(p), "[-\u2013]", perl = TRUE)[[1]]); cited <- c(cited, seq(b[1], b[length(b)])) }
if (!setequal(unique(cited), 1:38)) stop("FAIL: citations and reference list do not agree")
for (x in list(c(19, "von Elm"), c(20, "Benchimol"), c(31, "Lipsitch"))) if (!grepl(x[2], ent[[x[1]]], fixed = TRUE)) stop("FAIL: supplementary reference map changed: ", x[2])
cat("PASS: 38 references and matching citations; STROBE 19, RECORD 20, Lipsitch 31\n")
supp <- rd(file.path(HERE, "supplement_additions_v3.md")); comb <- paste(ms, supp)
for (p in c("No metric met the pre-specified criteria for preference", "equivalence for larger contrasts was not established",
            "only under the mechanisms and parameter settings studied", "not a validated complication endpoint")) if (!grepl(p, comb, fixed = TRUE)) stop("FAIL: missing required wording: ", p)
for (p in c("Ward hypotension", "ward readings", "P (ward)", "location not recorded", "Capped at 15 min (MPOG BP-03 met)")) if (grepl(p, supp, fixed = TRUE)) stop("FAIL: obsolete supplementary wording: ", p)
for (p in c("Continuous associations transferred", "in which case the adjusted estimates are conservative.", "No metric fitted better than cumulative minutes.")) if (grepl(p, ms, fixed = TRUE)) stop("FAIL: obsolete manuscript wording: ", p)
cat("PASS: reviewed terminology and scope of conclusions\n")
cat("NOT RUN (no Python on this machine): rebuild with build_v3.py and byte-for-byte comparison; the bundled manuscript_v3.md is used as delivered\n")
