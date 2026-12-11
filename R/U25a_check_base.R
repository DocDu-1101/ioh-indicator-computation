# check_base.py 的 R 逐字改写（本机无 Python）：把 U22 两句应用到底稿，再与 ms-draft-v2d 的 manuscript.md 逐字比较
# 用法：Rscript check_base.R base_v2d_reconstructed.md _v2d.md   输出 IDENTICAL，或把差异写到 U25a_base_diff.txt
args <- commandArgs(TRUE)
rd <- function(f) { x <- readBin(f, "raw", file.size(f)); if (length(x) >= 3 && all(x[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) x <- x[-(1:3)]; rawToChar(x) }
U22 <- list(
  c("A previous report compared intraoperative blood pressure and hypotension between the INSPIRE and MOVER databases<sup>8</sup>.",
    "A descriptive comparison of the INSPIRE and MOVER databases found that mean arterial pressure was recorded about every 5 minutes in INSPIRE and about every minute in MOVER<sup>8</sup>, so hypotension exposures derived from different databases may not be directly comparable."),
  c("To our knowledge, no previous study has compared processed and full-resolution exposures within the same patients.",
    "To our knowledge, no previous study has examined, within the same patients, whether such processing changes the estimated association between hypotension and an outcome; the descriptive comparison of INSPIRE and MOVER did not analyse outcomes or reprocess the same patients' data<sup>8</sup>."))
base <- rd(args[1]); Encoding(base) <- "UTF-8"
for (p in U22) { n <- lengths(regmatches(base, gregexpr(p[1], base, fixed = TRUE))); if (n != 1) stop("U22 anchor found ", n, " times in base: ", substr(p[1], 1, 70))
  base <- sub(p[1], p[2], base, fixed = TRUE) }
v2d <- rd(args[2]); Encoding(v2d) <- "UTF-8"
norm <- function(t) { t <- gsub("\r\n", "\n", t, fixed = TRUE); t <- gsub("\r", "\n", t, fixed = TRUE)
  l <- strsplit(t, "\n", fixed = TRUE)[[1]]; if (endsWith(t, "\n")) l <- c(l, "")
  t <- paste(sub("[[:space:]]+$", "", l, perl = TRUE), collapse = "\n"); paste0(gsub("^[[:space:]]+|[[:space:]]+$", "", t, perl = TRUE), "\n") }
a <- norm(base); b <- norm(v2d)
if (identical(a, b)) cat("IDENTICAL\n") else {
  la <- strsplit(a, "\n", fixed = TRUE)[[1]]; lb <- strsplit(b, "\n", fixed = TRUE)[[1]]
  out <- c("--- base+U22", "+++ ms-draft-v2d", paste0("-", setdiff(la, lb)), paste0("+", setdiff(lb, la)))
  writeLines(out, "U25a_base_diff.txt", useBytes = TRUE); cat("DIFFERENT: changed lines =", length(setdiff(la, lb)) + length(setdiff(lb, la)), "\n") }
