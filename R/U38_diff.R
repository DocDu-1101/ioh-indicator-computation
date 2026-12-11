# ============================================================
# U38 第 1 步：r13 → r14 的改动是否只有指令第 1.1 节的 5 处 → manuscript/_v8c_build/r13_r14_diff.md
#   逐行比较，列出每一处不同的词语；超出 5 处就停下（stop）
#   运行：Rscript --vanilla R/U38_diff.R
# ============================================================
A <- "manuscript/v4_input/manuscript_v4_draft_r13.md"; B <- "manuscript/v4_input/manuscript_v4_draft_r14.md"
stopifnot(unname(tools::md5sum(A)) == "e3ff7e7b6818954ef0eaaa2ad916575e", unname(tools::md5sum(B)) == "c6c6fa829523e29592d97d27d5de9005")
a <- readLines(A, encoding = "UTF-8", warn = FALSE); b <- readLines(B, encoding = "UTF-8", warn = FALSE); stopifnot(length(a) == length(b))
wd <- function(x, y) { X <- strsplit(x, " ", fixed = TRUE)[[1]]; Y <- strsplit(y, " ", fixed = TRUE)[[1]]
  i <- 1; while (i <= min(length(X), length(Y)) && X[i] == Y[i]) i <- i + 1
  j <- 0; while (j < min(length(X), length(Y)) - i + 1 && X[length(X) - j] == Y[length(Y) - j]) j <- j + 1
  dr <- function(Z) { z <- Z[seq_len(length(Z) - j)]; if (i > 1) z[-seq_len(i - 1)] else z }; c(old = paste(dr(X), collapse = " "), new = paste(dr(Y), collapse = " ")) }
sec <- character(length(b)); cur <- ""; for (i in seq_along(b)) { if (grepl("^#+ ", b[i])) cur <- sub("^#+ ", "", b[i]); sec[i] <- cur }
D <- which(a != b)
rows <- do.call(rbind, lapply(D, function(i) { d <- wd(a[i], b[i]); data.frame(line = i, sec = sec[i], old = d[["old"]], new = d[["new"]], stringsAsFactors = FALSE) }))
CAT <- function(o, n, s) {
  if (grepl("^gynaecological,?$", o) && grepl("^gynecological,?$", n)) return("1 Methods：gynaecological → gynecological")
  if (o == "too short for" && n == "below the >10-minute gap criterion we used to approximate") return("2 Results Q1：BP-02 的写法")
  if (s == "Q3: are the discovery associations confirmed?" && grepl("0[.]92", n)) return("3 Results Q3：相容性比值的范围与 CH3b 的 0.92")
  if (o == "Grey:" && n == "Gray:") return("4 Figure 4 图注：Grey → Gray")
  if (o == "**Acknowledgements:**" && n == "**Acknowledgments:**") return("5 Declarations：Acknowledgements → Acknowledgments")
  "范围外" }
rows$cat <- mapply(CAT, rows$old, rows$new, rows$sec)
dir.create("manuscript/_v8c_build", showWarnings = FALSE)
writeLines(c("# r13 → r14 逐行比较（U38 第 1 步）", "", sprintf("r13 与 r14 都是 %d 行；不同的行 %d 行。", length(a), nrow(rows)), "",
  "| r14 行 | 所在节 | 归类 | r13 中的词语 | r14 中的词语 |", "|---|---|---|---|---|",
  sprintf("| %d | %s | %s | %s | %s |", rows$line, rows$sec, rows$cat, gsub("\\|", "/", rows$old), gsub("\\|", "/", rows$new))), "manuscript/_v8c_build/r13_r14_diff.md", useBytes = TRUE)
cat(sprintf("differing lines %d; out of scope %d\n", nrow(rows), sum(rows$cat == "范围外")))
if (nrow(rows) != 5 || any(rows$cat == "范围外")) stop("r14 有超出指令第 1.1 节的改动（见 manuscript/_v8c_build/r13_r14_diff.md）")
