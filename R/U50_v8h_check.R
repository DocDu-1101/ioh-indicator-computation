# ============================================================
# U50（R20）：v10 → v11 的逐行核对 → output_safe/U50_v8h_check.md
#   1. 正文五节：从替换源 R20_正文五节_替换源_20261103.md 的同名五节出发，独立地依次做 R/U50b_text.R 记录的改动（[N]、R 的版本、删去的文字、上标换号），结果与 manuscript_v11.md 的五节逐行相同
#   2. 正文五节之外：v10 与 v11 行数相同；不同的行只有 Key Points 的 Findings 一句、字数行与文献表中换号的 5 条，且换号的每条与 v10 中对应旧编号的文献逐字相同
#   3. 补充材料：同 R/U49_v8h_check.R（记录：manuscript/_v11_build/U50_supp_record.rds）；4. 在线档案：v10 与 v11 逐字节相同
#   运行：Rscript --vanilla R/U50_v8h_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"; one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }
REC <- readRDS(file.path(MS, "_v11_build", "U50_supp_record.rds")); TR <- readRDS(file.path(MS, "_v11_build", "U50b_text_record.rds")); MAP <- TR$MAP
M0 <- rd(file.path(MS, "manuscript_v10.md")); M1 <- rd(file.path(MS, "manuscript_v11.md")); SRC <- rd(file.path(MS, "v4_input", "R20_正文五节_替换源_20261103.md"))
SEC <- c("## Abstract", "## Introduction", "## Methods", "## Results", "## Discussion")
blk <- function(y, h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1]; if (is.na(b)) b <- length(y) + 1L; c(a = a, b = b) }
core <- function(z) { k <- which(nzchar(z) & z != "---"); z[min(k):max(k)] }
sec <- function(y, h) { p <- blk(y, h); core(y[(p[["a"]] + 1):(p[["b"]] - 1)]) }
# 1. 五节
toks <- function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))
rng <- function(v) { v <- sort(v); s <- split(v, cumsum(c(1, diff(v) != 1))); paste(unlist(lapply(s, function(g) if (length(g) >= 3) paste0(g[1], "-", g[length(g)]) else as.character(g))), collapse = ",") }   # 连续 3 篇以上写作范围
remap <- function(x) { for (i in seq_along(x)) { m <- gregexpr("<sup>[0-9][0-9,-]*</sup>", x[i]); if (m[[1]][1] == -1) next
  regmatches(x[i], m) <- list(vapply(regmatches(x[i], m)[[1]], function(s) paste0("<sup>", rng(unname(MAP[as.character(toks(gsub("</?sup>", "", s)))])), "</sup>"), "")) }; x }
ED <- rbind(c("[N] of 2,000 resamples could not be fitted", "745 of 2,000 resamples could not be fitted"), c("Analyses used R.", "Analyses used R 4.6.1."),
  c(" Downsampling beat-to-beat data overestimated hypotension elsewhere, under a different time scale and event rule.<sup>11</sup>", ""), c("Source order came next: carrying each source forward separately", "Carrying each source forward separately"))
stopifnot(length(TR$DEL) == 2)                                                                     # U50b 记录的删改：Downsampling 一句与补充 01 第 1 节第 1 项
okS <- TRUE; for (h in SEC) { z <- sec(SRC, h); for (k in seq_len(nrow(ED))) z <- gsub(ED[k, 1], ED[k, 2], z, fixed = TRUE); z <- remap(z); if (!identical(z, sec(M1, h))) okS <- FALSE }
# 2. 五节之外
outside <- function(y) { r <- rep(TRUE, length(y)); for (h in SEC) { p <- blk(y, h); r[(p[["a"]] + 1):(p[["b"]] - 1)] <- FALSE }; y[r] }
O0 <- outside(M0); O1 <- outside(M1); dO <- which(O0 != O1)
kp <- startsWith(O1[dO], "- **Findings:**") & grepl("under the rules used left about a fifth of cases indeterminate", O1[dO], fixed = TRUE)
wc <- startsWith(O1[dO], "**Word counts:**")
rf <- vapply(dO, function(i) { if (!grepl("^3[1-5][.] ", O1[i])) return(FALSE); n <- as.integer(sub("^([0-9]+)[.] .*$", "\\1", O1[i])); o <- as.integer(names(MAP)[MAP == n])
  sub("^[0-9]+[.] ", "", O1[i]) == sub("^[0-9]+[.] ", "", O0[startsWith(O0, paste0(o, ". "))]) }, TRUE)
okO <- length(O0) == length(O1) && length(dO) == 7 && all(kp | wc | rf) && sum(kp) == 1 && sum(wc) == 1 && sum(rf) == 5
okM <- okS && okO
# 3. 补充材料
hit <- function(s, keys) any(vapply(keys, function(k) grepl(k, s, fixed = TRUE), TRUE))
C0 <- rd(file.path(MS, "supplement_v10.md")); C1 <- rd(file.path(MS, "supplement_v11.md"))
guide <- function(x) { a <- which(x == "## Guide to the Supplementary Material"); b <- which(grepl("^## S1[.] ", x)); a:(b - 1) }
g0 <- guide(C0); g1 <- guide(C1)
gone <- which(nzchar(C0) & !(C0 %in% C1)); new <- which(nzchar(C1) & !(C1 %in% C0))
badG <- gone[!(gone %in% g0) & !vapply(C0[gone], hit, TRUE, keys = REC$LOG$old)]
badN <- new[!(new %in% g1) & !(C1[new] %in% REC$ROWS) & !vapply(C1[new], hit, TRUE, keys = REC$LOG$new)]
okA <- identical(md5(file.path(MS, "online_archive_v10.md")), md5(file.path(MS, "online_archive_v11.md")))
ok <- okM && okA && !length(badG) && !length(badN)
writeLines(c("# V8h（v10 → v11）：逐行核对（R/U50_v8h_check.R 自动生成）", "", sprintf("生成：%s。v11：manuscript_v11.md（MD5 %s）、supplement_v11.md（MD5 %s）、online_archive_v11.md（MD5 %s）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(file.path(MS, "manuscript_v11.md")), md5(file.path(MS, "supplement_v11.md")), md5(file.path(MS, "online_archive_v11.md"))), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
  sprintf("- 正文五节：由替换源独立做记录的改动（[N]、R 的版本、删去的 2 处、上标换号）后，与 v11 逐行相同：%s", if (okS) "是" else "**否**"),
  sprintf("- 正文五节之外：v10 与 v11 不同的 %d 行只有 Key Points 的 Findings 一句、字数行与换号的 5 条文献（每条与 v10 中对应旧编号的文献逐字相同）：%s", length(dO), if (okO) "是" else "**否**"),
  sprintf("- 补充材料：v10 中不再逐字出现的行 %d 行（导读中 %d 行，含记录的原文 %d 行，不属于两者 %d 行）；v11 中新出现的行 %d 行（导读中 %d 行，S2.2 表末 %d 行，含记录的新文 %d 行，不属于三者 %d 行）",
    length(gone), sum(gone %in% g0), sum(!(gone %in% g0)) - length(badG), length(badG), length(new), sum(new %in% g1), sum(C1[new] %in% REC$ROWS & !(new %in% g1)), sum(!(new %in% g1) & !(C1[new] %in% REC$ROWS)) - length(badN), length(badN)),
  sprintf("- 在线档案：v10 与 v11 逐字节相同：%s", if (okA) "是" else "**否**")), file.path("output_safe", "U50_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V8h(v10->v11) %s; five sections %s; outside lines %d; supplement gone %d (bad %d), new %d (bad %d)\n", if (ok) "PASS" else "FAIL", okS, length(dO), length(gone), length(badG), length(new), length(badN)))
