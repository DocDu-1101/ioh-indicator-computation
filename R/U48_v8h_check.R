# ============================================================
# U48（R18b）：v9 → v9b 的逐行核对（同 R/U46_v8h_check.R 的思路）→ output_safe/U48_v8h_check.md
#   1. 正文：manuscript_v9.md 与 v9b 只差两行（E6 一句与字数行；R/U48_text.R 已断言），这里再核对一次
#   2. 补充材料：v9 中不再逐字出现的行，都含有 R/U48_supplement.R 记录的某处原文，或在导读中；v9b 中新出现的行，都含有记录的新文、是 S2.2 新加的行，或在导读中
#   3. 在线档案：v9 与 v9b 逐字节相同
#   运行：Rscript --vanilla R/U48_v8h_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"
REC <- readRDS(file.path(MS, "_v9b_build", "U48_supp_record.rds"))
M9 <- rd(file.path(MS, "manuscript_v9.md")); M9b <- rd(file.path(MS, "manuscript_v9b.md")); okM <- length(M9) == length(M9b) && sum(M9 != M9b) == 2
C9 <- rd(file.path(MS, "supplement_v9.md")); C9b <- rd(file.path(MS, "supplement_v9b.md"))
guide <- function(x) { a <- which(x == "## Guide to the Supplementary Material"); b <- which(grepl("^## S1[.] ", x)); a:(b - 1) }
g9 <- guide(C9); g9b <- guide(C9b)
gone <- which(nzchar(C9) & !(C9 %in% C9b)); new <- which(nzchar(C9b) & !(C9b %in% C9))
hit <- function(s, keys) any(vapply(keys, function(k) grepl(k, s, fixed = TRUE), TRUE))
badG <- gone[!(gone %in% g9) & !vapply(C9[gone], hit, TRUE, keys = REC$LOG$old)]
badN <- new[!(new %in% g9b) & !(C9b[new] %in% REC$ROWS) & !vapply(C9b[new], hit, TRUE, keys = REC$LOG$new)]
okA <- identical(md5(file.path(MS, "online_archive_v9.md")), md5(file.path(MS, "online_archive_v9b.md")))
ok <- okM && okA && !length(badG) && !length(badN)
writeLines(c("# V8h（v9 → v9b）：逐行核对（R/U48_v8h_check.R 自动生成）", "", sprintf("生成：%s。v9b：manuscript_v9b.md（MD5 %s）、supplement_v9b.md（MD5 %s）、online_archive_v9b.md（MD5 %s）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(file.path(MS, "manuscript_v9b.md")), md5(file.path(MS, "supplement_v9b.md")), md5(file.path(MS, "online_archive_v9b.md"))), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
  sprintf("- 正文：v9 与 v9b 只差 2 行：%s", if (okM) "是" else "**否**"),
  sprintf("- 补充材料：v9 中不再逐字出现的行 %d 行（导读中 %d 行，含记录的原文 %d 行，不属于两者 %d 行）；v9b 中新出现的行 %d 行（导读中 %d 行，S2.2 新加 %d 行，含记录的新文 %d 行，不属于三者 %d 行）",
    length(gone), sum(gone %in% g9), length(gone) - sum(gone %in% g9) - length(badG), length(badG), length(new), sum(new %in% g9b), sum(C9b[new] %in% REC$ROWS), length(new) - sum(new %in% g9b) - sum(C9b[new] %in% REC$ROWS) - length(badN), length(badN)),
  sprintf("- 在线档案：v9 与 v9b 逐字节相同：%s", if (okA) "是" else "**否**")), file.path("output_safe", "U48_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V8h(v9->v9b) %s; supplement gone %d (bad %d), new %d (bad %d)\n", if (ok) "PASS" else "FAIL", length(gone), length(badG), length(new), length(badN)))
