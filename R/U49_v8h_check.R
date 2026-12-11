# ============================================================
# U49（R19）：v9b → v10 的逐行核对（同 R/U48_v8h_check.R 的思路）→ output_safe/U49_v8h_check.md
#   1. 正文：manuscript_v9b.md 与 v10 行数相同；不同的行，v9b 一侧都含有 R/U48c_text.R（补充 03 第 1 条）或 R/U49_text.R（P1–P6、字数行）记录的某处原文，v10 一侧都含有记录的新文
#   2. 补充材料：v9b 中不再逐字出现的行，都含有 R/U49_supplement.R 记录的某处原文，或在导读中；v10 中新出现的行，都含有记录的新文、是 S2.2 的表末行，或在导读中
#   3. 在线档案：v9b 与 v10 逐字节相同
#   运行：Rscript --vanilla R/U49_v8h_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"
REC <- readRDS(file.path(MS, "_v10_build", "U49_supp_record.rds"))
lg <- unlist(lapply(file.path("output_safe", c("U48c_text.md", "U49_text.md")), function(f) grep("^- [^「]+：「.*」→「.*」$", rd(f), value = TRUE)))
MO <- sub("^- [^「]+：「(.*)」→「(.*)」$", "\\1", lg); MN <- sub("^- [^「]+：「(.*)」→「(.*)」$", "\\2", lg); stopifnot(length(lg) == 9)   # 补充 03 第 1 条与字数行（U48c）+ P1–P6 与字数行（U49）
hit <- function(s, keys) any(vapply(keys, function(k) grepl(k, s, fixed = TRUE), TRUE))
M0 <- rd(file.path(MS, "manuscript_v9b.md")); M1 <- rd(file.path(MS, "manuscript_v10.md")); dM <- which(M0 != M1)
okM <- length(M0) == length(M1) && length(dM) >= 1 && all(vapply(M0[dM], hit, TRUE, keys = MO)) && all(vapply(M1[dM], hit, TRUE, keys = MN[-match("abstract 396, introduction 382, discussion 972, body of text excluding abstract and references 3,944", MN)]))
C0 <- rd(file.path(MS, "supplement_v9b.md")); C1 <- rd(file.path(MS, "supplement_v10.md"))
guide <- function(x) { a <- which(x == "## Guide to the Supplementary Material"); b <- which(grepl("^## S1[.] ", x)); a:(b - 1) }
g0 <- guide(C0); g1 <- guide(C1)
gone <- which(nzchar(C0) & !(C0 %in% C1)); new <- which(nzchar(C1) & !(C1 %in% C0))
badG <- gone[!(gone %in% g0) & !vapply(C0[gone], hit, TRUE, keys = REC$LOG$old)]
badN <- new[!(new %in% g1) & !(C1[new] %in% REC$ROWS) & !vapply(C1[new], hit, TRUE, keys = REC$LOG$new)]
okA <- identical(md5(file.path(MS, "online_archive_v9b.md")), md5(file.path(MS, "online_archive_v10.md")))
ok <- okM && okA && !length(badG) && !length(badN)
writeLines(c("# V8h（v9b → v10）：逐行核对（R/U49_v8h_check.R 自动生成）", "", sprintf("生成：%s。v10：manuscript_v10.md（MD5 %s）、supplement_v10.md（MD5 %s）、online_archive_v10.md（MD5 %s）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(file.path(MS, "manuscript_v10.md")), md5(file.path(MS, "supplement_v10.md")), md5(file.path(MS, "online_archive_v10.md"))), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
  sprintf("- 正文：v9b 与 v10 行数相同，不同的 %d 行都只含记录的改动（补充 03 第 1 条、P1–P6、字数行）：%s", length(dM), if (okM) "是" else "**否**"),
  sprintf("- 补充材料：v9b 中不再逐字出现的行 %d 行（导读中 %d 行，含记录的原文 %d 行，不属于两者 %d 行）；v10 中新出现的行 %d 行（导读中 %d 行，S2.2 表末 %d 行，含记录的新文 %d 行，不属于三者 %d 行）",
    length(gone), sum(gone %in% g0), sum(!(gone %in% g0)) - length(badG), length(badG), length(new), sum(new %in% g1), sum(C1[new] %in% REC$ROWS & !(new %in% g1)), sum(!(new %in% g1) & !(C1[new] %in% REC$ROWS)) - length(badN), length(badN)),
  sprintf("- 在线档案：v9b 与 v10 逐字节相同：%s", if (okA) "是" else "**否**")), file.path("output_safe", "U49_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V8h(v9b->v10) %s; manuscript lines %d; supplement gone %d (bad %d), new %d (bad %d)\n", if (ok) "PASS" else "FAIL", length(dM), length(gone), length(badG), length(new), length(badN)))
