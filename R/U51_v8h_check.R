# ============================================================
# U51（R20b）：v11 → v11b 的逐行核对 → output_safe/U51_v8h_check.md
#   1. 正文、在线档案：v11 与 v11b 逐字节相同（R20 补充 02 第 1 节：不改）
#   2. 补充材料：同 R/U49_v8h_check.R——v11 中不再逐字出现的行，都含有 R/U51_supplement.R 记录的原文，或在导读中；v11b 中新出现的行，都含有记录的新文、是 S2.2 表末的行，或在导读中；
#      另：S1 只有 3 行不同（说明、STROBE 16(a)、16(c)），且与 manuscript/_supp_parts/U51_S1_checklist.md 的对应行相同
#   运行：Rscript --vanilla R/U51_v8h_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"
REC <- readRDS(file.path(MS, "_v11b_build", "U51_supp_record.rds"))
okM <- identical(md5(file.path(MS, "manuscript_v11.md")), md5(file.path(MS, "manuscript_v11b.md"))); okA <- identical(md5(file.path(MS, "online_archive_v11.md")), md5(file.path(MS, "online_archive_v11b.md")))
hit <- function(s, keys) any(vapply(keys, function(k) grepl(k, s, fixed = TRUE), TRUE))
C0 <- rd(file.path(MS, "supplement_v11.md")); C1 <- rd(file.path(MS, "supplement_v11b.md"))
guide <- function(x) { a <- which(x == "## Guide to the Supplementary Material"); b <- which(grepl("^## S1[.] ", x)); a:(b - 1) }
g0 <- guide(C0); g1 <- guide(C1)
gone <- which(nzchar(C0) & !(C0 %in% C1)); new <- which(nzchar(C1) & !(C1 %in% C0))
badG <- gone[!(gone %in% g0) & !vapply(C0[gone], hit, TRUE, keys = REC$LOG$old)]
badN <- new[!(new %in% g1) & !(C1[new] %in% REC$ROWS) & !vapply(C1[new], hit, TRUE, keys = REC$LOG$new)]
s1 <- function(x) { a <- which(grepl("^## S1[.] ", x)); b <- which(grepl("^## S2[.] ", x)); x[a:(b - 1)] }
S0 <- s1(C0); S1 <- s1(C1); dS <- which(S0 != S1); CL <- gsub("analysed", "analyzed", rd(file.path(MS, "_supp_parts", "U51_S1_checklist.md")), fixed = TRUE)   # 补充材料自 v8c 起用美式拼写
okS1 <- length(S0) == length(S1) && length(dS) == 3 && all(S1[dS] %in% CL) && sum(grepl("Results, Q2, paragraphs 1–2", S1, fixed = TRUE)) == 2 && !any(grepl("Results, Q2, paragraphs 1–3", S1, fixed = TRUE))
ok <- okM && okA && okS1 && !length(badG) && !length(badN)
writeLines(c("# V8h（v11 → v11b）：逐行核对（R/U51_v8h_check.R 自动生成）", "", sprintf("生成：%s。v11b：manuscript_v11b.md（MD5 %s）、supplement_v11b.md（MD5 %s）、online_archive_v11b.md（MD5 %s）",
  format(Sys.time(), "%Y-%m-%d %H:%M"), md5(file.path(MS, "manuscript_v11b.md")), md5(file.path(MS, "supplement_v11b.md")), md5(file.path(MS, "online_archive_v11b.md"))), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
  sprintf("- 正文：v11 与 v11b 逐字节相同：%s；在线档案：v11 与 v11b 逐字节相同：%s", if (okM) "是" else "**否**", if (okA) "是" else "**否**"),
  sprintf("- 补充材料 S1：只有 %d 行不同（说明、STROBE 16(a)、16(c)），都与新出的清单（U51_S1_checklist.md）相同，Q2 的两格为 paragraphs 1–2：%s", length(dS), if (okS1) "是" else "**否**"),
  sprintf("- 补充材料：v11 中不再逐字出现的行 %d 行（导读中 %d 行，含记录的原文 %d 行，不属于两者 %d 行）；v11b 中新出现的行 %d 行（导读中 %d 行，S2.2 表末 %d 行，含记录的新文 %d 行，不属于三者 %d 行）",
    length(gone), sum(gone %in% g0), sum(!(gone %in% g0)) - length(badG), length(badG), length(new), sum(new %in% g1), sum(C1[new] %in% REC$ROWS & !(new %in% g1)), sum(!(new %in% g1) & !(C1[new] %in% REC$ROWS)) - length(badN), length(badN))),
  file.path("output_safe", "U51_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V8h(v11->v11b) %s; S1 lines %d; supplement gone %d (bad %d), new %d (bad %d)\n", if (ok) "PASS" else "FAIL", length(dS), length(gone), length(badG), length(new), length(badN)))
