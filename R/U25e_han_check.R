# ============================================================
# U25e 第 4 项：翻译核对——v5 的英文文件中不得有汉字（指令「Translation check: no Han in new English text」）→ output_safe/U25e_han_check.txt
#   manuscript/supplement_v5.md、manuscript/online_archive_v5.md、STROBE/RECORD 清单的 md 与 S1 表：不得有任何汉字
#   manuscript/manuscript_v5.md：汉字只允许出现在作者的「[待确认…]」占位中（r7 原有，按补充决定 v3 第 3 项保持不变）
#   运行：Rscript --vanilla R/U25e_han_check.R
# ============================================================
rl <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
HAN <- "[\\x{4e00}-\\x{9fff}\\x{3400}-\\x{4dbf}]"; FWP <- "[\\x{3000}-\\x{303f}\\x{ff00}-\\x{ffef}]"   # 汉字；全角标点另计（v4 原样收录的 U29c 表中有全角括号，只记录，见待决定）
F0 <- c("manuscript/supplement_v5.md", "manuscript/online_archive_v5.md", "manuscript/checklists/_build/STROBE_cohort_v5_completed.md", "manuscript/_supp_parts/U25e_S1_checklist.md",
        "manuscript/_supp_parts/U25e_S2_parts.md", "manuscript/_supp_parts/U25e_S7_definitions.md", "manuscript/_supp_parts/U25e_S8_groups.md")
cnt <- function(f) { x <- rl(f); if (basename(f) == "U25e_S2_parts.md") x <- x[!grepl("^<!--", x)]; c(lines = length(x), han = sum(grepl(HAN, x, perl = TRUE)), fwp = sum(grepl(FWP, x, perl = TRUE))) }
R0 <- t(vapply(F0, cnt, c(lines = 0, han = 0, fwp = 0)))
ms <- rl("manuscript/manuscript_v5.md"); ph <- gsub("\\[待确认[^]]*\\]", "", ms); hm <- which(grepl(HAN, ph, perl = TRUE))
nph <- sum(lengths(regmatches(ms, gregexpr("\\[待确认[^]]*\\]", ms))))
ok <- all(R0[, "han"] == 0) && length(hm) == 0
L <- c(sprintf("U25e 汉字核对（%s；R/U25e_han_check.R）", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
       sprintf("- %s：%d 行，含汉字 %d 行；含全角标点 %d 行（只记录）", rownames(R0), R0[, "lines"], R0[, "han"], R0[, "fwp"]),
       sprintf("- manuscript/manuscript_v5.md：作者的「[待确认…]」占位 %d 处（保留）；占位之外含汉字 %d 行%s", nph, length(hm), if (length(hm)) paste0("（第 ", paste(hm, collapse = "、"), " 行）") else ""), "",
       sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "", "被核对文件：", sprintf("MD5 %s %s", unname(tools::md5sum(c(F0, "manuscript/manuscript_v5.md"))), c(F0, "manuscript/manuscript_v5.md")))
writeLines(L, file.path("output_safe", "U25e_han_check.txt"), useBytes = TRUE); cat(L[3:(length(F0) + 4)], sep = "\n"); cat(L[length(F0) + 6], "\n")
