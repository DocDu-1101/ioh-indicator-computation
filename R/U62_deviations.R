# ============================================================
# U62（R23 指令第 5 步）：deviations.md 的 U44 一条补一句（中文，指令原文）→ 记录 output_safe/U62_deviations.md
#   U44 一条第二栏「冻结之后的其他改动」已有 (a)–(g)，新句接在 (g) 之后，记作 (h)；句子本身照指令原文。其他行不改（断言）
#   在线档案 A2 的英文一句由 R/U62_archive.R 加；补充材料 S2.7 的 U44 一行没有提到固定句的措辞澄清，不改（R/U62_supplement.R 断言）
#   运行：Rscript --vanilla R/U62_deviations.R（已加过就只核对，不重复加）
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
F <- "deviations.md"; D <- rd(F); T0 <- tempfile(fileext = ".md"); stopifnot(system2("git", c("show", "ms-draft-v13-pre:deviations.md"), stdout = T0) == 0); D0 <- rd(T0)
S <- "2026-11-04（r23）：正文方法中 U44 一句，\"masking test\" 改为 \"masking stress test\"，并在 \"carry-forward\" 前加 \"arterial-only\"，找回呈现约定原句中的两项事实（试验名称、只用动脉来源）；数字、顺序与位置不变。"
AN <- "删去的两处数字在补充材料 S11.4 与表 2 中。 |"
k <- which(startsWith(D, "| 2026-11-01 | 【U44：记录遮挡压力测试")); stopifnot(length(k) == 1)
if (!grepl(S, D[k], fixed = TRUE)) {
  stopifnot(identical(D, D0), lengths(regmatches(D[k], gregexpr(AN, D[k], fixed = TRUE))) == 1, grepl("(g) 2026-11-03（R20）", D[k], fixed = TRUE), !grepl("(h) ", D[k], fixed = TRUE))
  old <- D[k]; D[k] <- sub(AN, paste0("删去的两处数字在补充材料 S11.4 与表 2 中。 (h) ", S, " |"), D[k], fixed = TRUE)
  con <- file(F, "wb"); writeBin(charToRaw(paste0(paste(enc2utf8(D), collapse = "\r\n"), "\r\n")), con); close(con)        # 原文件为 CRLF、无 BOM
  stopifnot(identical(rd(F), D))
}
D <- rd(F); dif <- which(D != D0); stopifnot(length(D) == length(D0), identical(dif, k), sum(grepl(S, D, fixed = TRUE)) == 1)
writeLines(c("# U62：deviations.md 的 U44 一条补一句（R23 第 5 步；R/U62_deviations.R 自动生成）", "", sprintf("生成：%s。deviations.md MD5 %s（v13 时 %s）", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F), md5(T0)), "",
  sprintf("- 与 tag ms-draft-v13-pre 相比只差第 %d 行（U44 一条）；该行末尾在 (g) 之后加 \"(h) \" 与指令原文一句：", k), "", paste0("  > ", S), "",
  "- 在线档案 A2 的英文一句见 output_safe/U62_archive.md；补充材料 S2.7 的 U44 一行没有提到固定句的措辞澄清，按指令不改"), file.path("output_safe", "U62_deviations.md"), useBytes = TRUE)
cat(sprintf("deviations.md: line %d updated; md5 %s\n", k, md5(F)))
