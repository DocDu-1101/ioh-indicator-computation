# ============================================================
# U64（R24 指令第 4 步）：在线档案 v14 → manuscript/online_archive_v15.md；记录 → output_safe/U64_archive.md
#   1. A14 整节换为第 4 版：manuscript/v4_input/R24_A14_Record_of_AI_tool_use_v4_20261105.md（MD5 4327a8fa5813486c9edf1062100d10da）分隔线以下的英文，逐字放入；
#      与 v14 的 A14（第 3 版）逐行比对，记录去掉与加入的行（只记录）
#   2. 编号说明（目录行）："… uses the numbering of Supplementary File 1 of draft v14." → "… of draft v15."（"added for draft v13" 是 A14 加入的时间，照旧，同 R23 待决定第 2 条的答复）
#   断言：A14 中没有 {{、汉字、本机路径；与 v14 相比只差这两处（A14、编号说明一行）
#   运行：Rscript --vanilla R/U64_archive.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
MS <- "manuscript"; OB <- file.path(MS, "_v15_build"); dir.create(OB, showWarnings = FALSE); FA <- file.path(MS, "v4_input", "R24_A14_Record_of_AI_tool_use_v4_20261105.md")
stopifnot(md5(FA) == "4327a8fa5813486c9edf1062100d10da", system2("git", c("diff", "--quiet", "ms-draft-v14b-pre", "--", "manuscript/online_archive_v14.md")) == 0,
  md5(file.path(MS, "online_archive_v14.md")) == "9538367d229031cef965cfda597ac5cb")
A <- rd(file.path(MS, "online_archive_v14.md")); S <- rd(FA)
k <- one(S == "---"); A14 <- S[(k + 1):length(S)]; while (length(A14) && !nzchar(A14[1])) A14 <- A14[-1]; while (length(A14) && !nzchar(A14[length(A14)])) A14 <- A14[-length(A14)]
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
stopifnot(A14[1] == "## A14. Record of AI tool use", !any(grepl("{{", A14, fixed = TRUE)), !any(grepl(HANX, A14)), !any(grepl("C:\\\\|/c/|Users|mover_gi_project|[.]md\\b", A14, perl = TRUE)))
# ---------- 1. A14 整节替换 ----------
k14 <- one(A == "## A14. Record of AI tool use"); stopifnot(A[k14 - 1] == "", !any(grepl("^## A[0-9]+[.] ", A[(k14 + 1):length(A)])), sum(grepl("^## A[0-9]+[.] ", A)) == 14)
O14 <- A[k14:length(A)]; while (!nzchar(O14[length(O14)])) O14 <- O14[-length(O14)]
d14 <- list(gone = setdiff(O14, A14), added = setdiff(A14, O14))
# ---------- 2. 编号说明（目录行） ----------
L2o <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v14."
L2n <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v15."
B <- A; kn <- one(B == L2o); B[kn] <- L2n
B <- c(B[seq_len(k14 - 1)], A14)
# ---------- 核对与写出 ----------
dif <- which(B[seq_len(k14 - 1)] != A[seq_len(k14 - 1)]); stopifnot(identical(dif, kn))
stopifnot(identical(B[k14:length(B)], A14), sum(grepl("^## A[0-9]+[.] ", B)) == 14, !any(grepl(HANX, B)))
writeLines(B, file.path(MS, "online_archive_v15.md"), useBytes = TRUE); stopifnot(identical(rd(file.path(MS, "online_archive_v15.md")), B))
saveRDS(list(A14 = A14, O14 = O14, d14 = d14, kn = kn, k14 = k14, L2o = L2o, L2n = L2n), file.path(OB, "U64_archive_record.rds"))   # 供 R/U64_v8h_check.R
esc <- function(s) gsub("|", "/", s, fixed = TRUE)
writeLines(c("# U64：在线档案 v14 → v15（R/U64_archive.R 自动生成）", "", sprintf("生成：%s。A14 来源：R24_A14_Record_of_AI_tool_use_v4_20261105.md（MD5 %s）", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(FA)), "",
  sprintf("- online_archive_v15.md %d 行（MD5 %s）；v14 %d 行（MD5 %s）", length(B), md5(file.path(MS, "online_archive_v15.md")), length(A), md5(file.path(MS, "online_archive_v14.md"))),
  sprintf("- A14 之前（第 1–%d 行）只差第 %d 行（编号说明，目录行）", k14 - 1, kn),
  sprintf("- A14（第 %d 行起）整节换为第 4 版（%d 行；v14 为 %d 行）。与 v14 的 A14 相比：去掉 %d 行、加入 %d 行（列在下面）", k14, length(A14), length(O14), length(d14$gone), length(d14$added)),
  "- A14 中没有 {{、汉字与本机路径；写出后读回，与内存中的内容逐行相同", "",
  "## A14：v14 中有、v15 中没有的行", "", paste0("- ", esc(d14$gone)), "", "## A14：v15 新加的行", "", paste0("- ", esc(d14$added)), "",
  "## 编号说明（目录行）", "", paste0("- 原文：", L2o), paste0("- 新文：", L2n)), file.path("output_safe", "U64_archive.md"), useBytes = TRUE)
cat(sprintf("online_archive_v15.md %d lines; A14 %d lines (-%d +%d); note line %d\n", length(B), length(A14), length(d14$gone), length(d14$added), kn))
