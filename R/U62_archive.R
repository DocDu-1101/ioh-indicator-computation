# ============================================================
# U62（R23 指令第 6 步）：在线档案 v13 → manuscript/online_archive_v14.md；记录 → output_safe/U62_archive.md
#   1. A14 整节换为第 3 版：manuscript/v4_input/R23_A14_Record_of_AI_tool_use_v3_20261104.md（MD5 b00f38d84e6a3f30f27aee025218d0cd）分隔线以下的英文，逐字放入；
#      与 v13 的 A14 逐行比对，只应差监督说明的三处（Claude Science 一行的截止日期；A14.2 的小标题；A14.2 加 CS19 一行）
#   2. A2 的 U44 一条：第二栏末尾（A13.7 的注之后）加第 5 步的英文一句（指令原文）
#   3. 目录行（作者 2026-11-04 指示：开头那行编号说明随 v14 改为 "draft v14"，算作目录行）：
#      "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v13." 中，所用编号的版本改为 draft v14；
#      "added for draft v13" 是 A14 加入的时间，照旧
#   断言：A14 中没有 {{、汉字、本机路径；与 v13 相比只差这三处（A14、A2 一行、编号说明一行）
#   运行：Rscript --vanilla R/U62_archive.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
MS <- "manuscript"; OB <- file.path(MS, "_v14_build"); FA <- file.path(MS, "v4_input", "R23_A14_Record_of_AI_tool_use_v3_20261104.md")
stopifnot(md5(FA) == "b00f38d84e6a3f30f27aee025218d0cd", system2("git", c("diff", "--quiet", "ms-draft-v13-pre", "--", "manuscript/online_archive_v13.md")) == 0,
  md5(file.path(MS, "online_archive_v13.md")) == "d359a9f15173bdaed78b14f626f64938")
A <- rd(file.path(MS, "online_archive_v13.md")); S <- rd(FA)
k <- one(S == "---"); A14 <- S[(k + 1):length(S)]; while (length(A14) && !nzchar(A14[1])) A14 <- A14[-1]; while (length(A14) && !nzchar(A14[length(A14)])) A14 <- A14[-length(A14)]
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
stopifnot(A14[1] == "## A14. Record of AI tool use", !any(grepl("{{", A14, fixed = TRUE)), !any(grepl(HANX, A14)), !any(grepl("C:\\\\|/c/|Users|mover_gi_project|[.]md\\b", A14, perl = TRUE)))
# ---------- 1. A14 整节替换 ----------
k14 <- one(A == "## A14. Record of AI tool use"); stopifnot(A[k14 - 1] == "", !any(grepl("^## A[0-9]+[.] ", A[(k14 + 1):length(A)])), sum(grepl("^## A[0-9]+[.] ", A)) == 14)
O14 <- A[k14:length(A)]; while (!nzchar(O14[length(O14)])) O14 <- O14[-length(O14)]
d14 <- local({ x <- O14; y <- A14; list(gone = setdiff(x, y), added = setdiff(y, x)) })
# 与 v13 的 A14 相比：只差三处（一行换了截止日期、一个小标题、加一行）
stopifnot(length(d14$gone) == 2, length(d14$added) == 3, length(A14) == length(O14) + 1L,
  any(startsWith(d14$gone, "| Claude Science (Anthropic).")), any(startsWith(d14$added, "| Claude Science (Anthropic).")), any(startsWith(d14$gone, "### A14.2 ")), any(startsWith(d14$added, "### A14.2 ")),
  sum(startsWith(d14$added, "| 4 November 2026 | Claude Science (Anthropic) reviewed draft v13")) == 1)
# ---------- 2. A2 的 U44 一条 ----------
SEN <- "4 November 2026 (draft r23): in the Methods sentence on the masking stress test, \"masking test\" was changed to \"masking stress test\" and \"arterial-only\" was added before \"carry-forward\", restoring two facts of the fixed sentence in the presentation commitment (the name of the test and the single arterial source); numbers, order and placement are unchanged."
AN <- "[Note added in draft r18: the implementation choices of (d) are given in A13.7.] | Post hoc method check"
ku <- one(startsWith(A, "| 2026-11-01 | [U44: record-masking stress test")); stopifnot(lengths(regmatches(A[ku], gregexpr(AN, A[ku], fixed = TRUE))) == 1, !grepl(SEN, A[ku], fixed = TRUE))
B <- A; B[ku] <- sub(AN, paste0("[Note added in draft r18: the implementation choices of (d) are given in A13.7.] ", SEN, " | Post hoc method check"), A[ku], fixed = TRUE)
# ---------- 3. 编号说明（目录行） ----------
L2o <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v13."
L2n <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v14."
kn <- one(B == L2o); B[kn] <- L2n
B <- c(B[seq_len(k14 - 1)], A14)
# ---------- 核对与写出 ----------
dif <- which(B[seq_len(k14 - 1)] != A[seq_len(k14 - 1)]); stopifnot(identical(sort(dif), sort(c(ku, kn))))
stopifnot(identical(B[k14:length(B)], A14), sum(grepl("^## A[0-9]+[.] ", B)) == 14, !any(grepl(HANX, B)))
writeLines(B, file.path(MS, "online_archive_v14.md"), useBytes = TRUE); stopifnot(identical(rd(file.path(MS, "online_archive_v14.md")), B))
saveRDS(list(A14 = A14, O14 = O14, d14 = d14, ku = ku, kn = kn, k14 = k14, SEN = SEN, L2o = L2o, L2n = L2n), file.path(OB, "U62_archive_record.rds"))   # 供 R/U62_v8h_check.R
esc <- function(s) gsub("|", "/", s, fixed = TRUE)
writeLines(c("# U62：在线档案 v13 → v14（R/U62_archive.R 自动生成）", "", sprintf("生成：%s。A14 来源：R23_A14_Record_of_AI_tool_use_v3_20261104.md（MD5 %s）", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(FA)), "",
  sprintf("- online_archive_v14.md %d 行（MD5 %s）；v13 %d 行（MD5 %s）", length(B), md5(file.path(MS, "online_archive_v14.md")), length(A), md5(file.path(MS, "online_archive_v13.md"))),
  sprintf("- A14 之前（第 1–%d 行）只差两行：第 %d 行（A2 的 U44 一条，第二栏末尾加一句）、第 %d 行（编号说明，目录行）", k14 - 1, ku, kn),
  sprintf("- A14（第 %d 行起）整节换为第 3 版（%d 行；v13 为 %d 行）。与 v13 的 A14 相比：去掉 %d 行、加入 %d 行，即监督说明的三处", k14, length(A14), length(O14), length(d14$gone), length(d14$added)),
  "- A14 中没有 {{、汉字与本机路径；写出后读回，与内存中的内容逐行相同", "",
  "## A14：v13 中有、v14 中没有的行", "", paste0("- ", esc(d14$gone)), "", "## A14：v14 新加的行", "", paste0("- ", esc(d14$added)), "",
  "## A2（U44 一条）加的一句", "", paste0("> ", SEN), "", "## 编号说明（目录行）", "", paste0("- 原文：", L2o), paste0("- 新文：", L2n)), file.path("output_safe", "U62_archive.md"), useBytes = TRUE)
cat(sprintf("online_archive_v14.md %d lines; A14 %d lines (-%d +%d); A2 line %d; note line %d\n", length(B), length(A14), length(d14$gone), length(d14$added), ku, kn))
