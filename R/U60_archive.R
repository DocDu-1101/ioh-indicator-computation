# ============================================================
# U60（R22b 补充 01 第 2 步、补充 02）：在线档案 v12 → manuscript/online_archive_v13.md：在最后一节（A13）之后放入 A14「Record of AI tool use」，并在档案开头同步加 A14 的目录行；记录 → output_safe/U60_archive.md
#   A14 的全文：manuscript/v4_input/R22b_A14_Record_of_AI_tool_use_v2_20261104.md（MD5 43b001ffea2c95655c06defa0d71340b）分隔线以下的英文，逐字放入（两处空已由监督照 Claude Code 备好的取值填入）
#   目录行（只这两行，都只说明 A14）：
#     开头清单「added for draft …」末尾加一行 added for draft v13；
#     各节编号说明末尾加一行：A14 用 v13 补充材料的编号（否则 A14 中的 S2.3、S2.8 会被读成档案默认的 draft v4 编号）
#   断言：A14 中没有 {{、汉字、本机路径；档案 v13 与 v12 相比只多出这些行（v12 的每一行原样保留、顺序不变）
#   运行：Rscript --vanilla R/U60_archive.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); one <- function(p) { i <- which(p); if (length(i) != 1) stop("定位不唯一（", length(i), "）"); i }
MS <- "manuscript"; FA <- file.path(MS, "v4_input", "R22b_A14_Record_of_AI_tool_use_v2_20261104.md")
stopifnot(md5(FA) == "43b001ffea2c95655c06defa0d71340b", system2("git", c("diff", "--quiet", "ms-draft-v12-pre", "--", "manuscript/online_archive_v12.md")) == 0)
A <- rd(file.path(MS, "online_archive_v12.md")); S <- rd(FA)
k <- one(S == "---"); A14 <- S[(k + 1):length(S)]; while (length(A14) && !nzchar(A14[1])) A14 <- A14[-1]; while (length(A14) && !nzchar(A14[length(A14)])) A14 <- A14[-length(A14)]
HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
stopifnot(A14[1] == "## A14. Record of AI tool use", !any(grepl("{{", A14, fixed = TRUE)), !any(grepl(HANX, A14)), !any(grepl("C:\\\\|/c/|Users|mover_gi_project|[.]md\\b", A14, perl = TRUE)),
  !any(grepl("^## A14[.]", A)), sum(grepl("^## A[0-9]+[.] ", A)) == 13)                               # A14 未被占用
L1 <- "- added for draft v13: A14, a record of the AI tools used in the study (what each did and received, when, the rules that applied and the steps the authors performed or approved), complementing A9 and A11."
L2 <- "Section A14, added for draft v13 (4 November 2026), uses the numbering of Supplementary File 1 of draft v13."
k1 <- one(startsWith(A, "- added for draft v9: ")); stopifnot(!startsWith(A[k1 + 1], "- "))                # 开头清单的最后一项
k2 <- one(startsWith(A, "Section A13, added for draft v9 (1 November 2026)")); stopifnot(A[k2 + 1] == "")  # 各节编号说明的最后一行
B <- c(A[1:k1], L1, A[(k1 + 1):k2], "", L2, A[(k2 + 1):length(A)])
while (!nzchar(B[length(B)])) B <- B[-length(B)]
B <- c(B, "", A14)
# 核对：v12 的每一行原样保留、顺序不变；多出的行只有 L1、空行与 L2、A14 之前的空行与 A14
new <- setdiff(seq_along(B), local({ j <- 1L; m <- integer(); for (i in seq_along(A)) { while (j <= length(B) && B[j] != A[i]) j <- j + 1L; stopifnot(j <= length(B)); m <- c(m, j); j <- j + 1L }; m }))
added <- B[new]
stopifnot(identical(added[nzchar(added)], c(L1, L2, A14[nzchar(A14)])))
writeLines(B, file.path(MS, "online_archive_v13.md"), useBytes = TRUE); stopifnot(identical(rd(file.path(MS, "online_archive_v13.md")), B))
saveRDS(list(L1 = L1, L2 = L2, A14 = A14, new = new), file.path(MS, "_v13_build", "U60_archive_record.rds"))   # 供 R/U60_v8h_check.R
writeLines(c("# U60：在线档案 v12 → v13：放入 A14 与其目录行（R/U60_archive.R 自动生成）", "", sprintf("生成：%s。A14 来源：R22b_A14_Record_of_AI_tool_use_v2_20261104.md（MD5 %s）", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(FA)), "",
  sprintf("- online_archive_v13.md %d 行（MD5 %s）；v12 %d 行（MD5 %s）", length(B), md5(file.path(MS, "online_archive_v13.md")), length(A), md5(file.path(MS, "online_archive_v12.md"))),
  sprintf("- v12 的 %d 行原样保留、顺序不变；多出 %d 行：目录行 2 行（开头清单第 %d 行之后、各节编号说明第 %d 行之后）、A14 %d 行（档案末尾），以及分隔的空行", length(A), length(new), k1, k2, length(A14)),
  "- A14 中没有 {{、汉字与本机路径；写出后读回，与内存中的内容逐行相同", "", "目录行：", "", paste0("- ", c(L1, L2))), file.path("output_safe", "U60_archive.md"), useBytes = TRUE)
cat(sprintf("online_archive_v13.md %d lines (+%d: 2 guide lines, A14 %d lines)\n", length(B), length(new), length(A14)))
