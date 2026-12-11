# ============================================================
# U37 第 5 项：U37_summary.md（附全部新写的摘要与导读原文、移动清单、待决定全文）→ manuscript/v4_input/U37_summary.md
#   新写的文字取自 R/U37_split.R 记录的 manuscript/_v8b_build/U37_new_text.rds（与 supplement_v8b.md 中的文字相同）
#   运行：Rscript --vanilla R/U37_summary.R <bundle 的 MD5> <bundle 文件名>
# ============================================================
a <- commandArgs(TRUE); stopifnot(length(a) == 2)
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
NEW <- readRDS(file.path("manuscript", "_v8b_build", "U37_new_text.rds")); C <- rd(file.path("manuscript", "supplement_v8b.md"))
stopifnot(all(unlist(NEW) %in% C))
ORD <- c("guide", "S2.2", "S3.2", "S3.3", "S3.6", "S3.7", "S4", "S4.2", "S4.3", "S4.4", "S4.5", "S4.6", "S5", "S5.1", "S5.2", "S5.3", "S5.4", "S5.5", "S8.10", "S11.2", "S12.2")
stopifnot(setequal(ORD, names(NEW)))
TT <- c(guide = "导读（Guide to the Supplementary Material；放在第 3 行之后、S1 之前）", S4 = "S4 的总表（放在 S4 引言段之后、S4.1 之前）", S5 = "S5 的总表（放在 S5 引言段之后、S5.1 之前）")
body <- unlist(lapply(ORD, function(id) c(sprintf("### %s", if (id %in% names(TT)) TT[[id]] else sprintf("%s 的摘要（保留原标题行，下接本段）", id)), "", NEW[[id]], "")))
v8h <- rd(file.path("output_safe", "U37_v8h_check.md")); mv <- rd(file.path("manuscript", "_v8b_build", "U37_moves.md"))
L <- c("# U37 总结：补充材料分为核心与档案两层（2026-10-27）", "",
  "指令 `U37_补充材料分层_给ClaudeCode的指令.md`（MD5 4add490a67c940016971f6046bd18b6e）。逐项记录见 `U37_progress.md`。只移动、不删除；正文不改（仍为 manuscript_v8.md）；没有做任何新分析。", "",
  "## 1. 结果", "",
  "- **核心补充材料：** `manuscript/supplement_v8b.md` / `.docx`，Word 135 页（v8 为 231 页；目标 130 页以内，超出 5 页，见待决定第 6 条）。",
  "- **在线档案：** `manuscript/online_archive_v8b.md` / `.docx`，315 页；新增 A12（A12.1–A12.18），共 18 个小节、2,332 行。",
  "- **导读：** 放在第一页，按正文论点编排，共 15 行；页码由 Word 测得，两遍生成的结果相同。",
  "- **PDF 书签：** 89 个（`manuscript/_v8b_build/supplement_v8b.pdf`）。", "",
  "## 2. 核对", "",
  "| 核对 | 结果 |", "|---|---|",
  "| V8h 完整性（新建） | 6 / 6 PASS：v8 的 3,796 个非空行都逐字在核心或 A12 中，唯一例外是第 3 行的版本说明；摘要中的数字都在被移走的原文中，S12.2 的 0.9 来自核心中的 S12.4 |",
  "| 摘要中的数字 | V8h.5 PASS（逐段列在 `output_safe/U37_v8h_check.md`） |",
  "| V8e | 9 / 9 PASS：正文对 S1–S12 的引用都在核心中找到对应内容 |",
  "| V8c | 464 / 464 PASS |",
  "| V8g | 54 项：PASS 50、有疑问 4、FAIL 0 |",
  "| 汉字核对 | PASS |",
  "| docx 核对 | 23 / 23 与 8 / 8 |",
  "| 99_verify | 62 / 62 |",
  "| 公开代码包 | u37-release-r1；第二轮扫描问题 0 处；不上传 |", "",
  "## 3. tag 与备份", "",
  "- **tag：** `ms-draft-v8b-pre` 与 `u37-release-r1` → 427bb66。",
  sprintf("- **bundle：** `C:/mover/backup/%s`，MD5 **%s**，verify 通过。N1 仓库的 bundle 没有变化。", a[2], a[1]), "",
  "## 4. 移动清单", "", mv[-(1:2)], "",
  "## 5. 全部新写的摘要与导读（原文，供逐条审阅）", "", body,
  "---", "", "## 附：U37_待决定.md 全文", "", rd(file.path("manuscript", "v4_input", "U37_待决定.md")))
writeLines(L, file.path("manuscript", "v4_input", "U37_summary.md"), useBytes = TRUE)
cat(sprintf("U37_summary.md %d lines\n", length(L)))
