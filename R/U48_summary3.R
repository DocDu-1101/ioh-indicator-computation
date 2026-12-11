# ============================================================
# U48（R18b）：R18b_summary.md 第 3 节（重建与核对的结果）由报告自动写入，替换占位行；不读任何数据
#   运行：Rscript --vanilla R/U48_summary3.R <日期 yyyymmdd>
# ============================================================
DT <- commandArgs(TRUE)[1]; rd <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
F <- file.path("manuscript", "v4_input", "R18b_summary.md"); S <- rd(F); k <- which(startsWith(S, "（随后补全：")); stopifnot(length(k) == 1)
pg <- vapply(c("manuscript", "supplement", "online_archive"), function(n) { w <- rd(sprintf("output_safe/U48_docx_word_%s_v9b.txt", n)); m <- regmatches(w, regexpr("pages=[0-9]+", w)); if (length(m)) sub("pages=", "", m[1]) else "NA" }, "")
con <- function(f) { x <- grep("^结论", rd(f), value = TRUE); if (length(x)) x[1] else "（无报告）" }
V <- rd("output_safe/R14_verify.txt"); tot <- grep("^合计", V, value = TRUE); fl <- sub("^\\[FAIL\\] ([A-Za-z0-9]+) .*$", "\\1", grep("^\\[FAIL\\]", V, value = TRUE))
wc <- rd("manuscript/_v9b_build/wordcount.txt"); tp <- grep("^table pages", rd("output_safe/U48_docx_word_manuscript_v9b.txt"), value = TRUE)
p1 <- rd("manuscript/_v9b_build/U48_docx_pages_pass1.txt"); p2 <- rd("output_safe/U48_docx_pages.txt")
NEW <- c(
  sprintf("- **docx v9b**（`R/U48_build_docx.R` → `R/U48_docx_format.ps1` → `R/U48_docx_word.ps1`）：正文 %s 页、补充材料 %s 页、在线档案 %s 页；%s", pg[1], pg[2], pg[3], paste(tp, collapse = "")),
  sprintf("- **读回核对（第 0 节）：** docx 每份生成两遍，比较解压后的各部分（docProps 只记录）——第 1 遍（导读页码为占位）：%s；第 2 遍（填入页码）：%s；STROBE / RECORD 清单 docx：%s。导读页码两遍相同：%s",
    con("output_safe/U48_readback_docx_pass1.md"), con("output_safe/U48_readback_docx_pass2.md"), con("output_safe/U48_readback_checklists.md"), if (identical(p1, p2)) "是" else "**否**"),
  "- 稿件 md（r18b、manuscript_v9b、supplement_v9b、online_archive_v9b）写出后都读回，与内存中的内容逐行相同（`R/U48_text.R`、`R/U48_supplement.R` 中的断言）",
  sprintf("- **字数：** %s", paste(sub(" \\(limit.*$", "", grep("^(abstract|introduction|discussion|body of text)", wc, value = TRUE)), collapse = "；")),
  sprintf("- **docx 核对：** 正文与补充材料 %s；在线档案 %s（for_review 副本 `*_v9b_%s.docx`）", con("output_safe/U25b_docx_check.txt"), con("output_safe/U25e_docx_check_archive.txt"), DT),
  sprintf("- **其他核对（v9b）：** V44 %s；v9 → v9b 逐行 %s；汉字 %s；文献 %s；图沿用 v9（`manuscript/figures_v9/`，本次不重画）",
    con("output_safe/U48_v44_check.md"), con("output_safe/U48_v8h_check.md"), con("output_safe/U25e_han_check.txt"), sub("^.*结论：", "结论：", grep("结论", rd("output_safe/U48_ref_check.md"), value = TRUE)[1])),
  sprintf("- **99_verify：** %s；不通过：%s（V28d 是 U42 之后预期的、由 V42 取代；V8g 是第 4 节的措辞规则，见待决定第 1 节）", paste(tot, collapse = ""), if (length(fl)) paste(fl, collapse = "、") else "无"),
  sprintf("- **tag** `ms-draft-v9b-pre`；外审材料包 `manuscript/for_review/review_pack_v9b_%s.zip`（扫描与读回检验见同名 `_files.md` 与 `output_safe/U48_readback_zip.md`；不上传）；三个仓库的 bundle 单线程打包并以实际克隆检验（见 `R18b_progress.md`）", DT))
S <- c(S[seq_len(k - 1)], NEW, S[-seq_len(k)]); writeLines(S, F, useBytes = TRUE); stopifnot(identical(rd(F), S))
cat("summary section 3 written; 99_verify FAIL:", paste(fl, collapse = ","), "\n")
