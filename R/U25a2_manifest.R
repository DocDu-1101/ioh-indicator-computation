# ============================================================
# U25a2（2026-10-21）：更新 R0_manifest_amendments.md（作者指令 U25a2 执行第 2 步；写法同 R/U25a_manifest.R；V13a、V13b 据此认可经批准修改的 R0 文件）
# 按 99_verify V13a 的同一逻辑找出 MD5 与基线（或已登记的新 MD5）不一致的 R0 文件；只允许稿件文件（manuscript/）与三个核对报告
#   （output_safe/tables/R14_number_check.csv、output_safe/R15_docx_check.txt、output_safe/R15_figure_check.txt）出现在其中，
#   其余任何 R0 输出文件不一致即停止（说明 R0 结果被改动）。已有行：更新「新 MD5」并在说明末尾追加 U25a 一段；没有的行：新增（原 MD5 取基线清单）
# ============================================================
suppressPackageStartupMessages(library(data.table))
man <- grep("^\\| (output_safe|manuscript)/", readLines("R0_output_manifest.md", encoding = "UTF-8"), value = TRUE)
mf <- rbindlist(lapply(strsplit(man, "\\s*\\|\\s*"), function(x) data.table(path = x[2], md5 = x[4])))[!path %in% "output_safe/tables/R14_verify.csv"]
mf[, now := ifelse(file.exists(path), unname(tools::md5sum(path)), NA_character_)]
A <- readLines("R0_manifest_amendments.md", encoding = "UTF-8")
ia <- grep("^\\| (output_safe|manuscript)/", A)
amd <- rbindlist(lapply(strsplit(A[ia], "\\s*\\|\\s*"), function(x) data.table(path = x[2], old_md5 = x[3], new_md5 = x[4])))[, line := ia]
mf <- merge(mf, amd, by = "path", all.x = TRUE)
mf[, expect := fifelse(!is.na(new_md5) & md5 == old_md5, new_md5, md5)]
bad <- mf[is.na(now) | now != expect]
OK_SET <- c("output_safe/tables/R14_number_check.csv", "output_safe/R15_docx_check.txt", "output_safe/R15_figure_check.txt")
stray <- bad[!(startsWith(path, "manuscript/") | path %in% OK_SET)]
if (nrow(stray)) stop("有稿件以外的 R0 输出文件 MD5 改变，停止：", paste(stray$path, collapse = "、"))
if (any(is.na(bad$now))) stop("有 R0 文件缺失：", paste(bad[is.na(now)]$path, collapse = "、"))
DESC <- c("manuscript/manuscript.md" = "U25a2（2026-10-21）：Methods 出血记录一句改为「whereas the 579 above also counted records up to 1 hour after leaving the operating room」（R/U25a2_text.R；不改数字）",
          "manuscript/supplement.md" = "U25a2（2026-10-21）：S23 把握度一句与 Direct Admit 一句改措辞（R/U25a2_text.R；不改数字）",
          "manuscript/manuscript.docx" = "U25a2（2026-10-21）：用 U25a 的流程重新生成",
          "manuscript/supplement.docx" = "U25a2（2026-10-21）：用 U25a 的流程重新生成",
          "manuscript/_build/manuscript_build.md" = "U25a2（2026-10-21）：随正文重新生成",
          "manuscript/_build/supplement_build.md" = "U25a2（2026-10-21）：随补充材料重新生成",
          "manuscript/_build/manuscript.pdf" = "U25a2（2026-10-21）：随 docx 重新生成",
          "manuscript/_build/supplement.pdf" = "U25a2（2026-10-21）：随 docx 重新生成",
          "output_safe/tables/R14_number_check.csv" = "U25a2（2026-10-21）：99_verify V8 重写的数字对照表，随稿件改变（检查表）",
          "output_safe/R15_docx_check.txt" = "U25a2（2026-10-21）：docx 重新生成后重跑 R/U25a_docx_check.R；38/38 PASS",
          "output_safe/R15_figure_check.txt" = "U25a2（2026-10-21）：稿件更新后重跑 R/U19_figure_check.R；32/32 PASS")
miss <- setdiff(bad$path, names(DESC)); if (length(miss)) stop("没有说明的文件：", paste(miss, collapse = "、"))
for (i in seq_len(nrow(bad))) { r <- bad[i]
  if (!is.na(r$line) && r$md5 == r$old_md5) {                                      # 已有行：更新新 MD5，说明末尾追加
    x <- A[r$line]; x <- sub(paste0("| ", r$new_md5, " |"), paste0("| ", r$now, " |"), x, fixed = TRUE)
    A[r$line] <- sub("\\s*\\|\\s*$", paste0("。", DESC[[r$path]], " |"), x)
  } else if (is.na(r$line)) {                                                      # 新行：原 MD5 = 基线
    A <- c(A, sprintf("| %s | %s | %s | 2026-10-21 | %s |", r$path, r$md5, r$now, DESC[[r$path]]))
  } else stop("登记的原 MD5 与基线不符：", r$path) }
con <- file("R0_manifest_amendments.md", "wb"); writeBin(charToRaw(enc2utf8(paste0(paste(A, collapse = "\n"), "\n"))), con); close(con)   # 保持原文件的 LF 换行
cat("完成：更新或新增", nrow(bad), "个文件：", paste(bad$path, collapse = "、"), "\n")
