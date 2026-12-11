# ============================================================
# U25f 第 4 项：「由 Claude 做出的决定」清单改版 → manuscript/v4_input/U25f_Claude决定一览_作者事后复核表.md
#   由 U25e_Claude决定一览_待作者批准.md 生成（原文件不改）：每个表格行在原来的栏目之后加 5 栏（复核日期、复核者、结论、理由、复核时是否已看到相关结果），都留空
#   开头加一段说明（指令第 4 节的原话）；原文件的其余文字逐字保留（脚本核对）
#   运行：Rscript --vanilla R/U25f_review_table.R
# ============================================================
IN <- file.path("manuscript", "v4_input", "U25e_Claude决定一览_待作者批准.md"); OUT <- file.path("manuscript", "v4_input", "U25f_Claude决定一览_作者事后复核表.md")
x <- readLines(IN, encoding = "UTF-8", warn = FALSE)
hdr <- "| # | 日期 | 编号或所在文件（出处） | 决定内容 | 理由 | 是否影响登记分析 | 作者批准 |"
ADD_H <- " 复核日期 | 复核者 | 结论（接受 / 修改 / 拒绝） | 理由 | 复核时是否已看到相关结果（是 / 否） |"
y <- x
ih <- which(y == hdr); stopifnot(length(ih) >= 1)
y[ih] <- paste0(y[ih], ADD_H)
is_sep <- which(y == "|---|---|---|---|---|---|---|"); stopifnot(length(is_sep) == length(ih)); y[is_sep] <- paste0(y[is_sep], "---|---|---|---|---|")
ir <- grep("^[|] [0-9]+ [|]", y); stopifnot(length(ir) == 40, all(lengths(regmatches(y[ir], gregexpr("|", y[ir], fixed = TRUE))) == 8))
y[ir] <- paste0(y[ir], "  |  |  |  |  |")
y[1] <- "# 由 Claude 做出的决定：作者事后复核表（U25f，由 U25e_Claude决定一览_待作者批准.md 生成）"
y <- c(y[1], "", "**这是事后复核，按实际复核日期填写，不倒签。原决定的日期与内容保持不变。**", "",
       "- 本表在 U25e 清单（40 条，原文件不改）的每一行之后加了 5 栏，都留空，由作者填写：复核日期；复核者；结论（接受 / 修改 / 拒绝）；理由；复核时是否已看到相关结果（是 / 否）。",
       "- 原来的「作者批准」一栏照旧保留。",
       "- 填写完成后，英文版放进在线档案 A11（Supplementary File 2）。", "", y[-1])
# 核对：原文件除第 1 行外，每一行都原样出现（表格行只多出末尾 5 栏）
z <- y; z[z == paste0(hdr, ADD_H)] <- hdr; z[z == "|---|---|---|---|---|---|---|---|---|---|---|---|"] <- "|---|---|---|---|---|---|---|"; z <- sub("  [|]  [|]  [|]  [|]  [|]$", "", z)
stopifnot(all(x[-1] %in% z))
writeLines(y, OUT, useBytes = TRUE)
cat(sprintf("review table written: %d decisions, %d header rows\n", length(ir), length(ih)))
