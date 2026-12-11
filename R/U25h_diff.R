# ============================================================
# U25h 第 0 项：r11 → r12 的改动正好是指令第 0 节列出的 10 处 → manuscript/_v7_build/r11_r12_diff.md
#   做法：把 10 处改动逐条施加到 r11 上（每条在 r11 中恰好出现一次），结果必须与 r12 逐行相同；另用 git diff --no-index -U0 列出差异行
#   差异超出这 10 处就停止（指令：记进待决定）。运行：Rscript --vanilla R/U25h_diff.R
# ============================================================
A <- "manuscript/v4_input/manuscript_v4_draft_r11.md"; B <- "manuscript/v4_input/manuscript_v4_draft_r12.md"
stopifnot(unname(tools::md5sum(A)) == "f27ba519afee8d380de983d54e468b4c", unname(tools::md5sum(B)) == "f9a486bd337d83cf1819b2e85a75691f")
a <- readLines(A, encoding = "UTF-8", warn = FALSE); b <- readLines(B, encoding = "UTF-8", warn = FALSE)
ED <- list(
  c("1", "引言第 2 段", "or how time without a valid reading is treated", "or how time without a valid reading under the specified processing rules is treated"),
  c("2", "引言第 2 段", "quantified when time without a valid reading under the specified processing rules leaves", "quantified when such time leaves"),
  c("3", "Results Q1（U34）", "Indeterminate cases fell a median of", "Post hoc, indeterminate cases fell a median of"),
  c("4", "Results Q1（U35）", "of which 62.6% and 51.8% were unflagged", "and 62.6% and 51.8% of all cases were unflagged"),
  c("5", "Results Q1（U35）", "ranged from 3.1 to 8.8 points across implementations", "ranged from 3.1 to 8.7 points across implementations"),
  c("6", "Discussion 第 2 段", "In the broader case pools these effects", "In the broader case pools (post hoc), these effects"),
  c("7", "Discussion 第 2 段", "varied from 3.1 to 8.8 points with the implementation", "varied from 3.1 to 8.7 points with the implementation"),
  c("8", "Discussion 第 2 段（U30）", "Most hypotensive minutes lost on aggregation fell where the median itself reached 65 mmHg, consistent with the removal of brief episodes (Supplementary Material S4),",
         "Post hoc, most hypotensive minutes lost on aggregation fell where the median itself reached 65 mmHg, consistent with the removal of brief episodes (Supplementary Material S4 and S11),"),
  c("9", "Discussion 第 2 段末句", "database-wide in MOVER these were", "database-wide in MOVER (post hoc) these were"),
  c("10", "Results Q3（U32）", "Unadjusted ORs were larger", "Post hoc, unadjusted ORs were larger"))
y <- a; at <- integer()
for (e in ED) { i <- grep(e[3], y, fixed = TRUE); if (length(i) != 1 || lengths(regmatches(y[i], gregexpr(e[3], y[i], fixed = TRUE))) != 1) stop("改动 ", e[1], " 在 r11 中不是恰好一处"); y[i] <- sub(e[3], e[4], y[i], fixed = TRUE); at <- c(at, i) }
same <- identical(y, b)
d <- suppressWarnings(system2("git", c("diff", "--no-index", "-U0", "--ignore-cr-at-eol", "--no-color", A, B), stdout = TRUE)); hk <- grep("^@@", d, value = TRUE)
out <- c("# r11 → r12 逐行差异（U25h 第 0 项）", "",
         sprintf("r11 %d 行（MD5 f27ba519…），r12 %d 行（MD5 f9a486bd…）；git diff 差异块 %d 个（r11 第 %s 行）。", length(a), length(b), length(hk), paste(sub("^@@ -([0-9]+).*$", "\\1", hk), collapse = "、")), "",
         sprintf("把指令第 0 节的 10 处改动逐条施加到 r11 上，结果与 r12 逐行%s。", if (same) "**相同**：差异正好是这 10 处，没有其他改动" else "**不同**：r12 另有改动"), "",
         "| # | 位置 | r11 行 | r11 → r12 |", "|---|---|---|---|", sprintf("| %s | %s | %d | 「%s」→「%s」 |", vapply(ED, `[`, "", 1), vapply(ED, `[`, "", 2), at, vapply(ED, `[`, "", 3), vapply(ED, `[`, "", 4)))
writeLines(out, "manuscript/_v7_build/r11_r12_diff.md", useBytes = TRUE)
if (!same) stop("r12 的改动超出指令列出的 10 处（见 manuscript/_v7_build/r11_r12_diff.md）")
cat(sprintf("r11 -> r12: exactly the 10 listed edits (lines %s)\n", paste(sort(unique(at)), collapse = ", ")))
