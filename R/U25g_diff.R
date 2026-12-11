# ============================================================
# U25g 第 0 项：r8 → r11 逐行差异 → manuscript/_v7_build/r8_r11_diff.md（r9、r10 是 Claude 的本地工作稿，没有上传）
#   用 git diff --no-index -U0（忽略行尾 CR）取差异块；块内两边行数相同的部分按「改写」逐行配对，多出的为「删去」或「新增」
#   运行：Rscript --vanilla R/U25g_diff.R
# ============================================================
A <- "manuscript/v4_input/manuscript_v4_draft_r8.md"; B <- "manuscript/v4_input/manuscript_v4_draft_r11.md"
stopifnot(unname(tools::md5sum(A)) == "7e666ac6d24bf67cec5c314723b19631", unname(tools::md5sum(B)) == "f27ba519afee8d380de983d54e468b4c")
a <- readLines(A, encoding = "UTF-8", warn = FALSE); b <- readLines(B, encoding = "UTF-8", warn = FALSE)
d <- suppressWarnings(system2("git", c("diff", "--no-index", "-U0", "--ignore-cr-at-eol", "--no-color", A, B), stdout = TRUE))
h <- regmatches(d, regexec("^@@ -([0-9]+)(,([0-9]+))? \\+([0-9]+)(,([0-9]+))? @@", d)); h <- h[lengths(h) > 0]
sec_of <- function(x, i) { j <- if (i >= 1) max(c(0, which(grepl("^#{1,3} ", x[seq_len(min(i, length(x)))])))) else 0; if (j == 0) "（标题前）" else sub("^#+ ", "", x[j]) }
cut100 <- function(s) gsub("\\|", "\\\\|", substr(s, 1, 100))
R <- list()
for (m in h) {
  s1 <- as.integer(m[2]); n1 <- if (nzchar(m[4])) as.integer(m[4]) else 1L; s2 <- as.integer(m[5]); n2 <- if (nzchar(m[7])) as.integer(m[7]) else 1L
  k <- min(n1, n2)
  for (i in seq_len(k)) R[[length(R) + 1]] <- data.frame(o = s1 + i - 1, n = s2 + i - 1, t = "改写", sec = sec_of(b, s2 + i - 1), txt = cut100(b[s2 + i - 1]))
  if (n1 > k) for (i in (k + 1):n1) R[[length(R) + 1]] <- data.frame(o = s1 + i - 1, n = NA, t = "删去", sec = sec_of(a, s1 + i - 1), txt = paste0("（r8）", cut100(a[s1 + i - 1])))
  if (n2 > k) for (i in (k + 1):n2) R[[length(R) + 1]] <- data.frame(o = NA, n = s2 + i - 1, t = "新增", sec = sec_of(b, s2 + i - 1), txt = cut100(b[s2 + i - 1]))
}
R <- do.call(rbind, R)
out <- c("# r8 → r11 逐行差异（U25g 第 0 项；git diff --no-index -U0，忽略行尾 CR）", "",
         sprintf("r8 %d 行（MD5 7e666ac6…），r11 %d 行（MD5 f27ba519…）；差异块 %d 个；改写 %d 行、删去 %d 行、新增 %d 行（空行也计入）。r9、r10 没有上传，无法逐稿比较。", length(a), length(b), length(h), sum(R$t == "改写"), sum(R$t == "删去"), sum(R$t == "新增")), "",
         "| r8 行 | r11 行 | 改动 | 所在节 | 该行开头（前 100 个字符；删去的行为 r8 原文） |", "|---|---|---|---|---|",
         sprintf("| %s | %s | %s | %s | %s |", ifelse(is.na(R$o), "—", R$o), ifelse(is.na(R$n), "—", R$n), R$t, R$sec, R$txt))
dir.create("manuscript/_v7_build", showWarnings = FALSE)
writeLines(out, "manuscript/_v7_build/r8_r11_diff.md", useBytes = TRUE)
cat(sprintf("hunks %d; changed %d; removed %d; added %d\n", length(h), sum(R$t == "改写"), sum(R$t == "删去"), sum(R$t == "新增")))
