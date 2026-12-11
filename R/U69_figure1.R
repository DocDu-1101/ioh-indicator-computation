# ============================================================
# U69（R26 指令第 2 步，第 S8 节）：图 1B 在三个「血压数据合格」框中各加一行排除数 → manuscript/figures_v17/Figure1.png、.pdf、.tif（只写图 1；figures_v10、figures_v16 等旧图不动）
#   作图代码：生成 figures_v10/Figure1 的同一条链（R/U46_figures.R → R/U38_figures.R → R/U36_figures.R → R/U25e_figures.R …，都不改），写法同 R/U66_figure3.R：
#     输出目录 figures_v9 → figures_v17；只保存 Figure1（save_fig 对其他图直接返回）；核对报告改名为 output_safe/U69_figure_check.md；
#     三个框的标签末尾各加一行（文字取自 R26_补充材料与图的改动 第 S8 节的表；较长的两行按框宽在分号后折成两行），其他一律不变
#   读回核对（不符即停）：三行文字（折行处换成空格）与第 S8 节逐字相同；数字与补充材料 v17 的表 S11.10a 及其表注（E4）相同；其余文字与 figures_v10/Figure1 的作图对象
#     （同一进程中先不加三行跑一遍同一条链取出；那一遍重画的图 1 PNG 须与 figures_v10/Figure1.png 逐字节相同）相同；已有的图与核对报告没有被改写
#   报告：output_safe/U69_figure1_check.md；字号见 output_safe/U69_figure_check.md（同一条链计算）
#   运行：Rscript R/U69_figure1.R（不加 --vanilla：同 R/U46_figures.R）
# ============================================================
U69D_md5 <- function(f) unname(tools::md5sum(f))
U69D_R26 <- readLines(file.path("manuscript", "v4_input", "R26_补充材料与图的改动_20261107.md"), encoding = "UTF-8", warn = FALSE); stopifnot(U69D_md5(file.path("manuscript", "v4_input", "R26_补充材料与图的改动_20261107.md")) == "948dbeefa53a895e760f3a3a54113b3b")
U69D_a <- which(startsWith(U69D_R26, "## S8. ")); U69D_b <- which(startsWith(U69D_R26, "## S9. ")); stopifnot(length(U69D_a) == 1, length(U69D_b) == 1)
U69D_t <- U69D_R26[U69D_a:U69D_b][grepl("^\\| .*`Excluded: ", U69D_R26[U69D_a:U69D_b])]; stopifnot(length(U69D_t) == 3)
U69D_S8 <- sub("^.*`(Excluded: [^`]+)`.*$", "\\1", U69D_t); names(U69D_S8) <- c("C", "R0", "VDB")
stopifnot(grepl("^\\| 确认队列", U69D_t[1]), grepl("^\\| 发现队列", U69D_t[2]), grepl("^\\| VitalDB", U69D_t[3]))
U69D_wrap <- function(s) { if (!grepl("; ", s, fixed = TRUE)) return(s); a <- sub(";.*$", ";", s); if (nchar(a) <= 36) sub("; ", ";\n", s, fixed = TRUE) else sub(" (", "\n(", s, fixed = TRUE) }   # 按框宽折成两行：前半句不超过 36 个字符时在分号后折，否则在第一个括号前折（确认队列一行在分号后折会与 VitalDB 的框重叠，第 1 次生成时看图发现）
U69_EXC <- vapply(U69D_S8, function(s) paste0("\n", U69D_wrap(s)), "")
SAVE_ONLY <- "Figure1"; dir.create(file.path("manuscript", "figures_v17"), showWarnings = FALSE)
U69X <- c(
  r"---(src <- r1(src, 'save_fig <- function(name, w, h, draw) {', 'save_fig <- function(name, w, h, draw) { if (!(name %in% SAVE_ONLY)) return(invisible(NULL));'))---",
  r"---(src <- r1(src, 'paste0("Adequate intraoperative BP data\\n", op(pick(fc, "^Adequate", 2), pick(fc, "^Adequate", 3))),', 'paste0("Adequate intraoperative BP data\\n", op(pick(fc, "^Adequate", 2), pick(fc, "^Adequate", 3)), U69_EXC[["R0"]]),'))---",
  r"---(src <- r1(src, 'paste0("Adequate intraoperative BP data\\n", op(pick(cr, "^术中血压数据合格", 2), pick(cr, "^术中血压数据合格", 3))),', 'paste0("Adequate intraoperative BP data\\n", op(pick(cr, "^术中血压数据合格", 2), pick(cr, "^术中血压数据合格", 3)), U69_EXC[["C"]]),'))---",
  r"---(src <- r1(src, 'sprintf("VitalDB cohort (adequate BP data)\\n%s cases", format(pick(vr, "^Adequate blood pressure", 3), big.mark = ","))', 'paste0(sprintf("VitalDB cohort (adequate BP data)\\n%s cases", format(pick(vr, "^Adequate blood pressure", 3), big.mark = ",")), U69_EXC[["VDB"]])'))---",
  r"---(src <- r1(src, 'file.path("output_safe", "U46_figure_check.md")', 'file.path("output_safe", "U69_figure_check.md")'))---",
  r"---(src <- r1(src, '"# U46：稿件 v9 的图的核对（R/U46_figures.R 包装 R/U38_figures.R 自动生成；', '"# U69：稿件 v17 的图 1（R/U69_figure1.R 包装 R/U46_figures.R 自动生成；只保存图 1，表中其他图的字号是同一条链计算的，图没有另存；'))---")
U69D_y <- function(od, extra) { y <- readLines("R/U46_figures.R", encoding = "UTF-8", warn = FALSE)
  k <- which(!startsWith(y, "#") & grepl('gsub("figures_v8c", "figures_v9", y[k], fixed = TRUE)', y, fixed = TRUE)); stopifnot(length(k) == 1)
  y[k] <- sub('gsub("figures_v8c", "figures_v9", y[k], fixed = TRUE)', sprintf('gsub("figures_v8c", "%s", y[k], fixed = TRUE)', od), y[k], fixed = TRUE)
  k <- grep("U38X <- c(U38X, U46X)", y, fixed = TRUE); stopifnot(length(k) == 1); y[k] <- sub("U38X <- c(U38X, U46X)", sprintf("U38X <- c(U38X, U46X, %s)", extra), y[k], fixed = TRUE)
  stopifnot(!any(grepl("figures_v9\"", y[!startsWith(y, "#")], fixed = TRUE))); y }
U69D_before <- tools::md5sum(c(list.files(file.path("manuscript", c("figures_v9", "figures_v10", "figures_v16")), full.names = TRUE), list.files("output_safe", "_figure_check[.]md$", full.names = TRUE)))
# 第 1 遍：不加三行（同 figures_v10 的作图对象），只把图 1 画到 _v17_build/fig1_v10_rerun（PNG 与 figures_v10/Figure1.png 比较），核对报告写到 _v17_build；取出作图对象作为对照
U69X0 <- c(U69X[1], r"---(src <- r1(src, 'file.path("output_safe", "U46_figure_check.md")', 'file.path("manuscript", "_v17_build", "U69_figure_v10_rerun_check.md")'))---")
dir.create(file.path("manuscript", "_v17_build", "fig1_v10_rerun"), showWarnings = FALSE, recursive = TRUE)
eval(parse(text = U69D_y("_v17_build/fig1_v10_rerun", "U69X0"), encoding = "UTF-8"))
U69D_A10 <- data.table::as.data.table(p1a$data); U69D_B10 <- data.table::as.data.table(p1b$data)
U69D_png10 <- file.path("manuscript", "_v17_build", "fig1_v10_rerun", "Figure1.png"); U69D_same10 <- file.exists(U69D_png10) && U69D_md5(U69D_png10) == U69D_md5(file.path("manuscript", "figures_v10", "Figure1.png"))
# 第 2 遍：加三行，输出到 figures_v17
eval(parse(text = U69D_y("figures_v17", "U69X"), encoding = "UTF-8"))
stopifnot(identical(tools::md5sum(names(U69D_before)), U69D_before))                    # 已有的图与核对报告没有被改写
# ---------- 读回核对 ----------
suppressPackageStartupMessages(library(data.table))
U69D_STOP <- character()
U69D_F <- file.path("manuscript", "figures_v17", paste0("Figure1.", c("png", "pdf", "tif"))); if (!all(file.exists(U69D_F))) U69D_STOP <- c(U69D_STOP, "figures_v17 中图 1 的三个文件不全")
U69D_B <- as.data.table(p1b$data); U69D_A <- as.data.table(p1a$data)
if (!U69D_same10) U69D_STOP <- c(U69D_STOP, "第 1 遍（不加三行）重画的图 1 与 figures_v10/Figure1.png 不逐字节相同，对照不成立")
U69D_kbp <- c(R0 = which(U69D_B$x == 1 & startsWith(U69D_B$lab, "Adequate intraoperative BP data\n")), C = which(U69D_B$x == 2 & startsWith(U69D_B$lab, "Adequate intraoperative BP data\n")),
              VDB = which(U69D_B$x == 3 & startsWith(U69D_B$lab, "VitalDB cohort (adequate BP data)\n")))
if (length(U69D_kbp) != 3) U69D_STOP <- c(U69D_STOP, "找不到三个血压数据合格框")
U69D_new <- vapply(names(U69D_kbp), function(p) { s <- U69D_B$lab[U69D_kbp[[p]]]; o <- U69D_B10$lab[U69D_kbp[[p]]]; if (!startsWith(s, paste0(o, "\n"))) return(NA_character_); gsub("\n", " ", substring(s, nchar(o) + 2), fixed = TRUE) }, "")
U69D_ok_text <- identical(unname(U69D_new), unname(U69D_S8[names(U69D_kbp)])); if (!U69D_ok_text) U69D_STOP <- c(U69D_STOP, "图中三行文字与第 S8 节不逐字相同")
U69D_ok_rest <- nrow(U69D_B) == nrow(U69D_B10) && identical(U69D_B$lab[-U69D_kbp], U69D_B10$lab[-U69D_kbp]) && identical(as.numeric(U69D_B$x), as.numeric(U69D_B10$x)) &&
  identical(U69D_A$label, U69D_A10$label) && identical(as.character(U69D_A$date), as.character(U69D_A10$date))
if (!U69D_ok_rest) U69D_STOP <- c(U69D_STOP, "其余文字与 figures_v10/Figure1 的作图对象不同")
# 数字与补充材料 v17 的表 S11.10a 及其表注（E4）相同
U69D_S <- readLines(file.path("manuscript", "supplement_v17.md"), encoding = "UTF-8", warn = FALSE)
U69D_row <- function(lbl) { k <- which(startsWith(U69D_S, lbl)); stopifnot(length(k) == 1); trimws(strsplit(U69D_S[k], "|", fixed = TRUE)[[1]][3:5]) }
U69D_bef <- U69D_row("| Cases before this step, n (patients) |"); U69D_exc <- U69D_row("| Excluded, n (% of cases before this step) |")
U69D_e4 <- U69D_S[grepl("A patient counts as excluded at this step when none of the patient's cases had adequate data: ", U69D_S, fixed = TRUE)]; stopifnot(length(U69D_e4) == 1)
U69D_pt <- regmatches(U69D_e4, gregexpr("[0-9,]+ of [0-9,]+( patients)? \\([0-9.]+%\\)", U69D_e4))[[1]]; stopifnot(length(U69D_pt) == 3)
U69D_n <- function(s) sub(" .*$", "", s); U69D_p <- function(s) sub("^.*\\(([^)]*)\\)$", "\\1", s); U69D_bn <- function(s) sub("^([0-9,]+) \\(([0-9,]+)\\)$", "\\1", s); U69D_bp <- function(s) sub("^([0-9,]+) \\(([0-9,]+)\\)$", "\\2", s)
U69D_pnum <- function(s) sub("^([0-9,]+) of ([0-9,]+).*\\(([0-9.]+)%\\)$", "\\1|\\2|\\3", s)
U69D_exp <- c(C = sprintf("Excluded: %s of %s operations (%s%%); %s of %s patients (%s%%)", U69D_n(U69D_exc[1]), U69D_bn(U69D_bef[1]), U69D_p(U69D_exc[1]), strsplit(U69D_pnum(U69D_pt[1]), "|", fixed = TRUE)[[1]][1], strsplit(U69D_pnum(U69D_pt[1]), "|", fixed = TRUE)[[1]][2], strsplit(U69D_pnum(U69D_pt[1]), "|", fixed = TRUE)[[1]][3]),
  R0 = sprintf("Excluded: %s of %s operations (%s%%); %s of %s patients (%s%%)", U69D_n(U69D_exc[2]), U69D_bn(U69D_bef[2]), U69D_p(U69D_exc[2]), strsplit(U69D_pnum(U69D_pt[2]), "|", fixed = TRUE)[[1]][1], strsplit(U69D_pnum(U69D_pt[2]), "|", fixed = TRUE)[[1]][2], strsplit(U69D_pnum(U69D_pt[2]), "|", fixed = TRUE)[[1]][3]),
  VDB = sprintf("Excluded: %s of %s cases (%s%%)", U69D_n(U69D_exc[3]), U69D_bn(U69D_bef[3]), U69D_p(U69D_exc[3])))
U69D_ok_num <- identical(unname(U69D_exp[names(U69D_S8)]), unname(U69D_S8)) && identical(U69D_bp(U69D_bef[3]), strsplit(U69D_pnum(U69D_pt[3]), "|", fixed = TRUE)[[1]][2]) && identical(U69D_n(U69D_exc[3]), strsplit(U69D_pnum(U69D_pt[3]), "|", fixed = TRUE)[[1]][1])
if (!U69D_ok_num) U69D_STOP <- c(U69D_STOP, "图中的数字与补充材料 v17 的表 S11.10a 或其表注（E4）不同")
U69D_fc <- if (file.exists(file.path("output_safe", "U69_figure_check.md"))) readLines(file.path("output_safe", "U69_figure_check.md"), encoding = "UTF-8", warn = FALSE) else character()
U69D_f1 <- U69D_fc[startsWith(U69D_fc, "| Figure 1 |")]
writeLines(c("# U69：图 1（v17）的读回核对（R/U69_figure1.R 自动生成）", "", sprintf("生成：%s", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  sprintf("结论：%s", if (length(U69D_STOP)) "**FAIL**" else "PASS"), if (length(U69D_STOP)) paste0("- **", U69D_STOP, "**") else character(), "",
  "| 框 | 图中新加的一行（折行处换成空格） | 第 S8 节 | 由补充材料 v17 的表 S11.10a 与 E4 拼出 |", "|---|---|---|---|",
  sprintf("| %s | %s | %s | %s |", names(U69D_kbp), U69D_new, U69D_S8[names(U69D_kbp)], U69D_exp[names(U69D_kbp)]), "",
  sprintf("- 三行文字与第 S8 节逐字相同：%s；数字与表 S11.10a 及 E4 相同：%s", if (U69D_ok_text) "是" else "**否**", if (U69D_ok_num) "是" else "**否**"),
  sprintf("- 其余文字（图 1A 的时间线 %d 个标签与日期；图 1B 其余 %d 个框）与 figures_v10/Figure1 的作图对象相同：%s（对照：同一进程中不加三行重跑同一条链；那一遍的 PNG 与 figures_v10/Figure1.png 逐字节相同：%s）", nrow(U69D_A), nrow(U69D_B) - 3L, if (U69D_ok_rest) "是" else "**否**", if (U69D_same10) "是" else "**否**"),
  "- 已有的图（figures_v9、figures_v10、figures_v16）与已有的核对报告没有被改写：是（断言）",
  sprintf("- 字号（同一条链计算，output_safe/U69_figure_check.md）：%s", if (length(U69D_f1)) U69D_f1 else "（没有找到）"),
  sprintf("- 文件：%s", paste(sprintf("%s（MD5 %s）", U69D_F, vapply(U69D_F, function(f) if (file.exists(f)) U69D_md5(f) else "—", "")), collapse = "；"))), file.path("output_safe", "U69_figure1_check.md"), useBytes = TRUE)
if (length(U69D_STOP)) stop("STOP: ", paste(U69D_STOP, collapse = "；"))
cat("U69 figure 1: PASS\n")
