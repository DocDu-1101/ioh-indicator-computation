# ============================================================
# U68 D（计划 protocol/U68_plan.md 第 7 节；指令第 9 节）：图 1–4 画出的数值 → manuscript/_supp_parts/U68_figure_data/*.csv（汇总数，精确值；不重新计算）
#   图 1、2、4（manuscript/figures_v10，= figures_v9，R/U46_figures.R）：照 R/U66_figure3.R 的写法读入 R/U46_figures.R 的作图链（都不改），只改两处输出位置
#     （图 → manuscript/_u68_build/figure_rerun/；核对报告 → manuscript/_u68_build/U68_figure_rerun_check.md），运行后从作图对象（ggplot 的数据）中取出画出的数值；
#     重画的 PNG 与 figures_v10 的同名文件比较 MD5（确认取数的对象就是画进图中的对象）
#   图 3（manuscript/figures_v16，R/U66_figure3.R）：读 U66 作图时另存的各分面数据 manuscript/_v16_build/U66_figure3_panels.rds
#   每个 CSV 开头的 # 行注明来源：脚本与行号、作图对象、输入文件与 MD5、图文件与 MD5。只读汇总输出，不读逐行数据
#   必须在全局环境中运行作图链（链中的 source() 写入全局环境）；本脚本自己的对象都以 U68D_ 开头
#   运行：Rscript R/U68_figure_data.R（不加 --vanilla：同 R/U46_figures.R）
# ============================================================
U68D_y <- readLines("R/U46_figures.R", encoding = "UTF-8", warn = FALSE)
U68D_k <- which(!startsWith(U68D_y, "#") & grepl('gsub("figures_v8c", "figures_v9", y[k], fixed = TRUE)', U68D_y, fixed = TRUE)); stopifnot(length(U68D_k) == 1)
U68D_y[U68D_k] <- sub('gsub("figures_v8c", "figures_v9", y[k], fixed = TRUE)', 'gsub("figures_v8c", "_u68_build/figure_rerun", y[k], fixed = TRUE)', U68D_y[U68D_k], fixed = TRUE)
U68D_k <- grep("U38X <- c(U38X, U46X)", U68D_y, fixed = TRUE); stopifnot(length(U68D_k) == 1)
U68D_y[U68D_k] <- sub("U38X <- c(U38X, U46X)", "U38X <- c(U38X, U46X, U68X)", U68D_y[U68D_k], fixed = TRUE)
U68X <- c(r"---(src <- r1(src, 'file.path("output_safe", "U46_figure_check.md")', 'file.path("manuscript", "_u68_build", "U68_figure_rerun_check.md")'))---")
stopifnot(!any(grepl("figures_v9\"", U68D_y[!startsWith(U68D_y, "#")], fixed = TRUE)))
dir.create(file.path("manuscript", "_u68_build", "figure_rerun"), showWarnings = FALSE, recursive = TRUE)
U68D_before <- tools::md5sum(c(list.files(file.path("manuscript", c("figures_v9", "figures_v10", "figures_v16")), full.names = TRUE), list.files("output_safe", "_figure_check[.]md$", full.names = TRUE)))
eval(parse(text = U68D_y, encoding = "UTF-8"))
stopifnot(identical(tools::md5sum(names(U68D_before)), U68D_before))                    # 已有的图与核对报告没有被改写
U68D_after_eval <- c("p1a", "p1b", "pA", "pB", "p3"); stopifnot(all(vapply(U68D_after_eval, exists, TRUE)), all(vapply(mget(U68D_after_eval), inherits, TRUE, "ggplot")))
stopifnot(all(c("hk", "or", "lo", "hi") %in% names(F3)), identical(levels(p3$data$cohort), c("Confirmation cohort", "Discovery cohort reference (protocol table)")))   # p3 是图 4（v5 起的编号）

suppressPackageStartupMessages(library(data.table))
U68D_md5 <- function(f) unname(tools::md5sum(f))
U68D_OUT <- file.path("manuscript", "_supp_parts", "U68_figure_data"); dir.create(U68D_OUT, showWarnings = FALSE)
U68D_line <- function(f, pat, fixed = TRUE) { x <- readLines(f, encoding = "UTF-8", warn = FALSE); i <- grep(pat, x, fixed = fixed); stopifnot(length(i) == 1); sprintf("%s 第 %d 行", f, i) }
U68D_tagc <- function(t) system2("git", c("rev-list", "-n", "1", t), stdout = TRUE)
U68D_RUN <- file.path("derived_local", "U29_real", "run1")
U68D_M <- file.path(dirname(normalizePath(".", winslash = "/")), "repro_20261027", "u42-J1", "derived_local", "U29_real", "run1")
U68D_IN <- list(
  Figure1 = c("deviations.md", "manuscript/flow_counts.md", "output_safe/C0b_exposure_r3.md", "output_safe/vitaldb_flow_primary.csv"),
  Figure2 = c(file.path(U68D_M, c("M_C_item4.csv", "M_R0_item4.csv", "M_VDB_item4.csv")), "manuscript/_supp_parts/U42_rerun/J10/U35_results_exact_d3fix.md"),
  Figure3 = c("manuscript/_v16_build/U66_figure3_panels.rds", file.path(U68D_RUN, sprintf("L_%s_%s_adjusted.csv", rep(c("C", "R0", "VDB"), each = 2), c("primary", "secondary")))),
  Figure4 = c(file.path(U68D_RUN, c("C1_estimates.csv", "C1_spec_exposure.csv")), "protocol/OSF_protocol_v3.0_registration.md"))
U68D_FIG <- c(Figure1 = "manuscript/figures_v10/Figure1.png", Figure2 = "manuscript/figures_v10/Figure2.png", Figure3 = "manuscript/figures_v16/Figure3.png", Figure4 = "manuscript/figures_v10/Figure4.png")
stopifnot(all(file.exists(unlist(U68D_IN))), all(file.exists(U68D_FIG)))
U68D_rer <- function(fg) { f <- file.path("manuscript", "_u68_build", "figure_rerun", paste0(fg, ".png")); if (file.exists(f)) U68D_md5(f) == U68D_md5(U68D_FIG[[fg]]) else NA }
U68D_TAGS <- c("v2-post-review-r1", "u23-plan-r1", "u26-real-r1", "c0b-exposure-r3", "v3-prereal-freeze-r2", "v3-registered", "v3-real-r1")
U68D_write <- function(file, fg, panel, script, object, d, extra = character()) {
  d <- as.data.table(d); for (j in names(d)) if (is.factor(d[[j]])) set(d, j = j, value = as.character(d[[j]]))
  inp <- U68D_IN[[fg]]; shown <- sub(paste0("^", dirname(normalizePath(".", winslash = "/")), "/"), "C:/mover/", inp)
  rr <- if (fg == "Figure3") "（图 3 的分面数据取自 U66 作图时另存的文件，没有重画）" else { z <- U68D_rer(fg); sprintf("重画的 PNG 与图文件逐字节相同：%s", if (isTRUE(z)) "是" else if (identical(z, FALSE)) "否" else "（没有重画）") }
  H <- c(sprintf("# figure: %s（%s）", fg, panel), sprintf("# figure_file: %s md5 %s", U68D_FIG[[fg]], U68D_md5(U68D_FIG[[fg]])), sprintf("# script: %s", script), sprintf("# object: %s", object),
         sprintf("# input: %s md5 %s", shown, U68D_md5(inp)), if (fg == "Figure1") sprintf("# input_git_tag: %s %s", U68D_TAGS, vapply(U68D_TAGS, U68D_tagc, "")) else character(),
         paste0("# ", rr), if (length(extra)) paste0("# ", extra) else character(), "# 下面是作图对象中的数值，原样写出（没有重新计算）；分类与组名为图中的英文写法")
  f <- file.path(U68D_OUT, file); writeLines(H, f, useBytes = TRUE); fwrite(d, f, append = TRUE, col.names = TRUE, na = "NA"); f }
U68D_files <- character()
U68D_files <- c(U68D_files, U68D_write("Figure1_A_timeline.csv", "Figure1", "A  Study timeline",
  paste(U68D_line("R/U25b_figures.R", "^p1a <- ggplot", FALSE), "（作图链 R/U46_figures.R → R/U38_figures.R → R/U36_figures.R → R/U25e_figures.R → R/U25b_figures.R；标签与位置经 U36、U38 的替换）"),
  "p1a$data（时间线：日期、标签）", p1a$data))
U68D_files <- c(U68D_files, U68D_write("Figure1_B_flow.csv", "Figure1", "B  Selection of the cohorts",
  paste(U68D_line("R/U25b_figures.R", "^p1b <- ggplot", FALSE), "（作图链同上；流程框的标签含人数）"), "p1b$data（流程框：列 x、标签、位置）", p1b$data))
U68D_files <- c(U68D_files, U68D_write("Figure2_A_cohorts.csv", "Figure2", "A  Three study cohorts: specification approximation, >15 minutes",
  paste(U68D_line("R/U38_figures_new.R", "^pA <- stack\\(F2A", FALSE), "；数据", U68D_line("R/U38_figures_new.R", "^F2A <- rbindlist", FALSE), "（模块 M 第 4 项读 U42 更正后的 u42-J1 结果：R/U46_figures.R 的替换）"),
  "pA$data（三类的病例数 k、分母 n 与百分数 pct）", pA$data))
U68D_files <- c(U68D_files, U68D_write("Figure2_B_case_pools.csv", "Figure2", "B  Broader case pools (post hoc)",
  paste(U68D_line("R/U38_figures_new.R", "^pB <- stack\\(FB", FALSE), "；数据", U68D_line("R/U38_figures_new.R", "^FB <- rbindlist", FALSE), "（U35 表 B 读 U42 更正后的 J10 精确数版：R/U46_figures.R 的替换）"),
  "pB$data（三类的病例数 k、分母 n 与百分数 pct）", pB$data))
U68D_Z <- readRDS(U68D_IN$Figure3[1]); stopifnot(length(U68D_Z$data) == 6, identical(names(U68D_Z$SEL3), LETTERS[1:6]))
for (U68D_i in 1:6) { U68D_L <- LETTERS[U68D_i]
  U68D_files <- c(U68D_files, U68D_write(sprintf("Figure3_%s.csv", U68D_L), "Figure3", sprintf("分面 %s", U68D_L), paste(U68D_line("R/U66_figure3.R", "saveRDS(list(PAN = PAN, SEL3 = SEL3", TRUE), "（U66 作图时另存各分面画出的数据：data 为每个分面 p$data 的 grp、n、ev、risk、lo、hi、failed；R/U66_figure3_check.R 已读回核对 S12.1）"),
    sprintf("U66_figure3_panels.rds 的 data[[%d]]（画出的组：n、事件数、标准化风险与 CI，百分数）", U68D_i), U68D_Z$data[[U68D_i]],
    extra = c(sprintf("title: %s", gsub("\n", " / ", U68D_Z$title[[U68D_i]], fixed = TRUE)), if (!is.null(U68D_Z$caption)) sprintf("caption: %s", gsub("\n", " ", U68D_Z$caption[[U68D_i]], fixed = TRUE)) else character()))) }
U68D_files <- c(U68D_files, U68D_write("Figure4.csv", "Figure4", "C1：每 10 分钟 OR（确认队列）与发现队列参照值（方案表）",
  paste(U68D_line("R/U25e_figures.R", "'p3 <- ggplot(L3, aes(y = yy))", TRUE), "（R/U25e_figures.R 插入作图源代码的图 4 部分；数据 L3 由 C1_estimates.csv、C1_spec_exposure.csv 与方案 §4 的 R0 reference values 表组成）"),
  "p3$data（L3：行、队列、OR、CI 下限与上限）", p3$data))
U68D_rr <- vapply(c("Figure1", "Figure2", "Figure4"), function(fg) isTRUE(U68D_rer(fg)), TRUE)
cat(sprintf("U68 D: %d files written to %s; rerun PNG identical to figures_v10: %s; Figure 3 rds element names: %s\n", length(U68D_files), U68D_OUT,
            paste(sprintf("%s %s", names(U68D_rr), U68D_rr), collapse = ", "), paste(names(U68D_Z), collapse = ",")))
