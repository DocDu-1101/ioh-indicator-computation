# ============================================================
# U25e 第 3 项：Figure 1–4（稿件 v5）与 Figure S10.5a → manuscript/figures_v5/（PNG 300 dpi；PDF 嵌入字体；TIFF 500 dpi LZW）
#   读入 R/U25b_figures.R（不改），先做 U29d 的替换（u29d_fig_src）与 U25d 的输出设备替换（u25d_fig_src），再做 U25e 的替换：
#     1. Figure 1：时间线标签去掉 tag 名（事件与日期保留；tag 列表在补充材料 S2.2）
#     2. Figure 2：横轴说明改为「point: flagged; bar: possible range under the rules in use」；内容不变
#     3. 新 Figure 3 = 模块 L（v4 的 Figure 4）重画：只画达到报告规则的组（≥40 人且 ≥10 事件），每个估计旁写 n 与事件数；
#        未达规则的组连同 n 列在各面板下方；去掉空行；每个面板写明重抽失败数。6 个面板各为一张 ggplot，用 grid 排成 3 × 2
#     4. 新 Figure 4 = C1（v4 的 Figure 3）：去掉右侧的相容性面板，每个模型标出事件数；相容性比值单独画成 Figure S10.5a（补充材料 S10.5）
#   所有数字仍由脚本从 v3-real-r1 的结果文件与方案表格读出。u25e_fig_src() 供 R/U25e_v8d_check.R 复用。运行：Rscript R/U25e_figures.R
# ============================================================
u25e_fig_src <- function(od = 'file.path("manuscript", "figures_v5")') {
  U25D_FIG_NO_RUN <- U29D_FIG_NO_RUN <- TRUE; source("R/U25d_figures.R", local = TRUE); source("R/U29d_figures.R", local = TRUE)
  src <- u25d_fig_src(u29d_fig_src(readLines("R/U25b_figures.R", encoding = "UTF-8", warn = FALSE)))
  r1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
  src <- r1(src, 'OD <- file.path("manuscript", "figures_v4")', paste0("OD <- ", od))
  tl <- grep("^  label = c\\(|^            \"Post hoc|^            \"Protocol v3.0", src); stopifnot(length(tl) == 3)
  k0 <- sum(lengths(regmatches(src[tl], gregexpr("\\\\ntag [a-z0-9-]+", src[tl])))); stopifnot(k0 == 4)
  src[tl] <- gsub("\\\\ntag [a-z0-9-]+", "", src[tl])                                            # 1. 去掉 4 个 tag 名
  src <- r1(src, '— point: flagged; bar: flagged to flagged or indeterminate"', '— point: flagged; bar: possible range under the rules in use"')   # 2.
  a <- which(src == "# ---------- Figure 3 ----------"); b <- which(src == "# ---------- Figure 4 ----------"); e <- which(src == "# ---------- 读取的文件清单 ----------")
  stopifnot(length(a) == 1, length(b) == 1, length(e) == 1, a < b, b < e)
  NEW <- c(
  "# ---------- Figure 4（v5）：C1，不含相容性面板；每个模型标出事件数 ----------",
  'est <- rd(file.path(RUN1, "C1_estimates.csv")); spx <- rd(file.path(RUN1, "C1_spec_exposure.csv"))',
  src[grep("^r0t <- md_table", src)], src[grep("^r0t\\[, hyp := ", src)], src[grep("^ci3 <- regmatches", src)],
  'ROWS <- data.table(hk = c("CH1", "CH2", "CH3a", "CH3b", "O4", "CH1spec"),',
  '  lab = c("CH1: prolonged stay or death (O1)", "CH2: minutes given a ≥15-min indicator (O1)", "CH3a: non-home discharge (O2)", "CH3b: return to theatre (O3)", "Composite outcome (O4)", "CH1 with specification minutes (O1)"),',
  '  status = c("Confirmed", "Confirmed", "Confirmed", "Skipped (exploratory, Firth)", "Secondary", "Secondary"))',
  'stopifnot(spx[hyp == "CH1"]$n == est[hyp == "CH1"]$n)                                    # 规格分钟的 CH1 与 CH1 用同一结局与人数',
  'F3 <- rbind(est[hyp %in% c("CH1", "CH2", "CH3a", "CH3b", "O4"), .(hk = hyp, set, or, lo, hi, ev = events, n)],',
  '            spx[hyp == "CH1", .(hk = "CH1spec", set, or, lo, hi, ev = est[hyp == "CH1"]$events, n)])',
  'F3 <- merge(ROWS, F3, by = "hk"); F3 <- merge(F3, r0t[, .(hk = hyp, set, r_or, r_lo, r_hi)], by = c("hk", "set"), all.x = TRUE); F3[hk == "CH1spec", c("r_or", "r_lo", "r_hi") := NA_real_]',
  'rlab <- function(h) { r <- F3[hk == h]; sprintf("%s\\n[%s; %s set; %s events]", r$lab, r$status, r$set, prettyNum(r$ev, big.mark = ",")) }',
  'F3[, row := factor(vapply(hk, rlab, ""), levels = rev(vapply(ROWS$hk, rlab, "")))]',
  'L3 <- rbind(F3[, .(row, cohort = "Confirmation cohort", or, lo, hi, dy = .14)], F3[!is.na(r_or), .(row, cohort = "Discovery cohort reference (protocol table)", or = r_or, lo = r_lo, hi = r_hi, dy = -.14)])',
  'L3[, yy := as.numeric(row) + dy][, cohort := factor(cohort, levels = c("Confirmation cohort", "Discovery cohort reference (protocol table)"))]',
  'p3 <- ggplot(L3, aes(y = yy)) + geom_vline(xintercept = 1, linetype = 2, colour = "grey50") + geom_linerange(aes(xmin = lo, xmax = hi, colour = cohort)) +',
  '  geom_point(aes(x = or, colour = cohort, shape = cohort), size = 2.2) + scale_x_log10(breaks = c(.8, .9, 1, 1.1, 1.2, 1.3)) +',
  '  scale_y_continuous(breaks = seq_along(levels(F3$row)), labels = levels(F3$row), expand = expansion(add = .5)) +',
  '  scale_colour_manual(values = c(OI[["blue"]], OI[["grey"]]), name = NULL) + scale_shape_manual(values = c(16, 17), name = NULL) +',
  '  labs(x = "Odds ratio per 10 minutes with MAP <65 mmHg (95% CI), log scale", y = NULL) + TH + theme(legend.position = "bottom", axis.text.y = element_text(size = 7.5))',
  'save_fig("Figure4", 7.5, 4.6, function() print(p3))',
  "# ---------- Figure S10.5a（v5）：确认队列与发现队列 OR 之比（v4 Figure 3 的右侧面板） ----------",
  'CR <- merge(ROWS, est[!is.na(compat_ratio), .(hk = hyp, set, or = compat_ratio, lo = compat_lo, hi = compat_hi)], by = "hk")',
  'CR[, row := factor(sprintf("%s\\n[%s; %s set]", lab, status, set), levels = rev(sprintf("%s\\n[%s; %s set]", lab, status, set)[order(match(hk, ROWS$hk))]))]',
  'pS <- ggplot(CR, aes(y = row)) + geom_vline(xintercept = 1, linetype = 2, colour = "grey50") + geom_linerange(aes(xmin = lo, xmax = hi), colour = OI[["green"]]) +',
  '  geom_point(aes(x = or), colour = OI[["green"]], shape = 15, size = 2.2) + scale_x_log10(breaks = c(.8, .9, 1, 1.1, 1.2)) +',
  '  labs(x = "Ratio of odds ratios, confirmation / discovery (95% CI), log scale", y = NULL) + TH + theme(axis.text.y = element_text(size = 7.5))',
  'save_fig("FigureS10_5a", 6.5, 3.4, function() print(pS))',
  "# ---------- Figure 3（v5）：模块 L，只画达到报告规则的组；未达规则的组与重抽失败数写在各面板下方 ----------",
  src[grep("^GEN <- c\\(一致未标记", src)], src[grep("^CT <- c\\(primary = ", src)], src[grep("^PS <- c\\(C = ", src)],
  src[grep("^F4 <- rbindlist", src)], src[grep("^  d\\[, \\.\\(cohort = sprintf", src)],
  'F4[, grp := factor(grp, levels = rev(GEN))][, cohort := factor(cohort, levels = unique(cohort))][, contrast := factor(contrast, levels = CT)]',
  'PAN <- unique(F4[, .(cohort, contrast)])[order(cohort, contrast)]; stopifnot(nrow(PAN) == 6)',
  'P4 <- lapply(seq_len(nrow(PAN)), function(i) { d <- F4[cohort == PAN$cohort[i] & contrast == PAN$contrast[i]]; dr <- d[rep == TRUE]; dn <- d[rep == FALSE]; stopifnot(length(unique(d$failed)) == 1)',
  '  dr[, grp := droplevels(grp)]                                                          # 去掉空行：只留本面板已估计的组',
  '  cap <- c(sprintf("Failed resamples: %s of 2,000.", prettyNum(d$failed[1], big.mark = ",")),',
  '           if (nrow(dn)) sprintf("Below the reporting rule (not estimated): %s.", paste(sprintf("%s, n = %s", as.character(dn$grp), prettyNum(dn$n, big.mark = ",")), collapse = "; ")))',
  '  ggplot(dr, aes(y = grp)) + geom_linerange(aes(xmin = lo, xmax = hi), colour = OI[["blue"]]) + geom_point(aes(x = risk), colour = OI[["blue"]], size = 2.2) +',
  '    geom_text(aes(x = 99, label = sprintf("n = %s; %s events", prettyNum(n, big.mark = ","), prettyNum(ev, big.mark = ","))), hjust = 1, size = 2.4, colour = "grey20") +',
  '    scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) + labs(title = paste(c(as.character(PAN$cohort[i]), strwrap(as.character(PAN$contrast[i]), 62)), collapse = "\\n"), caption = paste(strwrap(paste(cap, collapse = " "), 88), collapse = "\\n"),',
  '      x = "Standardised risk of prolonged stay or death, % (95% CI)", y = NULL) + TH +',
  '    theme(plot.title.position = "plot", plot.caption.position = "plot", plot.title = element_text(size = 7.5, face = "bold"), plot.caption = element_text(size = 6.8, hjust = 0, colour = "grey25"), axis.title.x = element_text(size = 7.5), axis.text.y = element_text(size = 7.5)) })',
  'NR4 <- vapply(seq_len(nrow(PAN)), function(i) nrow(F4[cohort == PAN$cohort[i] & contrast == PAN$contrast[i] & rep == TRUE]), 0L)',
  'HT4 <- vapply(1:3, function(r) max(NR4[PAN[, as.integer(cohort)] == r]), 0L) * .42 + 1.55            # 每行高度随已估计组数变化（英寸）',
  'save_fig("Figure3", 9, sum(HT4), function() { grid.newpage(); pushViewport(viewport(layout = grid.layout(3, 2, heights = unit(HT4, "in"))))',
  '  for (i in seq_len(nrow(PAN))) print(P4[[i]], vp = viewport(layout.pos.row = as.integer(PAN$cohort[i]), layout.pos.col = as.integer(PAN$contrast[i]))) })')
  src <- c(src[seq_len(a - 1)], NEW, src[e:length(src)])
  src <- r1(src, '"- **Figure 3：** C1_estimates.csv、C1_spec_exposure.csv（v3-real-r1）；方案 §4「R0 reference values」表",',
            '"- **Figure 3（v5）：** L_<C|R0|VDB>_<primary|secondary>_adjusted.csv（v3-real-r1）", "- **Figure 4（v5）：** C1_estimates.csv、C1_spec_exposure.csv（v3-real-r1）；方案 §4「R0 reference values」表", "- **Figure S10.5a（v5）：** C1_estimates.csv 的 compat_ratio、compat_lo、compat_hi（v3-real-r1）",')
  src <- r1(src, '  "- **Figure 4：** L_<C|R0|VDB>_<primary|secondary>_adjusted.csv（v3-real-r1）", "", "全部读取记录：",', '  "", "全部读取记录：",')
  src <- r1(src, 'writeLines(c("# Figure 1–4 读取的文件（R/U25b_figures.R 自动生成）", "",', 'writeLines(c("# Figure 1–4 与 Figure S10.5a 读取的文件（R/U25e_figures.R 自动生成；稿件 v5 的编号）", "",')
  src <- r1(src, 'message("figures written: ", paste(list.files(OD, "^Figure[0-9][.](png|pdf)$"), collapse = ", "))', 'message("figures written: ", paste(list.files(OD, "^Figure.*[.](png|pdf|tif)$"), collapse = ", "))')
  src }
if (!exists("U25E_FIG_NO_RUN")) eval(parse(text = u25e_fig_src(), encoding = "UTF-8"))
