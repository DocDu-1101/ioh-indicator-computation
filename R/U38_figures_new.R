# ---------- U38a 第 13 项：同 R/U36_figures_new.R，只加大字号（正文图按最终宽度不小于 8 pt，补充材料的图不小于 7 pt）与相应的排版；内容与数字不变（由 R/U38_figures.R 插入到作图源代码中执行） ----------
CATLAB <- c(flag = "Flagged regardless of uncovered time (H > 15)", indet = "Indeterminate (H ≤ 15 < H + U)", noflag = "Not flagged regardless (H + U ≤ 15)")
F2A <- rbindlist(lapply(c("C", "R0", "VDB"), function(p) { d <- rd(file.path(RUN1, sprintf("M_%s_item4.csv", p)))[规则 == "规格组合" & 子集 == "全部" & 边界 == ">15"]; stopifnot(nrow(d) == 1)
  data.table(y = sprintf("%s\nn = %s", COH[[p]], prettyNum(d$n, big.mark = ",")), n = d$n, flag = d$一定标记, indet = d$无法确定, noflag = d$一定不标记) }))
stopifnot(identical(F2A[, sprintf("%d/%d/%d", flag, indet, noflag)], c("488/322/880", "265/134/331", "475/302/586")), all(F2A[, flag + indet + noflag == n]))   # 指令第 1 节列出的数字
u35 <- readLines(file.path("manuscript", "_supp_parts", "U35_results_exact.md"), encoding = "UTF-8", warn = FALSE); SRC[[length(SRC) + 1]] <- "manuscript/_supp_parts/U35_results_exact.md（表 B）"
tabB <- function(db) { h <- grep(sprintf("^\\*\\*Table B \\(%s\\)\\. ", db), u35); stopifnot(length(h) == 1)
  n <- as.integer(gsub(",", "", sub("^.*\\(n = ([0-9,]+)\\).*$", "\\1", u35[h])))
  j <- h + which(startsWith(u35[(h + 1):length(u35)], "| 1. "))[1]; rows <- u35[j:(j + 5)]; stopifnot(all(startsWith(rows, paste0("| ", 1:6, ". "))))
  rbindlist(lapply(rows, function(r) { cc <- trimws(strsplit(r, "|", fixed = TRUE)[[1]])[-1]; k <- as.integer(gsub(",", "", strsplit(cc[3], " / ", fixed = TRUE)[[1]])); stopifnot(length(k) == 3)
    data.table(m = as.integer(sub("^([0-9])[.].*$", "\\1", cc[1])), n = n, flag = k[1], indet = k[2], noflag = k[3]) })) }
B35 <- list(MOVER = tabB("MOVER"), VitalDB = tabB("VitalDB"))
stopifnot(identical(B35$MOVER[m %in% c(1, 5), sprintf("%d/%d/%d", flag, indet, noflag)], c("12624/6049/31283", "11730/6913/31313")),
          identical(B35$VitalDB[m %in% c(1, 5), sprintf("%d/%d/%d", flag, indet, noflag)], c("1148/561/1835", "941/998/1605")),
          B35$MOVER$n[1] == 49956, B35$VitalDB$n[1] == 3544, all(sapply(B35, function(d) all(d[, flag + indet + noflag == n]))))
MLAB6 <- c("1 Specification approximation (registered)", "2 Engine combination", "3 Sources carried forward separately, then higher value", "4 2020 public artifact rules", "5 Five-minute medians of arterial series", "6 Carry-forward limit 15 minutes")
DBLAB <- c(MOVER = "MOVER: adult anesthetics (post hoc)", VitalDB = "VitalDB: cases with an arterial channel (post hoc)")
stack <- function(d, ylev, facet = FALSE) { L <- melt(d, measure.vars = c("flag", "indet", "noflag"), variable.name = "cat", value.name = "k")
  L[, pct := 100 * k / n][, cat := factor(as.character(cat), levels = names(CATLAB))][, y := factor(y, levels = rev(ylev))]
  p <- ggplot(L, aes(y = y, x = pct, fill = cat)) + geom_col(width = .64, colour = "black", linewidth = .25, position = position_stack(reverse = TRUE)) +
    geom_text(aes(label = ifelse(pct >= 4, sprintf("%.1f%%", pct), ""), colour = cat), position = position_stack(vjust = .5, reverse = TRUE), size = 2.85) +   # 不足 4% 的色段太窄，不标（数字见表）
    scale_fill_manual(values = c(flag = "grey25", indet = "grey72", noflag = "white"), labels = CATLAB, name = NULL) +
    scale_colour_manual(values = c(flag = "white", indet = "black", noflag = "black"), guide = "none") +
    scale_x_continuous(limits = c(0, 100.5), breaks = seq(0, 100, 20), expand = c(0, 0)) + labs(x = "Cases, %", y = NULL) + TH +
    theme(legend.position = "bottom", legend.direction = "vertical", panel.grid.major.y = element_blank(), axis.text = element_text(size = 8), axis.title = element_text(size = 9), legend.text = element_text(size = 8), strip.text = element_text(size = 8), plot.caption = element_text(size = 8))
  if (facet) p <- p + facet_wrap(~db, ncol = 1, scales = "free_y") + theme(strip.text = element_text(size = 8, face = "bold"))
  p }
# ---------- Figure 2（v8） ----------
pA <- stack(F2A, F2A$y) + labs(title = "A  Three study cohorts: specification approximation, >15 minutes") + theme(legend.position = "none", plot.title = element_text(size = 9, face = "bold"), plot.title.position = "plot")
FB <- rbindlist(lapply(names(B35), function(db) B35[[db]][m %in% c(1, 5), .(db = DBLAB[[db]], y = sprintf("%s\nn = %s", c(`1` = "Specification approximation", `5` = "Five-minute median aggregation")[as.character(m)], prettyNum(n, big.mark = ",")), n, flag, indet, noflag)]))
FB[, db := factor(db, levels = DBLAB)]
pB <- stack(FB, FB$y, facet = TRUE) + labs(title = "B  Broader case pools (post hoc): specification approximation\n    and five-minute median aggregation of arterial series") + theme(plot.title = element_text(size = 9, face = "bold"), plot.title.position = "plot")
FW2 <- 6.75; save_fig("Figure2", FW2, 6.9, function() { grid.newpage(); pushViewport(viewport(layout = grid.layout(2, 1, heights = unit(c(2.35, 4.55), "in"))))
  print(pA, vp = viewport(layout.pos.row = 1, layout.pos.col = 1)); print(pB, vp = viewport(layout.pos.row = 2, layout.pos.col = 1)) })
# ---------- Figure S11.6a：U35 六种实现方式 ----------
F6 <- rbindlist(lapply(names(B35), function(db) B35[[db]][, .(db = DBLAB[[db]], y = sprintf("%s (n = %s)", MLAB6[m], prettyNum(n, big.mark = ",")), n, flag, indet, noflag)]))
F6[, db := factor(db, levels = DBLAB)]
pS6 <- stack(F6, F6$y, facet = TRUE)
FWS6 <- 6.5; save_fig("FigureS11_6a", FWS6, 6.4, function() print(pS6))
# ---------- Figure 3（v8）与 Figure S12.1a：模块 L 的面板，标题与说明按较窄的面板重新换行（内容不变） ----------
rewrap <- function(p, i, lab = NULL, wt = 54, wc = 70, fs = 8, gs = 2.85) { t0 <- strsplit(p$labels$title, "\n", fixed = TRUE)[[1]]; cap <- gsub("\n", " ", p$labels$caption)
  tt <- c(strwrap(t0[1], wt), strwrap(paste(t0[-1], collapse = " "), wt)); if (!is.null(lab)) tt[1] <- paste0(lab, "  ", tt[1])
  p$layers <- Filter(function(l) !inherits(l$geom, "GeomText"), p$layers)                     # n 与事件数仍写在各估计值旁（图注的写法），窄面板中移到该行线的上方，以免压住点与区间
  p + geom_text(aes(x = 99, label = sprintf("n = %s; %s events", prettyNum(n, big.mark = ","), prettyNum(ev, big.mark = ","))), hjust = 1, vjust = 0, nudge_y = .12, size = gs, colour = "grey20") + theme(plot.title = element_text(size = fs + .5, face = "bold"), plot.caption = element_text(size = fs, hjust = 0, colour = "grey25"), axis.title.x = element_text(size = fs), axis.text.x = element_text(size = fs), axis.text.y = element_text(size = fs), axis.title.y = element_text(size = fs), legend.text = element_text(size = fs), strip.text = element_text(size = fs)) +
    labs(title = paste(tt, collapse = "\n"), caption = paste(strwrap(cap, wc), collapse = "\n"), x = "Standardized risk of\nprolonged stay or death,\n% (95% CI)") }
stopifnot(nrow(PAN) == 6, grepl("^Confirmation", as.character(PAN$cohort[1])), grepl("^Confirmation", as.character(PAN$cohort[2])), grepl("^Discovery", as.character(PAN$cohort[4])), grepl("^VitalDB", as.character(PAN$cohort[6])),
          as.character(PAN$contrast[1]) == CT[["primary"]], all(as.character(PAN$contrast[c(2, 4, 6)]) == CT[["secondary"]]))
SEL3 <- c(A = 1, B = 2, C = 4, D = 6)
P3n <- lapply(names(SEL3), function(L) rewrap(P4[[SEL3[[L]]]], SEL3[[L]], L, wt = 44, wc = 52, fs = 8, gs = 2.85)); NR3 <- NR4[SEL3]; HT3 <- c(max(NR3[1:2]), max(NR3[3:4])) * .5 + 2.35
FW3 <- 6.75; save_fig("Figure3", FW3, sum(HT3), function() { grid.newpage(); pushViewport(viewport(layout = grid.layout(2, 2, heights = unit(HT3, "in"))))
  for (k in 1:4) print(P3n[[k]], vp = viewport(layout.pos.row = (k + 1) %/% 2, layout.pos.col = 2 - k %% 2)) })
P12 <- lapply(seq_len(nrow(PAN)), function(i) rewrap(P4[[i]], i, wt = 50, wc = 60, fs = 7.5, gs = 2.65)); HT12 <- vapply(1:3, function(r) max(NR4[PAN[, as.integer(cohort)] == r]), 0L) * .46 + 2.05
FW[["FigureS12_1a"]] <- 6.75; save_fig("FigureS12_1a", FW[["FigureS12_1a"]], sum(HT12), function() { grid.newpage(); pushViewport(viewport(layout = grid.layout(3, 2, heights = unit(HT12, "in"))))
  for (i in seq_len(nrow(PAN))) print(P12[[i]], vp = viewport(layout.pos.row = as.integer(PAN$cohort[i]), layout.pos.col = as.integer(PAN$contrast[i]))) })
# ---------- 字号：每张图中最小的字（ggplot 主题元素与文字图层），按最终宽度折算 ----------
min_pt <- function(p) { th <- p$theme; els <- c("axis.text.x", "axis.text.y", "axis.title.x", "axis.title.y", "legend.text", "strip.text.x", "strip.text.y", "plot.title", "plot.caption")
  s1 <- vapply(els, function(e) { z <- tryCatch(ggplot2::calc_element(e, th), error = function(err) NULL); if (inherits(z, "element_text") && !is.null(z$size)) z$size else NA_real_ }, 0)
  s2 <- vapply(p$layers, function(l) if (inherits(l$geom, c("GeomText", "GeomLabel")) && !is.null(l$aes_params$size)) l$aes_params$size * ggplot2::.pt else NA_real_, 0)
  min(c(s1, s2), na.rm = TRUE) }
FS <- data.table(fig = c("Figure 1", "Figure 2", "Figure 3", "Figure 4", "Figure S10.5a", "Figure S11.1a", "Figure S11.6a", "Figure S12.1a"),
  w = c(FW[["Figure1"]], FW2, FW3, 7.5, 6.5, FW[["FigureS11_1a"]], FWS6, FW[["FigureS12_1a"]]), final = c(6.75, 6.75, 6.75, 6.75, 6.3, 6.3, 6.3, 6.3),
  pt = c(min(min_pt(p1a), min_pt(p1b)), min(min_pt(pA), min_pt(pB)), min(vapply(P3n, min_pt, 0)), min_pt(p3), min_pt(pS), min_pt(p2), min_pt(pS6), min(vapply(P12, min_pt, 0))))
FS[, eff := pt * pmin(1, final / w)]
writeLines(c("# U38a：稿件 v8c 的图的核对（R/U38_figures.R 自动生成；正文图按最终宽度不小于 8 pt，补充材料的图不小于 7 pt）", "",
  "## 新 Figure 2 的数字（脚本读出，与指令第 1 节列出的数字断言相同）", "",
  sprintf("- A（模块 M 第 4 项，规格组合，>15，v3-real-r1）：%s", paste(sprintf("%s %d / %d / %d", sub("\n.*$", "", F2A$y), F2A$flag, F2A$indet, F2A$noflag), collapse = "；")),
  sprintf("- B（U35 表 B，第 1 种与第 5 种）：MOVER（n = %s）%s；VitalDB（n = %s）%s", prettyNum(B35$MOVER$n[1], big.mark = ","), paste(B35$MOVER[m %in% c(1, 5), sprintf("%s / %s / %s", prettyNum(flag, big.mark = ","), prettyNum(indet, big.mark = ","), prettyNum(noflag, big.mark = ","))], collapse = " 与 "),
          prettyNum(B35$VitalDB$n[1], big.mark = ","), paste(B35$VitalDB[m %in% c(1, 5), sprintf("%s / %s / %s", prettyNum(flag, big.mark = ","), prettyNum(indet, big.mark = ","), prettyNum(noflag, big.mark = ","))], collapse = " 与 ")),
  "", "## 字号（最终宽度：正文图按双栏 6.75 英寸；补充材料的图按嵌入宽度 6.3 英寸）", "", "| 图 | 设计宽度（英寸） | 最终宽度（英寸） | 图中最小字号（pt） | 按最终宽度折算（pt） |", "|---|---|---|---|---|",
  sprintf("| %s | %.2f | %.2f | %.1f | %.1f |", FS$fig, FS$w, FS$final, FS$pt, FS$eff), "",
  sprintf("最小的折算字号：%.1f pt（%s）。正文图最小 %.1f pt（要求 ≥8）；补充材料的图最小 %.1f pt（要求 ≥7）。", min(FS$eff), FS$fig[which.min(FS$eff)], min(FS$eff[1:4]), min(FS$eff[5:8])), sprintf("字号要求：%s", if (all(FS$eff[1:4] >= 8 - 1e-9) && all(FS$eff[5:8] >= 7 - 1e-9)) "满足" else "不满足"), "",
  "PNG 300 dpi、PDF（嵌入字体）、TIFF 500 dpi（LZW）；单图分面数：Figure 1 2 个、Figure 2 2 个、Figure 3 4 个、Figure 4 1 个。"), file.path("output_safe", "U38_figure_check.md"), useBytes = TRUE)
