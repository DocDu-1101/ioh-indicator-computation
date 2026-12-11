# ============================================================
# U20（2026-10-16，作者指示第 6 项）：重画 Supplementary Figure S6（模块 E 的 E3）
# 只读聚合表 output_safe/V2_moduleE_results_E3.csv（冻结代码 U15_moduleE_full.R 的输出：每个队列 × 版本一条曲线，0–60 分钟逐分钟；
#   列：队列、版本、分钟、差（版本减参照的 log OR 曲线之差，各曲线相对于 15 分钟）、lo、hi（2,000 次配对 bootstrap 的逐点 95% 带））。
#   冻结代码先把各起点的曲线取平均再减参照（estimate_full() 中 curve 为各起点平均），因此每个版本一条曲线即起点平均。
# 版式同 Figure 5 / S7：Okabe–Ito 配色、无网格、pointsize 8、文字 ≥ 8 pt；PNG 300 dpi（覆盖原 150 dpi 文件）与 PDF
# 核对：每条曲线的最大绝对值须等于 V2_moduleE_results.md E3 表的点估计（差 ≤ 0.001），否则停止；结果写到 output_safe/U20_figureS6_check.md
# ============================================================
source("config.R")
FIGD <- file.path("manuscript", "figures")
OI <- c(blue = "#0072B2", verm = "#D55E00", orange = "#E69F00", sky = "#56B4E9", green = "#009E73", grey = "#999999")
INK <- "#000000"; INK2 <- "#333333"; MINUS <- "−"
E <- fread(file.path(OUT_DIR, "V2_moduleE_results_E3.csv"), encoding = "UTF-8")
stopifnot(identical(names(E), c("队列", "版本", "分钟", "差", "lo", "hi")), all(E[, .N, by = .(队列, 版本)]$N == 61),
          !anyDuplicated(E[, .(队列, 版本, 分钟)]), all(E[分钟 == 15, abs(差)] < 1e-12))
# ---------- 与 E3 表核对 ----------
x <- readLines(file.path(OUT_DIR, "V2_moduleE_results.md"), encoding = "UTF-8", warn = FALSE)
i0 <- grep("^## E3", x); tb <- x[(i0 + 1):length(x)]; tb <- tb[seq_len(which(!grepl("^\\||^$", tb))[1] - 1)]; tb <- tb[grepl("^\\| (MOVER|VitalDB) ", tb)]
T3 <- rbindlist(lapply(strsplit(tb, "|", fixed = TRUE), function(z) { z <- trimws(z); data.table(队列 = z[2], 版本 = z[3], 表中点估计 = as.numeric(sub(" .*$", "", z[4]))) }))
chkt <- merge(E[, .(图中最大绝对值 = max(abs(差))), by = .(队列, 版本)], T3, by = c("队列", "版本"))
chkt[, 差值 := abs(图中最大绝对值 - 表中点估计)]
stopifnot(nrow(chkt) == 9, nrow(T3) == 9)
ok <- all(chkt$差值 <= 0.001)
rep_ <- c("# U20：Figure S6 与 E3 表的核对", "", paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U20_figureS6.R`"), "",
          "每个队列 × 版本一条曲线（0–60 分钟逐分钟，61 个点），即起点平均（冻结代码先平均各起点的曲线再减参照）。规则：图中曲线的最大绝对值与 E3 表点估计之差 ≤ 0.001。", "",
          "| 队列 | 版本 | 图中最大绝对值 | E3 表点估计 | 差 |", "| --- | --- | --- | --- | --- |",
          chkt[, sprintf("| %s | %s | %.4f | %.3f | %.4f |", 队列, 版本, 图中最大绝对值, 表中点估计, 差值)], "", paste0("结论：", if (ok) "PASS" else "FAIL"))
writeLines(rep_, file.path(OUT_DIR, "U20_figureS6_check.md"), useBytes = TRUE)
if (!ok) stop("图中最大绝对值与 E3 表不一致")
# ---------- 作图 ----------
VCOL <- c(D1 = OI[["orange"]], D2 = OI[["sky"]], D3 = OI[["blue"]], D4 = OI[["verm"]], R1 = OI[["green"]])
VLAB <- c(D1 = "D1, every 3 min", D2 = "D2, every 5 min", D3 = "D3, 5-min median", D4 = "D4, D3 + binning", R1 = "R1, per minute")
draw <- function(stem, w_mm, h_mm, fun) {
  for (ext in c("pdf", "png")) {
    f <- file.path(FIGD, paste0(stem, ".", ext))
    if (ext == "pdf") cairo_pdf(f, width = w_mm / 25.4, height = h_mm / 25.4, pointsize = 8)
    else png(f, width = w_mm / 25.4, height = h_mm / 25.4, units = "in", res = 300, pointsize = 8, type = "cairo")
    par(family = "sans", ps = 8, cex = 1, cex.axis = 1, cex.lab = 1, cex.main = 1, col.axis = INK2, col.lab = INK, fg = INK2,
        mgp = c(2, 0.5, 0), tcl = -0.3, las = 1)
    fun(); dev.off()
  }
}
draw("FigureS6_moduleE_E3", 174, 82, function() {
  par(mfrow = c(1, 2)); par(cex = 1)
  for (co in c("MOVER", "VitalDB")) {
    d <- E[队列 == co]; vs <- intersect(names(VCOL), unique(d$版本))
    par(mar = c(3.2, 3.8, 2.2, 0.6))
    yl <- range(c(d$lo, d$hi)); plot(NA, xlim = c(0, 60), ylim = yl, axes = FALSE, xlab = "", ylab = "", xaxs = "i")
    for (v in vs) { dv <- d[版本 == v][order(分钟)]
      polygon(c(dv$分钟, rev(dv$分钟)), c(dv$lo, rev(dv$hi)), col = adjustcolor(VCOL[[v]], 0.15), border = NA) }
    abline(h = 0, col = OI[["grey"]], lty = 2); abline(v = 15, col = OI[["grey"]], lty = 3)
    for (v in vs) { dv <- d[版本 == v][order(分钟)]; lines(dv$分钟, dv$差, col = VCOL[[v]], lwd = 1.6) }
    axis(1, at = seq(0, 60, 10)); yt <- pretty(yl, 5); axis(2, at = yt, labels = sub("^-", MINUS, sprintf("%.2f", yt)))
    mtext("Minutes with MAP below 65 mmHg", side = 1, line = 2, cex = 1)
    mtext("Difference in log OR (version − reference)", side = 2, line = 2.8, las = 0, cex = 1)
    mtext(sprintf("%s arterial-line population (n = %s)", co, if (co == "MOVER") "320" else "738"), side = 3, line = 0.6, adj = 0,
          at = grconvertX(0.02, "nfc", "user"), font = 2, cex = 1)
    legend("bottomleft", VLAB[vs], col = VCOL[vs], lwd = 1.6, bty = "o", box.col = NA, bg = adjustcolor("white", 0.85), cex = 1, y.intersp = 1.1, inset = c(0.01, 0.01))
  }
})
message("完成：", file.path(FIGD, "FigureS6_moduleE_E3.png"), "（300 dpi）与 PDF；核对 ", if (ok) "PASS" else "FAIL")
