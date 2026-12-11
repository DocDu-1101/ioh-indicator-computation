# ============================================================
# 第 6 步（阶段 15 按 FIGURE_SPEC.md 重写）：论文图
# 只读取已保存的结果文件，不拟合任何模型：
#   tables/05_dose_response.csv、05_estimates.csv、05b/05c/05d_estimates.csv、R4/R5b/R6/R7b/R8_estimates.csv、
#   tables/R3_spline_check.csv、R3_spline_check.txt（节点）、tables/R15_exposure_bins.csv（暴露分箱计数，均 ≥11）、
#   S_spec_details.csv、tables/R9_speccurve_summary.csv、tables/R9_extension_spline.csv、
#   tables/05c_calibration.csv、05c_calibration_stats.csv、R6_dag.txt
# 输出：output_safe/figures/ 下 Figure2–4 与 FigureS1–S5（PDF 矢量 + 600 dpi PNG）；
#       output_safe/tables/R15_figure_numbers.csv（图中写出的每个数字及其来源，供 R15_figure_check.R 核对）
# Figure 1（流程图）由 07_manuscript_tables.R 生成。
# 版式：Okabe–Ito 配色；pointsize 8、所有文字 cex ≥ 1（≥8 pt）；单栏 85 mm、双栏 174 mm
# ============================================================
source("config.R")
need_pkgs(c("dagitty"))
TAB <- file.path(OUT_DIR, "tables"); FIG <- file.path(OUT_DIR, "figures")
dir.create(FIG, showWarnings = FALSE)
OI <- c(blue = "#0072B2", verm = "#D55E00", orange = "#E69F00", sky = "#56B4E9", green = "#009E73", grey = "#999999")
INK <- "#000000"; INK2 <- "#333333"; BAND <- adjustcolor(OI[["sky"]], 0.35)
W1 <- 85; W2 <- 174   # mm
GE <- "≥"; LE <- "≤"
rd <- function(f) fread(file.path(OUT_DIR, f))
fmt2 <- function(x) sprintf("%.2f", x); fmtp <- function(p) if (p < 0.001) "<0.001" else sprintf("%.3f", p)

# 图中写出的数字登记表
NUMS <- list()
note_num <- function(fig, item, shown, source, skey, value) {
  NUMS[[length(NUMS) + 1]] <<- data.table(figure = fig, item = item, shown = shown, source = source, src_key = skey, value = value)
  shown
}

# 设备：PDF（cairo，矢量，支持 ≥ 等字符）与 600 dpi PNG；pointsize 8
draw <- function(stem, w_mm, h_mm, fun) {
  for (ext in c("pdf", "png")) {
    f <- file.path(FIG, paste0(stem, ".", ext))
    if (ext == "pdf") cairo_pdf(f, width = w_mm / 25.4, height = h_mm / 25.4, pointsize = 8)
    else png(f, width = w_mm / 25.4, height = h_mm / 25.4, units = "in", res = 600, pointsize = 8, type = "cairo")
    par(family = "sans", ps = 8, cex = 1, cex.axis = 1, cex.lab = 1, cex.main = 1, col.axis = INK2, col.lab = INK, fg = INK2,
        mgp = c(2, 0.5, 0), tcl = -0.3, las = 1)
    fun(); dev.off()
  }
}
log_ticks <- function(lim) { t <- c(0.25, 0.5, 0.75, 1, 1.5, 2, 3, 4, 6); t[t >= lim[1] * 0.999 & t <= lim[2] * 1.001] }

# ============================================================
# Figure 2：剂量–反应曲线（预设主分析）
# ============================================================
dr <- rd("tables/05_dose_response.csv")
e5 <- rd("tables/05_estimates.csv")
p_overall <- e5[grepl("overall Wald", label)]$p; p_nonlin <- e5[grepl("non-linearity", label)]$p
r3 <- readLines(file.path(OUT_DIR, "R3_spline_check.txt"), encoding = "UTF-8", warn = FALSE)
knots <- as.numeric(sub(".*节点 [0-9]：([0-9.]+) 分钟.*", "\\1", grep("节点 [0-9]：[0-9.]+ 分钟", r3, value = TRUE)))
stopifnot(length(knots) == 3)
bins <- rd("tables/R15_exposure_bins.csv")
stopifnot(all(bins$shown), all(bins$n >= 11))
p95 <- bins$p95[1]
draw("Figure2_dose_response", W1, 95, function() {
  layout(matrix(1:2, 2), heights = c(2.6, 1))
    par(cex = 1)   # layout() 会自动缩小 cex，这里恢复，保证文字 ≥8 pt
  par(mar = c(1.2, 3.6, 4.4, 0.6))
  yl <- c(min(dr$lo, 1) * 0.95, max(dr$hi, 1) * 1.05)
  plot(NA, xlim = c(-5, p95), ylim = yl, log = "y", yaxt = "n", xaxt = "n", bty = "l", xlab = "", ylab = "")
  axis(2, at = log_ticks(yl), labels = format(log_ticks(yl)))
  axis(1, at = seq(0, 90, 15), labels = FALSE)
  mtext("Adjusted OR (reference 0 min)", side = 2, line = 2.4, las = 0)
  polygon(c(dr$x, rev(dr$x)), c(dr$lo, rev(dr$hi)), col = BAND, border = NA)
  abline(h = 1, lty = 2, col = OI[["grey"]])
  lines(dr$x, dr$or, col = OI[["blue"]], lwd = 2)
  # 节点：x 轴上的短刻线
  axis(1, at = knots, labels = FALSE, tcl = 0.6, col.ticks = OI[["verm"]], lwd.ticks = 2)
  mtext("Pre-specified primary analysis:", side = 3, line = 3.2, adj = 0, font = 2)
  mtext("restricted cubic spline (3 knots)", side = 3, line = 2.2, adj = 0, font = 2)
  mtext(sprintf("Overall test P = %s; non-linearity P = %s",
                note_num("Figure 2", "overall P", fmtp(p_overall), "tables/05_estimates.csv", "overall Wald", p_overall),
                note_num("Figure 2", "non-linearity P", fmtp(p_nonlin), "tables/05_estimates.csv", "non-linearity", p_nonlin)),
        side = 3, line = 1.2, adj = 0)
  mtext(sprintf("Knots (orange ticks): %s minutes", paste(mapply(function(k, i) note_num("Figure 2", paste0("knot ", i), sprintf("%.0f", k),
        "R3_spline_check.txt", paste0("节点 ", i), k), knots, seq_along(knots)), collapse = ", ")), side = 3, line = 0.2, adj = 0, col = INK2)
  # 下：暴露分布（分箱计数，均 ≥11；0 分钟单独一箱；P95 以上一箱只在文字中给出）
  par(mar = c(3.2, 3.6, 0.4, 0.6))
  bb <- bins[is.finite(hi)]
  ymax <- max(bb$n) * 1.25
  plot(NA, xlim = c(-5, p95), ylim = c(0, ymax), xaxt = "n", yaxt = "n", bty = "l", xlab = "", ylab = "")
  axis(1, at = seq(0, 90, 15)); axis(2, at = pretty(c(0, max(bb$n)), 2))
  mtext("Cumulative minutes with MAP <65 mmHg", side = 1, line = 1.8)
  mtext("Surgeries", side = 2, line = 2.4, las = 0)
  for (i in seq_len(nrow(bb))) {   # 0 分钟一箱的计数写在右侧说明中，避免与相邻标签重叠
    x0 <- if (bb$hi[i] == 0) -4.5 else bb$lo[i]; x1 <- if (bb$hi[i] == 0) -0.5 else bb$hi[i]   # 0 分钟一箱画在 0 左侧
    rect(x0, 0, x1, bb$n[i], col = if (bb$hi[i] == 0) OI[["grey"]] else adjustcolor(OI[["grey"]], 0.6), border = "white")
    if (bb$hi[i] != 0) text((x0 + x1) / 2, bb$n[i], note_num("Figure 2", sprintf("bin %s-%s", bb$lo[i], bb$hi[i]), as.character(bb$n[i]),
                                           "tables/R15_exposure_bins.csv", sprintf("%s-%s", bb$lo[i], bb$hi[i]), bb$n[i]), pos = 3, offset = 0.15, xpd = TRUE)
  }
  over <- bins[!is.finite(hi)]
  text(p95, ymax, sprintf(">%s min: %s", note_num("Figure 2", "P95", sprintf("%.0f", p95), "tables/R15_exposure_bins.csv", "p95", p95),
                          note_num("Figure 2", "bin >P95", as.character(over$n), "tables/R15_exposure_bins.csv", "p95-Inf", over$n)), adj = c(1, 1))
})

# ============================================================
# 森林图（Figure 3 与补充图 S5）通用函数
# rows：kind（head / sub / text / row）、label、or、lo、hi、hollow
# ============================================================
forest <- function(stem, rows, fig, xl = c(0.4, 3)) {
  rows <- copy(rows)
  rows[kind == "row", txt := sprintf("%s (%s-%s)%s", fmt2(or), fmt2(lo), fmt2(hi), fifelse(hollow %in% TRUE, " *", ""))]
  rows[kind == "row", txt := mapply(function(t, l, o, s, k) note_num(fig, l, t, s, k, o), txt, label, or, src, skey)]
  rows[, y := rev(seq_len(.N))]
  L <- log(xl); u_left <- 3.15; u_right <- 1.0
  h_mm <- 4.3 * nrow(rows) + 16
  draw(stem, W2, h_mm, function() {
    par(mar = c(3, 0.3, 1.2, 0.3))
    plot(NA, xlim = c(L[1] - u_left, L[2] + u_right), ylim = c(0.5, nrow(rows) + 0.5), axes = FALSE, xlab = "", ylab = "", xaxs = "i")
    tk <- c(0.5, 1, 1.5, 2, 3); tk <- tk[tk >= xl[1] & tk <= xl[2]]
    axis(1, at = log(tk), labels = format(tk))
    mtext("Odds ratio (log scale)", side = 1, line = 1.8, at = mean(L))
    segments(0, 0.5, 0, nrow(rows) + 0.4, lty = 2, col = OI[["grey"]])
    text(L[2] + 0.12, nrow(rows) + 1, "OR (95% CI)", adj = 0, font = 2, xpd = TRUE)
    for (i in seq_len(nrow(rows))) {
      r <- rows[i]
      if (r$kind == "head") { text(L[1] - u_left, r$y, r$label, adj = 0, font = 2); next }
      if (r$kind == "sub") { text(L[1] - u_left + 0.08, r$y, r$label, adj = 0, font = 3); next }
      if (r$kind == "text") { text(L[1] - u_left + 0.16, r$y, r$label, adj = 0, col = INK2); next }
      text(L[1] - u_left + 0.16, r$y, r$label, adj = 0)
      hollow <- isTRUE(r$hollow)
      lo_c <- max(r$lo, xl[1]); hi_c <- min(r$hi, xl[2])
      segments(log(lo_c), r$y, log(hi_c), r$y, col = if (hollow) OI[["grey"]] else INK, lwd = 1.2)
      if (r$hi > xl[2]) arrows(log(hi_c) - 0.05, r$y, log(hi_c), r$y, length = 0.04, col = if (hollow) OI[["grey"]] else INK)
      if (r$lo < xl[1]) arrows(log(lo_c) + 0.05, r$y, log(lo_c), r$y, length = 0.04, col = if (hollow) OI[["grey"]] else INK)
      points(log(r$or), r$y, pch = if (hollow) 22 else 15, cex = 1.1, col = if (hollow) OI[["grey"]] else INK, bg = "white")
      text(L[2] + 0.12, r$y, r$txt, adj = 0, col = INK2)
    }
  })
}
unit_tag <- function(u) fifelse(grepl("IQR", u), sprintf("[per IQR, %s]", gsub("mmHg\\*min", "mmHg·min", trimws(sub("\\(IQR\\)", "", sub("^per ", "", u))))),   # 单位写法与正文一致
                         fifelse(grepl("vs", u), sprintf("[binary, %s]", gsub(">=", GE, u)), "[per 10 min]"))
row_of <- function(dt, lab, src, key = dt$label) data.table(kind = "row", label = lab, or = dt$or, lo = dt$lo, hi = dt$hi,
                                                            hollow = dt$note %in% "balance not achieved", src = src, skey = key)
hd <- function(x, kind = "head") data.table(kind = kind, label = x)

# ============================================================
# Figure 3：只含预设分析
# ============================================================
r3c <- rd("tables/R3_spline_check.csv")
con_lab <- c("10 vs 0" = "10 vs 0 min", "60 vs 0" = "60 vs 0 min")
r3c[, lab := fifelse(contrast %in% names(con_lab), con_lab[contrast], sprintf("IQR, P75 vs P25 (%.0f vs %.0f min)", x1, x0))]
ord_unit <- function(dt) dt[order(fifelse(grepl("IQR", unit), 2, fifelse(grepl("vs", unit), 3, 1)))]
sens <- ord_unit(e5[section == "robust" & !grepl("emergent", label)])
sens_lab <- c("IPW (gbm), >=15 vs <15 min" = "IPW (generalised boosted model)", "MAP<55 minutes" = "Minutes with MAP <55 mmHg",
              "AUC65" = "Area under MAP 65 mmHg (AUC65)", "TWA65" = "Time-weighted average below 65 mmHg (TWA65)",
              "Relative: >=20% below baseline" = paste0("Relative threshold: ", GE, "20% below baseline"),
              "Cancer diagnosis at index visit" = "Cancer diagnosis at the index visit", "Arterial line only" = "Arterial-line monitoring only",
              "Adjusted for vasopressors" = "Additional adjustment for vasopressors", "BMI multiply imputed (m = 20)" = "BMI multiply imputed (20 imputations)")
stopifnot(all(sens$label %in% names(sens_lab)))
outc <- e5[section %in% c("secondary", "exploratory")]
outc_lab <- c("Non-home discharge (reduced model)" = "Secondary: non-home discharge (reduced model)",
              "AKI subset (unadjusted)" = "Exploratory: acute kidney injury subset (unadjusted)")
stopifnot(all(outc$label %in% names(outc_lab)))
lin <- e5[section == "main"]
f3 <- rbind(
  hd("Pre-specified primary analysis (spline model)"),
  data.table(kind = "text", label = sprintf("Overall test P = %s; non-linearity P = %s; see Figure 2", fmtp(p_overall), fmtp(p_nonlin))),
  data.table(kind = "row", label = paste(r3c$lab, "[spline contrast]"), or = r3c$or_rms, lo = r3c$lo_rms, hi = r3c$hi_rms, hollow = FALSE,
             src = "tables/R3_spline_check.csv", skey = r3c$contrast),
  hd("Secondary estimate (model not specified in protocol text)"),
  row_of(lin, "Linear model [per 10 min]", "tables/05_estimates.csv"),
  hd("Pre-specified sensitivity analyses"),
  row_of(sens, paste(sens_lab[sens$label], unit_tag(sens$unit)), "tables/05_estimates.csv"),
  hd("Pre-specified secondary and exploratory outcomes"),
  row_of(outc, paste(outc_lab[outc$label], unit_tag(outc$unit)), "tables/05_estimates.csv"), fill = TRUE)
invisible(note_num("Figure 3", "overall P", fmtp(p_overall), "tables/05_estimates.csv", "overall Wald", p_overall))
invisible(note_num("Figure 3", "non-linearity P", fmtp(p_nonlin), "tables/05_estimates.csv", "non-linearity", p_nonlin))
forest("Figure3_forest", f3, "Figure 3")

# ============================================================
# 补充图 S5：post hoc 分析（OR 尺度；HR、对数住院时间回归、阴性对照不画）
# ============================================================
ph_src <- list(
  "tables/05b_estimates.csv" = c("Entropy balancing, >=15 vs <15 min" = "Entropy balancing|bin",
                                 "Relative: >=20% below baseline (per IQR)" = paste0("Relative threshold, ", GE, "20% below baseline|iqr")),
  "tables/05c_estimates.csv" = c("+ neuraxial anesthesia" = "Adjusted for neuraxial anaesthesia|adj",
                                 "+ preoperative baseline MAP" = "Adjusted for preoperative baseline MAP|adj",
                                 "+ neuraxial + baseline MAP" = "Adjusted for neuraxial anaesthesia and baseline MAP|adj",
                                 "Excluding influential cases (|dfbetas| > 2/sqrt(n))" = "Excluding influential observations|subset",
                                 "Exposure winsorized at P99" = "Exposure winsorised at the 99th percentile|expo"),
  "tables/05d_estimates.csv" = c("Case duration tertile T1" = "Case duration, shortest tertile|dur", "Case duration tertile T2" = "Case duration, middle tertile|dur",
                                 "Case duration tertile T3" = "Case duration, longest tertile|dur", "+ BP source (arterial vs cuff)" = "Adjusted for blood-pressure source|adj"),
  "tables/R4_estimates.csv" = c("化验子集，诊断定义" = "Laboratory subset, diagnosis-based anaemia and CKD|cov",
                                "化验子集，化验定义（post hoc）" = "Laboratory subset, laboratory-defined anaemia and CKD|cov"),
  "tables/R5b_estimates.csv" = c("混合时间点规则" = "Monitor chosen at each time point|expo", "读数延续上限 10 分钟" = paste0("Carry-forward ", LE, "10 min|expo"),
                                 "读数延续上限 5 分钟" = paste0("Carry-forward ", LE, "5 min|expo"), "不填补（每读数最多 1 分钟）" = "No carry-forward (1 min per reading)|expo",
                                 "麻醉开始至结束窗口" = "Anaesthesia start to end as time window|expo", "覆盖率 ≥95%（原暴露）" = paste0("Monitoring coverage ", GE, "95%|subset")),
  "tables/R6_estimates.csv" = c("时长改为 rcs(log 时长, 4)" = "Case duration as spline (4 knots)|dur", "加入手术类型 × log 时长" = "Procedure type x log duration interaction|dur",
                                "分层：结直肠" = "Colorectal resections only|subset", "分层：胰腺" = "Pancreatic resections only|subset",
                                "分层：其他（胃、食管、肝胆）" = "Other resections only|subset"),
  "tables/R7b_estimates.csv" = c("出血子集，不加出血量" = "Blood-loss subset, without blood loss|cov",
                                 "出血子集，+ log(1+出血量，最大值)" = "Blood-loss subset, + log blood loss (maximum)|cov",
                                 "出血子集，+ log(1+出血量，多条记录取和)" = "Blood-loss subset, + log blood loss (sum)|cov",
                                 "排除入院 >24 小时后手术" = "Excluding surgery >24 h after admission|subset"),
  "tables/R8_estimates.csv" = c("(1) 排除肝胆组" = "Excluding hepatobiliary resections|out", "(2) 阈值改为各术式 P90" = "Outcome threshold at the 90th percentile|out",
                                "(5) 排除术后住院 <1 天" = "Excluding postoperative stay <1 day|out"))
ph <- rbindlist(lapply(names(ph_src), function(f) {
  d <- rd(f); map <- ph_src[[f]]
  miss <- setdiff(names(map), d$label); if (length(miss)) stop(f, " 中找不到：", paste(miss, collapse = " | "))
  d <- d[match(names(map), label)]
  data.table(d[, .(label0 = label, unit, or, lo, hi, note)], lab = sub("\\|.*", "", map), theme = sub(".*\\|", "", map), src = f)
}), fill = TRUE)
ph[, unit_grp := fifelse(grepl("IQR", unit), "iqr", fifelse(grepl("vs", unit), "bin", "p10"))]
theme_lab <- c(adj = "Additional adjustment", cov = "Covariate definition and subsets", dur = "Case duration", expo = "Exposure construction",
               out = "Outcome definition", subset = "Restrictions and strata")
s5 <- list(hd("Post hoc analyses [per 10 min]"))
for (th in names(theme_lab)) {
  d <- ph[unit_grp == "p10" & theme == th]; if (!nrow(d)) next
  s5[[length(s5) + 1]] <- hd(theme_lab[[th]], "sub")
  s5[[length(s5) + 1]] <- row_of(d, paste(d$lab, "[per 10 min]"), d$src, d$label0)
}
for (g in c("iqr", "bin")) {
  d <- ph[unit_grp == g]; if (!nrow(d)) next
  s5[[length(s5) + 1]] <- hd(if (g == "iqr") "Post hoc analyses [per IQR]" else "Post hoc analyses [binary]")
  s5[[length(s5) + 1]] <- row_of(d, paste(d$lab, unit_tag(d$unit)), d$src, d$label0)
}
forest("FigureS5_posthoc_forest", rbindlist(s5, fill = TRUE), "Supplementary Figure S5")

# ============================================================
# 规格曲线（Figure 4、补充图 S2、S4）
# ============================================================
det <- fread(file.path(OUT_DIR, "S_spec_details.csv"))
scs <- rd("tables/R9_speccurve_summary.csv")
pre <- scs[family == "all_presd"]; stopifnot(nrow(pre) == 1)
dom <- sign(log(pre$median_or))
dims_all <- list(thr = c(abs55 = "MAP <55", abs60 = "MAP <60", abs65 = "MAP <65", abs70 = "MAP <70", rel20 = "−20% baseline", rel30 = "−30% baseline"),
                 metric = c(minutes = "Minutes", auc = "AUC", twa = "TWA", any5 = paste0("Any ", GE, "5 min")),
                 src = c(all = "All BP sources", invasive = "Arterial only", noninvasive = "Cuff only"),
                 rng = c(loose = "Range 20-200", strict = "Range 40-160"), carry = c(c5 = "Carry 5 min", c15 = "Carry 15 min"),
                 model = c(logit = "Logistic", ipw = "IPW"))
is_primary <- function(s) s$thr == "abs65" & s$metric == "minutes" & s$src == "all" & s$rng == "loose" & s$carry == "c15" & s$model == "logit"
pt_col <- function(s) fifelse(s$balance_failed %in% TRUE, OI[["grey"]], fifelse(s$p < 0.05 & sign(log(s$or)) == dom, OI[["blue"]],
                       fifelse(s$p < 0.05, OI[["verm"]], OI[["grey"]])))
# 一个分面：上 = OR 与 CI，下 = 维度选项。y = c("or", "lo", "hi") 列名
spec_panel <- function(s, ycols, ylab, tag, pch_alt = NULL, leg_fun = NULL) {
  s <- copy(s); s[, `:=`(Y = get(ycols[1]), YL = get(ycols[2]), YH = get(ycols[3]))]
  s <- s[!is.na(Y)][order(Y)]; s[, rank := .I]
  col <- pt_col(s); hollow <- s$balance_failed %in% TRUE
  yl <- c(max(min(s$YL), 0.2), min(max(s$YH), 5))
  if (!is.null(leg_fun)) yl[2] <- yl[2] * (yl[2] / yl[1])^0.55   # 图例上方留白，避免遮住数据
  par(mar = c(0.4, 6.2, 1.4, 0.4))
  plot(s$rank, s$Y, log = "y", ylim = yl, type = "n", xaxt = "n", yaxt = "n", xlab = "", ylab = "", bty = "l", xaxs = "i",
       xlim = c(0.5, nrow(s) + 0.5))
  axis(2, at = log_ticks(yl), labels = format(log_ticks(yl)))
  mtext(ylab, side = 2, line = 2.3, las = 0)
  mtext(tag, side = 3, line = 0.3, adj = 0, font = 2)
  segments(s$rank, pmax(s$YL, yl[1]), s$rank, pmin(s$YH, yl[2]), col = adjustcolor(col, 0.4), lwd = 0.6)
  pch <- ifelse(hollow, 1, 16); if (!is.null(pch_alt)) pch[pch_alt(s) & !hollow] <- 17
  points(s$rank, s$Y, pch = pch, cex = 0.5, col = col)
  abline(h = 1, lty = 2, col = INK2)
  mk <- which(is_primary(s)); if (length(mk)) points(mk, s$Y[mk], pch = 1, cex = 1.8, col = INK, lwd = 1.2)
  if (!is.null(leg_fun)) leg_fun()
  dims <- Map(function(v, d) v[names(v) %in% unique(s[[d]])], dims_all, names(dims_all))
  dims <- dims[sapply(dims, length) > 1]
  labs <- unlist(unname(dims))
  par(mar = c(2.8, 6.2, 0.3, 0.4))
  plot(NA, xlim = c(0.5, nrow(s) + 0.5), ylim = c(0.5, length(labs) + 0.5), yaxt = "n", xaxt = "n", xlab = "", ylab = "", bty = "n", xaxs = "i")
  axis(1, at = pretty(c(1, nrow(s)))); mtext("Specification (ranked by OR)", side = 1, line = 1.7)
  axis(2, at = rev(seq_along(labs)), labels = labs, tick = FALSE, line = -0.6)
  yy <- length(labs) + 1
  for (d in names(dims)) {
    for (k in names(dims[[d]])) { yy <- yy - 1; hit <- s[[d]] == k
      points(s$rank[hit], rep(yy, sum(hit)), pch = 15, cex = 0.3, col = col[hit]) }
    if (yy > 1) abline(h = yy - 0.5, col = "grey85", lwd = 0.5)
  }
  invisible(s)
}
leg <- function(show_bal, alt = FALSE, primary = TRUE) {
  lab <- c(paste0("P <0.05, direction of the median"), "P <0.05, opposite direction", paste0("P ", GE, "0.05"), "Primary exposure definition (linear term)")
  pc <- c(16, 16, 16, 1); cl <- c(OI[["blue"]], OI[["verm"]], OI[["grey"]], INK); ce <- c(0.8, 0.8, 0.8, 1.5)
  if (!primary) { lab <- lab[-4]; pc <- pc[-4]; cl <- cl[-4]; ce <- ce[-4] }   # B 面板没有主暴露定义的规格
  if (alt) { lab <- c(lab, "Per SD (IQR = 0)"); pc <- c(pc, 17); cl <- c(cl, INK2); ce <- c(ce, 0.8) }
  if (show_bal) { lab <- c(lab, paste0("Balance failed (SMD ", GE, " 0.1)")); pc <- c(pc, 1); cl <- c(cl, OI[["grey"]]); ce <- c(ce, 0.8) }
  legend("topleft", lab, pch = pc, col = cl, pt.cex = ce, bty = "o", box.col = NA, bg = adjustcolor("white", 0.85), inset = c(0.01, 0.01), y.intersp = 1.05)
}
P <- function(fig, fam, what, digits_fun = fmtp) {   # 汇总表中的数值，登记后返回显示文字
  r <- scs[family == fam]
  v <- r[[what]]
  shown <- switch(what, median_or = fmt2(v), stouffer_z = sprintf("%.1f", v), n_sig = sprintf("%d", as.integer(v)), k = sprintf("%d", as.integer(v)),
                  sprintf("%.3f", v))
  note_num(fig, paste(fam, what), shown, "tables/R9_speccurve_summary.csv", paste(fam, what), v)
}
inset_line <- function(fig, fam, lead) sprintf("%s: median OR %s (P = %s, MCSE %s); significant %s/%s (P = %s, MCSE %s); combined Z %s (P = %s, MCSE %s)",
  lead, P(fig, fam, "median_or"), P(fig, fam, "p_median"), P(fig, fam, "mcse_p_median"), P(fig, fam, "n_sig"), P(fig, fam, "k"),
  P(fig, fam, "p_nsig"), P(fig, fam, "mcse_p_nsig"), P(fig, fam, "stouffer_z"), P(fig, fam, "p_z"), P(fig, fam, "mcse_p_z"))
cont <- det[family != "binary"]; bin <- det[family == "binary"]
stopifnot(nrow(cont) == 216, nrow(bin) == 360, !anyNA(cont$or_sd))

spec_fig <- function(stem, fig, cont_cols, cont_lab, title_lines, alt = NULL) {
  draw(stem, W2, 175, function() {
    tl <- unlist(lapply(title_lines, function(z) strwrap(z, 115)))
    layout(matrix(c(1, 1, 2, 4, 3, 5), 3, byrow = TRUE), heights = c(0.12 * length(tl), 1.45, 1.45))
    par(cex = 1)   # layout() 会自动缩小 cex，这里恢复，保证文字 ≥8 pt
    par(mar = c(0, 0.5, 0.3, 0.3)); plot.new()
    bold <- rep(seq_along(title_lines), vapply(title_lines, function(z) length(strwrap(z, 115)), 1L)) == 1
    for (i in seq_along(tl)) text(0, 1 - (i - 1) / length(tl), tl[i], adj = c(0, 1), font = if (bold[i]) 2 else 1, xpd = TRUE)
    spec_panel(cont, cont_cols, cont_lab, sprintf("(A) %d specifications with a continuous exposure", nrow(cont)), alt, function() leg(FALSE, !is.null(alt)))
    spec_panel(bin, c("or", "lo", "hi"), "OR, exposed vs unexposed", sprintf("(B) %d specifications with a binary exposure", nrow(bin)), leg_fun = function() leg(TRUE, primary = FALSE))
  })
}
spec_fig("Figure4_spec_curve", "Figure 4", c("or_sd", "lo_sd", "hi_sd"), "OR per SD of exposure",
         c(paste0("Pre-specified summary, all ", P("Figure 4", "all_presd", "k"), " specifications (continuous exposures per SD, binary exposed vs unexposed: the scales differ)"),
           inset_line("Figure 4", "all_presd", "All specifications"),
           paste0("All three P values from the same ", note_num("Figure 4", "n_null", format(pre$n_null, big.mark = ","), "tables/R9_speccurve_summary.csv", "all_presd n_null", pre$n_null),
                  " parametric-bootstrap replicates under the null (seed ", pre$seed, ")")))
spec_fig("FigureS2_spec_curve_grouped", "Supplementary Figure S2", c("or", "lo", "hi"), "OR per IQR of exposure",
         c("Grouped by exposure scale, continuous exposures per IQR (post hoc)",
           inset_line("Supplementary Figure S2", "cont", "(A) Continuous, per IQR"),
           inset_line("Supplementary Figure S2", "bin", "(B) Binary"),
           inset_line("Supplementary Figure S2", "bin_excl_unbalanced", "(B) Binary, excluding balance failed")),
         alt = function(s) startsWith(s$scale, "per SD"))

# 补充图 S4：扩展「线性 vs 样条」，顺序与 S2 的连续分面相同
ext <- rd("tables/R9_extension_spline.csv")
ord <- copy(cont)[order(or)][, rank := .I]
ext <- merge(ext, ord[, .(thr, metric, src, rng, carry, rank)], by = c("thr", "metric", "src", "rng", "carry"))
stopifnot(nrow(ext) == 216)
draw("FigureS4_spline_extension", W2, 85, function() {
  e <- ext[!is.na(or_iqr)]
  col <- ifelse(e$p_overall < 0.05, OI[["blue"]], OI[["grey"]])
  yl <- c(max(min(e$lo), 0.2), min(max(e$hi), 5))
  par(mar = c(3, 3.8, 2.6, 0.5))
  plot(e$rank, e$or_iqr, log = "y", ylim = yl, xlim = c(0.5, 216.5), xaxs = "i", type = "n", yaxt = "n", xlab = "", ylab = "", bty = "l")
  axis(2, at = log_ticks(yl), labels = format(log_ticks(yl)))
  mtext("OR, P75 vs P25 of exposure (spline)", side = 2, line = 2.5, las = 0)
  mtext("Specification (same order as Supplementary Figure S2, panel A)", side = 1, line = 1.8)
  mtext("Extension (post hoc), not part of the 576 original specifications or their null distribution", side = 3, line = 1.3, adj = 0, font = 2)
  mtext(sprintf("Fitted: %s of 216; overall spline P <0.05: %s",
                note_num("Supplementary Figure S4", "fitted", as.character(nrow(e)), "tables/R9_extension_spline.csv", "non-NA or_iqr", nrow(e)),
                note_num("Supplementary Figure S4", "spline P<0.05", as.character(sum(e$p_overall < 0.05)), "tables/R9_extension_spline.csv", "p_overall<0.05",
                         sum(e$p_overall < 0.05))), side = 3, line = 0.3, adj = 0)
  segments(e$rank, pmax(e$lo, yl[1]), e$rank, pmin(e$hi, yl[2]), col = adjustcolor(col, 0.4), lwd = 0.6)
  points(e$rank, e$or_iqr, pch = 16, cex = 0.5, col = col)
  abline(h = 1, lty = 2, col = INK2)
  legend("topleft", c("Overall spline test P <0.05", paste0("P ", GE, "0.05")), pch = 16, col = c(OI[["blue"]], OI[["grey"]]), bty = "n")
})

# ============================================================
# 补充图 S1：校准
# ============================================================
cal <- rd("tables/05c_calibration.csv"); cst <- rd("tables/05c_calibration_stats.csv")
draw("FigureS1_calibration", W1, 92, function() {
  par(mar = c(3, 3.2, 3.3, 0.5), pty = "s")
  lim <- c(0, max(c(cal$predy, cal$corrected, cal$apparent), na.rm = TRUE) * 1.05)
  plot(NA, xlim = lim, ylim = lim, xlab = "", ylab = "", bty = "l")
  mtext("Predicted probability", side = 1, line = 1.8); mtext("Observed probability", side = 2, line = 2.2, las = 0)
  abline(0, 1, lty = 2, col = INK2)
  lines(cal$predy, cal$apparent, col = OI[["grey"]], lwd = 1.5)
  lines(cal$predy, cal$corrected, col = OI[["blue"]], lwd = 2)
  legend("bottomright", inset = c(0.01, 0.01), c("Ideal", "Apparent", paste0("Bootstrap optimism-corrected\n(", note_num("Supplementary Figure S1", "B", as.character(cst$B),
         "tables/05c_calibration_stats.csv", "B", cst$B), " replicates)")), lty = c(2, 1, 1), lwd = c(1, 1.5, 2),
         col = c(INK2, OI[["grey"]], OI[["blue"]]), bty = "n")
  mtext("Calibration of the primary (spline) model", side = 3, line = 2.2, adj = 0, font = 2)
  mtext(sprintf("Mean absolute error (corrected) %s", note_num("Supplementary Figure S1", "MAE", sprintf("%.3f", cst$mae_corrected),
        "tables/05c_calibration_stats.csv", "mae_corrected", cst$mae_corrected)), side = 3, line = 1.2, adj = 0)
  mtext(sprintf("Hosmer-Lemeshow P = %s (apparent predictions)", note_num("Supplementary Figure S1", "HL P", sprintf("%.2f", cst$hl_p),
        "tables/05c_calibration_stats.csv", "hl_p", cst$hl_p)), side = 3, line = 0.2, adj = 0)
})

# ============================================================
# 补充图 S3：DAG（节点与边由 R6_dag.txt 原样解析；作图坐标见下方 lay）
# ============================================================
dtxt <- readLines(file.path(OUT_DIR, "R6_dag.txt"), encoding = "UTF-8", warn = FALSE)
i0 <- grep("^dag \\{", dtxt); i1 <- grep("^\\}", dtxt); i1 <- i1[i1 > i0][1]
g <- dagitty::dagitty(paste(dtxt[i0:i1], collapse = "\n"))
cd <- dagitty::coordinates(g); ed <- as.data.table(dagitty::edges(g))
nd <- data.table(name = names(cd$x), x = cd$x, y = -cd$y)
adj_set <- c("Age", "Sex", "ASA", "Comorb", "ProcType", "Approach", "Duration")
latent <- dagitty::latents(g)
grp <- c(Age = "pre", Sex = "pre", ASA = "pre", Comorb = "pre", ProcType = "pre", Approach = "pre", Severity = "lat", Complexity = "lat",
         Duration = "proxy", IOH = "expo", LOS = "out", Vasopressor = "med", Fluids = "med", Transfusion = "med", BloodLoss = "med")
stopifnot(setequal(names(grp), nd$name))
nlab <- c(Age = "Age", Sex = "Sex", ASA = "ASA status", Comorb = "Comorbidities", ProcType = "Procedure type", Approach = "Surgical approach",
          Severity = "Illness severity\n(unmeasured)", Complexity = "Surgical complexity\n(unmeasured)", Duration = "Case duration",
          IOH = "Hypotension\n(minutes with MAP <65)", LOS = "Prolonged stay", Vasopressor = "Vasopressors", Fluids = "Fluids", Transfusion = "Transfusion",
          BloodLoss = "Blood loss")
gcol <- c(pre = OI[["sky"]], lat = "white", proxy = adjustcolor("#F0E442", 0.45), expo = OI[["verm"]], out = OI[["green"]], med = "grey88")
# 作图坐标：dagitty 中的 pos 坐标会让多条边穿过无关的节点（例如同一列的 Age → ASA 穿过 Sex），
# 这里另设作图坐标；节点与边完全取自 R6_dag.txt，不增删。绘制后检查：任何边不得穿过非端点节点的方框。
lay <- c(Sex = "0.2,8.8", Age = "0.2,7.2", Comorb = "0.2,5.7", ASA = "2.8,6.9", Severity = "2.8,8.7", ProcType = "0.2,3.0",
         Approach = "0.2,1.2", Complexity = "2.8,0.9", Duration = "4.3,-0.3", BloodLoss = "5.9,1.5", IOH = "5.0,4.5",
         Vasopressor = "7.6,6.6", Fluids = "7.6,2.2", Transfusion = "7.6,0.6", LOS = "10,4.5")
stopifnot(setequal(names(lay), nd$name))
nd[, c("x", "y") := tstrsplit(lay[name], ",", type.convert = TRUE)]
draw("FigureS3_dag", W2, 138, function() {
  par(mar = c(6.8, 0.3, 0.3, 0.3))
  plot(NA, xlim = range(nd$x) + c(-0.9, 0.9), ylim = range(nd$y) + c(-0.45, 0.45), axes = FALSE, xlab = "", ylab = "")
  # 方框大小按文字宽高（加边距）
  nd[, `:=`(bw = vapply(nlab[name], function(s) strwidth(s, font = 2), 1) / 2 + strwidth("m") * 0.6,
            bh = vapply(nlab[name], function(s) strheight(s), 1) / 2 + strheight("M") * 0.55)]
  P_ <- function(n) nd[name == n]
  clip_pt <- function(a, b) { dx <- b$x - a$x; dy <- b$y - a$y; t <- min(abs(a$bw / dx), abs(a$bh / dy), na.rm = TRUE); c(a$x + dx * t, a$y + dy * t) }
  # 检查：边是否穿过非端点节点的方框
  hits <- character(0)
  for (k in seq_len(nrow(ed))) {
    a <- P_(ed$v[k]); b <- P_(ed$w[k]); tt <- seq(0, 1, length.out = 400)
    px <- a$x + (b$x - a$x) * tt; py <- a$y + (b$y - a$y) * tt
    for (o in setdiff(nd$name, c(a$name, b$name))) { r <- P_(o)
      if (any(abs(px - r$x) < r$bw & abs(py - r$y) < r$bh)) hits <- c(hits, sprintf("%s->%s 穿过 %s", a$name, b$name, o)) }
  }
  if (length(hits)) stop("DAG 布局：", paste(hits, collapse = "；"))
  for (k in seq_len(nrow(ed))) {
    a <- P_(ed$v[k]); b <- P_(ed$w[k]); s0 <- clip_pt(a, b); s1 <- clip_pt(b, a)
    arrows(s0[1], s0[2], s1[1], s1[2], length = 0.05, col = INK2, lwd = 0.8)
  }
  # DAG 外的边：低血压 ⇢ 手术时长（与 Duration → IOH 平行错开，画成虚线）
  a <- P_("IOH"); b <- P_("Duration"); s0 <- clip_pt(a, b); s1 <- clip_pt(b, a); off <- 0.22
  arrows(s0[1] + off, s0[2], s1[1] + off, s1[2], length = 0.06, col = OI[["verm"]], lwd = 1.2, lty = 2)
  for (k in seq_len(nrow(nd))) {
    n <- nd$name[k]; isadj <- n %in% adj_set
    rect(nd$x[k] - nd$bw[k], nd$y[k] - nd$bh[k], nd$x[k] + nd$bw[k], nd$y[k] + nd$bh[k], col = gcol[[grp[[n]]]],
         border = INK, lwd = if (isadj) 2.2 else 0.8, lty = if (n %in% latent) 2 else 1)
    text(nd$x[k], nd$y[k], nlab[[n]], font = if (isadj) 2 else 1)
  }
  par(xpd = NA)
  legend(x = mean(par("usr")[1:2]), y = par("usr")[3] - 0.25, xjust = 0.5, yjust = 1, ncol = 2,
         c("Preoperative confounder (measured)", "Unmeasured (latent; dashed border)", "Proxy for complexity (adjusted)", "Exposure", "Outcome",
           "Intraoperative treatment / mediator (not adjusted)", "Bold border: primary adjustment set", "Dashed arrow: outside the acyclic graph"),
         pch = c(22, 22, 22, 22, 22, 22, NA, NA), pt.bg = c(gcol[c("pre", "lat", "proxy", "expo", "out", "med")], NA, NA), pt.cex = 1.6,
         lty = c(NA, NA, NA, NA, NA, NA, NA, 2), col = c(rep(INK, 6), INK, OI[["verm"]]), bty = "n")
})

fwrite(rbindlist(NUMS), file.path(TAB, "R15_figure_numbers.csv"))
message("完成：Figure2–4、FigureS1–S5；图中数字登记 ", length(NUMS), " 项（tables/R15_figure_numbers.csv）")
