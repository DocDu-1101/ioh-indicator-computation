# ============================================================
# 阶段 15：图的核对（只读结果文件与图文件，不读患者数据）
#  A. 06_figures.R 登记的每个图中数字（tables/R15_figure_numbers.csv）：回到来源文件独立取值、按同一格式重排，与图中字符串逐一比较
#  B. 图注与正文中的数字：与结果文件比较（节点、P95、P 值、模拟次数、规格曲线汇总、扩展规格计数）
#  C. 图文件：每张图都有 PDF 与 PNG；PNG 宽度对应 85 / 174 mm、分辨率 600 dpi
#  D. 字号：作图代码 pointsize 8；文字不使用 cex < 1；每个 layout() 之后恢复 cex = 1
# 输出：output_safe/R15_figure_check.txt；任何一项不通过时以非零状态退出
# ============================================================
source("config.R")
TAB <- file.path(OUT_DIR, "tables"); FIG <- file.path(OUT_DIR, "figures")
rep_ <- open_report(file.path(OUT_DIR, "R15_figure_check.txt")); w <- rep_$w
w("图的核对（阶段 15）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
RES <- list()
ok <- function(id, desc, pass, detail = "") { RES[[length(RES) + 1]] <<- data.table(id = id, desc = desc, pass = isTRUE(pass), detail = detail)
  w(sprintf("[%s] %s  %s%s", if (isTRUE(pass)) "PASS" else "FAIL", id, desc, if (nzchar(detail)) paste0(" —— ", detail) else "")) }
f2 <- function(x) sprintf("%.2f", x); fp <- function(p) if (p < 0.001) "<0.001" else sprintf("%.3f", p)

# ---------- A. 图中数字 ----------
w("\n## A. 图中数字与来源文件")
nums <- fread(file.path(TAB, "R15_figure_numbers.csv"), colClasses = "character")
rd <- function(f) fread(file.path(OUT_DIR, f))
cache <- list(); src <- function(f) { if (is.null(cache[[f]])) cache[[f]] <<- if (grepl("\\.txt$", f)) readLines(file.path(OUT_DIR, f), encoding = "UTF-8", warn = FALSE) else rd(f); cache[[f]] }
expect <- function(r) {
  s <- src(r$source); k <- r$src_key
  if (r$source == "R3_spline_check.txt") { i <- as.integer(sub("节点 ", "", k)); v <- as.numeric(sub(".*节点 [0-9]：([0-9.]+) 分钟.*", "\\1", grep("节点 [0-9]：[0-9.]+ 分钟", s, value = TRUE)))[i]; return(sprintf("%.0f", v)) }
  if (r$source == "tables/05_estimates.csv" && k %in% c("overall Wald", "non-linearity")) return(fp(s[grepl(k, label)]$p))
  if (r$source == "tables/R3_spline_check.csv") { x <- s[contrast == k]; return(sprintf("%s (%s-%s)", f2(x$or_rms), f2(x$lo_rms), f2(x$hi_rms))) }
  if (r$source == "tables/R9_speccurve_summary.csv") {
    fam <- sub(" .*", "", k); what <- sub("^[^ ]+ ", "", k); v <- s[family == fam][[what]]
    return(switch(what, median_or = f2(v), stouffer_z = sprintf("%.1f", v), n_sig = , k = sprintf("%d", as.integer(v)), n_null = format(v, big.mark = ","), sprintf("%.3f", v))) }
  if (r$source == "tables/R15_exposure_bins.csv") {
    if (k == "p95") return(sprintf("%.0f", s$p95[1]))
    if (k == "p95-Inf") return(as.character(s[!is.finite(hi)]$n))
    return(expect_bins(k, s)) }
  if (r$source == "tables/05c_calibration_stats.csv") { v <- s[[k]]; return(switch(k, B = as.character(v), mae_corrected = sprintf("%.3f", v), hl_p = sprintf("%.2f", v))) }
  if (r$source == "tables/R9_extension_spline.csv") return(as.character(if (k == "non-NA or_iqr") sum(!is.na(s$or_iqr)) else sum(s$p_overall < 0.05, na.rm = TRUE)))
  # 森林图的行：按原始标签取 OR (95% CI)
  x <- s[label == k]; if (nrow(x) != 1) return(NA_character_)
  sprintf("%s (%s-%s)%s", f2(x$or), f2(x$lo), f2(x$hi), if ("note" %in% names(x) && isTRUE(x$note == "balance not achieved")) " *" else "")
}
# 分箱表里列名与局部变量同名，单独处理
expect_bins <- function(k, s) { lo0 <- as.numeric(sub("-.*", "", k)); hi0 <- as.numeric(sub(".*-", "", k)); as.character(s[s$lo == lo0 & s$hi == hi0, ]$n) }
nums[, expected := vapply(seq_len(.N), function(i) {
  r <- nums[i]
  if (r$source == "tables/R15_exposure_bins.csv" && !r$src_key %in% c("p95", "p95-Inf")) return(expect_bins(r$src_key, src(r$source)))
  out <- expect(r); if (length(out) != 1) NA_character_ else out }, character(1))]
nums[, match := !is.na(expected) & expected == shown]
for (fg in unique(nums$figure)) { d <- nums[figure == fg]
  ok(paste0("A.", fg), sprintf("%s：图中数字与来源一致", fg), all(d$match), sprintf("%d / %d", sum(d$match), nrow(d))) }
if (any(!nums$match)) w(table_text(nums[match == FALSE, .(figure, item, shown, expected, source)]))
fwrite(nums, file.path(TAB, "R15_figure_check_numbers.csv"))

# ---------- B. 图注与正文 ----------
w("\n## B. 图注与正文中的数字")
ms <- readLines("manuscript/manuscript.md", encoding = "UTF-8", warn = FALSE)
sp <- readLines("manuscript/supplement.md", encoding = "UTF-8", warn = FALSE)
cap <- function(txt, k) { x <- grep(paste0("^\\*\\*", k, "\\.\\*\\*"), txt, value = TRUE); if (length(x) != 1) "" else x }
r3 <- readLines(file.path(OUT_DIR, "R3_spline_check.txt"), encoding = "UTF-8", warn = FALSE)
knots <- sprintf("%.0f", as.numeric(sub(".*节点 [0-9]：([0-9.]+) 分钟.*", "\\1", grep("节点 [0-9]：[0-9.]+ 分钟", r3, value = TRUE))))
bins <- rd("tables/R15_exposure_bins.csv"); e5 <- rd("tables/05_estimates.csv")
c2 <- cap(ms, "Figure 2")
ok("B.fig2.knots", "Figure 2 图注的节点与 R3 一致", grepl(sprintf("at %s, %s, and %s minutes", knots[1], knots[2], knots[3]), c2, fixed = TRUE), paste(knots, collapse = ", "))
fb <- bins[is.finite(hi)]; lastb <- fb[.N]
ok("B.fig2.bins", "Figure 2 图注的 0 分钟人数与最后一箱范围与分箱表一致",
   grepl(sprintf("surgeries with 0 minutes (n = %d)", bins[hi == 0]$n), c2, fixed = TRUE) && grepl(sprintf("the last bar spans %s–%s minutes", lastb$lo, lastb$hi), c2, fixed = TRUE),
   sprintf("0 分钟 %d；最后一箱 %s–%s", bins[hi == 0]$n, lastb$lo, lastb$hi))
ok("B.fig2.p95", "Figure 2 图注的 P95 与分箱表一致", grepl(sprintf("(%s minutes)", bins$p95[1]), c2, fixed = TRUE), as.character(bins$p95[1]))
ok("B.fig2.p", "Figure 2 图注的整体与非线性 P", grepl(sprintf("Overall test P = %s", fp(e5[grepl("overall Wald", label)]$p)), c2, fixed = TRUE) &&
     grepl(sprintf("non-linearity P = %s", fp(e5[grepl("non-linearity", label)]$p)), c2, fixed = TRUE))
scs <- rd("tables/R9_speccurve_summary.csv"); pre <- scs[family == "all_presd"]
c4 <- cap(ms, "Figure 4")
ok("B.fig4.B", "Figure 4 图注的模拟次数与汇总表一致", grepl(format(pre$n_null, big.mark = ","), c4, fixed = TRUE) && grepl("same", c4), format(pre$n_null, big.mark = ","))
ok("B.fig4.k", "Figure 4 图注的规格数（576 / 216 / 360）", all(vapply(c("576", "216", "360"), grepl, TRUE, x = c4, fixed = TRUE)) &&
     pre$k == 576 && scs[family == "cont"]$k == 216 && scs[family == "bin"]$k == 360)
txt <- paste(ms, collapse = " ")
ok("B.text.presd", "正文中的预设汇总（中位 OR、三个 P、显著个数、合并 Z）与 all_presd 一致",
   grepl(sprintf("median OR was %s and was not distinguishable from the null distribution (P = %s", f2(pre$median_or), sprintf("%.3f", pre$p_median)), txt, fixed = TRUE) &&
   grepl(sprintf("%d specifications (%.0f%%) were statistically significant in the direction of the median (P = %s)", as.integer(pre$n_sig), pre$pct_sig, sprintf("%.3f", pre$p_nsig)), txt, fixed = TRUE) &&
   grepl(sprintf("combined Z was %.1f (P = %s)", pre$stouffer_z, sprintf("%.3f", pre$p_z)), txt, fixed = TRUE))
ok("B.abs.presd", "摘要中的预设汇总与 all_presd 一致",
   grepl(sprintf("(%s, P = %s)", f2(pre$median_or), sprintf("%.3f", pre$p_median)), ms[grep("^\\*\\*Results:\\*\\*", ms)], fixed = TRUE))
cst <- rd("tables/05c_calibration_stats.csv")
s1 <- cap(sp, "Supplementary Figure S1")
ok("B.s1", "补充图 S1 图注写明乐观校正的重复次数与 HL 基于表观预测", grepl(sprintf("(%d replicates)", cst$B), s1, fixed = TRUE) && grepl("apparent predictions", s1, fixed = TRUE))
ext <- rd("tables/R9_extension_spline.csv")
ok("B.s4", "正文中扩展规格的样条显著个数与表一致", grepl(sprintf("in %d (%.0f%%)", sum(ext$p_overall < 0.05, na.rm = TRUE), 100 * mean(ext$p_overall < 0.05, na.rm = TRUE)), txt, fixed = TRUE),
   as.character(sum(ext$p_overall < 0.05, na.rm = TRUE)))
c3 <- cap(ms, "Figure 3")
ok("B.fig3", "Figure 3 图注含急诊说明原文与 S5 指向", grepl("uninformative because emergency surgery could not be identified in MOVER", c3, fixed = TRUE) &&
     grepl("Supplementary Figure S5", c3, fixed = TRUE))
ok("B.fig4.circle", "Figure 4 图注空心圆说明", grepl("the specification matching the primary exposure definition (linear term)", c4, fixed = TRUE))
ok("B.captions", "补充材料含 S1–S5 全部图注", all(vapply(paste0("Supplementary Figure S", 1:5), function(k) nzchar(cap(sp, k)), TRUE)))

# ---------- C. 图文件 ----------
w("\n## C. 图文件（PDF + 600 dpi PNG，宽度 85 / 174 mm）")
png_info <- function(f) { con <- file(f, "rb"); on.exit(close(con)); b <- readBin(con, "raw", 4096)
  be <- function(x) sum(as.numeric(x) * 256^(3:0))
  wpx <- be(b[17:20]); hpx <- be(b[21:24])
  ph <- grepRaw("pHYs", b); dpm <- if (length(ph)) be(b[(ph + 4):(ph + 7)]) else NA
  c(w = wpx, h = hpx, dpi = round(dpm * 0.0254)) }
figs <- data.table(stem = c("Figure1_flow", "Figure2_dose_response", "Figure3_forest", "Figure4_spec_curve", "FigureS1_calibration", "FigureS2_spec_curve_grouped",
                            "FigureS3_dag", "FigureS4_spline_extension", "FigureS5_posthoc_forest"),
                   dir = c("manuscript/figures", rep(FIG, 8)), w_mm = c(174, 85, 174, 174, 85, 174, 174, 174, 174))
for (i in seq_len(nrow(figs))) {
  p <- file.path(figs$dir[i], paste0(figs$stem[i], c(".pdf", ".png")))
  if (!all(file.exists(p))) { ok(paste0("C.", figs$stem[i]), "PDF 与 PNG 都存在", FALSE, "缺少文件"); next }
  inf <- png_info(p[2]); wexp <- round(figs$w_mm[i] / 25.4 * 600)
  ok(paste0("C.", figs$stem[i]), sprintf("PDF + PNG；PNG 宽 %d mm、600 dpi", figs$w_mm[i]), abs(inf[["w"]] - wexp) <= 1 && inf[["dpi"]] == 600,
     sprintf("%d×%d px，%s dpi（期望宽 %d px）", inf[["w"]], inf[["h"]], inf[["dpi"]], wexp))
}

# ---------- D. 字号 ----------
w("\n## D. 字号（≥8 pt）")
code6 <- readLines("06_figures.R", encoding = "UTF-8", warn = FALSE)
code7 <- readLines("07_manuscript_tables.R", encoding = "UTF-8", warn = FALSE)
f1 <- code7[grep("^fig1 <- function", code7):grep("^if \\(MAKE_FIGURES\\) for \\(ext", code7)]
textcalls <- function(x) x[grepl("(^|[^.a-z_])(text|mtext|legend|axis|title)\\(", x)]
small <- function(x) grepl("(^|[^.a-z])cex(\\.axis|\\.lab|\\.main)? *= *0\\.", textcalls(x))
ok("D.ps", "作图设备 pointsize 8，par(ps = 8, cex = 1)", sum(grepl("pointsize = 8", code6)) >= 2 && any(grepl("ps = 8, cex = 1", code6)) &&
     sum(grepl("pointsize = 8", f1)) >= 2 && any(grepl("ps = 8, cex = 1", f1)))
ok("D.cex", "文字调用（text / mtext / legend / axis）不使用 cex < 1", !any(small(code6)) && !any(small(f1)))
lay <- grep("^\\s*layout\\(", code6)
ok("D.layout", "每个 layout() 之后立即恢复 cex = 1", length(lay) > 0 && all(grepl("par\\(cex = 1\\)", code6[lay + 1])), sprintf("%d 处", length(lay)))

R <- rbindlist(RES)
w(sprintf("\n合计：%d 项；PASS %d；FAIL %d", nrow(R), sum(R$pass), sum(!R$pass)))
w("结论：", if (all(R$pass)) "PASS" else "FAIL")
rep_$close()
if (!all(R$pass)) quit(save = "no", status = 1)
