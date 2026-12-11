# ============================================================
# U25e 第 3 项：V8d（稿件 v5 的 Table 1、Figure 1–4 与 Figure S10.5a 中的数字与结果文件一致）
#   做法同 R/U25b_v8d_check.R（不改），按 v5 的表与图重写：
#   Table 1：(1) 用 R/U25e_table1.R 的同一源码（u25e_t1_src）重算到临时目录，与 manuscript/tables_v5 的 Table1.csv、Table1.md、TableS8_9a_groups.csv 逐字节相同
#            (2) 人数、动脉线、引擎 >15 分钟、结局总数、完整病例数与 v3-real-r1 的结果文件逐格相同（同 U25b 的 T1b–T1h）
#            (3) 宽组 = 细分组之和；细分组各行与 v4 Table 1（manuscript/tables_v4/Table1.csv）逐字相同
#   图：(1) 用 R/U25e_figures.R 的同一源码（u25e_fig_src）重画到临时目录：PNG 像素与 PDF 文字相同；PNG 300 dpi、TIFF 500 dpi、PDF 字体全部嵌入
#       (2) 画出的数值与结果文件逐格相同：Fig 1 最终人数与登记日期、标签中没有 tag 名；Fig 2 = M_<p>_item4.csv 与新的横轴说明；
#           Fig 3（模块 L）= L_<p>_<对比>_adjusted.csv：只画达到报告规则的组，旁注的 n 与事件数、面板下方的未达规则组与 n、重抽失败数；
#           Fig 4（C1）= C1_estimates.csv、C1_spec_exposure.csv 与方案 §4 的 R0 参照表，每行的事件数，且只有一个面板；Figure S10.5a = C1_estimates.csv 的 compat_ratio
#   报告写到 output_safe/U25b_v8d_check_table1.txt、_figures.txt（99_verify 的 V8d 读这两个文件），末尾记录被核对文件的 MD5
#   用法：Rscript R/U25e_v8d_check.R table1 ；Rscript R/U25e_v8d_check.R figures（分两个进程）
# ============================================================
PART <- commandArgs(trailingOnly = TRUE)[1]; stopifnot(PART %in% c("table1", "figures"))
source("config.R")
TMP <- normalizePath(file.path(tempdir(), "U25e_v8d"), winslash = "/", mustWork = FALSE); dir.create(TMP, showWarnings = FALSE, recursive = TRUE)
T1D <- file.path(TMP, "table1"); FD <- file.path(TMP, "figures"); dir.create(T1D, showWarnings = FALSE); dir.create(FD, showWarnings = FALSE)
run_e <- function(src) { e <- new.env(); eval(parse(text = src, encoding = "UTF-8"), envir = e); e }
if (PART == "table1") { U25E_T1_NO_RUN <- TRUE; source("R/U25e_table1.R"); E1 <- run_e(u25e_t1_src(sprintf('"%s"', T1D))) }
if (PART == "figures") { U25E_FIG_NO_RUN <- TRUE; source("R/U25e_figures.R"); E2 <- run_e(u25e_fig_src(sprintf('"%s"', FD))); suppressPackageStartupMessages({ library(ggplot2); library(png); library(pdftools) }) }
RUN1 <- file.path(LOCAL_DIR, "U29_real", "run1"); v8_rd <- function(f) fread(file.path(RUN1, f), encoding = "UTF-8")
V8 <- list(); v8_ck <- function(id, desc, ok, detail = "") V8[[length(V8) + 1]] <<- data.table(id = id, desc = desc, ok = isTRUE(ok), detail = detail)
v8_md5 <- function(f) unname(tools::md5sum(f)); v8_n <- function(v) format(v, big.mark = ",", trim = TRUE)
v8_eq <- function(a, b, tol = 1e-9) length(a) == length(b) && all(abs(a - b) < tol)
P3 <- c("C", "R0", "VDB"); COLS <- c(C = "Confirmation cohort (MOVER)", R0 = "Discovery cohort (MOVER)", VDB = "VitalDB")
MT <- setNames(lapply(P3, function(p) v8_rd(sprintf("M_%s_meta.csv", p))), P3); I1 <- setNames(lapply(P3, function(p) v8_rd(sprintf("M_%s_item1.csv", p))), P3)
est <- v8_rd("C1_estimates.csv"); spx <- v8_rd("C1_spec_exposure.csv"); C_ALL <- "引擎 >15 vs 规格 >15"
NN <- c(C = est[hyp == "CH1"]$n, R0 = MT$R0[[1]], VDB = MT$VDB[[1]])
T1F <- file.path("manuscript", "tables_v5", c("Table1.csv", "Table1.md", "TableS8_9a_groups.csv"))
FIG <- file.path("manuscript", "figures_v5", paste0(rep(c("Figure1", "Figure2", "Figure3", "Figure4", "FigureS10_5a"), each = 3), c(".png", ".pdf", ".tif")))
# ============================================================
if (PART == "table1") {
v8_ck("T1a", "Table 1 与 S8.9 细分组表用同一源码重算，与已提交的 Table1.csv、Table1.md、TableS8_9a_groups.csv 逐字节相同", all(v8_md5(T1F) == v8_md5(file.path(T1D, basename(T1F)))), paste(sprintf("%s %s", basename(T1F), v8_md5(T1F)), collapse = "；"))
T1 <- fread(T1F[1], encoding = "UTF-8"); T1[, Characteristic := trimws(Characteristic)]
cell <- function(lab, p) { r <- T1[Characteristic == lab]; stopifnot(nrow(r) == 1); r[[COLS[[p]]]] }
kp <- function(s) { m <- regmatches(s, regexec("^([0-9,]+) \\(([0-9.]+)\\)$", s))[[1]]; stopifnot(length(m) == 3); c(k = as.numeric(gsub(",", "", m[2])), p = as.numeric(m[3])) }
dsum <- function(p) { d <- v8_rd(sprintf("L_%s_primary_describe.csv", p)); m <- do.call(rbind, strsplit(d[["O1 风险"]], " / ", fixed = TRUE)); c(e = sum(as.integer(m[, 1])), n = sum(as.integer(m[, 2]))) }
x <- sapply(P3, function(p) as.numeric(gsub(",", "", cell("Patients, n", p)))); v8_ck("T1b", "患者数 = C1_estimates CH1 的 n、M_<R0|VDB>_meta 的病例数", v8_eq(x, NN[P3]), paste(sprintf("%s %s", P3, v8_n(x)), collapse = "；"))
x <- sapply(P3, function(p) kp(cell("Arterial line", p))[["k"]]); y <- sapply(P3, function(p) MT[[p]][["动脉线"]]); v8_ck("T1c", "动脉线人数 = M_<p>_meta 的动脉线数", v8_eq(x, y), paste(sprintf("%s %s", P3, v8_n(x)), collapse = "；"))
x <- sapply(P3, function(p) kp(cell("More than 15 minutes with MAP <65 mmHg (engine)", p))[["k"]]); y <- sapply(P3, function(p) I1[[p]][比较 == C_ALL & 子集 == "全部"]$ref_flag)
v8_ck("T1d", "引擎 >15 分钟人数 = M_<p>_item1 中引擎规则的标记数", v8_eq(x, y), paste(sprintf("%s %s", P3, v8_n(x)), collapse = "；"))
oc <- function(h) unlist(est[hyp == h, .(e = events, n = n)]); o1 <- rbind(C = oc("CH1"), R0 = dsum("R0"), VDB = dsum("VDB")); x <- t(sapply(P3, function(p) kp(cell("Prolonged stay or in-hospital death (O1)", p))))
v8_ck("T1e", "O1 总数与百分比 = C1_estimates CH1、L_<R0|VDB>_primary_describe 各组事件之和", v8_eq(x[, "k"], o1[P3, "e"]) && v8_eq(x[, "p"], round(100 * o1[P3, "e"] / o1[P3, "n"], 1), 0.051), paste(sprintf("%s %d / %s", P3, o1[P3, "e"], v8_n(o1[P3, "n"])), collapse = "；"))
o2 <- regmatches(cell("Non-home discharge among survivors (O2)", "C"), regexec("^([0-9,]+) / ([0-9,]+) \\(([0-9.]+)\\)$", cell("Non-home discharge among survivors (O2)", "C")))[[1]]
o34 <- c(O3 = kp(cell("Return to theatre (O3)", "C"))[["k"]], O4 = kp(cell("Composite of death, O2 or O3 (O4)", "C"))[["k"]])
v8_ck("T1f", "确认队列 O2、O3、O4 = C1_estimates 中 CH3a（事件 / n）、CH3b、O4", as.numeric(gsub(",", "", o2[2])) == oc("CH3a")[["e"]] && as.numeric(gsub(",", "", o2[3])) == oc("CH3a")[["n"]] && o34[["O3"]] == oc("CH3b")[["e"]] && o34[["O4"]] == oc("O4")[["e"]],
      sprintf("O2 %s / %s；O3 %d；O4 %d", o2[2], o2[3], o34[["O3"]], o34[["O4"]]))
ncc <- sum(v8_rd("L_VDB_primary_adjusted.csv")$n); fn <- readLines(T1F[2], encoding = "UTF-8", warn = FALSE)
v8_ck("T1g", "脚注：VitalDB 完整病例数 = L_VDB_primary_adjusted 的 n 之和；细分组的脚注引用补充材料 S8", any(grepl(sprintf("%s of %s patients had complete covariates", v8_n(ncc), v8_n(NN[["VDB"]])), fn, fixed = TRUE)) &&
      any(grepl("are given in Supplementary Material S8.", fn, fixed = TRUE)), sprintf("%s of %s", v8_n(ncc), v8_n(NN[["VDB"]])))
pcs <- unlist(lapply(P3, function(p) lapply(seq_len(nrow(T1)), function(i) { s <- T1[[COLS[[p]]]][i]; lab <- T1$Characteristic[i]; if (!grepl("^[0-9,]+ \\([0-9.]+\\)$", s)) return(NULL)
  d <- if (lab == "Prolonged stay or in-hospital death (O1)") o1[p, "n"] else if (lab == "Return to theatre (O3)") oc("CH3b")[["n"]] else if (lab == "Composite of death, O2 or O3 (O4)") oc("O4")[["n"]] else NN[[p]]
  v <- kp(s); abs(v[["p"]] - 100 * v[["k"]] / d) <= 0.05 + 1e-9 })))
v8_ck("T1h", "每个「n (%)」格的百分比与「计数 / 分母」相符（误差 ≤0.05）", all(pcs), sprintf("%d 格；不符 %d 格", length(pcs), sum(!pcs)))
G <- fread(T1F[3], encoding = "UTF-8"); G[, Characteristic := trimws(Characteristic)]; T4 <- fread(file.path("manuscript", "tables_v4", "Table1.csv"), encoding = "UTF-8"); T4[, Characteristic := trimws(Characteristic)]
gi <- which(T4$Characteristic == "Procedure group, confirmation cohort"); ge <- which(T4$Characteristic == "Pancreatic")[2]; if (is.na(ge)) ge <- max(which(T4$Characteristic %in% c("Gastric", "Pancreatic")))
same_rows <- nrow(G) == ge - gi + 1 && identical(as.matrix(G), as.matrix(T4[gi:ge]))
gk <- function(lab, col) { r <- G[Characteristic == lab]; k <- vapply(r[[col]], function(s) if (grepl("^[0-9,]+ ", s)) as.numeric(gsub(",", "", sub(" .*$", "", s))) else NA_real_, 0); k[!is.na(k)] }
sumC <- function(labs) sum(unlist(lapply(labs, gk, col = COLS[["C"]])))
bk <- function(lab, p) kp(cell(lab, p))[["k"]]
okb <- bk("Gastrointestinal", "C") == sumC(c("Colorectal", "Upper gastrointestinal", "Hepatopancreatobiliary")) && bk("Urological", "C") == sumC(c("Cystectomy", "Nephrectomy or nephroureterectomy", "Prostatectomy")) &&
  bk("Hysterectomy", "C") == sumC("Hysterectomy") && bk("Exenteration, cytoreduction or HIPEC", "C") == sumC("Exenteration, cytoreduction or HIPEC") &&
  bk("Gastrointestinal", "R0") == NN[["R0"]] && bk("Gastrointestinal", "VDB") == NN[["VDB"]] && bk("Colorectal (part of gastrointestinal)", "C") == sumC("Colorectal") &&
  bk("Colorectal (part of gastrointestinal)", "R0") == sum(gk("Colorectal", COLS[["R0"]])) && bk("Colorectal (part of gastrointestinal)", "VDB") == sum(gk("Colorectal", COLS[["VDB"]]))
v8_ck("T1i", "宽组 = 细分组之和（确认队列四组；发现队列与 VitalDB 全部为胃肠）；S8.9 细分组各行与 v4 Table 1 的细分组逐字相同", okb && same_rows,
      sprintf("确认队列 %s / %s / %s / %s；细分组 %d 行%s", bk("Gastrointestinal", "C"), bk("Urological", "C"), bk("Hysterectomy", "C"), bk("Exenteration, cytoreduction or HIPEC", "C"), nrow(G), if (same_rows) "与 v4 相同" else "与 v4 不同"))
}
# ============================================================
if (PART == "figures") {
png_dpi <- function(f) { b <- readBin(f, "raw", file.info(f)$size); ph <- grepRaw("pHYs", b); if (!length(ph)) return(NA_real_); round(sum(as.integer(b[(ph + 4):(ph + 7)]) * 256^(3:0)) * 0.0254) }
tif_dpi <- function(f) { b <- readBin(f, "raw", file.info(f)$size); le <- identical(b[1:2], charToRaw("II"))          # 同 R/U25d_figure_format_check.R 的读法（IFD 可能在文件末尾）
  u <- function(p, n) { v <- as.integer(b[p:(p + n - 1)]); if (!le) v <- rev(v); sum(v * 256^(seq_along(v) - 1)) }
  ifd <- u(5, 4) + 1; ne <- u(ifd, 2)
  for (k in seq_len(ne)) { e <- ifd + 2 + 12 * (k - 1); if (u(e, 2) == 282) { p <- u(e + 8, 4) + 1; return(u(p, 4) / u(p + 4, 4)) } }; NA_real_ }
for (nm in c("Figure1", "Figure2", "Figure3", "Figure4", "FigureS10_5a")) { a <- file.path("manuscript", "figures_v5", paste0(nm, ".png")); b <- file.path(FD, paste0(nm, ".png"))
  A <- readPNG(a); B <- readPNG(b); same_px <- identical(A, B); rm(A, B); invisible(gc())
  pa <- sub("png$", "pdf", a); ta <- pdf_text(pa); tb <- pdf_text(sub("png$", "pdf", b)); fo <- pdf_fonts(pa); ti <- sub("png$", "tif", a)
  v8_ck(paste0(nm, "_a"), sprintf("%s 用同一源码重画：PNG 像素相同、PDF 文字相同；PNG 300 dpi、TIFF 500 dpi、PDF 字体全部嵌入", nm), same_px && identical(ta, tb) && png_dpi(a) == 300 && isTRUE(tif_dpi(ti) == 500) && all(fo$embedded),
        sprintf("像素%s；PDF 文字%s；PNG %s dpi；TIFF %s dpi；PDF 字体 %d 个，嵌入 %d 个", if (same_px) "相同" else "不同", if (identical(ta, tb)) "相同" else "不同", png_dpi(a), tif_dpi(ti), nrow(fo), sum(fo$embedded))) }
# Figure 1
BOX <- E2$BOX; last_lab <- BOX[last == TRUE][order(x)]$lab
v8_ck("F1b", "Figure 1 三个队列的最终人数 = M_R0_meta、C1_estimates CH1 的 n、M_VDB_meta", grepl(sprintf("Discovery cohort\n%s patients", v8_n(NN[["R0"]])), last_lab[1], fixed = TRUE) &&
      grepl(sprintf("Confirmation cohort\n%s patients", v8_n(NN[["C"]])), last_lab[2], fixed = TRUE) && grepl(sprintf("\n%s cases", v8_n(NN[["VDB"]])), last_lab[3], fixed = TRUE), sprintf("%s / %s / %s", v8_n(NN[["R0"]]), v8_n(NN[["C"]]), v8_n(NN[["VDB"]])))
ms <- paste(readLines(file.path("manuscript", "manuscript_v5.md"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
od <- Sys.getlocale("LC_TIME"); invisible(Sys.setlocale("LC_TIME", "C"))
b1 <- ggplot_build(E2$p1a); pt <- b1$data[[which(vapply(E2$p1a$layers, function(l) inherits(l$geom, "GeomLabel"), TRUE))]]; TLd <- as.Date(pt$x, origin = "1970-01-01"); TLl <- pt$label
dtxt <- function(d) paste(as.integer(format(d, "%d")), format(d, "%B %Y"))
want <- c("Plan v1.1 registered" = "osf.io/4dp58, %s", "Plan v2.0 registered" = "osf.io/dujma, %s", "Protocol v3.0 registered" = "(version 3.0) was registered on %s")
okd <- vapply(names(want), function(w) { i <- grep(w, TLl, fixed = TRUE); length(i) == 1 && grepl(sprintf(want[[w]], dtxt(TLd[i])), ms, fixed = TRUE) }, TRUE)
v8_ck("F1c", "Figure 1 时间线中三次 OSF 登记的日期与正文相同；标签中没有 tag 名（tag 列表在补充材料 S2.2）", all(okd) && !any(grepl("tag ", TLl, fixed = TRUE)) && length(TLd) == nrow(E2$TL),
      paste(sprintf("%s %s", names(want), vapply(names(want), function(w) dtxt(TLd[grep(w, TLl, fixed = TRUE)]), "")), collapse = "；"))
invisible(Sys.setlocale("LC_TIME", od))
# Figure 2
lab8 <- function(k) { p <- strsplit(sub("^f_", "", k), "_")[[1]]; sprintf("%s; %s min; %s", c(eng = "Invasive preferred", spec = "Higher value")[[p[1]]], p[2], c(full = "recorded readings", `0` = "5-min medians")[[p[3]]]) }
b2 <- ggplot_build(E2$p2); ly <- vapply(E2$p2$layers, function(l) class(l$geom)[1], ""); LYo <- b2$layout$layout; yl <- b2$layout$panel_scales_y[[1]]$get_limits()
PT <- as.data.table(b2$data[[which(ly == "GeomPoint")]])[, .(PANEL, y, x)]; LR <- as.data.table(b2$data[[which(ly == "GeomLinerange")]])[, .(PANEL, y, xmin, xmax)]
G2 <- merge(PT, LR, by = c("PANEL", "y")); G2[, `:=`(facet = as.character(LYo$cohort[match(PANEL, LYo$PANEL)]), combo = yl[y])]
COH <- c(C = "Confirmation cohort (MOVER)", R0 = "Discovery cohort (MOVER)", VDB = "VitalDB")
X2 <- rbindlist(lapply(P3, function(p) { d <- v8_rd(sprintf("M_%s_item4.csv", p))[grepl("^f_", 规则) & 子集 == "动脉线" & 边界 == ">15"]
  d[, .(p = p, facet = sprintf("%s\narterial-line cases, n = %s", COH[[p]], v8_n(n)), combo = vapply(规则, lab8, ""), lo = 100 * 标记比例下限, hi = 100 * 标记比例上限, n)] }))
J2 <- merge(X2, G2, by = c("facet", "combo"), all = TRUE)
v8_ck("F2b", "Figure 2 每个点与区间 = M_<p>_item4.csv 动脉线、>15 分钟的下限与上限（3 × 8）；分面中的 n 相同；横轴说明为「possible range under the rules in use」",
      nrow(J2) == 24 && !anyNA(J2$x) && !anyNA(J2$lo) && v8_eq(J2$x, J2$lo) && v8_eq(J2$xmin, J2$lo) && v8_eq(J2$xmax, J2$hi) && grepl("bar: possible range under the rules in use", E2$p2$labels$x, fixed = TRUE),
      sprintf("%d 个点；最大差 %.2g", nrow(G2), max(abs(c(J2$x - J2$lo, J2$xmax - J2$hi)), na.rm = TRUE)))
# Figure 3（模块 L）
GEN <- c(一致未标记 = "Concordant not flagged", 一致标记 = "Concordant flagged", 只在参照规则下标记 = "Flagged only under the reference rule", 只在比较规则下标记 = "Flagged only under the comparison rule")
CT <- c(primary = "Primary contrast: engine vs specification (all patients)", secondary = "Secondary contrast: full resolution vs five-minute medians (arterial-line cases)"); PS <- c(C = "pre-specified", R0 = "post hoc", VDB = "post hoc")
X4 <- rbindlist(lapply(P3, function(p) rbindlist(lapply(names(CT), function(k) v8_rd(sprintf("L_%s_%s_adjusted.csv", p, k))[, .(cohort = sprintf("%s (%s)", COH[[p]], PS[[p]]), contrast = CT[[k]], grp = GEN[组], n, ev = 事件,
  risk = 100 * 标准化风险, lo = 100 * lo, hi = 100 * hi, rep = 报告 == "报告", failed = bootstrap_failed)]))))
ok3 <- logical(); det3 <- character()
for (i in seq_len(nrow(E2$PAN))) { pl <- E2$P4[[i]]; co <- as.character(E2$PAN$cohort[i]); ct <- as.character(E2$PAN$contrast[i]); X <- X4[cohort == co & contrast == ct]
  bb <- ggplot_build(pl); ly <- vapply(pl$layers, function(l) class(l$geom)[1], ""); yl <- bb$layout$panel_scales_y[[1]]$get_limits()
  P <- as.data.table(bb$data[[which(ly == "GeomPoint")]])[, .(y, x)]; L <- as.data.table(bb$data[[which(ly == "GeomLinerange")]])[, .(y, xmin, xmax)]; Tt <- as.data.table(bb$data[[which(ly == "GeomText")]])[, .(y, label)]
  J <- merge(merge(P, L, by = "y"), Tt, by = "y")[, grp := yl[y]]; J <- merge(J, X[rep == TRUE], by = "grp", all = TRUE)
  cap <- pl$labels$caption; fl <- unique(X$failed); nr <- X[rep == FALSE]
  ok <- nrow(J) == nrow(X[rep == TRUE]) && length(yl) == nrow(X[rep == TRUE]) && !anyNA(J$x) && !anyNA(J$risk) && v8_eq(J$x, J$risk, 1e-12) && v8_eq(J$xmin, J$lo, 1e-12) && v8_eq(J$xmax, J$hi, 1e-12) &&
    all(J$label == sprintf("n = %s; %s events", v8_n(J$n), v8_n(J$ev))) && length(fl) == 1 && grepl(sprintf("Failed resamples: %s of 2,000.", v8_n(fl)), gsub("\n", " ", cap), fixed = TRUE) &&
    all(vapply(seq_len(nrow(nr)), function(k) grepl(sprintf("%s, n = %s", as.character(nr$grp[k]), v8_n(nr$n[k])), gsub("\n", " ", cap), fixed = TRUE), TRUE)) &&
    grepl(co, pl$labels$title, fixed = TRUE)
  ok3 <- c(ok3, ok); det3 <- c(det3, sprintf("%s｜%s：%d 组已估计、%d 组未达规则、失败 %s", sub(" \\(.*$", "", co), sub(":.*$", "", ct), nrow(X[rep == TRUE]), nrow(nr), v8_n(fl))) }
v8_ck("F3b", "Figure 3（模块 L）6 个面板：只画达到报告规则的组（没有空行）；点与区间 = L_<p>_<对比>_adjusted.csv（×100）；旁注的 n 与事件数、面板下方未达规则组的 n 与重抽失败数与文件相同",
      length(ok3) == 6 && all(ok3), paste(det3, collapse = "；"))
# Figure 4（C1）
pr <- readLines("protocol/OSF_protocol_v3.0_registration.md", encoding = "UTF-8", warn = FALSE); i0 <- which(startsWith(pr, "**R0 reference values**")); prr <- pr[(i0 + 1):(i0 + 12)]
b3 <- ggplot_build(E2$p3); ly <- vapply(E2$p3$layers, function(l) class(l$geom)[1], ""); rl <- levels(E2$F3$row)
hk_of <- function(lab) { l1 <- sub("\n.*$", "", lab); if (startsWith(l1, "CH1 with specification")) "CH1spec" else if (startsWith(l1, "Composite")) "O4" else sub(":.*$", "", l1) }
CO3 <- c("#0072B2" = "conf", "#999999" = "r0")
P3d <- as.data.table(b3$data[[which(ly == "GeomPoint")]])[, .(PANEL, y, x = 10^x, colour)]; L3d <- as.data.table(b3$data[[which(ly == "GeomLinerange")]])[, .(PANEL, y, lo = 10^xmin, hi = 10^xmax, colour)]
G3 <- merge(P3d, L3d, by = c("PANEL", "y", "colour")); G3[, `:=`(hk = vapply(rl[round(y)], hk_of, ""), series = CO3[toupper(colour)])]
row_est <- function(h) if (h == "CH1spec") spx[hyp == "CH1"] else est[hyp == h]
X3 <- rbindlist(lapply(c("CH1", "CH2", "CH3a", "CH3b", "O4", "CH1spec"), function(h) row_est(h)[, .(hk = h, or, lo, hi)]))
J3 <- merge(X3, G3[series == "conf"], by = "hk", all = TRUE, suffixes = c("", ".g"))
evl <- vapply(c("CH1", "CH2", "CH3a", "CH3b", "O4", "CH1spec"), function(h) { l <- rl[vapply(rl, hk_of, "") == h]; length(l) == 1 && grepl(sprintf("; %s events]", v8_n(est[hyp == if (h == "CH1spec") "CH1" else h]$events)), l, fixed = TRUE) }, TRUE)
v8_ck("F4b", "Figure 4（C1）确认队列的 OR 与 95% CI = C1_estimates（CH1、CH2、CH3a、CH3b、O4）与 C1_spec_exposure（CH1）；每行的事件数 = C1_estimates 的 events；只有一个面板（相容性比值已移到 Figure S10.5a）",
      nrow(J3) == 6 && !anyNA(J3$x) && v8_eq(J3$x, J3$or, 1e-12) && v8_eq(J3$lo.g, J3$lo, 1e-12) && v8_eq(J3$hi.g, J3$hi, 1e-12) && all(evl) && length(unique(G3$PANEL)) == 1 && all(G3$series %in% c("conf", "r0")),
      sprintf("%d 个点；事件数 %d / 6 行相符", nrow(J3), sum(evl)))
R3 <- G3[series == "r0"]; r3ok <- vapply(seq_len(nrow(R3)), function(i) { h <- R3$hk[i]; set <- est[hyp == h]$set
  r <- prr[startsWith(prr, sprintf("| %s (", h)) & grepl(sprintf("| %s |", set), prr, fixed = TRUE)]; length(r) == 1 && grepl(sprintf("%.2f (%.2f–%.2f)", R3$x[i], R3$lo[i], R3$hi[i]), r, fixed = TRUE) }, TRUE)
v8_ck("F4c", "Figure 4 发现队列参照值 = 方案 §4「R0 reference values」表中与确认队列所用调整集相同的一行", nrow(R3) == 5 && all(r3ok), sprintf("%d 个点；对上 %d 个", nrow(R3), sum(r3ok)))
bS <- ggplot_build(E2$pS); ly <- vapply(E2$pS$layers, function(l) class(l$geom)[1], ""); ylS <- bS$layout$panel_scales_y[[1]]$get_limits()
PS_ <- merge(as.data.table(bS$data[[which(ly == "GeomPoint")]])[, .(y, x = 10^x)], as.data.table(bS$data[[which(ly == "GeomLinerange")]])[, .(y, lo = 10^xmin, hi = 10^xmax)], by = "y")
PS_[, hk := vapply(ylS[y], hk_of, "")]; XS <- est[!is.na(compat_ratio), .(hk = hyp, cr = compat_ratio, cl = compat_lo, ch = compat_hi)]; JS <- merge(XS, PS_, by = "hk", all = TRUE)
v8_ck("FS10b", "Figure S10.5a 的点与区间 = C1_estimates 的 compat_ratio、compat_lo、compat_hi（CH1、CH2、CH3a、CH3b、O4）", nrow(JS) == 5 && !anyNA(JS$x) && v8_eq(JS$x, JS$cr, 1e-12) && v8_eq(JS$lo, JS$cl, 1e-12) && v8_eq(JS$hi, JS$ch, 1e-12),
      sprintf("%d 个点", nrow(JS)))
}
# ============================================================
R <- rbindlist(V8); MD <- if (PART == "table1") T1F else FIG
writeLines(c(sprintf("V8d %s 的数字核对（%s；U25e，稿件 v5：R/U25e_v8d_check.R）", c(table1 = "Table 1 与 S8.9 细分组表", figures = "Figure 1–4 与 Figure S10.5a")[[PART]], format(Sys.time(), "%Y-%m-%d %H:%M")), "",
             sprintf("[%s] %s  %s —— %s", ifelse(R$ok, "PASS", "FAIL"), R$id, R$desc, R$detail), "", sprintf("合计：%d 项；PASS %d；FAIL %d", nrow(R), sum(R$ok), sum(!R$ok)), "",
             sprintf("结论：%s", if (all(R$ok)) "PASS" else "FAIL"), "", "被核对文件：", sprintf("MD5 %s %s", v8_md5(MD), MD)), file.path(OUT_DIR, sprintf("U25b_v8d_check_%s.txt", PART)), useBytes = TRUE)
message(sprintf("V8d %s: %d checks, %d FAIL", PART, nrow(R), sum(!R$ok)))
