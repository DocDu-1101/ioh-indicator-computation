# ============================================================
# U25b V8d：Table 1 与 Figure 1–4 中的数字与结果文件一致 → output_safe/U25b_v8d_check_table1.txt、output_safe/U25b_v8d_check_figures.txt
#   用法：Rscript R/U25b_v8d_check.R table1 ；Rscript R/U25b_v8d_check.R figures（分两个进程运行：一个进程同时载入 Table 1 与图所需的包时，本机反复出现载包的环境错误）
#   Table 1：(1) 用 R/U25b_table1.R 原样重算（只把输出目录改为临时目录），与 manuscript/tables_v4/Table1.csv、Table1.md 逐字节相同
#            (2) 各队列人数、动脉线、引擎 >15 分钟、结局总数、完整病例数与 v3-real-r1 的其他结果文件（C1_estimates、M_<p>_meta、M_<p>_item1、
#                L_<p>_primary_describe / adjusted）逐格相同；百分比与「计数 / 分母」相符
#            (3) 舍入：百分比与中位数按四舍五入（.5 进位）重算，列出与表中写法不同的格（只记录，不改表）
#   Figure 1–4：(1) 用 R/U25b_figures.R 原样重画（只把输出目录改为临时目录）：PNG 像素与已提交的相同，PDF 中的文字与已提交的相同，PNG 为 300 dpi
#               (2) 图中画出的数值（ggplot_build 的坐标与文字）与结果文件逐格相同：Figure 2 = M_<p>_item4.csv；Figure 3 = C1_estimates.csv、
#                   C1_spec_exposure.csv 与方案 §4 的 R0 参照表；Figure 4 = L_<p>_<对比>_adjusted.csv（含未估计组的 n 与重抽失败数）；
#                   Figure 1 = 三个队列的最终人数（M_<p>_meta、C1_estimates）与正文所写的 OSF 登记日期
#   报告末尾记录被核对文件的 MD5，供 99_verify 的 V8d 确认核对的是当前版本
#   不打印任何行级数据（Table 1 的重算由原脚本完成；这里只比较汇总表、计数与分位数）
# ============================================================
source("config.R")
TMP <- normalizePath(file.path(tempdir(), "U25b_v8d"), winslash = "/", mustWork = FALSE); dir.create(TMP, showWarnings = FALSE, recursive = TRUE)
run_sub <- function(script, from, to) { src <- readLines(script, encoding = "UTF-8", warn = FALSE); i <- grep(from, src, fixed = TRUE); stopifnot(length(i) == 1)
  src[i] <- sub(from, to, src[i], fixed = TRUE); e <- new.env(); eval(parse(text = src, encoding = "UTF-8"), envir = e); e }
T1D <- file.path(TMP, "table1"); FD <- file.path(TMP, "figures"); dir.create(T1D, showWarnings = FALSE); dir.create(FD, showWarnings = FALSE)
PART <- commandArgs(trailingOnly = TRUE)[1]; stopifnot(PART %in% c("table1", "figures"))
if (PART == "table1") E1 <- run_sub("R/U25b_table1.R", 'od <- file.path("manuscript", "tables_v4")', sprintf('od <- "%s"', T1D))
if (PART == "figures") { E2 <- run_sub("R/U25b_figures.R", 'OD <- file.path("manuscript", "figures_v4")', sprintf('OD <- "%s"', FD))
  suppressPackageStartupMessages({ library(ggplot2); library(png); library(pdftools) }) }
# ---------- 工具 ----------
RUN1 <- file.path(LOCAL_DIR, "U29_real", "run1"); v8_rd <- function(f) fread(file.path(RUN1, f), encoding = "UTF-8")
V8 <- list(); v8_ck <- function(id, desc, ok, detail = "") V8[[length(V8) + 1]] <<- data.table(id = id, desc = desc, ok = isTRUE(ok), detail = detail)
v8_md5 <- function(f) unname(tools::md5sum(f)); v8_n <- function(v) format(v, big.mark = ",", trim = TRUE)
v8_hu <- function(v, d) sign(v) * floor(abs(v) * 10^d + 0.5 + 1e-9) / 10^d
v8_eq <- function(a, b, tol = 1e-9) length(a) == length(b) && all(abs(a - b) < tol)
P3 <- c("C", "R0", "VDB"); COLS <- c(C = "Confirmation cohort (MOVER)", R0 = "Discovery cohort (MOVER)", VDB = "VitalDB")
MT <- setNames(lapply(P3, function(p) v8_rd(sprintf("M_%s_meta.csv", p))), P3); I1 <- setNames(lapply(P3, function(p) v8_rd(sprintf("M_%s_item1.csv", p))), P3)
est <- v8_rd("C1_estimates.csv"); spx <- v8_rd("C1_spec_exposure.csv"); C_ALL <- "引擎 >15 vs 规格 >15"
NN <- c(C = est[hyp == "CH1"]$n, R0 = MT$R0[[1]], VDB = MT$VDB[[1]])
# ============================================================
# Table 1
# ============================================================
T1F <- file.path("manuscript", "tables_v4", c("Table1.csv", "Table1.md")); FIG <- file.path("manuscript", "figures_v4", paste0("Figure", rep(1:4, each = 2), c(".png", ".pdf")))
if (PART == "table1") {
v8_ck("T1a", "Table 1 用原脚本重算，与已提交的 Table1.csv、Table1.md 逐字节相同", all(v8_md5(T1F) == v8_md5(file.path(T1D, basename(T1F)))),
      sprintf("csv %s；md %s", v8_md5(T1F[1]), v8_md5(T1F[2])))
T1 <- fread(T1F[1], encoding = "UTF-8"); T1[, Characteristic := trimws(Characteristic)]
cell <- function(lab, p) { r <- T1[Characteristic == lab]; stopifnot(nrow(r) == 1); r[[COLS[[p]]]] }
kp <- function(s) { m <- regmatches(s, regexec("^([0-9,]+) \\(([0-9.]+)\\)$", s))[[1]]; stopifnot(length(m) == 3); c(k = as.numeric(gsub(",", "", m[2])), p = as.numeric(m[3])) }
dsum <- function(p) { d <- v8_rd(sprintf("L_%s_primary_describe.csv", p)); m <- do.call(rbind, strsplit(d[["O1 风险"]], " / ", fixed = TRUE)); c(e = sum(as.integer(m[, 1])), n = sum(as.integer(m[, 2]))) }
x <- sapply(P3, function(p) as.numeric(gsub(",", "", cell("Patients, n", p))))
v8_ck("T1b", "患者数 = C1_estimates CH1 的 n（确认队列）、M_<R0|VDB>_meta 的病例数", v8_eq(x, NN[P3]), paste(sprintf("%s %s", P3, v8_n(x)), collapse = "；"))
x <- sapply(P3, function(p) kp(cell("Arterial line", p))[["k"]]); y <- sapply(P3, function(p) MT[[p]][["动脉线"]])
v8_ck("T1c", "动脉线人数 = M_<p>_meta 的动脉线数", v8_eq(x, y), paste(sprintf("%s %s", P3, v8_n(x)), collapse = "；"))
x <- sapply(P3, function(p) kp(cell("More than 15 minutes with MAP <65 mmHg (engine)", p))[["k"]]); y <- sapply(P3, function(p) I1[[p]][比较 == C_ALL & 子集 == "全部"]$ref_flag)
v8_ck("T1d", "引擎 >15 分钟人数 = M_<p>_item1 中引擎规则的标记数（ref_flag）", v8_eq(x, y), paste(sprintf("%s %s", P3, v8_n(x)), collapse = "；"))
oc <- function(h) unlist(est[hyp == h, .(e = events, n = n)])
o1 <- rbind(C = oc("CH1"), R0 = dsum("R0"), VDB = dsum("VDB")); x <- t(sapply(P3, function(p) kp(cell("Prolonged stay or in-hospital death (O1)", p))))
v8_ck("T1e", "O1 总数 = C1_estimates CH1 的事件数（确认队列）、L_<R0|VDB>_primary_describe 各组事件之和；百分比 = 事件 / 人数", v8_eq(x[, "k"], o1[P3, "e"]) && v8_eq(x[, "p"], round(100 * o1[P3, "e"] / o1[P3, "n"], 1), 0.051),
      paste(sprintf("%s %d / %s", P3, o1[P3, "e"], v8_n(o1[P3, "n"])), collapse = "；"))
o2 <- regmatches(cell("Non-home discharge among survivors (O2)", "C"), regexec("^([0-9,]+) / ([0-9,]+) \\(([0-9.]+)\\)$", cell("Non-home discharge among survivors (O2)", "C")))[[1]]
o34 <- c(O3 = kp(cell("Return to theatre (O3)", "C"))[["k"]], O4 = kp(cell("Composite of death, O2 or O3 (O4)", "C"))[["k"]])
v8_ck("T1f", "确认队列 O2、O3、O4 = C1_estimates 中 CH3a（事件 / n）、CH3b、O4 的事件数",
      as.numeric(gsub(",", "", o2[2])) == oc("CH3a")[["e"]] && as.numeric(gsub(",", "", o2[3])) == oc("CH3a")[["n"]] && o34[["O3"]] == oc("CH3b")[["e"]] && o34[["O4"]] == oc("O4")[["e"]],
      sprintf("O2 %s / %s；O3 %d；O4 %d", o2[2], o2[3], o34[["O3"]], o34[["O4"]]))
ncc <- sum(v8_rd("L_VDB_primary_adjusted.csv")$n); fn <- readLines(T1F[2], encoding = "UTF-8", warn = FALSE)
v8_ck("T1g", "脚注的 VitalDB 完整病例数 = L_VDB_primary_adjusted 的 n 之和；队列人数与表中相同",
      any(grepl(sprintf("%s of %s patients had complete covariates", v8_n(ncc), v8_n(NN[["VDB"]])), fn, fixed = TRUE)) && any(grepl(sprintf("the %s patients of the locally committed protocol", v8_n(NN[["R0"]])), fn, fixed = TRUE)),
      sprintf("%s of %s", v8_n(ncc), v8_n(NN[["VDB"]])))
# 百分比：每个「n (%)」格的百分比与「计数 / 分母」相符（分母 = 该队列人数；O1 用各自的分母）
den <- function(lab, p) if (lab == "Prolonged stay or in-hospital death (O1)") o1[p, "n"] else if (lab == "Return to theatre (O3)") oc("CH3b")[["n"]] else if (lab == "Composite of death, O2 or O3 (O4)") oc("O4")[["n"]] else NN[[p]]
PC <- rbindlist(lapply(P3, function(p) rbindlist(lapply(seq_len(nrow(T1)), function(i) { lab <- T1$Characteristic[i]; s <- T1[[COLS[[p]]]][i]          # 按行（同名的手术组在三个队列各有一行）
  if (!grepl("^[0-9,]+ \\([0-9.]+\\)$", s)) return(NULL); v <- kp(s); d <- den(lab, p); data.table(p = p, lab = lab, s = s, k = v[["k"]], pct = v[["p"]], exact = 100 * v[["k"]] / d) }))))
O2p <- rbindlist(lapply(c("C", "R0"), function(p) { m <- regmatches(cell("Non-home discharge among survivors (O2)", p), regexec("^([0-9,]+) / ([0-9,]+) \\(([0-9.]+)\\)$", cell("Non-home discharge among survivors (O2)", p)))[[1]]
  data.table(p = p, lab = "Non-home discharge among survivors (O2)", s = m[1], k = as.numeric(gsub(",", "", m[2])), pct = as.numeric(m[4]), exact = 100 * as.numeric(gsub(",", "", m[2])) / as.numeric(gsub(",", "", m[3]))) }))
PC <- rbind(PC, O2p); PC[, `:=`(ok = abs(pct - exact) <= 0.05 + 1e-9, hu = sprintf("%.1f", v8_hu(exact, 1)))]
v8_ck("T1h", "每个百分比都与「计数 / 分母」相符（误差 ≤0.05）", all(PC$ok), sprintf("%d 格；不符 %d 格", nrow(PC), sum(!PC$ok)))
# 舍入（只记录）：四舍五入（.5 进位）与表中写法不同的格；中位数与四分位数同样按四舍五入重算
RND <- PC[sprintf("%.1f", pct) != hu, .(where = sprintf("%s｜%s", COLS[p], lab), table = s, half_up = hu)]
NQ <- list("Age, yr" = list(C = E1$C$age, R0 = E1$R0$age, VDB = E1$V$age), "Case duration, min" = list(C = E1$C$dur, R0 = E1$R0$dur, VDB = E1$V$dur),
           "Cumulative minutes with MAP <65 mmHg (engine)" = list(C = E1$C$engH, R0 = E1$R0$engH, VDB = E1$V$engH))
for (lab in names(NQ)) for (p in P3) { v <- NQ[[lab]][[p]]; v <- v[!is.na(v)]; q <- quantile(v, c(.5, .25, .75), names = FALSE)
  s_hu <- sprintf("%s (%s–%s)", v8_n(v8_hu(q[1], 0)), v8_n(v8_hu(q[2], 0)), v8_n(v8_hu(q[3], 0))); s_t <- cell(lab, p)
  if (s_t != s_hu) RND <- rbind(RND, data.table(where = sprintf("%s｜%s", COLS[[p]], lab), table = s_t, half_up = s_hu)) }
rm(NQ) }
# ============================================================
# Figure 1–4
# ============================================================
if (PART == "figures") {
png_dpi <- function(f) { b <- readBin(f, "raw", file.info(f)$size); ph <- grepRaw("pHYs", b); if (!length(ph)) return(NA_real_); round(sum(as.integer(b[(ph + 4):(ph + 7)]) * 256^(3:0)) * 0.0254) }
for (k in 1:4) { a <- file.path("manuscript", "figures_v4", sprintf("Figure%d.png", k)); b <- file.path(FD, sprintf("Figure%d.png", k))
  A <- readPNG(a); B <- readPNG(b); same_px <- identical(A, B); rm(A, B); invisible(gc())
  ta <- pdf_text(sub("png$", "pdf", a)); tb <- pdf_text(sub("png$", "pdf", b))
  v8_ck(sprintf("F%da", k), sprintf("Figure %d 用原脚本重画：PNG 像素相同、PDF 文字相同、PNG 为 300 dpi", k), same_px && identical(ta, tb) && png_dpi(a) == 300,
        sprintf("像素%s；PDF 文字%s；%s dpi；PNG 字节%s", if (same_px) "相同" else "不同", if (identical(ta, tb)) "相同" else "不同", png_dpi(a), if (v8_md5(a) == v8_md5(b)) "也相同" else "不同（像素相同即可）")) }
# ---------- Figure 1：最终人数与登记日期 ----------
BOX <- E2$BOX; last_lab <- BOX[last == TRUE][order(x)]$lab
v8_ck("F1b", "Figure 1 三个队列的最终人数 = M_R0_meta 病例、C1_estimates CH1 的 n、M_VDB_meta 病例",
      grepl(sprintf("Discovery cohort\n%s patients", v8_n(NN[["R0"]])), last_lab[1], fixed = TRUE) && grepl(sprintf("Confirmation cohort\n%s patients", v8_n(NN[["C"]])), last_lab[2], fixed = TRUE) &&
        grepl(sprintf("\n%s cases", v8_n(NN[["VDB"]])), last_lab[3], fixed = TRUE), sprintf("%s / %s / %s", v8_n(NN[["R0"]]), v8_n(NN[["C"]]), v8_n(NN[["VDB"]])))
ms <- paste(readLines(file.path("manuscript", "manuscript_v4.md"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
od <- Sys.getlocale("LC_TIME"); invisible(Sys.setlocale("LC_TIME", "C"))
b1 <- ggplot_build(E2$p1a); pt <- b1$data[[which(vapply(E2$p1a$layers, function(l) inherits(l$geom, "GeomLabel"), TRUE))]]          # 标签层：每个标签的文字与 x（日期）
TLd <- as.Date(pt$x, origin = "1970-01-01"); TLl <- pt$label
dtxt <- function(d) paste(as.integer(format(d, "%d")), format(d, "%B %Y"))
want <- c("Plan v1.1 registered" = "osf.io/4dp58, %s", "Plan v2.0 registered" = "osf.io/dujma, %s", "Protocol v3.0 registered" = "(version 3.0) was registered on %s")
okd <- vapply(names(want), function(w) { i <- grep(w, TLl, fixed = TRUE); length(i) == 1 && grepl(sprintf(want[[w]], dtxt(TLd[i])), ms, fixed = TRUE) }, TRUE)
v8_ck("F1c", "Figure 1 时间线中三次 OSF 登记的日期与正文所写的日期相同", all(okd) && length(TLd) == nrow(E2$TL), paste(sprintf("%s %s", names(want), vapply(names(want), function(w) dtxt(TLd[grep(w, TLl, fixed = TRUE)]), "")), collapse = "；"))
invisible(Sys.setlocale("LC_TIME", od))
# ---------- Figure 2：M_<p>_item4.csv（动脉线、>15、8 种组合） ----------
lab8 <- function(k) { p <- strsplit(sub("^f_", "", k), "_")[[1]]; sprintf("%s; %s min; %s", c(eng = "Invasive preferred", spec = "Higher value")[[p[1]]], p[2], c(full = "recorded readings", `0` = "5-min medians")[[p[3]]]) }
b2 <- ggplot_build(E2$p2); ly <- vapply(E2$p2$layers, function(l) class(l$geom)[1], ""); LYo <- b2$layout$layout; yl <- b2$layout$panel_scales_y[[1]]$get_limits()          # 纵轴实际的顺序（ggplot 训练后的刻度）
PT <- as.data.table(b2$data[[which(ly == "GeomPoint")]])[, .(PANEL, y, x)]; LR <- as.data.table(b2$data[[which(ly == "GeomLinerange")]])[, .(PANEL, y, xmin, xmax)]
G2 <- merge(PT, LR, by = c("PANEL", "y")); G2[, `:=`(facet = as.character(LYo$cohort[match(PANEL, LYo$PANEL)]), combo = yl[y])]
COH <- c(C = "Confirmation cohort (MOVER)", R0 = "Discovery cohort (MOVER)", VDB = "VitalDB")
X2 <- rbindlist(lapply(P3, function(p) { d <- v8_rd(sprintf("M_%s_item4.csv", p))[grepl("^f_", 规则) & 子集 == "动脉线" & 边界 == ">15"]
  d[, .(p = p, facet = sprintf("%s\narterial-line cases, n = %s", COH[[p]], v8_n(n)), combo = vapply(规则, lab8, ""), lo = 100 * 标记比例下限, hi = 100 * 标记比例上限, n)] }))
J2 <- merge(X2, G2, by = c("facet", "combo"), all = TRUE)
v8_ck("F2b", "Figure 2 每个点（标记比例）与区间（标记到「标记或无法确定」）= M_<p>_item4.csv 动脉线、>15 分钟的下限与上限；3 个队列 × 8 种组合，分面中的 n 相同",
      nrow(X2) == 24 && nrow(J2) == 24 && !anyNA(J2$x) && !anyNA(J2$lo) && v8_eq(J2$x, J2$lo) && v8_eq(J2$xmin, J2$lo) && v8_eq(J2$xmax, J2$hi),
      sprintf("%d 个点；最大差 %.2g", nrow(G2), max(abs(c(J2$x - J2$lo, J2$xmax - J2$hi)), na.rm = TRUE)))
x <- sapply(P3, function(q) unique(X2[p == q]$n)); y <- sapply(P3, function(p) MT[[p]][["动脉线"]])
v8_ck("F2c", "Figure 2 分面中的动脉线人数 = M_<p>_meta 的动脉线数（与 Table 1 相同）", v8_eq(x, y), paste(sprintf("%s %s", P3, v8_n(x)), collapse = "；"))
# ---------- Figure 3：C1_estimates、C1_spec_exposure、方案 §4 R0 参照表 ----------
pr <- readLines("protocol/OSF_protocol_v3.0_registration.md", encoding = "UTF-8", warn = FALSE); i0 <- which(startsWith(pr, "**R0 reference values**")); prr <- pr[(i0 + 1):(i0 + 12)]
b3 <- ggplot_build(E2$p3); ly <- vapply(E2$p3$layers, function(l) class(l$geom)[1], ""); rl <- levels(E2$F3$row)
hk_of <- function(lab) { l1 <- sub("\n.*$", "", lab); if (startsWith(l1, "CH1 with specification")) "CH1spec" else if (startsWith(l1, "Composite")) "O4" else sub(":.*$", "", l1) }
CO3 <- c("#0072B2" = "conf", "#999999" = "r0", "#009E73" = "ratio")
P3d <- as.data.table(b3$data[[which(ly == "GeomPoint")]])[, .(PANEL, y, x = 10^x, colour)]; L3d <- as.data.table(b3$data[[which(ly == "GeomLinerange")]])[, .(PANEL, y, lo = 10^xmin, hi = 10^xmax, colour)]
G3 <- merge(P3d, L3d, by = c("PANEL", "y", "colour")); G3[, `:=`(PANEL = as.integer(as.character(PANEL)), hk = vapply(rl[round(y)], hk_of, ""), series = CO3[toupper(colour)])]
row_est <- function(h) if (h == "CH1spec") spx[hyp == "CH1"] else est[hyp == h]
X3 <- rbind(rbindlist(lapply(c("CH1", "CH2", "CH3a", "CH3b", "O4", "CH1spec"), function(h) row_est(h)[, .(hk = h, series = "conf", PANEL = 1L, or, lo, hi)])),
            rbindlist(lapply(c("CH1", "CH2", "CH3a", "CH3b", "O4"), function(h) est[hyp == h & !is.na(compat_ratio), .(hk = h, series = "ratio", PANEL = 2L, or = compat_ratio, lo = compat_lo, hi = compat_hi)])))
J3 <- merge(X3, G3[series != "r0"], by = c("hk", "series", "PANEL"), all = TRUE, suffixes = c("", ".g"))
v8_ck("F3b", "Figure 3 确认队列的 OR 与 95% CI = C1_estimates（CH1、CH2、CH3a、CH3b、O4）与 C1_spec_exposure（CH1，规格分钟）；OR 之比 = C1_estimates 中有值的 compat_ratio、lo、hi",
      nrow(J3) == nrow(X3) && nrow(J3) == nrow(G3[series != "r0"]) && !anyNA(J3$x) && !anyNA(J3$or) && v8_eq(J3$x, J3$or, 1e-12) && v8_eq(J3$lo.g, J3$lo, 1e-12) && v8_eq(J3$hi.g, J3$hi, 1e-12),
      sprintf("%d 个点", nrow(J3)))
R3 <- G3[series == "r0"]; r3ok <- vapply(seq_len(nrow(R3)), function(i) { h <- R3$hk[i]; set <- est[hyp == h]$set
  r <- prr[startsWith(prr, sprintf("| %s (", h)) & grepl(sprintf("| %s |", set), prr, fixed = TRUE)]
  length(r) == 1 && grepl(sprintf("%.2f (%.2f–%.2f)", R3$x[i], R3$lo[i], R3$hi[i]), r, fixed = TRUE) }, TRUE)
v8_ck("F3c", "Figure 3 发现队列参照值 = 方案 §4「R0 reference values」表中与确认队列所用调整集相同的那一行（CH1、CH2、CH3a、CH3b、O4）",
      nrow(R3) == 5 && all(r3ok) && setequal(R3$hk, c("CH1", "CH2", "CH3a", "CH3b", "O4")), sprintf("%d 个点；对上 %d 个", nrow(R3), sum(r3ok)))
# ---------- Figure 4：L_<p>_<对比>_adjusted.csv ----------
GEN <- c(一致未标记 = "Concordant not flagged", 一致标记 = "Concordant flagged", 只在参照规则下标记 = "Flagged only under the reference rule", 只在比较规则下标记 = "Flagged only under the comparison rule")
CT <- c(primary = "Primary contrast: engine vs specification (all patients)", secondary = "Secondary contrast: full resolution vs five-minute medians (arterial-line cases)")
PS <- c(C = "pre-specified", R0 = "post hoc", VDB = "post hoc")
b4 <- ggplot_build(E2$p4); ly <- vapply(E2$p4$layers, function(l) class(l$geom)[1], ""); LY4 <- as.data.table(b4$layout$layout)[, .(PANEL, cohort = as.character(cohort), contrast = as.character(contrast))]
gl <- b4$layout$panel_scales_y[[1]]$get_limits();          # 纵轴实际的顺序（与因子水平的顺序不同：没有点的组排在后面）
 ip <- which(ly == "GeomPoint"); ir <- which(ly == "GeomLinerange"); it <- which(ly == "GeomText")
P4 <- merge(as.data.table(b4$data[[ip]])[, .(PANEL, y, x)], as.data.table(b4$data[[ir]])[, .(PANEL, y, xmin, xmax)], by = c("PANEL", "y"))
P4 <- merge(P4, LY4, by = "PANEL")[, grp := gl[y]]
TX <- rbindlist(lapply(it, function(i) as.data.table(b4$data[[i]])[, .(PANEL, y, label)])); TX <- merge(TX, LY4, by = "PANEL")
X4 <- rbindlist(lapply(P3, function(p) rbindlist(lapply(names(CT), function(k) v8_rd(sprintf("L_%s_%s_adjusted.csv", p, k))[, .(cohort = sprintf("%s (%s)", COH[[p]], PS[[p]]), contrast = CT[[k]], grp = GEN[组], n, risk = 100 * 标准化风险,
  lo = 100 * lo, hi = 100 * hi, rep = 报告 == "报告", failed = bootstrap_failed)]))))
J4 <- merge(X4[rep == TRUE], P4, by = c("cohort", "contrast", "grp"), all = TRUE)
v8_ck("F4b", "Figure 4 每个已估计组的标准化风险与 95% CI = L_<p>_<对比>_adjusted.csv（×100）",
      nrow(J4) == nrow(X4[rep == TRUE]) && nrow(J4) == nrow(P4) && !anyNA(J4$x) && !anyNA(J4$risk) && v8_eq(J4$x, J4$risk, 1e-12) && v8_eq(J4$xmin, J4$lo, 1e-12) && v8_eq(J4$xmax, J4$hi, 1e-12),
      sprintf("%d 个点", nrow(P4)))
ne <- X4[rep == FALSE, .(cohort, contrast, label = sprintf("n = %s (not estimated)", v8_n(n)))]; tne <- TX[grepl("not estimated", label), .(cohort, contrast, label)]
fl <- X4[, .(label = sprintf("failed resamples: %s / 2,000", v8_n(unique(failed)))), by = .(cohort, contrast)]; tfl <- TX[grepl("^failed resamples", label), .(cohort, contrast, label)]
v8_ck("F4c", "Figure 4 未估计组的「n = …」与每个分面的重抽失败数 = L_<p>_<对比>_adjusted.csv 的 n 与 bootstrap_failed（每个文件只有一个失败数）",
      nrow(fsetdiff(ne, tne)) == 0 && nrow(fsetdiff(tne, ne)) == 0 && nrow(fl) == 6 && nrow(fsetdiff(fl, tfl)) == 0 && nrow(fsetdiff(tfl, fl)) == 0,
      sprintf("未估计 %d 组；失败数 %s", nrow(ne), paste(sub("^failed resamples: ", "", fl$label), collapse = "、"))) }
# ============================================================
# 报告
# ============================================================
R <- rbindlist(V8); ok_all <- all(R$ok)
MD <- if (PART == "table1") T1F else FIG; if (PART == "figures") RND <- data.table(); MD5 <- sprintf("MD5 %s %s", v8_md5(MD), MD)
writeLines(c(sprintf("V8d %s 的数字核对（%s）", c(table1 = "Table 1", figures = "Figure 1–4")[[PART]], format(Sys.time(), "%Y-%m-%d %H:%M")), "",
             sprintf("[%s] %s  %s —— %s", ifelse(R$ok, "PASS", "FAIL"), R$id, R$desc, R$detail), "",
             sprintf("合计：%d 项；PASS %d；FAIL %d", nrow(R), sum(R$ok), sum(!R$ok)),
             sprintf("舍入（只记录）：按四舍五入（.5 进位）重算与表中写法不同的格 %d 个%s", nrow(RND), if (nrow(RND)) paste0("：", paste(sprintf("%s 表中 %s，四舍五入为 %s", RND$where, RND$table, RND$half_up), collapse = "；")) else ""),
             "", sprintf("结论：%s", if (ok_all) "PASS" else "FAIL"), "", "被核对文件：", MD5), file.path(OUT_DIR, sprintf("U25b_v8d_check_%s.txt", PART)), useBytes = TRUE)
message(sprintf("V8d %s: %d checks, %d FAIL; rounding notes %d", PART, nrow(R), sum(!R$ok), nrow(RND)))
