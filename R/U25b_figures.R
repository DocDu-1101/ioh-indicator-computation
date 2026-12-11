# ============================================================
# U25b Figure 1–4（稿件 v4）→ manuscript/figures_v4/Figure<k>.png（300 dpi）与 .pdf；读取的文件清单 → manuscript/figures_v4/figure_sources.md
#   所有数字由脚本从结果文件或报告表格读出，不手抄；色盲友好配色（Okabe–Ito）
#   Figure 1：时间线（日期与 tag 取自 git；OSF 登记日期取自 deviations.md）与三个队列的流程（manuscript/flow_counts.md、output_safe/C0b_exposure_r3.md 第 2 节、
#             output_safe/U3_vitaldb_cohort.md 的「主分析人群（结直肠 + 胃 + 胰腺）」表）
#   Figure 2：v3-real-r1 的 M_<人群>_item4.csv（动脉线病例、>15 分钟、8 种组合）
#   Figure 3：v3-real-r1 的 C1_estimates.csv、C1_spec_exposure.csv；R0 参照值取自方案 §4 的「R0 reference values」表（按人群 C 实际用的调整集）
#   Figure 4：v3-real-r1 的 L_<人群>_<对比>_adjusted.csv
#   不读取任何行级数据（只读汇总结果文件）
# ============================================================
source("config.R")
suppressPackageStartupMessages({ library(ggplot2); library(grid) }); invisible(Sys.setlocale("LC_TIME", "C"))   # 日期标签用英文月份（中文月份在 PDF 设备中无法显示）
RUN1 <- file.path(LOCAL_DIR, "U29_real", "run1"); OD <- file.path("manuscript", "figures_v4"); dir.create(OD, showWarnings = FALSE, recursive = TRUE)
OI <- c(blue = "#0072B2", verm = "#D55E00", green = "#009E73", orange = "#E69F00", sky = "#56B4E9", purple = "#CC79A7", grey = "#999999", black = "#000000")
SRC <- list()
rd <- function(f) { SRC[[length(SRC) + 1]] <<- f; fread(f, encoding = "UTF-8") }
num <- function(s) as.numeric(gsub("[^0-9.]", "", s))
md_table <- function(file, header, nth = 1) {                                          # 读取标题行之后的第一张 markdown 表
  x <- readLines(file, encoding = "UTF-8", warn = FALSE); i <- which(x == header)[nth]; stopifnot(!is.na(i))
  j <- i + 1; while (!grepl("^[|]", x[j])) j <- j + 1; k <- j; while (k <= length(x) && grepl("^[|]", x[k])) k <- k + 1
  rows <- x[j:(k - 1)]; rows <- rows[!grepl("^[|][ -]*-", rows)]
  cells <- lapply(strsplit(rows, "|", fixed = TRUE), function(r) trimws(r[-1]))
  d <- as.data.table(do.call(rbind, cells[-1])); setnames(d, cells[[1]][seq_len(ncol(d))]); SRC[[length(SRC) + 1]] <<- paste0(file, "（", header, "）"); d }
save_fig <- function(name, w, h, draw) {
  png(file.path(OD, paste0(name, ".png")), width = w, height = h, units = "in", res = 300); draw(); dev.off()
  pdf(file.path(OD, paste0(name, ".pdf")), width = w, height = h); draw(); dev.off() }
TH <- theme_bw(base_size = 9) + theme(panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey95"))
# ---------- Figure 1 ----------
gdate <- function(t) as.Date(system2("git", c("log", "-1", "--format=%cs", t), stdout = TRUE))
dv <- readLines("deviations.md", encoding = "UTF-8", warn = FALSE); SRC[[length(SRC) + 1]] <- "deviations.md（OSF 登记日期）"
ddate <- function(pat) { l <- grep(pat, dv, value = TRUE)[1]; stopifnot(!is.na(l)); as.Date(sub("^[|] ([0-9-]{10}) .*$", "\\1", l)) }
SRC[[length(SRC) + 1]] <- "git tags: v2-post-review-r1, u23-plan-r1, u26-real-r1, c0b-exposure-r3, v3-prereal-freeze-r2, v3-registered, v3-real-r1"
TL <- data.table(
  date = c(gdate("v2-post-review-r1"), ddate("osf.io/4dp58（"), ddate("方案 v2.0 已于"), gdate("u23-plan-r1"), gdate("c0b-exposure-r3"), gdate("v3-prereal-freeze-r2"), gdate("v3-registered"), gdate("v3-real-r1")),
  label = c("Discovery analysis\n(local protocol, not registered)\ntag v2-post-review-r1", "Plan v1.1 registered\nosf.io/4dp58", "Plan v2.0 registered\nosf.io/dujma",
            "Post hoc analyses U23–U26", "Confirmation cohort\nexposure defined\ntag c0b-exposure-r3", "Code frozen after\nmasked runs\ntag v3-prereal-freeze-r2",
            "Protocol v3.0 registered\nosf.io/u49w2", "Outcomes linked\n(double run)\ntag v3-real-r1"),
  y = c(1.6, -1.6, 1.6, -1.6, 2.0, 0.8, 2.5, -1.6), col = c("grey", "blue", "blue", "grey", "grey", "grey", "verm", "verm"))
ph_end <- gdate("u26-real-r1")
p1a <- ggplot(TL) + geom_hline(yintercept = 0, colour = "grey40") +
  annotate("segment", x = TL$date[4], xend = ph_end, y = 0, yend = 0, linewidth = 3, colour = OI[["grey"]], alpha = .5) +
  geom_segment(aes(x = date, xend = date, y = 0, yend = y * .7), colour = "grey55", linewidth = .3) +
  geom_point(aes(x = date, y = 0, colour = col), size = 2.6) +
  geom_label(aes(x = date, y = y, label = label, colour = col), size = 2.3, linewidth = .2, lineheight = .9, label.padding = unit(.12, "lines")) +
  scale_colour_manual(values = OI[c("grey", "blue", "verm")], guide = "none") + scale_y_continuous(limits = c(-2.9, 2.9)) +
  scale_x_date(date_breaks = "2 days", date_labels = "%d %b %Y", expand = expansion(mult = c(.14, .13))) +
  labs(x = NULL, y = NULL, title = "A  Study timeline (dates from the git repository and the deviation log)") + TH +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), panel.grid = element_blank(), panel.border = element_blank(), plot.title = element_text(size = 9, face = "bold"))
fu <- md_table("manuscript/flow_counts.md", "Upstream steps (from 02_feasibility.R):"); fc <- md_table("manuscript/flow_counts.md", "From candidate surgeries to the analysis cohort:")
cr <- md_table("output_safe/C0b_exposure_r3.md", "## 2. 人群流程（r3）"); vr <- md_table("output_safe/U3_vitaldb_cohort.md", "### 主分析人群（结直肠 + 胃 + 胰腺）")
pick <- function(d, pat, col) { r <- d[grepl(pat, d[[1]])]; stopifnot(nrow(r) >= 1); num(r[[col]][nrow(r)]) }
op <- function(s, p) sprintf("%s operations (%s patients)", format(s, big.mark = ","), format(p, big.mark = ","))
BOX <- rbind(
  data.table(x = 1, lab = c(paste0("All MOVER surgical records\n", op(pick(fu, "^All surgical", 2), pick(fu, "^All surgical", 3))),
                           paste0("Major gastrointestinal resections\n", op(pick(fu, "^Major gastro", 2), pick(fu, "^Major gastro", 3))),
                           paste0("With a gastrointestinal cancer diagnosis\n", op(pick(fu, "^With a gastro", 2), pick(fu, "^With a gastro", 3))),
                           paste0("Adequate intraoperative BP data\n", op(pick(fc, "^Adequate", 2), pick(fc, "^Adequate", 3))),
                           paste0("No dialysis or end-stage kidney disease\n", op(pick(fc, "^No dialysis", 2), pick(fc, "^No dialysis", 3))),
                           sprintf("Discovery cohort\n%s patients (first eligible operation)", format(pick(fc, "^Earliest", 3), big.mark = ",")))),
  data.table(x = 2, lab = c(paste0("Major abdominopelvic operations\n", op(pick(cr, "^腹盆腔大手术", 2), pick(cr, "^腹盆腔大手术", 3))),
                           paste0("Excluding discovery-cohort patients\n", op(pick(cr, "^排除 R0", 2), pick(cr, "^排除 R0", 3))),
                           paste0("Excluding bariatric, transplant and donor operations\n", op(pick(cr, "^排除活体供体", 2), pick(cr, "^排除活体供体", 3))),
                           paste0("Excluding outpatient surgery; age ≥18 yr\n", op(pick(cr, "^年龄", 2), pick(cr, "^年龄", 3))),
                           paste0("Adequate intraoperative BP data\n", op(pick(cr, "^术中血压数据合格", 2), pick(cr, "^术中血压数据合格", 3))),
                           paste0("No dialysis or end-stage kidney disease\n", op(pick(cr, "^无透析", 2), pick(cr, "^无透析", 3))),
                           sprintf("Confirmation cohort\n%s patients (first eligible operation)", format(pick(cr, "^每名患者", 3), big.mark = ",")))),
  data.table(x = 3, lab = c(sprintf("All VitalDB cases\n%s", format(pick(vr, "^VitalDB 全部病例", 3), big.mark = ",")),
                           sprintf("Cancer resections in eligible\ndepartments and operation types\n%s", format(pick(vr, "^opname", 3), big.mark = ",")),
                           sprintf("Colorectal, gastric or pancreatic\n%s", format(pick(vr, "^术式组", 3), big.mark = ",")),
                           sprintf("Excluding patients with ≥2 operations\n%s", format(pick(vr, "^排除在本队列中有", 3), big.mark = ",")),
                           sprintf("VitalDB cohort (adequate BP data)\n%s cases", format(pick(vr, "^麻醉时间窗内血压合格", 3), big.mark = ","))))
)
BOX[, k := seq_len(.N), by = x][, y := -(k - 1) * 1.15][, last := k == max(k), by = x]
AR <- BOX[, .(y0 = y[-.N] - .38, y1 = y[-1] + .38), by = x]
p1b <- ggplot(BOX) + geom_segment(data = AR, aes(x = x, xend = x, y = y0, yend = y1), arrow = arrow(length = unit(.08, "in")), colour = "grey40") +
  geom_label(aes(x = x, y = y, label = lab, fill = last), size = 2.3, lineheight = .9, linewidth = .2, label.padding = unit(.2, "lines")) +
  scale_fill_manual(values = c(`TRUE` = "#DCEBF5", `FALSE` = "white"), guide = "none") +
  scale_x_continuous(limits = c(.45, 3.55), breaks = 1:3, labels = c("Discovery cohort (MOVER)", "Confirmation cohort (MOVER)", "VitalDB"), position = "top") +
  scale_y_continuous(limits = c(min(BOX$y) - .6, .6)) + labs(x = NULL, y = NULL, title = "B  Cohorts") + TH +
  theme(axis.text.y = element_blank(), axis.ticks = element_blank(), panel.grid = element_blank(), panel.border = element_blank(), axis.text.x.top = element_text(face = "bold", size = 8.5),
        plot.title = element_text(size = 9, face = "bold"))
save_fig("Figure1", 9, 9.5, function() { grid.newpage(); pushViewport(viewport(layout = grid.layout(2, 1, heights = unit(c(.32, .68), "npc"))))
  print(p1a, vp = viewport(layout.pos.row = 1, layout.pos.col = 1)); print(p1b, vp = viewport(layout.pos.row = 2, layout.pos.col = 1)) })
# ---------- Figure 2 ----------
COH <- c(C = "Confirmation cohort (MOVER)", R0 = "Discovery cohort (MOVER)", VDB = "VitalDB")
lab8 <- function(k) { p <- strsplit(sub("^f_", "", k), "_")[[1]]
  sprintf("%s; %s min; %s", c(eng = "Invasive preferred", spec = "Higher value")[[p[1]]], p[2], c(full = "recorded readings", `0` = "5-min medians")[[p[3]]]) }
F2 <- rbindlist(lapply(names(COH), function(p) { d <- rd(file.path(RUN1, sprintf("M_%s_item4.csv", p)))[grepl("^f_", 规则) & 子集 == "动脉线" & 边界 == ">15"]
  stopifnot(nrow(d) == 8); d[, .(cohort = COH[[p]], key = 规则, n, lo = 100 * 标记比例下限, hi = 100 * 标记比例上限)] }))
F2[, combo := vapply(key, lab8, "")][, spec := key == "f_spec_5_full"]
F2[, combo := factor(combo, levels = rev(unique(combo[order(key)])))][, cohort := factor(sprintf("%s\narterial-line cases, n = %s", cohort, prettyNum(n, big.mark = ",")), levels = unique(sprintf("%s\narterial-line cases, n = %s", cohort, prettyNum(n, big.mark = ","))))]
p2 <- ggplot(F2, aes(y = combo)) + geom_linerange(aes(xmin = lo, xmax = hi, colour = spec), linewidth = 1.6, alpha = .55) +
  geom_point(aes(x = lo, colour = spec, shape = spec), size = 2.2) + facet_wrap(~cohort, nrow = 1) +
  scale_colour_manual(values = c(`TRUE` = OI[["verm"]], `FALSE` = OI[["blue"]]), labels = c(`TRUE` = "Specification combination", `FALSE` = "Other combinations"), name = NULL) +
  scale_shape_manual(values = c(`TRUE` = 18, `FALSE` = 16), labels = c(`TRUE` = "Specification combination", `FALSE` = "Other combinations"), name = NULL) +
  labs(x = "Cases flagged (>15 min with MAP <65 mmHg), %  — point: flagged; bar: flagged to flagged or indeterminate", y = "Source rule; carry-forward limit; resolution") +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) + TH + theme(legend.position = "bottom")
save_fig("Figure2", 9, 4.2, function() print(p2))
# ---------- Figure 3 ----------
est <- rd(file.path(RUN1, "C1_estimates.csv")); spx <- rd(file.path(RUN1, "C1_spec_exposure.csv"))
r0t <- md_table("protocol/OSF_protocol_v3.0_registration.md", "**R0 reference values** (fixed here; R0 outcomes are already known; U26):")
r0t[, hyp := sub(" .*$", "", Hypothesis)][, set := `Set used in population C`]
ci3 <- regmatches(r0t[[3]], gregexpr("[0-9]+[.][0-9]+", r0t[[3]])); r0t[, `:=`(r_or = as.numeric(sapply(ci3, `[`, 1)), r_lo = as.numeric(sapply(ci3, `[`, 2)), r_hi = as.numeric(sapply(ci3, `[`, 3)))]
ROWS <- data.table(hk = c("CH1", "CH2", "CH3a", "CH3b", "O4", "CH1spec"),
  lab = c("CH1: prolonged stay or death (O1)", "CH2: minutes given a ≥15-min indicator (O1)", "CH3a: non-home discharge (O2)", "CH3b: return to theatre (O3)", "Composite outcome (O4)", "CH1 with specification minutes (O1)"),
  status = c("Confirmed", "Confirmed", "Confirmed", "Skipped (exploratory, Firth)", "Secondary", "Secondary"))
F3 <- rbind(est[hyp %in% c("CH1", "CH2", "CH3a", "CH3b", "O4"), .(hk = hyp, set, or, lo, hi, cr = compat_ratio, cr_lo = compat_lo, cr_hi = compat_hi)],
            spx[hyp == "CH1", .(hk = "CH1spec", set, or, lo, hi, cr = NA_real_, cr_lo = NA_real_, cr_hi = NA_real_)])
F3 <- merge(ROWS, F3, by = "hk"); F3 <- merge(F3, r0t[, .(hk = hyp, set, r_or, r_lo, r_hi)], by = c("hk", "set"), all.x = TRUE)
F3[hk == "CH1spec", c("r_or", "r_lo", "r_hi") := NA_real_]
F3[, row := factor(sprintf("%s\n[%s; %s set]", lab, status, set), levels = rev(sprintf("%s\n[%s; %s set]", ROWS$lab, ROWS$status, F3$set[match(ROWS$hk, F3$hk)])))]
L3 <- rbind(F3[, .(row, status, cohort = "Confirmation cohort", or, lo, hi, dy = .14)], F3[!is.na(r_or), .(row, status, cohort = "Discovery cohort reference (protocol table)", or = r_or, lo = r_lo, hi = r_hi, dy = -.14)])
PAN <- c("Odds ratio per 10 minutes with MAP <65 mmHg (95% CI)", "Ratio of ORs, confirmation / discovery (95% CI)")   # 两栏用分面画在同一张图里，行对齐
L3 <- rbind(L3[, .(row, cohort, or, lo, hi, dy, panel = PAN[1])], F3[!is.na(cr), .(row, cohort = "Ratio of ORs", or = cr, lo = cr_lo, hi = cr_hi, dy = 0, panel = PAN[2])])
L3[, yy := as.numeric(row) + dy][, panel := factor(panel, levels = PAN)][, cohort := factor(cohort, levels = c("Confirmation cohort", "Discovery cohort reference (protocol table)", "Ratio of ORs"))]
p3 <- ggplot(L3, aes(y = yy)) + geom_vline(xintercept = 1, linetype = 2, colour = "grey50") + geom_linerange(aes(xmin = lo, xmax = hi, colour = cohort)) +
  geom_point(aes(x = or, colour = cohort, shape = cohort), size = 2.2) + facet_wrap(~panel, scales = "free_x") + scale_x_log10(breaks = c(.8, .9, 1, 1.1, 1.2, 1.3)) +
  scale_y_continuous(breaks = seq_along(levels(F3$row)), labels = levels(F3$row), expand = expansion(add = .5)) +
  scale_colour_manual(values = c(OI[["blue"]], OI[["grey"]], OI[["green"]]), name = NULL) + scale_shape_manual(values = c(16, 17, 15), name = NULL) +
  labs(x = "Estimate (95% CI), log scale", y = NULL) + TH + theme(legend.position = "bottom", axis.text.y = element_text(size = 7.5))
save_fig("Figure3", 9, 4.6, function() print(p3))
# ---------- Figure 4 ----------
GEN <- c(一致未标记 = "Concordant not flagged", 一致标记 = "Concordant flagged", 只在参照规则下标记 = "Flagged only under the reference rule", 只在比较规则下标记 = "Flagged only under the comparison rule")
CT <- c(primary = "Primary contrast: engine vs specification (all patients)", secondary = "Secondary contrast: full resolution vs five-minute medians (arterial-line cases)")
PS <- c(C = "pre-specified", R0 = "post hoc", VDB = "post hoc")
F4 <- rbindlist(lapply(names(COH), function(p) rbindlist(lapply(names(CT), function(k) { d <- rd(file.path(RUN1, sprintf("L_%s_%s_adjusted.csv", p, k)))
  d[, .(cohort = sprintf("%s (%s)", COH[[p]], PS[[p]]), contrast = CT[[k]], grp = GEN[组], n, ev = 事件, risk = 100 * 标准化风险, lo = 100 * lo, hi = 100 * hi, rep = 报告 == "报告", failed = bootstrap_failed)] }))))
F4[, grp := factor(grp, levels = rev(GEN))][, cohort := factor(cohort, levels = unique(cohort))][, contrast := factor(contrast, levels = CT)]
ann <- F4[, .(failed = failed[1]), by = .(cohort, contrast)]
p4 <- ggplot(F4, aes(y = grp)) + geom_linerange(data = F4[rep == TRUE], aes(xmin = lo, xmax = hi), colour = OI[["blue"]]) +
  geom_point(data = F4[rep == TRUE], aes(x = risk), colour = OI[["blue"]], size = 2.2) +
  geom_text(data = F4[rep == FALSE], aes(x = 2, label = sprintf("n = %s (not estimated)", prettyNum(n, big.mark = ","))), hjust = 0, size = 2.4, colour = "grey30") +
  geom_text(data = ann, aes(x = 98, y = .6, label = sprintf("failed resamples: %s / 2,000", prettyNum(failed, big.mark = ","))), hjust = 1, vjust = 0, size = 2.3, colour = "grey30", inherit.aes = FALSE) +
  facet_grid(cohort ~ contrast, labeller = label_wrap_gen(width = 45)) + scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(x = "Standardised risk of prolonged stay or in-hospital death, % (95% CI)", y = NULL) + TH + theme(strip.text = element_text(size = 7.5))
save_fig("Figure4", 9, 7.5, function() print(p4))
# ---------- 读取的文件清单 ----------
fs <- unique(unlist(SRC)); fs <- sub(paste0("^", LOCAL_DIR, "/U29_real/run1/"), "v3-real-r1 结果文件 derived_local/U29_real/run1/", fs, fixed = FALSE)
writeLines(c("# Figure 1–4 读取的文件（R/U25b_figures.R 自动生成）", "",
  "- **Figure 1：** git tags（v2-post-review-r1、u23-plan-r1、u26-real-r1、c0b-exposure-r3、v3-prereal-freeze-r2、v3-registered、v3-real-r1）；deviations.md（v1.1、v2.0 的 OSF 登记日期）；manuscript/flow_counts.md；output_safe/C0b_exposure_r3.md 第 2 节；output_safe/U3_vitaldb_cohort.md「主分析人群（结直肠 + 胃 + 胰腺）」表",
  "- **Figure 2：** M_C_item4.csv、M_R0_item4.csv、M_VDB_item4.csv（v3-real-r1）",
  "- **Figure 3：** C1_estimates.csv、C1_spec_exposure.csv（v3-real-r1）；方案 §4「R0 reference values」表",
  "- **Figure 4：** L_<C|R0|VDB>_<primary|secondary>_adjusted.csv（v3-real-r1）", "", "全部读取记录：", paste0("- ", fs)), file.path(OD, "figure_sources.md"), useBytes = TRUE)
message("figures written: ", paste(list.files(OD, "^Figure[0-9][.](png|pdf)$"), collapse = ", "))
