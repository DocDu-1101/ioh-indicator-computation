# ============================================================
# U25b V8c：正文（含摘要、要点、Table 2）中的每一个数字对应到结果文件的某一格 → output_safe/U25b_number_check.csv、output_safe/U25b_number_check.txt
#   做法：每条核对用结果文件中的值按正文的写法拼出一段预期文字（如「kappa 0.935–0.950」），在指定的节中查找；找到则这段文字中的数字记为「对上」并注明来源
#   常数（阈值、重抽次数等）另核对方案原文中有相应写法；日期取自 deviations.md；由结果推算的数字写明算法；图表编号记为「标签」
#   没有被任何核对覆盖的数字、以及预期文字找不到的核对，都计为对不上；对不上时只记录，不改正文
#   结果文件：v3-real-r1（derived_local/U29_real/run1）的汇总 CSV、U29b/U29c 报告、manuscript/tables_v4/Table1.csv、方案与 deviations.md；不读取任何行级数据（*_cases.csv 除外：只算 Table 1 已有的中位数）
#   output_safe 的规则：CSV 中人数与事件数取值 1–10 显示为 <11（核对本身用精确值）
# ============================================================
source("config.R")
RUN1 <- file.path(LOCAL_DIR, "U29_real", "run1")
rdc <- function(f) fread(file.path(RUN1, f), encoding = "UTF-8")
x <- readLines(file.path("manuscript", "manuscript_v4.md"), encoding = "UTF-8", warn = FALSE)
PR <- paste(readLines("protocol/OSF_protocol_v3.0_registration.md", encoding = "UTF-8", warn = FALSE), collapse = "\n")
DV <- readLines("deviations.md", encoding = "UTF-8", warn = FALSE)
# ---------- 正文分节 ----------
sec <- character(length(x)); cur <- ""; for (i in seq_along(x)) { if (grepl("^#+ ", x[i])) cur <- sub("^#+ ", "", x[i]); sec[i] <- cur }
SECS <- c(abs = "Abstract", kp = "Editor's key points", intro = "Introduction", eth = "Ethics and registration", data = "Data and cohorts", m1 = "Q1: the indicator under two sets of rules",
          m2 = "Q2: reclassification and outcome", m3 = "Q3: confirmatory hypotheses", res = "Results", r1 = "Q1: is the indicator measured consistently?", r2 = "Q2: do reclassified patients differ in outcome risk?",
          r3 = "Q3: do the findings reproduce?", disc = "Discussion", t2 = "Table 2")
stopifnot(all(SECS %in% sec))
TXT <- vapply(SECS, function(s) paste(gsub("<sup>[^<]*</sup>", "", x[sec == s & !grepl("^#+ ", x) & nzchar(x)]), collapse = "\n"), "")
NUMPAT <- "(?<![A-Za-z0-9./-])[−-]?(?:[0-9]{1,3}(?:,[0-9]{3})+|[0-9]+)(?:\\.[0-9]+)?(?![A-Za-z0-9])"
TOK <- rbindlist(lapply(names(TXT), function(k) { m <- gregexpr(NUMPAT, TXT[[k]], perl = TRUE)[[1]]; if (m[1] < 0) return(NULL)
  data.table(sec = k, start = as.integer(m), end = as.integer(m) + attr(m, "match.length") - 1L, tok = regmatches(TXT[[k]], list(m))[[1]]) }))
TOK[, `:=`(covered = FALSE, check = NA_character_, source = NA_character_, kind = NA_character_)]
# ---------- 结果文件 ----------
est <- rdc("C1_estimates.csv"); aic <- rdc("C1_aic.csv"); ev <- rdc("C1_evalues.csv"); spx <- rdc("C1_spec_exposure.csv"); e33 <- rdc("C1_excl33.csv")
P3 <- c("R0", "C", "VDB"); M <- function(p, f) rdc(sprintf("M_%s_%s.csv", p, f))
I1 <- setNames(lapply(P3, M, "item1"), P3); I2 <- setNames(lapply(P3, M, "item2"), P3); IP <- setNames(lapply(P3, M, "item3_paths"), P3); I4 <- setNames(lapply(P3, M, "item4"), P3)
I5 <- setNames(lapply(P3, M, "item5"), P3); MT <- setNames(lapply(P3, M, "meta"), P3); M6 <- rdc("M6_side_by_side.csv")
LA <- function(p, k) rdc(sprintf("L_%s_%s_adjusted.csv", p, k)); LO <- function(p, k) rdc(sprintf("L_%s_%s_flag_or.csv", p, k)); LD <- function(p, k) rdc(sprintf("L_%s_%s_describe.csv", p, k))
T1 <- fread(file.path("manuscript", "tables_v4", "Table1.csv"), encoding = "UTF-8")
C_ALL <- "引擎 >15 vs 规格 >15"; C_SEP <- "引擎 >15 vs 规格 >15（先各自沿用、再取较高值）"; C_EXC <- "引擎 >15 vs 规格 >15（排除规格时间窗内第一个有效 MAP <65 的病例）"
i1 <- function(p, cmp, sub, col) { r <- I1[[p]][比较 == cmp & 子集 == sub]; stopifnot(nrow(r) == 1); r[[col]] }
i2s <- function(p, col, st = 0) { r <- I2[[p]][比较 == sprintf("规格全分辨率 vs 五分钟中位数（起点 %d 分钟）", st)]; stopifnot(nrow(r) == 1); r[[col]] }
i4 <- function(p, rule, sub, col, b = ">15") { r <- I4[[p]][规则 == rule & 子集 == sub & 边界 == b]; stopifnot(nrow(r) == 1); r[[col]] }
la <- function(p, k, g, col) { r <- LA(p, k)[组 == g]; stopifnot(nrow(r) == 1); r[[col]] }
es <- function(h, col) { r <- est[hyp == h]; stopifnot(nrow(r) == 1); r[[col]] }
# ---------- 格式 ----------
rhu <- function(v, d) sign(v) * floor(abs(v) * 10^d + 0.5 + 1e-9) / 10^d                               # 四舍五入（.5 进位；R 的 sprintf 对恰好 .5 的值按「偶数」舍入，与正文的写法不同）
TIES <- character(0)                                                                               # 记录两种舍入结果不同的值（恰好 .5）
fd <- function(v, d) { a <- sprintf(paste0("%.", d, "f"), rhu(v, d)); b <- sprintf(paste0("%.", d, "f"), v); if (any(a != b)) TIES <<- unique(c(TIES, sprintf("%s（四舍五入）vs %s（sprintf）", a[a != b], b[a != b]))); a }
f0 <- function(v) fd(v, 0); f1 <- function(v) fd(v, 1); f2 <- function(v) fd(v, 2); f3 <- function(v) fd(v, 3); n_ <- function(v) format(v, big.mark = ",", trim = TRUE)
sg1 <- function(v) ifelse(v < 0, paste0("−", f1(abs(v))), f1(v))                                # 正文用 Unicode 负号
pp <- function(v) 100 * v                                                                           # 比例 → 百分点
# ---------- 核对表 ----------
CK <- list(); add <- function(id, s, phrase, source, kind = "result", support = NULL, count = FALSE) CK[[length(CK) + 1]] <<- list(id = id, sec = s, phrase = phrase, source = source, kind = kind, support = support, count = count)
cons <- function(id, s, phrase, support) add(id, s, phrase, paste("方案原文：", paste(support, collapse = "；")), "constant", support)
lab <- function(id, s, phrase) add(id, s, phrase, "图表或节的编号（不是数值）", "label")                    # phrase 为正则表达式
# 常数（每节可能出现多次，全部覆盖）
for (s in names(SECS)) { cons(paste0("c65_", s), s, "65 mmHg", "65 mmHg"); cons(paste0("c15m_", s), s, "15-minute", "15 minutes")
  cons(paste0("c15min_", s), s, "15 minutes", "15 minutes"); cons(paste0("c15cum_", s), s, "15 cumulative minutes", "15 minutes"); cons(paste0("c10min_", s), s, "10 minutes", "per 10 minutes")
  cons(paste0("c95_", s), s, "95% CI", "95%"); lab(paste0("fig_", s), s, "Figs?[.] [0-9]+"); lab(paste0("tab_", s), s, "Tables? [0-9]+") }
# 摘要
add("abs_n", "abs", sprintf("confirmation: %s major", n_(es("CH1", "n"))), "C1_estimates.csv｜CH1｜n"); add("abs_r0", "abs", sprintf("discovery: %s gastro", n_(MT$R0[[1]])), "M_R0_meta.csv｜病例")
add("abs_v", "abs", sprintf("VitalDB (%s resections", n_(MT$VDB[[1]])), "M_VDB_meta.csv｜病例")
kap <- sapply(P3, function(p) i1(p, C_ALL, "全部", "kappa")); add("abs_kappa", "abs", sprintf("kappa %s–%s", f3(min(kap)), f3(max(kap))), "M_<R0|C|VDB>_item1.csv｜引擎 >15 vs 规格 >15｜全部｜kappa（最小–最大）")
d2 <- sapply(P3, function(p) -pp(i2s(p, "net_diff"))); add("abs_d3", "abs", sprintf("by %s–%s percentage points", f1(min(d2)), f1(max(d2))), "M_<R0|C|VDB>_item2.csv｜起点 0｜net_diff（最小–最大，取负号）")
ord <- sapply(P3, function(p) pp((i1(p, C_SEP, "全部", "comp_flag") - i1(p, C_ALL, "全部", "comp_flag")) / i1(p, C_ALL, "全部", "n")))
add("abs_order", "abs", sprintf("lowered it by %s–%s points overall", f1(min(-ord)), f1(max(-ord))), "推算：M_<R0|C|VDB>_item1.csv 全部｜(先各自沿用的 comp_flag − 规格的 comp_flag) / n", "derived")
ind <- sapply(P3, function(p) pp(i4(p, "规格组合", "全部", "无法确定比例"))); add("abs_ind", "abs", sprintf("left %s%%–%s%% of cases", f0(min(ind)), f0(max(ind))), "M_<R0|C|VDB>_item4.csv｜规格组合｜全部｜>15｜无法确定比例（取整）")
add("abs_ch1", "abs", sprintf("(odds ratio %s, 95%% CI %s–%s)", f2(es("CH1", "or")), f2(es("CH1", "lo")), f2(es("CH1", "hi"))), "C1_estimates.csv｜CH1｜or, lo, hi")
add("abs_ch3a", "abs", sprintf("(%s, %s–%s)", f2(es("CH3a", "or")), f2(es("CH3a", "lo")), f2(es("CH3a", "hi"))), "C1_estimates.csv｜CH3a｜or, lo, hi")
add("abs_ch2", "abs", sprintf("(P = %s)", f3(es("CH2", "p"))), "C1_estimates.csv｜CH2｜p"); cons("abs_ge15", "abs", "≥15-minute", "15 minutes or more")
# 方法
add("eth_730", "eth", sprintf("discovery analysis in %s MOVER", n_(MT$R0[[1]])), "M_R0_meta.csv｜病例")
dd <- function(pat) { l <- grep(pat, DV, value = TRUE)[1]; d <- as.Date(sub("^[|] ([0-9-]{10}) .*$", "\\1", l)); format(d, "%-d %B %Y") }
od <- Sys.getlocale("LC_TIME"); invisible(Sys.setlocale("LC_TIME", "C"))
ddmy <- function(pat) { l <- grep(pat, DV, value = TRUE)[1]; d <- as.Date(sub("^[|] ([0-9-]{10}) .*$", "\\1", l)); paste(as.integer(format(d, "%d")), format(d, "%B %Y")) }
add("eth_d1", "eth", sprintf("osf.io/4dp58, %s", ddmy("osf.io/4dp58（")), "deviations.md｜v1.1 登记行的日期", "date"); add("eth_d2", "eth", sprintf("osf.io/dujma, %s", ddmy("方案 v2.0 已于")), "deviations.md｜v2.0 登记行的日期", "date")
add("eth_d3", "eth", sprintf("(version 3.0) was registered on %s", ddmy("U29：OSF v3.0 登记记录")), "deviations.md｜v3.0 登记记录行的日期；方案文件名 v3.0", "date")
invisible(Sys.setlocale("LC_TIME", od))
n33 <- e33[hyp == "CH1"]$n; add("eth_33", "eth", sprintf("and %d patients in an unrelated", es("CH1", "n") - n33), "推算：C1_estimates.csv CH1 n − C1_excl33.csv CH1 n", "derived")
cons("data_10_50", "data", "fewer than 10 readings or coverage below 50%", c("10", "50%")); add("data_730", "data", sprintf("comprised %s adults", n_(MT$R0[[1]])), "M_R0_meta.csv｜病例")
ncc <- sum(LA("VDB", "primary")$n); add("data_vdb", "data", sprintf("(n = %s; %s with complete covariates)", n_(MT$VDB[[1]]), n_(ncc)), "M_VDB_meta.csv｜病例；L_VDB_primary_adjusted.csv｜n 之和")
cons("data_art10", "data", "at least 10 valid arterial records", "at least 10")
cons("m1_200", "m1", "outside 20–200 mmHg", "20–200 mmHg"); cons("m1_c15", "m1", "for up to 15 minutes", "15 minutes"); cons("m1_c5", "m1", "for up to 5 minutes", "5 minutes")
cons("m1_fail", "m1", "exceed 15 (at least 15 as sensitivity)", c("15 minutes", "≥15")); cons("m1_222", "m1", "2 × 2 × 2", "2 × 2 × 2 = 8 combinations")
cons("m1_lim", "m1", "(15 or 5 minutes)", c("5 or 15 minutes")); cons("m1_5res", "m1", "5-minute resolution", "5-minute"); cons("m1_240", "m1", "at least 240 seconds", "240 seconds")
cons("m1_H", "m1", "if H exceeded 15, not flagged regardless if H + U was at most 15", c("H > 15", "H + U ≤ 15")); cons("m1_boot", "m1", "95% confidence interval (CI; 2,000 resamples)", "2,000")
cons("m2_boot", "m2", "2,000-resample", "2,000"); cons("m2_40", "m2", "at least 40 patients and 10 events", "at least 40 patients and at least 10 O1 events")
cons("m3_ge15", "m3", "indicator of 15 minutes or more", "15 minutes or more"); cons("m3_alpha", "m3", "α of 0.05", "0.05"); cons("m3_19", "m3", "full set of 19 covariate degrees", "19")
cons("m3_200", "m3", "at least 200 events", "200"); cons("m3_8", "m3", "8 degrees of freedom) with 45–199 events", c("(8 df)", "45 to 199 events: core set")); cons("m3_ci1", "m3", "a CI including 1 was read", "includes 1")
add("m3_33", "m3", sprintf("exclusion of the %d screened", es("CH1", "n") - n33), "推算：C1_estimates.csv CH1 n − C1_excl33.csv CH1 n", "derived")
# 结果：开头一段
fem <- T1[trimws(Characteristic) == "Female"][[2]]
add("res_1", "res", sprintf("comprised %s patients, of whom %s", n_(es("CH1", "n")), sub("^([0-9,]+) \\(([0-9.]+)\\)$", "\\1 (\\2%)", fem)), "C1_estimates.csv｜CH1｜n；manuscript/tables_v4/Table1.csv｜Female")
add("res_art", "res", sprintf("%s (%s%%) had an arterial line", n_(MT$C[[3]]), f1(100 * MT$C[[3]] / MT$C[[1]])), "M_C_meta.csv｜动脉线 / 病例")
eh <- T1[trimws(Characteristic) == "Cumulative minutes with MAP <65 mmHg (engine)"][[2]]; m3 <- as.integer(regmatches(eh, gregexpr("[0-9]+", eh))[[1]])
add("res_min", "res", sprintf("was %d minutes (interquartile range %d–%d)", m3[1], m3[2], m3[3]), "manuscript/tables_v4/Table1.csv｜引擎累计分钟（由 v3-real-r1 的 M_C_cases.csv 算出）")
oc <- function(h) c(es(h, "events"), es(h, "n"))
add("res_o", "res", sprintf("O1 occurred in %d patients (%s%%), O2 in %d of %s survivors (%s%%), O3 in %d (%s%%) and O4 in %d (%s%%)", oc("CH1")[1], f1(100 * oc("CH1")[1] / oc("CH1")[2]), oc("CH3a")[1], n_(oc("CH3a")[2]),
    f1(100 * oc("CH3a")[1] / oc("CH3a")[2]), oc("CH3b")[1], f1(100 * oc("CH3b")[1] / oc("CH3b")[2]), oc("O4")[1], f1(100 * oc("O4")[1] / oc("O4")[2])), "C1_estimates.csv｜CH1、CH3a、CH3b、O4｜events / n")
# 结果 Q1
add("r1_c", "r1", sprintf("%d cases flagged by the engine were not flagged under the specification and %d the other way round (kappa %s)", i1("C", C_ALL, "全部", "flag_to_not"), i1("C", C_ALL, "全部", "not_to_flag"), f3(i1("C", C_ALL, "全部", "kappa"))),
    "M_C_item1.csv｜引擎 >15 vs 规格 >15｜全部｜flag_to_not, not_to_flag, kappa", count = TRUE)
low <- function(p, cmp = C_ALL, sub = "全部") c(-pp(i1(p, cmp, sub, "net_diff")), -pp(i1(p, cmp, sub, "net_hi")), -pp(i1(p, cmp, sub, "net_lo")))
v <- low("C"); add("r1_net_c", "r1", sprintf("was %s percentage points lower (95%% CI %s–%s)", f1(v[1]), f1(v[2]), f1(v[3])), "M_C_item1.csv｜引擎 >15 vs 规格 >15｜全部｜−net_diff, −net_hi, −net_lo（×100）")
v <- low("R0"); add("r1_net_r0", "r1", sprintf("against %s (%s to %s) in the discovery", f1(v[1]), sg1(v[2] / 1), f1(v[3])), "M_R0_item1.csv｜同上")
v <- low("VDB"); add("r1_net_v", "r1", sprintf("and %s (%s–%s) in VitalDB", f1(v[1]), f1(v[2]), f1(v[3])), "M_VDB_item1.csv｜同上")
ex <- sapply(c("C", "R0", "VDB"), function(p) -pp(i1(p, C_EXC, "全部", "net_diff"))); add("r1_exc", "r1", sprintf("gave differences of %s, %s and %s points", f1(ex[1]), f1(ex[2]), f1(ex[3])), "M_<C|R0|VDB>_item1.csv｜排除第一个有效 MAP <65｜全部｜−net_diff")
add("r1_d3", "r1", sprintf("by %s points in the confirmation cohort (95%% CI %s–%s), %s in the discovery cohort and %s in VitalDB", f1(-pp(i2s("C", "net_diff"))), f1(-pp(i2s("C", "net_hi"))), f1(-pp(i2s("C", "net_lo"))),
    f1(-pp(i2s("R0", "net_diff"))), f1(-pp(i2s("VDB", "net_diff")))), "M_<C|R0|VDB>_item2.csv｜起点 0｜−net_diff；C 的 −net_hi、−net_lo")
alls <- unlist(lapply(P3, function(p) -pp(I2[[p]]$net_diff))); add("r1_d3r", "r1", sprintf("(%s–%s across all starts and cohorts)", f1(min(alls)), f1(max(alls))), "M_<R0|C|VDB>_item2.csv｜五个起点｜−net_diff（最小–最大）")
pth <- function(pat) unlist(lapply(P3, function(p) setNames(pp(IP[[p]][grepl(pat, 比较)]$net_diff), rep(p, sum(grepl(pat, IP[[p]]$比较))))))
res_p <- pth("_0 → f_.*_full$"); mv <- abs(res_p[names(res_p) != "VDB"]); vv <- abs(res_p[names(res_p) == "VDB"])
add("r1_res", "r1", sprintf("resolution changed the proportion by %s–%s points in MOVER and %s–%s in VitalDB", f1(min(mv)), f1(max(mv)), f1(min(vv)), f1(max(vv))), "M_<R0|C|VDB>_item3_paths.csv｜f_*_*_0 → f_*_*_full｜net_diff")
src0 <- abs(pth("^f_eng_[0-9]+_0 → f_spec_[0-9]+_0$")); srcf <- abs(pth("^f_eng_[0-9]+_full → f_spec_[0-9]+_full$"))
add("r1_src", "r1", sprintf("the source rule changed it by %s–%s points with five-minute medians but by at most %s at full resolution", f1(min(src0)), f1(max(src0)), f1(max(srcf))), "M_<R0|C|VDB>_item3_paths.csv｜f_eng → f_spec（五分钟中位数 / 全分辨率）｜net_diff")
car <- abs(pth("^f_([a-z]+)_5_([a-z0-9]+) → f_\\1_15_\\2$")); add("r1_car", "r1", sprintf("the carry-forward limit by at most %s", f1(max(car))), "M_<R0|C|VDB>_item3_paths.csv｜沿用 5 → 15｜net_diff（最大绝对值）")
separt <- -pp((i1("C", C_SEP, "动脉线", "comp_flag") - i1("C", C_ALL, "动脉线", "comp_flag")) / i1("C", C_ALL, "动脉线", "n"))
add("r1_ord", "r1", sprintf("flagged %s points fewer than combining them first in the confirmation cohort (%s–%s across cohorts) and %s points fewer", f1(-ord[["C"]]), f1(min(-ord)), f1(max(-ord)), f1(separt)),
    "推算：M_<R0|C|VDB>_item1.csv｜(先各自沿用的 comp_flag − 规格的 comp_flag) / n；C 的动脉线同理", "derived")
add("r1_ind", "r1", sprintf("Under the specification, %s%% of confirmation-cohort cases were indeterminate (%s%% and %s%% in the discovery cohort and VitalDB)", f1(ind[["C"]]), f1(ind[["R0"]]), f1(ind[["VDB"]])), "M_<C|R0|VDB>_item4.csv｜规格组合｜全部｜>15｜无法确定比例")
add("r1_rng", "r1", sprintf("anywhere from %s%% to %s%%", f1(pp(i4("C", "规格组合", "全部", "标记比例下限"))), f1(pp(i4("C", "规格组合", "全部", "标记比例上限")))), "M_C_item4.csv｜规格组合｜全部｜>15｜标记比例下限、上限")
add("r1_eng", "r1", sprintf("Under the engine, %s%% were indeterminate, including %s%% of arterial-line cases", f1(pp(i4("C", "引擎组合", "全部", "无法确定比例"))), f1(pp(i4("C", "引擎组合", "动脉线", "无法确定比例")))), "M_C_item4.csv｜引擎组合｜全部、动脉线｜>15｜无法确定比例")
add("r1_fac", "r1", sprintf("%s%% were indeterminate with the invasive source preferred and %s%% with the higher of two values", f1(pp(i4("C", "f_eng_15_full", "动脉线", "无法确定比例"))), f1(pp(i4("C", "f_spec_15_full", "动脉线", "无法确定比例")))),
    "M_C_item4.csv｜f_eng_15_full、f_spec_15_full（全分辨率、沿用 15 分钟，只改来源规则）｜动脉线｜>15｜无法确定比例")
# 结果 Q2
add("r2_37", "r2", sprintf("of the %d flagged only by the engine, %d had 10–20 engine minutes", i1("C", C_ALL, "全部", "flag_to_not"), i1("C", C_ALL, "全部", "near_flag_to_not")), "M_C_item1.csv｜引擎 >15 vs 规格 >15｜全部｜flag_to_not、near_flag_to_not；10–20 为 reclass() 中的定义")
cons("r2_40", "r2", "below the 40-patient minimum", "40")
add("r2_risk", "r2", sprintf("(%s%% vs %s%%)", f1(pp(la("C", "primary", "一致标记", "标准化风险"))), f1(pp(la("C", "primary", "一致未标记", "标准化风险")))), "L_C_primary_adjusted.csv｜一致标记、一致未标记｜标准化风险")
add("r2_488", "r2", sprintf("(%s vs %s)", n_(i1("C", C_ALL, "全部", "comp_flag")), n_(i1("C", C_ALL, "全部", "ref_flag"))), "M_C_item1.csv｜引擎 >15 vs 规格 >15｜全部｜comp_flag、ref_flag")
o <- LO("C", "primary"); add("r2_or", "r2", sprintf("(ratio of ORs %s, %s–%s)", f2(o$OR_比), f2(o$OR_比_lo), f2(o$OR_比_hi)), "L_C_primary_flag_or.csv｜OR_比、lo、hi")
add("r2_spx", "r2", sprintf("1.%s, %s–%s, vs %s)", substring(f2(spx[hyp == "CH1"]$or), 3), f2(spx[hyp == "CH1"]$lo), f2(spx[hyp == "CH1"]$hi), f2(es("CH1", "or"))), "C1_spec_exposure.csv｜CH1｜or、lo、hi；C1_estimates.csv｜CH1｜or")
dsc <- LD("C", "secondary"); mm <- as.numeric(sub(" .*$", "", dsc[grp == "只在参照规则下标记"][["最低一分钟 MAP（参照规则）"]]))
add("r2_65", "r2", sprintf("Of the %d arterial-line patients flagged at full resolution but not after five-minute processing, %d had 10–20 engine minutes and their median lowest MAP was %s mmHg", i2s("C", "flag_to_not"), i2s("C", "near_flag_to_not"), f0(mm)),
    "M_C_item2.csv｜起点 0｜flag_to_not、near_flag_to_not；L_C_secondary_describe.csv｜只在参照规则下标记｜最低一分钟 MAP 中位数")
add("r2_sec", "r2", sprintf("(%s%%, %s–%s%%) was nearer that of concordantly flagged (%s%%) than of concordantly unflagged patients (%s%%)", f1(pp(la("C", "secondary", "只在参照规则下标记", "标准化风险"))), f1(pp(la("C", "secondary", "只在参照规则下标记", "lo"))),
    f1(pp(la("C", "secondary", "只在参照规则下标记", "hi"))), f1(pp(la("C", "secondary", "一致标记", "标准化风险"))), f1(pp(la("C", "secondary", "一致未标记", "标准化风险")))), "L_C_secondary_adjusted.csv｜三组｜标准化风险、lo、hi")
# 结果 Q3
add("r3_ch1", "r3", sprintf("(OR %s, 95%% CI %s–%s; P < 0.001", f2(es("CH1", "or")), f2(es("CH1", "lo")), f2(es("CH1", "hi"))), "C1_estimates.csv｜CH1｜or、lo、hi、p（< 0.001）")
stopifnot(es("CH1", "p") < 0.001)
add("r3_ch3a", "r3", sprintf("(O2: %s, %s–%s; P = %s)", f2(es("CH3a", "or")), f2(es("CH3a", "lo")), f2(es("CH3a", "hi")), f3(es("CH3a", "p"))), "C1_estimates.csv｜CH3a｜or、lo、hi、p")
add("r3_ch2", "r3", sprintf("(%s per 10 minutes, %s–%s; likelihood-ratio P = %s)", f2(es("CH2", "or")), f2(es("CH2", "lo")), f2(es("CH2", "hi")), f3(es("CH2", "p"))), "C1_estimates.csv｜CH2｜or、lo、hi、p")
add("r3_33", "r3", sprintf("after excluding the %d screened patients, P was %s", es("CH1", "n") - n33, f3(e33[hyp == "CH2"]$p)), "C1_excl33.csv｜CH2｜p；33 = CH1 n 之差")
add("r3_ch3b", "r3", sprintf("O3 had %d events, fewer than the 45 required (planning rate 3.5%%, observed %s%%); its exploratory estimate was %s (%s–%s)", es("CH3b", "events"), f1(100 * es("CH3b", "events") / es("CH3b", "n")), f2(es("CH3b", "or")), f2(es("CH3b", "lo")), f2(es("CH3b", "hi"))),
    "C1_estimates.csv｜CH3b｜events、n、or、lo、hi；45 与规划值 3.5% 取自方案 §4", support = c("45", "3.5%"))
cr <- function(h) sprintf("%s (%s–%s)", f2(es(h, "compat_ratio")), f2(es(h, "compat_lo")), f2(es(h, "compat_hi")))
add("r3_cr", "r3", sprintf("were %s for CH1, %s for CH2 and %s for CH3a", cr("CH1"), cr("CH2"), cr("CH3a")), "C1_estimates.csv｜CH1、CH2、CH3a｜compat_ratio、lo、hi")
add("r3_aic", "r3", sprintf("indicator (ΔAIC %s) but could not be distinguished from the ≥15-minute indicator (ΔAIC %s)", f1(aic[indicator == "i15gt"]$delta_aic), f1(aic[indicator == "i15"]$delta_aic)), "C1_aic.csv｜i15gt、i15｜delta_aic")
cons("r3_r0aic", "r3", "(ΔAIC 10.6)", "ΔAIC +10.6"); cons("r3_ge15", "r3", "≥15-minute", "15 minutes or more"); cons("r3_gt15", "r3", ">15-minute", "more than 15")
add("r3_ev", "r3", sprintf("E-values were %s (confidence limit %s) for O1 and %s (%s) for O2", f2(ev[outcome == "O1"]$e_point), f2(ev[outcome == "O1"]$e_ci), f2(ev[outcome == "O2"]$e_point), f2(ev[outcome == "O2"]$e_ci)), "C1_evalues.csv｜O1、O2｜e_point、e_ci")
ndir <- sum(!M6$R0与VitalDB方向相同) + sum(!M6$C与VitalDB方向相同)
nd <- rbindlist(lapply(P3, function(p) rbindlist(lapply(c("item1", "item2", "item3_vs_spec", "item3_paths"), function(f) M(p, f)[, .(项 = f, 比较, 子集, 人群 = p, nd = net_diff)]))))
ndw <- dcast(nd, 项 + 比较 + 子集 ~ 人群, value.var = "nd"); X6 <- merge(M6[, .(项, 比较, 子集, a = R0与VitalDB方向相同, b = C与VitalDB方向相同)], ndw, by = c("项", "比较", "子集"))
rev_ <- rbind(X6[a == FALSE & R0 != 0 & VDB != 0, .(x = R0, y = VDB)], X6[b == FALSE & C != 0 & VDB != 0, .(x = C, y = VDB)])
add("r3_m6", "r3", sprintf("Each of %d rule comparisons was made for both MOVER cohorts against VitalDB; the direction of change differed in %d of these %d pairs", nrow(M6), ndir, 2 * nrow(M6)), "M6_side_by_side.csv｜行数、两列「方向相同」为否的个数")
add("r3_rev", "r3", sprintf("all within %s points", f1(pp(max(abs(c(rev_$x, rev_$y)))))), "推算：M_<R0|C|VDB>_item*.csv 的精确净差｜两边都不为 0、方向相反的 6 处中估计值的最大绝对值（U29b B5）", "derived")
rg <- function(p) range(-pp(I2[[p]]$net_diff)); add("r3_d3", "r3", sprintf("smaller in VitalDB (%s–%s points) than in both MOVER cohorts (%s–%s and %s–%s)", f1(rg("VDB")[1]), f1(rg("VDB")[2]), f1(rg("R0")[1]), f1(rg("R0")[2]), f1(rg("C")[1]), f1(rg("C")[2])),
    "M_<VDB|R0|C>_item2.csv｜五个起点｜−net_diff（最小–最大）")
add("r3_post", "r3", sprintf("were %s%% and %s%% in the discovery cohort and %s%% and %s%% in VitalDB", f1(pp(la("R0", "primary", "一致标记", "标准化风险"))), f1(pp(la("R0", "primary", "一致未标记", "标准化风险"))),
    f1(pp(la("VDB", "primary", "一致标记", "标准化风险"))), f1(pp(la("VDB", "primary", "一致未标记", "标准化风险")))), "L_<R0|VDB>_primary_adjusted.csv｜一致标记、一致未标记｜标准化风险")
add("r3_v52", "r3", sprintf("(n = %d, %d events) had a lower risk (%s%%, %s–%s%%) than both concordant groups (%s%% and %s%%)", la("VDB", "secondary", "只在参照规则下标记", "n"), la("VDB", "secondary", "只在参照规则下标记", "事件"),
    f1(pp(la("VDB", "secondary", "只在参照规则下标记", "标准化风险"))), f1(pp(la("VDB", "secondary", "只在参照规则下标记", "lo"))), f1(pp(la("VDB", "secondary", "只在参照规则下标记", "hi"))),
    f1(pp(la("VDB", "secondary", "一致未标记", "标准化风险"))), f1(pp(la("VDB", "secondary", "一致标记", "标准化风险")))), "L_VDB_secondary_adjusted.csv｜三组｜n、事件、标准化风险、lo、hi")
vf <- max(LA("VDB", "primary")$bootstrap_failed, LA("VDB", "secondary")$bootstrap_failed)
add("r3_fail", "r3", sprintf("Up to %s%% of VitalDB resamples", f0(100 * vf / 2000)), "L_VDB_<primary|secondary>_adjusted.csv｜bootstrap_failed 的最大值 / 2,000（取整）")
# 讨论
add("d_d3", "disc", sprintf("by %s–%s points in arterial-line cases", f0(min(d2)), f0(max(d2))), "M_<R0|C|VDB>_item2.csv｜起点 0｜−net_diff（取整）")
add("d_ord", "disc", sprintf("by about %s–%s points overall", f0(min(-ord)), f0(max(-ord))), "推算：同 abs_order（取整）", "derived")
allc <- sapply(P3, function(p) pp((i2s(p, "flag_to_not") - i2s(p, "not_to_flag")) / MT[[p]][[1]]))
add("d_all", "disc", sprintf("change that percentage by %s–%s points, and the order of combining sources by %s–%s points", f1(min(allc)), f1(max(allc)), f1(min(-ord)), f1(max(-ord))),
    "推算：M_<R0|C|VDB>_item2.csv 起点 0（flag_to_not − not_to_flag）/ M_<p>_meta.csv 病例；顺序同 abs_order", "derived")
add("d_46", "disc", sprintf("median lowest MAP of %s mmHg", f0(mm)), "L_C_secondary_describe.csv｜只在参照规则下标记｜最低一分钟 MAP 中位数")
add("d_ev", "disc", sprintf("E-values were about %s–%s", f1(ev[outcome == "O1"]$e_point), f1(ev[outcome == "O2"]$e_point)), "C1_evalues.csv｜O1、O2｜e_point（一位小数）")
# Table 2
t2n <- function(p) MT[[p]][[1]]
add("t2_hdr", "t2", sprintf("Confirmation cohort (MOVER, n = %s) | Discovery cohort (MOVER, n = %s) | VitalDB (n = %s)", n_(t2n("C")), n_(t2n("R0")), n_(t2n("VDB"))), "M_<C|R0|VDB>_meta.csv｜病例")
row3 <- function(f) paste(vapply(c("C", "R0", "VDB"), f, ""), collapse = " | ")
add("t2_flag", "t2", paste("| Flagged, engine / specification, n |", row3(function(p) sprintf("%s / %s", n_(i1(p, C_ALL, "全部", "ref_flag")), n_(i1(p, C_ALL, "全部", "comp_flag"))))), "M_<p>_item1.csv｜引擎 >15 vs 规格 >15｜全部｜ref_flag、comp_flag")
add("t2_re", "t2", paste("| Flagged → not / not → flagged, n |", row3(function(p) sprintf("%d / %d", i1(p, C_ALL, "全部", "flag_to_not"), i1(p, C_ALL, "全部", "not_to_flag")))), "M_<p>_item1.csv｜全部｜flag_to_not、not_to_flag", count = TRUE)
netci <- function(p, cmp, sub = "全部") sprintf("%s (%s to %s)", sg1(pp(i1(p, cmp, sub, "net_diff"))), sg1(pp(i1(p, cmp, sub, "net_lo"))), sg1(pp(i1(p, cmp, sub, "net_hi"))))
add("t2_net", "t2", paste("| Net difference, percentage points (95% CI) |", row3(function(p) netci(p, C_ALL))), "M_<p>_item1.csv｜引擎 >15 vs 规格 >15｜全部｜net_diff、net_lo、net_hi（×100）")
add("t2_kap", "t2", paste("| Kappa |", row3(function(p) f3(i1(p, C_ALL, "全部", "kappa")))), "M_<p>_item1.csv｜全部｜kappa")
add("t2_sep", "t2", paste("net difference (95% CI) |", row3(function(p) netci(p, C_SEP))), "M_<p>_item1.csv｜先各自沿用、再取较高值｜全部｜net_diff、net_lo、net_hi")
sepd <- function(p, sub) sg1(pp((i1(p, C_SEP, sub, "comp_flag") - i1(p, C_ALL, sub, "comp_flag")) / i1(p, C_ALL, sub, "n")))
add("t2_ord", "t2", paste("all / arterial line |", row3(function(p) sprintf("%s / %s", sepd(p, "全部"), sepd(p, "动脉线")))), "推算：M_<p>_item1.csv｜(先各自沿用 comp_flag − 规格 comp_flag) / n｜全部、动脉线", "derived")
add("t2_n", "t2", paste("| **Five-minute medians, arterial-line cases** |", row3(function(p) sprintf("n = %s", n_(i2s(p, "n"))))), "M_<p>_item2.csv｜起点 0｜n")
add("t2_fl", "t2", paste("| Flagged, full resolution → medians, % |", row3(function(p) sprintf("%s → %s", f1(100 * i2s(p, "ref_flag") / i2s(p, "n")), f1(100 * i2s(p, "comp_flag") / i2s(p, "n"))))), "M_<p>_item2.csv｜起点 0｜ref_flag、comp_flag / n")
add("t2_d3", "t2", paste("| Net difference, first window start (95% CI) |", row3(function(p) sprintf("%s (%s to %s)", sg1(pp(i2s(p, "net_diff"))), sg1(pp(i2s(p, "net_lo"))), sg1(pp(i2s(p, "net_hi")))))), "M_<p>_item2.csv｜起点 0｜net_diff、net_lo、net_hi")
add("t2_rg", "t2", paste("| Range over five window starts |", row3(function(p) sprintf("%s to %s", sg1(max(pp(I2[[p]]$net_diff))), sg1(min(pp(I2[[p]]$net_diff)))))), "M_<p>_item2.csv｜五个起点｜net_diff（最大到最小）")
add("t2_k3", "t2", paste("| Kappa (first window start) |", row3(function(p) f3(i2s(p, "kappa")))), "M_<p>_item2.csv｜起点 0｜kappa")
add("t2_ie", "t2", paste("| Engine, all / arterial line |", row3(function(p) sprintf("%s / %s", f1(pp(i4(p, "引擎组合", "全部", "无法确定比例"))), f1(pp(i4(p, "引擎组合", "动脉线", "无法确定比例")))))), "M_<p>_item4.csv｜引擎组合｜全部、动脉线｜>15｜无法确定比例")
add("t2_is", "t2", paste("| Specification, all / arterial line / other |", row3(function(p) sprintf("%s / %s / %s", f1(pp(i4(p, "规格组合", "全部", "无法确定比例"))), f1(pp(i4(p, "规格组合", "动脉线", "无法确定比例"))), f1(pp(i4(p, "规格组合", "其他", "无法确定比例")))))),
    "M_<p>_item4.csv｜规格组合｜全部、动脉线、其他｜>15｜无法确定比例")
add("t2_pf", "t2", paste("| Possible flagged proportion under the specification, % |", row3(function(p) sprintf("%s–%s", f1(pp(i4(p, "规格组合", "全部", "标记比例下限"))), f1(pp(i4(p, "规格组合", "全部", "标记比例上限")))))), "M_<p>_item4.csv｜规格组合｜全部｜>15｜标记比例下限、上限")
add("t2_mod", "t2", paste("| Arterial line / other |", row3(function(p) sprintf("%s / %s", f1(pp(I5[[p]][监测方式 == "动脉线"]$比例_gt15)), f1(pp(I5[[p]][监测方式 == "其他"]$比例_gt15))))), "M_<p>_item5.csv｜动脉线、其他｜比例_gt15")
cons("t2_gt15", "t2", ">15 min", "more than 15"); cons("t2_fn", "t2", "5-minute carry-forward; failure >15 minutes", c("5 minutes", "exceed 15")); cons("t2_fn2", "t2", "15-minute carry-forward", "15 minutes")
cons("t2_fn3", "t2", "neither H > 15 nor H + U ≤ 15", c("H > 15", "H + U ≤ 15")); cons("t2_fn4", "t2", "CIs from 2,000 patient-level bootstrap", "2,000")
# ---------- 运行核对 ----------
RES <- rbindlist(lapply(CK, function(k) { t <- TXT[[k$sec]]; m <- gregexpr(k$phrase, t, fixed = k$kind != "label", perl = k$kind == "label")[[1]]; pos <- as.integer(m); found <- pos[1] > 0
  sup_ok <- if (is.null(k$support)) NA else all(vapply(k$support, function(s) grepl(s, PR, fixed = TRUE), TRUE))
  if (found) for (q in seq_along(pos)) { st <- pos[q]; en <- st + attr(m, "match.length")[q] - 1; TOK[sec == k$sec & start >= st & end <= en & !covered, `:=`(covered = TRUE, check = k$id, source = k$source, kind = k$kind)] }
  data.table(check = k$id, sec = k$sec, kind = k$kind, found = found, support_ok = sup_ok, count = k$count, phrase = k$phrase, source = k$source) }))
# 必须找到的：结果、推算、日期类核对；常数与标签类只在出现时覆盖
need <- RES[kind %in% c("result", "derived", "date")]
bad_ck <- need[found == FALSE]; bad_sup <- RES[found == TRUE & support_ok %in% FALSE]
unc <- TOK[covered == FALSE]
TOK[, status := fifelse(covered, "对上", "没有对应")]
# output_safe 的规则：计数类核对中 1–10 的数显示为 <11
cnt_ck <- RES[count == TRUE]$check
TOK[, tok_out := fifelse(check %in% cnt_ck & grepl("^[0-9]+$", tok) & suppressWarnings(as.integer(tok)) %in% 1:10, "<11", tok)]
fwrite(TOK[, .(section = SECS[sec], number = tok_out, status, kind, check, source)], file.path(OUT_DIR, "U25b_number_check.csv"))
fwrite(RES[, .(check, section = SECS[sec], kind, found, support_ok, source)], file.path(OUT_DIR, "U25b_number_check_checks.csv"))
mis <- rbind(bad_ck[, .(what = "预期文字在正文中找不到", check, sec = SECS[sec], phrase)], bad_sup[, .(what = "常数在方案原文中找不到", check, sec = SECS[sec], phrase)],
             unc[, .(what = "数字没有对应的核对", check = NA_character_, sec = SECS[sec], phrase = tok)])
CKF <- c(file.path("manuscript", "manuscript_v4.md"), file.path("manuscript", "tables_v4", "Table1.csv"), "protocol/OSF_protocol_v3.0_registration.md", "deviations.md")   # 报告末尾记录 MD5，供 99_verify 的 V8c 确认核对的是当前版本
writeLines(c(sprintf("V8c 正文数字核对（%s）：数字 %d 个；对上 %d 个；没有对应 %d 个；预期文字找不到 %d 条；常数在方案中找不到 %d 条", format(Sys.time(), "%Y-%m-%d %H:%M"), nrow(TOK), sum(TOK$covered), nrow(unc), nrow(bad_ck), nrow(bad_sup)),
             sprintf("对不上的个数：%d", nrow(mis)), sprintf("舍入：四舍五入（.5 进位）；与 R 的 sprintf 结果不同的值 %d 个%s", length(TIES), if (length(TIES)) paste0("：", paste(TIES, collapse = "；")) else ""), if (nrow(mis)) sprintf("- [%s] %s｜%s｜%s", mis$what, mis$sec, mis$check, substr(mis$phrase, 1, 220)), "", sprintf("结论：%s", if (nrow(mis) == 0) "PASS" else "FAIL"), "", "被核对文件：", sprintf("MD5 %s %s", unname(tools::md5sum(CKF)), CKF)),
           file.path(OUT_DIR, "U25b_number_check.txt"), useBytes = TRUE)
message(sprintf("numbers %d; matched %d; uncovered %d; phrase not found %d; constant unsupported %d", nrow(TOK), sum(TOK$covered), nrow(unc), nrow(bad_ck), nrow(bad_sup)))
