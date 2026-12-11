# ============================================================
# U25b 补充材料 v4（重组方案第 4 节的 S1–S12 编号；U25b 指令第 4 步）→ manuscript/supplement_v4.md；新旧编号对照 → manuscript/_supp_parts/numbering_map.csv
#   S1 偏离记录（旧 S1 的摘要 + deviations.md 全部条目）；S2 STROBE / RECORD 清单（按 v4 正文重新标注位置）；S3 研究历史与完整性措施（只汇编事实）
#   S4 发现队列与此前的分析：ms-draft-v3a 正文的 Methods（Study population 至 Missing data and software）与 Results 原样移入，原表 2–4、原图 2–5 改为补充表图；
#      旧补充 S3–S6、S10 与旧补充图 S1–S5 一并放在 S4
#   S5 v1.1、v2.0 登记的模块（旧 S11、S13–S16 与旧补充图 S6–S8）；S6 旧 S17–S21；S7–S9 v3-real-r1 的结果（U29，精确计数）与 U29b、U29c；S10 附录 D；
#   S11 旧 S22、S23；S12–S14 旧 S7–S9（编码、数据完整性、字段）
#   移入的旧文字只改标题和编号：旧的补充节号、补充表号、补充图号与原表 2–4、原图 2–5 按对照表统一改为新编号（先换成占位符再替换，避免连锁替换）；代码块不改
#   中文报告（S1 的偏离记录、S7–S9）只把章节标题、加粗小标题和表头译成英文，其余照原文（指令第 4 步）；数字不改
#   不读取任何行级数据
# ============================================================
source("config.R")
MS <- "manuscript"; PP <- file.path(MS, "_supp_parts"); dir.create(PP, showWarnings = FALSE)
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v3a", "--", "manuscript/manuscript.md", "manuscript/supplement.md")) == 0)   # 移入的是 ms-draft-v3a 的原文
v3m <- rd(file.path(MS, "manuscript.md")); v3s <- rd(file.path(MS, "supplement.md"))
# ---------- 取段落 ----------
incode <- function(x) cumsum(grepl("^```", x)) %% 2 == 1 | grepl("^```", x)              # 代码块内的行（含围栏）
hl <- function(x) { m <- regexpr("^#+ ", x); k <- as.integer(ifelse(m > 0, attr(m, "match.length") - 1L, 0L)); k[incode(x)] <- 0L; k }   # 标题级别（不是标题、或在代码块内为 0）
block <- function(lines, head, include_head = FALSE) {            # 从标题行到下一个同级或更高级标题之前
  k <- hl(lines); i <- which(startsWith(lines, head) & k > 0); stopifnot(length(i) == 1); lv <- k[i]; j <- i + 1
  while (j <= length(lines) && !(k[j] > 0 && k[j] <= lv)) j <- j + 1
  lines[(if (include_head) i else i + 1):(j - 1)] }
demote <- function(x, by = 1) { k <- hl(x); x[k > 0] <- paste0(strrep("#", by), x[k > 0]); x }
trim_blank <- function(x) { while (length(x) && !nzchar(trimws(x[1]))) x <- x[-1]; while (length(x) && !nzchar(trimws(x[length(x)]))) x <- x[-length(x)]; x }
# ---------- 旧内容（legacy） ----------
mi <- which(v3m == "### Study population")[1]; ri <- which(v3m == "## Results"); di <- which(v3m == "## Discussion"); stopifnot(length(mi) == 1, length(ri) == 1, length(di) == 1, mi < ri, ri < di)
L <- list()
L$m_methods <- list(sec = "S4.1", x = demote(v3m[mi:(ri - 1)]))
L$m_results <- list(sec = "S4.2", x = demote(v3m[(ri + 1):(di - 1)]))
OLD <- function(k) block(v3s, sprintf("## S%d.", k))
L$s1 <- list(sec = "S1.1", x = OLD(1))
sel <- rd(file.path(MS, "TableS_selection.md")); s3note <- trim_blank(OLD(3))[1]
L$s3 <- list(sec = "S4.3", x = c(s3note, "", paste0("**Table S.", sub("^# Table S\\.", "", sel[1]), "**"), sel[-1]))   # 表号在改编号之后写为 S4.3a（原表没有数字编号）
L$s4 <- list(sec = "S4.4", x = demote(OLD(4))); L$s5 <- list(sec = "S4.5", x = demote(OLD(5))); L$s6 <- list(sec = "S4.6", x = demote(OLD(6)))
L$s10 <- list(sec = "S4.7", x = demote(OLD(10)))
L$s11 <- list(sec = "S5.1", x = demote(OLD(11))); L$s12 <- list(sec = "S3.7", x = demote(OLD(12)))
L$s13 <- list(sec = "S5.2", x = demote(OLD(13))); L$s14 <- list(sec = "S5.3", x = demote(OLD(14))); L$s15 <- list(sec = "S5.4", x = demote(OLD(15))); L$s16 <- list(sec = "S5.5", x = demote(OLD(16)))
for (k in 17:21) L[[paste0("s", k)]] <- list(sec = sprintf("S6.%d", k - 16), x = demote(OLD(k)))
L$s22 <- list(sec = "S11.1", x = demote(OLD(22))); L$s23 <- list(sec = "S11.2", x = demote(OLD(23)))
fil <- function(f) { x <- rd(file.path(MS, f)); x <- x[-1]; demote(x) }                    # 去掉文件的一级标题；内部 ## 节降为 ###
L$s7f <- list(sec = "S12", x = fil("supplement_S7_codes.md")); L$s8f <- list(sec = "S13", x = fil("supplement_S8_coverage.md")); L$s9f <- list(sec = "S14", x = fil("supplement_S9_fields.md"))
capsec <- block(v3s, "## Supplementary figure captions")
leg <- v3m[which(v3m == "## Figure legends"):(which(v3m == "## References") - 1)]
cap_of <- function(lines, lab) { i <- which(startsWith(lines, lab)); stopifnot(length(i) == 1); lines[i] }
# ---------- 新旧编号 ----------
SECMAP <- c(S1 = "S1", S2 = "S2", S3 = "S4.3", S4 = "S4.4", S5 = "S4.5", S6 = "S4.6", S7 = "S12", S8 = "S13", S9 = "S14", S10 = "S4.7", S11 = "S5.1", S12 = "S3",
            S13 = "S5.2", S14 = "S5.3", S15 = "S5.4", S16 = "S5.5", S17 = "S6.1", S18 = "S6.2", S19 = "S6.3", S20 = "S6.4", S21 = "S6.5", S22 = "S11.1", S23 = "S11.2")
FIGMAP <- c(`2` = "S4.8a", `3` = "S4.8b", `4` = "S4.8c", `5` = "S4.8d", S1 = "S4.8e", S2 = "S4.8f", S3 = "S4.8g", S4 = "S4.8h", S5 = "S4.8i", S6 = "S5.6a", S7 = "S5.6b", S8 = "S5.6c")
FIGFILE <- c(`2` = "output_safe/figures/Figure2_dose_response.png", `3` = "output_safe/figures/Figure3_forest.png", `4` = "output_safe/figures/Figure4_spec_curve.png",
             `5` = "manuscript/figures/Figure5_moduleF_heatmap.png", S1 = "output_safe/figures/FigureS1_calibration.png", S2 = "output_safe/figures/FigureS2_spec_curve_grouped.png",
             S3 = "output_safe/figures/FigureS3_dag.png", S4 = "output_safe/figures/FigureS4_spline_extension.png", S5 = "output_safe/figures/FigureS5_posthoc_forest.png",
             S6 = "manuscript/figures/FigureS6_moduleE_E3.png", S7 = "manuscript/figures/FigureS7_moduleI_forest.png", S8 = "manuscript/figures/FigureS8_moduleF_categories.png")
stopifnot(all(file.exists(FIGFILE)))
# 表：按所在的新节与出现顺序编号（a, b, c …）；原表 1 与图 1 保留编号（v4 的 Table 1、Fig. 1 含发现队列）
TABMAP <- c(); TABORD <- list()
for (nm in names(L)) { s <- L[[nm]]$sec; x <- L[[nm]]$x
  m <- regmatches(x, regexec("^(?:#+ |\\*\\*)(?:Supplementary )?Table (S?[0-9]+[a-z]?)[.:]", x, perl = TRUE))
  labs <- vapply(m, function(z) if (length(z) == 2) z[2] else NA_character_, ""); labs <- labs[!is.na(labs)]
  for (lb in labs) { if (lb %in% names(TABMAP)) stop("表号重复：", lb); n0 <- length(TABORD[[s]]); TABORD[[s]] <- c(TABORD[[s]], lb); TABMAP[lb] <- paste0(s, letters[n0 + 1]) } }
# ---------- 改编号 ----------
OP <- "⟦"; CL <- "⟧"; stopifnot(!any(grepl(OP, unlist(lapply(L, `[[`, "x")), fixed = TRUE)))
UNRES <- character()
tokmap <- function(tok, map, kind) { if (tok == "1") return(tok); if (tok %in% names(map)) return(paste0(OP, map[[tok]], CL)); UNRES <<- c(UNRES, paste(kind, tok)); tok }
span_sub <- function(x, pat, map, kind) { m <- gregexpr(pat, x, perl = TRUE)
  regmatches(x, m) <- lapply(regmatches(x, m), function(ss) vapply(ss, function(s) {
    head <- sub("^((?:Supplementary )?(?:Tables?|Figures?|Figs?\\.) ).*$", "\\1", s, perl = TRUE); body <- substr(s, nchar(head) + 1, nchar(s))
    tm <- gregexpr("S?[0-9]+[a-z]?", body, perl = TRUE); regmatches(body, tm) <- lapply(regmatches(body, tm), function(t) vapply(t, tokmap, "", map = map, kind = kind)); paste0(head, body) }, "")); x }
fmt_secs <- function(v) { v <- unique(v); key <- vapply(strsplit(sub("^S", "", v), ".", fixed = TRUE), function(z) sum(as.numeric(z) * c(1000, 1)[seq_along(z)]), 0); v <- v[order(key)]
  maj <- sub("\\..*$", "", v); mnr <- suppressWarnings(as.integer(sub("^[^.]*\\.?", "", v))); out <- character(); i <- 1
  while (i <= length(v)) { j <- i; while (j < length(v) && !is.na(mnr[j]) && maj[j + 1] == maj[i] && !is.na(mnr[j + 1]) && mnr[j + 1] == mnr[j] + 1) j <- j + 1
    out <- c(out, if (j > i) paste0(v[i], "–", v[j]) else v[i]); i <- j + 1 }
  if (length(out) == 1) out else paste(paste(out[-length(out)], collapse = ", "), "and", out[length(out)]) }
sec_sub <- function(x) { pat <- "Supplementary Materials? S[0-9]+(?:(?:–|-|, | and | to | or )S?[0-9]+)*"; m <- gregexpr(pat, x, perl = TRUE)
  regmatches(x, m) <- lapply(regmatches(x, m), function(ss) vapply(ss, function(s) {
    head <- sub("^(Supplementary Materials? ).*$", "\\1", s); body <- substr(s, nchar(head) + 1, nchar(s))
    ks <- as.integer(regmatches(body, gregexpr("[0-9]+", body))[[1]]); seps <- regmatches(body, gregexpr("(–|-|, | and | to | or )", body))[[1]]
    olds <- ks[1]; for (q in seq_along(seps)) olds <- c(olds, if (seps[q] %in% c("–", "-", " to ")) seq(ks[q] + 1, ks[q + 1]) else ks[q + 1])
    new <- vapply(paste0("S", olds), function(o) if (o %in% names(SECMAP)) SECMAP[[o]] else { UNRES <<- c(UNRES, paste("section", o)); o }, "")
    paste0(OP, sub("Materials ", "Material ", head), fmt_secs(new), CL) }, "")); x }
bare_sub <- function(x) { m <- gregexpr("(?<![A-Za-z0-9.⟦])S([0-9]{1,2})((?:\\.[0-9]+)?)(?![0-9a-z])", x, perl = TRUE)
  regmatches(x, m) <- lapply(regmatches(x, m), function(ss) vapply(ss, function(s) { k <- sub("^(S[0-9]+).*$", "\\1", s); rest <- sub("^S[0-9]+", "", s)
    if (k %in% names(SECMAP)) paste0(OP, SECMAP[[k]], rest, CL) else { UNRES <<- c(UNRES, paste("bare", s)); s } }, "")); x }
TABMAP["S3"] <- "S4.3a"                                                              # 旧「Table S3」（筛选表；原标题没有数字编号）
STORE <- character()                                                                 # 已替换好的片段先存起来，避免「裸节号」规则再替换一次
protect <- function(y) { m <- gregexpr(paste0(OP, "[^", CL, "]*", CL), y); regmatches(y, m) <- lapply(regmatches(y, m), function(ss) vapply(ss, function(s) { STORE <<- c(STORE, s); paste0(OP, "#", length(STORE), CL) }, "")); y }
unprotect <- function(y) { for (i in rev(seq_along(STORE))) y <- gsub(paste0(OP, "#", i, CL), STORE[i], y, fixed = TRUE); y }
relabel <- function(x) { code <- cumsum(grepl("^```", x)) %% 2 == 1 | grepl("^```", x); y <- x[!code]
  y <- span_sub(y, "(?:Supplementary )?Tables? S?[0-9]+[a-z]?(?:(?:–|-|, | and | to | or )S?[0-9]+[a-z]?)*", TABMAP, "table")
  y <- span_sub(y, "(?:Supplementary )?(?:Figures?|Figs?\\.) S?[0-9]+[a-z]?(?:(?:–|-|, | and | to | or )S?[0-9]+[a-z]?)*", FIGMAP, "figure")
  y <- sec_sub(y); STORE <<- character(); y <- protect(y); y <- bare_sub(y); y <- unprotect(y)
  y <- gsub(OP, "", gsub(CL, "", y, fixed = TRUE), fixed = TRUE); x[!code] <- y; x }
for (nm in names(L)) L[[nm]]$x <- relabel(L[[nm]]$x)
i3 <- which(startsWith(L$s3$x, "**Table S. ")); stopifnot(length(i3) == 1); L$s3$x[i3] <- sub("**Table S. ", "**Table S4.3a. ", L$s3$x[i3], fixed = TRUE)
capsec <- relabel(capsec); leg <- relabel(leg)
# ---------- 中文报告：标题与表头译成英文 ----------
TR <- c(
  # 标题（U29 报告）
  "# U29：OSF v3.0 登记之后的真实运行结果（人群 C、R0、VitalDB）" = "Results of the registered analyses after OSF registration of version 3.0 (population C, R0, VitalDB)",
  "## 1. 事件清点（方案 §4；tag c1-eventcount-r1）" = "Event count (protocol §4; tag c1-eventcount-r1)",
  "## 2. C1：四个确认性假设（CH1 守门 + Holm）与 O4" = "Module C1: the four confirmatory hypotheses (CH1 gatekeeper, then Holm) and O4",
  "## 3. C1 次要分析 1–7 与 AIC 比较" = "Module C1: secondary analyses 1–7 and the AIC comparison",
  "## 4. 模块 M（方案 §5；只用暴露数据）" = "Module M (protocol §5; exposure data only)",
  "## 5. 模块 L（方案 §6；不报 P 值）" = "Module L (protocol §6; no P values)",
  "### R0（MOVER 胃肠肿瘤，n = 730）" = "Discovery cohort R0 (MOVER gastrointestinal cancer, n = 730)",
  "### 人群 C（MOVER，n = 1,690）" = "Confirmation cohort, population C (MOVER, n = 1,690)",
  "### VitalDB（主要人群，n = 1,363）" = "VitalDB (primary population, n = 1,363)",
  "### 第 6 项：两库并列（R0、人群 C 与 VitalDB）" = "Item 6: the databases side by side (R0, population C and VitalDB)",
  "### R0（MOVER 胃肠肿瘤，n = 730）：主要对比" = "Discovery cohort R0 (n = 730): primary contrast", "### R0（MOVER 胃肠肿瘤，n = 730）：次要对比" = "Discovery cohort R0 (n = 730): secondary contrast",
  "### 人群 C（MOVER，n = 1,690）：主要对比" = "Population C (n = 1,690): primary contrast", "### 人群 C（MOVER，n = 1,690）：次要对比" = "Population C (n = 1,690): secondary contrast",
  "### VitalDB（主要人群，n = 1,363）：主要对比" = "VitalDB (n = 1,363): primary contrast", "### VitalDB（主要人群，n = 1,363）：次要对比" = "VitalDB (n = 1,363): secondary contrast",
  # 标题（U29b、U29c）
  "# U29b 登记后核对（事后；只用暴露数据，不读任何结局）" = "Post-registration checks U29b (post hoc; exposure data only; no outcome read)",
  "## B1 不在整分钟上的血压记录" = "B1. Blood-pressure records not on whole minutes", "## B2 规格一侧取整的代码路径" = "B2. Code path of the assignment to minutes on the specification side",
  "## B3 模块 L 的 bootstrap 失败" = "B3. Bootstrap failures in Module L", "## B4 次要分析 3 的 ΔAIC 符号" = "B4. Sign of ΔAIC in secondary analysis 3",
  "## B5 第 6 项中估计值恰为 0 的行" = "B5. Rows of item 6 with an estimate of exactly zero",
  "# U29c：模块 L bootstrap 失败的诊断（post hoc）" = "Diagnosis of the Module L bootstrap failures U29c (post hoc)",
  "## 0. 重现断言（第 3 步）" = "Reproduction check (step 3)", "## VitalDB 主要对比" = "VitalDB, primary contrast", "## VitalDB 次要对比" = "VitalDB, secondary contrast",
  "## 人群 C 次要对比" = "Population C, secondary contrast", "## R0 主要对比" = "Discovery cohort R0, primary contrast",
  # 标题（偏离记录）
  "## 方案冻结记录" = "Record of protocol freezes", "## 冻结后的事后补充（均在看到 05 真实结果之后决定）" = "Post hoc additions after the freeze (all decided after the real results of script 05 were seen)",
  "## 第三批事后分析（2026-10-09 19:47 决定；均为「事后分析，冻结后决定」，在看到 05、05b、05c 全部真实结果之后）" = "Third set of post hoc analyses (decided 2026-10-09 19:47; all post hoc, after all real results of 05, 05b and 05c were seen)",
  "## 投稿前审查（2026-10-10 起；均在看到全部原结果之后；改动前后结果均报告，原版本见 git tag v1-pre-review）" = "Pre-submission review (from 2026-10-10; all after all original results were seen; results before and after each change are reported; original version at git tag v1-pre-review)",
  "## 审稿第一轮：分析呈现方式的修改（看到全部结果之后；均不改变任何估计值）" = "Review round 1: changes to the presentation of analyses (after all results were seen; no estimate changed)",
  "## v2.1 升级第一批（2026-10-11 起；U 模块真实结果已知后（U8），根据外部评审新增；均为事后核对与分析）" = "Upgrade batch 1 (from 2026-10-11; after the real results of the U modules were known (U8); added after external review; all post hoc checks and analyses)",
  "## U10：U9b 收尾与方案 v2 登记前的准备（2026-10-12 起）" = "U10: completion of U9b and preparation before registration of plan version 2.0 (from 2026-10-12)",
  "## U11：U10 收尾与方案 v2 第 2 稿的设计计算（2026-10-12 起）" = "U11: completion of U10 and design calculations for draft 2 of plan version 2.0 (from 2026-10-12)",
  # 加粗小标题
  "**AIC 比较（O1）**" = "**AIC comparison (O1)**", "**两个标记的 OR 及两者之比**" = "**ORs of the two flags and their ratio**", "**四组的描述项**" = "**Description of the four groups**",
  "**标准化风险（g 计算）**" = "**Standardised risks (g-computation)**", "**次要分析 1（O4）**" = "**Secondary analysis 1 (O4)**",
  "**次要分析 2（样条，节点 1、15、73.9 分钟）**" = "**Secondary analysis 2 (spline; knots at 1, 15 and 73.9 minutes)**", "**次要分析 3（≥30 分钟指示 vs 线性分钟，ΔAIC）**" = "**Secondary analysis 3 (≥30-minute indicator vs linear minutes, ΔAIC)**",
  "**次要分析 4（亚组，O1）**" = "**Secondary analysis 4 (subgroups, O1)**", "**次要分析 5（规格分钟代替引擎分钟）**" = "**Secondary analysis 5 (specification minutes in place of engine minutes)**",
  "**次要分析 6（E 值）**" = "**Secondary analysis 6 (E-values)**", "**次要分析 7（排除 N4/N5 的 33 人）**" = "**Secondary analysis 7 (excluding the 33 patients of N4/N5)**",
  "**第 1 项：规格组合 vs 引擎组合**" = "**Item 1: specification combination vs engine combination**", "**第 2 项：五分钟中位数（D3，动脉线病例）**" = "**Item 2: five-minute medians (D3, arterial-line cases)**",
  "**第 3 项：12 条只改变一个规则的路径**" = "**Item 3: the 12 paths that change one rule at a time**", "**第 3 项：8 种组合各自与规格组合**" = "**Item 3: each of the eight combinations against the specification combination**",
  "**第 4 项：H／U 上下界（一定标记、一定不标记、无法确定）**" = "**Item 4: bounds from H and U (flagged regardless, not flagged regardless, indeterminate)**", "**第 5 项：按监测方式**" = "**Item 5: by monitoring modality**",
  "**表 1　失败次数按原因分类**" = "**Table 1. Failures by reason**", "**表 2　各协变量水平与稀疏相关的次数**" = "**Table 2. Sparsity of covariate levels**",
  "**表 3　敏感性分析（事后）：Firth 达到 maxit 而失败的重抽用 maxit = 200 重新拟合**" = "**Table 3. Sensitivity analysis (post hoc): resamples failing because Firth reached maxit refitted with maxit = 200**")
TRH <- c(比较 = "Comparison", 子集 = "Subset", 组 = "Group", 事件 = "Events", 方法 = "Method", 标准化风险 = "Standardised risk", 报告 = "Reported", grp = "Group",
  `<65 分钟（参照规则）` = "Minutes <65 (reference rule)", `<65 分钟（比较规则）` = "Minutes <65 (comparison rule)", `<55 分钟（参照规则）` = "Minutes <55 (reference rule)",
  `最低一分钟 MAP（参照规则）` = "Lowest one-minute MAP (reference rule)", `发作次数（参照规则）` = "Episodes (reference rule)", `最长发作（分钟，参照规则）` = "Longest episode, min (reference rule)",
  `病例时长（分钟）` = "Case duration, min", 动脉线病例比例 = "Proportion with arterial line", `未覆盖分钟 U（比较规则）` = "Uncovered minutes U (comparison rule)", `O1 风险` = "O1 risk (events / n)",
  `O2 事件` = "O2 events", `O3 事件` = "O3 events", `O4 事件` = "O4 events", OR_参照 = "OR, reference flag", OR_参照_lo = "OR, reference flag, lower", OR_参照_hi = "OR, reference flag, upper",
  OR_比较 = "OR, comparison flag", OR_比较_lo = "OR, comparison flag, lower", OR_比较_hi = "OR, comparison flag, upper", OR_比 = "Ratio of ORs", OR_比_lo = "Ratio of ORs, lower", OR_比_hi = "Ratio of ORs, upper",
  规则 = "Rule", 边界 = "Boundary", 一定标记 = "Flagged regardless", 一定不标记 = "Not flagged regardless", 无法确定 = "Indeterminate", 无法确定比例 = "Proportion indeterminate",
  标记比例下限 = "Flagged proportion, lower bound", 标记比例上限 = "Flagged proportion, upper bound", 监测方式 = "Monitoring", 规格失败_gt15 = "Flagged under specification, >15", 比例_gt15 = "Proportion, >15",
  规格失败_ge15 = "Flagged under specification, ≥15", 比例_ge15 = "Proportion, ≥15", 病例 = "Cases", 规格时间窗无定义 = "Specification window undefined", 动脉线 = "Arterial line",
  有不在整分钟上记录的病例 = "Cases with records not on whole minutes", 规格减引擎分钟_中位数 = "Specification minus engine minutes, median", 均值 = "Mean", 项 = "Item",
  R0与VitalDB方向相同 = "Same direction, R0 and VitalDB", C与VitalDB方向相同 = "Same direction, C and VitalDB", R0与VitalDB的CI重叠 = "CIs overlap, R0 and VitalDB", C与VitalDB的CI重叠 = "CIs overlap, C and VitalDB",
  结局 = "Outcome", 按事件数选定的调整集 = "Adjustment set chosen by event count", 假设 = "Hypothesis", 调整集 = "Adjustment set", 状态 = "Status", 按事件数本应跳过 = "Would be skipped by event count",
  改用Firth = "Firth fallback", `Holm 阈值` = "Holm threshold", `相容性比值 (95% CI)` = "Compatibility ratio (95% CI)", 相容性 = "Compatibility",
  人群 = "Population", 来源 = "Source", 显示名称 = "Display name", 记录数 = "Records", 口径 = "Definition", 台数 = "Cases", 该口径的全部记录数 = "All records under the definition",
  两个人群 = "Pair of populations", 人群C = "Population C", 原因 = "Reason", 量 = "Quantity", `登记结果（v3-real-r1）` = "Registered result (v3-real-r1)", 拟合 = "Fit", `进入 Firth 的原因` = "Reason for Firth",
  结果 = "Result", 次数 = "Count", 说明 = "Note", 模型 = "Model", `协变量水平｜情况` = "Covariate level | condition", 失败的重抽中 = "In failed resamples", 成功的重抽中 = "In successful resamples",
  `标准化风险（各组点估计、CI、失败次数）` = "Standardised risks (estimates, CIs, failures)", `标记 OR（两个 OR、OR 比及其 CI、失败次数）` = "Flag ORs (two ORs, ratio, CIs, failures)",
  日期 = "Date", 内容 = "Content", 改动 = "Change", 是否在看结果之前 = "Before results were seen?")
tr_lines <- function(x, base) {                                   # 标题：去掉 # 后按 base 级别重写；加粗小标题与表头逐格翻译
  out <- x; k <- hl(x)
  for (i in which(k > 0)) { t <- if (x[i] %in% names(TR)) TR[[x[i]]] else { UNTR <<- c(UNTR, x[i]); sub("^#+ ", "", x[i]) }; out[i] <- paste(strrep("#", max(1, base + k[i] - 2)), t) }   # 报告中的 ## 变为 base 级
  for (i in which(startsWith(x, "**"))) { b <- regmatches(x[i], regexpr("^\\*\\*[^*]+\\*\\*", x[i])); if (length(b) && grepl("[^ -~]", b)) {
    if (b %in% names(TR)) out[i] <- sub(b, TR[[b]], x[i], fixed = TRUE) else UNTR <<- c(UNTR, b) } }
  sep <- which(grepl("^[|] *-", x)); for (i in sep - 1) { cells <- trimws(strsplit(sub("^[|]", "", sub("[|] *$", "", x[i])), "|", fixed = TRUE)[[1]])
    nc <- vapply(cells, function(c) if (c %in% names(TRH)) TRH[[c]] else { if (grepl("[^ -~]", c)) UNTR <<- c(UNTR, c); c }, ""); out[i] <- paste0("| ", paste(nc, collapse = " | "), " |") }
  out }
UNTR <- character()
u29 <- rd(file.path(PP, "U29_results_exact.md")); h2 <- which(grepl("^## [0-9]\\. ", u29))
part <- function(a, b) u29[h2[a]:(if (b <= length(h2)) h2[b] - 1 else length(u29))]
u29b <- rd(file.path(OUT_DIR, "U29b_checks.md")); u29c <- rd(file.path(OUT_DIR, "U29c_lboot_diag.md")); dv <- rd("deviations.md"); apd <- rd("protocol/appendix/Appendix_D.md")
# ---------- S2：STROBE / RECORD（按 v4 正文重新标注位置） ----------
S2 <- data.table(Item = c("1 (STROBE) / 1.1–1.3 (RECORD)", "2", "3", "4", "5", "6 / 6.1–6.3 (RECORD)", "7 / 7.1 (RECORD)", "8", "9", "10", "11", "12", "12.1–12.2 (RECORD)", "12.3 (RECORD)",
                          "13 / 13.1 (RECORD)", "14", "15", "16", "17", "18", "19 / 19.1 (RECORD)", "20", "21", "22 / 22.1 (RECORD)"),
  Recommendation = c("Design in title/abstract; data source, region and time frame; database linkage", "Scientific background and rationale", "Objectives and hypotheses", "Study design early in the paper",
    "Setting, locations, periods of recruitment and data collection", "Eligibility criteria; codes and algorithms used to select the population; validation of codes", "Define outcomes, exposures and confounders; codes and algorithms",
    "Data sources and measurement", "Efforts to address bias", "Study size", "Handling of quantitative variables", "Statistical methods, subgroups, missing data and sensitivity analyses",
    "Investigators' access to the database; data cleaning methods", "Linkage of databases", "Numbers at each stage; reasons for non-participation; flow diagram including linkage and cleaning",
    "Descriptive data; missing data per variable", "Outcome events", "Unadjusted and adjusted estimates; category boundaries; absolute risk", "Other analyses (subgroups, interactions, sensitivity)",
    "Key results", "Limitations, including misclassification and unmeasured confounding from routinely collected data", "Cautious overall interpretation", "Generalisability", "Funding; access to protocol, raw data and code"),
  `Where addressed (draft v4)` = c("Title; Abstract; Methods, Data and cohorts", "Introduction, paragraphs 1–2", "Introduction, paragraph 3 (questions Q1–Q3); Methods, Q3 (hypotheses CH1–CH3b)",
    "Methods, Ethics and registration (three stages); Fig. 1", "Methods, Data and cohorts; Results, first paragraph; Fig. 1",
    "Methods, Data and cohorts; Supplementary Material S12 (codes and algorithms) and S4.1 (discovery cohort); Discussion, limitations (no code validation)",
    "Methods, Q1 (exposure rules), Q2 (O1) and Q3 (O2–O4, covariates); Supplementary Material S12", "Methods, Q1 and Q3; Supplementary Material S13 and S14",
    "Methods, Ethics and registration (registration before outcomes were linked; masked runs); Methods, Q3 (adjustment set chosen from event counts); Supplementary Material S1 and S3",
    "Methods, Q3 (event rule; power simulation in Supplementary Material S10); Results, first paragraph; Fig. 1", "Methods, Q1 (minutes, H and U) and Q3 (per 10 minutes; indicators)",
    "Methods, Q2 and Q3 (Holm procedure, Firth regression, compatibility, secondary analyses); Table 1 (missing values; complete cases)",
    "Methods, Data and cohorts; Methods, Q1 (artefact rules); Supplementary Material S12–S14", "Not applicable (single databases; linkage within MOVER by case and patient identifiers)",
    "Results, first paragraph; Fig. 1; Supplementary Material S4.3", "Table 1 (including missing values per variable)", "Results, first paragraph; Table 1",
    "Results, Q2 (standardised risks) and Q3 (adjusted odds ratios); Figs 3 and 4", "Results, Q1–Q3; Table 2; Fig. 2; Supplementary Material S7–S9", "Discussion, paragraph 1",
    "Discussion, limitations paragraph", "Discussion; final paragraph", "Discussion, limitations paragraph (same institution; not an external population)",
    "Declarations (Funding; Data availability); Supplementary Material S3"))
# ---------- S3：研究历史与完整性措施（事实） ----------
gtag <- function(t) { h <- system2("git", c("rev-parse", "--short", paste0(t, "^{commit}")), stdout = TRUE); d <- system2("git", c("log", "-1", "--format=%cs", paste0(t, "^{commit}")), stdout = TRUE); c(h, d) }
TAGS <- data.table(tag = c("v2-post-review-r1", "u-prereal-freeze-r2", "u-real-r1", "u2-prereal-freeze-r2", "u2-postreg-fix-r1", "u2-real-r1", "u23-real-r1", "u24-real-r1", "u24b-real-r1",
                           "u24c-real-r1", "u26-real-r1", "c0b-exposure-r3", "u27-power-r1", "u27-power-r2-plan", "u27-power-r2", "v3-prereal-freeze", "v3-prereal-freeze-r2", "v3-registration-copy-r3",
                           "v3-registered", "c1-eventcount-r1", "v3-real-r1", "u29b-checks-r1", "u29c-plan-r1", "u29c-diag-r1"),
  meaning = c("Discovery analysis, final reviewed state (protocol committed locally before the exposure–outcome association was examined)", "Version 1.1 code freeze (after registration, error handling only)",
    "Version 1.1 real-outcome runs", "Version 2.0 code freeze", "Version 2.0 post-registration runner fix", "Version 2.0 real-outcome runs", "Post hoc set U23 (real outcomes)", "Post hoc set U24",
    "Exploratory set U24b", "Post hoc set U24c", "Post hoc set U26 (discovery reference values for version 3.0)", "Confirmation cohort exposure (no outcome read)", "Power simulation, run 1 (simulated outcomes only)",
    "Power simulation, run 2: plan and code before running", "Power simulation, run 2: results", "Version 3.0 first code freeze (after masked runs)", "Version 3.0 code freeze after text revision (analysis code unchanged)",
    "Version 3.0 registration copy (PDF and frozen code package)", "Registration record of version 3.0", "Event count of the confirmation cohort (real outcomes, totals only)",
    "Confirmation analyses: two independent real runs", "Post-registration checks (exposure data only)", "Bootstrap diagnosis: plan before running", "Bootstrap diagnosis: results"))
TAGS[, c("commit", "date") := as.data.table(do.call(rbind, lapply(tag, gtag)))]
zipsha <- sub(".*`([0-9a-f]{64})`.*", "\\1", grep("^- SHA-256", rd("protocol/registration/v3_frozen_analysis_code_check.md"), value = TRUE)[1])
pdfsha <- sub("^sha256: ", "", grep("^sha256: ", rd("protocol/registration/registration_copy_info.txt"), value = TRUE)); enmd5 <- unname(tools::md5sum("protocol/U28_implementation_choices_en.md"))
stopifnot(nchar(zipsha) == 64, nchar(pdfsha) == 64)
p7 <- rd("protocol/OSF_protocol_v3.0_registration.md"); i7 <- which(p7 == "## 7. Integrity procedures"); j7 <- which(grepl("^## 8\\.", p7)); stopifnot(length(i7) == 1, length(j7) == 1)
pkgs <- c("data.table", "arrow", "logistf", "Hmisc", "rms", "survival", "mice", "WeightIt", "cobalt", "EValue", "ggplot2", "digest", "rmarkdown", "pdftools")
pv <- vapply(pkgs, function(p) tryCatch(as.character(packageVersion(p)), error = function(e) NA_character_), ""); pv <- pv[!is.na(pv)]
S3 <- c("### S3.1 Registrations", "",
  "- Version 1.1 (supplementary plan, Modules A–D): Open Science Framework, https://osf.io/4dp58, registered 11 October 2026.",
  "- Version 2.0 (supplementary plan, Modules E, F, H, I and two sensitivity models): https://osf.io/dujma, registered 14 October 2026 (16:58 Taipei time).",
  "- Version 3.0 (the present protocol; Modules C1, M and L): https://osf.io/u49w2 (associated project https://osf.io/vy8a6), registered 23 October 2026 (16:28 Taipei time). The registration includes the registration copy of the protocol (PDF), the English list of implementation choices and the frozen analysis code package.",
  "- The discovery analysis was not registered; its protocol and code were committed to a local git repository before the exposure–outcome association was examined.", "",
  "### S3.2 Key tags and commits of the git repository", "",
  "| Tag | Commit | Date | Meaning |", "|---|---|---|---|", sprintf("| `%s` | %s | %s | %s |", TAGS$tag, TAGS$commit, TAGS$date, TAGS$meaning), "",
  "### S3.3 Masked runs and repeated runs", "",
  sprintf("- Protocol version 3.0, §7 (\"Integrity procedures\", lines %d–%d of the registered protocol), specifies masked runs on real data before registration (outcomes permuted across patients, outputs not opened and deleted after the freeze), freezing of the code, and two independent real runs after registration.", i7, j7 - 1),
  "- Before the version 3.0 freeze, the masked run was carried out twice; both runs completed and the SHA-256 hashes of all result files were identical (99_verify check V28c).",
  "- After registration, every confirmation-cohort task (Modules C1, M and L) was run twice in independent processes (tag v3-real-r1); all 63 result files were byte-identical. Six attempts that failed because of local software-environment errors were repeated before success; the failed attempts and their error lines are listed in Supplementary Material S1 (D-U29-2).",
  "- For versions 1.1 and 2.0, see S3.7.", "",
  "### S3.4 Frozen code and registration files", "",
  sprintf("- Frozen analysis code package (uploaded with the version 3.0 registration): SHA-256 `%s`.", zipsha),
  sprintf("- Registration copy of the protocol (PDF): SHA-256 `%s`.", pdfsha),
  sprintf("- English list of implementation choices: MD5 `%s`.", enmd5),
  "- The analysis code was frozen at tag v3-prereal-freeze-r2; an earlier freeze (v3-prereal-freeze) differs only in the protocol text.", "",
  "### S3.5 Software", "",
  sprintf("- %s, with a locked package environment (renv). Package versions: %s.", R.version.string, paste(sprintf("%s %s", names(pv), pv), collapse = "; ")),
  "- Documents were converted with pandoc (bundled with RStudio); the registration copy was printed to PDF with headless Chrome.", "",
  "### S3.6 Language of internal reports", "",
  "Supplementary Material S1.2 (the deviation log) and S7–S9 reproduce internal reports written in Chinese. For this draft, their section headings, bold sub-headings and table headers were translated into English; the remaining text and all table contents are reproduced unchanged, and no number was altered. Numbers in S7–S9 are exact counts (the internal output convention of showing counts 1–10 as <11 is not applied), except in the two reports reproduced verbatim (S8.2 and S9.2), which keep <11.", "")
# ---------- 组装 ----------
fig_block <- function(keys, src_caps) unlist(lapply(keys, function(k) {                   # 图注已改编号：按新编号查找
  lab <- if (grepl("^S", k)) sprintf("**Supplementary Figure %s.**", FIGMAP[[k]]) else sprintf("**Figure %s.**", FIGMAP[[k]])
  cap <- cap_of(src_caps, lab); new <- sub(lab, sprintf("**Figure %s.**", FIGMAP[[k]]), cap, fixed = TRUE)
  c(new, "", sprintf("![](../%s){width=6.3in}", FIGFILE[[k]]), "") }))
H <- function(id, title) sprintf("## %s. %s", id, title); H3 <- function(id, title) sprintf("### %s %s", id, title)
OUTL <- c("# Supplementary Material", "",
  "Draft v4 (U25b, 23 October 2026). Sections are numbered in the order in which the main text cites them. Material carried over from draft v3a (tag ms-draft-v3a) is reproduced with its text unchanged; only headings and the numbers of supplementary sections, tables and figures were changed. The map from old to new numbers is given at the end.", "",
  H("S1", "Protocol deviations and post hoc decisions"), "",
  H3("S1.1", "Summary up to draft v3a"), "", trim_blank(L$s1$x), "",
  H3("S1.2", "Complete deviation log"), "",
  "All entries of the project's deviation log (`deviations.md`), including D-U29-1 to D-U29-3 and the U29c diagnosis. References to supplementary sections, tables and figures inside the log use the numbering current when each entry was written (see the numbering map at the end).", "",
  tr_lines(dv[-1], base = 4), "",
  H("S2", "STROBE and RECORD checklists"), "",
  "Items are paraphrased; the official checklists will be attached at submission. STROBE: von Elm et al. (reference 15 of the main text); RECORD: Benchimol et al. (reference 16). Locations refer to draft v4.", "",
  "| Item | Recommendation (abbreviated) | Where addressed (draft v4) |", "|---|---|---|", sprintf("| %s | %s | %s |", S2$Item, S2$Recommendation, S2$`Where addressed (draft v4)`), "",
  H("S3", "Study history and integrity measures"), "", S3, H3("S3.7", "Registration, code freezes and repeated runs up to draft v3a"), "", trim_blank(L$s12$x), "",
  H("S4", "Discovery cohort and the earlier analyses"), "",
  "The Methods (from Study population to Missing data and software) and Results of draft v3a, reproduced unchanged; its Tables 2–4 and Figures 2–5 are now Tables S4.2a–S4.2c and Figures S4.8a–S4.8d. Draft v3a's Table 1 and Figure 1 are superseded by Table 1 and Fig. 1 of draft v4, which include the discovery cohort.", "",
  H3("S4.1", "Methods (draft v3a)"), "", trim_blank(L$m_methods$x), "",
  H3("S4.2", "Results (draft v3a)"), "", trim_blank(L$m_results$x), "",
  H3("S4.3", "Analysed surgeries versus surgeries excluded for inadequate blood-pressure data"), "", trim_blank(L$s3$x), "",
  H3("S4.4", "Linear versus spline-derived quantities"), "", trim_blank(L$s4$x), "",
  H3("S4.5", "Negative-control exposure"), "", trim_blank(L$s5$x), "",
  H3("S4.6", "All sensitivity and post hoc analyses"), "", trim_blank(L$s6$x), "",
  H3("S4.7", "Specification curve: details of all specifications"), "", trim_blank(L$s10$x), "",
  H3("S4.8", "Figures of the discovery cohort"), "", fig_block(c("2", "3", "4", "5"), leg), fig_block(c("S1", "S2", "S3", "S4", "S5"), capsec),
  H("S5", "Registered supplementary analyses (versions 1.1 and 2.0)"), "",
  H3("S5.1", "Additional methods"), "", trim_blank(L$s11$x), "",
  H3("S5.2", "Version 1.1: additional results"), "", trim_blank(L$s13$x), "",
  H3("S5.3", "Measurement error in the full arterial-line populations"), "", trim_blank(L$s14$x), "",
  H3("S5.4", "Collinearity diagnostics"), "", trim_blank(L$s15$x), "",
  H3("S5.5", "Version 2.0: additional results"), "", trim_blank(L$s16$x), "",
  H3("S5.6", "Figures of the registered modules"), "", fig_block(c("S6", "S7", "S8"), capsec),
  H("S6", "Post hoc analyses U23–U26"), "",
  H3("S6.1", "Post hoc set 1: vasopressors and robustness"), "", trim_blank(L$s17$x), "",
  H3("S6.2", "Post hoc set 2: clinical translation"), "", trim_blank(L$s18$x), "",
  H3("S6.3", "Post hoc set 2 and exploratory set 3: harder outcomes"), "", trim_blank(L$s19$x), "",
  H3("S6.4", "Exploratory set 3: which minutes, and the shape of the dose-response"), "", trim_blank(L$s20$x), "",
  H3("S6.5", "Post hoc set 4: continuous minutes versus threshold indicators"), "", trim_blank(L$s21$x), "",
  H("S7", "Confirmation cohort: Module C1, complete results"), "",
  "From the real runs of tag v3-real-r1 (report generated by `R/U29_report.R` with exact counts). Introductory text of the report:", "", tr_lines(u29[1:(h2[1] - 1)], base = 3)[-1], "",
  tr_lines(part(1, 2), base = 3), tr_lines(part(2, 3), base = 3), tr_lines(part(3, 4), base = 3),
  H("S8", "Module M: complete results and post-registration checks"), "",
  H3("S8.1", "Module M results (v3-real-r1)"), "", tr_lines(part(4, 5), base = 4),
  H3("S8.2", "Post-registration checks (U29b; tag u29b-checks-r1)"), "", tr_lines(u29b[-1], base = 4), "",
  H("S9", "Module L: complete results and the bootstrap diagnosis"), "",
  H3("S9.1", "Module L results (v3-real-r1)"), "", tr_lines(part(5, 6), base = 4),
  H3("S9.2", "Diagnosis of bootstrap failures (U29c, post hoc; tags u29c-plan-r1 and u29c-diag-r1)"), "", tr_lines(u29c[-1], base = 4), "",
  H("S10", "Power simulation for the confirmatory hypotheses (U27 r1 and r2)"), "", demote(apd[-1], 1), "",
  H("S11", "Version-control record of the post hoc sets, and the time-of-day screening"), "",
  H3("S11.1", "Version-control record of the post hoc sets, and the planned independent confirmation"), "", trim_blank(L$s22$x), "",
  H3("S11.2", "A separate exploratory screening of time of day and postoperative outcomes"), "", trim_blank(L$s23$x), "",
  H("S12", "Codes and algorithms"), "", trim_blank(L$s7f$x), "",
  H("S13", "Data-completeness audit"), "", trim_blank(L$s8f$x), "",
  H("S14", "Variable sources and handling of missing or unknown values"), "", trim_blank(L$s9f$x), "")
# 对照表
NM <- rbind(data.table(kind = "section", old = paste0("S", 1:23), new = SECMAP[paste0("S", 1:23)]),
            data.table(kind = "section", old = c("Methods (Study population to Missing data and software)", "Results"), new = c("S4.1", "S4.2")),
            data.table(kind = "table", old = names(TABMAP), new = TABMAP),
            data.table(kind = "figure", old = names(FIGMAP), new = FIGMAP),
            data.table(kind = "new", old = c("U29_results.md §1–3", "U29_results.md §4; U29b_checks.md", "U29_results.md §5; U29c_lboot_diag.md", "Appendix D (U27 r2)"), new = c("S7", "S8", "S9", "S10")))
NM[kind == "table" & !grepl("^S|\\(", old), old := paste0("main Table ", old)][kind == "figure" & !grepl("^S", old), old := paste0("main Figure ", old)]
NM[kind == "table" & grepl("^S[0-9]", old), old := paste0("Table ", old)][kind == "figure" & grepl("^S", old), old := paste0("Figure ", old)]
NM[kind %in% c("table"), new := paste0("Table ", new)][kind == "figure", new := paste0("Figure ", new)]
fwrite(NM, file.path(PP, "numbering_map.csv"))
OUTL <- c(OUTL, "## Numbering map: draft v3a to draft v4", "", "| Kind | Draft v3a | Draft v4 |", "|---|---|---|", sprintf("| %s | %s | %s |", NM$kind, NM$old, NM$new), "")
writeLines(OUTL, file.path(MS, "supplement_v4.md"), useBytes = TRUE)
# ---------- 核对：旧编号是否都已改完 ----------
VALID <- c(paste0("S", 1:14), paste0("S4.", 1:8), paste0("S5.", 1:6), paste0("S6.", 1:5), paste0("S3.", 1:7), "S1.1", "S1.2", "S7", "S8.1", "S8.2", "S9.1", "S9.2", "S11.1", "S11.2", TABMAP, "S4.3a", FIGMAP)
leg_text <- unlist(c(lapply(L, `[[`, "x"), list(capsec, leg)))
toks <- unique(unlist(regmatches(leg_text, gregexpr("(?<![A-Za-z0-9.])S[0-9]+(?:\\.[0-9]+)*[a-z]?(?![0-9a-z])", leg_text, perl = TRUE))))
bad <- setdiff(toks, VALID); bad <- bad[!vapply(bad, function(b) any(startsWith(b, paste0(VALID, "."))), TRUE)]
writeLines(c(sprintf("unresolved during relabelling: %d", length(UNRES)), unique(UNRES), sprintf("labels outside the valid set: %d", length(bad)), bad,
             sprintf("untranslated headings or headers: %d", length(unique(UNTR))), unique(UNTR)), file.path(PP, "supplement_check.txt"), useBytes = TRUE)
message(sprintf("supplement_v4.md: %d lines; unresolved %d; invalid labels %d; untranslated %d", length(OUTL), length(UNRES), length(bad), length(unique(UNTR))))
