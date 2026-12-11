# ============================================================
# U46（R18 组装，指令第 4 节 S7、S8 与第 5 节）：把 U44 精确数版（manuscript/_supp_parts/U44_results_exact.md）中的表译成英文，数字原样不动
#   术语按指令第 5 节的对照表；固定的格用 TRC 逐条对照，带数字的格用 tr_cell() 中的规则（括号、「至」「中」「、」「；」、行号、分钟）
#   u44_en_table(L, a)：从第 a 行起的一张表（表头、分隔行、各行）→ 英文行；任何格译后仍含汉字就停止
#   u44_sec(L, h)：精确数版中以 h 开头的一节（到下一个同级标题为止）
# ============================================================
HAN <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), intToUtf8(0x3000), "-", intToUtf8(0x303F), intToUtf8(0xFF01), "-", intToUtf8(0xFF5E), "]")
TRC <- c(
  "确认队列" = "Confirmation cohort", "发现队列" = "Discovery cohort", "VitalDB" = "VitalDB", "队列" = "Cohort", "场景" = "Scenario", "上限" = "Carry-forward limit",
  "S0 不遮挡" = "S0 no masking", "S1 定时取点：每 3 分钟" = "S1 regular sampling, every 3 minutes", "S1 定时取点：每 5 分钟" = "S1 regular sampling, every 5 minutes",
  "**S2 移植真实袖带时间模式（主要场景）**" = "**S2 transplanted cuff recording times (primary scenario)**", "S2 移植真实袖带时间模式（主要场景）" = "S2 transplanted cuff recording times (primary scenario)",
  "S2 平移（敏感性分析）" = "S2 shifted (sensitivity analysis)", "S2b 随血压改变的取点" = "S2b pressure-dependent sampling", "S2c S2b 的读数数目匹配对照" = "S2c count-matched control for S2b",
  "S3 一段连续中断：G = 5" = "S3 single gap, G = 5", "S3 一段连续中断：G = 10" = "S3 single gap, G = 10", "S3 一段连续中断：G = 20" = "S3 single gap, G = 20",
  "1 分钟（程序检查）" = "1 min (program check)",
  # 第 1 节
  "病例" = "Cases", "规格时间窗有定义" = "Specification window defined", "动脉线病例" = "Arterial-line cases",
  "　不合格：规格时间窗无定义" = "  Ineligible: specification window not defined", "　不合格：规格时间窗内没有动脉点" = "  Ineligible: no arterial reading in the specification window",
  "　不合格：只有 1 个动脉点" = "  Ineligible: one arterial reading only", "　不合格：R1 有空档（U_R1 > 0）" = "  Ineligible: gaps in R1 (U_R1 > 0)",
  "　不合格：完全覆盖但监测期 <60 分钟" = "  Ineligible: full coverage but monitoring period <60 minutes",
  "**合格参考病例**（完全覆盖、监测期 ≥60 分钟）" = "**Eligible reference cases** (full coverage, monitoring period ≥60 minutes)", "　独立患者" = "  Patients",
  "　参考标记（Href > 15）" = "  Reference-flagged (Href > 15)", "　参考标记的患者" = "  Reference-flagged patients", "　Href ≥ 15（敏感性分析）" = "  Href ≥ 15 (sensitivity analysis)",
  "　Href 在 10–20 分钟" = "  Href 10–20 minutes", "R（每例的遮挡次数）" = "R (masked replicates per case)",
  "组" = "Group", "合格" = "Eligible", "不合格" = "Ineligible", "监测期，分钟" = "Monitoring period, min", "病例时长（规格时间窗），分钟" = "Case duration (specification window), min",
  "全分辨率规格分类：标记 / 明确未标记 / 不可判定" = "Full-resolution specification classification: flagged / not flagged regardless / indeterminate",
  "低于 65 的分钟数" = "Minutes below 65 mmHg", "动脉读数的最长间隔，分钟" = "Longest interval between arterial readings, min",
  # 第 2 节
  "抽样" = "Masked replicates", "1 分钟上限下每个抽样都覆盖 Href" = "Every replicate contains Href at a 1-minute limit",
  "S0：2–15 分钟上限下逐例 H = Href、U = 0" = "S0: H = Href and U = 0 in every case at limits of 2–15 minutes",
  "沿用上限的单调性（每个抽样，1 < 2 < 3 < 5 < 10 < 15）" = "Monotonicity across carry-forward limits (every replicate, 1 < 2 < 3 < 5 < 10 < 15)",
  "是（违反 0 个）" = "yes (0 violations)", "是" = "yes", "规则" = "Rule", "子集" = "Subset", "边界" = "Bound", "行（output_safe 版 / 精确数版）" = "Line (output_safe version / exact version)",
  "标记" = "Flagged", "明确未标记" = "Not flagged regardless", "不可判定" = "Indeterminate", "重现" = "Reproduced", "规格组合" = "Specification combination",
  "全部" = "All", "动脉线" = "Arterial line", "其他" = "Other",
  "S2b 与配对的 S2c：对数；每对的读数数目相同，且等于 S2b 遮挡表的取点数" = "S2b and paired S2c: pairs; equal number of readings in every pair, equal to the readings in the S2b mask table",
  "S2b「全体中也没有长于 c 的间隔、停止取点」的次数（S2b 抽样数）" = "S2b stops (no longer interval in the pooled set either) (S2b replicates)",
  "S2 中保留的读数全部落在监测期以外（全部未知）的抽样（S2 抽样数）" = "S2 replicates with no retained reading in the monitoring period (all unknown) (S2 replicates)",
  "S2 平移中全部未知的抽样" = "S2 shifted: replicates with all time unknown",
  "供体候选 <20 / <50 / <200 / 为 0 的参考病例" = "Reference cases with <20 / <50 / <200 / 0 candidate donors", "供体候选数的最小值" = "Smallest number of candidate donors",
  "候选为 0 时超出供体时间窗、计为未知的分钟（合计）" = "Minutes beyond the donor window counted as unknown when no candidate existed (total)", "（没有这样的病例）" = "(no such case)",
  "平移：0 ≤ δ ≤ ⌊供体窗长 − 所需长度⌋（不足时为 0）；δ 的范围，分钟" = "Shift: 0 ≤ δ ≤ ⌊donor window − required length⌋ (0 if shorter); range of δ, min",
  "面板 B（不作停止条件）：沿用上限增加时违反单调性的病例（H 减少 / H + U 增加 / 确定判定之间翻转 / 确定判定变回不可判定）" = "Panel B (not a stop condition): cases violating monotonicity as the limit increases (H falls / H + U rises / definite classifications swap / a definite classification becomes indeterminate)",
  # 第 3–6 节
  "参考标记的患者" = "Reference-flagged patients", "每例遮挡次数 R" = "Replicates per case, R", "估计值（95% 区间）" = "Estimate (95% CI)", "MCSE，百分点" = "MCSE, percentage points",
  "可判定" = "Determinate", "参考标记 → 明确未标记（MCSE）" = "Reference-flagged → not flagged regardless (MCSE)", "参考未标记 → 标记" = "Reference-unflagged → flagged",
  "已判定者中的错误率" = "Error rate among determinate classifications", "不覆盖率" = "Replicates with Href outside H to H + U",
  "H − Href：中位数（四分位间距），分钟" = "H − Href: median (IQR), min", "∣H − Href∣：中位数（四分位间距）" = "∣H − Href∣: median (IQR)",
  "沿用分钟数（每例平均）" = "Carried-forward minutes (mean per case)", "保留的读数（每例平均）" = "Retained readings (mean per case)",
  "参考分类" = "Reference classification", "未标记" = "Unflagged", "标记（≥15）" = "Flagged (≥15)",
  "不可判定比例之差（全部合格病例）" = "Difference in indeterminate proportion (all eligible cases)",
  "参考标记病例中「明确未标记」比例之差" = "Difference in not-flagged-regardless proportion (reference-flagged cases)",
  "参考未标记病例中「标记」比例之差" = "Difference in flagged proportion (reference-unflagged cases)", "已判定者中的错误率之差" = "Difference in error rate among determinate classifications",
  "错误的确定判定（分母：全部参考病例）" = "Wrong definite classifications (denominator: all reference cases)", "参考标记 → 明确未标记" = "Reference-flagged → not flagged regardless",
  # 第 7 节
  "其他病例" = "Other cases", "不可判定 → 标记" = "Indeterminate → flagged", "不可判定 → 明确未标记" = "Indeterminate → not flagged regardless",
  "标记 → 不可判定" = "Flagged → indeterminate", "明确未标记 → 不可判定" = "Not flagged regardless → indeterminate", "标记 → 明确未标记" = "Flagged → not flagged regardless",
  "明确未标记 → 标记" = "Not flagged regardless → flagged", "不变" = "Unchanged",
  # 第 8–12 节
  "参考标记病例" = "Reference-flagged cases", "30 分钟以内翻转" = "Flipped within 30 minutes", "30 分钟以内都不翻转的比例" = "Proportion not flipped within 30 minutes",
  "最短翻转中断 G：最小值、P25、中位数、P75、最大值（翻转的病例），分钟" = "Shortest flipping gap G: minimum, P25, median, P75, maximum (flipped cases), min",
  "G（分钟）：病例数" = "G (min): cases",
  "参考为 ≥15 的病例" = "Reference cases with Href ≥ 15", "5 分钟：参考标记 → 明确未标记（MCSE）" = "5 min: reference-flagged → not flagged regardless (MCSE)",
  "5 分钟：参考未标记 → 标记" = "5 min: reference-unflagged → flagged", "5 分钟：不可判定" = "5 min: indeterminate", "M3：不可判定比例之差" = "M3: difference in indeterminate proportion",
  "M3：「明确未标记」比例之差" = "M3: difference in not-flagged-regardless proportion", "保留的病例" = "Cases retained", "其中参考标记" = "Of which reference-flagged",
  "模型人群：合格 / 不合格（不在模型中的动脉线病例）" = "Model population: eligible / ineligible (arterial-line cases not in the model)", "节点，分钟（互异）" = "Knots, min (distinct)",
  "权重：最小值–最大值" = "Weights: minimum–maximum", "有效样本量（合格病例数）" = "Effective sample size (eligible cases)", "加权：参考标记 → 明确未标记" = "Weighted: reference-flagged → not flagged regardless",
  "加权 M3：不可判定比例之差" = "Weighted M3: difference in indeterminate proportion", "加权 M3：「明确未标记」比例之差" = "Weighted M3: difference in not-flagged-regardless proportion",
  "重抽样中节点不互异 / 未收敛的次数" = "Resamples with non-distinct knots / without convergence",
  "∣Href − 15∣，分钟" = "∣Href − 15∣, min", "参考标记 / 未标记病例" = "Reference-flagged / unflagged cases", ">5 且 ≤15" = ">5 and ≤15", ">5 且 ≤10" = ">5 and ≤10",
  "最长空档，分钟" = "Longest gap, min", "参考标记的抽样：被判为明确未标记" = "Reference-flagged replicates: not flagged regardless", "参考未标记的抽样：被判为标记" = "Reference-unflagged replicates: flagged",
  "阶段" = "Phase", "相邻点对" = "Adjacent pairs", "数值相同的比例" = "Identical values", "前 15 分钟" = "First 15 minutes", "中间" = "Middle", "后 15 分钟" = "Last 15 minutes",
  # 第 13 节（运行记录）
  "运行" = "Run", "尝试" = "Attempt", "开始" = "Start", "结束" = "End", "用时，分钟" = "Time, min", "退出码" = "Exit code", "新增断点" = "New checkpoints",
  "步骤" = "Step", "第一次运行：用时，分钟" = "Run 1: time, min", "峰值，MB" = "Peak, MB", "第二次运行：用时，分钟" = "Run 2: time, min",
  "读入三个研究队列（含面板 B）" = "Reading the three study cohorts (with Panel B)", "读入病例池" = "Reading the case pool")
tr_cell <- function(s) { s0 <- s; s <- trimws(s)
  if (s %in% names(TRC)) return(unname(TRC[[s]]))
  s <- sub("^([0-9]+) 分钟（程序检查）$", "\\1 min (program check)", s); s <- sub("^([0-9]+) 分钟$", "\\1 min", s)
  s <- sub("^第 ([0-9]+) 行 / 第 ([0-9]+) 行$", "line \\1 / line \\2", s)
  s <- sub("^([0-9,]+) 中 ([0-9.]+%|—)$", "\\2 of \\1", s)
  s <- sub("^是；", "yes; ", s); s <- sub("^否；", "no; ", s); s <- gsub("（是）", " (yes)", s, fixed = TRUE); s <- gsub("（否，改用线性项）", " (no; linear term used)", s, fixed = TRUE)
  s <- gsub("（—†）", " (—†)", s, fixed = TRUE); s <- gsub(" 至 ", " to ", s, fixed = TRUE); s <- gsub("（", " (", s, fixed = TRUE); s <- gsub("）", ")", s, fixed = TRUE)
  s <- gsub("、", ", ", s, fixed = TRUE); s <- gsub("；", "; ", s, fixed = TRUE); s <- gsub("：", ": ", s, fixed = TRUE); s <- sub("; 是$", "; yes", s); s <- sub("; \\*\\*否\\*\\*$", "; **no**", s)
  s <- sub("^\\*\\*否\\*\\*$", "**no**", s); s <- sub("^否$", "no", s)
  if (grepl(HAN, s)) stop("未译的格：", s0)
  s }
tr_row <- function(r) { if (grepl("^\\|[-| ]+\\|$", r)) return(r); cc <- strsplit(r, "|", fixed = TRUE)[[1]]; cc <- cc[-1]
  if (!endsWith(r, "|")) stop("行尾不是 |：", r); paste0("| ", paste(vapply(cc, tr_cell, ""), collapse = " | "), " |") }
u44_en_table <- function(L, a) { b <- a; while (b + 1 <= length(L) && startsWith(L[b + 1], "|")) b <- b + 1; vapply(L[a:b], tr_row, "", USE.NAMES = FALSE) }
u44_sec <- function(L, h) { a <- which(startsWith(L, h)); stopifnot(length(a) == 1); lev <- nchar(sub(" .*$", "", h)); pat <- paste0("^#{1,", lev, "} ")
  b <- a + which(grepl(pat, L[(a + 1):length(L)]))[1] - 1; if (is.na(b)) b <- length(L); c(a, b) }
u44_tables_in <- function(L, rng) { i <- seq(rng[1], rng[2]); st <- i[startsWith(L[i], "|") & !startsWith(L[i - 1], "|")]; st }
