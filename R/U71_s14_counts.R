# ============================================================
# U71 补充 02 第 3 节：S-14（第 3 版）的计数核对（只读已有输出，不重跑）→ manuscript/_supp_parts/R27e_S14_counts.md（精确数；不写进 output_safe）
#   来源：U42 第 4.2 步的精确数版本 manuscript/_supp_parts/U42_impact_counts_exact.md（R/U42_impact.R 第 111 行写出）第 2 节「敏感性计数」的表；
#     另与 output_safe/U42_impact_counts.md（计数 1–10 显示为 <11）逐格对照：遮蔽的格在精确数版本中须为 1–10，其余须相等
#   取值（S-14 第 3 版「CC 要核对、填写的」）：
#     [n_V] = VitalDB 队列 6 种组合中 (a) 再改变的病例数的最大值；[k] = 三个队列、两种规则、所有组合中 (a) 分类改变的最大值；
#     [t] = 三个队列所有组合中 (b) 相等并因此沿用的病例数的最大值；[t_P] = VitalDB 病例池的这一数；
#     ≥15 规则下的方向：精确数版本只有 >15 的「更正 × (a)」交叉表，≥15 只有改变的例数 → 「没有交叉表」，用备用写法（[k] 取 >15，[k2] 取 ≥15）
#   核对（不一致即停）：31、21（确认、发现队列 (a) 病例数最大值）、396、25（两个病例池的这一数）、26、19（MOVER 病例池 >15、≥15 分类改变）、14（MOVER 病例池 (b) 病例数）
#   只读汇总计数，没有逐例信息。运行：Rscript --vanilla R/U71_s14_counts.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
FE <- file.path("manuscript", "_supp_parts", "U42_impact_counts_exact.md"); FO <- file.path("output_safe", "U42_impact_counts.md")
stopifnot(system2("git", c("diff", "--quiet", "HEAD", "--", FE)) == 0L)
tab2 <- function(f) { x <- rd(f); a <- which(startsWith(x, "## 2. ")); stopifnot(length(a) == 1); y <- x[(a + 1):length(x)]
  y <- y[startsWith(y, "| ") & !startsWith(y, "| 人群") & !startsWith(y, "|---")]
  m <- do.call(rbind, lapply(strsplit(y, "|", fixed = TRUE), function(p) trimws(p[2:12]))); stopifnot(ncol(m) == 11)
  d <- as.data.frame(m, stringsAsFactors = FALSE); names(d) <- c("pop", "combo", "sa_n", "sa_HtoU", "sa_NHtoU", "sa_gt", "sa_ge", "xt_gt", "eq_n", "eq_min", "part"); d }
E <- tab2(FE); O <- tab2(FO); stopifnot(nrow(E) == 20, identical(E[, 1:2], O[, 1:2]))
num <- function(v) as.numeric(gsub(",", "", v))
CNT <- c("sa_n", "sa_gt", "sa_ge", "eq_n", "part")
mask_ok <- all(vapply(CNT, function(k) all(ifelse(O[[k]] == "<11", num(E[[k]]) >= 1 & num(E[[k]]) <= 10, num(O[[k]]) == num(E[[k]]))), TRUE))
for (k in CNT) E[[k]] <- num(E[[k]])
grp <- function(p) ifelse(startsWith(p, "确认队列"), "C", ifelse(startsWith(p, "发现队列"), "R0", ifelse(startsWith(p, "VitalDB v1.1"), "VDB", ifelse(startsWith(p, "MOVER 全库"), "MOVER_pool", "VDB_pool"))))
E$g <- grp(E$pop); stopifnot(all(table(E$g)[c("C", "R0", "VDB")] == 6), sum(E$g == "MOVER_pool") == 1, sum(E$g == "VDB_pool") == 1)
mx <- function(g, k) max(E[[k]][E$g %in% g])
coh <- c("C", "R0", "VDB")
V <- list(n_V = mx("VDB", "sa_n"), k = max(mx(coh, "sa_gt"), mx(coh, "sa_ge")), k_gt = mx(coh, "sa_gt"), k2_ge = mx(coh, "sa_ge"), t = mx(coh, "eq_n"), t_P = mx("VDB_pool", "eq_n"))
CHK <- c(`31` = mx("C", "sa_n") == 31, `21` = mx("R0", "sa_n") == 21, `396` = mx("MOVER_pool", "sa_n") == 396, `25` = mx("VDB_pool", "sa_n") == 25,
         `26` = mx("MOVER_pool", "sa_gt") == 26 && max(E$sa_gt[E$g %in% c("MOVER_pool", "VDB_pool")]) == 26, `19` = mx("MOVER_pool", "sa_ge") == 19 && max(E$sa_ge[E$g %in% c("MOVER_pool", "VDB_pool")]) == 19,
         `14` = mx("MOVER_pool", "eq_n") == 14)
# >15 交叉表：每一行改变的例数都等于「noflag→indet」的例数（即只有这一个方向）
xt_only <- all(vapply(seq_len(nrow(E)), function(i) { s <- E$xt_gt[i]; if (E$sa_gt[i] == 0) return(s == "—")
  parts <- strsplit(s, "；", fixed = TRUE)[[1]]; length(parts) == 1 && startsWith(parts, "noflag→indet ") && num(sub("^noflag→indet ", "", parts)) == E$sa_gt[i] }, TRUE))
ge_tab <- FALSE                                                                     # 精确数版本没有 ≥15 的「更正 × (a)」交叉表（表头只有 >15 一列）
hdr_ok <- any(grepl("(a) 更正 × (a)（>15）", rd(FE), fixed = TRUE)) && !any(grepl("(a) 更正 × (a)（≥15）", rd(FE), fixed = TRUE))
if (!all(CHK) || !mask_ok) stop("S-14 的数与精确数版本不一致：", paste(names(CHK)[!CHK], collapse = "、"), if (!mask_ok) "；遮蔽版与精确数版本不一致" else "")
TXT <- sprintf(paste0("For one situation, the protocol and a summary statement in the implementation notes frozen with the registration disagreed: a cuff value higher than the valid median, recorded in the last minute of the window and followed by an invalid window. ",
  "The frozen behavior, which follows the protocol (§5, steps 4 and 6) and carries that value forward, was kept. A cuff value equal to the median, which the protocol does not address, is treated in the same way, as the correction plan stated before the correction; ",
  "this applied to at most %d arterial-line cases in a cohort and to 14 and %d cases of the MOVER and VitalDB case pools (U42 step 4.2). Under the other reading, in the median combinations used for reported results, uncovered time rose in up to 31, 21 and %d arterial-line cases of the confirmation, discovery and VitalDB cohorts and in 396 and 25 arterial-line cases of the MOVER and VitalDB case pools; ",
  "under the >15-minute rule, classifications changed only from not flagged regardless to indeterminate, in up to %d cases in a cohort and 26 in a case pool, and no flagged classification changed in any median combination used for reported results; ",
  "under the ≥15-minute rule, up to %d classifications changed in a cohort and 19 in a case pool (direction not tabulated) (U42 step 4.2; public code repository: output_safe/U42_impact_counts.md, where counts below 11 are suppressed). ",
  "This other reading is the one behind the single discrepancy in the test cases of U68b."), V$t, V$t_P, V$n_V, V$k_gt, V$k2_ge)
L <- c("# R27e：S-14（第 3 版）的计数（精确数；U71 补充 02 第 3 节；R/U71_s14_counts.R 自动生成）", "",
  sprintf("生成：%s。来源：U42 第 4.2 步的精确数版本 `manuscript/_supp_parts/U42_impact_counts_exact.md`（MD5 %s；R/U42_impact.R 写出，最后提交 e57abb1），只读已有输出，没有重跑。补充材料用精确数，所以本文件不放进 output_safe。",
          format(Sys.time(), "%Y-%m-%d %H:%M"), md5(FE)), "",
  "## 1. 占位符的精确数", "",
  "| 占位符 | 含义（S-14 第 3 版） | 精确数 | 取自 |", "|---|---|---|---|",
  sprintf("| [n_V] | VitalDB 队列 6 种组合中，(a) 读法再改变的最大例数 | %d | VitalDB v1.1 各行「(a) 在更正之外再改变的病例」的最大值 |", V$n_V),
  sprintf("| [k] | 三个队列、两种规则、所有组合中 (a) 分类改变的最大例数 | %d | 三个队列各行「(a) >15 分类改变」「(a) ≥15 分类改变」的最大值 |", V$k),
  sprintf("| [k]（备用写法，>15） | 三个队列所有组合中 >15 规则下 (a) 分类改变的最大例数 | %d | 「(a) >15 分类改变」的最大值 |", V$k_gt),
  sprintf("| [k2]（备用写法，≥15） | 三个队列所有组合中 ≥15 规则下 (a) 分类改变的最大例数 | %d | 「(a) ≥15 分类改变」的最大值 |", V$k2_ge),
  sprintf("| [t] | 三个队列所有组合中，(b) 相等并因此沿用的最大例数 | %d | 三个队列各行「(b) 相等并因此沿用：病例」的最大值 |", V$t),
  sprintf("| [t_P] | VitalDB 病例池的 (b) 例数 | %d | VitalDB 病例池一行 |", V$t_P), "",
  "## 2. 与精确数版本核对的数", "",
  "| 数 | 含义 | 相同 |", "|---|---|---|",
  sprintf("| %s | %s | %s |", names(CHK), c("确认队列 (a) 再改变的病例数最大值", "发现队列 (a) 再改变的病例数最大值", "MOVER 病例池 (a) 再改变的病例数", "VitalDB 病例池 (a) 再改变的病例数",
    "病例池 >15 分类改变的最大值（MOVER 病例池）", "病例池 ≥15 分类改变的最大值（MOVER 病例池）", "MOVER 病例池 (b) 相等并因此沿用的病例数"), ifelse(CHK, "是", "**否**")), "",
  sprintf("- 31、21、396、25、26、19、14 与精确数版本都相同：%s。", if (all(CHK)) "是" else "**否**"),
  sprintf("- 遮蔽版 `output_safe/U42_impact_counts.md` 与精确数版本逐格对照（遮蔽的格在精确数版本中为 1–10，其余相等）：%s。", if (mask_ok) "是" else "**否**"), "",
  "## 3. 分类改变的方向", "",
  sprintf("- **>15 规则：**20 行的「更正 × (a)（>15）」交叉表中，每行改变的例数都等于「明确不标记 → 不确定」的例数（没有改变的行写「—」）：%s。所以 >15 规则下只有「明确不标记 → 不确定」，没有任何标记分类改变。", if (xt_only) "是" else "**否**"),
  sprintf("- **≥15 规则：没有交叉表。**精确数版本只有 >15 的交叉表（表头核对：%s），≥15 只有改变的例数（三个队列最大 %d，MOVER 病例池 19）。方向不能从现有输出得出，按指令不重跑。", if (hdr_ok) "只有 >15 一列" else "**表头与预期不同**", V$k2_ge), "",
  "## 4. 应使用的写法", "",
  "- **用备用写法**（S-14 第 3 版：「否，或现有输出中没有 ≥15 的交叉表」），≥15 的方向写 `direction not tabulated`。",
  "- 两处改动：把「under either rule, … indeterminate, in up to [k] cases in a cohort and 26 in a case pool」换成备用句，并删去其后的「No flagged classification changed in any median combination used for reported results.」（备用句已含这一点）。",
  "- 填入精确数后的全文（供 Claude 组装 v18 时核对，不是本轮的改稿）：", "", "```", TXT, "```")
writeLines(L, file.path("manuscript", "_supp_parts", "R27e_S14_counts.md"), useBytes = TRUE)
cat(sprintf("S-14 counts: checks %d/%d; mask consistent %s; >15 only noflag->indet %s; >=15 table %s\n", sum(CHK), length(CHK), mask_ok, xt_only, ge_tab))
