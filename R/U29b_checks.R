# ============================================================
# U29b 登记后核对（2026-10-23；事后；只用暴露数据，不读任何结局；不改任何冻结文件）→ output_safe/U29b_checks.md
#   B1 不在整分钟上的血压记录：R0 与人群 C，四种口径 × 三类来源，台数与记录数（另加一行与冻结代码 meta 口径对照）
#   B2 规格一侧取整的代码路径（引用文件与行号）
#   B3 模块 L 的 bootstrap 失败：代码中的判定、丢弃还是补抽、CI 的来源；日志是否记录原因（只读代码与已有输出，不重跑）
#   B4 次要分析 3 的 ΔAIC 符号（引用代码行）
#   B5 第 6 项中因一边的估计值恰为 0 而被记为「方向不同」的行（用各人群 item 文件中的精确净差）
#   output_safe 的规则：计数 1–10 显示为 <11（0 照写）
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
source("R/U28_lib_m.R"); source("R/U28_lib_c1.R"); source("R/U28_data.R")
mk <- function(v) ifelse(is.na(v), "—", ifelse(v >= 1 & v <= 10, "<11", format(v, big.mark = ",", trim = TRUE)))
md <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", strrep(" --- |", ncol(d))), apply(as.matrix(d), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
lines_of <- function(f, pat) { x <- readLines(f, encoding = "UTF-8", warn = FALSE); i <- grep(pat, x, fixed = TRUE); stopifnot(length(i) >= 1); i }
cite <- function(f, pat, k = 1) { x <- readLines(f, encoding = "UTF-8", warn = FALSE); i <- lines_of(f, pat)[k]; sprintf("`%s` 第 %d 行：`%s`", f, i, trimws(x[i])) }
RUN1 <- file.path(LOCAL_DIR, "U29_real", "run1")
# ---------- B1 ----------
CATS <- c("袖带人工录入", "动脉", "其他")
b1 <- function(pop) {
  if (pop == "C") { d <- load_C(); ids <- d$LOG_ID; raw <- raw_C(ids) } else { a <- r0_ids(); ids <- a$LOG_ID; raw <- raw_R0(ids) }
  rd <- m_readings_mover(raw)                                                        # 冻结代码的第 1 步（与 R/U28_m.R 相同）
  bp <- prep_bp_rows(raw); rm(raw)                                                   # 「全部记录」：能得到 MAP 的流程表行（与 tests/test_U28_m.R 的 M18 相同）
  bp <- bp[, .(LOG_ID, t = as.numeric(t), map, name = FLO_DISPLAY_NAME,
               cat = fifelse(source == "有创动脉", "动脉", fifelse(FLO_DISPLAY_NAME %in% c("BP", "MAP (mmHg)"), "袖带人工录入", "其他")))]
  valid <- bp[map >= MAP_LO & map <= MAP_HI]; stopifnot(nrow(valid) == nrow(rd), identical(sort(valid$t), sort(rd$t)))   # 与冻结代码第 1 步的读数逐条相同
  it <- info_times(ids); tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e); W <- m_windows(rd, tm)
  inwin <- function(x, w) merge(x, w, by = "LOG_ID")[t >= ws & t <= we]                 # 与 m_points 相同：按精确时间戳，闭区间
  defs <- list(`全部记录` = bp, `在引擎时间窗内` = inwin(bp, m_win(W, "eng")), `在规格时间窗内` = inwin(bp, m_win(W, "spec")),
               `第 1 步筛选后仍有效，且在规格时间窗内` = inwin(valid, m_win(W, "spec")), `（对照）第 1 步筛选后仍有效，不限时间窗 = 冻结代码 meta 的口径` = valid)
  tab <- rbindlist(lapply(names(defs), function(k) { x <- defs[[k]]; o <- x[t %% 60 != 0]
    rbindlist(lapply(c(CATS, "合计"), function(cc) { s <- if (cc == "合计") o else o[cat == cc]; a <- if (cc == "合计") x else x[cat == cc]
      data.table(人群 = pop, 口径 = k, 来源 = cc, 台数 = uniqueN(s$LOG_ID), 记录数 = nrow(s), 该口径的全部记录数 = nrow(a)) })) }))
  nm <- bp[t %% 60 != 0, .(n = .N), by = .(cat, name)][order(cat, -n)]
  meta <- fread(file.path(RUN1, sprintf("M_%s_meta.csv", pop)))[[4]]
  list(tab = tab, names = nm, meta = meta, ctrl = tab[口径 == names(defs)[5] & 来源 == "合计"]$台数) }
B <- lapply(c(R0 = "R0", C = "C"), b1)
T1 <- rbindlist(lapply(B, `[[`, "tab"))
c_all <- T1[人群 == "C" & 口径 == "全部记录" & 来源 == "合计"]
ok_c <- c_all$台数 == 104 && c_all$记录数 == 961
ok_meta <- all(vapply(B, function(b) b$ctrl == b$meta, TRUE))
# ---------- B5 ----------
M6 <- fread(file.path(RUN1, "M6_side_by_side.csv"), encoding = "UTF-8")
nd <- rbindlist(lapply(c("R0", "C", "VDB"), function(p) rbindlist(lapply(c("item1", "item2", "item3_vs_spec", "item3_paths"), function(f)
  fread(file.path(RUN1, sprintf("M_%s_%s.csv", p, f)), encoding = "UTF-8")[, .(项 = f, 比较, 子集, 人群 = p, nd = net_diff)]))))
ndw <- dcast(nd, 项 + 比较 + 子集 ~ 人群, value.var = "nd")
X5 <- merge(M6[, .(项, 比较, 子集, R0VDB = R0与VitalDB方向相同, CVDB = C与VitalDB方向相同)], ndw, by = c("项", "比较", "子集"))
stopifnot(nrow(X5) == 37)
z4 <- function(v) ifelse(v == 0, "0（恰为 0）", sprintf("%.4f", v))
PR <- rbind(X5[R0VDB == FALSE, .(项, 比较, 子集, 两个人群 = "R0 与 VitalDB", a = R0, R0, C, VDB)], X5[CVDB == FALSE, .(项, 比较, 子集, 两个人群 = "人群 C 与 VitalDB", a = C, R0, C, VDB)])
PR[, 原因 := fifelse(a == 0 | VDB == 0, "一边恰为 0", "方向确实相反")]
t5 <- PR[, .(两个人群, 项, 比较, 子集, R0 = z4(R0), 人群C = z4(C), VitalDB = z4(VDB), 原因)][order(-(原因 == "一边恰为 0"), 两个人群)]
z <- PR[原因 == "一边恰为 0"]
# ---------- 写报告 ----------
fm <- "R/U28_lib_m.R"; fdr <- "R/U28_m.R"; fl_ <- "R/U28_lib_l.R"; fc <- "R/U28_lib_c1.R"
br <- grep('"R0"|"VDB"|pop ==|pop !=', readLines(fm, encoding = "UTF-8", warn = FALSE))
L <- c("# U29b 登记后核对（事后；只用暴露数据，不读任何结局）", "",
  sprintf("生成时间：%s。脚本 `R/U29b_checks.R`；不改任何冻结文件；计数 1–10 显示为 <11（0 照写）。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  "## B1 不在整分钟上的血压记录", "",
  "- 「全部记录」= 能得到 MAP 的流程表行（`prep_bp_rows`，与单元测试 M18 相同）；「第 1 步筛选后仍有效」= 再去掉 20–200 mmHg 以外的值（与冻结代码 `m_readings_mover` 逐条相同，脚本中断言）。",
  "- 时间窗按精确时间戳、闭区间（与 `m_points` 相同）；引擎时间窗 = 进出手术室（缺失时麻醉起止）；规格时间窗 = 起点定位在有效读数上（`m_windows`），终点出手术室（缺失时麻醉结束）。",
  "- 来源：动脉 = 显示名称含 ART 或 A-line（`prep_bp_rows` 的来源规则）；袖带人工录入 = 其余记录中显示名称为「BP」或「MAP (mmHg)」的（方案 §5 第 3 步称之为 manually entered cuff records）；其他 = 其余袖带记录。",
  "- 「不在整分钟上」= 时间戳的秒数不为 0（`t %% 60 != 0`）。", "",
  md(T1[, .(人群, 口径, 来源, 台数 = mk(台数), 记录数 = mk(记录数), 该口径的全部记录数 = mk(该口径的全部记录数))]), "",
  sprintf("- 人群 C 的「全部记录」：%s 台、%s 条（应为 104 台、961 条）：**%s**。", mk(c_all$台数), mk(c_all$记录数), if (ok_c) "相符" else "不符"),
  sprintf("- 对照行与冻结代码真实运行的 meta（`M_<人群>_meta.csv` 的「有不在整分钟上记录的病例」）：R0 %s 台 vs %s 台；人群 C %s 台 vs %s 台：**%s**。",
          mk(B$R0$ctrl), mk(B$R0$meta), mk(B$C$ctrl), mk(B$C$meta), if (ok_meta) "相同" else "不同"),
  "- 不在整分钟上的记录的显示名称（全部记录口径）：", "",
  md(rbindlist(lapply(names(B), function(p) B[[p]]$names[, .(人群 = p, 来源 = cat, 显示名称 = name, 记录数 = mk(n))]))), "",
  "## B2 规格一侧取整的代码路径", "",
  "- 取整只发生在 `m_points` 中，由参数 `floor_min` 控制；代码库里没有按人群分支：",
  paste0("  - ", cite(fm, "m_points <- function(rd, win, floor_min = FALSE)")), paste0("  - ", cite(fm, "if (floor_min) b[, t := floor(t / 60) * 60]")),
  paste0("  - ", cite(fm, "win <- m_win(W, win_kind); pp <- m_points(rd, win, floor_min)")),
  paste0("  - `m_population` 把同一个参数 `fl` 传给规格一侧的全部计算：第 ", paste(lines_of(fm, ", fl)"), collapse = "、"), " 行（规格组合、顺序敏感性、第一个有效 MAP、D3 五个起点、8 种组合）。"),
  paste0("  - 驱动脚本只在调用时设置 `fl`：", cite(fdr, 'if (pop == "C")'), "（同一条语句末尾 `fl <- TRUE`，见第 ", paste(lines_of(fdr, "fl <- TRUE"), collapse = "、"), " 行）；VitalDB 为 `fl <- FALSE`（第 ",
         paste(lines_of(fdr, "fl <- FALSE"), collapse = "、"), " 行）；之后三个人群都调用同一个 ", cite(fdr, "R <- m_population(rd, tm, art_ref, eng_ref, fl, NBOOT, SEED_BOOT)"), "。"),
  sprintf("  - `%s` 中引用人群名称（\"R0\"、\"VDB\"、pop）的行：%s。", fm, if (length(br)) paste(br, collapse = "、") else "无"),
  "- 结论：R0 与人群 C 的规格一侧走同一条代码路径（`fl = TRUE`），取整对两者一律执行；VitalDB 不取整（它的读数本来就是每分钟中位数）。", "",
  "## B3 模块 L 的 bootstrap 失败", "",
  "- **一次重抽何时记为失败（标准化风险，`l_adjusted`）**：在重抽样本上重新拟合 `l_fit`，以下任一情况记为失败，这次重抽的全部组的标准化风险都记为缺失：",
  paste0("  - ", cite(fl_, "if (fb$ok && length(fb$beta) == length(f$beta) && all(is.finite(fb$beta))) gstd(fb$beta, G, Xc) else rep(NA_real_, length(lv))")),
  "  - 即 `l_fit` 返回 ok = FALSE，或系数个数与全样本模型不同，或有不是有限值的系数。",
  "  - `l_fit` 的规则：", paste0("    - ", cite(fl_, "zero <- any(colSums(G[y == 1, , drop = FALSE]) == 0)"), "：某组（哑变量）在重抽样本中没有事件（包括该组在重抽中完全没有出现）时，不用 logistic，直接用 Firth；"),
  paste0("    - ", cite(fl_, "if (!zero) { f <- fit_logit(cbind(1, X), y, seq_len(ncol(G)) + 1)"), "：否则先用 logistic；v1.1 规则或稳定性检查不通过时改用 Firth；"),
  paste0("    - Firth 出错（", cite(fl_, "if (is.null(g)) return(list(ok = FALSE, method = \"Firth\"))"), "）或没有达到 logistf 的收敛标准（", cite(fl_, "return(list(ok = FALSE, method = \"Firth\"))", 2), "）→ ok = FALSE。"),
  "- **一次重抽何时记为失败（两个标记的 OR，`l_flag_or`）**：每个标记各拟合一次 `l_fit`（一列标记 + 核心协变量），ok = FALSE 时该标记这次的系数记为缺失：",
  paste0("  - ", cite(fl_, "b1 <- function(flag, i) { r <- l_fit(")), paste0("  - ", cite(fl_, "rat <- bs[, 2] - bs[, 1]"), "：两个 OR 之比在任一个缺失时缺失。"),
  "- **丢弃还是补抽**：丢弃，不补抽。重抽次数固定为 2,000（种子固定），失败的那次只记为缺失。",
  "- **CI 的来源**：都只来自成功的重抽：",
  paste0("  - 标准化风险：", cite(fl_, "lo = ifelse(rep_ok, apply(bs, 2, quantile, .025, na.rm = TRUE), NA_real_)"), "（na.rm = TRUE）；报告的失败次数为 ", cite(fl_, "bootstrap_failed = sum(is.na(bs[, 1]))"), "。"),
  paste0("  - 两个标记的 OR：", cite(fl_, "OR_参照_lo = exp(quantile(bs[, 1], .025, na.rm = TRUE))"), "；每个 OR 的 CI 只用该标记拟合成功的重抽，两者之比只用两个都成功的重抽；报告的失败次数为 ", cite(fl_, "bootstrap_failed = sum(is.na(rat))"), "（即两者之比的缺失次数）。"),
  "- **失败原因**：日志未记录。代码只计数，不记录每次失败的原因（是哪一组没有事件或没有出现、logistic 还是 Firth、出错还是不收敛），运行日志中也没有逐次的原因；按指令不为此重跑。", "",
  "## B4 次要分析 3 的 ΔAIC 符号", "",
  paste0("- ", cite(fc, "i30 = as.numeric(d$H1 >= 30)"), "：指示 = 引擎分钟 ≥ 30。"),
  paste0("- ", cite(fc, "a <- est_logit(sub(SETS(DS, s), idx), cbind(i30 = DS$i30[idx]), y[idx], \"i30\")"), "：a = ≥30 分钟指示的模型，b = 线性分钟（每 10 分钟）的模型，同一调整集、同一批病例。"),
  paste0("- ", cite(fc, "delta_aic = if (a$ok && b$ok) a$aic - b$aic else NA_real_"), "。"),
  "- 结论：ΔAIC = AIC(≥30 分钟指示) − AIC(线性分钟)，负值表示指示拟合更好。U29 的结果 O2 −2.823、O4 −1.352（output_safe/U29_results.md 第 3 节）。", "",
  "## B5 第 6 项中估计值恰为 0 的行", "",
  paste0("- 判定方向的代码：", cite(fm, "R0与VitalDB方向相同 = sign(nd_R0) == sign(nd_VDB)"), "；`sign(0)` = 0，所以一边恰为 0、另一边不为 0 时记为「方向不同」（两边都为 0 时记为相同）。冻结输出不改。"),
  sprintf("- 37 行中被记为方向不同的：R0 与 VitalDB %d 处，人群 C 与 VitalDB %d 处（共 %d 处）。逐处分类如下（净差为各人群 item 文件中的精确值）：因一边的估计值恰为 0 的 %d 处，两边都不为 0、方向确实相反的 %d 处。",
          sum(!X5$R0VDB), sum(!X5$CVDB), nrow(PR), nrow(z), nrow(PR) - nrow(z)), "", md(t5))
writeLines(L, file.path(OUT_DIR, "U29b_checks.md"), useBytes = TRUE)
cat("B1 C all-records check:", if (ok_c) "OK" else "MISMATCH", "; meta reconciliation:", if (ok_meta) "OK" else "DIFFERENT", "; B5 rows:", nrow(z), "\n")
if (!ok_c) quit(status = 1)
