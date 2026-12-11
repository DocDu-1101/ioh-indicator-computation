# ============================================================
# U71 步骤 2：选例（指令第 2 版第 3 节；方案 protocol/U71_plan.md 第 3 节，tag u71-plan-r1）
#   输入：v3-real-r1 的逐例 module M 结果（LOCAL_DIR/U29_real/run1/M_C_cases.csv、M_VDB_cases.csv；U30、U34、U65 核对时用的逐例文件）。
#     读入时只取 5 列：LOG_ID（病例键）、art（动脉线：窗口内至少 10 条有效动脉记录）、spec_defined、spec_dur（规格窗口长度）、spec_gt_bound（规格组合 >15 的分类）。不读结局
#   第 5 层：U34 只写了汇总 CSV（R/U34_run.R 第 41、78、97–98 行），没有逐例的「未覆盖时间全在最后读数之后」标识，所以照指令改用全部 VitalDB 动脉不确定病例
#   规则（方案第 3 节，冻结）：每层只取窗口长度不超过该层中位数的病例；set.seed(20261108)；按第 1 至第 6 层的顺序每层抽 1 例；再用同一随机流把 6 例的顺序打乱；
#     某层合格例数为 0：从同一数据库、同一监测方式的另一分类中抽（按 flag、indet、noflag 的顺序取第一个有病例的分类，同样只取窗口长度不超过中位数的），照实记录
#   输出：derived_local/U71/U71_病例单.csv（顺序号、数据库、病例键；不写层与分类）；output_safe/U71_selection_summary.md（每层例数与合格例数、第 5 层的定义；不写任何逐例信息）
#   层与顺序号的对应不留明文：步骤 3（R/U71_program_values.R）在自己的进程中 source 本文件，调用 u71_select() 重算，并核对与病例单相同
#   只打印例数；不打印病例键、窗口长度或分类。运行：Rscript R/U71_select.R write
# ============================================================
suppressPackageStartupMessages(library(data.table))
u71_select <- function() {
  REG <- file.path(LOCAL_DIR, "U29_real", "run1")
  COLS <- c("LOG_ID", "art", "spec_defined", "spec_dur", "spec_gt_bound")
  rc <- function(pop) { x <- fread(file.path(REG, sprintf("M_%s_cases.csv", pop)), select = COLS, colClasses = list(character = "LOG_ID"), showProgress = FALSE)
    stopifnot(identical(sort(names(x)), sort(COLS)), !anyDuplicated(x$LOG_ID)); x[spec_defined == TRUE] }
  D <- list(C = rc("C"), VDB = rc("VDB"))
  stopifnot(nrow(D$C) == 1690L, nrow(D$VDB) == 1363L, sum(D$C$art) == 534L, sum(D$VDB$art) == 745L,
            all(c(D$C$spec_gt_bound, D$VDB$spec_gt_bound) %in% c("flag", "indet", "noflag")), !anyNA(D$C$spec_dur), !anyNA(D$VDB$spec_dur))
  ST <- data.table(层 = 1:6, 数据库 = c("MOVER 确认队列", "MOVER 确认队列", "MOVER 确认队列", "MOVER 确认队列", "VitalDB", "VitalDB"), pop = c("C", "C", "C", "C", "VDB", "VDB"),
                   art = c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE), cls = c("flag", "indet", "indet", "noflag", "indet", "flag"))
  set.seed(20261108)
  P <- lapply(seq_len(nrow(ST)), function(i) { s <- ST[i]; x <- D[[s$pop]]; used <- s$cls; pool <- x[art == s$art & spec_gt_bound == used]; n_layer <- nrow(pool)
    if (!nrow(pool)) for (alt in setdiff(c("flag", "indet", "noflag"), s$cls)) { pool <- x[art == s$art & spec_gt_bound == alt]; if (nrow(pool)) { used <- alt; break } }
    if (!nrow(pool)) stop(sprintf("第 %d 层及其补抽的分类都没有合格病例", s$层))
    el <- sort(pool[spec_dur <= median(pool$spec_dur)]$LOG_ID, method = "radix")
    list(key = el[sample.int(length(el), 1L)], n_layer = n_layer, n_pool = nrow(pool), n_el = length(el), used = used, fallback = used != s$cls) })
  sh <- sample.int(nrow(ST))                                                       # 顺序号 j 对应第 sh[j] 层
  keys <- vapply(P, `[[`, "", "key")
  list(ST = ST, P = P, sh = sh, cases = data.table(顺序号 = seq_along(sh), 数据库 = ST$数据库[sh], 病例键 = keys[sh], 层 = sh, pop = ST$pop[sh]))
}

if (sys.nframe() == 0L) {                                                        # 只在直接运行时写出（步骤 3 source 本文件时不写）
  stopifnot(identical(commandArgs(TRUE), "write"))
  source("config.R")
  if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) stop("停止：U_REAL_OUTCOME 不为空")
  S <- u71_select()
  OD <- file.path("derived_local", "U71"); dir.create(OD, recursive = TRUE, showWarnings = FALSE)
  FL <- file.path(OD, "U71_病例单.csv")
  fwrite(S$cases[, .(顺序号, 数据库, 病例键)], FL, bom = TRUE)
  P <- S$P; ST <- S$ST
  cls_lab <- c(flag = "标记", indet = "不确定", noflag = "明确不标记")
  L <- c("# U71 步骤 2：选例摘要（R/U71_select.R 自动生成）", "",
    sprintf("生成：%s。方案 `protocol/U71_plan.md`（tag u71-plan-r1）第 3 节；种子 20261108。本文件不含任何病例键、窗口长度或逐例分类。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
    "- 输入：v3-real-r1 的逐例 module M 结果（确认队列 1,690 例、VitalDB 1,363 例；读入时只取病例键、动脉线标识、规格时间窗是否有定义、规格窗口长度、规格组合 >15 的分类 5 列，不读结局）。",
    "- 动脉线：窗口内至少 10 条有效动脉记录（逐例文件的 art；确认队列 534 例、VitalDB 745 例，与登记结果相同）。分类：规格组合（全分辨率、较高值、5 分钟沿用）>15 的分类。",
    "- **第 5 层的定义：**U34 只写了汇总 CSV，没有逐例的「未覆盖时间全在最后读数之后」标识，所以照指令第 3 节改用**全部 VitalDB 动脉不确定病例**。",
    "- 每层只取规格窗口长度不超过该层中位数的病例；按第 1 至第 6 层的顺序每层抽 1 例，再用同一随机流把 6 例的顺序打乱。病例单只写顺序号、数据库与病例键，不写层与分类。", "",
    "| 层 | 数据库 | 监测方式 | 分类（>15） | 该层例数 | 合格例数（窗口长度 ≤ 该层中位数） | 抽中例数 | 补抽 |", "|---|---|---|---|---|---|---|---|",
    vapply(seq_len(nrow(ST)), function(i) sprintf("| %d | %s | %s | %s | %s | %s | 1 | %s |", ST$层[i], ST$数据库[i], if (ST$art[i]) "动脉" else "袖带", cls_lab[[ST$cls[i]]],
      format(P[[i]]$n_layer, big.mark = ","), format(P[[i]]$n_el, big.mark = ","), if (P[[i]]$fallback) sprintf("是（从「%s」中抽）", cls_lab[[P[[i]]$used]]) else "否"), ""), "",
    sprintf("- 合计抽中 %d 例（MOVER 确认队列 %d 例、VitalDB %d 例）。病例单 `derived_local/U71/U71_病例单.csv`（不进 git，不显示）：%d 行，MD5 %s。", nrow(S$cases), sum(S$cases$pop == "C"), sum(S$cases$pop == "VDB"),
            nrow(S$cases), unname(tools::md5sum(FL))),
    "- 层与顺序号的对应没有写成明文：步骤 3 在自己的进程中用同一规则与种子重算，并核对与病例单相同。")
  writeLines(L, file.path("output_safe", "U71_selection_summary.md"), useBytes = TRUE)
  cat(sprintf("U71 select: %d cases (C %d, VDB %d); eligible per layer %s; fallback %d\n", nrow(S$cases), sum(S$cases$pop == "C"), sum(S$cases$pop == "VDB"),
              paste(vapply(P, `[[`, 0L, "n_el"), collapse = "/"), sum(vapply(P, `[[`, TRUE, "fallback"))))
}
