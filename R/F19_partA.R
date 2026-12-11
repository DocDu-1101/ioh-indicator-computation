# ============================================================
# F19 A 部分（事后方案 protocol/F19_plan.md §2，tag f19-plan-r1；补充 19 第 2 节）：只用暴露数据与协变量，不读结局，不用口令
#   运行（仓库根目录，经 manuscript/_v18_build/rwait_r5.sh；不加 --vanilla，同 R/U33_run.R）：F19_RUN=A_run1 Rscript R/F19_partA.R <R0|C|VDB|report>
#   每个队列一个进程，最后 report 汇总；两次独立运行 A_run1、A_run2
#   冻结代码只读，不改：
#     模块 M：tag v3-real-r1 的 R/U28_lib_m.R（第 1 项、U33 所用；boot_net、kappa2、reclass）；tag u42-d3fix-code-r1 的 R/U28_lib_m.R（更正后的 m_segments_d3，第 2 项）
#     U33：tag u33-r1 的 R/U33_run.R 的读数与 G1/G2 部分（第 13 行到写计数文件之前；去掉输出目录两行，模块 M 库改用上面 v3-real-r1 的副本），G3 只调用它定义的 m_population_g2
#   冻结输出只读：derived_local/U29_real/run1/M_<队列>_{cases,item1,item2}.csv（v3-real-r1）、derived_local/U33/run1/U33_<队列>_<变体>_item1.csv（u33-r1）
#   A1：照冻结种子（SEED_BOOT + 比较序号）重做 2,000 次重抽样，先核净差上下限与冻结输出逐字相同，再取 kappa 的百分位区间
#   A2：冻结的 reclass（参照 = 先合并来源，比较 = 先各自沿用再取高值），种子 20261207；点估计先与方案 A2 的计数核对
#   A3：人群 C 的 neo_any3、nonelective；R0 的候选队列 site；VitalDB 的 emop_i（U_vitaldb_prep.R 第 27 行）
#   输出（汇总数，没有逐例）：manuscript/_supp_parts/F19_runs/<RUN>/F19_A{0,1,2,3}_<队列>.csv；report 写 F19_A_results_exact.md 与 output_safe/F19/<RUN>/F19_A_results.md
# ============================================================
if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) stop("已拦截：A 部分不用口令，U_REAL_OUTCOME 不应设置")
RUN <- Sys.getenv("F19_RUN"); stopifnot(RUN %in% c("A_run1", "A_run2"))
arg <- commandArgs(TRUE)[1]; stopifnot(arg %in% c("R0", "C", "VDB", "report"))
EXD <- file.path("manuscript", "_supp_parts", "F19_runs", RUN); OSD <- file.path("output_safe", "F19", RUN)
dir.create(EXD, recursive = TRUE, showWarnings = FALSE); dir.create(OSD, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages(library(data.table)); source("R/F19_lib.R")
sha <- function(f) digest::digest(file = f, algo = "sha256")
gshow <- function(spec) { tf <- tempfile(fileext = ".R"); st <- system2("git", c("show", spec), stdout = tf); stopifnot(identical(as.integer(st), 0L), file.size(tf) > 0); tf }
gblob <- function(spec) system2("git", c("rev-parse", spec), stdout = TRUE)
POPS <- c(C = "确认队列（人群 C）", R0 = "发现队列（R0）", VDB = "VitalDB")
PUB <- list(K1 = c(C = "0.935", R0 = "0.947", VDB = "0.950"), K2 = c(C = "0.941", R0 = "0.951", VDB = "0.962"),
            K3 = c(C = "0.916", R0 = "0.911", VDB = "0.946"), K4 = c(C = "0.740", R0 = "0.796", VDB = "0.835"))
A2EXP <- list(C = list(全部 = c(1690, 488, 443), 动脉线 = c(534, 248, 203)), R0 = list(全部 = c(730, 265, 250), 动脉线 = c(320, 181, 166)),
              VDB = list(全部 = c(1363, 475, 451), 动脉线 = c(745, 293, 269)))           # n、先合并来源标记数、另一顺序标记数（方案 A2 的表）
SEED_A2 <- 20261207L

if (arg != "report") {
  pop <- arg
  # ---------- 冻结代码 ----------
  LIB_V3 <- gshow("v3-real-r1:R/U28_lib_m.R"); LIB_FIX <- gshow("u42-d3fix-code-r1:R/U28_lib_m.R"); U33S <- gshow("u33-r1:R/U33_run.R")
  u33 <- readLines(U33S, encoding = "UTF-8")
  a <- grep('^source\\("config.R"\\)', u33); b <- grep("^fwrite\\(rbindlist\\(CNT\\)", u33); stopifnot(length(a) == 1, length(b) == 1, a < b)
  code <- u33[a:(b - 1)]; drop <- grepl("^OUT <- |^of <- ", code); stopifnot(sum(drop) == 2); code <- code[!drop]
  i <- which(code == 'source("R/U28_lib_m.R"); source("R/U28_data.R")'); stopifnot(length(i) == 1)
  code[i] <- sprintf('source("%s"); source("R/U28_data.R")', gsub("\\\\", "/", LIB_V3))
  stopifnot(!any(grepl("fwrite|writeLines|saveRDS|U_REAL_OUTCOME|u28_mode|mover_quantities|vdb_quantities|c_outcomes|r0_outcomes", code)))   # 只有读数与计数，不写文件、不碰结局
  eval(parse(text = code, encoding = "UTF-8"), envir = globalenv())                 # 定义 rd、rd2、tm、art_ref、eng_ref、fl、X、chg、m_population_g2 等（与 u33-r1 相同）
  stopifnot(identical(pop, commandArgs(TRUE)[1]), NBOOT == 2000, SEED_BOOT == 20261101L)
  EF <- new.env(parent = globalenv()); sys.source(LIB_FIX, envir = EF, keep.source = FALSE)   # 更正后的模块 M 库（只用于第 2 项）
  stopifnot(identical(deparse(boot_net), deparse(EF$boot_net)), identical(deparse(kappa2), deparse(EF$kappa2)), identical(deparse(reclass), deparse(EF$reclass)))
  REGD <- file.path("derived_local", "U29_real", "run1"); U33D <- file.path("derived_local", "U33", "run1")
  rdcsv <- function(f, ...) fread(f, encoding = "UTF-8", ...)
  f_cases <- file.path(REGD, sprintf("M_%s_cases.csv", pop)); f_it1 <- file.path(REGD, sprintf("M_%s_item1.csv", pop)); f_it2 <- file.path(REGD, sprintf("M_%s_item2.csv", pop))
  cs <- rdcsv(f_cases, colClasses = list(character = "LOG_ID")); stopifnot(!is.unsorted(cs$LOG_ID, strictly = TRUE), setequal(cs$LOG_ID, ids))
  it1 <- rdcsv(f_it1, colClasses = "character"); it2 <- rdcsv(f_it2, colClasses = "character")
  row_txt <- function(tab, lab, sub) { r <- tab[比较 == lab & 子集 == sub]; stopifnot(nrow(r) == 1); r }
  dt_txt <- function(x) { tf <- tempfile(fileext = ".csv"); on.exit(unlink(tf)); fwrite(x, tf); fread(tf, colClasses = "character", encoding = "UTF-8") }
  A1 <- list(); A0 <- list()
  addA0 <- function(f, role) A0[[length(A0) + 1]] <<- data.table(队列 = pop, 文件 = f, 用途 = role, sha256 = sha(f))
  addA0(f_cases, "v3-real-r1 模块 M 逐台分类（第 1 项、A2；K4 的冻结版本对照）"); addA0(f_it1, "v3-real-r1 第 1 项（K1、K2 的净差上下限）"); addA0(f_it2, "v3-real-r1 第 2 项（K4 的净差上下限；起点 0 分钟一行在 u42-d3fix-r1 中不变）")
  # 一行 A1：ref、comp、种子、冻结的那一行（文字）；frow_new：冻结函数在本次重算的同一行（K3、K4；可为 NULL）
  one_k <- function(key, ref, comp, em, seed, stored, frow_new = NULL, note = "") {
    w <- f19_boot(ref, comp, NBOOT, seed, kappa2); bn <- boot_net(ref, comp, NBOOT, seed)
    net_same <- identical(f19_txt(w$net[1]), stored$net_lo) && identical(f19_txt(w$net[2]), stored$net_hi)
    k0 <- kappa2(ref, comp); kci <- if (net_same) f19_kci(w$kap) else list(ok = NA, n_undef = NA_integer_, lo = NA_real_, hi = NA_real_)
    frs <- if (is.null(frow_new)) NA else identical(as.list(frow_new), as.list(stored))
    data.table(行 = key, 队列 = pop, 比较 = stored$比较, 子集 = stored$子集, 种子 = seed, n = length(ref), 公布kappa = PUB[[key]][[pop]], kappa重算 = k0,
               kappa存储 = stored$kappa, kappa与存储逐字相同 = identical(f19_txt(k0), stored$kappa), kappa与公布三位相同 = identical(sprintf("%.3f", k0), PUB[[key]][[pop]]),
               net_lo存储 = stored$net_lo, net_hi存储 = stored$net_hi, net_lo重算 = f19_txt(w$net[1]), net_hi重算 = f19_txt(w$net[2]), 净差上下限逐字相同 = net_same,
               冻结boot_net与包装相同 = identical(bn, w$net), 冻结函数整行重现 = frs, kappa无定义次数 = kci$n_undef, kappa_lo = kci$lo, kappa_hi = kci$hi, 说明 = note) }
  # ---------- K1、K2：v3-real-r1 的逐台分类（种子 SEED_BOOT + 1、+ 2：m_population 中第 1、2 个比较） ----------
  dd <- cs[spec_defined == TRUE]
  s1 <- row_txt(it1, "引擎 >15 vs 规格 >15", "全部"); s2 <- row_txt(it1, "引擎 ≥15 vs 规格 ≥15（敏感性）", "全部")
  stopifnot(identical(as.integer(s1$n), nrow(dd)))
  A1$K1 <- one_k("K1", dd$eng_gt, dd$spec_gt, dd$eng_H, SEED_BOOT + 1L, s1, note = "逐台分类取冻结运行已存的派生文件")
  A1$K2 <- one_k("K2", dd$eng_ge, dd$spec_ge, dd$eng_H, SEED_BOOT + 2L, s2, note = "逐台分类取冻结运行已存的派生文件")
  # ---------- K3：U33 G3（G1 + G2）；G1 没有排除时 G3 即 G2（u33-r1 的规则）。U33 没有存逐台分类，用冻结函数只就暴露数据重算 ----------
  vv <- if (!any(X$ex1)) "G2" else "G3"; keep <- X$LOG_ID[!X$ex1]; ak <- intersect(art_ref, keep); k <- function(x) x[LOG_ID %in% keep]
  R3 <- m_population_g2(k(rd2), k(tm), ak, k(eng_ref), fl, NBOOT, SEED_BOOT, rd_eng = k(rd))
  f_u33 <- file.path(U33D, sprintf("U33_%s_%s_item1.csv", pop, vv)); u3 <- rdcsv(f_u33, colClasses = "character"); addA0(f_u33, sprintf("u33-r1 %s 第 1 项（K3 的净差上下限%s）", vv, if (vv == "G2") "；G1 没有排除，G3 即 G2" else ""))
  s3 <- row_txt(u3, "引擎 >15 vs 规格 >15", "全部"); n3 <- dt_txt(R3$item1)[比较 == "引擎 >15 vs 规格 >15" & 子集 == "全部"]
  d3c <- R3$cases[spec_defined == TRUE]
  A1$K3 <- one_k("K3", d3c$eng_gt, d3c$spec_gt, d3c$eng_H, SEED_BOOT + 1L, s3, n3, sprintf("U33 没有存逐台分类：用 u33-r1 的冻结代码（m_population_g2，%s）只就暴露数据重算；冻结函数重算的第 1 项整行与存储的逐字比较", vv))
  # ---------- K4：第 2 项，起点 0 分钟，动脉线（u42-d3fix-r1）。更正后的逐台分类用 u42-d3fix-code-r1 的冻结函数只就暴露数据重算 ----------
  W <- EF$m_windows(rd, tm); rda <- rd[LOG_ID %in% art_ref]; Wa <- W[LOG_ID %in% art_ref]
  D30 <- EF$m_run(rda, Wa, "spec", "spec", EF$CARRY_SPEC, 0L, FALSE, fl)
  da <- cs[art == TRUE & spec_defined == TRUE]; fx <- D30$gt[match(da$LOG_ID, D30$LOG_ID)]; stopifnot(!anyNA(fx))
  same_case <- identical(as.logical(fx), as.logical(da$d3_0_gt))
  s4 <- row_txt(it2, "规格全分辨率 vs 五分钟中位数（起点 0 分钟）", "动脉线")
  sk4 <- 3L * 4L + 1L                                                               # 第 1 项 3 个子集 × 4 个比较之后，第 2 项起点 0 为第 13 个比较
  n4 <- dt_txt(cbind(data.table(比较 = s4$比较, 子集 = "动脉线"), reclass(da$spec_gt, fx, da$eng_H, NBOOT, SEED_BOOT + sk4)))
  A1$K4 <- one_k("K4", da$spec_gt, fx, da$eng_H, SEED_BOOT + sk4, s4, n4,
                 sprintf("更正后的逐台分类用 u42-d3fix-code-r1 的冻结函数（m_windows、m_run）重算；与 v3-real-r1 已存的 d3_0_gt 逐台相同：%s。净差上下限与 v3-real-r1 存储的起点 0 一行比较（output_safe/U42_old_vs_new.md：这一行在更正后不变）", if (same_case) "是" else "否"))
  # ---------- A2：先合并来源（spec_gt）vs 先各自沿用再取高值（sep_gt），冻结的 reclass，种子 20261207 ----------
  A2 <- rbindlist(lapply(c("全部", "动脉线"), function(s) { x <- if (s == "全部") dd else dd[art == TRUE]; e <- A2EXP[[pop]][[s]]
    ok <- nrow(x) == e[1] && sum(x$spec_gt) == e[2] && sum(x$sep_gt) == e[3]
    if (!ok) return(data.table(队列 = pop, 子集 = s, 点估计与方案相同 = FALSE, n = nrow(x), 先合并标记 = sum(x$spec_gt), 另一顺序标记 = sum(x$sep_gt)))
    set.seed(SEED_A2); r <- reclass(x$spec_gt, x$sep_gt, x$eng_H, NBOOT, SEED_A2)
    data.table(队列 = pop, 子集 = s, 点估计与方案相同 = TRUE, n = r$n, 先合并标记 = r$ref_flag, 另一顺序标记 = r$comp_flag, 标记变不标记 = r$flag_to_not, 不标记变标记 = r$not_to_flag,
               net_diff = r$net_diff, net_lo = r$net_lo, net_hi = r$net_hi, kappa = r$kappa) }), fill = TRUE)
  # ---------- A3 ----------
  A3 <- list(); a3 <- function(item, n, src) A3[[length(A3) + 1]] <<- data.table(队列 = pop, 项 = item, 人数 = as.integer(n), 来源 = src)
  if (pop == "C") { dc <- load_C()
    a3("any malignancy = 1（neo_any3）", sum(dc$neo_any3 == 1), "derived_local/C0b3_confirm_exposure.parquet 列 neo_any3（R/UC0b3_exposure.R：uc0b3_any_malignancy；方案附录 A.5）")
    a3("any malignancy 缺失", sum(is.na(dc$neo_any3)), "同上")
    a3("non-elective = 1（nonelective）", sum(dc$nonelective == 1), "同上，列 nonelective（R/UC0b3_exposure.R 第 69–75 行：D1 或 D3；方案附录 A.4）")
    a3("non-elective 缺失", sum(is.na(dc$nonelective)), "同上")
    a3("病人数", nrow(dc), "load_C()（R/U28_data.R 第 18–20 行）") }
  if (pop == "R0") { cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character"), by = "LOG_ID"); stopifnot("site" %in% names(cand))
    ar <- r0_ids(); st <- cand$site[match(ar$LOG_ID, cand$LOG_ID)]
    a3("有胃肠道恶性肿瘤部位（候选队列 site 非空）", sum(!is.na(st) & nzchar(st)), "derived_local/cohort_candidates.csv 列 site（02_feasibility.R 第 62–66、120–126 行：消化道大手术且本次就诊或该病人任何记录有胃肠道恶性肿瘤诊断）")
    a3("病人数", nrow(ar), "r0_ids()（R/U28_data.R 第 21–26 行）") }
  if (pop == "VDB") { cv <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "emop"), na.strings = NA_STRINGS)[caseid %in% v$ids$caseid]
    stopifnot(nrow(cv) == 1363); em <- as.integer(cv$emop)                          # 写法同 U_vitaldb_prep.R 第 27 行（emop_i = as.integer(emop)）
    a3("emop_i = 1（急诊手术）", sum(em == 1L, na.rm = TRUE), "clinical_data.csv 列 emop → emop_i（U_vitaldb_prep.R 第 27 行）；用于 U6_moduleB_vitaldb.R 第 131 行的敏感性分析")
    a3("emop_i 缺失", sum(is.na(em)), "同上"); a3("病例数", nrow(cv), "vdb_main()（R/U28_data.R 第 34–38 行）") }
  t2 <- row_txt(it2, "规格全分辨率 vs 五分钟中位数（起点 0 分钟）", "动脉线")
  a3("核对：表 2 聚合一栏的双向计数（第 2 项起点 0 分钟）：标记变不标记", as.integer(t2$flag_to_not), "derived_local/U29_real/run1/M_<队列>_item2.csv（v3-real-r1；更正后这一行不变）")
  a3("核对：同上：不标记变标记", as.integer(t2$not_to_flag), "同上")
  # ---------- 写出（只有汇总） ----------
  A0 <- rbind(rbindlist(A0), data.table(队列 = pop, 文件 = c("v3-real-r1:R/U28_lib_m.R", "u42-d3fix-code-r1:R/U28_lib_m.R", "u33-r1:R/U33_run.R", "u33-r1:R/U28_lib_m.R"),
                                         用途 = c("冻结库（第 1 项、U33；git blob）", "冻结库，更正版（第 2 项；git blob）", "U33 冻结脚本（读数与 G1/G2；git blob）", "U33 当时的模块 M 库（git blob；应与 v3-real-r1 相同）"),
                                         sha256 = c(gblob("v3-real-r1:R/U28_lib_m.R"), gblob("u42-d3fix-code-r1:R/U28_lib_m.R"), gblob("u33-r1:R/U33_run.R"), gblob("u33-r1:R/U28_lib_m.R"))))
  fwrite(A0, file.path(EXD, sprintf("F19_A0_%s.csv", pop))); fwrite(rbindlist(A1), file.path(EXD, sprintf("F19_A1_%s.csv", pop)))
  fwrite(A2, file.path(EXD, sprintf("F19_A2_%s.csv", pop))); fwrite(rbindlist(A3), file.path(EXD, sprintf("F19_A3_%s.csv", pop)))
  writeLines("done", file.path(EXD, sprintf(".done_%s", pop)))
  message("F19 A ", pop, " done")
} else {
  # ---------- report：三个队列的汇总，写精确数版与遮挡版 ----------
  stopifnot(all(file.exists(file.path(EXD, sprintf(".done_%s", names(POPS))))))
  rd3 <- function(p) rbindlist(lapply(names(POPS), function(q) fread(file.path(EXD, sprintf("F19_%s_%s.csv", p, q)), encoding = "UTF-8", colClasses = "character")), fill = TRUE)
  A0 <- rd3("A0"); A1 <- rd3("A1"); A2 <- rd3("A2"); A3 <- rd3("A3")
  numc <- function(x, cols) { for (cc in intersect(cols, names(x))) set(x, j = cc, value = as.numeric(x[[cc]])); x }
  lgc <- function(x, cols) { for (cc in intersect(cols, names(x))) set(x, j = cc, value = as.logical(x[[cc]])); x }
  A1 <- lgc(numc(A1, c("n", "种子", "kappa重算", "kappa无定义次数", "kappa_lo", "kappa_hi")), c("kappa与存储逐字相同", "kappa与公布三位相同", "净差上下限逐字相同", "冻结boot_net与包装相同", "冻结函数整行重现"))
  A2 <- lgc(numc(A2, c("n", "先合并标记", "另一顺序标记", "标记变不标记", "不标记变标记", "net_diff", "net_lo", "net_hi", "kappa")), "点估计与方案相同")
  A3 <- numc(A3, "人数")
  ord <- function(x) x[order(match(x$队列, names(POPS)))]
  f3 <- function(x) ifelse(is.na(x), "—", sprintf("%.3f", x)); pp <- function(x) ifelse(is.na(x), "—", sprintf("%.2f", 100 * x)); yn <- function(x) ifelse(is.na(x), "—", ifelse(x, "是", "否"))
  t1l <- readLines(file.path("manuscript", "tables_v8c", "Table1.md"), encoding = "UTF-8")
  t1c <- function(lab) { r <- t1l[grepl(sprintf("^\\| *%s *\\|", lab), t1l)]; stopifnot(length(r) == 1); z <- trimws(strsplit(sub("^\\|", "", sub("\\|\\s*$", "", r)), "|", fixed = TRUE)[[1]]); as.numeric(gsub(",", "", sub(" .*$", "", z[2:4]))) }
  mk <- function(masked) {
    cnt <- if (masked) f19_mask else f19_n
    L <- c(sprintf("运行：%s", RUN), "", sprintf("# F19 A 部分结果（%s；只用暴露数据与协变量；R/F19_partA.R；方案 protocol/F19_plan.md，tag f19-plan-r1）", if (masked) "output_safe 版：MOVER 中描述病人特征的 1–10 计数写 <11" else "精确数版"), "",
           "## A0 用到的冻结输出与冻结代码", "", "| 队列 | 文件或 git blob | 用途 | SHA-256（文件）或 git blob |", "|---|---|---|---|",
           sprintf("| %s | `%s` | %s | `%s` |", A0$队列, A0$文件, A0$用途, A0$sha256), "",
           "## A1 kappa 的 95% 区间（患者层面 2,000 次重抽样，百分位区间，分位数类型 7）", "",
           "| 行 | 队列 | 比较 | 子集 | n | 种子 | 公布的 kappa | 重算的 kappa | 与存储逐字相同 | 净差上下限（存储） | 净差上下限（重算） | 逐字相同 | 冻结 boot_net 与包装相同 | 冻结函数整行重现 | kappa 无定义次数 | kappa 95% 区间 |",
           "|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|",
           with(ord(A1)[order(行, match(队列, names(POPS)))], sprintf("| %s | %s | %s | %s | %s | %d | %s | %s | %s | %s to %s | %s to %s | %s | %s | %s | %s | %s |", 行, POPS[队列], 比较, 子集, f19_n(n), 种子, 公布kappa,
             sprintf("%.6f", kappa重算), yn(kappa与存储逐字相同), net_lo存储, net_hi存储, net_lo重算, net_hi重算, yn(净差上下限逐字相同), yn(冻结boot_net与包装相同), yn(冻结函数整行重现),
             ifelse(is.na(kappa无定义次数), "—", as.character(kappa无定义次数)), ifelse(is.na(kappa_lo), "不计算（重现不符或有无定义）", sprintf("%.3f to %.3f", kappa_lo, kappa_hi)))), "",
           "说明：", sprintf("- %s %s：%s", A1$行, POPS[A1$队列], A1$说明), "",
           "## A2 两种来源顺序之差（另一顺序 − 先合并来源；百分点；患者层面 2,000 次重抽样，种子 20261207）", "",
           "| 队列 | 子集 | 点估计与方案相同 | n | 先合并来源标记 | 另一顺序标记 | 差（百分点） | 95% 区间 | 标记变不标记 | 不标记变标记 | kappa |", "|---|---|---|---|---|---|---|---|---|---|---|",
           with(ord(A2), sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s |", POPS[队列], 子集, yn(点估计与方案相同), f19_n(n), f19_n(先合并标记), f19_n(另一顺序标记),
             pp(net_diff), ifelse(is.na(net_lo), "—", sprintf("%s to %s", pp(net_lo), pp(net_hi))), f19_n(标记变不标记), f19_n(不标记变标记), f3(kappa))), "",
           "## A3 表 1 取数", "", "| 队列 | 项 | 人数 | 来源 |", "|---|---|---|---|",
           with(ord(A3), sprintf("| %s | %s | %s | %s |", POPS[队列], 项, ifelse(队列 == "VDB" | grepl("^核对：表 2", 项), f19_n(人数), cnt(人数)), 来源)), "",
           "核对：表 1 ASA 缺失（`manuscript/tables_v8c/Table1.md`：病人数减去 ASA 1–2、3、4–5 三行之和）：")
    ia <- grep("^\\| ASA physical status", t1l); stopifnot(length(ia) == 1)
    rowv <- function(r) { z <- trimws(strsplit(sub("^\\|", "", sub("\\|\\s*$", "", r)), "|", fixed = TRUE)[[1]]); as.numeric(gsub(",", "", sub(" .*$", "", z[2:4]))) }
    asa <- t1l[(ia + 1):(ia + 3)]; stopifnot(grepl("1–2", asa[1]), grepl("\\| +3 \\|", asa[2]), grepl("4–5", asa[3]))
    miss <- t1c("Patients, n") - Reduce(`+`, lapply(asa, rowv))
    c(L, sprintf("- %s：%s", c("确认队列", "发现队列", "VitalDB"), c(cnt(miss[1]), cnt(miss[2]), f19_n(miss[3]))), "") }
  writeLines(mk(FALSE), file.path(EXD, "F19_A_results_exact.md"), useBytes = TRUE)
  writeLines(mk(TRUE), file.path(OSD, "F19_A_results.md"), useBytes = TRUE)
  message("F19 A report done")
}
