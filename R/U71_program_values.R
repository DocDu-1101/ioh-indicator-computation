# ============================================================
# U71 步骤 3：封存程序值（指令第 2 版第 4 节；方案 protocol/U71_plan.md 第 2、4 节）
#   对选中的 6 例运行正文所用的冻结函数（含 U42 更正；source 的 13 个文件与 tag u42-d3fix-r1 逐字相同，运行时核对），调用方式同 R/U28_m.R 与 R/U28_lib_m.R::m_population：
#     读数：确认队列 m_readings_mover(raw_C(ids))、info_times(ids) → m_tm_mover；VitalDB vdb_main() 取这几例 → m_readings_vitaldb、m_tm_vitaldb；W = m_windows(rd, tm)
#     规格近似：m_run(rd, W, "spec", "spec", CARRY_SPEC = 5, "full", FALSE, fl)；窗口 = m_win(W, "spec")；窗口内两种来源的有效记录数 = m_points(rd, 窗口, fl)$nrec
#     引擎：m_run(rd, W, "eng", "eng", CARRY_ENG = 15, "full", FALSE, FALSE)；窗口 = m_win(W, "eng")；来源 = art_src（窗口内至少 10 条动脉记录）
#     五分钟中位数（只对动脉病例；规格组合、起点 0，正文所用的 f_spec_5_0）：m_run(rd[动脉], W[动脉], "spec", "spec", 5, "0", FALSE, fl)
#   层与顺序号：source R/U71_select.R，用同一规则与种子重算，并核对与 derived_local/U71/U71_病例单.csv 逐格相同（层与顺序号的对应不留明文）
#   核对（停下条件）：每例规格近似的 H、U 与 >15、≥15 分类与 v3-real-r1 的逐例值（LOCAL_DIR/U29_real/run1/M_*_cases.csv）相同；
#     动脉病例的五分钟中位数结果与 u42-d3fix-r1 的逐例值（repro_20261027/u42-J1/.../M_*_cases.csv 的 f_spec_5_0_*）相同；另核对规格窗口长度与引擎的 H、>15 分类（只记录）
#   写法：CSV 只写进 tempdir()，再用 .NET ZipFile 打包为 derived_local/U71/U71_程序值_封存.zip（run2 为 U71_程序值_封存_run2.zip）；R 进程结束时 tempdir 自动清除
#   只打印例数、TRUE/FALSE、MD5 与 SHA-256；病例键、时间、逐例数值一律不打印、不写进 output_safe
#   运行：Rscript R/U71_program_values.R run1 | run2 | compare（compare：在 R 内解压两个包，比较包内 CSV 的 SHA-256，写 output_safe/U71_sealed_md5.md）
# ============================================================
suppressPackageStartupMessages(library(data.table))
arg <- commandArgs(TRUE)[1]; stopifnot(arg %in% c("run1", "run2", "compare"))
if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) stop("停止：U_REAL_OUTCOME 不为空")
OD <- file.path("derived_local", "U71"); md5 <- function(f) unname(tools::md5sum(f)); sha <- function(f) digest::digest(file = f, algo = "sha256")
ZIP <- c(run1 = file.path(OD, "U71_程序值_封存.zip"), run2 = file.path(OD, "U71_程序值_封存_run2.zip")); CSVN <- "U71_program_values.csv"
st_path <- function(r) file.path("output_safe", sprintf("U71_program_values_%s.txt", r))

if (arg %in% c("run1", "run2")) {
  FROZ <- c("config.R", "U_moduleA_engine.R", "U_vitaldb_prep.R", "R_exposure_engine.R", "U_retry.R", "U9_tools.R", "U9b_lib.R", "U10_outcome_guard.R", "U10_T5_lib.R", "U11_gamma.R", "U12_lib.R",
            "R/U28_lib_m.R", "R/U28_data.R")
  same_tag <- vapply(FROZ, function(f) system2("git", c("diff", "--quiet", "u42-d3fix-r1", "--", f)) == 0L, TRUE); stopifnot(all(same_tag))
  for (f in FROZ) source(f)
  source("R/U71_select.R")                                                         # 只定义 u71_select()（source 时不写任何文件）
  S <- u71_select(); CS <- S$cases
  FL <- file.path(OD, "U71_病例单.csv"); cl <- fread(FL, colClasses = "character", encoding = "UTF-8")
  stopifnot(identical(names(cl), c("顺序号", "数据库", "病例键")), identical(as.integer(cl$顺序号), CS$顺序号), identical(cl$数据库, CS$数据库), identical(cl$病例键, CS$病例键))
  REG <- file.path(LOCAL_DIR, "U29_real", "run1")
  J1 <- file.path(dirname(normalizePath(".", winslash = "/")), "repro_20261027", "u42-J1", "derived_local", "U29_real", "run1"); stopifnot(dir.exists(J1))
  rdc <- function(dir, pop, cols, ids) fread(file.path(dir, sprintf("M_%s_cases.csv", pop)), select = cols, colClasses = list(character = "LOG_ID"), showProgress = FALSE)[LOG_ID %in% ids]
  RCOLS <- c("LOG_ID", "art", "spec_dur", "spec_H", "spec_U", "spec_gt_bound", "spec_ge_bound", "eng_H", "eng_gt_bound")
  FCOLS <- c("LOG_ID", "f_spec_5_0_H", "f_spec_5_0_U", "f_spec_5_0_gt_bound", "f_spec_5_0_ge_bound")
  LAB <- c(flag = "标记", indet = "不确定", noflag = "明确不标记")
  f2 <- function(x) ifelse(is.na(x), "", sprintf("%.2f", x))
  calc <- function(pop) {
    ids <- CS$病例键[CS$pop == pop]; if (!length(ids)) return(NULL)               # 基础取子集（不用 data.table 的 i 表达式：CS 有一列也叫 pop）
    reg <- rdc(REG, pop, RCOLS, ids); j1 <- rdc(J1, pop, FCOLS, ids); stopifnot(nrow(reg) == length(ids), nrow(j1) == length(ids))
    if (pop == "C") { rd <- m_readings_mover(raw_C(ids)); it <- info_times(ids); tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e); fl <- TRUE
      tfmt <- function(x) format(as.POSIXct(x, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d %H:%M:%S") }
    else { v <- vdb_main(); vr <- v$rd[as.character(caseid) %in% ids]; vc <- v$cs[as.character(caseid) %in% ids]; stopifnot(nrow(vc) == length(ids))
      rd <- m_readings_vitaldb(vr); tm <- m_tm_vitaldb(vc$caseid, vc$casestart, vc$caseend, vc$anestart, vc$aneend); fl <- FALSE
      tfmt <- function(x) ifelse(is.na(x), "", format(round(x, 3), nsmall = 0, scientific = FALSE, trim = TRUE)) }   # VitalDB：记录中的秒
    stopifnot(setequal(tm$LOG_ID, ids))
    W <- m_windows(rd, tm); art_ref <- reg[art == TRUE]$LOG_ID
    SP <- m_run(rd, W, "spec", "spec", CARRY_SPEC, "full", FALSE, fl); EN <- m_run(rd, W, "eng", "eng", CARRY_ENG, "full", FALSE, FALSE)
    ws <- m_win(W, "spec"); we <- m_win(W, "eng"); nr <- m_points(rd, ws, fl)$nrec
    F0 <- if (length(art_ref)) m_run(rd[LOG_ID %in% art_ref], W[LOG_ID %in% art_ref], "spec", "spec", CARRY_SPEC, "0", FALSE, fl) else NULL
    out <- rbindlist(lapply(ids, function(k) { s <- SP[LOG_ID == k]; e <- EN[LOG_ID == k]; a <- ws[LOG_ID == k]; b <- we[LOG_ID == k]; r <- reg[LOG_ID == k]; f <- if (is.null(F0)) F0 else F0[LOG_ID == k]
      stopifnot(nrow(s) == 1, nrow(e) == 1, nrow(a) == 1, nrow(b) == 1, nrow(r) == 1)
      isart <- isTRUE(r$art); hasf <- isart && !is.null(f) && nrow(f) == 1; fj <- j1[LOG_ID == k]
      ck_spec <- abs(s$H - r$spec_H) < 1e-9 && abs(s$U - r$spec_U) < 1e-9 && s$gt_bound == r$spec_gt_bound && s$ge_bound == r$spec_ge_bound
      ck_dur <- abs(s$dur - r$spec_dur) < 1e-9; ck_eng <- abs(e$H - r$eng_H) < 1e-9 && e$gt_bound == r$eng_gt_bound
      ck_f <- if (isart) hasf && nrow(fj) == 1 && abs(f$H - fj$f_spec_5_0_H) < 1e-9 && abs(f$U - fj$f_spec_5_0_U) < 1e-9 && f$gt_bound == fj$f_spec_5_0_gt_bound && f$ge_bound == fj$f_spec_5_0_ge_bound else NA
      data.table(病例键 = k, 规格_窗口起点 = tfmt(a$ws), 规格_窗口终点 = tfmt(a$we),
        规格_动脉记录数 = sum(nr[LOG_ID == k & src == "art"]$n), 规格_袖带记录数 = sum(nr[LOG_ID == k & src != "art"]$n),
        规格_W = f2(s$dur), 规格_H = f2(s$H), 规格_NH = f2(s$cov - s$H), 规格_U = f2(s$U), 规格_分类_gt15 = LAB[[s$gt_bound]], 规格_分类_ge15 = LAB[[s$ge_bound]],
        引擎_窗口起点 = tfmt(b$ws), 引擎_窗口终点 = tfmt(b$we), 引擎_来源 = if (isTRUE(e$art_src)) "动脉" else "袖带", 引擎_H = f2(e$H), 引擎_分类_gt15 = LAB[[e$gt_bound]],
        中位数_W = if (hasf) f2(f$dur) else "", 中位数_H = if (hasf) f2(f$H) else "", 中位数_NH = if (hasf) f2(f$cov - f$H) else "", 中位数_U = if (hasf) f2(f$U) else "",
        中位数_分类_gt15 = if (hasf) LAB[[f$gt_bound]] else "", 中位数_分类_ge15 = if (hasf) LAB[[f$ge_bound]] else "",
        .art = isart, .ck_spec = ck_spec, .ck_dur = ck_dur, .ck_eng = ck_eng, .ck_f = ck_f) }))
    out }
  R <- rbind(calc("C"), calc("VDB")); stopifnot(nrow(R) == 6L)
  R <- merge(CS[, .(顺序号, 层, 数据库, 病例键)], R, by = "病例键", sort = FALSE); setorder(R, 顺序号)
  NCK <- c(spec = sum(R$.ck_spec), n = nrow(R), dur = sum(R$.ck_dur), eng = sum(R$.ck_eng), f = sum(R$.ck_f, na.rm = TRUE), nart = sum(R$.art))
  setcolorder(R, c("顺序号", "层", "数据库", "病例键")); OUTC <- setdiff(names(R), c(".art", ".ck_spec", ".ck_dur", ".ck_eng", ".ck_f"))
  td <- file.path(tempdir(), "u71seal"); dir.create(td, showWarnings = FALSE); fc <- file.path(td, CSVN)
  fwrite(R[, ..OUTC], fc, bom = TRUE); hcsv <- sha(fc)
  stopifnot(NCK[["spec"]] == 6L)                                                  # 停下条件：任一例的 H、U 或分类与 v3-real-r1 不同（不打包，不写状态文件）
  tz <- file.path(tempdir(), "u71seal.zip"); ps <- sprintf("Add-Type -AssemblyName System.IO.Compression.FileSystem; [IO.Compression.ZipFile]::CreateFromDirectory('%s', '%s')",
    normalizePath(td, winslash = "\\"), file.path(normalizePath(tempdir(), winslash = "\\"), "u71seal.zip"))
  stopifnot(system2("powershell", c("-NoProfile", "-Command", shQuote(ps))) == 0L, file.exists(tz))
  dir.create(OD, recursive = TRUE, showWarnings = FALSE); stopifnot(!file.exists(ZIP[[arg]]), file.copy(tz, ZIP[[arg]]), md5(ZIP[[arg]]) == md5(tz))
  writeLines(c(sprintf("run=%s", arg), sprintf("csv_sha256=%s", hcsv), sprintf("zip_md5=%s", md5(ZIP[[arg]])), sprintf("cases=%d", NCK[["n"]]), sprintf("spec_same=%d", NCK[["spec"]]),
               sprintf("spec_dur_same=%d", NCK[["dur"]]), sprintf("eng_same=%d", NCK[["eng"]]), sprintf("arterial=%d", NCK[["nart"]]), sprintf("median_same=%d", NCK[["f"]]),
               sprintf("frozen_files_same_as_u42_d3fix_r1=%s", all(same_tag)), sprintf("case_list_matches_selection=%s", TRUE)), st_path(arg))
  cat(sprintf("U71 program values %s: cases %d; spec same %d/%d; median same %d/%d; csv sha256 %s; zip md5 %s\n", arg, NCK[["n"]], NCK[["spec"]], NCK[["n"]], NCK[["f"]], NCK[["nart"]], hcsv, md5(ZIP[[arg]])))
}

if (arg == "compare") {
  stopifnot(all(file.exists(ZIP)), all(file.exists(st_path(c("run1", "run2")))))
  st <- lapply(c("run1", "run2"), function(r) { x <- readLines(st_path(r)); setNames(sub("^[^=]+=", "", x), sub("=.*$", "", x)) }); names(st) <- c("run1", "run2")
  hz <- vapply(names(ZIP), function(r) { d <- file.path(tempdir(), paste0("cmp_", r)); dir.create(d, showWarnings = FALSE); f <- utils::unzip(ZIP[[r]], exdir = d)
    stopifnot(length(f) == 1, basename(f) == CSVN); sha(f) }, "")
  same <- identical(hz[["run1"]], hz[["run2"]]) && hz[["run1"]] == st$run1[["csv_sha256"]] && hz[["run2"]] == st$run2[["csv_sha256"]]
  L <- c("# U71 步骤 3：封存的程序值（R/U71_program_values.R 自动生成）", "",
    sprintf("生成：%s。只有 MD5、SHA-256 与核对的例数；不含任何病例键、时间或逐例数值。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
    sprintf("结论：%s", if (same && st$run1[["spec_same"]] == "6") "两次独立运行的包内 CSV 内容相同；6 例的规格近似与 v3-real-r1 相同" else "**两次运行的内容哈希不同，或核对不符（停下）**"), "",
    "| 项 | run1 | run2 |", "|---|---|---|",
    sprintf("| 压缩包 | `derived_local/U71/U71_程序值_封存.zip` | `derived_local/U71/U71_程序值_封存_run2.zip` |"),
    sprintf("| 压缩包 MD5 | %s | %s |", md5(ZIP[["run1"]]), md5(ZIP[["run2"]])),
    sprintf("| 包内 CSV（%s）的 SHA-256（在 R 内解压、计算，没有显示内容） | %s | %s |", CSVN, hz[["run1"]], hz[["run2"]]),
    sprintf("| 与该次运行时记下的 SHA-256 相同 | %s | %s |", hz[["run1"]] == st$run1[["csv_sha256"]], hz[["run2"]] == st$run2[["csv_sha256"]]), "",
    sprintf("- 两次运行的包内 CSV 内容相同：%s。压缩包本身含打包时间，两次的 MD5 不同属正常；封存给作者的是 run1 的 `U71_程序值_封存.zip`。", if (same) "是" else "**否**"),
    sprintf("- 核对（只报例数）：规格近似的 H、U 与 >15、≥15 分类与 v3-real-r1 的逐例值相同 %s / %s；动脉病例的五分钟中位数（起点 0）结果与 u42-d3fix-r1 的逐例值相同 %s / %s。",
            st$run1[["spec_same"]], st$run1[["cases"]], st$run1[["median_same"]], st$run1[["arterial"]]),
    sprintf("- 另核对（只记录）：规格窗口长度相同 %s / %s；引擎的 H 与 >15 分类相同 %s / %s。", st$run1[["spec_dur_same"]], st$run1[["cases"]], st$run1[["eng_same"]], st$run1[["cases"]]),
    sprintf("- 运行时核对：source 的 13 个冻结文件与 tag u42-d3fix-r1 逐字相同：%s；重算的选例与病例单逐格相同：%s（两次运行都是）。", st$run1[["frozen_files_same_as_u42_d3fix_r1"]], st$run1[["case_list_matches_selection"]]),
    "- 包内 CSV 每例一行：顺序号、层、数据库、病例键；规格近似的窗口起点与终点（MOVER 为数据库中的时间，VitalDB 为记录中的秒）、窗口内动脉与袖带的有效记录数、W、H、NH、U、>15 与 ≥15 的分类；引擎的窗口起点与终点、整台所用的来源、H、>15 的分类；动脉病例另有五分钟中位数（规格组合、起点 0）的 W、H、NH、U 与两种分类。分钟取 2 位小数。")
  writeLines(L, file.path("output_safe", "U71_sealed_md5.md"), useBytes = TRUE)
  if (!same) stop("两次运行的内容哈希不同")
  cat(sprintf("U71 compare: csv sha256 same %s; zip md5 %s / %s\n", same, md5(ZIP[["run1"]]), md5(ZIP[["run2"]])))
}
