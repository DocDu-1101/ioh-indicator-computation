# ============================================================
# U42 第 4.2 步：更正的影响——冻结对更正的逐台计数（计划 protocol/U42_plan.md 第 4.2 节；只用暴露数据，不读结局，不设口令，不打印逐行数据）
#   人群：确认队列动脉线病例（534）、发现队列动脉线病例（320）、VitalDB v1.1 动脉线病例（745）——读法同 R/U28_m.R；
#         MOVER 全库病例池与 VitalDB 病例池（U35 的分析人群 49,956 与 3,544，其中的动脉线病例）——读法同 R/U35_run.R，人群取自 U35 run1 的逐台结果与排除标记
#   组合：三个队列为报告结果中用到的全部中位数组合（规格组合起点 0–4、F_hi_15_med0；F_hi_5_med0 与起点 0 是同一计算）；
#         两个病例池为报告结果中用到的唯一组合（U35 第 5 种：起点 0、沿用 5 分钟）
#   每个人群 × 组合：同一组读数与时间窗，用冻结的 m_segments_d3（从 tag v3-prereal-freeze-r2 导出）、更正后的（HEAD）与敏感性 (a)（R/U42_lib.R）各算一遍；
#     更正版本运行时另记每个袖带值的覆盖情况（R/U42_lib.R::u42_d3_flags），用于敏感性 (b)（相等并因此沿用）与 (c)（只被部分覆盖）
#   实现检查（不符即停止）：冻结版本的结果逐台等于登记结果（三个队列：derived_local/U29_real/run1 的 M_<人群>_cases.csv）与 U35 第 5 种（两个病例池）
#   输出：逐台结果 derived_local/U42/impact/（只在本地）；output_safe/U42_impact_counts.md（计数 1–10 显示为 <11）；manuscript/_supp_parts/U42_impact_counts_exact.md
#   用法：Rscript R/U42_impact.R（病例池按块存盘，中断后接着运行）
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
source("R/U28_lib_m.R"); source("R/U28_data.R"); source("R/U42_lib.R")
suppressPackageStartupMessages(library(arrow))
md5 <- function(f) unname(tools::md5sum(f))
stopifnot(md5("R/U28_lib_m.R") == "1afd9ab155700547bf5fc313752710ca")
OUT <- file.path(LOCAL_DIR, "U42", "impact"); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
FZ <- tempfile(fileext = ".R"); stopifnot(system2("git", c("show", "v3-prereal-freeze-r2:R/U28_lib_m.R"), stdout = FZ) == 0, md5(FZ) == "3df96a4441196238fc408dff7fd81438")
V <- list(frozen = u42_frozen(FZ), fixed = m_segments_d3, sensA = u42_variant_sensA()); DIN <- u42_d3_inputs()
CUR <- V$fixed; REC <- FALSE; FLAGS <- list()
m_segments_d3 <- function(Pc, IV, win, carry_min) { if (REC) FLAGS[[length(FLAGS) + 1L]] <<- u42_d3_flags(DIN(Pc, IV, win, carry_min)); CUR(Pc, IV, win, carry_min) }
TOL <- 1e-6

# 一个人群的一种组合：三个版本，逐台
run3 <- function(rd, W, ids, fl, start, cf) {
  rda <- rd[LOG_ID %in% ids]; Wa <- W[LOG_ID %in% ids]
  one <- function(v, rec, sfx) { CUR <<- V[[v]]; REC <<- rec; FLAGS <<- list(); o <- m_run(rda, Wa, "spec", "spec", cf, start, FALSE, fl); REC <<- FALSE
    list(o = setnames(o[, .(LOG_ID, H, U, gt_bound, ge_bound)], c("H", "U", "gt_bound", "ge_bound"), paste0(c("H", "U", "gt", "ge"), "_", sfx)), fl = rbindlist(FLAGS)) }
  a <- one("frozen", FALSE, "frz"); b <- one("fixed", TRUE, "fix"); s <- one("sensA", FALSE, "sa")
  x <- merge(merge(a$o, b$o, by = "LOG_ID"), s$o, by = "LOG_ID")
  f <- b$fl; fc <- if (nrow(f)) f[, .(eq_n = sum(rel == "equal" & e > r1 + 1e-9), eq_min = sum(pmax(e - r1, 0)[rel == "equal"]) / 60, part_n = sum(partial),
                                     lost_n = sum(rel == "lost"), won_carry_n = sum(rel == "won" & e > r1 + 1e-9)), by = LOG_ID] else data.table(LOG_ID = character())
  x <- merge(x, fc, by = "LOG_ID", all.x = TRUE)
  for (v in c("eq_n", "part_n", "lost_n", "won_carry_n")) x[is.na(get(v)), (v) := 0L]; x[is.na(eq_min), eq_min := 0]
  x }
COMBO_C <- data.table(combo = c(sprintf("SPEC_med_s%d", 0:4), "F_hi_15_med0"), start = c(0:4, 0), cf = c(rep(5, 5), 15), regH = c(sprintf("d3_%d_H", 0:4), "f_spec_15_0_H"))
REG <- file.path(LOCAL_DIR, "U29_real", "run1")
chk_reg <- function(x, pop, regH) { r <- fread(file.path(REG, sprintf("M_%s_cases.csv", pop)), colClasses = list(character = "LOG_ID")); regU <- sub("_H$", "_U", regH)
  k <- merge(x[, .(LOG_ID, H_frz, U_frz)], r[, .(LOG_ID, rH = get(regH), rU = get(regU))], by = "LOG_ID")
  if (nrow(k) != nrow(x) || any(is.na(k$rH)) || max(abs(k$H_frz - k$rH), abs(k$U_frz - k$rU)) >= TOL) stop(sprintf("实现检查不符：%s %s", pop, regH)) }
RES <- list()
add <- function(pop, combo, x) { RES[[length(RES) + 1L]] <<- list(pop = pop, combo = combo, x = x) }

# ---------- 三个队列（读法同 R/U28_m.R） ----------
for (pop in c("C", "R0", "VDB")) {
  if (pop == "C") { d <- load_C(); ids <- d$LOG_ID; rd <- m_readings_mover(raw_C(ids)); it <- info_times(ids); tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e); art <- d[art == 1]$LOG_ID; fl <- TRUE; n_art <- 534L }
  if (pop == "R0") { a <- r0_ids(); ids <- a$LOG_ID; rd <- m_readings_mover(raw_R0(ids)); it <- info_times(ids); tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e); art <- a[bp_source == "有创动脉"]$LOG_ID; fl <- TRUE; n_art <- 320L }
  if (pop == "VDB") { v <- vdb_main(); rd <- m_readings_vitaldb(v$rd); tm <- m_tm_vitaldb(v$cs$caseid, v$cs$casestart, v$cs$caseend, v$cs$anestart, v$cs$aneend)
    T0 <- as.POSIXct("2000-01-01", tz = "UTC"); CUR <- V$fixed
    ev <- bp_metrics(rd[, .(LOG_ID, t = T0 + t, map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))], tm[!is.na(eng_ws), .(LOG_ID, win_start = T0 + eng_ws, win_end = T0 + eng_we)], carry = 15)
    art <- ev[bp_source == "有创动脉"]$LOG_ID; fl <- FALSE; n_art <- 745L }
  stopifnot(length(art) == n_art); W <- m_windows(rd, tm)
  for (i in seq_len(nrow(COMBO_C))) { cb <- COMBO_C[i]; f <- file.path(OUT, sprintf("%s_%s.csv", pop, cb$combo))
    x <- run3(rd, W, art, fl, cb$start, cb$cf); chk_reg(x, pop, cb$regH); fwrite(x, f); add(pop, cb$combo, x)
    message(format(Sys.time(), "%H:%M:%S"), " U42 impact ", pop, " ", cb$combo, " done (", nrow(x), ")") }
  rm(rd, tm, W); invisible(gc()) }

# ---------- 两个病例池（读法同 R/U35_run.R；人群与动脉线标记取自 U35 run1） ----------
EXC <- c("x_anes", "x_asa", "x_base", "x_labor", "x_proc", "x_card", "x_tx", "nospec", "nospec2")         # R/U35_finalize.R 的排除顺序
u35_pool <- function(db) { R1 <- file.path(LOCAL_DIR, "U35", "run1"); pop <- fread(file.path(R1, sprintf("%s_pop.csv", db)), colClasses = list(character = "LOG_ID"))
  cs <- rbindlist(lapply(sort(list.files(file.path(R1, db), "^c_.*[.]csv$", full.names = TRUE)), function(f) fread(f, colClasses = list(character = "LOG_ID"))))
  x <- merge(pop, cs, by = "LOG_ID"); x[, `:=`(nospec = !spec_def, nospec2 = spec_def & !spec_def2)]
  keep <- !Reduce(`|`, lapply(EXC, function(k) x[[k]])); x[keep] }
for (db in c("MOVER", "VDB")) {
  P <- u35_pool(db); stopifnot(nrow(P) == if (db == "MOVER") 49956L else 3544L); PA <- P[art == TRUE]
  od <- file.path(OUT, paste0(db, "_pool")); dir.create(od, showWarnings = FALSE)
  if (db == "MOVER") { it_all <- info_times(PA$LOG_ID); chunks <- sort(unique(PA$chunk)) } else {
    rdall <- as.data.table(read_parquet(file.path("vitaldb_local", "U9b_bp_readings_full.parquet")))
    cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "casestart", "caseend", "anestart", "aneend"), na.strings = NA_STRINGS); chunks <- sort(unique(PA$chunk)) }
  for (k in chunks) { f <- file.path(od, sprintf("c_%s.csv", k)); if (file.exists(file.path(od, paste0(".done_", k)))) next
    ids <- PA[chunk == k]$LOG_ID
    if (db == "MOVER") { raw <- rbindlist(lapply(Sys.glob(file.path(LOCAL_DIR, "U9b_flow", "*", paste0("bucket=", k), "*.parquet")), function(p) as.data.table(read_parquet(p))), fill = TRUE)
      if ("bucket" %in% names(raw)) raw[, bucket := NULL]; raw <- raw[LOG_ID %in% ids]
      it <- it_all[LOG_ID %in% ids]; tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e); rd <- m_readings_mover(copy(raw)); rm(raw); fl <- TRUE
    } else { e1 <- cs[as.character(caseid) %in% ids]; tm <- m_tm_vitaldb(e1$caseid, e1$casestart, e1$caseend, e1$anestart, e1$aneend); rd <- m_readings_vitaldb(rdall[as.character(caseid) %in% ids]); fl <- FALSE }
    W <- m_windows(rd, tm); x <- run3(rd, W, ids, fl, 0, 5)
    k5 <- merge(x[, .(LOG_ID, H_frz, U_frz)], PA[chunk == k, .(LOG_ID, m5_H, m5_U)], by = "LOG_ID")                 # 实现检查：冻结 = U35 第 5 种
    if (nrow(k5) != length(ids) || max(abs(k5$H_frz - k5$m5_H), abs(k5$U_frz - k5$m5_U)) >= TOL) stop(sprintf("实现检查不符：%s 块 %s", db, k))
    fwrite(x, f); writeLines("done", file.path(od, paste0(".done_", k))); message(format(Sys.time(), "%H:%M:%S"), " U42 impact ", db, " pool chunk ", k, " done (", length(ids), ")"); invisible(gc()) }
  x <- rbindlist(lapply(file.path(od, sprintf("c_%s.csv", chunks)), function(f) fread(f, colClasses = list(character = "LOG_ID")))); stopifnot(nrow(x) == nrow(PA))
  add(paste0(db, "_pool"), "SPEC_med_s0", x) }

# ---------- 汇总与报告 ----------
LV <- c("flag", "indet", "noflag")
summ <- function(r) { x <- r$x; dH <- x$H_frz - x$H_fix; dU <- x$U_fix - x$U_frz; dNH <- dU - dH; sH <- x$H_fix - x$H_sa; sU <- x$U_sa - x$U_fix; sNH <- sU - sH
  chg <- abs(dH) > 1e-9 | abs(dU) > 1e-9; schg <- abs(sH) > 1e-9 | abs(sU) > 1e-9
  data.table(pop = r$pop, combo = r$combo, n = nrow(x), chg_n = sum(chg), HtoU = sum(dH), NHtoU = sum(dNH), neg = sum(dH < -1e-9 | dNH < -1e-9),
             gt_chg = sum(x$gt_frz != x$gt_fix), ge_chg = sum(x$ge_frz != x$ge_fix), lost = sum(x$lost_n),
             sa_n = sum(schg), sa_HtoU = sum(sH), sa_NHtoU = sum(sNH), sa_neg = sum(sH < -1e-9 | sNH < -1e-9), sa_gt = sum(x$gt_fix != x$gt_sa), sa_ge = sum(x$ge_fix != x$ge_sa),
             eq_cases = sum(x$eq_n > 0), eq_min = sum(x$eq_min), part = sum(x$part_n)) }
S <- rbindlist(lapply(RES, summ))
xt <- function(r, a, b) { t <- table(factor(r$x[[a]], LV), factor(r$x[[b]], LV)); o <- which(t > 0 & row(t) != col(t), arr.ind = TRUE)
  if (!nrow(o)) return(character()); sprintf("%s→%s %d", LV[o[, 1]], LV[o[, 2]], t[o]) }
PL <- c(C = "确认队列（动脉线 534）", R0 = "发现队列（动脉线 320）", VDB = "VitalDB v1.1（动脉线 745）", MOVER_pool = "MOVER 全库病例池（49,956 中的动脉线病例）", VDB_pool = "VitalDB 病例池（3,544 中的动脉线病例）")
report <- function(mask) { cn <- function(v) if (mask && v >= 1 && v <= 10) "<11" else format(v, big.mark = ",", trim = TRUE)
  mn <- function(v) sprintf("%.1f", v)
  ctab <- function(s) { o <- s; if (!length(o)) return("—"); if (mask) o <- vapply(strsplit(o, " "), function(p) { v <- as.integer(p[2]); paste(p[1], if (v >= 1 && v <= 10) "<11" else format(v, big.mark = ",")) }, ""); paste(o, collapse = "；") }
  L <- c("| 人群 | 组合 | 病例 | 有改变的病例 | H→U 分钟 | NH→U 分钟 | >15 分类改变 | ≥15 分类改变 | 冻结 × 更正（>15） | 冻结 × 更正（≥15） |", "|---|---|---|---|---|---|---|---|---|---|")
  for (i in seq_along(RES)) { s <- S[i]; r <- RES[[i]]
    L <- c(L, sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s | %s |", PL[[s$pop]], s$combo, cn(s$n), cn(s$chg_n), mn(s$HtoU), mn(s$NHtoU), cn(s$gt_chg), cn(s$ge_chg), ctab(xt(r, "gt_frz", "gt_fix")), ctab(xt(r, "ge_frz", "ge_fix")))) }
  L2 <- c("| 人群 | 组合 | (a) 在更正之外再改变的病例 | (a) H→U 分钟 | (a) NH→U 分钟 | (a) >15 分类改变 | (a) ≥15 分类改变 | (a) 更正 × (a)（>15） | (b) 相等并因此沿用：病例 | (b) 分钟 | (c) 只被部分覆盖的次数 |", "|---|---|---|---|---|---|---|---|---|---|---|")
  for (i in seq_along(RES)) { s <- S[i]; r <- RES[[i]]
    L2 <- c(L2, sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s |", PL[[s$pop]], s$combo, cn(s$sa_n), mn(s$sa_HtoU), mn(s$sa_NHtoU), cn(s$sa_gt), cn(s$sa_ge), ctab(xt(r, "gt_fix", "gt_sa")), cn(s$eq_cases), mn(s$eq_min), cn(s$part))) }
  c("## 1. 冻结对更正", "", "「有改变的病例」= H 或 U 有任何改变；H→U、NH→U 为改变的分钟总数（更正只会把被错误沿用覆盖的分钟改为未覆盖，所以两者都不为负）。分类：flag = H > 15（≥15 时为 H ≥ 15）、indet = 无法确定、noflag = 一定不标记；交叉表只列出改变的格。F_hi_5_med0 与 SPEC_med_s0 是同一计算（`m_population` 中 `f_spec_5_0` = `d3_0`），结果相同，不另列。", "", L, "",
    "## 2. 敏感性计数（不取代更正）", "", "(a) 按 U28 第 4 条推论的读法，赢得最后一分钟的袖带值也不沿用：相对更正版本再改变的病例、分钟与分类；(b) 袖带值与中位数相等、并因此沿用（按「被采用」处理）的病例数与沿用的分钟数（更正版本）；(c) 袖带值所在的这一分钟只被中位数窗口部分覆盖的次数（更正版本；预期为 0）。", "", L2, "",
    sprintf("检查：冻结版本的结果逐台等于登记结果（三个队列，`derived_local/U29_real/run1`）与 U35 第 5 种（两个病例池）——全部通过（不符即停止）。分钟为负的病例：更正 %d 台、(a) %d 台（应为 0）。", sum(S$neg), sum(S$sa_neg))) }
HDR <- c("计划 `protocol/U42_plan.md` 第 4.2 节；脚本 `R/U42_impact.R`、`R/U42_lib.R`。只用暴露数据，不读结局。冻结 = tag `v3-prereal-freeze-r2` 中的 `m_segments_d3`；更正 = tag `u42-d3fix-code-r1`（MD5 1afd9ab1…）。人群与读法：三个队列同 `R/U28_m.R`（动脉线病例，规格时间窗有定义者）；两个病例池同 `R/U35_run.R`（U35 分析人群中的动脉线病例）。组合：三个队列为报告中用到的全部中位数组合；两个病例池为报告中用到的唯一组合（U35 第 5 种，起点 0）。", "")
writeLines(c("# U42 第 4.2 步：更正的影响（output_safe 版：计数 1–10 显示为 <11）", "", HDR, report(TRUE)), file.path("output_safe", "U42_impact_counts.md"), useBytes = TRUE)
writeLines(c("**U42: impact of the correction to `m_segments_d3` (exact counts; exposure data only).**", "", HDR, report(FALSE)), file.path("manuscript", "_supp_parts", "U42_impact_counts_exact.md"), useBytes = TRUE)
fwrite(S, file.path(OUT, "summary.csv")); cat("U42 impact done\n")
