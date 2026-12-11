# ============================================================
# U46（R18 组装，指令第 3 节）：从 U44 第 1 次正式运行保存的输出重建指标，取未取整的值（只读；不重新遮挡、不重新计算任何场景、不读原始数据）
#   读：derived_local/U44/run1/cache/（研究队列与病例池的缓存、供体候选）、derived_local/U44/run1/<队列>/（每批的遮挡参数与结果；全部已完成，所以 u44_pipeline 只读回）、
#       output_safe/U44_runs/run1/hashes.txt、面板 B 对照的两份已报告文件
#   用同一个 u44_metrics_pop、u44_fb、u44_build（R/U44_report.R）与同一个重抽样种子重算；**核对**：u44_build(…, mask = FALSE) 的正文与已写出的
#       manuscript/_supp_parts/U44_runs/run1/U44_results_exact.md 第三行起逐行相同，不同就停止（退出码 3）
#   写：derived_local/U46/u44_met_run1.rds（MET 与 FB，含病例编号，不进 git）；output_safe/U46_u44_recompute.md（只有核对结果）
#   运行：Rscript R/U46_u44_recompute.R
# ============================================================
source(file.path("R", "U44_lib.R")); source(file.path("R", "U44_report.R")); FZ <- u44_source_frozen()
CD <- file.path("derived_local", "U44", "run1", "cache"); DD <- file.path("derived_local", "U44", "run1"); OD <- file.path("derived_local", "U46"); dir.create(OD, showWarnings = FALSE)
COH <- setNames(lapply(POPS, function(p) readRDS(file.path(CD, sprintf("coh_%s.rds", p)))), POPS)
# 面板 B 的重现核对表（同 R/U44_run.R 第 1 节，逐字）
F_SAFE <- file.path("output_safe", "U42", "J1", "output_safe", "U29_results_d3fix.md"); F_EXACT <- file.path("manuscript", "_supp_parts", "U29_results_exact.md")
HEADS <- c(R0 = "### R0（MOVER 胃肠肿瘤，n = 730）", C = "### 人群 C（MOVER，n = 1,690）", VDB = "### VitalDB（主要人群，n = 1,363）")
RULES <- data.table(rule = c("规格组合", "规格组合", "规格组合", "f_spec_15_full"), sub = c("全部", "动脉线", "其他", "动脉线"), carry = c(5, 5, 5, 15))
pb_rep <- function(file) { L <- readLines(file, encoding = "UTF-8")
  rbindlist(lapply(POPS, function(p) { i0 <- match(HEADS[[p]], L); stopifnot(!is.na(i0)); nx <- which(grepl("^### ", L) & seq_along(L) > i0)[1]
    rbindlist(lapply(seq_len(nrow(RULES)), function(k) rbindlist(lapply(c(">15", "≥15"), function(b) { pre <- sprintf("| %s | %s | %s |", RULES$rule[k], RULES$sub[k], b)
      j <- i0 - 1L + which(startsWith(L[i0:(nx - 1L)], pre)); stopifnot(length(j) == 1L); cc <- trimws(strsplit(L[j], "|", fixed = TRUE)[[1]])[-1]
      data.table(pop = p, rule = RULES$rule[k], sub = RULES$sub[k], carry = RULES$carry[k], bnd = b, line = j, n = cc[4], flag = cc[5], noflag = cc[6], indet = cc[7]) })))) })) }
REP <- merge(pb_rep(F_SAFE), pb_rep(F_EXACT), by = c("pop", "rule", "sub", "carry", "bnd"), suffixes = c("_s", "_e"))
PBC <- rbindlist(lapply(POPS, function(p) { pb <- COH[[p]]$PB
  rbindlist(lapply(seq_len(nrow(RULES)), function(k) { x <- pb[carry == RULES$carry[k]]; if (RULES$sub[k] == "动脉线") x <- x[art == TRUE] else if (RULES$sub[k] == "其他") x <- x[art == FALSE]
    rbindlist(lapply(c(">15", "≥15"), function(b) { v <- if (b == ">15") x$gt_bound else x$ge_bound
      data.table(pop = p, rule = RULES$rule[k], sub = RULES$sub[k], carry = RULES$carry[k], bnd = b, my_n = length(v), my_flag = sum(v == "flag"), my_noflag = sum(v == "noflag"), my_indet = sum(v == "indet")) })) })) }))
PBC <- merge(REP, PBC, by = c("pop", "rule", "sub", "carry", "bnd"))
num <- function(s) as.numeric(gsub(",", "", s)); okc <- function(s, v) if (identical(s, "<11")) v >= 1 & v <= 10 else num(s) == v
PBC[, ok_s := mapply(okc, n_s, my_n) & mapply(okc, flag_s, my_flag) & mapply(okc, noflag_s, my_noflag) & mapply(okc, indet_s, my_indet)]
PBC[, ok_e := num(n_e) == my_n & num(flag_e) == my_flag & num(noflag_e) == my_noflag & num(indet_e) == my_indet]
H <- readLines(file.path("output_safe", "U44_runs", "run1", "hashes.txt")); hs <- strsplit(H, "  ", fixed = TRUE)
HASH <- data.table(pop = sub("/.*$", "", vapply(hs, `[`, "", 2)), file = sub("^[^/]+/", "", vapply(hs, `[`, "", 2)), sha256 = vapply(hs, `[`, "", 1), rows = as.integer(sub("^rows=", "", vapply(hs, `[`, "", 3))))
# 病例池（只为相邻相同值的描述；正式运行中病例池只含供体）
PF <- sort(list.files(CD, "^pool_.*[.]rds$", full.names = TRUE)); stopifnot(length(PF) == 256L)
DAT <- lapply(PF, readRDS); DPTS <- rbindlist(lapply(DAT, `[[`, "dpts")); DWIN <- rbindlist(lapply(DAT, `[[`, "dwin")); rm(DAT); invisible(gc())
stopifnot(nrow(DWIN) == 38024L); DPTS <- DPTS[DID %in% DWIN$DID]
MET <- list(); R_POP <- c()
for (pop in POPS) { co <- COH[[pop]]; REF <- co$ref_all[eligible == TRUE]; setorder(REF, LOG_ID); R <- u44_R_rule(sum(REF$Href > 15)); R_POP[pop] <- R
  SWS <- co$win_art[LOG_ID %in% REF$LOG_ID, .(LOG_ID, sws = ws)]; NEED <- merge(REF[, .(LOG_ID, we)], SWS, by = "LOG_ID")[, .(LOG_ID, need = (we - floor(sws / 60) * 60) / 60)]
  CAND <- readRDS(file.path(CD, sprintf("cand_%s.rds", pop)))
  D <- list(REF = REF, P = co$P, R1 = co$R1, SWS = SWS, NEED = NEED, CAND = CAND, DPTS = NULL, DWIN = NULL, prep = NULL)
  PL <- u44_pipeline(D, R, file.path(DD, pop), batch = U44$BATCH)                     # 全部批都已完成：只读回
  MET[[pop]] <- u44_metrics_pop(pop, co, PL, D, R, PBC, HASH); message(pop, " metrics recomputed") }
FB <- u44_fb(DPTS, DWIN)
new <- u44_build(MET, FB, FALSE); old <- readLines(file.path("manuscript", "_supp_parts", "U44_runs", "run1", "U44_results_exact.md"), encoding = "UTF-8")[-(1:2)]
same <- identical(new, old); nd <- if (same) 0L else sum(new[seq_len(min(length(new), length(old)))] != old[seq_len(min(length(new), length(old)))]) + abs(length(new) - length(old))
writeLines(c("# U46：U44 指标的重算核对（R18 组装用）", "",
  sprintf("用 U44 第 1 次正式运行保存的输出（缓存与每批的结果），以同一个 `u44_metrics_pop`、`u44_build` 与重抽样种子 %d 重算。没有重新遮挡或计算任何场景。", U44$SEED_BOOT), "",
  sprintf("- 重算得到的精确数版正文与 `manuscript/_supp_parts/U44_runs/run1/U44_results_exact.md` 第三行起逐行相同：**%s**（%d 行；不同的行 %d）。", if (same) "是" else "否", length(new), nd),
  "- 相同时，正文与 S11.8 的数字用重算得到的未取整的值，按 `rhu()`（四舍五入，.5 进位）取一位小数。"), file.path("output_safe", "U46_u44_recompute.md"), useBytes = TRUE)
if (!same) { cat("U46 recompute: MISMATCH\n"); quit(save = "no", status = 3L) }
saveRDS(list(MET = MET, FB = FB, R = R_POP), file.path(OD, "u44_met_run1.rds"))
cat("U46 recompute: identical to the run1 exact report\n")
