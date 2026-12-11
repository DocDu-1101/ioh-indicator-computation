# ============================================================
# U46（R18 组装，指令第 3 节）：正文与英文文本 T2、T5 中 U44 数字的未取整值（只读已有输出；不重新遮挡、不重新计算任何场景）
#   读：derived_local/U44/run1/cache/（研究队列的缓存、病例池缓存）与 derived_local/U44/run1/<队列>/S2_b*.rds（S2 每批的结果）
#   S2 的病例均值与重抽样：与 u44_metrics_pop 相同（同一个 cmeans、同一个种子 20261102、种子之后第一次用随机数就是合格病例患者的 2,000 组次数），
#   所以与 U44 正式报告是同一组重抽样。**核对**：按 U44 报告的格式（两位小数）写出后，与精确数版中的对应文字逐字相同，不同就停止（退出码 3）
#   另：MOVER 供体袖带点相邻相同值的比例（同 u44_fb，全部）
#   写：output_safe/U46_u44_values.md 与 .tsv（只有汇总数：未取整的值与按 rhu() 取一位小数的值）
#   运行：Rscript R/U46_u44_values.R
# ============================================================
source(file.path("R", "U44_lib.R")); source(file.path("R", "U44_report.R"))
rhu <- function(v, d) sign(v) * floor(abs(v) * 10^d + 0.5 + 1e-9) / 10^d                      # 项目的取整函数（R/U25b_number_check.R 第 40 行）
CD <- file.path("derived_local", "U44", "run1", "cache"); DD <- file.path("derived_local", "U44", "run1")
EX <- readLines(file.path("manuscript", "_supp_parts", "U44_results_exact.md"), encoding = "UTF-8")
V <- list(); CHK <- list()
for (pop in POPS) { co <- readRDS(file.path(CD, sprintf("coh_%s.rds", pop))); REF <- co$ref_all[eligible == TRUE]; setorder(REF, LOG_ID); ids <- REF$LOG_ID
  fs <- sort(list.files(file.path(DD, pop), "^S2_b[0-9]+[.]rds$", full.names = TRUE)); B <- lapply(fs, readRDS)
  res <- setorder(rbindlist(lapply(B, `[[`, "res")), carry, LOG_ID, draw); own <- setorder(rbindlist(lapply(B, `[[`, "own")), LOG_ID, draw); rm(B)
  cm <- cmeans(res, own, REF); x5 <- cm[carry == 5]; x15 <- cm[carry == 15]; stopifnot(identical(x5$LOG_ID, ids), identical(x15$LOG_ID, ids))
  pid <- co$per[match(ids, LOG_ID)]$pid; stopifnot(!anyNA(pid))
  set.seed(U44$SEED_BOOT); Mb <- u44_boot_counts(pid); Wc <- Mb[, match(pid, colnames(Mb)), drop = FALSE]
  f <- as.numeric(x5$ref_cls == "flag"); pr <- u44_rstat(Wc, x5$p_noflag * f, f); m3 <- m3row(x5, x15, Wc); mc <- u44_mcse(res, REF, 5)
  V[[pop]] <- data.table(pop = pop, item = c("primary", "primary_lo", "primary_hi", "mcse_pp", "dI", "dI_lo", "dI_hi", "dN", "dN_lo", "dN_hi", "n_flag_pat", "n_elig", "n_art", "R"),
    value = c(100 * pr[["est"]], 100 * pr[["lo"]], 100 * pr[["hi"]], 100 * mc, 100 * m3$d_indet[["est"]], 100 * m3$d_indet[["lo"]], 100 * m3$d_indet[["hi"]],
              100 * m3$d_nf[["est"]], 100 * m3$d_nf[["lo"]], 100 * m3$d_nf[["hi"]], uniqueN(pid[REF$Href > 15]), nrow(REF), length(co$art), u44_R_rule(sum(REF$Href > 15))))
  # 与精确数版逐字核对（第 3 节主要指标一行；第 5 节 S2 一行的前两个差）
  lab <- LAB[[pop]]; s3 <- sprintf("| %s | %d | %d | %.2f%%（%.2f–%.2f） | %.2f |", lab, uniqueN(pid[REF$Href > 15]), u44_R_rule(sum(REF$Href > 15)), 100 * pr[["est"]], 100 * pr[["lo"]], 100 * pr[["hi"]], 100 * mc)
  pp <- function(v) sprintf("%+.2f（%+.2f 至 %+.2f）", 100 * v[["est"]], 100 * v[["lo"]], 100 * v[["hi"]])
  s5 <- sprintf("| %s | **S2 移植真实袖带时间模式（主要场景）** | %s | %s |", lab, pp(m3$d_indet), pp(m3$d_nf))
  CHK[[pop]] <- data.table(pop = pop, primary_line = s3 %in% EX, m3_line = any(startsWith(EX, s5))) }
V <- rbindlist(V); CHK <- rbindlist(CHK)
# MOVER 供体袖带点相邻相同值的比例（同 u44_fb 的「全部」）
PF <- sort(list.files(CD, "^pool_.*[.]rds$", full.names = TRUE)); stopifnot(length(PF) == 256L)
DAT <- lapply(PF, readRDS); DPTS <- rbindlist(lapply(DAT, `[[`, "dpts")); DWIN <- rbindlist(lapply(DAT, `[[`, "dwin")); rm(DAT); invisible(gc()); stopifnot(nrow(DWIN) == 38024L)
FB <- u44_fb(DPTS[DID %in% DWIN$DID], DWIN); ties <- 100 * FB[ph == "全部"]$same
ex_ties <- grep("^\\| 全部 \\| ", EX, value = TRUE); ok_ties <- length(ex_ties) == 1 && grepl(sprintf("| %.1f%% |", ties), ex_ties, fixed = TRUE)
V <- rbind(V, data.table(pop = "MOVER donors", item = "adjacent_identical_pct", value = ties))
V[, r1 := rhu(value, 1)]
ok <- all(CHK$primary_line) && all(CHK$m3_line) && ok_ties
fwrite(V, file.path("output_safe", "U46_u44_values.tsv"), sep = "\t")
writeLines(c("# U46：正文与英文文本中 U44 数字的未取整值（R18 组装用）", "",
  "只读 U44 第 1 次正式运行保存的 S2 结果与缓存；病例均值、重抽样（种子 20261102，同一组 2,000 次）与 MCSE 的算法与 `u44_metrics_pop` 相同。百分数与百分点按 `rhu()`（四舍五入，.5 进位）取一位小数。", "",
  sprintf("**核对：** 按 U44 报告的格式写出后，与 `manuscript/_supp_parts/U44_results_exact.md` 的对应文字逐字相同——主要指标一行：%s；S2 的 M3 一行：%s；相邻相同值（全部）：%s。", paste(CHK$primary_line, collapse = "、"), paste(CHK$m3_line, collapse = "、"), ok_ties), "",
  "| 队列 | 项 | 未取整的值 | 一位小数 |", "|---|---|---|---|", sprintf("| %s | %s | %.6f | %s |", V$pop, V$item, V$value, format(V$r1, nsmall = 1)), ""),
  file.path("output_safe", "U46_u44_values.md"), useBytes = TRUE)
if (!ok) { cat("U46 values: MISMATCH with the exact report\n"); quit(save = "no", status = 3L) }
cat("U46 values: all checks match the exact report\n")
