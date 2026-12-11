# ============================================================
# U10 第 5 项：核对 U9b_T8a_T1 运行时的 2 条 R 警告（cannot change value of locked binding for 'FUN'）是否影响结果（只用暴露数据）
#   1. 按 U9b_T8a_report_T1.R 的同样设置与种子，逐设置重算：bootstrap 实际完成的次数（应为 2,000）、出错次数、
#      返回 NA 的次数（计数单位：版本 × 阈值 × 规则 × 重抽样，指标为起点平均后的 κ、灵敏度、特异度；只报告计数）
#   2. 用原 run_setting() 重算全部结果，与已保存的 output_safe/U9_tables/U9b_T8a_T1.csv 逐格比较
# 输出：output_safe/U9_tables/U10_T1_bootcheck.csv（只含计数与比较结果）
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U9b_lib_analysis.R")
CM <- load_full("MOVER"); CV <- load_full("VitalDB")
settings <- function(M, V, tag) {
  s <- list(list(lab = paste0(tag, "跨队列：MOVER 推导 → VitalDB 验证"), der = M, val = V), list(lab = paste0(tag, "跨队列：VitalDB 推导 → MOVER 验证"), der = V, val = M))
  h <- split_half(M); s <- c(s, list(list(lab = paste0(tag, "队列内：MOVER 50/50"), der = h$der, val = h$val)))
  h <- split_half(V); c(s, list(list(lab = paste0(tag, "队列内：VitalDB 50/50"), der = h$der, val = h$val)))
}
SS <- c(settings(CM, CV, "全库，"), settings(subset_cohort(CM, CM$los), subset_cohort(CV, CV$los), "术后住院 ≥1 天，"))
count_setting <- function(S) {
  der <- S$der; val <- S$val; nv <- val$n
  set.seed(SEED); idx <- matrix(sample.int(nv, nv * B, replace = TRUE), nv, B)
  Wb <- apply(idx, 2, tabulate, nbins = nv); rm(idx)
  n_done <- ncol(Wb); n_err <- 0L; na_k <- 0L; na_s <- 0L; na_p <- 0L; cells <- 0L
  for (v in VERS) for (t in TS) for (rn in names(RULES)) {
    r <- tryCatch({
      phs <- colnames(der$W[[v]])
      per <- lapply(phs, function(p) { c_p <- RULES[[rn]](der$X, der$W[[v]][, p], t); rr <- val$X >= t; w <- val$W[[v]][, p] >= c_p
        I <- cbind(tp = rr & w, fn = rr & !w, fp = !rr & w, tn = !rr & !w) * 1; bt <- crossprod(I, Wb)
        agree_from_counts(bt["tp", ], bt["fn", ], bt["fp", ], bt["tn", ]) })
      btm <- Reduce(`+`, lapply(per, function(m) { m[is.na(m)] <- 0; m })) / Reduce(`+`, lapply(per, function(m) (!is.na(m)) * 1))
      c(k = sum(is.na(btm[, "kappa"])), s = sum(is.na(btm[, "sens"])), p = sum(is.na(btm[, "spec"])))
    }, error = function(e) NULL)
    cells <- cells + B
    if (is.null(r)) { n_err <- n_err + 1L; next }
    na_k <- na_k + r[["k"]]; na_s <- na_s + r[["s"]]; na_p <- na_p + r[["p"]]
  }
  data.table(设置 = S$lab, bootstrap完成次数 = n_done, 组合数 = length(VERS) * length(TS) * length(RULES), 出错的组合 = n_err,
             重抽样单元 = cells, κ为NA = na_k, 灵敏度为NA = na_s, 特异度为NA = na_p)
}
CNT <- rbindlist(lapply(SS, count_setting))
# 用原 run_setting() 重算全部结果并与已保存的表逐格比较
NEW <- rbindlist(lapply(SS, function(S) run_setting(S$lab, S$der, S$val)))
OLD <- fread(file.path(U9_DIR, "U9b_T8a_T1.csv"), encoding = "UTF-8", colClasses = "character")
NEWc <- NEW[, lapply(.SD, as.character)]
same_dim <- identical(dim(NEWc), dim(OLD)) && identical(names(NEWc), names(OLD))
n_diff <- if (same_dim) sum(as.matrix(NEWc) != as.matrix(OLD)) else NA_integer_
CNT[, 与已保存结果逐格比较 := if (isTRUE(same_dim) && n_diff == 0) "完全相同" else sprintf("不同（%s 格）", n_diff)]
fwrite(CNT, file.path(U9_DIR, "U10_T1_bootcheck.csv"))
print(CNT)
