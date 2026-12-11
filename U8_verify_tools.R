# ============================================================
# 结果核对工具（2026-10-11，看到真实结果之后编写；只用于核对，不参与任何分析）
# 由此前在临时目录中运行的核对脚本整理而来，供正式核对与阴性对照（tests/test_U_negative_controls.R）共用
#   check_r9()    ：已保存的零分布（原 6 组）与 R9_null_replicates.csv 逐次比较（基础 R 下标取子集，避免列名 k 的作用域问题）
#   cmp_points()  ：主运行与复核运行的点估计逐项比较（差 ≤ tol）
#   hash_obj()    ：对象哈希（serialize 后 MD5），用于两次运行结果的比较
# ============================================================
suppressPackageStartupMessages(library(data.table))

# saved：R9 存档（data.frame，列 family, rep, median, n_sig, stouffer, k）；S_null：list(规格组 = N×4 矩阵 [median, n_sig, stouffer, k])
check_r9 <- function(saved, S_null, tol = 1e-9) {
  saved <- as.data.frame(saved)
  fams <- unique(saved$family)
  out <- lapply(fams, function(fam) {
    sv <- saved[saved$family == fam, , drop = FALSE]; sv <- sv[order(sv$rep), , drop = FALSE]
    nw <- S_null[[fam]]
    if (is.null(nw)) return(data.frame(family = fam, n = 0L, ok = FALSE, first_bad = NA_integer_))
    n_ok <- nrow(sv) > 0 && nrow(sv) == nrow(nw) && identical(as.integer(sv$rep), seq_len(nrow(nw)))
    if (!n_ok) return(data.frame(family = fam, n = nrow(sv), ok = FALSE, first_bad = NA_integer_))
    bad <- sv$n_sig != nw[, 2] | sv$k != nw[, 4] | abs(sv$median - nw[, 1]) > tol | abs(sv$stouffer - nw[, 3]) > tol
    bad[is.na(bad)] <- TRUE
    data.frame(family = fam, n = nrow(sv), ok = !any(bad), first_bad = if (any(bad)) which(bad)[1] else NA_integer_)
  })
  do.call(rbind, out)
}

# 递归展开数值叶子
flat_num <- function(x) { if (is.data.frame(x)) x <- as.list(x)
  if (is.list(x)) unlist(lapply(x, flat_num)) else if (is.numeric(x) || is.logical(x)) as.numeric(x) else numeric() }
get_path <- function(o, p) Reduce(function(acc, k) acc[[k]], strsplit(p, "/")[[1]], o)
# a、b：两次运行保存的内部结果（list）；parts：要比较的组成部分路径（如 "MOVER/PT"）；返回每个部分是否一致
cmp_points <- function(a, b, parts, tol = 1e-10) {
  vapply(parts, function(p) {
    x <- flat_num(get_path(a, p)); y <- flat_num(get_path(b, p))
    length(x) > 0 && length(x) == length(y) && all(is.na(x) == is.na(y)) && (all(is.na(x)) || max(abs(x - y), na.rm = TRUE) <= tol)
  }, logical(1))
}

hash_obj <- function(o) { f <- tempfile(); con <- file(f, "wb"); serialize(o, con, xdr = TRUE); close(con); h <- unname(tools::md5sum(f)); unlink(f); h }

POINT_PARTS <- list(
  moduleA = c("MOVER/PT", "MOVER/BIN", "VitalDB/PT", "VitalDB/BIN"),
  moduleB_vitaldb = c("FM", "FA", "bM", "bM_min", "bV_min", "noasa_min", "FV_noasa", "FM_noasa", "FM_r0", "adjA", "adjB", "adjC", "SENS", "los_p75", "spec_obs", "spec_S_obs"),
  moduleB_mover_spec384 = c("obs", "S_obs"),
  moduleC = c("C1", "C2"),
  moduleD = c("MOVER/ev_lin", "MOVER/ev_60", "MOVER/b", "MOVER/ct", "MOVER/rr", "VitalDB/ev_lin", "VitalDB/ev_60", "VitalDB/b", "VitalDB/ct", "VitalDB/rr"))
