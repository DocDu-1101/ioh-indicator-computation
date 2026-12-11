# ============================================================
# U39：哈希不同的 .rds（原项目对复跑克隆）逐元素比较，找出是哪些元素不同——只输出元素的路径（名称）与数值的最大差，不输出任何数值本身
#   递归比较：数值逐个 |差| ≤ 1e-12（NA 位置相同），字符、逻辑、名称完全相同；属性不比较（只有属性不同 = MD5 不同而这里一致）
#   不同的元素若全部是运行诊断（路径中含 用时、time、sec、elapsed、minute、retry、重试、attempt、date），计为「只差运行诊断」
#   用法：Rscript --vanilla R/U39_check_rds.R <原项目> <克隆> <任务名> <路径 1> [<路径 2> …]（文件或文件夹，相对项目根目录；文件夹取其中全部 .rds）
#   结果追加到 C:/mover/repro_20261027/U39_rds_check.tsv：job、file、status、differing_paths（最多 5 个）、max_diff
# ============================================================
a <- commandArgs(TRUE); src <- a[1]; dest <- a[2]; job <- a[3]; P <- a[-(1:3)]
out <- "C:/mover/repro_20261027/U39_rds_check.tsv"
if (!file.exists(out)) cat("job\tfile\tstatus\tdiffering_paths\tmax_diff\n", file = out)
DIAG <- "用时|time|sec|elapsed|minute|retry|重试|attempt|date"   # date：U39 第三轮补（u27 的分块结果记有运行日期）
diffs <- function(x, y, path = "") {   # 返回 list(paths = 不同的元素路径, d = 数值最大差)
  if (is.data.frame(x)) x <- as.list(x); if (is.data.frame(y)) y <- as.list(y)
  if (is.factor(x)) x <- as.character(x); if (is.factor(y)) y <- as.character(y)
  if (is.list(x) || is.list(y)) {
    if (!(is.list(x) && is.list(y)) || length(x) != length(y) || !identical(names(x), names(y))) return(list(paths = paste0(path, "（结构）"), d = Inf))
    r <- lapply(seq_along(x), function(i) diffs(x[[i]], y[[i]], paste0(path, "/", if (is.null(names(x)) || names(x)[i] == "") i else names(x)[i])))
    return(list(paths = unlist(lapply(r, `[[`, "paths")), d = max(c(0, vapply(r, `[[`, numeric(1), "d")))))
  }
  if (is.numeric(x) && is.numeric(y)) {
    if (length(x) != length(y) || !identical(is.na(x), is.na(y))) return(list(paths = paste0(path, "（长度或缺失）"), d = Inf))
    d <- if (all(is.na(x))) 0 else max(abs(x - y), na.rm = TRUE)
    return(list(paths = if (d > 1e-12) path else character(), d = if (d > 1e-12) d else 0))
  }
  if (identical(unname(x), unname(y)) && identical(names(x), names(y))) list(paths = character(), d = 0) else list(paths = path, d = Inf)
}
for (p in P) {
  fs <- if (dir.exists(file.path(dest, p))) file.path(p, list.files(file.path(dest, p), "[.]rds$", recursive = TRUE)) else p
  for (f in fs) {
    s <- file.path(src, f); r <- file.path(dest, f)
    st <- if (!file.exists(s) || !file.exists(r)) "缺少" else if (unname(tools::md5sum(s)) == unname(tools::md5sum(r))) "逐字节相同" else NA
    dp <- character(); d <- 0
    if (is.na(st)) { z <- diffs(readRDS(s), readRDS(r)); dp <- z$paths; d <- z$d
      st <- if (!length(dp)) "只差属性" else if (all(grepl(DIAG, dp, ignore.case = TRUE))) "只差运行诊断" else "数值或内容不同" }
    cat(sprintf("%s\t%s\t%s\t%s\t%s\n", job, f, st, paste(head(unique(dp), 5), collapse = "; "), format(d, digits = 3)), file = out, append = TRUE)
  }
}
X <- read.delim(out, sep = "\t", stringsAsFactors = FALSE); X <- X[X$job == job, ]
cat(sprintf("%s: %s\n", job, paste(sprintf("%s %d", names(table(X$status)), as.integer(table(X$status))), collapse = "，")))
