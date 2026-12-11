# ============================================================
# U14：双次运行（方案 v2 §6）的比较。只报告是否一致与最大差值，不打印任何数值本身。
# 用法：Rscript U14_compare_runs.R <本地结果目录 1> <本地结果目录 2> <输出目录 1> <输出目录 2>
#   本地结果目录：脚本经 u14_save() 另存的全精度对象（.rds）；输出目录：脚本写出的报告（.md / .csv），由 U14_double_run.ps1 移入
# 规则：两边的文件名集合必须相同；.rds 递归比较——数值逐个 |差| ≤ 1e-12（NA 位置相同），其他（字符、因子、逻辑、名称）完全相同；
#       .md / .txt 去掉含「生成时间」「用时」或「运行时错误重试」（进程内重试次数）的行后，非数字文本完全相同，文中数字逐个 |差| ≤ 1e-12；.csv 按表格同样比较
# 退出码：0 = 一致；3 = 不一致；2 = 参数或文件问题。U14_CMP_LIB_ONLY=1 时只定义函数（供测试）
# ============================================================
TOL <- 1e-12
cmp_obj <- function(a, b, path = "") {
  if (is.data.frame(a)) a <- as.list(a); if (is.data.frame(b)) b <- as.list(b)
  if (is.factor(a)) a <- as.character(a); if (is.factor(b)) b <- as.character(b)
  if (is.list(a) || is.list(b)) {
    if (!(is.list(a) && is.list(b)) || length(a) != length(b) || !identical(names(a), names(b))) return(list(ok = FALSE, d = Inf, where = path))
    r <- lapply(seq_along(a), function(i) cmp_obj(a[[i]], b[[i]], paste0(path, "/", if (is.null(names(a))) i else names(a)[i])))
    bad <- r[!vapply(r, `[[`, logical(1), "ok")]
    return(list(ok = length(bad) == 0, d = max(c(0, vapply(r, `[[`, numeric(1), "d"))), where = if (length(bad)) bad[[1]]$where else ""))
  }
  if (is.numeric(a) && is.numeric(b)) {
    if (length(a) != length(b) || !identical(is.na(a), is.na(b)) || !identical(names(a), names(b))) return(list(ok = FALSE, d = Inf, where = path))
    d <- if (all(is.na(a))) 0 else max(abs(a - b), na.rm = TRUE); if (!is.finite(d)) d <- if (identical(a, b)) 0 else Inf
    return(list(ok = d <= TOL, d = d, where = if (d <= TOL) "" else path))
  }
  ok <- identical(unname(a), unname(b)) && identical(names(a), names(b)); list(ok = ok, d = if (ok) 0 else Inf, where = if (ok) "" else path)
}
num_re <- "-?[0-9]+(\\.[0-9]+)?([eE][-+]?[0-9]+)?"
cmp_text <- function(fa, fb) {
  rd <- function(f) { x <- readLines(f, encoding = "UTF-8", warn = FALSE); x[!grepl("生成时间|用时|运行时错误重试", x)] }          # 运行诊断（时间、进程内重试次数）不是分析结果，不比较
  a <- rd(fa); b <- rd(fb)
  if (length(a) != length(b)) return(list(ok = FALSE, d = Inf, where = basename(fa)))
  ta <- gsub(num_re, "#", a); tb <- gsub(num_re, "#", b)
  if (!identical(ta, tb)) return(list(ok = FALSE, d = Inf, where = basename(fa)))
  na <- as.numeric(unlist(regmatches(a, gregexpr(num_re, a)))); nb <- as.numeric(unlist(regmatches(b, gregexpr(num_re, b))))
  d <- if (length(na)) max(abs(na - nb)) else 0; list(ok = d <= TOL, d = d, where = if (d <= TOL) "" else basename(fa))
}
compare_dirs <- function(l1, l2, o1, o2) {
  lf <- function(d) if (dir.exists(d)) { x <- sort(list.files(d, recursive = TRUE)); x[!grepl("^_|/_", x)] } else character()   # 以 _ 开头的是运行日志，不比较
  R <- list()
  for (pair in list(c(l1, l2), c(o1, o2))) { f1 <- lf(pair[1]); f2 <- lf(pair[2])
    if (!identical(f1, f2)) { R[[length(R) + 1]] <- data.frame(文件 = paste(setdiff(union(f1, f2), intersect(f1, f2)), collapse = ";"), 一致 = FALSE, 最大差 = Inf); next }
    for (f in f1) { a <- file.path(pair[1], f); b <- file.path(pair[2], f)
      r <- if (grepl("[.]rds$", f)) cmp_obj(readRDS(a), readRDS(b)) else if (grepl("[.]csv$", f)) cmp_obj(utils::read.csv(a), utils::read.csv(b))
           else if (grepl("[.]png$", f)) { s <- identical(unname(tools::md5sum(a)), unname(tools::md5sum(b))); list(ok = s, d = if (s) 0 else Inf, where = f) }   # U15：图按字节比较
           else cmp_text(a, b)
      R[[length(R) + 1]] <- data.frame(文件 = f, 一致 = r$ok, 最大差 = r$d) } }
  do.call(rbind, R)
}
if (!identical(Sys.getenv("U14_CMP_LIB_ONLY"), "1")) {
  args <- commandArgs(trailingOnly = TRUE); if (length(args) != 4) { cat("用法：Rscript U14_compare_runs.R <本地1> <本地2> <输出1> <输出2>\n"); quit(status = 2) }
  X <- compare_dirs(args[1], args[2], args[3], args[4])
  if (is.null(X) || !nrow(X)) { cat("COMPARE: 没有可比较的文件\n"); quit(status = 2) }
  for (i in seq_len(nrow(X))) cat(sprintf("  %s：%s（最大差 %s）\n", X$文件[i], if (X$一致[i]) "一致" else "不一致", format(X$最大差[i], digits = 3)))
  ok <- all(X$一致); cat(sprintf("COMPARE: %s；文件 %d 个；最大差 %s\n", if (ok) "一致" else "不一致", nrow(X), format(max(X$最大差), digits = 3)))
  quit(status = if (ok) 0 else 3)
}
