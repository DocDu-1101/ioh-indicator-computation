# ============================================================
# U 系列共用：本机 R 运行时瞬时错误的重试包装（2026-10-11，OSF 登记之后、看到任何真实 U 模块结果之前；见 deviations.md）
# retry_call(fun, ...)：同一输入最多尝试 3 次；每次失败记录错误信息并累计重试次数；
#   3 次都失败时返回失败标记（class "retry_fail"），不抛出错误，由调用方按已有的失败规则处理。
# 随机数：调用前保存 .Random.seed，每次尝试之后恢复，因此包装本身不消耗也不改变随机数流
#   （被包装的 glm / glm.fit / lrm / predict / anova / contrast 都不使用随机数；恢复操作保证即使出错重试也不影响随机数流）。
# 只改变错误处理，不改变任何估计量、模型、种子或重抽样次数。
# ============================================================
RETRY_STATS <- new.env()
retry_reset <- function() {
  RETRY_STATS$calls <- 0L; RETRY_STATS$retries <- 0L; RETRY_STATS$max_retries <- 0L
  RETRY_STATS$failed <- 0L; RETRY_STATS$errors <- character()
}
retry_reset()

retry_call <- function(fun, ..., max_tries = 3L) {
  ge <- globalenv()
  had <- exists(".Random.seed", envir = ge, inherits = FALSE)
  seed0 <- if (had) get(".Random.seed", envir = ge, inherits = FALSE) else NULL
  restore <- function() {
    if (had) assign(".Random.seed", seed0, envir = ge)
    else if (exists(".Random.seed", envir = ge, inherits = FALSE)) rm(".Random.seed", envir = ge)
  }
  RETRY_STATS$calls <- RETRY_STATS$calls + 1L
  last <- ""
  for (k in seq_len(max_tries)) {
    res <- tryCatch(fun(...), error = function(e) structure(list(msg = conditionMessage(e)), class = "retry_error"))
    restore()
    if (!inherits(res, "retry_error")) {
      RETRY_STATS$retries <- RETRY_STATS$retries + (k - 1L)
      RETRY_STATS$max_retries <- max(RETRY_STATS$max_retries, k - 1L)
      return(res)
    }
    last <- res$msg
    if (length(RETRY_STATS$errors) < 200L) RETRY_STATS$errors <- c(RETRY_STATS$errors, last)
  }
  RETRY_STATS$retries <- RETRY_STATS$retries + (max_tries - 1L)
  RETRY_STATS$max_retries <- max(RETRY_STATS$max_retries, max_tries - 1L)
  RETRY_STATS$failed <- RETRY_STATS$failed + 1L
  structure(list(msg = last), class = "retry_fail")
}
is_retry_fail <- function(x) inherits(x, "retry_fail")
# 3 次都失败时停止运行（用于原本就会因错误停止的拟合，保持原有失败规则）
retry_or_stop <- function(fun, ...) {
  r <- retry_call(fun, ...)
  if (is_retry_fail(r)) stop("重试 3 次仍失败：", r$msg)
  r
}
retry_summary <- function() data.frame(调用次数 = RETRY_STATS$calls, 重试总次数 = RETRY_STATS$retries, 单次调用最多重试 = RETRY_STATS$max_retries,
                                       三次都失败的调用 = RETRY_STATS$failed, 不同错误信息 = length(unique(RETRY_STATS$errors)))

# 内部数值结果（点估计、bootstrap / 零分布统计量、重试统计）存本地，不进 git；文件名含模式与运行标记（U6_RUN_TAG）
u_internal_path <- function(stem) {
  dir.create(file.path("derived_local", "U6_internal"), showWarnings = FALSE, recursive = TRUE)
  tag <- Sys.getenv("U6_RUN_TAG", "")
  file.path("derived_local", "U6_internal", paste0(if (exists("U_REAL") && isTRUE(U_REAL)) "real" else "dryrun", if (nzchar(tag)) paste0("_", tag) else "", "_", stem, ".rds"))
}
u_save_internal <- function(stem, obj) saveRDS(c(obj, list(retry = retry_summary(), retry_errors = unique(RETRY_STATS$errors))), u_internal_path(stem), compress = FALSE)
