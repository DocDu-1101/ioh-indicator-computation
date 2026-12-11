# ============================================================
# U16c：写后读回核对（作者确认，U16 待决定第 7 项 (B) 及其补充；tag u2-prereal-freeze-r1 之后、正式试跑之前）。只改 I/O，不改任何数值。
#   safe_save(obj, f)：
#     1. 写到临时文件 f.tmp。对象 > 5 MB 时不压缩（compress = FALSE），避开压缩这一步（计时试跑中写坏的都是约 15 MB 的压缩文件）；其余照旧压缩
#     2. 立即读回，与内存对象逐位比较（两边都经 serialize / unserialize，去掉 data.table 的内存指针属性后 identical()）
#     3. 一致才改名为正式文件 f；不一致或读回出错：删掉临时文件重写，最多 3 次
#     4. 3 次都没有通过：记「写入失败」并 stop()，调用方的这一步不算完成，由分段运行器按失败重试
#   每次核对失败都记入写入记录（默认 output_safe/U9_tables/U16c_write_log.tsv；环境变量 U16_WRITE_LOG 可改，供测试用）：时间、文件、第几次、原因
#   writer 参数只供单元测试替换（模拟写坏的文件）
# 使用者：U13_T5_run.R（准备汇总、重复分段、bootstrap 验证分段）、U14_T5_lib.R（β 校准的求值缓存、叠加真值步骤）
# ============================================================
U16_BIG <- 5 * 1024^2
u16_writer <- function(obj, path, compress) saveRDS(obj, path, compress = compress)
u16_norm <- function(x) unserialize(serialize(x, NULL))
u16_write_log <- function(f, k, why) {
  lg <- Sys.getenv("U16_WRITE_LOG", file.path("output_safe", "U9_tables", "U16c_write_log.tsv"))
  if (!file.exists(lg)) cat("时间\t文件\t第几次\t原因\n", file = lg)
  cat(sprintf("%s\t%s\t%d\t%s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), basename(f), k, gsub("[\t\r\n]+", " ", why)), file = lg, append = TRUE)
}
safe_save <- function(obj, f, max_tries = 3L, writer = u16_writer) {
  cmp <- as.numeric(utils::object.size(obj)) <= U16_BIG
  ref <- u16_norm(obj); tmp <- paste0(f, ".tmp")
  for (k in seq_len(max_tries)) {
    if (file.exists(tmp)) file.remove(tmp)
    why <- tryCatch({ writer(obj, tmp, cmp); if (identical(readRDS(tmp), ref)) "ok" else "读回的内容与内存对象不一致" },
                    error = function(e) paste0("读回出错：", conditionMessage(e)))
    if (identical(why, "ok")) {
      if (file.exists(f)) file.remove(f)
      if (!file.rename(tmp, f)) stop("改名失败：", basename(tmp))
      return(invisible(k))
    }
    u16_write_log(f, k, why)
  }
  if (file.exists(tmp)) file.remove(tmp)
  u16_write_log(f, max_tries, "写入失败（3 次都没有通过读回核对；这一步不算完成）")
  stop("写入失败：", basename(f), "（3 次都没有通过读回核对）")
}
