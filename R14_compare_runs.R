# ============================================================
# 投稿前审查 阶段 14：比较两次干净重跑（A、B）的全部数值输出
# 文本报告中去掉只含时间信息的行（生成时间、代码版本、运行时间/耗时）后逐行比较；CSV 逐单元比较；
# derived_local 只比较 MD5（不读取数据内容）。
# 输出：output_safe/R14_rerun_compare.txt
# ============================================================
source("config.R")
A <- file.path(OUT_DIR, "R14_run_A"); B <- file.path(OUT_DIR, "R14_run_B")
rep_ <- open_report(file.path(OUT_DIR, "R14_rerun_compare.txt")); w <- rep_$w
w("两次干净重跑的输出比对    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
fa <- list.files(A, recursive = TRUE); fb <- list.files(B, recursive = TRUE)
w("A 文件数 ", length(fa), "；B 文件数 ", length(fb), "；只在 A：", paste(setdiff(fa, fb), collapse = ", "), "；只在 B：", paste(setdiff(fb, fa), collapse = ", "))
TIME_PAT <- "生成时间|代码版本|运行时间|耗时|零分布部分运行时间|总运行时间"
strip <- function(x) x[!grepl(TIME_PAT, x)]
res <- rbindlist(lapply(intersect(fa, fb), function(f) {
  la <- readLines(file.path(A, f), encoding = "UTF-8", warn = FALSE); lb <- readLines(file.path(B, f), encoding = "UTF-8", warn = FALSE)
  if (basename(f) == "derived_local_md5.tsv") {
    da <- fread(file.path(A, f), header = FALSE); db <- fread(file.path(B, f), header = FALSE)
    m <- merge(da, db, by = "V1", all = TRUE)
    return(data.table(file = f, identical = all(m$V2.x == m$V2.y, na.rm = FALSE) && !anyNA(m), n_diff = sum(m$V2.x != m$V2.y | is.na(m$V2.x) | is.na(m$V2.y)),
                      note = paste(m[V2.x != V2.y | is.na(V2.x) | is.na(V2.y)]$V1, collapse = "; ")))
  }
  sa <- strip(la); sb <- strip(lb)
  same <- identical(sa, sb)
  nd <- if (same) 0L else sum(sa[seq_len(min(length(sa), length(sb)))] != sb[seq_len(min(length(sa), length(sb)))]) + abs(length(sa) - length(sb))
  data.table(file = f, identical = same, n_diff = nd, note = if (same) "" else paste0("首个不同行：", which(sa[seq_len(min(length(sa), length(sb)))] != sb[seq_len(min(length(sa), length(sb)))])[1]))
}))
w("\n逐文件比较（去掉时间行后）：", sum(res$identical), " / ", nrow(res), " 个文件完全一致")
if (any(!res$identical)) w(table_text(res[identical == FALSE]))
w("\n结论：", if (all(res$identical) && length(setdiff(fa, fb)) == 0 && length(setdiff(fb, fa)) == 0) "两次重跑的全部数值结果逐项一致（PASS）" else "存在差异（FAIL），需查明原因")
fwrite(res, file.path(OUT_DIR, "tables", "R14_rerun_compare.csv"))
rep_$close()
