# ============================================================
# 复跑包：比较复跑文件夹与原项目中各分析第 1 次运行（run1）的输出文件 → PASS/FAIL 表（同 R/U25c_repro_check.R 的做法：运行时直接比较两边的 MD5，不另存清单）
#   比较的文件夹（相对项目根目录）：
#     v3-real-r1：derived_local/U29_real/run1；u29d-r1：derived_local/U29d/run1；u30-r1：derived_local/U30/run1；
#     u31f-r1：derived_local/U31F/run1；u32-r1：derived_local/U32/run1
#   每个文件夹只比较文件（不含子文件夹，例如运行日志 logs/）；只计算 MD5，不读取、不打印任何文件内容
#   报告只写每个分析的文件数、相同与不同的个数，以及不同或只在一边的文件名（不列出全部文件）
#   用法：Rscript --vanilla reproduce/U32_compare_hashes.R <原项目> <复跑文件夹> <输出 md>
# ============================================================
a <- commandArgs(TRUE); src <- a[1]; dest <- a[2]; outf <- a[3]
SETS <- data.frame(tag = c("v3-real-r1", "u29d-r1", "u30-r1", "u31f-r1", "u32-r1"),
                   dir = file.path("derived_local", c("U29_real/run1", "U29d/run1", "U30/run1", "U31F/run1", "U32/run1")), stringsAsFactors = FALSE)
files_in <- function(root, d) { p <- file.path(root, d); if (!dir.exists(p)) return(character()); f <- list.files(p, all.files = TRUE, no.. = TRUE); f[!dir.exists(file.path(p, f))] }
R <- do.call(rbind, lapply(seq_len(nrow(SETS)), function(i) { d <- SETS$dir[i]; fo <- files_in(src, d); fr <- files_in(dest, d); all <- sort(union(fo, fr))
  if (!length(all)) return(data.frame(tag = SETS$tag[i], file = NA_character_, st = "无参照", stringsAsFactors = FALSE))
  mo <- ifelse(all %in% fo, unname(tools::md5sum(file.path(src, d, all))), NA); mr <- ifelse(all %in% fr, unname(tools::md5sum(file.path(dest, d, all))), NA)
  st <- ifelse(is.na(mo), "只在复跑中", ifelse(is.na(mr), "FAIL（复跑中没有这个文件）", ifelse(mo == mr, "PASS", "FAIL（MD5 不同）")))
  if (!length(fo)) st <- "无参照（该分析在原项目中尚未完成）"
  data.frame(tag = SETS$tag[i], file = file.path(d, all), st = st, stringsAsFactors = FALSE) }))
S <- vapply(SETS$tag, function(t) { x <- R[R$tag == t, ]; if (all(grepl("^无参照", x$st))) return(sprintf("| %s | 0 | 0 | 0 | 无参照 |", t))
  sprintf("| %s | %d | %d | %d | %d |", t, sum(x$st != "只在复跑中"), sum(x$st == "PASS"), sum(grepl("^FAIL", x$st)), sum(x$st == "只在复跑中")) }, "")
nf <- sum(grepl("^FAIL", R$st)); np <- sum(R$st == "PASS"); bad <- R[grepl("^FAIL|只在复跑中", R$st), ]
L <- c("# 复跑结果：每个结果文件与原项目第 1 次运行逐字节相同吗", "", sprintf("原项目：`%s`；复跑文件夹：`%s`；比较时间：%s", normalizePath(src, winslash = "/"), normalizePath(dest, winslash = "/"), format(Sys.time(), "%Y-%m-%d %H:%M")), "",
       "| 分析（tag） | 原项目的结果文件 | 逐字节相同（PASS） | FAIL | 只在复跑中 |", "|---|---|---|---|---|", S, "",
       sprintf("**结论：%s**", if (nf == 0 && np > 0) sprintf("全部 PASS（%d 个结果文件与原项目逐字节相同）", np) else sprintf("有 %d 个文件 FAIL", nf)), "",
       if (nrow(bad)) c("不一致或只在一边的文件：", "", "| 分析 | 文件 | 结果 |", "|---|---|---|", sprintf("| %s | `%s` | %s |", bad$tag, bad$file, bad$st)) else "没有不一致或只在一边的文件。")
writeLines(L, outf, useBytes = TRUE)
cat(sprintf("%s：%s\n", SETS$tag, vapply(SETS$tag, function(t) { x <- R[R$tag == t, ]; sprintf("PASS %d，FAIL %d", sum(x$st == "PASS"), sum(grepl("^FAIL", x$st))) }, "")), sep = "")
cat(if (nf == 0 && np > 0) "结论：全部 PASS\n" else sprintf("结论：%d 个文件 FAIL\n", nf))
