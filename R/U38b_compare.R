# ============================================================
# U38b：比较复跑克隆与原项目中同一输出目录的文件（只算 MD5；文本文件不同时，再看去掉「生成时间」一类元数据行之后是否相同；数值不同的只报告不同的数字的个数与最大差，不显示行）
#   用法：Rscript --vanilla R/U38b_compare.R <原项目> <克隆> <输出目录> <任务名> <tag> <用时（分钟）> <汇总表 tsv>
#   输出目录为 output_safe 时，只比较克隆中这次运行新写出的文件（修改时间晚于克隆）；derived_local 下的目录比较全部文件（不进子目录）
# ============================================================
a <- commandArgs(TRUE); src <- a[1]; dest <- a[2]; d <- a[3]; name <- a[4]; tag <- a[5]; mins <- a[6]; tsv <- a[7]
pd <- file.path(dest, d); ps <- file.path(src, d)
fr <- list.files(pd, all.files = TRUE, no.. = TRUE); fr <- fr[!dir.exists(file.path(pd, fr))]
if (d == "output_safe") { t0 <- file.info(file.path(dest, ".git"))$mtime; fr <- fr[file.info(file.path(pd, fr))$mtime > t0] }
fr <- fr[!startsWith(fr, ".done_")]
META <- "^(生成时间|Generated|生成：|Run at|Time:|运行时间|# .*生成时间)|[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}"
cls <- vapply(fr, function(f) { s <- file.path(ps, f); r <- file.path(pd, f)
  if (!file.exists(s)) return("missing_in_source")
  if (unname(tools::md5sum(s)) == unname(tools::md5sum(r))) return("same")
  if (!startsWith(d, "derived_local") && grepl("[.](md|txt|csv|tsv)$", f)) { x <- readLines(s, warn = FALSE); y <- readLines(r, warn = FALSE)   # derived_local 只比哈希
    if (length(x) == length(y) && identical(x[!grepl(META, x)], y[!grepl(META, y)])) return("meta_only") }
  "different" }, "")
nd <- vapply(fr[cls == "different" & !startsWith(d, "derived_local") & grepl("[.](md|txt|csv|tsv)$", fr)], function(f) { x <- readLines(file.path(ps, f), warn = FALSE); y <- readLines(file.path(pd, f), warn = FALSE)
  nx <- as.numeric(unlist(regmatches(x, gregexpr("-?[0-9]+[.]?[0-9]*", x)))); ny <- as.numeric(unlist(regmatches(y, gregexpr("-?[0-9]+[.]?[0-9]*", y))))
  if (length(nx) != length(ny)) return(sprintf("数字个数不同（%d 对 %d）", length(nx), length(ny))); k <- which(abs(nx - ny) > 0)
  if (!length(k)) "数字相同（其他文字不同）" else sprintf("%d 个数字不同，最大差 %.3g", length(k), max(abs(nx[k] - ny[k]))) }, "")
st <- if (!length(fr)) "未产生输出文件" else if (all(cls %in% c("same", "meta_only"))) "PASS" else "有不同"
cat(sprintf("%s\t%s\t%s\t%d\t%d\t%d\t%d\t%d\t%s\t%s\n", name, tag, d, length(fr), sum(cls == "same"), sum(cls == "meta_only"), sum(cls == "different"), sum(cls == "missing_in_source"), mins,
            paste0(st, if (length(nd)) paste0("；", paste(sprintf("%s：%s", names(nd), nd), collapse = "；")) else "")), file = tsv, append = TRUE)
cat(sprintf("%s：文件 %d，相同 %d，只差元数据 %d，不同 %d，原项目中没有 %d → %s\n", name, length(fr), sum(cls == "same"), sum(cls == "meta_only"), sum(cls == "different"), sum(cls == "missing_in_source"), st))
