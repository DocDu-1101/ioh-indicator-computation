# ============================================================
# U39：比较复跑克隆与原项目中指定的输出文件（只算 MD5；文本文件不同时，再看去掉「生成时间」一类元数据行之后是否相同；
#   derived_local 只比哈希；模块 A 的内部结果（derived_local/U6_internal/*.rds）哈希不同时，再看去掉重试记录（retry、retry_errors）之后 identical() 是否为 TRUE，
#   只输出 TRUE / FALSE，不显示任何数值；数值不同的文本文件只报告不同的数字的个数与最大差，不显示行）
#   R0 的输出另与 R0_output_manifest.md 中记录的 MD5 核对，确认比较用的原项目文件就是 R0 的原始输出
#   用法：Rscript --vanilla R/U39_compare.R <原项目> <克隆> <任务名> <tag> <用时（分钟）> <汇总表 tsv> <路径 1> [<路径 2> …]（路径相对项目根目录；文件夹则比较其中全部文件）
# ============================================================
a <- commandArgs(TRUE); src <- a[1]; dest <- a[2]; name <- a[3]; tag <- a[4]; mins <- a[5]; tsv <- a[6]; P <- a[-(1:6)]
T0 <- file.info(file.path(dest, "_logs", "run_start"))$mtime; stopifnot(!is.na(T0))   # 运行开始的标记（R/U39_repro.sh 写）
# 文件夹：只取这次运行写出的文件（克隆中该 tag 已提交的旧文件不算）；明确列出的文件：必须是这次运行写出的
# 两边都没有的路径（例如该任务不写的 vitaldb_local 子目录）跳过
fr <- unlist(lapply(P, function(p) if (!file.exists(file.path(dest, p)) && !file.exists(file.path(src, p))) character() else if (dir.exists(file.path(dest, p))) { g <- list.files(file.path(dest, p), recursive = TRUE, all.files = TRUE); file.path(p, g[file.info(file.path(dest, p, g))$mtime >= T0]) } else p))
fr <- fr[!grepl("(^|/)([.]done_|_std(out|err)[^/]*[.]log$|run_log[.]txt$)|[.]done$", fr)]   # 运行日志与完成标记（只含时间）不比较
META <- "^(生成时间|Generated|生成：|Run at|Time:|运行时间|# .*生成时间)|[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}"
note <- character()
cls <- vapply(fr, function(f) { s <- file.path(src, f); r <- file.path(dest, f)
  if (!file.exists(r)) return("missing_in_clone")
  if (file.info(r)$mtime < T0) { note <<- c(note, sprintf("%s：不是这次运行写出的（该 tag 中已提交的文件）", basename(f))); return("missing_in_clone") }
  if (!file.exists(s)) return("missing_in_source")
  if (unname(tools::md5sum(s)) == unname(tools::md5sum(r))) return("same")
  if (!startsWith(f, "derived_local") && grepl("[.](md|txt|csv|tsv)$", f)) { x <- readLines(s, warn = FALSE); y <- readLines(r, warn = FALSE)
    if (length(x) == length(y) && identical(x[!grepl(META, x)], y[!grepl(META, y)])) return("meta_only") }
  if (grepl("^derived_local/U6_internal/.*[.]rds$", f)) { x <- readRDS(s); y <- readRDS(r); x$retry <- x$retry_errors <- y$retry <- y$retry_errors <- NULL
    if (isTRUE(identical(x, y))) { note <<- c(note, sprintf("%s：去掉重试记录后 identical() = TRUE", basename(f))); return("meta_only") } }
  "different" }, "")
nd <- vapply(fr[cls == "different" & !startsWith(fr, "derived_local") & grepl("[.](md|txt|csv|tsv)$", fr)], function(f) { x <- readLines(file.path(src, f), warn = FALSE); y <- readLines(file.path(dest, f), warn = FALSE)
  x <- x[!grepl(META, x)]; y <- y[!grepl(META, y)]
  nx <- as.numeric(unlist(regmatches(x, gregexpr("-?[0-9]+[.]?[0-9]*", x)))); ny <- as.numeric(unlist(regmatches(y, gregexpr("-?[0-9]+[.]?[0-9]*", y))))
  if (length(nx) != length(ny)) return(sprintf("数字个数不同（%d 对 %d）", length(nx), length(ny))); k <- which(abs(nx - ny) > 0)
  if (!length(k)) "数字相同（其他文字不同）" else sprintf("%d 个数字不同，最大差 %.3g", length(k), max(abs(nx[k] - ny[k]))) }, "")
# R0 的输出：原项目中的文件是否就是 R0_output_manifest.md 记录的那一份
mf <- file.path(src, "R0_output_manifest.md")
if (file.exists(mf)) { m <- grep("^\\| output_safe/", readLines(mf, encoding = "UTF-8", warn = FALSE), value = TRUE)
  mp <- trimws(sapply(strsplit(m, "\\|"), `[`, 2)); mh <- trimws(sapply(strsplit(m, "\\|"), `[`, 4))
  for (f in intersect(fr, mp)) note <- c(note, sprintf("%s：原项目文件与 R0_output_manifest 的 MD5 %s", basename(f), if (unname(tools::md5sum(file.path(src, f))) == mh[match(f, mp)]) "相同" else "不同")) }
st <- if (!length(fr)) "未产生输出文件" else if (all(cls %in% c("same", "meta_only"))) "PASS" else "有不同"
cat(sprintf("%s\t%s\t%s\t%d\t%d\t%d\t%d\t%d\t%s\t%s\n", name, tag, paste(P, collapse = " + "), length(fr), sum(cls == "same"), sum(cls == "meta_only"), sum(cls == "different"), sum(cls %in% c("missing_in_source", "missing_in_clone")), mins,
            paste0(st, if (length(nd)) paste0("；", paste(sprintf("%s：%s", basename(names(nd)), nd), collapse = "；")) else "", if (length(note)) paste0("；", paste(note, collapse = "；")) else "")), file = tsv, append = TRUE)
cat(sprintf("%s：文件 %d，相同 %d，只差元数据 %d，不同 %d，缺少 %d → %s\n", name, length(fr), sum(cls == "same"), sum(cls == "meta_only"), sum(cls == "different"), sum(cls %in% c("missing_in_source", "missing_in_clone")), st))
