# 阶段 14：从 REVISION_LOG.md 的总表生成 output_safe/R_final_status.md（7 列：原问题、核查证据、是否成立、实际修改、是否重跑、结果变化、剩余局限）
# 编号与状态并入「原问题」一列
x <- readLines("REVISION_LOG.md", encoding = "UTF-8", warn = FALSE)
rows <- x[grepl("^\\| [0-9]+(\\.[0-9]+)? \\|", x)]
cells <- lapply(strsplit(rows, " \\| "), function(r) { r[1] <- sub("^\\| ", "", r[1]); r[length(r)] <- sub(" \\|$", "", r[length(r)]); r })
stopifnot(all(lengths(cells) == 9))
out <- c("# 问题处理表：当前状态（投稿前审查，阶段 14 门槛）", "",
         sprintf("生成时间：%s。来源：REVISION_LOG.md 总表（%d 项；编号按 REVISION_TASKS.md 的阶段拆分，原「问题处理表」共 25 项，此处更细）。状态只用四种：已修改并验证 / 仅修改文字 / 尚待执行 / 现有数据无法解决。",
                 format(Sys.time(), "%Y-%m-%d %H:%M"), length(cells)), "",
         "| 原问题 | 核查证据 | 是否成立 | 实际修改 | 是否重跑 | 结果变化 | 剩余局限 |", "| --- | --- | --- | --- | --- | --- | --- |",
         vapply(cells, function(r) sprintf("| **%s** %s【%s】 | %s | %s | %s | %s | %s | %s |", r[1], r[2], r[9], r[3], r[4], r[5], r[6], r[7], r[8]), character(1)), "")
st <- table(vapply(cells, `[`, character(1), 9))
out <- c(out, paste0("**状态汇总：** ", paste(sprintf("%s %d 项", names(st), as.integer(st)), collapse = "；")), "")
con <- file("output_safe/R_final_status.md", "w", encoding = "UTF-8"); writeLines(out, con); close(con)
cat("rows:", length(cells), "\n"); print(st)
