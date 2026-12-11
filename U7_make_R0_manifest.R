# ============================================================
# 升级阶段：建立 R0 输出文件的基线清单（UPGRADE_RULES 第 4 条：R0 的全部数值结果在升级后保持不变）
# output_safe/ 与 manuscript/ 的文件不进 git，因此用「修改时间 + 内容哈希」固定 R0 基线：
#   1. 列出 R0 的全部输出文件（output_safe/ 与 manuscript/ 中不以 U 开头的文件；不含每次验证都会重写的 R14_verify.txt）
#   2. 每个文件的修改时间必须不晚于 R0 tag（v2-post-review-r1）的提交时间；
#      晚于 tag 的，必须与 R14_run_A 或 R14_run_B 中保存的同名副本逐字节相同，否则停止
#   3. 写出 R0_output_manifest.md（路径、字节数、MD5），提交 git；99_verify.R 的 V13a 每次运行时核对
# 只运行一次（清单已存在时停止，避免覆盖基线）。
# ============================================================
source("config.R")
out <- "R0_output_manifest.md"
if (file.exists(out)) stop(out, " 已存在：基线只建立一次。")
tag_time <- as.POSIXct(as.numeric(system2("git", c("log", "-1", "--format=%ct", "v2-post-review-r1"), stdout = TRUE)), origin = "1970-01-01")
f <- c(list.files("output_safe", recursive = TRUE, full.names = TRUE, all.files = FALSE),
       list.files("manuscript", recursive = TRUE, full.names = TRUE, all.files = FALSE))
f <- f[!grepl("^U", basename(f)) & !grepl("/U6_dryrun_|/~\\$", f) & basename(f) != "R14_verify.txt"]
info <- data.table(path = f, bytes = file.size(f), md5 = unname(tools::md5sum(f)), mtime = file.mtime(f))
late <- info[mtime > tag_time]
for (i in seq_len(nrow(late))) {
  arch <- file.path("output_safe", c("R14_run_A", "R14_run_B"), basename(late$path[i]))
  arch <- arch[file.exists(arch)]
  same <- length(arch) && any(unname(tools::md5sum(arch)) == late$md5[i])
  if (!same) stop("R0 文件在 tag 之后被修改且与存档不同：", late$path[i])
}
md <- c("# R0 输出文件基线清单", "",
  sprintf("生成：%s（脚本 `U7_make_R0_manifest.R`）；R0 = tag `v2-post-review-r1`（提交时间 %s）。", format(Sys.time(), "%Y-%m-%d %H:%M"), format(tag_time, "%Y-%m-%d %H:%M")),
  sprintf("共 %d 个文件。建立时核对：修改时间都不晚于 tag，或（%d 个）与 R14_run_A / R14_run_B 中的存档副本逐字节相同：%s。",
          nrow(info), nrow(late), if (nrow(late)) paste(late$path, collapse = "、") else "无"),
  "`99_verify.R` 的 V13a 每次运行时重新计算 MD5 并与本表比对。本表只含文件名、大小与哈希，不含任何数据内容。", "",
  "| 文件 | 字节 | MD5 |", "| --- | --- | --- |", sprintf("| %s | %d | %s |", info$path, info$bytes, info$md5))
writeLines(md, out)
cat("写出", out, "：", nrow(info), "个文件；tag 之后修改但与存档相同：", nrow(late), "\n")
