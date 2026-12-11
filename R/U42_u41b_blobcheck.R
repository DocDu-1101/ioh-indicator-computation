# ============================================================
# U42 第 5 步 J11（2026-10-31 补）：在 J10 克隆中运行 R/U41b_cluster_bootstrap.R 的包装
#   原脚本第 12 行核对 tools::md5sum("R/U35_finalize.R")，即工作区文件的 MD5。克隆按 git 的 core.autocrlf = true 检出，工作区文件为 Windows 换行（CRLF），
#   MD5 因此不同（2026-10-31 03:37 三次都在这一行停止）；git 中的内容与 tag u35-r1 相同。本包装只把这一行换成与 99_verify.R V28d 相同的核对：
#   git 中的文件内容（git cat-file blob HEAD:R/U35_finalize.R）的 MD5 等于原值，并用 git diff --quiet 确认工作区与 HEAD 相同（两个脚本都核对）；
#   其余各行照原脚本执行，不改原脚本，原脚本的其他检查（表 B、表 C 与精确数版逐字相同）照旧
#   用法（工作目录为克隆）：Rscript <主项目>/R/U42_u41b_blobcheck.R <输出文件夹>
# ============================================================
.u42_txt <- local({
  git_ok <- function(a) system2("git", a, stdout = FALSE, stderr = FALSE) == 0L
  blob_md5 <- function(p) { tf <- tempfile(); on.exit(unlink(tf)); stopifnot(system2("git", c("cat-file", "blob", paste0("HEAD:", p)), stdout = tf) == 0L); unname(tools::md5sum(tf)) }
  stopifnot(git_ok(c("diff", "--quiet", "HEAD", "--", "R/U35_finalize.R", "R/U41b_cluster_bootstrap.R")))
  stopifnot(blob_md5("R/U41b_cluster_bootstrap.R") == "867089b45aac493be4dd27201239dab1")
  L <- readLines("R/U41b_cluster_bootstrap.R", encoding = "UTF-8", warn = FALSE)
  OLD <- 'stopifnot(unname(tools::md5sum("R/U35_finalize.R")) == "4bdcc20b3bbeaead2afa5906c5eaf909")   # 与 tag u35-r1 相同'
  i <- which(L == OLD); stopifnot(length(i) == 1L, i == 12L)
  stopifnot(blob_md5("R/U35_finalize.R") == "4bdcc20b3bbeaead2afa5906c5eaf909")   # 与 tag u35-r1 相同（git 中的内容）
  L[i] <- "invisible(NULL)   # U42 包装：第 12 行的核对已改为 git 中的内容（见 R/U42_u41b_blobcheck.R）"
  cat("U42 包装：R/U35_finalize.R 与 R/U41b_cluster_bootstrap.R 在 git 中的内容与原值相同，工作区未改动\n")
  L })
eval(parse(text = .u42_txt, encoding = "UTF-8"), envir = globalenv())
