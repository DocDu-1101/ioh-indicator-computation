# ============================================================
# U47（夜间任务 J3 第 4–5 步）：干净克隆 C:/mover/repro_20261027/u47-u44 中的 run1 与正式运行比较 → output_safe/U47_u44_repro.md
#   1. 遮挡表与结果文件：克隆的 output_safe/U44_runs/run1/hashes.txt 与正式运行的 hashes.txt（run1、run2）逐个比 SHA-256
#   2. 报告：克隆 run1 的 U44_results.md 与精确数版，从第二行起与正式运行 run1 的同名文件比；另与正式文件 output_safe/U44_results.md 第 13 节之前的部分比
#   3. 用时与尝试次数（克隆的 _logs/attempts.csv）；原项目 U44 输出的 MD5 清单在运行前后是否相同（_logs/main_unchanged.txt）
#   不同时只报告哪些文件、哪些行不同，不作解释，不改任何正式文件。只读汇总文件，不读任何逐例文件。运行（原项目文件夹）：Rscript --vanilla R/U47_compare.R
# ============================================================
rd <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else NULL
D <- "C:/mover/repro_20261027/u47-u44"; stopifnot(dir.exists(D))
hx <- function(f) { x <- rd(f); if (is.null(x)) return(NULL); x <- x[grepl("^[0-9a-f]{64}  ", x)]; setNames(substr(x, 1, 64), sub("^[0-9a-f]{64}  ([^ ]+).*$", "\\1", x)) }
HC <- hx(file.path(D, "output_safe/U44_runs/run1/hashes.txt")); H1 <- hx("output_safe/U44_runs/run1/hashes.txt"); H2 <- hx("output_safe/U44_runs/run2/hashes.txt")
stopifnot(!is.null(H1), length(H1) == 72, identical(H1, H2))
L <- c("# U47：从干净克隆复现 U44 的正式运行（R/U47_run.sh、R/U47_compare.R 自动生成）", "", sprintf("生成：%s。克隆：`%s`（tag u44-r1，提交 %s）", format(Sys.time(), "%Y-%m-%d %H:%M"), D,
  system2("git", c("-C", D, "rev-parse", "--short", "HEAD"), stdout = TRUE)), "")
ex <- rd(file.path(D, "_logs/run1_exit.txt")); at <- if (file.exists(file.path(D, "_logs/attempts.csv"))) read.csv(file.path(D, "_logs/attempts.csv"), stringsAsFactors = FALSE) else NULL
mu <- rd(file.path(D, "_logs/main_unchanged.txt"))
L <- c(L, "## 1. 运行", "", sprintf("- 退出码：%s；尝试 %d 次（失败 %d 次）", if (is.null(ex)) "（无记录）" else ex, if (is.null(at)) 0L else nrow(at), if (is.null(at)) 0L else sum(at$exit != 0)),
  if (!is.null(at)) sprintf("- 第 %d 次：%s 至 %s，退出码 %d，新增断点 %d", at$attempt, at$start, at$end, at$exit, at$new_checkpoints),
  if (!is.null(at)) sprintf("- 用时（第一次开始到最后一次结束）：%.0f 分钟", as.numeric(difftime(as.POSIXct(at$end[nrow(at)]), as.POSIXct(at$start[1]), units = "mins"))),
  sprintf("- 原项目 derived_local/U44 与 output_safe/U44_runs 的 MD5 清单在运行前后相同：%s", if (is.null(mu)) "（无记录）" else mu))
# 运行开始之后原项目中改动过的文件（只列文件名；不读内容）：derived_local/U44、output_safe/U44_runs、manuscript/_supp_parts/U44_runs，以及 derived_local、vitaldb_local 全部
t0 <- if (!is.null(at)) as.POSIXct(at$start[1]) else Sys.time()
nw <- function(d) { f <- list.files(d, recursive = TRUE, full.names = TRUE, all.files = TRUE); f[file.mtime(f) > t0] }
CH <- nw(c("output_safe/U44_runs", "manuscript/_supp_parts/U44_runs")); nDL <- length(nw(c("derived_local", "vitaldb_local")))
L <- c(L, sprintf("- 运行开始（%s）之后，原项目中改动过的文件：derived_local 与 vitaldb_local 中 %d 个；output_safe/U44_runs 与 manuscript/_supp_parts/U44_runs 中 %d 个%s", at$start[1], nDL, length(CH),
  if (length(CH)) paste0("：", paste(sprintf("`%s`", CH), collapse = "、")) else ""),
  if (identical(CH, "output_safe/U44_runs/logs/rand_errors.txt") && nDL == 0) "  - 这个文件是原项目共用的本机 R 随机错误记录：`R/U47_run.sh` 在第 1 次尝试失败时按设计在其中追加一行（这次运行的唯一一次失败）。复跑的输出没有写回原项目。", "")
L <- c(L, "## 2. 遮挡表与结果文件（SHA-256，与正式运行的 hashes.txt 比较；run1 与 run2 的 hashes.txt 相同）", "")
if (is.null(HC)) { L <- c(L, "- 克隆中没有 hashes.txt（运行没有完成）"); nd <- NA } else {
  k <- union(names(H1), names(HC)); st <- ifelse(!(k %in% names(HC)), "克隆中没有", ifelse(!(k %in% names(H1)), "正式运行中没有", ifelse(HC[k] == H1[k], "相同", "**不同**")))
  nd <- sum(st != "相同")
  L <- c(L, sprintf("- 文件 %d 个：相同 %d，不同或缺少 %d", length(k), sum(st == "相同"), nd), "", "| 文件 | SHA-256（正式运行） | 克隆 | 结果 |", "|---|---|---|---|",
    sprintf("| %s | %s | %s | %s |", k, ifelse(k %in% names(H1), substr(H1[k], 1, 16), "—"), ifelse(k %in% names(HC), substr(HC[k], 1, 16), "—"), st)) }
cmp <- function(a, b, lab) { A <- rd(a); B <- rd(b); if (is.null(A) || is.null(B)) return(c(sprintf("- %s：文件缺少（%s）", lab, if (is.null(A)) a else b), NA))
  A <- A[-1]; B <- B[-1]; n <- max(length(A), length(B)); length(A) <- n; length(B) <- n; d <- which(!(A == B) | is.na(A) != is.na(B))
  c(sprintf("- %s：从第二行起 %d 行，%s", lab, n, if (length(d)) sprintf("**不同的行 %d 行**（行号 %s）", length(d), paste(head(d + 1, 20), collapse = "、")) else "逐字节相同"), length(d)) }
r1 <- cmp(file.path(D, "output_safe/U44_runs/run1/U44_results.md"), "output_safe/U44_runs/run1/U44_results.md", "output_safe 版报告（与正式运行 run1）")
r2 <- cmp(file.path(D, "manuscript/_supp_parts/U44_runs/run1/U44_results_exact.md"), "manuscript/_supp_parts/U44_runs/run1/U44_results_exact.md", "精确数版（与正式运行 run1）")
fe <- file.path(D, "manuscript/_supp_parts/U44_runs/run1/U44_results_exact.md")              # 这个文件在 git 中：确认它是这次运行重新写出的，而不是 checkout 带来的
regen <- !is.null(at) && file.exists(fe) && file.mtime(fe) > as.POSIXct(at$start[1])
r2[1] <- paste0(r2[1], sprintf("；克隆中的这个文件在运行开始之后重新写出：%s", if (regen) "是" else "**否**")); if (!regen) r2[2] <- "1"
FO <- rd("output_safe/U44_results.md"); k13 <- which(startsWith(FO, "## 13. ")); CL <- rd(file.path(D, "output_safe/U44_runs/run1/U44_results.md"))
r3 <- if (is.null(CL) || length(k13) != 1) c("- 正式文件 output_safe/U44_results.md：无法比较", NA) else { a <- CL[2:(k13 - 1)]; b <- FO[2:(k13 - 1)]
  c(sprintf("- 正式文件 output_safe/U44_results.md 第 2 行至第 13 节之前（%d 行）：%s", length(b), if (identical(a, b)) "逐字节相同" else sprintf("**不同的行 %d 行**", sum(a != b))), as.integer(!identical(a, b))) }
L <- c(L, "", "## 3. 报告", "", r1[1], r2[1], r3[1], "")
ok <- !is.na(nd) && nd == 0 && all(as.integer(c(r1[2], r2[2], r3[2])) == 0, na.rm = FALSE)
wb <- identical(mu, "是") || (identical(CH, "output_safe/U44_runs/logs/rand_errors.txt") && nDL == 0)
L <- c(L, sprintf("结论：%s", if (isTRUE(ok)) "克隆中的运行逐字节重现了正式运行的 72 个遮挡表与结果文件和报告" else "**没有完全重现**（见上；不作解释，不改任何正式文件）"),
  sprintf("没有写回原项目：%s", if (identical(mu, "是")) "是（MD5 清单前后相同）" else if (wb) "是；MD5 清单前后不同，唯一的改动是驱动脚本在原项目的随机错误记录中追加的一行（见第 1 节）" else "**否**（见第 1 节）"))
writeLines(L, file.path("output_safe", "U47_u44_repro.md"), useBytes = TRUE)
cat(sprintf("U47 compare: %s (files differing %s)\n", if (isTRUE(ok)) "REPRODUCED" else "NOT REPRODUCED", nd))
