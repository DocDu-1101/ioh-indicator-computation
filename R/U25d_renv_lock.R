# ============================================================
# U25d 第 1 项（Claude 对 U25c 待决定 5 的决定）：生成补全的新 lock 文件 renv_v4.lock（原 renv.lock 不改，包库不改，只写 lock 文件）
#   renv::snapshot(lockfile = "renv_v4.lock", prompt = FALSE)：按指令用默认类型（项目设置 snapshot.type = implicit，扫描代码中用到的包；.renvignore 排除的目录不扫描）
#   （第一次试用 type = "all" 时多收了 R 自带的 4 个推荐包，与指令的命令不一致，已删去重做）
#   核对：renv.lock 的 MD5 不变；包库中每个包的 DESCRIPTION 的 MD5 不变；新 lock 含 askpass、formula.tools、logistf、operator.tools、pdftools、png、qpdf、sys；
#        原 lock 的 130 个包都在新 lock 中且版本相同；R 版本相同 → output_safe/U25d_renv_lock_check.md
#   运行：Rscript R/U25d_renv_lock.R（进程中设 RENV_CONFIG_SYNCHRONIZED_CHECK=FALSE）
# ============================================================
LIB <- .libPaths()[1]; stopifnot(grepl("renv/library", LIB, fixed = TRUE))
desc_md5 <- function() { p <- list.files(LIB, full.names = TRUE); p <- p[file.exists(file.path(p, "DESCRIPTION"))]; setNames(unname(tools::md5sum(file.path(p, "DESCRIPTION"))), basename(p)) }
lock_md5_0 <- unname(tools::md5sum("renv.lock")); d0 <- desc_md5()
if (file.exists("renv_v4.lock")) stop("renv_v4.lock 已存在，不覆盖")
renv::snapshot(lockfile = "renv_v4.lock", prompt = FALSE)
lock_md5_1 <- unname(tools::md5sum("renv.lock")); d1 <- desc_md5()
rd <- function(f) jsonlite::fromJSON(f, simplifyVector = FALSE)
L0 <- rd("renv.lock"); L1 <- rd("renv_v4.lock")
ver <- function(L) vapply(L$Packages, function(p) p$Version, "")
v0 <- ver(L0); v1 <- ver(L1); NEW8 <- c("askpass", "formula.tools", "logistf", "operator.tools", "pdftools", "png", "qpdf", "sys")
same <- names(v0)[names(v0) %in% names(v1) & v0 == v1[names(v0)]]; diffv <- names(v0)[names(v0) %in% names(v1) & v0 != v1[names(v0)]]; gone <- setdiff(names(v0), names(v1)); added <- setdiff(names(v1), names(v0))
extra <- setdiff(added, NEW8); prio <- vapply(extra, function(p) { d <- tryCatch(packageDescription(p), error = function(e) NULL); if (is.null(d)) "?" else if (is.null(d$Priority)) "contributed" else d$Priority }, "")
ok <- lock_md5_0 == lock_md5_1 && identical(d0, d1) && all(NEW8 %in% names(v1)) && length(same) == length(v0) && identical(L0$R$Version, L1$R$Version)   # 另有新增的包只列出（代码所用包的递归依赖），不作为失败
L <- c("# U25d：新 lock 文件 renv_v4.lock 的核对", "", sprintf("生成时间：%s。脚本 `R/U25d_renv_lock.R`；`renv::snapshot(lockfile = \"renv_v4.lock\", prompt = FALSE)`（默认类型，即项目设置 implicit）。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  sprintf("- 原 renv.lock 的 MD5：生成前 `%s`，生成后 `%s`（%s）", lock_md5_0, lock_md5_1, if (lock_md5_0 == lock_md5_1) "不变" else "**改变**"),
  sprintf("- 包库（`%s`）中 %d 个包的 DESCRIPTION 的 MD5：%s", sub("^.*/(renv/library/.*)$", "\\1", LIB), length(d0), if (identical(d0, d1)) "生成前后全部相同（包库没有改动）" else "**有变化**"),
  sprintf("- R 版本：原 lock %s，新 lock %s", L0$R$Version, L1$R$Version),
  sprintf("- 原 lock 的包 %d 个；新 lock 的包 %d 个；原 lock 的包在新 lock 中版本相同 %d 个、版本不同 %d 个%s、缺少 %d 个%s", length(v0), length(v1), length(same), length(diffv),
          if (length(diffv)) paste0("（", paste(diffv, collapse = "、"), "）") else "", length(gone), if (length(gone)) paste0("（", paste(gone, collapse = "、"), "）") else ""),
  sprintf("- 新 lock 新增的包 %d 个：%s", length(added), paste(sprintf("%s %s", added, v1[added]), collapse = "、")),
  sprintf("- 要求的 8 个包（%s）都在新 lock 中：%s", paste(NEW8, collapse = "、"), if (all(NEW8 %in% names(v1))) "是" else "**否**"),
  sprintf("- 8 个包以外的新增：%s（代码所用包的递归依赖，来自 R 的系统库；不在原 lock 中，也不在项目包库的 138 个包中）", if (length(extra)) paste(sprintf("%s %s（%s）", extra, v1[extra], prio), collapse = "、") else "无"), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "", "被核对文件：", sprintf("MD5 %s %s", unname(tools::md5sum(c("renv.lock", "renv_v4.lock"))), c("renv.lock", "renv_v4.lock")))
writeLines(L, file.path("output_safe", "U25d_renv_lock_check.md"), useBytes = TRUE)
cat(sprintf("lock unchanged %s; library unchanged %s; packages old %d new %d; same %d; added %s\n", lock_md5_0 == lock_md5_1, identical(d0, d1), length(v0), length(v1), length(same), paste(added, collapse = ",")))
