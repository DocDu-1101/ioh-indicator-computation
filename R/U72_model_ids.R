# ============================================================
# U72（v18 试组装；改动稿 S-23）：Claude Code 会话记录中出现过的型号标识与起止日期 → output_safe/U72_model_ids.md
#   对象：本项目的会话记录（jsonl：用户文件夹 .claude/projects/ 下本项目的文件夹，含子代理；以及其他文件夹中提到本项目路径 mover_gi_project 的 jsonl）
#   做法：逐行读；含 "type":"assistant" 的行按 JSON 解析，只取顶层的 type、timestamp 与 message$model；按型号计条数与最早、最晚的时间（台北时间，UTC+8）。只输出型号、条数、日期与文件数，不输出任何内容
#   运行：Rscript --vanilla R/U72_model_ids.R
# ============================================================
proj_root <- file.path(Sys.getenv("USERPROFILE"), ".claude", "projects"); proj_sessions <- file.path(proj_root, "C--mover-mover-gi-project")
mentions <- function(f) { con <- file(f, "rb"); on.exit(close(con)); tail <- raw(0)
  repeat { b <- readBin(con, "raw", 8e6); if (!length(b)) return(FALSE); b <- c(tail, b); if (length(grepRaw("mover_gi_project", b, fixed = TRUE))) return(TRUE); tail <- b[max(1, length(b) - 31):length(b)] } }
SP <- list.files(proj_sessions, "[.]jsonl$", recursive = TRUE, full.names = TRUE)
OT <- setdiff(list.files(proj_root, "[.]jsonl$", recursive = TRUE, full.names = TRUE), SP); OT <- if (length(OT)) OT[vapply(OT, mentions, TRUE)] else character()
FS <- c(SP, OT)
acc <- new.env(); add <- function(m, t) { k <- paste0("m_", m); if (is.null(acc[[k]])) acc[[k]] <- list(n = 0L, lo = t, hi = t); z <- acc[[k]]; z$n <- z$n + 1L; if (t < z$lo) z$lo <- t; if (t > z$hi) z$hi <- t; acc[[k]] <- z }
nfile <- 0L; nass <- 0L
for (f in FS) { con <- file(f, "r", encoding = "UTF-8"); hit <- FALSE
  repeat { x <- readLines(con, n = 20000L, warn = FALSE); if (!length(x)) break
    a <- x[grepl("\"type\":\"assistant\"", x, fixed = TRUE)]; if (!length(a)) next
    for (l in a) { j <- tryCatch(jsonlite::fromJSON(l, simplifyVector = FALSE), error = function(e) NULL)              # 按 JSON 解析，只取顶层的 type、timestamp 与 message$model
      if (is.null(j) || !identical(j$type, "assistant") || is.null(j$message$model)) next
      stopifnot(grepl("^20[0-9]{2}-[0-9]{2}-[0-9]{2}T[0-9:.]+Z$", j$timestamp)); add(j$message$model, j$timestamp); nass <- nass + 1L; hit <- TRUE } }
  close(con); nfile <- nfile + hit }
K <- ls(acc); tl <- function(s) format(as.POSIXct(substr(s, 1, 19), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"), tz = "Asia/Taipei", "%Y-%m-%d %H:%M")
R <- do.call(rbind, lapply(K, function(k) { z <- acc[[k]]; data.frame(model = sub("^m_", "", k), n = z$n, first = tl(z$lo), last = tl(z$hi), stringsAsFactors = FALSE) })); R <- R[order(-R$n), ]
writeLines(c("# U72：Claude Code 会话记录中的型号标识（改动稿 S-23；R/U72_model_ids.R 自动生成；只输出型号、条数与日期）", "",
  sprintf("生成：%s。会话记录 %d 个（本项目文件夹 %d 个，含子代理；其他文件夹中提到本项目路径的 %d 个），其中有 assistant 条目的 %d 个；assistant 条目共 %s 条。时间为台北时间（UTC+8）。",
    format(Sys.time(), "%Y-%m-%d %H:%M"), length(FS), length(SP), length(OT), nfile, format(nass, big.mark = ",")), "",
  "| 型号标识 | 条数 | 最早 | 最晚 |", "|---|---|---|---|", sprintf("| `%s` | %s | %s | %s |", R$model, format(R$n, big.mark = ","), R$first, R$last)), file.path("output_safe", "U72_model_ids.md"), useBytes = TRUE)
cat(sprintf("files %d; assistant entries %d; models: %s\n", length(FS), nass, paste(sprintf("%s=%d", R$model, R$n), collapse = ", ")))
