# ============================================================
# T8a（v2.1）：VitalDB 补下载清单——全部有 Solar8000/ART_MBP 通道的病例，其 ART_MBP 与 NIBP_MBP 数值通道中本地还没有的
# 只读通道列表（trks_raw），不涉及临床或结局字段。下载由 U9b_T8a_vitaldb_download.sh 完成（curl，每个最多 5 次，间隔 5/10/20/40/80 秒）
# 输出：vitaldb_local/U9b_dl_todo.csv（tid, caseid, tname；先 ART 后 NIBP）
# ============================================================
source("config.R")
TR <- c(art = "Solar8000/ART_MBP", nibp = "Solar8000/NIBP_MBP")
TRK_DIR <- file.path("vitaldb_local", "trk")
trk <- suppressWarnings(fread(text = readLines(gzfile(file.path(VITALDB_DIR, "trks_raw")), warn = FALSE)))[tname %in% TR]
art_cases <- unique(trk[tname == TR["art"]]$caseid)
dl <- trk[caseid %in% art_cases, .(tid, caseid, tname)]
dl[, have := file.exists(file.path(TRK_DIR, paste0(tid, ".raw")))]
todo <- dl[have == FALSE][order(tname != TR["art"], caseid)]
fwrite(todo[, .(tid, caseid, tname)], file.path("vitaldb_local", "U9b_dl_todo.csv"))
cat(sprintf("有 ART_MBP 的病例 %d；需要的通道 %d（ART %d、NIBP %d）；本地已有 %d；待下载 %d（ART %d、NIBP %d）\n",
            length(art_cases), nrow(dl), sum(dl$tname == TR["art"]), sum(dl$tname == TR["nibp"]), sum(dl$have), nrow(todo),
            sum(todo$tname == TR["art"]), sum(todo$tname == TR["nibp"])))
