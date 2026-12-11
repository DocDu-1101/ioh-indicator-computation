# ============================================================
# U58 A（补扫）：2026-10-24 20:40（U31 第二部分 = 在线档案 A9 第 1 节的扫描截止）之后的会话记录，与 10-24 之后交给云端工具的文件，按 A9 的方法扫描标识符 → output_safe/U58_id_rescan.md
#   方法：读入 R/U31_ai_audit.R（不改）中「1. 标识符」一段的代码运行（标识符取值：MOVER patient_information 的 LOG_ID 与 MRN，小写，长度 ≥6，只在内存中；不用 EPIC_MRN_PAT_ID.csv；
#     完整词匹配；按字节读，先把反斜杠转义换成空格；docx 解压后扫 XML，PDF 取文字，rds 解压后按字节扫；图片不能扫描，单独计数）
#   对象（修改时间晚于截止的文件）：1 会话记录（jsonl，本项目文件夹，以及其他文件夹中提到本项目路径的）；1b 会话文件夹中的其他文本文件；2 manuscript/v4_input/；3 output_safe/；
#     4 manuscript/for_review/（外审包 zip 逐个条目解压扫描，另加其中的 docx、说明与 MD5 文件）；5 manuscript/ 下其余的 md 与 docx（正文、补充材料、在线档案及其生成目录；内容相同的文件只扫一次）
#   输出：每类对象的文件数、扫描的字节数、命中数；有命中时只写文件名、行号与命中类型（LOG_ID / MRN），不写取值
#   运行：Rscript R/U58_id_rescan.R（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
u <- readLines("R/U31_ai_audit.R", encoding = "UTF-8", warn = FALSE)
a <- which(u == 'source("config.R")'); b <- grep("^proj_root <- ", u); m <- grep("^mentions <- function", u)
stopifnot(length(a) == 1, length(b) == 1, length(m) == 1, a < b, !any(grepl("EPIC_MRN_PAT_ID", u[a:b])))
eval(parse(text = c(u[a:b], u[m:(m + 1)]), encoding = "UTF-8"))                    # 得到 IDS、hits_raw、count_text、count_file、TXT_EXT、IMG_EXT、proj_root、proj_sessions、mentions
ID2 <- local({ d <- fread(find_file("patient_information"), select = c("LOG_ID", "MRN"), colClasses = "character", showProgress = FALSE)
  f <- function(v) { v <- unique(tolower(v)); v <- v[!is.na(v) & nzchar(v)]; v[nchar(v) >= 6] }; list(LOG_ID = f(d$LOG_ID), MRN = f(d$MRN)) })   # 只为命中时区分类型
stopifnot(setequal(IDS, c(ID2$LOG_ID, ID2$MRN)))
CUT <- as.POSIXct("2026-10-24 20:40:00"); after <- function(f) f[file.info(f)$mtime > CUT]
txt <- function(f) f[tolower(tools::file_ext(f)) %in% TXT_EXT]; img <- function(f) sum(tolower(tools::file_ext(f)) %in% IMG_EXT); oth <- function(f) sum(!(tolower(tools::file_ext(f)) %in% c(TXT_EXT, IMG_EXT, "zip")))
# 命中时找行号与类型（不保留、不输出任何取值）
line_hits <- function(f) { ext <- tolower(tools::file_ext(f)); parts <- if (ext %in% c("docx", "xlsx", "pptx")) { td <- tempfile("ox_"); dir.create(td); utils::unzip(f, exdir = td); list.files(td, "[.]xml$", recursive = TRUE, full.names = TRUE) } else f
  out <- character(); for (p in parts) { x <- readLines(p, warn = FALSE, encoding = "UTF-8"); x <- gsub("\\\\(u[0-9a-fA-F]{4}|.)", " ", x, perl = TRUE)
    for (i in seq_along(x)) { tk <- unlist(regmatches(tolower(x[i]), gregexpr("[a-z0-9]+", tolower(x[i])))); t <- c(if (any(tk %in% ID2$LOG_ID)) "LOG_ID", if (any(tk %in% ID2$MRN)) "MRN")
      if (length(t)) out <- c(out, sprintf("%s%s 第 %d 行（%s）", if (length(parts) > 1) paste0(basename(p), "：") else "", "", i, paste(t, collapse = "、"))) } }
  out }
scan_files <- function(files, label, rel, dedupe = FALSE) {
  if (!length(files)) return(list(row = data.frame(set = label, files = 0, bytes = 0, hits = 0, distinct = 0), hit = character()))
  md <- if (dedupe) unname(tools::md5sum(files)) else seq_along(files); keep <- !duplicated(md)
  r <- vapply(files[keep], count_file, c(hits = 0, lines = 0)); hk <- r["hits", ]; H <- hk[match(md, md[keep])]
  hit <- unlist(lapply(which(H > 0), function(i) sprintf("- `%s`：%s", rel(files[i]), paste(line_hits(files[i]), collapse = "；"))))
  list(row = data.frame(set = label, files = length(files), bytes = sum(file.info(files)$size), hits = sum(H), distinct = sum(keep)), hit = hit) }
rel_ses <- function(f) sub(paste0("^", normalizePath(proj_root, winslash = "/"), "/?"), "<.claude/projects>/", normalizePath(f, winslash = "/"))
# 1 会话记录
ALLSES <- list.files(proj_sessions, recursive = TRUE, full.names = TRUE)
SES_P <- ALLSES[tolower(tools::file_ext(ALLSES)) == "jsonl"]
OTHJ <- setdiff(list.files(proj_root, "[.]jsonl$", recursive = TRUE, full.names = TRUE), list.files(proj_sessions, "[.]jsonl$", recursive = TRUE, full.names = TRUE))
OTHJ <- after(OTHJ); OTHJ_m <- if (length(OTHJ)) OTHJ[vapply(OTHJ, mentions, TRUE)] else character()
SES <- after(c(SES_P, OTHJ_m)); SES_OTHER <- after(setdiff(txt(ALLSES), SES_P)); SES_OTHER_ALL <- after(setdiff(ALLSES, SES_P))
R1 <- scan_files(SES, "1 会话记录（jsonl）", rel_ses); R1b <- scan_files(SES_OTHER, "1b 会话文件夹中的其他文本文件", rel_ses)
# 2–3
V4 <- after(list.files(file.path("manuscript", "v4_input"), recursive = TRUE, full.names = TRUE)); R2 <- scan_files(txt(V4), "2 manuscript/v4_input/", identity)
OS <- after(list.files("output_safe", recursive = TRUE, full.names = TRUE)); R3 <- scan_files(txt(OS), "3 output_safe/", identity)
# 4 外审包：zip 逐个条目
FRa <- after(list.files(file.path("manuscript", "for_review"), recursive = TRUE, full.names = TRUE)); ZIP <- FRa[grepl("^review_pack_.*[.]zip$", basename(FRa))]
ZE <- character(); ZTD <- tempfile("zip_"); dir.create(ZTD)
for (z in ZIP) { d <- file.path(ZTD, sub("[.]zip$", "", basename(z))); dir.create(d); utils::unzip(z, exdir = d); ZE <- c(ZE, list.files(d, recursive = TRUE, full.names = TRUE)) }
relz <- function(f) sub(paste0("^", normalizePath(ZTD, winslash = "/"), "/"), "zip:", normalizePath(f, winslash = "/"))
R4z <- scan_files(txt(ZE), "4 外审包 zip 内的条目", relz); R4 <- scan_files(txt(setdiff(FRa, ZIP)), "4 manuscript/for_review/ 中 zip 以外的文件", identity)
# 5 manuscript/ 下其余的 md 与 docx
MSa <- after(list.files("manuscript", recursive = TRUE, full.names = TRUE)); MSa <- MSa[!grepl("^manuscript/(v4_input|for_review)/", MSa) & tolower(tools::file_ext(MSa)) %in% c("md", "docx")]
R5 <- scan_files(MSa, "5 manuscript/ 下其余的 md 与 docx（内容相同的只扫一次）", identity, dedupe = TRUE)
RR <- list(R1, R1b, R2, R3, R4z, R4, R5); TAB <- do.call(rbind, lapply(RR, `[[`, "row")); HIT <- unlist(lapply(RR, `[[`, "hit"))
nimg <- c(img(SES_OTHER_ALL), img(V4), img(OS), img(ZE) + img(setdiff(FRa, ZIP)), 0); noth <- c(oth(SES_OTHER_ALL), oth(V4), oth(OS), oth(ZE) + oth(setdiff(FRa, ZIP)), 0)
L <- c("# U58 A：10-24 之后的标识符补扫（R/U58_id_rescan.R 自动生成；只输出计数，不输出任何取值）", "",
  sprintf("生成：%s。截止 2026-10-24 20:40 之后修改的文件。标识符取值 %s 个（LOG_ID %s、MRN %s；长度 ≥6；只在内存中）。", format(Sys.time(), "%Y-%m-%d %H:%M"), format(length(IDS), big.mark = ","), format(length(ID2$LOG_ID), big.mark = ","), format(length(ID2$MRN), big.mark = ",")), "",
  "| 对象 | 文件数 | 实际扫描的文件数 | 字节数 | 命中数 |", "|---|---|---|---|---|",
  sprintf("| %s | %d | %d | %s | %d |", TAB$set, TAB$files, TAB$distinct, format(TAB$bytes, big.mark = ","), TAB$hits), "",
  sprintf("- 外审包 zip：%d 个（%s）", length(ZIP), paste(sprintf("`%s`", basename(ZIP)), collapse = "、")),
  sprintf("- 会话记录 jsonl：%d 个（本项目文件夹 %d 个，其他文件夹中提到本项目路径的 %d 个）；修改时间 %s 至 %s", length(SES), length(intersect(SES, SES_P)), length(intersect(SES, OTHJ_m)), format(min(file.info(SES)$mtime), "%Y-%m-%d %H:%M"), format(max(file.info(SES)$mtime), "%Y-%m-%d %H:%M")),
  sprintf("- 不能扫描的图片：会话文件夹 %d、v4_input %d、output_safe %d、外审包 %d 个；其他不扫描的格式：会话文件夹 %d、v4_input %d、output_safe %d、外审包 %d 个", nimg[1], nimg[2], nimg[3], nimg[4], noth[1], noth[2], noth[3], noth[4]), "",
  if (length(HIT)) c("**有命中（只写文件、行号与类型）：**", "", HIT) else "**所有对象都没有命中。**")
writeLines(L, file.path("output_safe", "U58_id_rescan.md"), useBytes = TRUE); unlink(ZTD, recursive = TRUE)
cat(sprintf("U58 rescan: %s; total hits %d\n", paste(sprintf("%s=%d", substr(TAB$set, 1, 2), TAB$hits), collapse = " "), sum(TAB$hits)))
