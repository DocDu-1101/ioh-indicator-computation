# ============================================================
# U72（v18 试组装；改动稿 S-22 与指令第 7 步）：标识符补扫，方法照 U58 A 节（R/U58_id_rescan.R） → output_safe/U72_id_rescan.md（s22）或 output_safe/U72_repo_scan.md（repo）
#   方法：读入 R/U31_ai_audit.R（不改）中「1. 标识符」一段的代码运行（标识符取值：MOVER patient_information 的 LOG_ID 与 MRN，小写，长度 ≥6，只在内存中；不用 EPIC_MRN_PAT_ID.csv；
#     完整词匹配；按字节读，先把反斜杠转义换成空格；docx、xlsx 解压后扫 XML，PDF 取文字，rds 解压后按字节扫；图片不能扫描，单独计数）。命中时只写文件名、行号与类型（LOG_ID / MRN），不写取值
#   s22（补扫到投稿文件为止）：U58 运行（2026-11-04 11:45）之前 5 分钟起修改的文件——1 会话记录（jsonl：本项目文件夹，以及其他文件夹中提到本项目路径的）；1b 会话文件夹中的其他文本文件；
#     2 manuscript/v4_input/；2b manuscript/v18_input/；3 output_safe/；4 manuscript/for_review/（zip 逐个条目）；5 manuscript/ 下其余可扫描的文件（md、docx、pdf、xlsx 等；内容相同的只扫一次）；
#     6 manuscript/submission/（交给作者与云端工具的各文件夹，含 v18 试组装的输出；zip 逐个条目）
#   repo：代码仓库的干净版本（项目文件夹旁的 ioh-indicator-computation）的全部文件（不论修改时间）
#   运行：Rscript R/U72_id_rescan.R s22|repo（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
MODE <- commandArgs(TRUE)[1]; stopifnot(MODE %in% c("s22", "repo"))
u <- readLines("R/U31_ai_audit.R", encoding = "UTF-8", warn = FALSE)
a <- which(u == 'source("config.R")'); b <- grep("^proj_root <- ", u); m <- grep("^mentions <- function", u)
stopifnot(length(a) == 1, length(b) == 1, length(m) == 1, a < b, !any(grepl("EPIC_MRN_PAT_ID", u[a:b])))
eval(parse(text = c(u[a:b], u[m:(m + 1)]), encoding = "UTF-8"))
ID2 <- local({ d <- fread(find_file("patient_information"), select = c("LOG_ID", "MRN"), colClasses = "character", showProgress = FALSE)
  f <- function(v) { v <- unique(tolower(v)); v <- v[!is.na(v) & nzchar(v)]; v[nchar(v) >= 6] }; list(LOG_ID = f(d$LOG_ID), MRN = f(d$MRN)) })
stopifnot(setequal(IDS, c(ID2$LOG_ID, ID2$MRN)))
txt <- function(f) f[tolower(tools::file_ext(f)) %in% TXT_EXT]; img <- function(f) sum(tolower(tools::file_ext(f)) %in% IMG_EXT); oth <- function(f) sum(!(tolower(tools::file_ext(f)) %in% c(TXT_EXT, IMG_EXT, "zip")))
line_hits <- function(f) { ext <- tolower(tools::file_ext(f)); parts <- if (ext %in% c("docx", "xlsx", "pptx")) { td <- tempfile("ox_"); dir.create(td); utils::unzip(f, exdir = td); list.files(td, "[.]xml$", recursive = TRUE, full.names = TRUE) } else f
  out <- character(); for (p in parts) { x <- if (ext == "pdf") unlist(strsplit(pdftools::pdf_text(p), "\n")) else readLines(p, warn = FALSE, encoding = "UTF-8"); x <- gsub("\\\\(u[0-9a-fA-F]{4}|.)", " ", x, perl = TRUE)
    for (i in seq_along(x)) { tk <- unlist(regmatches(tolower(x[i]), gregexpr("[a-z0-9]+", tolower(x[i])))); t <- c(if (any(tk %in% ID2$LOG_ID)) "LOG_ID", if (any(tk %in% ID2$MRN)) "MRN")
      if (length(t)) out <- c(out, sprintf("%s第 %d 行（%s）", if (length(parts) > 1) paste0(basename(p), "：") else "", i, paste(t, collapse = "、"))) } }
  out }
scan_files <- function(files, label, rel, dedupe = FALSE) {
  if (!length(files)) return(list(row = data.frame(set = label, files = 0, bytes = 0, hits = 0, distinct = 0), hit = character()))
  md <- if (dedupe) unname(tools::md5sum(files)) else seq_along(files); keep <- !duplicated(md)
  r <- vapply(files[keep], count_file, c(hits = 0, lines = 0)); hk <- r["hits", ]; H <- hk[match(md, md[keep])]
  hit <- unlist(lapply(which(H > 0), function(i) sprintf("- `%s`：%s", rel(files[i]), paste(line_hits(files[i]), collapse = "；"))))
  list(row = data.frame(set = label, files = length(files), bytes = sum(file.info(files)$size), hits = sum(H), distinct = sum(keep)), hit = hit) }
unzip_all <- function(z, tag) { ZTD <- tempfile(paste0("zip_", tag, "_")); dir.create(ZTD); E <- character()
  for (q in z) { d <- file.path(ZTD, paste0(sub("[.]zip$", "", basename(q)), "_", substr(unname(tools::md5sum(q)), 1, 6))); dir.create(d); utils::unzip(q, exdir = d); E <- c(E, list.files(d, recursive = TRUE, full.names = TRUE)) }
  list(E = E, rel = function(f) sub(paste0("^", normalizePath(ZTD, winslash = "/"), "/"), "zip:", normalizePath(f, winslash = "/"))) }
T0 <- Sys.time()
if (MODE == "s22") {
  CUT <- as.POSIXct("2026-11-04 11:40:00"); after <- function(f) f[file.info(f)$mtime > CUT]
  U58 <- readLines(file.path("output_safe", "U58_id_rescan.md"), encoding = "UTF-8", warn = FALSE); stopifnot(any(startsWith(U58, "生成：2026-11-04 11:45。")), any(U58 == "**所有对象都没有命中。**"))
  rel_ses <- function(f) sub(paste0("^", normalizePath(proj_root, winslash = "/"), "/?"), "<.claude/projects>/", normalizePath(f, winslash = "/"))
  ALLSES <- list.files(proj_sessions, recursive = TRUE, full.names = TRUE); SES_P <- ALLSES[tolower(tools::file_ext(ALLSES)) == "jsonl"]
  OTHJ <- after(setdiff(list.files(proj_root, "[.]jsonl$", recursive = TRUE, full.names = TRUE), list.files(proj_sessions, "[.]jsonl$", recursive = TRUE, full.names = TRUE)))
  OTHJ_m <- if (length(OTHJ)) OTHJ[vapply(OTHJ, mentions, TRUE)] else character()
  SES <- after(c(SES_P, OTHJ_m)); SES_OTHER <- after(setdiff(txt(ALLSES), SES_P)); SES_OTHER_ALL <- after(setdiff(ALLSES, SES_P))
  R1 <- scan_files(SES, "1 会话记录（jsonl）", rel_ses); R1b <- scan_files(SES_OTHER, "1b 会话文件夹中的其他文本文件", rel_ses)
  V4 <- after(list.files(file.path("manuscript", "v4_input"), recursive = TRUE, full.names = TRUE)); R2 <- scan_files(txt(V4), "2 manuscript/v4_input/", identity)
  V18 <- after(list.files(file.path("manuscript", "v18_input"), recursive = TRUE, full.names = TRUE)); R2b <- scan_files(txt(V18), "2b manuscript/v18_input/", identity)
  OS <- after(list.files("output_safe", recursive = TRUE, full.names = TRUE)); R3 <- scan_files(txt(OS), "3 output_safe/", identity)
  FRa <- after(list.files(file.path("manuscript", "for_review"), recursive = TRUE, full.names = TRUE)); ZIP <- FRa[grepl("[.]zip$", FRa)]; ZE <- unzip_all(ZIP, "fr")
  R4z <- scan_files(txt(ZE$E), "4 manuscript/for_review/ 中 zip 内的条目", ZE$rel); R4 <- scan_files(txt(setdiff(FRa, ZIP)), "4 manuscript/for_review/ 中 zip 以外的文件", identity)
  MSa <- after(list.files("manuscript", recursive = TRUE, full.names = TRUE)); MSa <- MSa[!grepl("^manuscript/(v4_input|v18_input|for_review|submission)/", MSa)]
  R5 <- scan_files(txt(MSa), "5 manuscript/ 下其余可扫描的文件（内容相同的只扫一次）", identity, dedupe = TRUE)
  SUa <- after(list.files(file.path("manuscript", "submission"), recursive = TRUE, full.names = TRUE)); SZ <- SUa[grepl("[.]zip$", SUa)]; SE <- unzip_all(SZ, "su")
  R6 <- scan_files(txt(setdiff(SUa, SZ)), "6 manuscript/submission/（含 v18 试组装的输出）", identity); R6z <- scan_files(txt(SE$E), "6 manuscript/submission/ 中 zip 内的条目", SE$rel)
  RR <- list(R1, R1b, R2, R2b, R3, R4z, R4, R5, R6, R6z)
  nimg <- img(c(SES_OTHER_ALL, V4, V18, OS, ZE$E, setdiff(FRa, ZIP), MSa, SUa, SE$E)); noth <- oth(c(SES_OTHER_ALL, V4, V18, OS, ZE$E, setdiff(FRa, ZIP), MSa, SUa, SE$E))
  SCOPE <- c(sprintf("范围：修改时间晚于 %s 的文件（U58 于 2026-11-04 11:45 运行；U58 的截止为 2026-10-24 20:40）。", format(CUT, "%Y-%m-%d %H:%M")),
    sprintf("- 会话记录 jsonl：%d 个（本项目文件夹 %d 个，其他文件夹中提到本项目路径的 %d 个）；修改时间 %s 至 %s", length(SES), length(intersect(SES, SES_P)), length(intersect(SES, OTHJ_m)),
      if (length(SES)) format(min(file.info(SES)$mtime), "%Y-%m-%d %H:%M") else "—", if (length(SES)) format(max(file.info(SES)$mtime), "%Y-%m-%d %H:%M") else "—"),
    sprintf("- zip：manuscript/for_review/ %d 个、manuscript/submission/ %d 个，逐个条目解压扫描", length(ZIP), length(SZ)))
  OUT <- file.path("output_safe", "U72_id_rescan.md"); TITLE <- "# U72：v18 试组装的标识符补扫（改动稿 S-22；方法照 U58 A 节；R/U72_id_rescan.R s22 自动生成；只输出计数，不输出任何取值）"
} else {
  RD <- file.path(dirname(normalizePath(".", winslash = "/")), "ioh-indicator-computation"); stopifnot(dir.exists(RD));   # 项目文件夹旁的干净版本（补充 02 第六节 2：不写死绝对路径）
  AF <- list.files(RD, recursive = TRUE, full.names = TRUE, all.files = TRUE); AF <- AF[!grepl("/[.]git/", AF)]
  relr <- function(f) sub(paste0("^", RD, "/"), "", normalizePath(f, winslash = "/")); RR <- list(scan_files(txt(AF), "代码仓库的干净版本（.git 之外的全部可扫描文件）", relr))
  nimg <- img(AF); noth <- oth(AF)
  SCOPE <- c(sprintf("范围：`%s` 中 .git 之外的全部文件 %d 个（不论修改时间）。", RD, length(AF)), sprintf("- 不能扫描或不扫描的：图片 %d 个；其他格式 %d 个（%s）", nimg, noth, paste(unique(tolower(tools::file_ext(AF[!(tolower(tools::file_ext(AF)) %in% c(TXT_EXT, IMG_EXT))]))), collapse = "、")))
  OUT <- file.path("output_safe", "U72_repo_scan.md"); TITLE <- "# U72：代码仓库干净版本的标识符扫描（指令第 7 步；方法照 U58 A 节；R/U72_id_rescan.R repo 自动生成；只输出计数，不输出任何取值）"
}
TAB <- do.call(rbind, lapply(RR, `[[`, "row")); HIT <- unlist(lapply(RR, `[[`, "hit"))
L <- c(TITLE, "", sprintf("扫描时间：%s 至 %s。标识符取值 %s 个（LOG_ID %s、MRN %s；长度 ≥6；只在内存中）。", format(T0, "%Y-%m-%d %H:%M"), format(Sys.time(), "%H:%M"), format(length(IDS), big.mark = ","),
  format(length(ID2$LOG_ID), big.mark = ","), format(length(ID2$MRN), big.mark = ",")), "", SCOPE, "",
  "| 对象 | 文件数 | 实际扫描的文件数 | 字节数 | 命中数 |", "|---|---|---|---|---|", sprintf("| %s | %d | %d | %s | %d |", TAB$set, TAB$files, TAB$distinct, format(TAB$bytes, big.mark = ","), TAB$hits), "",
  sprintf("- 不能扫描的图片 %d 个；其他不扫描的格式 %d 个", nimg, noth), "",
  if (length(HIT)) c("结论：**有命中**（只写文件、行号与类型）：", "", HIT) else "结论：所有对象都没有命中。")
writeLines(L, OUT, useBytes = TRUE)
cat(sprintf("%s: files %d, hits %d\n", MODE, sum(TAB$files), sum(TAB$hits)))
