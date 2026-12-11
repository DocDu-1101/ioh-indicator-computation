# ============================================================
# U62（R23 第 1 步 (b)，CS19 G 节）：output_safe 中有没有「每行对应一个病例或病人」的文件 → output_safe/U62_outputsafe_inventory.md
#   只看文件名、扩展名、列名与行数，不读、不显示任何取值；只记录，不移动、不改
#   表格文件：csv、tsv（表头与行数）；parquet（模式中的列名与行数）；rds（对象为 data.frame 时的列名与行数）。其他文件只计数
#   列出的条件（任一）：
#     (1) 列名像病例或病人编号（LOG_ID、MRN、PAT_ID、patient、caseid、case_id、subjectid、op_id、encounter 等）；
#     (2) 行数等于某个队列或病例池的人数（730、1,690、1,680–1,689、1,363、1,326、725、534、49,956、3,544、34,441、3,434、1,657、1,691、823、780、758、590）；
#     (3) 其他行数 ≥2,000 的表格（形状像逐例，另列，请作者复核）
#   运行：Rscript R/U62_outputsafe_inventory.R（不加 --vanilla：读 parquet 的模式要用 renv 中的 arrow）
# ============================================================
suppressPackageStartupMessages({ library(data.table); library(arrow) })
OS <- "output_safe"; F <- list.files(OS, recursive = TRUE, full.names = TRUE, all.files = TRUE)
ext <- tolower(tools::file_ext(F)); TAB <- F[ext %in% c("csv", "tsv", "parquet", "rds")]
IDRX <- "(?i)(^|[_ .])(log_?id|mrn|pat_?id|patient(_?id)?|case_?id|subject_?id|op_?id|operation_?id|encounter(_?id)?|hadm_?id|visit_?id)($|[_ .])"
SIZES <- c(730, 1690, 1680:1689, 1363, 1326, 725, 534, 49956, 3544, 34441, 3434, 1657, 1691, 823, 780, 758, 590)
info <- lapply(TAB, function(f) { e <- tolower(tools::file_ext(f))
  r <- tryCatch({
    if (e %in% c("csv", "tsv")) { h <- names(fread(f, nrows = 0, sep = if (e == "tsv") "\t" else "auto", showProgress = FALSE)); n <- length(readLines(f, warn = FALSE)) - 1L; list(cols = h, n = n) }
    else if (e == "parquet") { s <- open_dataset(f); list(cols = names(s$schema), n = nrow(s)) }
    else { if (file.size(f) > 200e6) return(list(cols = NA_character_, n = NA_integer_, note = "rds 大于 200 MB，未打开")); o <- readRDS(f)
      if (is.data.frame(o)) list(cols = names(o), n = nrow(o)) else list(cols = character(), n = NA_integer_, note = paste("rds 对象", class(o)[1])) } },
    error = function(err) list(cols = NA_character_, n = NA_integer_, note = "无法读表头（只记录）"))
  idc <- if (length(r$cols) && !all(is.na(r$cols))) r$cols[grepl(IDRX, r$cols, perl = TRUE)] else character()
  data.frame(file = f, ext = e, ncol = if (all(is.na(r$cols))) NA_integer_ else length(r$cols), nrow = r$n, idcols = paste(idc, collapse = "、"),
    size_hit = !is.na(r$n) && r$n %in% SIZES, big = !is.na(r$n) && r$n >= 2000, note = if (is.null(r$note)) "" else r$note, stringsAsFactors = FALSE) })
I <- rbindlist(info)
A <- I[nzchar(idcols) | size_hit]; Bg <- I[!(nzchar(idcols) | size_hit) & big]
sub_dir <- function(f) { d <- dirname(sub("^output_safe/?", "", f)); ifelse(d == ".", "（output_safe 根目录）", d) }
L <- c("# U62：output_safe 中逐例文件的只读盘点（R23 第 1 步 (b)；R/U62_outputsafe_inventory.R 自动生成；只看文件名、列名与行数，不读取值）", "",
  sprintf("生成：%s。output_safe 共 %s 个文件，其中表格文件（csv、tsv、parquet、rds）%s 个。", format(Sys.time(), "%Y-%m-%d %H:%M"), format(length(F), big.mark = ","), format(length(TAB), big.mark = ",")), "",
  sprintf("**(1)(2) 列名像病例或病人编号、或行数等于队列人数的文件：%d 个**", nrow(A)), "",
  if (nrow(A)) c("| 子目录 | 文件名 | 类型 | 列数 | 行数 | 像编号的列名 | 行数等于队列人数 |", "|---|---|---|---|---|---|---|",
    sprintf("| %s | %s | %s | %s | %s | %s | %s |", sub_dir(A$file), basename(A$file), A$ext, A$ncol, format(A$nrow, big.mark = ","), ifelse(nzchar(A$idcols), A$idcols, "—"), ifelse(A$size_hit, "是", "否"))) else "没有。", "",
  sprintf("**(3) 其他行数 ≥2,000 的表格（形状像逐例，请作者复核）：%d 个**", nrow(Bg)), "",
  if (nrow(Bg)) c("| 子目录 | 文件名 | 类型 | 列数 | 行数 |", "|---|---|---|---|---|", sprintf("| %s | %s | %s | %s | %s |", sub_dir(Bg$file), basename(Bg$file), Bg$ext, Bg$ncol, format(Bg$nrow, big.mark = ","))) else "没有。", "",
  sprintf("- 无法读表头或未打开的：%d 个（%s）", sum(nzchar(I$note)), paste(unique(I$note[nzchar(I$note)]), collapse = "；")),
  "- 只记录，没有移动或改动任何文件。output_safe 中的文件是否交给过云端工具，见在线档案 A9 第 1 节与 A14.4；更早的情况由作者确认（A14 中已标 [AUTHOR: confirm]）。")
writeLines(L, file.path(OS, "U62_outputsafe_inventory.md"), useBytes = TRUE)
cat(sprintf("inventory: %d files, %d tables; id/size hits %d; other big %d\n", length(F), length(TAB), nrow(A), nrow(Bg)))
