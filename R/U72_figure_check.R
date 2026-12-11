# ============================================================
# U72（v18 试组装第 3 步）：图 1–3 的来源、格式与图中数字的核对 → output_safe/U72_figure_check.md；并写投稿文件夹的「图的来源与MD5.md」、复制 PDF 与 TIFF
#   图不重画：图 1 = manuscript/figures_v17/Figure1，图 2 = figures_v10/Figure2，图 3 = figures_v16/Figure3（即 v17 投稿版所嵌的图；PNG 与 tag ms-draft-v17-pre 的 manuscript_v17.docx 中的图片逐字节相同）
#   G1 来源：三张图的 PNG 与 v17 投稿版 docx 中的第 1–3 张图片 MD5 相同；同一文件夹中的 PDF 与 TIFF 是同一次运行写出的（文件时间相差 ≤5 分钟）
#   G2 格式：PDF 单页、字体全部嵌入；TIFF 不低于 300 dpi（读 TIFF 文件头的 XResolution、YResolution、ResolutionUnit）；分图不超过 6 个、用大写字母依次标（A、B…）
#   G3 数字：图中的数字（pdftools 读出的文字）与 r30b 的图注、正文、表格对照：
#      对照表中每一项：图中的数在该图的文字中出现，r30b 中对应的句子（锚点）恰好出现一次；
#      加和：各图各分图的组别人数相加等于正文或图注所写的人数（图 3），三类比例相加为 100%（图 2，允许 ±0.1 的舍入）；
#      图 3 报告规则：画出的组都有 ≥40 人、≥10 个事件，列在图下的组都 <40 人
#      图中有、r30b 中没有的数（流程图的各步人数、坐标刻度、日期等）只列出
#   G4 写法差别（只记录，不改图）：图中类别名称与拼写和 r30b 图注的不同之处
#   运行：Rscript --vanilla R/U72_figure_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; R30 <- file.path(MS, "v18_input", "main_text_r30b.md"); stopifnot(md5(R30) == "5b05fe63cae6f931ecac36285edf76f6")
OUTD <- file.path(MS, "submission", "05_tables_figures", "v18试组装"); dir.create(OUTD, showWarnings = FALSE, recursive = TRUE)
FIG <- data.frame(n = 1:3, dir = file.path(MS, c("figures_v17", "figures_v10", "figures_v16")), stringsAsFactors = FALSE); FIG$base <- file.path(FIG$dir, sprintf("Figure%d", FIG$n))
L <- character(); RES <- logical()
ok <- function(id, desc, pass, detail = "") { RES[id] <<- isTRUE(pass); L <<- c(L, sprintf("[%s] %s  %s%s", if (isTRUE(pass)) "PASS" else "FAIL", id, desc, if (nzchar(detail)) paste0(" —— ", detail) else "")) }
R <- paste(rd(R30), collapse = "\n"); nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
# ---------- G1：来源 ----------
td <- tempfile("u72f_"); dir.create(td); v17b <- file.path(MS, "manuscript_v17.docx")
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v17-pre", "--", "manuscript/manuscript_v17.docx")) == 0)   # 工作区中的 v17 投稿版与 tag 中的相同
md <- utils::unzip(v17b, list = TRUE)$Name; md <- sort(md[startsWith(md, "word/media/")]); utils::unzip(v17b, files = md, exdir = td)
dx <- paste(readLines(unz(v17b, "word/document.xml"), warn = FALSE), collapse = "")
rel <- paste(readLines(unz(v17b, "word/_rels/document.xml.rels"), warn = FALSE), collapse = "")
rid <- regmatches(dx, gregexpr("r:embed=\"[^\"]+\"", dx))[[1]]; rid <- sub("r:embed=\"([^\"]+)\"", "\\1", rid)
tgt <- vapply(rid, function(r) sub(".*Target=\"([^\"]+)\".*", "\\1", regmatches(rel, regexpr(sprintf("<Relationship [^>]*Id=\"%s\"[^>]*/>", r), rel))), "")
m17 <- md5(file.path(td, "word", tgt))                                  # v17 投稿版中图片的顺序（图 1–4）
png5 <- md5(paste0(FIG$base, ".png")); mt <- file.info(c(paste0(FIG$base, ".png"), paste0(FIG$base, ".pdf"), paste0(FIG$base, ".tif")))$mtime
dt <- vapply(1:3, function(i) as.numeric(diff(range(mt[c(i, i + 3, i + 6)])), units = "mins"), 0)
okg1 <- length(m17) == 4 && identical(unname(png5), unname(m17[1:3])) && all(dt <= 5)
ok("G1", "来源：图 1–3 的 PNG 与 v17 投稿版（tag ms-draft-v17-pre 的 manuscript_v17.docx）中第 1–3 张图片逐字节相同；同一文件夹中的 PDF、TIFF 与 PNG 写出时间相差不超过 5 分钟", okg1,
   sprintf("v17 投稿版图片 %d 张；PNG 相同：%s；三图的 PNG/PDF/TIFF 写出时间跨度 %s 分钟", length(m17), paste(ifelse(unname(png5) == unname(m17[1:3]), "是", "否"), collapse = "/"), paste(round(dt, 1), collapse = "/")))
# ---------- G2：格式 ----------
tiff_info <- function(f) { con <- file(f, "rb"); on.exit(close(con)); b <- readBin(con, "raw", 8); en <- if (identical(b[1:2], charToRaw("II"))) "little" else "big"
  u16 <- function(off) { seek(con, off); readBin(con, "integer", 1, size = 2, signed = FALSE, endian = en) }; u32 <- function(off) { seek(con, off); v <- readBin(con, "integer", 1, size = 4, endian = en); if (v < 0) v + 2^32 else v }
  stopifnot(u16(2) == 42); ifd <- u32(4); n <- u16(ifd); out <- list()
  for (k in seq_len(n)) { e <- ifd + 2 + 12 * (k - 1); tag <- u16(e); typ <- u16(e + 2)
    val <- if (typ == 3) u16(e + 8) else if (typ == 4) u32(e + 8) else if (typ == 5) { o <- u32(e + 8); u32(o) / u32(o + 4) } else NA
    out[[as.character(tag)]] <- val }
  c(width = out[["256"]], height = out[["257"]], compression = out[["259"]], xres = out[["282"]], yres = out[["283"]], unit = if (is.null(out[["296"]])) 2 else out[["296"]]) }
TI <- t(vapply(paste0(FIG$base, ".tif"), tiff_info, numeric(6))); dpi <- ifelse(TI[, "unit"] == 3, TI[, c("xres")] * 2.54, TI[, "xres"])
PI <- lapply(paste0(FIG$base, ".pdf"), function(f) list(np = pdftools::pdf_info(f)$pages, fonts = pdftools::pdf_fonts(f), size = unlist(pdftools::pdf_pagesize(f)[1, c("width", "height")]) / 72))
TXT <- lapply(paste0(FIG$base, ".pdf"), function(f) paste(pdftools::pdf_text(f), collapse = "\n"))
pan <- lapply(TXT, function(t) { m <- regmatches(t, gregexpr("(?m)(?:^|(?<=\\s{2}))([A-F])  ?(?=[A-Z][a-z])", t, perl = TRUE))[[1]]; sort(unique(trimws(m))) })
EXP_PAN <- list(c("A", "B"), c("A", "B"), LETTERS[1:6])
okg2 <- all(vapply(PI, function(p) p$np == 1 && all(p$fonts$embedded), TRUE)) && all(dpi >= 300) && all(TI[, "xres"] == TI[, "yres"]) &&
  all(vapply(1:3, function(i) identical(pan[[i]], EXP_PAN[[i]]), TRUE)) && all(lengths(pan) <= 6)
ok("G2", "格式：PDF 单页、字体全部嵌入；TIFF 不低于 300 dpi；分图不超过 6 个，用大写字母依次标", okg2,
   paste(sprintf("图 %d：PDF %d 页、%.2f×%.2f 英寸、字体 %d 个全部嵌入 %s；TIFF %d×%d 像素、%g dpi（压缩方式 %d）；分图 %s", 1:3, vapply(PI, `[[`, 0, "np"), vapply(PI, function(p) p$size[1], 0), vapply(PI, function(p) p$size[2], 0),
     vapply(PI, function(p) nrow(p$fonts), 0L), ifelse(vapply(PI, function(p) all(p$fonts$embedded), TRUE), "是", "否"), as.integer(TI[, "width"]), as.integer(TI[, "height"]), round(dpi), as.integer(TI[, "compression"]),
     vapply(pan, paste, "", collapse = "、")), collapse = "；"))
# ---------- G3：数字 ----------
ntok <- function(t) unlist(regmatches(t, gregexpr("[0-9]+(?:[.,][0-9]+)*", t, perl = TRUE)))
NT <- lapply(TXT, ntok); RT <- ntok(R)
infig <- function(i, v) sum(NT[[i]] == v)
# 对照表：图、分图、图中的数、r30b 中的锚点（须恰好一次）、位置
CW <- read.csv(text = '
fig,panel,values,anchor,where
1,B,3940;3774,"selection began with 3,940 major abdominopelvic operations in 3,774 patients",图 1 图注
1,B,1690,"selection began with 3,940 major abdominopelvic operations in 3,774 patients; 1,690 patients were included",图 1 图注
1,B,730,"The discovery cohort comprised 730 adults",方法 Data and cohorts
1,B,6388,"VitalDB contains high-resolution vital signs from 6,388 operations",方法 Data and cohorts
1,B,1363,"We used the 1,363 colorectal, gastric and pancreatic resections",方法 Data and cohorts
1,B,2010;823,"172 of 2,010 operations (8.6%) for the confirmation cohort and 57 of 823 (6.9%) for the discovery cohort",结果 Q1 第 5 段（血压合格一步之前的人数）
2,A,28.9;52.1;19.1,"28.9% of confirmation-cohort cases were flagged, 52.1% were not flagged regardless of uncovered time, and 19.1% were indeterminate",结果 Q1 第 3 段
2,A,18.4;22.2,"Indeterminate proportions were 18.4% in the discovery cohort and 22.2% in VitalDB",结果 Q1 第 3 段
2,A,28.9;36.3;34.8,"| 28.9–47.9 | 36.3–54.7 | 34.8–57.0 |",表 2（特定版规则下的标记比例，下限）
2,A,1690;730;1363,"| Patients, n | 1,690 | 730 | 1,363 |",表 1
2,B,25.3;49956;32.4;3544;12.1;15.8,"the specification flagged 25.3% of 49,956 eligible MOVER anesthetics and 32.4% of 3,544 VitalDB cases with an arterial channel; 12.1% and 15.8%, respectively, were indeterminate",结果 Q1 第 7 段
2,B,15.8;28.2,"also raised the indeterminate proportion from 15.8% to 28.2% (Fig. 2B)",结果 Q1 第 7 段
2,B,49956;3544,"49,956 eligible adult anesthetics in MOVER and 3,544 VitalDB cases with an arterial channel",图 2 图注
3,A–F,2000,"CIs use 2,000 bootstrap resamples",图 3 图注
3,D,65;33,"crude risk 50.8%, 33 of 65 patients",结果 Q2 第 2 段
3,E,33,"the 33 discovery-cohort patients were too few for estimation",结果 Q2 第 2 段
3,F,52,"21.1% (10.8%–32.4%; 52 patients)",结果 Q2 第 2 段
3,F,745;2000,"Of 2,000 VitalDB resamples, 745 failed for risks",结果 Q2 第 2 段
3,A–C,37;9;12;6,"| Flagged → not / not → flagged, n | 37 / 9 | 12 / 6 | 23 / 8 |",表 2（全部病例；C 用完整病例，见加和）
', stringsAsFactors = FALSE, strip.white = TRUE)
fmt <- function(v) formatC(as.numeric(v), format = "f", digits = if (grepl(".", v, fixed = TRUE)) 1 else 0, big.mark = ",")
cw_ok <- vapply(seq_len(nrow(CW)), function(k) { vs <- strsplit(CW$values[k], ";", fixed = TRUE)[[1]]; nocc(R, CW$anchor[k]) == 1 && all(vapply(vs, function(v) infig(CW$fig[k], fmt(v)) >= 1 && grepl(fmt(v), CW$anchor[k], fixed = TRUE), TRUE)) }, TRUE)
# 图 3 的完整病例人数（C 1,326、F 725，图注）由下面的加和核对
# 加和（图中各组的数，按分图读出；每个数都须在图 3 的文字中出现）
G3N <- list(A = c(1165, 479, 37, 9), B = c(453, 259, 12, 6), C = c(844, 452, 22, 8), D = c(283, 183, 65, 3), E = c(139, 148, 33), F = c(437, 231, 52, 5))
G3T <- c(A = 1690, B = 730, C = 1326, D = 534, E = 320, F = 725)
G3E <- list(A = c(219, 194), B = c(95, 83), C = c(187, 141), D = c(74, 99, 33), E = c(39, 56), F = c(113, 91, 11))   # 画出的组的事件数
G3S <- list(A = 2, B = 2, C = 2, D = 3, E = 2, F = 3)                                                      # 前几个是画出的组，其余是图下列出的组
tot_anchor <- c(A = "| Patients, n | 1,690 | 730 | 1,363 |", B = "| Patients, n | 1,690 | 730 | 1,363 |", C = "(1,326 of 1,363 in C;", D = "| n = 534 | n = 320 | n = 745 |", E = "| n = 534 | n = 320 | n = 745 |", F = "725 of 745 in F)")
sum_ok <- vapply(names(G3N), function(p) sum(G3N[[p]]) == G3T[[p]] && nocc(R, tot_anchor[[p]]) == 1 && all(vapply(c(G3N[[p]], G3E[[p]]), function(v) infig(3, fmt(v)) >= 1, TRUE)), TRUE)
rule_ok <- vapply(names(G3N), function(p) { s <- seq_len(G3S[[p]]); all(G3N[[p]][s] >= 40) && all(G3E[[p]] >= 10) && all(G3N[[p]][-s] < 40) }, TRUE)
F2 <- list(c("28.9", "19.1", "52.1"), c("36.3", "18.4", "45.3"), c("34.8", "22.2", "43.0"), c("25.3", "12.1", "62.6"), c("23.5", "13.9", "62.6"), c("32.4", "15.8", "51.8"), c("26.6", "28.2", "45.2"))   # 字符串：保留 43.0 的末位 0
f2_ok <- all(vapply(F2, function(x) abs(sum(as.numeric(x)) - 100) <= 0.1 + 1e-9 && all(vapply(x, function(v) infig(2, v) >= 1, TRUE)), TRUE))
d2 <- c(MOVER = 25.3 - 23.5, VitalDB = 32.4 - 26.6); d2_ok <- abs(d2[["MOVER"]] - 1.8) < 1e-9 && abs(d2[["VitalDB"]] - 5.8) < 1e-9 && nocc(R, "neither shifted the proportion flagged by more than 1.8 percentage points") >= 1 && nocc(R, "aggregation (−5.8 points; 95% CI −6.7 to −5.0)") >= 1
osf_ok <- all(vapply(c("osf.io/4dp58", "osf.io/dujma", "osf.io/u49w2"), function(s) grepl(s, TXT[[1]], fixed = TRUE) && grepl(s, R, fixed = TRUE), TRUE))
okg3 <- all(cw_ok) && all(sum_ok) && all(rule_ok) && f2_ok && d2_ok && osf_ok
ok("G3", "数字：对照表中每项的数在图中出现、r30b 的锚点恰好一次；图 3 各分图组别人数相加等于正文、表或图注的人数，报告规则成立；图 2 三类比例相加为 100%（±0.1），B 的两处差与正文相同；图 1 三个 OSF 编号与正文相同", okg3,
   sprintf("对照 %d 项都成立：%s；图 3 加和 %s；报告规则 %s；图 2 比例相加 %s、差值（MOVER %.1f、VitalDB %.1f）%s；OSF 编号 %s", nrow(CW), if (all(cw_ok)) "是" else paste0("否（第 ", paste(which(!cw_ok), collapse = "、"), " 项）"),
     paste(sprintf("%s %s=%s %s", names(G3N), vapply(G3N, function(x) paste(formatC(x, format = "d", big.mark = ","), collapse = "+"), ""), formatC(G3T, format = "d", big.mark = ","), ifelse(sum_ok, "是", "否")), collapse = "；"),
     if (all(rule_ok)) "是" else "否", if (f2_ok) "是" else "否", d2[["MOVER"]], d2[["VitalDB"]], if (d2_ok) "与正文相同" else "否", if (osf_ok) "相同" else "否"))
only_fig <- lapply(1:3, function(i) { u <- unique(NT[[i]]); u[!(u %in% RT)] })
# ---------- G4：写法差别（只记录） ----------
G4 <- c(sprintf("图 2 图例「Not flagged regardless (H + U ≤ 15)」，图注写「not flagged regardless of uncovered time if H + U ≤ 15」：%s", if (grepl("Not flagged regardless (H + U ≤ 15)", TXT[[2]], fixed = TRUE) && grepl("not flagged regardless of uncovered time if H + U ≤ 15", R, fixed = TRUE)) "确认，只记录" else "未找到"),
        sprintf("图 3 分图 A、D 标题「(pre-specified)」，图注写「prespecified」（S-28 只统一补充材料的拼写，图不重画）：%s", if (nocc(TXT[[3]], "(pre-specified)") == 2 && grepl("were prespecified in the confirmation cohort", R, fixed = TRUE)) "确认，只记录" else "未找到"),
        sprintf("图 3 组名「Concordant not flagged」「Concordant flagged」「Flagged only under the reference rule / comparison rule」，图注写「Cases flagged by neither rule」「patients flagged by both rules」（正文）：%s", if (grepl("Cases flagged by neither rule", R, fixed = TRUE)) "只记录" else "未找到"),
        "图 3 分图 C 图下列出「Flagged only under the reference rule, n = 22; … comparison rule, n = 8」，表 2 与正文（disagreed for … 31 patients）为 23 / 8：分图 C 用 1,326 例完整病例（图注写明），表 2 用全部 1,363 例；不是数字不符，只记录",
        "图 1 时间轴的日期（10–24 Oct 2026）只在图中；图 1 图注所说的代码更正（30–31 October 2026）不在时间轴的范围内，图中没有")
okall <- all(RES)
# ---------- 输出：报告、投稿文件夹 ----------
for (i in 1:3) for (e in c("pdf", "tif")) stopifnot(file.copy(paste0(FIG$base[i], ".", e), file.path(OUTD, sprintf("Figure%d.%s", i, e)), overwrite = TRUE))
cp_ok <- all(vapply(1:3, function(i) all(md5(file.path(OUTD, sprintf("Figure%d.%s", i, c("pdf", "tif")))) == md5(paste0(FIG$base[i], c(".pdf", ".tif")))), TRUE))
ok("CP", "复制：投稿文件夹中的 Figure1–3 的 PDF 与 TIFF 与来源文件 MD5 相同", cp_ok, OUTD)
okall <- all(RES)
SRC <- c("R/U69_figure1.R（包装 R/U46_figures.R；2026-11-07）", "R/U46_figures.R（v9 的 figures_v9；R/U49_supplement.R 原样复制到 figures_v10，MD5 相同）", "R/U66_figure3.R（2026-11-07）")
writeLines(c("# v18 试组装：图的来源与 MD5（R/U72_figure_check.R 自动生成）", "", sprintf("生成：%s。图不重画，取自 v17 投稿版所用的图文件（PNG 与 tag ms-draft-v17-pre 的 manuscript_v17.docx 中的图片逐字节相同）。核对报告：output_safe/U72_figure_check.md（结论 %s）。", format(Sys.time(), "%Y-%m-%d %H:%M"), if (okall) "PASS" else "FAIL"), "",
  "| 图 | 取自 | 生成脚本 | 投稿文件 | MD5（PDF） | MD5（TIFF） | MD5（PNG，v17 投稿版所嵌） | TIFF 分辨率 | 分图 |", "|---|---|---|---|---|---|---|---|---|",
  sprintf("| Figure %d | `%s/` | %s | Figure%d.pdf、Figure%d.tif | %s | %s | %s | %d dpi | %s |", 1:3, FIG$dir, SRC, 1:3, 1:3, md5(paste0(FIG$base, ".pdf")), md5(paste0(FIG$base, ".tif")), png5, as.integer(round(dpi)), vapply(pan, paste, "", collapse = "、")), "",
  "v17 的图 4（`manuscript/figures_v10/Figure4`）移入补充材料 S10.2（图 S10.2a；改动稿 S-12），不在本文件夹。"), file.path(OUTD, "图的来源与MD5.md"), useBytes = TRUE)
writeLines(c("# U72：v18 图 1–3 的核对（R/U72_figure_check.R 自动生成）", "", sprintf("生成：%s。对照：r30b（manuscript/v18_input/main_text_r30b.md）的图注、正文与表格。图不重画。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  sprintf("结论：%s", if (okall) "PASS" else "FAIL"), "", L, "",
  "## 对照表（图中的数 ↔ r30b）", "", "| 图 | 分图 | 图中的数 | r30b 中的锚点 | 位置 | 成立 |", "|---|---|---|---|---|---|",
  sprintf("| %d | %s | %s | %s | %s | %s |", CW$fig, CW$panel, gsub(";", "、", CW$values), gsub("|", "\\|", CW$anchor, fixed = TRUE), CW$where, ifelse(cw_ok, "是", "**否**")), "",
  "## 图 3 的加和与报告规则（各组人数按分图读出）", "", "| 分图 | 画出的组（人数；事件） | 图下列出的组（人数） | 合计 | 正文、表或图注 | 相等 | 报告规则 |", "|---|---|---|---|---|---|---|",
  vapply(names(G3N), function(p) { s <- seq_len(G3S[[p]]); sprintf("| %s | %s | %s | %s | %s | %s | %s |", p, paste(sprintf("%s; %s", formatC(G3N[[p]][s], format = "d", big.mark = ","), G3E[[p]]), collapse = "，"), paste(G3N[[p]][-s], collapse = "，"),
    formatC(sum(G3N[[p]]), format = "d", big.mark = ","), gsub("|", "\\|", tot_anchor[[p]], fixed = TRUE), if (sum_ok[[p]]) "是" else "**否**", if (rule_ok[[p]]) "是" else "**否**") }, ""), "",
  "## 图中有、r30b 中没有的数（只列出）", "", sprintf("- 图 %d：%s", 1:3, vapply(only_fig, function(u) if (length(u)) paste(u, collapse = "、") else "无", "")), "",
  "## 写法差别（只记录，不改图）", "", paste0("- ", G4)), file.path("output_safe", "U72_figure_check.md"), useBytes = TRUE)
cat(sprintf("figure check %s: %s\n", if (okall) "PASS" else "FAIL", paste(names(RES), ifelse(RES, "ok", "FAIL"), collapse = " ")))
