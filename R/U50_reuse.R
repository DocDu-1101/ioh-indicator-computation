# ============================================================
# U50（R20，J4 第 4 条）：U46 的核对按稿件 v11 重跑。由 R/U49_reuse.R 只换版本名得到：读入 U46 的脚本（不改），只换核对对象（*_v9.md / *_v9.docx → v11）、中间目录（_v9_build → _v11_build）、
#   Word 报告（U46_docx_word_* → U50_docx_word_*）与报告文件名（U46_* → U50_*），检查内容与判断规则不变。另：
#   v44：正文 M3 一句按 r19（R19 P3）的写法查找（数字与算法不变）；表 S11.8c 中 S0、S1 的 MCSE 自 v10 起写作「—」（R19 S1），比较这些格时不比精确数版该格的最后一个数（MCSE），
#     并另加一项：S11.8 中以「(—)」结尾的格恰好 18 个
#   han：R/U46_han_check.R（报告照旧写到 output_safe/U25e_han_check.txt；v10 的报告先另存为 _v10）；v44 → output_safe/U50_v44_check.md；ref → output_safe/U50_ref_check.md；wc → manuscript/_v11_build/wordcount.txt
#   运行：Rscript --vanilla R/U50_reuse.R han | v44 | ref | wc
# ============================================================
a <- commandArgs(TRUE); stopifnot(length(a) == 1, a %in% c("han", "v44", "ref", "wc"))
f <- c(han = "R/U46_han_check.R", v44 = "R/U46_v44_check.R", ref = "R/U46_ref_check.R", wc = "R/U46_wordcount.R")[[a]]
if (a == "han" && !file.exists("output_safe/U25e_han_check_v10.txt")) stopifnot(file.copy("output_safe/U25e_han_check.txt", "output_safe/U25e_han_check_v10.txt"))
z <- readLines(f, encoding = "UTF-8", warn = FALSE); code <- !startsWith(z, "#")
SW <- c("manuscript_v9.md" = "manuscript_v11.md", "supplement_v9.md" = "supplement_v11.md", "online_archive_v9.md" = "online_archive_v11.md",
        "_v9_build" = "_v11_build", "U46_docx_word_" = "U50_docx_word_", "_v9.txt" = "_v11.txt", "U46_v44_check.md" = "U50_v44_check.md", "U46_ref_check.md" = "U50_ref_check.md",
        "U46_supp_record.rds" = "U50_supp_record.rds", "U46 汉字核对" = "U50 汉字核对", "R/U46_han_check.R，包装" = "R/U50_reuse.R han，包装 R/U46_han_check.R、")
if (a == "han") SW <- c(SW, '"supplement_v8c.md", "online_archive_v8c.md", "manuscript_v8c.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("v8c", "v9"' =
                         '"supplement_v8c.md", "online_archive_v8c.md", "manuscript_v8c.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("v8c", "v11"',
                         'readLines("manuscript/manuscript_v9.md"' = 'readLines("manuscript/manuscript_v11.md"')
if (a == "v44") SW <- c(SW,
  "and the proportion of reference-flagged records classified as not flagged regardless by %s, %s and %s points" = "and classification as not flagged regardless among masked replicates of reference-flagged records by %s, %s and %s points",
  "same <- function(a, b) length(a) == length(b) && all(mapply(function(p, q) length(p) == length(q) && all(p %in% q) && all(q %in% p), a, b))" =
    "same <- function(a, b) length(a) == length(b) && all(mapply(function(p, q) { if (\"MCSE_NA\" %in% q) { if (!length(p)) return(FALSE); q <- setdiff(q, \"MCSE_NA\"); p <- p[-length(p)] }; length(p) == length(q) && all(p %in% q) && all(q %in% p) }, a, b))",
  "nseq <- function(r) lapply(cells(r)[-1], nseq0)" = "nseq <- function(r) lapply(cells(r)[-1], function(s) c(nseq0(s), if (grepl(\"[(]—[)]$\", trimws(s))) \"MCSE_NA\"))",
  "used <- sum(NT) - length(bad)" = "used <- sum(NT) - length(bad); chk(\"S11.8：以「(—)」结尾的格（表 S11.8c 中 S0、S1 的 MCSE，v10 起不报告）\", \"18\", as.character(sum(grepl(\"[(]—[)]$\", trimws(unlist(lapply(s8[startsWith(s8, \"| \")], cells)))))))")
N <- integer()
for (s in names(SW)) { N[s] <- sum(lengths(regmatches(z[code], gregexpr(s, z[code], fixed = TRUE)))); z[code] <- gsub(s, SW[[s]], z[code], fixed = TRUE) }
if (a == "v44") stopifnot(N[["manuscript_v9.md"]] >= 1, N[["supplement_v9.md"]] >= 1, all(N[(length(N) - 3):length(N)] == 1))
eval(parse(text = z, encoding = "UTF-8"))
