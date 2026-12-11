# ============================================================
# U51（R20b）：U46 的核对按稿件 v11b 重跑。由 R/U50_reuse.R 只换版本名得到（核对对象 *_v11b.*、中间目录 _v11b_build、Word 报告 U51_docx_word_*、报告 U51_*；v11 的汉字报告先另存为 _v11）；检查内容与判断规则不变
#   v44 的两处另加（M3 一句按 r19 的写法、S0 与 S1 的 MCSE 为「—」）同 U49、U50
#   运行：Rscript --vanilla R/U51_reuse.R han | v44 | ref | wc
# ============================================================
a <- commandArgs(TRUE); stopifnot(length(a) == 1, a %in% c("han", "v44", "ref", "wc"))
f <- c(han = "R/U46_han_check.R", v44 = "R/U46_v44_check.R", ref = "R/U46_ref_check.R", wc = "R/U46_wordcount.R")[[a]]
if (a == "han" && !file.exists("output_safe/U25e_han_check_v11.txt")) stopifnot(file.copy("output_safe/U25e_han_check.txt", "output_safe/U25e_han_check_v11.txt"))
z <- readLines(f, encoding = "UTF-8", warn = FALSE); code <- !startsWith(z, "#")
SW <- c("manuscript_v9.md" = "manuscript_v11b.md", "supplement_v9.md" = "supplement_v11b.md", "online_archive_v9.md" = "online_archive_v11b.md",
        "_v9_build" = "_v11b_build", "U46_docx_word_" = "U51_docx_word_", "_v9.txt" = "_v11b.txt", "U46_v44_check.md" = "U51_v44_check.md", "U46_ref_check.md" = "U51_ref_check.md",
        "U46_supp_record.rds" = "U51_supp_record.rds", "U46 汉字核对" = "U51 汉字核对", "R/U46_han_check.R，包装" = "R/U51_reuse.R han，包装 R/U46_han_check.R、")
if (a == "han") SW <- c(SW, '"supplement_v8c.md", "online_archive_v8c.md", "manuscript_v8c.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("v8c", "v9"' =
                         '"supplement_v8c.md", "online_archive_v8c.md", "manuscript_v8c.md")) { stopifnot(sum(grepl(a, src, fixed = TRUE)) >= 1); src <- gsub(a, sub("v8c", "v11b"',
                         'readLines("manuscript/manuscript_v9.md"' = 'readLines("manuscript/manuscript_v11b.md"')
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
