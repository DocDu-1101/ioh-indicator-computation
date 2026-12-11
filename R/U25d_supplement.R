# ============================================================
# U25d：重建补充材料 v4 → manuscript/supplement_v4.md（及 _supp_parts/numbering_map.csv、supplement_check.txt）
#   先执行 R/U25c_supplement.R 中除最后一行以外的部分（得到经 U25c 替换的 R/U25b_supplement.R 源码 src，两个原脚本都不改），再追加 U25d 的替换，最后执行：
#     1. 开头的说明：版本改为 U25d；「Sections are numbered in the order in which the main text cites them」与实际不符，改为如实说明按主题分节
#        （按首次引用顺序重新编号留到修回时再做）
#     2. Claude 对 U25c 待决定 1 的决定：Table S6.2b、S6.3f 表题中嵌套的粗体只改格式——标题加粗、条件句斜体，文字不变（断言恰好改 2 行）
#     3. S7 末尾加人群 C 按性别的 O1–O4 描述表（_supp_parts/U25d_sex_outcomes_exact.md，由 R/U25d_sex_outcomes.R 生成；事后、描述性）
#   运行：Rscript R/U25d_supplement.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
u25c <- readLines("R/U25c_supplement.R", encoding = "UTF-8", warn = FALSE)
stopifnot(u25c[length(u25c)] == 'eval(parse(text = src, encoding = "UTF-8"))')
eval(parse(text = u25c[-length(u25c)], encoding = "UTF-8"))                      # 得到 src（U25c 的替换已做完）
src <- rep1(src, "Draft v4 (U25c, 24 October 2026). Sections are numbered in the order in which the main text cites them.",
            "Draft v4 (U25d, 24 October 2026). Sections are grouped by topic.")
src <- rep1(src, 'writeLines(OUTL, file.path(MS, "supplement_v4.md"), useBytes = TRUE)',
            paste0('CAPFIX <- grepl(" — **if the association were causal****", OUTL, fixed = TRUE); stopifnot(sum(CAPFIX) == 2)   # U25d：嵌套粗体只改格式\n',
                   'OUTL <- sub(" — **if the association were causal****", " — *if the association were causal***", OUTL, fixed = TRUE)\n',
                   'writeLines(OUTL, file.path(MS, "supplement_v4.md"), useBytes = TRUE)'))
src <- rep1(src, "  tr_lines(part(1, 2), base = 3), tr_lines(part(2, 3), base = 3), tr_lines(part(3, 4), base = 3),",
            paste0("  tr_lines(part(1, 2), base = 3), tr_lines(part(2, 3), base = 3), tr_lines(part(3, 4), base = 3),\n",
                   '  "### Outcomes by sex (post hoc, descriptive)", "", rd(file.path(PP, "U25d_sex_outcomes_exact.md")), "",'))
eval(parse(text = src, encoding = "UTF-8"))
