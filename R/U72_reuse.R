# ============================================================
# U72（v18 试组装第 8 步）：V44、文献与字数按 v18-pre 重跑。读入 R/U69_reuse.R（不改）的代码，只换版本名（每处断言次数）：核对对象 *_v18pre.md、中间目录 _v18_build、Word 报告 U72_docx_word_*、
#   报告名 U72_v44_check.md、U72_ref_check.md、补充材料记录 U72_supp_record.rds；字数的底稿说明换为 r30b。汉字核对另由 R/U72_han_check.R 做（试组装的规则：汉字只许在 [待确认…]、[待定：…]、[v18：…] 之内）
#   运行：Rscript --vanilla R/U72_reuse.R v44 | ref | wc
# ============================================================
a72 <- commandArgs(TRUE)[1]; stopifnot(a72 %in% c("v44", "ref", "wc"))
z <- readLines("R/U69_reuse.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(z, "#")
sz <- function(a, b) { k <- sum(lengths(regmatches(z[code], gregexpr(a, z[code], fixed = TRUE)))); if (k != 1) stop("不是恰好一次：", a); z[code] <<- gsub(a, b, z[code], fixed = TRUE) }
sz('s60("v11b", "v17")', 's60("v11b", "v18pre"), s60("_v18pre_build", "_v18_build")')
sz('s60("han_check_v11.txt", "han_check_v16.txt")', 's60("han_check_v11.txt", "han_check_v17.txt")')
sz('s60("U51_docx_word_", "U69_docx_word_")', 's60("U51_docx_word_", "U72_docx_word_")')
sz('s60("U51_v44_check.md", "U69_v44_check.md")', 's60("U51_v44_check.md", "U72_v44_check.md")')
sz('s60("U51_ref_check.md", "U69_ref_check.md")', 's60("U51_ref_check.md", "U72_ref_check.md")')
sz('s60("U51_supp_record.rds", "U69_supp_record.rds")', 's60("U51_supp_record.rds", "U72_supp_record.rds")')
sz('s60(\'"U51 汉字核对"\', \'"U69 汉字核对"\')', 's60(\'"U51 汉字核对"\', \'"U72 汉字核对"\')')
sz('stopifnot(N60 == c(7, 2, 1, 1, 1, 1, 1, 1))', 'stopifnot(N60 == c(7, 1, 2, 1, 1, 1, 1, 1, 1))')                              # _v11b_build 在 U51 的代码中出现一次
sz('"text of manuscript/v4_input/manuscript_v4_draft_r26b_20261107.md"', '"text of manuscript/v18_input/main_text_r30c_s03.md"')   # 补充 03：底稿 r30c
sz('sum(grepl("han_check_v16.txt", w[code], fixed = TRUE)) == 1)', 'sum(grepl("han_check_v17.txt", w[code], fixed = TRUE)) == 1)')
# v44：表 S11.8i 的两处另加（R/U72_v44_add.R；在 U69 的 eval 之前插入一行 source；第 1 次运行不加时 21/23 FAIL，报告另存为 manuscript/_v18_build/U72_v44_firstrun_without_s118i.md）
ke <- which(z == 'eval(parse(text = w, encoding = "UTF-8"))'); stopifnot(length(ke) == 1)
if (a72 == "v44") z <- append(z, 'source("R/U72_v44_add.R", encoding = "UTF-8", local = TRUE)', after = ke - 1)
eval(parse(text = z, encoding = "UTF-8"))
