# ============================================================
# U25e 第 4 项：V8c（正文 v5 的每个数字对应到结果文件的一格）。读入 R/U25b_number_check.R（不改），先做 U25d 的两处替换，再做 U25e 的替换：
#   1. 核对对象改为 manuscript/manuscript_v5.md（r7）与 manuscript/tables_v5/Table1.csv；Results Q3 的小标题按 r7
#   2. 核对范围加上补充材料 v5 中 S3、S4、S5 开头的说明段（指令第 1 项：段中每个数字都要对应到原稿或结果文件的一格）
#   3. r5–r7 改写的句子：删去不再出现的预设文字，按 r7 的写法重写（数值仍由同一结果文件计算）；新增的数字（kappa 范围、OR 比 0.84、
#      ΔAIC −2.8 与 −1.4、O4 的 OR 与 P、U29d 的 12,000 次与 1 次失败、0.9 与 0.5 个百分点等）各加一条核对，来源写在核对表中
#   报告仍写到 output_safe/U25b_number_check.*（99_verify 的 V8c 读这些文件），末尾记录被核对文件的 MD5。运行：Rscript R/U25e_number_check.R
# ============================================================
rep1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
src <- readLines("R/U25b_number_check.R", encoding = "UTF-8", warn = FALSE)
src <- rep1(src, '; add("r1_d3r", "r1", sprintf("(%s–%s across all starts and cohorts)", f1(min(alls)), f1(max(alls))), "M_<R0|C|VDB>_item2.csv｜五个起点｜−net_diff（最小–最大）")', '')
src <- rep1(src, 'x <- readLines(file.path("manuscript", "manuscript_v4.md"), encoding = "UTF-8", warn = FALSE)', 'x <- readLines(file.path("manuscript", "manuscript_v5.md"), encoding = "UTF-8", warn = FALSE)')
src <- rep1(src, 'r3 = "Q3: do the findings reproduce?"', 'r3 = "Q3: are the discovery associations confirmed?"')
src <- rep1(src, 'T1 <- fread(file.path("manuscript", "tables_v4", "Table1.csv"), encoding = "UTF-8")', 'T1 <- fread(file.path("manuscript", "tables_v5", "Table1.csv"), encoding = "UTF-8")')
# 补充材料 S3–S5 的说明段：加为三个「节」
src <- rep1(src, 'TOK[, `:=`(covered = FALSE, check = NA_character_, source = NA_character_, kind = NA_character_)]', paste(c(
  'SPV5 <- readLines(file.path("manuscript", "supplement_v5.md"), encoding = "UTF-8", warn = FALSE)',
  'spara <- function(h) { i <- which(SPV5 == h); stopifnot(length(i) == 1); j <- i + 1; while (!nzchar(SPV5[j])) j <- j + 1; SPV5[j] }',
  'SUPP <- c(s3p = spara("## S3. Discovery cohort"), s4p = spara("## S4. Earlier registered analyses (plans v1.1 and v2.0)"), s5p = spara("## S5. Post hoc analyses after the registered plans"))',
  'SECS <- c(SECS, s3p = "Supplementary Material S3 (paragraph)", s4p = "Supplementary Material S4 (paragraph)", s5p = "Supplementary Material S5 (paragraph)"); TXT <- c(TXT, SUPP)',
  'TOK <- rbind(TOK, rbindlist(lapply(names(SUPP), function(k) { m <- gregexpr(NUMPAT, SUPP[[k]], perl = TRUE)[[1]]; if (m[1] < 0) return(NULL)',
  '  data.table(sec = k, start = as.integer(m), end = as.integer(m) + attr(m, "match.length") - 1L, tok = regmatches(SUPP[[k]], list(m))[[1]]) })))',
  'TOK[, `:=`(covered = FALSE, check = NA_character_, source = NA_character_, kind = NA_character_)]'), collapse = "\n"))
src <- rep1(src, "# ---------- 运行核对 ----------", paste(readLines("R/U25e_number_check_list.R", encoding = "UTF-8", warn = FALSE), collapse = "\n"))
src <- rep1(src, 'CKF <- c(file.path("manuscript", "manuscript_v4.md"), file.path("manuscript", "tables_v4", "Table1.csv"), "protocol/OSF_protocol_v3.0_registration.md", "deviations.md")',
            'CKF <- c(file.path("manuscript", "manuscript_v5.md"), file.path("manuscript", "tables_v5", "Table1.csv"), file.path("manuscript", "supplement_v5.md"), file.path("manuscript", "supplement_v4.md"), "manuscript/flow_counts.md", "output_safe/U29d_results.md", "protocol/OSF_protocol_v3.0_registration.md", "deviations.md")')
eval(parse(text = src, encoding = "UTF-8"))
