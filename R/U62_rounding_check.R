# ============================================================
# U62（R23 第 1 步 (a)，CS19-13）：四个以 5 结尾的汇总值的全精度值，与正文按四舍五入（一位小数）的写法比对 → output_safe/U62_rounding_check.md
#   来源（都是汇总值，不读逐行数据）：
#     U44 三个值：output_safe/U46_u44_values.tsv（V44 用的未取整值，R/U46_v44_check.R 读它）——VitalDB 主要指标（S2，5 分钟沿用上限）、发现队列 M3 的「明确未标记」之差（dN）、确认队列 M3 的不可判定比例之差（dI）
#     S11.6 两库之差（第 4 种实现）：U35 精确数版表 B 的计数（达标 = 无法判定 + 一定不标记；MOVER 49,956 例、VitalDB 3,544 例）
#   正文的写法取自 manuscript/v4_input/manuscript_v4_draft_r23_20261104.md（v14 底稿）；有一处与四舍五入不符就在报告中写「不符」（R23 停下条件）
#   运行：Rscript --vanilla R/U62_rounding_check.R
# ============================================================
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
F23 <- file.path("manuscript", "v4_input", "manuscript_v4_draft_r23_20261104.md"); stopifnot(md5(F23) == "6b68674f1930e44adc35d9974c1b10a1")
U <- read.delim(file.path("output_safe", "U46_u44_values.tsv"), stringsAsFactors = FALSE, encoding = "UTF-8")
vv <- function(p, i) { x <- U$value[U$pop == p & U$item == i]; stopifnot(length(x) == 1); as.numeric(x) }
rhu <- function(x, d = 1) { s <- sign(x); s * floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d }                        # 四舍五入（.5 进位，按绝对值）
E <- rd(file.path("manuscript", "_supp_parts", "U42_rerun", "J10", "U35_results_exact_d3fix.md"))
cnt <- function(db) { hd <- which(startsWith(E, sprintf("**Table B (%s).", db))); stopifnot(length(hd) == 1)
  r <- E[(hd + 1):length(E)]; r <- r[startsWith(r, "| 4. Specification combination; 2020 public artefact rules")][1]
  k <- as.numeric(gsub(",", "", strsplit(trimws(strsplit(r, "|", fixed = TRUE)[[1]][4]), " / ", fixed = TRUE)[[1]])); stopifnot(length(k) == 3); k }
cM <- cnt("MOVER"); cV <- cnt("VitalDB"); stopifnot(sum(cM) == 49956, sum(cV) == 3544)
d35 <- 100 * ((cM[2] + cM[3]) / 49956 - (cV[2] + cV[3]) / 3544)
X <- paste(rd(F23), collapse = "\n")
R <- data.frame(item = c("VitalDB 主要指标（S2，5 分钟沿用上限），%", "发现队列 M3：「明确未标记」之差，百分点", "确认队列 M3：不可判定比例之差，百分点", "S11.6 两库之差（第 4 种实现，2020 公开版伪差规则），百分点"),
  source = c("output_safe/U46_u44_values.tsv｜VDB｜primary", "output_safe/U46_u44_values.tsv｜R0｜dN", "output_safe/U46_u44_values.tsv｜C｜dI",
             sprintf("U35 精确数版表 B｜第 4 种｜MOVER (%s + %s) / 49,956 − VitalDB (%s + %s) / 3,544", format(cM[2], big.mark = ","), format(cM[3], big.mark = ","), format(cV[2], big.mark = ","), format(cV[3], big.mark = ","))),
  full = c(vv("VDB", "primary"), vv("R0", "dN"), vv("C", "dI"), d35), table = c("1.95", "+1.05", "−12.45", "+8.75"), text = c("1.9", "1.0", "−12.4", "8.7"), stringsAsFactors = FALSE)
R$rounded <- sprintf("%.1f", rhu(R$full)); R$rounded <- sub("^-", "−", R$rounded)
R$ok <- R$rounded == R$text
ctx <- c(grepl("1.9% (1.3%–2.6%) of masked replicates", X, fixed = TRUE), grepl("and classification as not flagged regardless among masked replicates of reference-flagged records by 2.0, 1.0 and 2.8 points", X, fixed = TRUE),
  grepl("changed the indeterminate proportion by −12.4, −12.8 and −14.7 percentage points", X, fixed = TRUE), grepl("the two databases differed by 3.1–8.7 points", X, fixed = TRUE))
L <- c("# U62：四个以 5 结尾的汇总值的修约核对（R23 第 1 步 (a)；R/U62_rounding_check.R 自动生成）", "", sprintf("生成：%s。正文写法取自 r23（MD5 %s）。四舍五入：一位小数，.5 进位。", format(Sys.time(), "%Y-%m-%d %H:%M"), md5(F23)), "",
  sprintf("**结论：%s**", if (all(R$ok) && all(ctx)) "四处正文都与全精度值的四舍五入相符" else "**有不符（停下）**"), "",
  "| 值 | 来源 | 全精度值 | 汇总表 | 四舍五入（一位） | 正文 | 相符 |", "|---|---|---|---|---|---|---|",
  sprintf("| %s | %s | %s | %s | %s | %s | %s |", R$item, R$source, formatC(R$full, digits = 10, format = "fg"), R$table, R$rounded, R$text, ifelse(R$ok, "是", "**否**")), "",
  sprintf("- 正文中这四个数所在的句子都在 r23 中找到：%s", paste(ifelse(ctx, "是", "**否**"), collapse = "、")),
  "- 汇总表的两位小数（1.95、+1.05、−12.45、+8.75）是全精度值四舍五入到两位的结果，再舍到一位时不能由两位小数推算（两次舍入），所以以全精度值为准。")
writeLines(L, file.path("output_safe", "U62_rounding_check.md"), useBytes = TRUE)
cat(sprintf("rounding: %s\n", paste(sprintf("%s->%s(%s)", formatC(R$full, digits = 8, format = "fg"), R$rounded, ifelse(R$ok, "ok", "MISMATCH")), collapse = "; ")))
