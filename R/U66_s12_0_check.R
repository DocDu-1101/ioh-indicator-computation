# ============================================================
# U66（R25 指令第 4 步）：补充材料 S12.0 的逐格核对 → output_safe/U66_s12_0_check.md（不符即停）
#   1. R25_S12_0_summary_tables_v2.md（补充 03 的改正版，取代 R25_S12_0_summary_tables.md；MD5 断言）的每一格，对照模块 L 结果文件（v3-real-r1，derived_local/U29_real/run1 的 L_* 汇总表）与补充材料 v15 的 S12.1；S12.0c 对照 S10.2、S3.1 与 Table S4.0（函数见 R/U66_s12_0_cells.R）
#   2. supplement_v16.md 已写出时：其中 S12.0 一节与输入文件逐行相同，并在 v16 上再核一遍（出处取 v16 的 S12.1、S10.2、S3.1、Table S4.0）
#   只输出汇总数（这些数都已在补充材料中），不输出逐行数据。运行：Rscript R/U66_s12_0_check.R（不加 --vanilla：config.R 要求 renv 已激活）
# ============================================================
source("config.R"); suppressPackageStartupMessages(library(data.table)); source(file.path("R", "U66_s12_0_cells.R"), encoding = "UTF-8")
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f)); MS <- "manuscript"
FI <- file.path(MS, "v4_input", "R25_S12_0_summary_tables_v2.md"); stopifnot(md5(FI) == "364ba7ea33e64d32d4fd1407e8ed49a7")
LDIR <- file.path(LOCAL_DIR, "U29_real", "run1")
S0 <- rd(FI); SP15 <- rd(file.path(MS, "supplement_v15.md")); stopifnot(md5(file.path(MS, "supplement_v15.md")) == "a175d9b29815c32ba6155e5601148f3c")
R1 <- u66_s12_0(S0, SP15, LDIR)
F16 <- file.path(MS, "supplement_v16.md"); R2 <- NULL; same16 <- NA
if (file.exists(F16)) { SP16 <- rd(F16); a <- which(SP16 == "### S12.0 Summary across the three cohorts"); b <- which(startsWith(SP16, "### S12.1 "))
  s0 <- S0; while (!nzchar(s0[length(s0)])) s0 <- s0[-length(s0)]
  same16 <- length(a) == 1 && length(b) == 1 && b > a && { x <- SP16[a:(b - 1)]; while (!nzchar(x[length(x)])) x <- x[-length(x)]; identical(x, s0) }
  if (isTRUE(same16)) R2 <- u66_s12_0(SP16[a:(b - 1)], SP16, LDIR) }
ok <- all(R1$ok) && all(R1$s121 %in% c(TRUE, NA)) && (is.na(same16) || (isTRUE(same16) && all(R2$ok) && all(R2$s121 %in% c(TRUE, NA))))
esc <- function(s) gsub("|", "/", s, fixed = TRUE); yn <- function(b) ifelse(is.na(b), "—", ifelse(b, "是", "**否**"))
COHN <- c(C = "确认队列", R0 = "发现队列", VDB = "VitalDB")
writeLines(c("# U66：补充材料 S12.0 的逐格核对（R/U66_s12_0_check.R 自动生成）", "",
  sprintf("生成：%s。S12.0 原文：manuscript/v4_input/R25_S12_0_summary_tables_v2.md（补充 03 的改正版；MD5 %s）；模块 L：v3-real-r1（derived_local/U29_real/run1 的 L_<队列>_<对比>_<adjusted|flag_or|describe>.csv）；S12.1 等出处：supplement_v15.md（MD5 %s）%s",
    format(Sys.time(), "%Y-%m-%d %H:%M"), md5(FI), md5(file.path(MS, "supplement_v15.md")), if (file.exists(F16)) sprintf("；另核 supplement_v16.md（MD5 %s）", md5(F16)) else ""), "",
  sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "",
  sprintf("- 格数：%d（S12.0a %d、S12.0b %d、S12.0c %d、说明段 %d）；与模块 L 算出的相同：%d；与 S12.1（或所注出处）一致：%d / %d", nrow(R1), sum(R1$table == "S12.0a"), sum(R1$table == "S12.0b"), sum(R1$table == "S12.0c"), sum(R1$table == "说明段"),
    sum(R1$ok), sum(R1$s121, na.rm = TRUE), sum(!is.na(R1$s121))),
  "- 取整：四舍五入（.5 进位），同 V8c 与 S12.4；标准化风险与粗风险为百分数一位，OR 两位；粗风险 = S12.1 的事件数 / 人数（VitalDB 用全部病人，不是完整病例）",
  "- 第 1 次运行（2026-11-07 16:10，原版 R25_S12_0_summary_tables.md）：85 格中 84 格相同，S12.0a 发现队列「Ratio of ORs, specification / engine」写 1.07，模块 L 原值 1.0647 取两位为 1.06（S12.4 亦为 1.06）；报告另存为 output_safe/U66_s12_0_check_first_run_v1_input.md。监督在补充 03 中改正输入（这一格改为 1.06，并把未达门槛一格的理由写全），检查规则不变（只把未达门槛一格的理由核对改为逐个理由都核）",
  "- 未达门槛的格（发现队列失去标记的组）：S12.0 写「not reported (fewer than 40 patients and 10 events)」；模块 L 中该组 33 人、<11 个事件，未报告；写出的两个理由都与人数、事件数相符",
  sprintf("- supplement_v16.md 中 S12.0 一节与输入文件逐行相同：%s%s", yn(same16), if (!is.null(R2)) sprintf("；在 v16 上再核：%d 格中相同 %d 格", nrow(R2), sum(R2$ok)) else ""), "",
  "| 表 | 行 | 队列 | S12.0 中写的 | 由模块 L（或所注出处）得出 | 相同 | 与 S12.1 一致 |", "|---|---|---|---|---|---|---|",
  sprintf("| %s | %s | %s | %s | %s | %s | %s |", R1$table, esc(R1$row), COHN[R1$cohort], esc(R1$written), esc(R1$expected), yn(R1$ok), yn(R1$s121)), "",
  "S12.0c 的「与 S12.1 一致」一栏：S3.1 的线性估计与 Table S4.0 §2.6 中 MOVER 的全模型是同一个数（出处互证）。"), file.path("output_safe", "U66_s12_0_check.md"), useBytes = TRUE)
if (!ok) stop("S12.0 的逐格核对不符：", paste(sprintf("%s/%s/%s", R1$table, R1$row, R1$cohort)[!R1$ok], collapse = "；"))
cat(sprintf("S12.0 check PASS: %d cells%s\n", nrow(R1), if (!is.null(R2)) sprintf("; v16 %d cells", nrow(R2)) else ""))
