# ============================================================
# 投稿前审查 阶段 14：自动验证（每一项输出 PASS / FAIL）
# 用法：Rscript 99_verify.R            （数值检查）
#       Rscript 99_verify.R figures    （阶段 15：另外检查图注数字）
# 输出：output_safe/R14_verify.txt（只含 PASS/FAIL 与汇总，不含任何个人记录）
#       output_safe/tables/R14_number_check.csv（正文数字与结果文件的对照）
# 读取：derived_local 中的分析数据（只算汇总，不打印行）、output_safe 汇总、manuscript、git 历史、模型登记表
# ============================================================
source("config.R")
args <- commandArgs(trailingOnly = TRUE)
rep_ <- open_report(file.path(OUT_DIR, "R14_verify.txt")); w <- rep_$w
w("自动验证（投稿前审查阶段 14）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
RES <- list()
chk <- function(id, desc, ok, detail = "") {
  RES[[length(RES) + 1]] <<- data.table(id = id, check = desc, result = if (isTRUE(ok)) "PASS" else "FAIL", detail = detail)
  w(sprintf("[%s] %s  %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, desc, if (nzchar(detail)) paste0(" —— ", detail) else ""))
}
rd_safe <- function(f) { p <- file.path(OUT_DIR, f); if (file.exists(p)) fread(p, encoding = "UTF-8") else NULL }
MS <- "manuscript"
ms <- readLines(file.path(MS, "manuscript.md"), encoding = "UTF-8", warn = FALSE)
sp <- readLines(file.path(MS, "supplement.md"), encoding = "UTF-8", warn = FALSE)
sp_all <- unlist(lapply(list.files(MS, "^supplement.*\\.md$", full.names = TRUE), readLines, encoding = "UTF-8", warn = FALSE))
ref_line <- grep("^## References", ms)
ms_body <- ms[seq_len(ref_line - 1)]; ms_refs <- ms[(ref_line + 1):length(ms)]

# ---------- V1 键唯一与流程 ----------
cand <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")
expo <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), colClasses = list(character = "LOG_ID"))
ana  <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"))
chk("V1a", "中间文件按 LOG_ID 唯一（候选、暴露、分析数据）",
    uniqueN(cand$LOG_ID) == nrow(cand) && uniqueN(expo$LOG_ID) == nrow(expo) && uniqueN(ana$LOG_ID) == nrow(ana),
    sprintf("%d / %d / %d 行", nrow(cand), nrow(expo), nrow(ana)))
fl <- rd_safe("tables/R4_flow_recount.csv")
okfl <- !is.null(fl) && all(diff(fl$surgeries) <= 0) && all(fl$excl_surg[-1] == -diff(fl$surgeries)) &&
  tail(fl$surgeries, 1) == nrow(ana) && fl$surgeries[1] == nrow(cand)
chk("V1b", "流程图各步人数加总一致（候选 → … → 分析队列）", okfl,
    if (!is.null(fl)) paste(sprintf("%d/%d", fl$surgeries, fl$patients), collapse = " → ") else "缺 R4_flow_recount.csv")
flow_txt <- c("823", "780", "65", "45", "23", "730")
# 2026-10-16（U21；校验脚本只追加，作者确认）：作者精简后 Results 写作「…823 of these, in 780 patients, had a gastrointestinal cancer diagnosis (Figure 1). Of these,
# 65 surgeries (45 patients)…」。V1c 下一行按原锚句逐字查找；这里只在 V1c 期间把新写法映射为原锚句（同一组数字、同一位置），V1c 之后恢复 ms_body
ms_body_u21 <- ms_body; ms_body <- sub("823 of these, in 780 patients, had a gastrointestinal cancer diagnosis (Figure 1). Of these, 65 surgeries (45 patients)",
  "823 of these, in 780 patients, had a gastrointestinal cancer diagnosis (Figure 1). Of 823 candidate surgeries in 780 patients, 65 surgeries (45 patients)", ms_body, fixed = TRUE)
chk("V1c", "正文流程数字（823/780、65/45、5/5、23、730）与重算一致",
    !is.null(fl) && all(c(fl$surgeries[1], fl$patients[1], fl$excl_surg[3], fl$excl_pat[3], fl$excl_surg[5], fl$surgeries[5]) == as.integer(flow_txt)) &&
      grepl("Of 823 candidate surgeries in 780 patients, 65 surgeries \\(45 patients\\)", paste(ms_body, collapse = " ")))
ms_body <- ms_body_u21   # U21：恢复（只追加）
up <- rd_safe("tables/02_flow_upstream.csv")
chk("V1d", "流程图上游步骤（全部手术 → 消化道大手术 → 候选）：02 导出计数与正文一致，且末步等于候选文件",
    !is.null(up) && up$surgeries[3] == nrow(cand) &&
      grepl(sprintf("Of %s surgical records in the Epic portion of MOVER (%s patients), %s (%s patients) were major gastrointestinal resections",
                    format(up$surgeries[1], big.mark = ","), format(up$patients[1], big.mark = ","), format(up$surgeries[2], big.mark = ","),
                    format(up$patients[2], big.mark = ",")), paste(ms_body, collapse = " "), fixed = TRUE),
    if (!is.null(up)) paste(sprintf("%d/%d", up$surgeries, up$patients), collapse = " → ") else "缺 02_flow_upstream.csv")

# ---------- V2 模型中无年份 ----------
reg_f <- Sys.getenv("MODEL_LOG", file.path(OUT_DIR, "R14_model_registry.csv"))
reg <- if (file.exists(reg_f)) fread(reg_f) else NULL
if (is.null(reg)) chk("V2", "所有已拟合模型的项中不含年份变量（来自模型登记）", FALSE, "没有模型登记表（需用 MODEL_LOG 运行分析脚本）") else {
  yr <- reg[grepl("(^|[^a-z])(year|surg_year|yr)([^a-z]|$)", tolower(terms))]
  chk("V2", "所有已拟合模型的项中不含年份变量（来自模型登记，不读代码）", nrow(yr) == 0,
      sprintf("登记的模型组合 %d 个，来自 %d 个脚本；含年份的 %d 个", nrow(reg), uniqueN(reg$script), nrow(yr)))
  need <- c("05_main_analysis.R", "05b_posthoc.R", "05c_posthoc2.R", "05d_posthoc3.R", "R4_cohort_audit.R", "R5b_exposure_posthoc.R",
            "R6_confounding.R", "R7b_missingness_posthoc.R", "R8_outcomes.R", "R9_spec_curve.R", "R10_other.R")
  chk("V2b", "每个分析脚本都有模型登记", all(need %in% reg$script), paste("缺：", paste(setdiff(need, reg$script), collapse = ", ")))
}

# ---------- V3 n 与事件数 ----------
N0 <- nrow(ana); E0 <- sum(ana$primary == 1, na.rm = TRUE)
declared <- list(  # 声明的样本（label 关键词 → n）；未列出的 label 必须是全队列 n = 730
  "index visit|仅本次就诊" = 597, "Arterial line only" = 320, "baseline MAP|基线 MAP" = 702, "Relative|相对" = 702,
  "Non-home" = 729, "AKI" = 120, "influential" = c(684, 685), "tertile T1" = 244, "tertile T2|tertile T3" = 243,
  "化验子集|lab" = 111, "覆盖率 ≥95%" = 502, "排除肝胆" = 716, "出血子集" = 579, "入院 >24" = 657, "术后住院 <1" = 709,
  "分层：结直肠" = 429, "分层：胰腺" = 184, "分层：其他" = 117, "log\\(术后住院" = 729, "Cox|Fine-Gray|HR" = 730,
  "Cox 分段：5-10" = 323, "Cox 分段：>10" = 95, "BMI complete" = 559)
est_files <- c("tables/05_estimates.csv", "tables/05b_estimates.csv", "tables/05c_estimates.csv", "tables/05d_estimates.csv",
               "tables/R4_estimates.csv", "tables/R5b_estimates.csv", "tables/R6_estimates.csv", "tables/R7b_estimates.csv", "tables/R8_estimates.csv")
E <- rbindlist(lapply(est_files, function(f) { x <- rd_safe(f); if (!is.null(x)) x[, file := f]; x }), fill = TRUE)
E[, n := suppressWarnings(as.numeric(n))]; E[, events := suppressWarnings(as.numeric(events))]
E[, expect_n := vapply(label, function(l) { k <- names(declared)[vapply(names(declared), function(p) grepl(p, l), logical(1))]
  if (length(k)) paste(declared[[k[length(k)]]], collapse = "/") else as.character(N0) }, character(1))]
E[, n_ok := is.na(n) | mapply(function(nn, ex) nn %in% as.numeric(strsplit(ex, "/")[[1]]), n, expect_n)]
E[, ev_ok := is.na(events) | is.na(n) | events <= n]
bad <- E[!(n_ok & ev_ok)]
chk("V3", "每个模型的 n 与事件数与分析集或声明的子集一致", nrow(bad) == 0,
    if (nrow(bad)) paste(sprintf("%s:%s(n=%s, 应为 %s)", basename(bad$file), substr(bad$label, 1, 30), bad$n, bad$expect_n), collapse = "; ") else
      sprintf("%d 行估计；主分析 n = %d、事件 %d", nrow(E), N0, E0))
chk("V3b", "主分析 n = 730、事件 = 183 与正文一致", N0 == 730 && E0 == 183 && any(grepl("183 \\(25.1%\\)", ms_body)))

# ---------- V4 时间 ----------
pa <- rd_safe("tables/R2_date_parse_audit.csv")
okpa <- !is.null(pa) && all(as.numeric(pa$pct_na) < 1)
chk("V4a", "每个时间字段经 parse_dt 解析后 NA 比例 <1%", okpa, if (!is.null(pa)) sprintf("最大 %.3f%%（%d 个字段×范围）", max(as.numeric(pa$pct_na)), nrow(pa)) else "缺 R2 审计表")
chk("V4b", "术后住院天数 >0（非缺失者）、手术时长 >0、无负时间差", all(ana$post_los[!is.na(ana$post_los)] > 0) && all(ana$case_min > 0, na.rm = TRUE),
    sprintf("post_los 最小 %.3f 天；case_min 最小 %.0f", min(ana$post_los, na.rm = TRUE), min(ana$case_min, na.rm = TRUE)))

# ---------- V5 规格曲线 ----------
det <- rd_safe("S_spec_details.csv"); ext <- rd_safe("tables/R9_extension_spline.csv"); scs <- rd_safe("tables/R9_speccurve_summary.csv")
chk("V5a", "原始规格数 = 576", !is.null(det) && nrow(det) == 576)
chk("V5b", "扩展规格（线性 vs 样条）单独计数", !is.null(ext) && nrow(ext) == 216 && all(ext$family == "extension: spline (P75 vs P25)"),
    if (!is.null(ext)) sprintf("%d 个", nrow(ext)) else "")
chk("V5c", "零分布模拟 ≥2,000 次且报告蒙特卡洛标准误", !is.null(scs) && all(scs$n_null >= 2000) && all(!is.na(scs$mcse_p_median)),
    if (!is.null(scs)) sprintf("B = %d；种子 %d", scs$n_null[1], scs$seed[1]) else "")
chk("V5d", "平衡失败（加权后 SMD ≥0.1）的规格已标记", !is.null(det) && "balance_failed" %in% names(det) &&
      all(det[model == "ipw" & !is.na(max_smd_w)]$balance_failed == (det[model == "ipw" & !is.na(max_smd_w)]$max_smd_w >= 0.1)),
    if (!is.null(det)) sprintf("%d 个", sum(det$balance_failed %in% TRUE)) else "")

# ---------- V6 E 值 ----------
src_files <- list.files(".", "\\.R$")
ev_calls <- unlist(lapply(src_files, function(f) { x <- readLines(f, warn = FALSE, encoding = "UTF-8"); x[grepl("evalues\\.OR\\(", x) & !grepl("若误用", x)] }))   # R10 中故意用 rare = TRUE 做对照演示的一行除外
chk("V6", "所有 evalues.OR 调用使用 rare = FALSE", length(ev_calls) > 0 && all(grepl("rare = FALSE", ev_calls)), sprintf("%d 处调用", length(ev_calls)))
main <- rd_safe("tables/05_estimates.csv")[section == "main"]
e1 <- EValue::evalues.OR(main$or, main$lo, main$hi, rare = FALSE)
chk("V6b", "主线性 OR 的 E 值与正文一致（1.28 / 1.16）",
    sprintf("%.2f", e1["E-values", "point"]) == "1.28" && sprintf("%.2f", e1["E-values", "lower"]) == "1.16" && any(grepl("1\\.28 \\(confidence-limit E-value 1\\.16\\)", ms_body)))

# ---------- V7 样条对比 ----------
s3 <- rd_safe("tables/R3_spline_check.csv")
chk("V7", "样条对比：rms 与手算误差 <1e-8", !is.null(s3) && max(s3$diff_logor, s3$diff_se) < 1e-8,
    if (!is.null(s3)) sprintf("最大差 %.1e", max(s3$diff_logor, s3$diff_se)) else "")

# ---------- V8 正文数字 ----------
pool_files <- c(list.files(OUT_DIR, "\\.(txt|csv)$", full.names = TRUE), list.files(file.path(OUT_DIR, "tables"), "\\.csv$", full.names = TRUE),
                file.path(MS, c("Table1.md", "TableS_selection.md", "flow_counts.md")))
pool_files <- pool_files[!grepl("archive|R14_|_run|DEBUG|firstrun", pool_files)]
# 2026-10-12（v2.1；校验脚本修改，不涉及分析）：只扫描 R0 基线清单 R0_output_manifest.md 中列出的 R0 输出文件。U 模块的表格留在原处，
# 但不再进入扫描范围，否则其中的数字（尤其是含有稿件全部数字的核对表）会使本检查失去意义。上面两行原有定义保留不动（只追加）
v8_r0 <- if (file.exists("R0_output_manifest.md")) vapply(strsplit(grep("^\\| (output_safe|manuscript)/", readLines("R0_output_manifest.md", encoding = "UTF-8"), value = TRUE), "\\|"), function(x) trimws(x[2]), "") else character()
pool_files <- pool_files[pool_files %in% v8_r0]
# 2026-10-16（U19；校验脚本只追加）：稿件并入两轮补充分析（U19 指令第 7.1 条），查找范围在 R0 输出文件之外加上补充分析的结果文件：
# U8_results.md、U9b_*.md、V2_*.md、U12_covariate_diagnostics.md、U19_counts.txt 与 U9_tables/V2_moduleF_*.csv（上面的定义保留不动）
v8_u19 <- c(file.path(OUT_DIR, c("U8_results.md", "U12_covariate_diagnostics.md", "U19_counts.txt")), list.files(OUT_DIR, "^U9b_.*[.]md$", full.names = TRUE),
            list.files(OUT_DIR, "^V2_.*[.]md$", full.names = TRUE), list.files(file.path(OUT_DIR, "U9_tables"), "^V2_moduleF_.*[.]csv$", full.names = TRUE))
pool_files <- c(pool_files, v8_u19[file.exists(v8_u19)])
# 2026-10-21（U25a；校验脚本只追加）：稿件 v3 并入 U23、U24、U24b、U24c 的事后与探索分析和 C0b r3（作者指令 U25a 第 5 步），查找范围再加上
#   U23_results.md、05d_posthoc3.txt、U24_*.md、U24b_*.md、U24c_*.md、C0b_exposure_r3.md、它们引用的表格（tables/R8_estimates.csv、U6_moduleD_evalue.md），
#   以及 U25a 精确数值表 manuscript/U25a_exact_counts_values.md（由 derived_local/U25a_exact_counts_run1.rds 直接写出，同 U19_counts.txt 的做法）（上面的定义保留不动）
v8_u25a <- c(file.path(OUT_DIR, c("U23_results.md", "05d_posthoc3.txt", "C0b_exposure_r3.md", "U6_moduleD_evalue.md")), file.path(OUT_DIR, "tables", "R8_estimates.csv"),
             list.files(OUT_DIR, "^U24(b|c)?_.*[.]md$", full.names = TRUE), file.path(MS, "U25a_exact_counts_values.md"))
pool_files <- unique(c(pool_files, v8_u25a[file.exists(v8_u25a)]))
pool_txt <- unlist(lapply(pool_files, function(f) readLines(f, encoding = "UTF-8", warn = FALSE)))
pool_num <- unique(as.numeric(unlist(regmatches(pool_txt, gregexpr("-?[0-9]+\\.?[0-9]*(e-?[0-9]+)?", pool_txt)))))
pool_num <- pool_num[!is.na(pool_num)]
pool_str <- unique(c(unlist(regmatches(pool_txt, gregexpr("-?[0-9][0-9,]*\\.?[0-9]*", pool_txt))),
                     sprintf("%.2f", pool_num), sprintf("%.1f", pool_num), sprintf("%.3f", pool_num), sprintf("%.0f", pool_num),
                     sprintf("%.1f", 100 * pool_num[abs(pool_num) <= 1]), sprintf("%.0f", 100 * pool_num[abs(pool_num) <= 1])))
pool_str <- unique(c(pool_str, gsub(",", "", pool_str)))
text_for_check <- c(ms_body[!grepl("^\\*\\*(Authors|Corresponding)|^#", ms_body)], sp)
pat <- c("OR [0-9.]+", "\\(?[0-9]+\\.[0-9]+[-–][0-9]+\\.[0-9]+\\)?", "P [=<] ?[0-9.]+", "n = [0-9,]+", "[0-9]+\\.[0-9]+%", "[0-9,]+ (surgeries|patients|events|specifications)",
         "(HR|sHR|ratio) [0-9.]+", "[0-9]+\\.[0-9]{2}\\b")
toks <- unique(unlist(lapply(text_for_check, function(l) unlist(regmatches(l, gregexpr(paste(pat, collapse = "|"), l))))))
nums <- unique(unlist(regmatches(toks, gregexpr("[0-9][0-9,]*\\.?[0-9]*", toks))))
nums <- nums[!grepl("^0?\\.?$", nums)]
wl <- if (file.exists("R14_number_whitelist.csv")) fread("R14_number_whitelist.csv", colClasses = "character") else data.table(number = character(), reason = character())
unmatched <- setdiff(nums[!(gsub(",", "", nums) %in% pool_str | nums %in% pool_str)], wl$number)
fwrite(data.table(number = nums, in_results = nums %in% pool_str | gsub(",", "", nums) %in% pool_str, whitelisted = nums %in% wl$number),
       file.path(OUT_DIR, "tables", "R14_number_check.csv"))
chk("V8", "manuscript.md 与 supplement.md 中的统计数字都能在结果文件中找到", length(unmatched) == 0,
    sprintf("检查 %d 个数字；对不上 %d 个%s", length(nums), length(unmatched), if (length(unmatched)) paste0("：", paste(head(unmatched, 40), collapse = ", ")) else ""))

# ---------- V8b 稿件全部数字（含补充分析）在结果文件中查找（U19，2026-10-16；只追加） ----------
# 范围同上（R0 输出 + 补充分析结果文件）；取数模式比 V8 宽：全部小数、千分位整数、百分数、「n = 」与「… events / patients / surgeries / specifications / replicates /
# scenarios / resamples」前的计数。先去掉网址、DOI、日期与时刻、提交号、版本号、方案节号、表图与补充材料编号与文献上标。
# 匹配：结果文件中原样出现（literal），或为结果文件数值按 0–4 位小数（及比例 × 100）四舍五入后的写法（rounded）。
# 不来自本研究结果文件的数字（例如引言中引用文献的样本量）逐条列在 U19_number_whitelist.md 并写明理由。对照表：output_safe/U19_number_check.csv
v8b_txt <- unlist(lapply(pool_files, function(f) readLines(f, encoding = "UTF-8", warn = FALSE)))
v8b_lit <- unique(gsub(",", "", unlist(regmatches(v8b_txt, gregexpr("[0-9][0-9,]*\\.?[0-9]*", v8b_txt)))))
v8b_num <- suppressWarnings(as.numeric(v8b_lit)); v8b_num <- unique(v8b_num[!is.na(v8b_num)])
v8b_rnd <- unique(c(unlist(lapply(0:4, function(d) sprintf(paste0("%.", d, "f"), v8b_num))),
                    unlist(lapply(0:2, function(d) sprintf(paste0("%.", d, "f"), 100 * v8b_num[v8b_num <= 1])))))
v8b_clean <- function(l) { l <- gsub("https?://[^ );]+", " ", l); l <- gsub("doi:[^ ;)]+", " ", l); l <- gsub("<sup>[^<]*</sup>", " ", l)
  l <- gsub("[0-9]{4}-[0-9]{2}-[0-9]{2}( [0-9]{2}:[0-9]{2})?", " ", l); l <- gsub("\\b[0-9]{1,2}:[0-9]{2}\\b", " ", l)
  l <- gsub("R 4\\.6\\.1|1e-[0-9]+|version [0-9]\\.[0-9]|v[0-9]\\.[0-9]|1\\.0\\.0|§[0-9]+[a-z]?(\\.[0-9]+)?|CC BY 4\\.0|4\\.0 International", " ", l)
  l <- gsub("(Supplementary )?(Material|Table|Figure)s? S?[0-9]+[a-z]?", " ", l); gsub("\\b[0-9a-f]{7}\\b", " ", l) }
v8b_src <- c(ms_body[!grepl("^\\*\\*(Authors|Corresponding)|^#", ms_body)], sp)
v8b_pat <- "[0-9][0-9,]*\\.[0-9]+|[0-9]{1,3}(,[0-9]{3})+|[0-9]+(\\.[0-9]+)?%|n = [0-9,]+|[0-9][0-9,]* (surgeries|patients|events|specifications|replicates|scenarios|resamples)"
v8b_tok <- regmatches(v8b_clean(v8b_src), gregexpr(v8b_pat, v8b_clean(v8b_src)))
V8B <- rbindlist(lapply(seq_along(v8b_tok), function(i) if (length(v8b_tok[[i]])) data.table(line = i, tok = v8b_tok[[i]])))
V8B[, number := gsub(",", "", regmatches(tok, regexpr("[0-9][0-9,]*\\.?[0-9]*", tok)))]
v8b_wl <- if (file.exists("U19_number_whitelist.md")) trimws(vapply(strsplit(grep("^\\| [0-9]", readLines("U19_number_whitelist.md", encoding = "UTF-8"), value = TRUE), "\\|"), `[`, "", 2)) else character()
V8B[, match := fifelse(number %in% gsub(",", "", v8b_wl), "whitelist", fifelse(number %in% v8b_lit, "literal", fifelse(number %in% v8b_rnd, "rounded", "none")))]
V8B[, context := mapply(function(i, n) { l <- v8b_src[i]; p <- regexpr(n, gsub(",", "", l), fixed = TRUE); substr(gsub(",", "", l), max(1, p - 60), p + 30) }, line, number)]
fwrite(unique(V8B[, .(number, match, context)], by = c("number", "match")), file.path(OUT_DIR, "U19_number_check.csv"))
v8b_bad <- unique(V8B[match == "none"]$number)
chk("V8b", "manuscript.md 与 supplement.md 中的全部数字（含补充分析）都能在 R0 或补充分析结果文件中找到（U19）", length(v8b_bad) == 0,
    sprintf("数字 %d 个（不重复）：原样 %d、四舍五入 %d、白名单 %d、对不上 %d%s", uniqueN(V8B$number), uniqueN(V8B[match == "literal"]$number),
            uniqueN(V8B[match == "rounded"]$number), uniqueN(V8B[match == "whitelist"]$number), length(v8b_bad),
            if (length(v8b_bad)) paste0("：", paste(head(v8b_bad, 40), collapse = ", ")) else ""))

# ---------- V9 禁用词与占位符 ----------
# 「first」只禁止优先权或作者式用法（first study / to / time / report / author 等）；序数用法（如 Figure 2 图注中的 the first, darker bar）不算
banned <- c("pre-regist", "\\bfirst (study|studies|to|time|report|author|investigation|analysis|evidence|demonstrat)", "\\bthe first\\b(?!, darker bar)",
            "novel association", "2018", "2023", "COVID", "pandemic", "\\[VERIFY")
# 2026-10-16（U19；校验脚本只追加，上面的定义保留不动）：草稿逐字并入后有两类正当用法，规则相应收窄：
#   pre-regist：否定式（"was not pre-registered"）允许；是否把 R0 称为预注册改由 V9c 按句检查（U19 指令第 7.2 条）
#   the first：序数用法（"the first 15 / 30 minutes"、草稿原文 "the first Module E run"）允许；优先权式用法仍由上一条与 "first study…" 规则禁止
banned[banned == "pre-regist"] <- "(?<!not )pre-regist"
banned[banned == "\\bthe first\\b(?!, darker bar)"] <- "\\bthe first\\b(?!, darker bar| [0-9]+\\b| Module E run)"
# 2026-10-21（U25a；校验脚本只追加，上面的定义保留不动）：v3 新增文字中的序数用法 "the first (vasopressor) dose"、"the first indicator's"、"the first start of the day" 允许
banned[banned == "\\bthe first\\b(?!, darker bar| [0-9]+\\b| Module E run)"] <- "\\bthe first\\b(?!, darker bar| [0-9]+\\b| Module E run| (vasopressor )?dose\\b| indicator's\\b| start of the day\\b)"
# 2026-10-24（U25d；Claude 对 U25c 待决定 2 的决定 (a)；校验脚本只追加，上面的定义与检查保留不动）：V9a、V9c 不检查 supplement_v4.md 的 S1.2
#   （原样收录的偏离记录全文，与 deviations.md 一样不受 V9 约束）；S10 的「The first run」（序数用法）与 32 位十六进制的 MD5 值单独豁免；其余文本照常检查。
#   只在 V9a、V9c 两处换用过滤后的补充材料文本，两项检查之后恢复 sp_all，V9b 与其他检查不受影响
v9_sp_u25d <- function() unlist(lapply(list.files(MS, "^supplement.*\\.md$", full.names = TRUE), function(f) {
  y <- readLines(f, encoding = "UTF-8", warn = FALSE)
  if (basename(f) == "supplement_v4.md") { a <- which(y == "### S1.2 Complete deviation log"); b <- which(grepl("^## S2\\. ", y)); stopifnot(length(a) == 1, length(b) == 1, a < b); y <- y[-(a:(b - 1))]
    y <- sub("The first run, U27 r1", "The run, U27 r1", y, fixed = TRUE) }
  gsub("(?<![0-9a-f])[0-9a-f]{32}(?![0-9a-f])", "<MD5>", y, perl = TRUE) }))
# 2026-10-24（U25e；校验脚本只追加，上面的定义与检查保留不动）：supplement_v5.md 的 S9 由 v4 的 S10 原样移来，同样有「The first run, U27 r1」（序数用法），
#   这里给它加同一处豁免；v5 的偏离记录全文在 online_archive_v5.md（文件名不以 supplement 开头，本来就不在 V9 的范围内）。
#   S8.10 原样收入登记方案附录 A，其中「keep the first eligible operation」也是序数用法，一并豁免（U32 第 1 项之 8）
v9_sp_u25d_v4 <- v9_sp_u25d
v9_sp_u25d <- function() sub("keep the first eligible operation", "keep the eligible operation", sub("The first run, U27 r1", "The run, U27 r1", v9_sp_u25d_v4(), fixed = TRUE), fixed = TRUE)
# 2026-10-26（U36；校验脚本只追加，上面的定义与检查保留不动）：supplement_v8.md 的 Figure S12.1a 图注照录 v7 正文图 3 的图注，
#   其中「at the first window start」是序数用法（五个窗口起点中的第一个；正文 v7 中同一句未受 V9 约束），一并豁免
v9_sp_u25d_v7 <- v9_sp_u25d
v9_sp_u25d <- function() gsub("at the first window start", "at the window start", v9_sp_u25d_v7(), fixed = TRUE)
# 2026-11-02（U46 / R18；校验脚本只追加，上面的定义与检查保留不动）：supplement_v9.md 中 R18 英文文本 T1、T2 的四处「first」都是序数用法
#   （第一个结果的生成时间；监测期从第一个到最后一个动脉读数；监测期起于第一个动脉读数；第一个与最后一个读数的位置），不是「首次研究」之类的说法，一并豁免
v9_sp_u25d_v8c <- v9_sp_u25d
v9_sp_u25d <- function() { x <- v9_sp_u25d_v8c()
  for (s in c("the first result was produced at 19:25", "from the first to the last arterial reading", "starts at the first arterial reading", "the position of the first and last readings"))
    x <- gsub(s, sub("first ", "", s, fixed = TRUE), x, fixed = TRUE)
  x }
# 2026-11-03（U49 / R19；校验脚本只追加，上面的定义与检查保留不动）：supplement_v10.md 的 S2.8 按 R19 S8 逐字改为「before the first formal run」
#   （两次正式运行中的第一次，序数用法；替换的正是上面豁免过的「the first result was produced at 19:25」），一并豁免
v9_sp_u25d_v9b <- v9_sp_u25d
v9_sp_u25d <- function() gsub("before the first formal run", "before the formal run", v9_sp_u25d_v9b(), fixed = TRUE)
# 2026-11-07（U66 / R25；校验脚本只追加，上面的定义与检查保留不动）：supplement_v16.md 的 S11.9 由 U65 精确数版插入（R25 第 4 步；补充 01 的 E1–E5 之外逐字不变），
#   其中「its window starts at the first valid reading at or after the later of anesthesia start and room entry」是序数用法（规格时间窗起于其后第一个有效读数），
#   不是「首次研究」之类的说法，一并豁免（同 U46、U49 的做法；S12.0b 表题的「at the first window start」已由 U36 的豁免覆盖）
v9_sp_u25d_v16 <- v9_sp_u25d
v9_sp_u25d <- function() gsub("starts at the first valid reading", "starts at the valid reading", v9_sp_u25d_v16(), fixed = TRUE)
# 2026-11-08（U69 / R26；校验脚本只追加，上面的定义与检查保留不动）：supplement_v17.md 的 S11.10 由 U67 精确数版插入（R26 第 S6 节；E1–E4 之外逐字不变），
#   其中「kept the first eligible operation per patient」与「the first-operation-per-patient step」是序数用法（每位病人的第一台合格手术），
#   不是「首次研究」之类的说法，一并豁免（同 U46、U49、U66 的做法；登记方案附录 A 中的「keep the first eligible operation」已由 U32 的豁免覆盖）
v9_sp_u25d_v17 <- v9_sp_u25d
v9_sp_u25d <- function() gsub("the first-operation-per-patient step", "the operation-per-patient step", gsub("kept the first eligible operation", "kept the eligible operation", v9_sp_u25d_v17(), fixed = TRUE), fixed = TRUE)
# 2026-11-15（U72 / v18 试组装补充 02 第一节 2；校验脚本只追加，上面的定义与检查保留不动）：supplement_v18pre.md 中「the first author」「the first author's」是作者角色的用法，
#   不是「the first study」一类的新颖性说法（禁用词针对的是后者），一并豁免（Claude 的决定，补充 02 第一节 2 (i)）。同一角色、不带冠词的「first author's statement」
#   （S2.8 改写记录段 2 处，照 A14 合并稿 A14.0 原文）也按作者角色处理——Claude 于补充 04 确认（第一节：豁免只认这一个完整写法）；其他「first …」照旧检查
v9_sp_u25d_v18 <- v9_sp_u25d
v9_sp_u25d <- function() gsub("first author's statement", "author's statement", gsub("\\b([Tt])he first author\\b", "\\1he author", v9_sp_u25d_v18(), perl = TRUE), fixed = TRUE)
sp_all_keep_u25d <- sp_all; sp_all <- v9_sp_u25d()   # U25d：V9a 用过滤后的文本
body_sp <- c(ms_body, sp_all)
hits <- unlist(lapply(banned, function(b) { h <- grep(b, body_sp, ignore.case = TRUE, perl = TRUE); if (length(h)) paste0(b, "（", length(h), " 行）") }))
chk("V9a", "正文与补充材料（参考文献表除外）不含 pre-regist / first / novel association / 2018 / 2023 / COVID / pandemic / [VERIFY]",
    length(hits) == 0, if (length(hits)) paste(hits, collapse = "; ") else "")
sp_all <- sp_all_keep_u25d   # U25d：恢复
decl <- grep("^## Declarations", ms_body); decl_end <- grep("^## Figure legends", ms_body)
tbc <- grep("\\[待确认", c(ms_body, sp_all))
in_decl <- tbc %in% c(seq(decl, decl_end - 1), grep("^\\*\\*(Authors|Corresponding author):", ms_body))
chk("V9b", "[待确认] 只出现在声明部分（及标题页作者信息）", all(in_decl), sprintf("共 %d 处", length(tbc)))
w("    [待确认] 清单：")
for (l in c(ms_body, sp_all)[tbc]) for (m in regmatches(l, gregexpr("\\[待确认[^]]*\\]", l))[[1]]) w("      - ", m)

# ---------- V9c R0 主分析不称预注册（U19，2026-10-16；只追加） ----------
# U19 指令第 7.2 条：正文与补充材料（参考文献表除外）中，同一句同时出现 primary analysis 与 preregist 为失败；描述 OSF 登记的句子允许。
# 字面规则会把否定句判为失败（现稿与草稿共 3 句："not public preregistration"、"was not pre-registered"），因此先去掉否定式
# "not [public ]pre[-]regist…" 再判断；"primary analysis" 同时匹配 "primary MOVER analysis"。否定句的句数照实报告
sp_all <- v9_sp_u25d()   # U25d：V9c 用过滤后的文本
v9c_s <- unlist(strsplit(paste(c(ms_body, sp_all), collapse = " "), "(?<=[.!?])\\s+(?=[A-Z])", perl = TRUE))
v9c_neg <- "\\bnot (public |been )?pre-?regist[a-z]*"
v9c_pa <- grepl("primary (MOVER )?analysis", v9c_s, ignore.case = TRUE)
v9c_hit <- v9c_s[v9c_pa & grepl("pre-?regist", gsub(v9c_neg, " ", v9c_s, ignore.case = TRUE), ignore.case = TRUE)]
chk("V9c", "没有把 R0 主分析称为预注册的句子（同一句含 primary analysis 与 preregist；否定式除外）", length(v9c_hit) == 0,
    sprintf("含 primary analysis 且含否定式 not … preregist 的句子 %d 句（允许）；违规 %d 句%s", sum(v9c_pa & grepl(v9c_neg, v9c_s, ignore.case = TRUE)), length(v9c_hit),
            if (length(v9c_hit)) paste0("：", paste(substr(v9c_hit, 1, 80), collapse = " | ")) else ""))
sp_all <- sp_all_keep_u25d   # U25d：恢复

# ---------- V10 参考文献 ----------
refs <- ms_refs[grepl("^[0-9]+\\. ", ms_refs)]
nref <- length(refs)
has_id <- grepl("doi:|PMID", refs)
# 2026-10-21（U25a；校验脚本只追加）：v3 新增的网页文献（质量指标规格页、学会通讯）没有 DOI 或 PMID，有网址即视为可查；逐条列在输出中
web_ref <- !has_id & grepl("https?://", refs); has_id <- has_id | web_ref
cits <- unlist(regmatches(ms_body, gregexpr("<sup>[-0-9, ]+</sup>", ms_body)))
expand <- function(s) unlist(lapply(strsplit(gsub("<sup>|</sup>", "", s), ",")[[1]], function(p) {
  p <- trimws(p); if (grepl("-", p)) { r <- as.integer(strsplit(p, "-")[[1]]); seq(r[1], r[2]) } else as.integer(p) }))
cited <- sort(unique(unlist(lapply(cits, expand))))
chk("V10a", "每条参考文献都有 DOI 或 PMID", all(has_id), sprintf("%d 条；缺：%s", nref, paste(which(!has_id), collapse = ",")))
w("    V10a 补充（U25a）：没有 DOI／PMID、以网址为准的网页文献：", if (any(web_ref)) paste(which(web_ref), collapse = ",") else "无")
chk("V10b", "正文引用编号与文献表一一对应（无缺失、无多余）", identical(cited, seq_len(nref)),
    sprintf("文献 %d 条；被引用 %d 个；未被引用：%s；超出范围：%s", nref, length(cited), paste(setdiff(seq_len(nref), cited), collapse = ","), paste(setdiff(cited, seq_len(nref)), collapse = ",")))
first_cit <- unlist(lapply(cits, expand)); first_cit <- first_cit[!duplicated(first_cit)]
chk("V10c", "文献按首次引用顺序编号", identical(first_cit, seq_len(nref)))

# ---------- V11 post hoc 标记与时间顺序 ----------
# run_history.tsv（git 跟踪）记录每个 post hoc 分析的「运行前登记」commit 与首次运行时间
ph <- fread("run_history.tsv", sep = "\t", colClasses = "character")   # 时间按文本读入，避免 fread 自动按 UTC 解析
ph[, file := sub("#.*$", "", script)]
est_of <- c("R4_cohort_audit.R" = "tables/R4_estimates.csv", "R5b_exposure_posthoc.R" = "tables/R5b_estimates.csv", "R6_confounding.R" = "tables/R6_estimates.csv",
            "R7b_missingness_posthoc.R" = "tables/R7b_estimates.csv", "R8_outcomes.R" = "tables/R8_estimates.csv", "R9_spec_curve.R" = "tables/R9_speccurve_summary.csv",
            "R10_other.R" = "tables/R10_validate.csv")
ph[, code_mark := vapply(file, function(f) file.exists(f) && any(grepl("post hoc", readLines(f, n = 15, warn = FALSE))), logical(1))]
ph[, table_mark := vapply(file, function(f) { x <- rd_safe(est_of[[f]]); if (is.null(x)) return(FALSE); if ("note" %in% names(x)) all(grepl("post hoc", x$note)) else TRUE }, logical(1))]
gs <- function(h, fmt) suppressWarnings(system2("git", c("show", "-s", paste0("--format=", fmt), h), stdout = TRUE, stderr = FALSE))[1]
ph[, dev_time := as.POSIXct(vapply(dev_commit, gs, character(1), fmt = "%ci"), format = "%Y-%m-%d %H:%M:%S", tz = "")]
ph[, dev_msg_ok := grepl("before run", vapply(dev_commit, gs, character(1), fmt = "%s"))]
ph[, first_run_t := as.POSIXct(first_run, format = "%Y-%m-%d %H:%M:%S", tz = "")]
ph[, order_ok := !is.na(dev_time) & !is.na(first_run_t) & dev_time <= first_run_t]
dev_txt <- readLines("deviations.md", encoding = "UTF-8", warn = FALSE)
for (i in seq_len(nrow(ph))) chk(sprintf("V11.%d", i), sprintf("post hoc：%s 代码与结果表有 post hoc 标记，deviations 登记 commit 早于首次运行", ph$script[i]),
                                 ph$code_mark[i] && ph$table_mark[i] && ph$order_ok[i] && ph$dev_msg_ok[i],
                                 sprintf("代码 %s；表 %s；登记 %s %s ≤ 首次运行 %s", ph$code_mark[i], ph$table_mark[i], ph$dev_commit[i],
                                         format(ph$dev_time[i], "%H:%M:%S"), format(ph$first_run_t[i], "%H:%M:%S")))
chk("V11.dev", "deviations.md 中 post hoc 条目带「post hoc，投稿前审查时新增」标记", sum(grepl("post hoc，投稿前审查时新增", dev_txt)) >= nrow(ph) - 1,
    sprintf("%d 条", sum(grepl("post hoc，投稿前审查时新增", dev_txt))))
n_ph_s6 <- sum(grepl("\\| Post hoc", sp))
chk("V11.s6", "补充 S6 中有 post hoc 标记的行", n_ph_s6 >= 40, sprintf("%d 行", n_ph_s6))

# ---------- V12 图与 Word 文档（阶段 15） ----------
# 图中数字、图注与文件规格由 R15_figure_check.R 核对；Word 结构与交叉引用由 R15_docx_check.R 核对。
# 这里要求两份核对报告的结论为 PASS，且核对时间晚于被核对的文件（图文件、结果表、正文与 docx），即核对的是当前版本。
mt <- function(f) file.info(f)$mtime
figfiles <- c(file.path("manuscript/figures", c("Figure1_flow.pdf", "Figure1_flow.png")),
              file.path(OUT_DIR, "figures", paste0(rep(c("Figure2_dose_response", "Figure3_forest", "Figure4_spec_curve", "FigureS1_calibration",
                "FigureS2_spec_curve_grouped", "FigureS3_dag", "FigureS4_spline_extension", "FigureS5_posthoc_forest"), each = 2), c(".pdf", ".png"))))
fc <- file.path(OUT_DIR, "R15_figure_check.txt"); dc <- file.path(OUT_DIR, "R15_docx_check.txt")
fc_txt <- if (file.exists(fc)) readLines(fc, encoding = "UTF-8", warn = FALSE) else ""
dc_txt <- if (file.exists(dc)) readLines(dc, encoding = "UTF-8", warn = FALSE) else ""
srcs <- c(figfiles, file.path(OUT_DIR, c("S_spec_details.csv", "tables/R9_speccurve_summary.csv", "tables/05_estimates.csv", "tables/05c_calibration_stats.csv",
          "tables/R15_exposure_bins.csv")), "manuscript/manuscript.md", "manuscript/supplement.md")
chk("V12a", "全部 9 张图的 PDF 与 PNG 存在", all(file.exists(figfiles)), sprintf("%d / %d 个文件", sum(file.exists(figfiles)), length(figfiles)))
chk("V12b", "图的核对（R15_figure_check.txt）结论 PASS，且晚于图文件、结果表与正文",
    any(fc_txt == "结论：PASS") && all(file.exists(srcs)) && mt(fc) >= max(mt(srcs)),
    if (length(fc_txt) > 1) grep("^合计", fc_txt, value = TRUE) else "缺少报告")
docx <- file.path("manuscript", c("manuscript.docx", "supplement.docx"))
chk("V12c", "Word 文档核对（R15_docx_check.txt）结论 PASS，且晚于 docx",
    any(dc_txt == "结论：PASS") && all(file.exists(docx)) && mt(dc) >= max(mt(docx)),
    if (length(dc_txt) > 1) grep("^合计", dc_txt, value = TRUE) else "缺少报告")
chk("V12d", "docx 晚于正文、补充材料与全部图文件（文档由当前版本生成）",
    all(file.exists(docx)) && min(mt(docx)) >= max(mt(c("manuscript/manuscript.md", "manuscript/supplement.md", figfiles))))
# V12e（U19，2026-10-16；只追加）：U19 新增的图（Figure 5、Supplementary Figure S6–S8）存在、PNG 为 300 dpi（S6 为冻结代码原图，不要求），
# docx 晚于这些图，且 Word 核对报告覆盖了新图（图片数：正文 5、补充材料 8）
u19fig <- file.path("manuscript/figures", c("Figure5_moduleF_heatmap.png", "Figure5_moduleF_heatmap.pdf", "FigureS6_moduleE_E3.png", "FigureS7_moduleI_forest.png",
                                            "FigureS7_moduleI_forest.pdf", "FigureS8_moduleF_categories.png", "FigureS8_moduleF_categories.pdf"))
png_dpi <- function(f) { b <- readBin(f, "raw", file.info(f)$size); ph <- grepRaw("pHYs", b); if (!length(ph)) return(NA_real_)
  round(sum(as.integer(b[(ph + 4):(ph + 7)]) * 256^(3:0)) * 0.0254) }
dpi_ok <- all(file.exists(u19fig)) && all(vapply(u19fig[grepl("(Figure5|FigureS[78]).*png$", u19fig)], png_dpi, 0) == 300)
chk("V12e", "U19 新图（Figure 5、S6–S8）存在、新画的 PNG 为 300 dpi，docx 晚于新图，Word 核对含新图（正文 5 张、补充材料 8 张）",
    dpi_ok && all(file.exists(docx)) && min(mt(docx)) >= max(mt(u19fig[file.exists(u19fig)])) &&
      any(grepl("manuscript：图片数 = 5", dc_txt, fixed = TRUE)) && any(grepl("supplement：图片数 = 8", dc_txt, fixed = TRUE)),
    sprintf("%d / %d 个文件；300 dpi：%s", sum(file.exists(u19fig)), length(u19fig), dpi_ok))

# ---------- V13 升级阶段：R0 不变与 U 前缀（UPGRADE_RULES 第 2、4 条；2026-10-11 新增，只增加检查项） ----------
TAG <- "v2-post-review-r1"
# V13a：R0 输出文件（output_safe/、manuscript/，不进 git）与基线清单 R0_output_manifest.md 的 MD5 逐一相同
man <- if (file.exists("R0_output_manifest.md")) readLines("R0_output_manifest.md", encoding = "UTF-8") else character()
man <- grep("^\\| (output_safe|manuscript)/", man, value = TRUE)
mf <- if (length(man)) rbindlist(lapply(strsplit(man, "\\s*\\|\\s*"), function(x) data.table(path = x[2], md5 = x[4]))) else data.table(path = character(), md5 = character())
# 本脚本每次运行都会重写的自身报告（检查表）不属于 R0 数值结果，不参加比对（R14_verify.txt 已不在清单中）
mf <- mf[!path %in% c("output_safe/tables/R14_verify.csv")]
mf[, now := ifelse(file.exists(path), unname(tools::md5sum(path)), NA_character_)]
# 2026-10-12：经用户批准修改的 R0 文件（R0_manifest_amendments.md）。这些文件须满足：基线清单的 MD5 = 记录的原 MD5，且现在的 MD5 = 记录的新 MD5；
# 记录与基线对不上（原 MD5 不符）时仍按基线比对，因而报 FAIL
amd <- if (file.exists("R0_manifest_amendments.md")) grep("^\\| (output_safe|manuscript)/", readLines("R0_manifest_amendments.md", encoding = "UTF-8"), value = TRUE) else character()
amd <- if (length(amd)) rbindlist(lapply(strsplit(amd, "\\s*\\|\\s*"), function(x) data.table(path = x[2], old_md5 = x[3], new_md5 = x[4]))) else data.table(path = character(), old_md5 = character(), new_md5 = character())
mf <- merge(mf, amd, by = "path", all.x = TRUE)
mf[, expect := fifelse(!is.na(new_md5) & md5 == old_md5, new_md5, md5)]
bad <- mf[is.na(now) | now != expect]
chk("V13a", "R0 的全部输出文件（output_safe/、manuscript/）与基线清单的 MD5 相同（R0 数值结果未改变）",
    nrow(mf) > 0 && nrow(bad) == 0, sprintf("%d 个文件（其中经批准修改 %d 个，见 R0_manifest_amendments.md）；不一致或缺失：%s", nrow(mf), sum(mf$expect != mf$md5),
                                            if (nrow(bad)) paste(head(bad$path, 5), collapse = "、") else "无"))
# V13b：tag 时已进 git 的文件：未改动；或属于只追加的文件（deviations.md、.gitignore、config.R、99_verify.R），其 tag 版本的全部行按原顺序仍在
git <- function(...) suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE))
tracked0 <- git("ls-tree", "-r", "--name-only", TAG)
changed <- intersect(git("diff", "--name-only", TAG, "--"), tracked0)
deleted <- tracked0[!file.exists(tracked0)]
APPEND_ONLY <- c("deviations.md", ".gitignore", "config.R", "99_verify.R", "REVISION_LOG.md")   # 2026-10-12：REVISION_LOG.md 按用户要求记录修订，只追加
is_subseq <- function(old, new) { j <- 1; for (l in old) { while (j <= length(new) && new[j] != l) j <- j + 1; if (j > length(new)) return(FALSE); j <- j + 1 }; TRUE }
viol <- c(deleted, setdiff(changed, APPEND_ONLY))
# 2026-10-12：经批准修改的已跟踪 R0 文件（R0_manifest_amendments.md）不算违规，前提是 tag 版本的 MD5 = 记录的原 MD5、现在的 MD5 = 记录的新 MD5
blob_md5 <- function(fn) { tf <- tempfile(); on.exit(unlink(tf)); system2("git", c("cat-file", "blob", paste0(TAG, ":", fn)), stdout = tf, stderr = FALSE); unname(tools::md5sum(tf)) }
for (fn in intersect(viol, amd$path)) {
  a1 <- amd[path == fn][1]
  if (identical(blob_md5(fn), a1$old_md5) && identical(unname(tools::md5sum(fn)), a1$new_md5)) viol <- setdiff(viol, fn)
}
# 2026-10-16（U19；只追加）：core.autocrlf = true 时，CRLF 文本文件在 tag 中以 LF 存储，而基线清单记录的是工作区（CRLF）的 MD5
# （例如 manuscript/_build/*_build.md：tag 原样 MD5 ≠ 基线，检出后的 MD5 = 基线）。对仍判为违规的已登记文件，再用
# git cat-file --filters（tag 版本检出后的形式）的 MD5 与记录的原 MD5 比较；其余条件不变
blob_md5_wt <- function(fn) { tf <- tempfile(); on.exit(unlink(tf)); system2("git", c("cat-file", "--filters", paste0(TAG, ":", fn)), stdout = tf, stderr = FALSE); unname(tools::md5sum(tf)) }
for (fn in intersect(viol, amd$path)) {
  a1 <- amd[path == fn][1]
  if (identical(blob_md5_wt(fn), a1$old_md5) && identical(unname(tools::md5sum(fn)), a1$new_md5)) viol <- setdiff(viol, fn)
}
# 2026-10-21（U25a；只追加）：已登记的修订文件中，R0 基线时工作区的换行形式可能与 tag 的存储形式、检出形式都不同
# （manuscript/supplement_S7_codes.md：基线 MD5 与两种形式都不一致，但当时 git diff 不列此文件，即内容相同、只差换行字节；U25a 恢复输入时
# 用 git checkout 覆盖了工作区原文件，换行字节已无法复原），上面两种 MD5 比较无法认定。对这类文件改为核对：现在的 MD5 = 记录的新 MD5，
# 且 tag 版本的全部行（去掉行尾 \r）按原顺序仍在现文件中（只追加）。改写了原有内容的文件不满足后一条，仍须通过上面的 MD5 比较
for (fn in intersect(viol, amd$path)) {
  a1 <- amd[path == fn][1]
  old <- sub("\r$", "", git("show", paste0(TAG, ":", fn))); new <- sub("\r$", "", readLines(fn, encoding = "UTF-8", warn = FALSE))
  if (identical(unname(tools::md5sum(fn)), a1$new_md5) && is_subseq(old, new)) viol <- setdiff(viol, fn)
}
for (fn in intersect(changed, APPEND_ONLY)) {
  old <- sub("\r$", "", git("show", paste0(TAG, ":", fn))); new <- sub("\r$", "", readLines(fn, encoding = "UTF-8", warn = FALSE))
  if (!is_subseq(old, new)) viol <- c(viol, fn)
}
chk("V13b", "tag 时已进 git 的 R0 文件未被删除或改写（deviations.md、.gitignore、config.R、99_verify.R、REVISION_LOG.md 只追加）", length(viol) == 0,
    sprintf("tag 后改动的 R0 文件：%s；违规：%s", if (length(changed)) paste(changed, collapse = "、") else "无", if (length(viol)) paste(viol, collapse = "、") else "无"))
# V13c：tag 之后新增的脚本（.R / .ps1，含未提交的）都以 U 开头（单元测试为 tests/test_U*）
added <- unique(c(git("diff", "--name-only", "--diff-filter=A", TAG, "--"), git("ls-files", "--others", "--exclude-standard")))
scripts <- added[grepl("\\.(R|ps1)$", added)]
bad_pre <- scripts[!grepl("^U", basename(scripts)) & !grepl("^tests/test_U", scripts)]
bad_pre <- setdiff(bad_pre, "tests/smoke_U44_report.R")   # 2026-11-02（U48，R18b 补充 02 第 1 节第 8 条；只追加）：U44 的冒烟测例（在 tag u44-r1 中，公开代码包 r4 已收入），名称照旧不改，只豁免这一个文件
chk("V13c", "tag 之后新增的脚本都使用 U 前缀", length(bad_pre) == 0,
    sprintf("新增脚本 %d 个；不符合：%s", length(scripts), if (length(bad_pre)) paste(bad_pre, collapse = "、") else "无"))
# V13d：U 系列单元测试全部通过（模块 A 区间引擎、结局保护）
ut <- c("U_moduleA_unit_tests.txt", "U_outcome_guard_tests.txt", "U_retry_tests.txt")   # 2026-10-11 加入重试包装测试
ut_ok <- vapply(ut, function(f) { p <- file.path(OUT_DIR, f); file.exists(p) && any(grepl("失败 0 项", readLines(p, encoding = "UTF-8"))) }, logical(1))
chk("V13d", "U 系列单元测试全部通过（模块 A 引擎、结局保护、重试包装）", all(ut_ok), paste(ut[!ut_ok], collapse = "、"))
# V28a–V28c（U28，2026-10-22；只增加检查项）：OSF v3.0 的代码常量与方案正文一致；U28 的测试全部通过；遮蔽演练两次输出的 SHA-256 相同
local({
  pr <- paste(readLines("protocol/OSF_protocol_v3.0_registration.md", encoding = "UTF-8", warn = FALSE), collapse = "\n"); has <- function(s) grepl(s, pr, fixed = TRUE)
  e <- new.env(); sys.source("R/U28_lib_c1.R", envir = e); sys.source("R/U28_lib_l.R", envir = e); em <- new.env(); sys.source("R/U28_lib_m.R", envir = em)
  lab <- c(CH1 = "CH1 (O1)", CH2 = "CH2 (O1)", CH3a = "CH3a (O2)", CH3b = "CH3b (O3)", O4 = "O4 (secondary)")
  rows <- sprintf("| %s | %s | %.2f (%.2f–%.2f) | %.4f |", lab[e$R0_REF$hyp], e$R0_REF$set, e$R0_REF$or, e$R0_REF$lo, e$R0_REF$hi, e$R0_REF$se)
  src <- paste(readLines("R/U28_lib_c1.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  ok <- c(阈值 = e$EV_FULL == 200 && e$EV_CORE == 45 && has("at least 200 events") && has("45 to 199 events") && has("fewer than 45 events"),
          四大类 = identical(unname(e$BIG4_N), c(577L, 477L, 413L, 223L)) && has("gastrointestinal (colorectal, upper gastrointestinal, hepatopancreatobiliary; 577); urological (cystectomy, nephrectomy or nephroureterectomy, prostatectomy; 477); hysterectomy (413); exenteration, cytoreduction or HIPEC (223)"),
          R0参照表 = nrow(e$R0_REF) == 8 && all(vapply(rows, has, TRUE)) && !is.null(tryCatch(e$r0_ref_load(), error = function(x) NULL)),   # 全精度值四舍五入后与常量表一致
          Holm = e$ALPHA == 0.05 && has("Reject the j-th while P(j) < 0.05 / (k − j + 1).") && grepl("p[o[j]] < ALPHA / (m - j + 1)", src, fixed = TRUE),
          其他 = identical(e$KNOTS, c(1, 15, 73.9)) && has("1, 15 and 73.9 minutes") && e$NBOOT == 2000 && e$LOS_QTYPE == 7 && e$L_MIN_N == 40 && e$L_MIN_EV == 10 &&
            has("at least 40 patients and at least 10 O1 events") && em$CARRY_ENG == 15 && em$CARRY_SPEC == 5 && em$D3_MINOBS == 240)
  chk("V28a", "OSF v3.0：代码常量与方案正文一致（事件阈值 200 / 45、四大类 577 / 477 / 413 / 223、R0 参照常量表 8 行、Holm 严格小于、样条节点、bootstrap 2,000、type 7、L 的报告门槛、沿用 15 / 5、D3 观测 240 秒）",
      all(ok), paste(names(ok)[!ok], collapse = "、"))
  ut28 <- c("U28_m_tests.txt", "U28_c1_tests.txt", "U28_l_tests.txt", "U28_pipeline_tests.txt")
  ok28 <- vapply(ut28, function(f) { p <- file.path(OUT_DIR, "U9_tables", f); file.exists(p) && any(grepl("失败 0 项", readLines(p, encoding = "UTF-8"))) }, logical(1))
  chk("V28b", "U28 的测试全部通过（模块 M、C1 程序检查、模块 L、端到端）", all(ok28), paste(ut28[!ok28], collapse = "、"))
  ds <- file.path(OUT_DIR, "U28_drill_status.txt"); dl <- if (file.exists(ds)) readLines(ds, encoding = "UTF-8") else character()
  chk("V28c", "遮蔽演练：完成，两次输出的 SHA-256 相同（output_safe/U28_drill_status.txt）",
      any(dl == "遮蔽演练：完成 是") && any(dl == "两次输出的 SHA-256 相同：是"), paste(dl, collapse = "；"))
})

# V28d–V28e（U28 登记用文件之后，2026-10-22；只增加检查项）：附录 E 所列文件的 SHA-256 与冻结 tag 中的内容一致、工作区中这些文件未改动；登记用 PDF 与 registration_copy_info.txt 一致
local({
  fe <- "protocol/appendix/Appendix_E.md"; el <- if (file.exists(fe)) readLines(fe, encoding = "UTF-8", warn = FALSE) else character()
  rows <- regmatches(el, regexec("^[|] `([^`]+)` [|] `([0-9a-f]{64})` [|]$", el)); rows <- do.call(rbind, rows[lengths(rows) == 3])
  # 2026-10-22 U28b（作者确认）：冻结 tag 取自附录 E 的「Tag」一行，不再写死 v3-prereal-freeze（重新冻结为 v3-prereal-freeze-r2 之后附录 E 随之重新生成）；其余逻辑不变
  tm <- regmatches(el, regexec("^- [*][*]Tag:[*][*] `([^`]+)`$", el)); tm <- tm[lengths(tm) == 2]; tg <- if (length(tm) == 1) tm[[1]][2] else NA_character_
  okE <- FALSE; detE <- "附录 E 不存在、没有文件表或没有唯一的 Tag 行"
  if (!is.null(rows) && nrow(rows) > 0 && !is.na(tg)) {
    shaT <- vapply(rows[, 2], function(f) { tf <- tempfile(); on.exit(unlink(tf)); system2("git", c("cat-file", "blob", paste0(tg, ":", f)), stdout = tf, stderr = FALSE)
      digest::digest(file = tf, algo = "sha256") }, "")
    same_wt <- system2("git", c("diff", "--quiet", tg, "--", rows[, 2]), stdout = FALSE, stderr = FALSE) == 0
    okE <- all(shaT == rows[, 3]) && same_wt
    detE <- sprintf("tag %s；%d 个文件；哈希不符 %d 个；工作区与冻结 tag %s", tg, nrow(rows), sum(shaT != rows[, 3]), if (same_wt) "相同" else "不同") }
  chk("V28d", "附录 E：所列文件的 SHA-256 与附录 E 所写的冻结 tag 中的内容一致，工作区中这些文件未改动", okE, detE)
  fi <- "protocol/registration/registration_copy_info.txt"; fp <- "protocol/registration/OSF_protocol_v3.0_registration_copy.pdf"
  ii <- if (file.exists(fi)) readLines(fi, warn = FALSE) else character()
  okP <- file.exists(fp) && any(ii == paste0("sha256: ", digest::digest(file = fp, algo = "sha256")))
  chk("V28e", "登记用 PDF 的 SHA-256 与 registration_copy_info.txt 一致", okP, paste(ii[grepl("^(pages|sha256): ", ii)], collapse = "；"))
})

# V28f（U28b，2026-10-22；作者确认后新增）：重新冻结只改了方案文字——第一次冻结时附录 E（tag v3-registration-copy-r2 中的版本）所列文件中，
#   方案以外的 37 个在 v3-prereal-freeze 与 v3-prereal-freeze-r2 中逐字节相同（git 对象号相同）
local({
  old <- suppressWarnings(system2("git", c("show", "v3-registration-copy-r2:protocol/appendix/Appendix_E.md"), stdout = TRUE, stderr = FALSE))
  fs <- vapply(regmatches(old, regexec("^[|] `([^`]+)` [|] `[0-9a-f]{64}` [|]$", old)), function(m) if (length(m) == 2) m[2] else NA_character_, "")
  fs <- setdiff(fs[!is.na(fs)], "protocol/OSF_protocol_v3.0_registration.md")
  id <- function(t) vapply(fs, function(f) { r <- suppressWarnings(system2("git", c("rev-parse", paste0(t, ":", f)), stdout = TRUE, stderr = FALSE)); if (length(r) == 1) r else NA_character_ }, "")
  a <- id("v3-prereal-freeze"); b <- id("v3-prereal-freeze-r2")
  chk("V28f", "重新冻结只改了方案文字：第一次冻结的附录 E 所列文件中，方案以外的 37 个在 v3-prereal-freeze 与 v3-prereal-freeze-r2 中逐字节相同",
      length(fs) == 37 && !anyNA(a) && !anyNA(b) && all(a == b), sprintf("%d 个文件；不同 %d 个；缺失 %d 个", length(fs), sum(a != b, na.rm = TRUE), sum(is.na(a) | is.na(b))))
})

# ---------- V8c–V8e 稿件 v4 的数字与补充编号（U25b，2026-10-23；只追加） ----------
# 核对由 R/U25b_number_check.R（V8c）、R/U25b_v8d_check.R（V8d，table1 与 figures 两个进程）与 R/U25b_v8e_check.R（V8e）完成；
# 这里要求各报告的结论为 PASS，且报告末尾记录的被核对文件 MD5 与当前文件相同（即核对的是当前版本）
local({
  rep_ok <- function(f) { x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
    m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]
    md_ok <- length(m) > 0 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
    list(x = x, ok = any(x == "结论：PASS") && md_ok, md_ok = md_ok, sum = if (length(x)) grep("^合计", x, value = TRUE)[1] else "缺少报告") }
  a <- rep_ok(file.path(OUT_DIR, "U25b_number_check.txt")); nc <- rd_safe("U25b_number_check.csv")
  chk("V8c", "稿件 v4 正文（含摘要、要点、Table 2）的每个数字都对应到结果文件的一格，对不上 0 个（U25b_number_check），且核对的是当前版本",
      a$ok && any(a$x == "对不上的个数：0") && !is.null(nc) && nrow(nc) > 0 && all(nc$status == "对上"),
      sprintf("数字 %d 个，对上 %d 个；被核对文件 MD5 %s", if (is.null(nc)) 0L else nrow(nc), if (is.null(nc)) 0L else sum(nc$status == "对上"), if (a$md_ok) "与当前相同" else "与当前不同"))
  b1 <- rep_ok(file.path(OUT_DIR, "U25b_v8d_check_table1.txt")); b2 <- rep_ok(file.path(OUT_DIR, "U25b_v8d_check_figures.txt"))
  chk("V8d", "Table 1 与 Figure 1–4 中的数字与结果文件一致（U25b_v8d_check_table1、_figures 结论 PASS），且核对的是当前版本", b1$ok && b2$ok,
      sprintf("Table 1：%s；图：%s", b1$sum, b2$sum))
  e <- rep_ok(file.path(OUT_DIR, "U25b_v8e_check.txt"))
  chk("V8e", "正文引用的补充编号（S1–S12）都存在，内容与正文所述一致（U25b_v8e_check 结论 PASS），且核对的是当前版本", e$ok, e$sum)
})
# V12f（U25b，2026-10-23；只追加）：稿件 v4 的 Word 文档（manuscript_v4.docx、supplement_v4.docx 与 for_review 中带日期的副本）由 R/U25b_docx_check.R
#   按 R15 的方法核对；要求结论 PASS，且报告中记录的 docx 与 md 的 MD5（6 个文件）与当前文件相同
local({
  f <- file.path(OUT_DIR, "U25b_docx_check.txt"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]
  md_ok <- length(m) == 6 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V12f", "稿件 v4 的 Word 文档（正文、补充材料与 for_review 副本）核对结论 PASS（U25b_docx_check），且核对的是当前版本",
      any(x == "结论：PASS") && md_ok, if (length(x)) paste(grep("^(页数|合计)", x, value = TRUE), collapse = "；") else "缺少报告")
})

# V12g、V8f（U25e，2026-10-24；只追加）：在线档案（Supplementary File 2）的 Word 文档由 R/U25e_docx_check.R 核对（output_safe/U25e_docx_check_archive.txt，
#   要求结论 PASS 且记录的 3 个文件 MD5 与当前相同）；v5 英文文件中没有汉字（R/U25e_han_check.R，output_safe/U25e_han_check.txt，同样要求 MD5 与当前相同）
local({
  rd_rep <- function(f) { x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character(); m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]
    list(x = x, n = length(m), md_ok = length(m) > 0 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))) }
  a <- rd_rep(file.path(OUT_DIR, "U25e_docx_check_archive.txt"))
  chk("V12g", "在线档案 online_archive_v5.docx（与 for_review 副本）核对结论 PASS（U25e_docx_check_archive），且核对的是当前版本", any(a$x == "结论：PASS") && a$n == 3 && a$md_ok,
      if (length(a$x)) paste(grep("^(页数|合计)", a$x, value = TRUE), collapse = "；") else "缺少报告")
  h <- rd_rep(file.path(OUT_DIR, "U25e_han_check.txt"))
  chk("V8f", "稿件 v5 的英文文件（补充材料、在线档案、清单与新写的部分）没有汉字；正文只在作者的 [待确认] 占位中有（U25e_han_check），且核对的是当前版本", any(h$x == "结论：PASS") && h$md_ok,
      if (length(h$x)) sprintf("核对文件 %d 个", h$n) else "缺少报告")
})

# V8g（U25g，2026-10-25；只追加）：稿件 v7 的最终一致性检查（R/U25g_consistency.R → output_safe/U25g_consistency.md；指令称「V8f」，V8f 已用于汉字核对，故编号 V8g）：
#   同一结果各处一致、post hoc 标签、残留、术语、U34/U35 的定义与分母、引用、补充材料中的代码路径；要求结论 PASS，且报告记录的 3 个文件 MD5 与当前相同
local({
  f <- file.path(OUT_DIR, "U25g_consistency.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]
  md_ok <- length(m) == 3 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V8g", "稿件 v7 的最终一致性检查（U25g_consistency）结论 PASS，且核对的是当前版本", any(x == "结论：PASS") && md_ok,
      if (length(x)) paste(c(grep("^合计", x, value = TRUE), if (md_ok) "被核对文件 MD5 与当前相同" else "被核对文件 MD5 与当前不同"), collapse = "；") else "缺少报告")
})

# V36a、V36b（U36，2026-10-26；只追加）：稿件 v8 的新图与 A&A 格式
#   V36a：新 Figure 2 的数字由 R/U36_figures.R 从结果文件读出，与指令第 1 节列出的数字相同（脚本中断言；报告 output_safe/U36_figure_check.md 晚于 Figure2.png），8 张图的折算字号都不小于 6 pt
#   V36b：正文 docx 不含行号（A&A 作者须知 v8.1 第 7 节），每张表不超过两页（Word 报告），正文的四项字数不超过上限（manuscript/_v8_build/wordcount.txt）
local({
  f <- file.path(OUT_DIR, "U36_figure_check.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  pA <- any(grepl("488 / 322 / 880", x, fixed = TRUE)) && any(grepl("265 / 134 / 331", x, fixed = TRUE)) && any(grepl("475 / 302 / 586", x, fixed = TRUE))
  pB <- any(grepl("12,624 / 6,049 / 31,283 与 11,730 / 6,913 / 31,313", x, fixed = TRUE)) && any(grepl("1,148 / 561 / 1,835 与 941 / 998 / 1,605", x, fixed = TRUE))
  fp <- file.path("manuscript", "figures_v8", "Figure2.png"); newer <- file.exists(fp) && file.exists(f) && file.info(f)$mtime >= file.info(fp)$mtime
  ft <- regmatches(x, regexec("^最小的折算字号：([0-9.]+) pt", x)); ft <- ft[lengths(ft) == 2]; fs_ok <- length(ft) == 1 && as.numeric(ft[[1]][2]) >= 6
  chk("V36a", "新 Figure 2 的数字与指令第 1 节相同（由结果文件读出），报告晚于图；8 张图按最终宽度折算的字号不小于 6 pt", pA && pB && newer && fs_ok,
      if (length(x)) paste(grep("^最小的折算字号", x, value = TRUE), collapse = "") else "缺少报告")
  dx <- file.path("manuscript", "manuscript_v8.docx"); wr <- file.path(OUT_DIR, "U36_docx_word_manuscript_v8.txt"); wc <- file.path("manuscript", "_v8_build", "wordcount.txt")
  xml <- if (file.exists(dx)) { td <- tempfile(); utils::unzip(dx, "word/document.xml", exdir = td); paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = "") } else ""
  w8 <- if (file.exists(wr)) readLines(wr, warn = FALSE) else character(); c8 <- if (file.exists(wc)) readLines(wc, encoding = "UTF-8", warn = FALSE) else character()
  ok_b <- nzchar(xml) && !grepl("<w:lnNumType", xml, fixed = TRUE) && any(grepl("line numbering=0;", w8, fixed = TRUE)) && any(grepl("at most two pages each=True", w8, fixed = TRUE)) &&
    sum(grepl("^(abstract|introduction|discussion|body of text) .*: [0-9,]+ \\(limit [0-9,]+\\) OK$", c8)) == 4 && file.info(wr)$mtime >= file.info(dx)$mtime
  chk("V36b", "正文 docx（v8）没有行号，每张表不超过两页，四项字数不超过上限（400 / 400 / 1,000 / 4,000）", ok_b,
      paste(c(grep("^table pages", w8, value = TRUE), sub("^([a-z]+)[^:]*: ([0-9,]+) \\(limit ([0-9,]+)\\).*$", "\\1 \\2/\\3", grep("^(abstract|introduction|discussion|body of text) ", c8, value = TRUE))), collapse = "；"))
})

# V8h、V37a（U37，2026-10-27；只追加）：补充材料分为核心与档案两层
#   V8h：v8 补充材料的每一行逐字出现在核心补充材料（supplement_v8b.md）或档案 A12 中，例外只限编号或页码的变化；摘要中的数字都能在被移走的原文中找到
#        （R/U37_v8h_check.R → output_safe/U37_v8h_check.md；要求结论 PASS，且记录的 3 个文件 MD5 与当前相同）
#   V37a：核心补充材料的导读已填入页码，且与最终 docx 中由 Word 测得的页码相同（output_safe/U37_docx_pages.txt 晚于 docx）；PDF 有书签
local({
  f <- file.path(OUT_DIR, "U37_v8h_check.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]
  md_ok <- length(m) == 3 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V8h", "补充材料分层的完整性（U37_v8h_check）结论 PASS：v8 的每一行都在核心或档案 A12 中，摘要的数字都在被移走的原文中，且核对的是当前版本", any(x == "结论：PASS") && md_ok,
      if (length(x)) paste(c(grep("^合计", x, value = TRUE), if (md_ok) "被核对文件 MD5 与当前相同" else "被核对文件 MD5 与当前不同"), collapse = "；") else "缺少报告")
  sp <- file.path(MS, "supplement_v8b.md"); dx <- file.path(MS, "supplement_v8b.docx"); pf <- file.path(OUT_DIR, "U37_docx_pages.txt"); pdf <- file.path(MS, "_v8b_build", "supplement_v8b.pdf")
  s <- if (file.exists(sp)) readLines(sp, encoding = "UTF-8", warn = FALSE) else character(); g0 <- which(s == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", s))
  gd <- if (length(g0) == 1 && length(g1) == 1) s[g0:g1] else character()
  P <- if (file.exists(pf)) read.delim(pf, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(t = character(), p = character())
  pg_md <- unlist(regmatches(gd, gregexpr("p[.] [0-9]+", gd)))
  fill_ok <- length(gd) > 0 && !any(grepl("p[.] 000|\\{p:", gd)) && nrow(P) > 0 && all(grepl("^[0-9]+$", P$p)) && all(sprintf("p. %s", P$p) %in% pg_md)
  newer <- file.exists(pf) && file.exists(dx) && file.info(pf)$mtime >= file.info(dx)$mtime
  bm <- if (file.exists(pdf) && requireNamespace("pdftools", quietly = TRUE)) { tc <- pdftools::pdf_toc(pdf); cnt <- function(n) if (is.null(n$children) || !length(n$children)) 0L else length(n$children) + sum(vapply(n$children, cnt, 0L)); cnt(tc) } else 0L
  chk("V37a", "核心补充材料的导读已填入页码，与最终 docx 中由 Word 测得的页码相同；PDF 有书签（各节与小节）", fill_ok && newer && bm > 12,
      sprintf("导读页码 %d 处；Word 测得的目标 %d 个；PDF 书签 %d 个", length(pg_md), nrow(P), bm))
})

# V38a、V38b、V38c（U38a，2026-10-27；只追加）：稿件 v8c
#   V38a：v8b → v8c 的完整性（R/U38_v8h_check.R → output_safe/U38_v8h_check.md）结论 PASS，且核对的是当前版本
#   V38b：v8c 的图按最终宽度的字号：正文图不小于 8 pt，补充材料的图不小于 7 pt（output_safe/U38_figure_check.md 晚于 figures_v8c 的图）
#   V38c：v8c 的三份 docx 都没有行号（A&A 作者须知 v8.1 第 7 节），正文每张表不超过两页，四项字数不超过上限；核心补充材料导读的页码与 Word 测得的相同
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  x <- rdm(file.path(OUT_DIR, "U38_v8h_check.md")); m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]
  md_ok <- length(m) == 3 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V38a", "v8b → v8c 的完整性（U38_v8h_check）结论 PASS：每一行（拼写与逐处修改换算后）都在 v8c 中，新行只有注、S6.3 与登记过的新文字，且核对的是当前版本", any(x == "结论：PASS") && md_ok,
      if (length(x)) paste(c(grep("^合计", x, value = TRUE), if (md_ok) "被核对文件 MD5 与当前相同" else "被核对文件 MD5 与当前不同"), collapse = "；") else "缺少报告")
  f <- file.path(OUT_DIR, "U38_figure_check.md"); y <- rdm(f); figs <- list.files(file.path(MS, "figures_v8c"), "[.]png$", full.names = TRUE)
  newer <- length(figs) == 8 && file.exists(f) && all(file.info(f)$mtime >= file.info(figs)$mtime - 5)
  chk("V38b", "v8c 的图按最终宽度的字号：正文图不小于 8 pt，补充材料的图不小于 7 pt（报告晚于图）", any(y == "字号要求：满足") && newer, paste(grep("^最小的折算字号", y, value = TRUE), collapse = ""))
  xmlnum <- function(d) { if (!file.exists(d)) return(NA); td <- tempfile(); utils::unzip(d, "word/document.xml", exdir = td); grepl("<w:lnNumType", paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""), fixed = TRUE) }
  D <- file.path(MS, paste0(c("manuscript", "supplement", "online_archive"), "_v8c.docx")); ln <- vapply(D, xmlnum, NA)
  W <- lapply(c("manuscript", "supplement", "online_archive"), function(n) rdm(file.path(OUT_DIR, sprintf("U38_docx_word_%s_v8c.txt", n))))
  wc <- rdm(file.path(MS, "_v8c_build", "wordcount.txt")); s <- rdm(file.path(MS, "supplement_v8c.md")); pf <- file.path(OUT_DIR, "U38_docx_pages.txt")
  P <- if (file.exists(pf)) read.delim(pf, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(t = character(), p = character())
  g0 <- which(s == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", s)); gd <- if (length(g0) == 1 && length(g1) == 1) s[g0:g1] else character()
  ok_c <- all(!is.na(ln)) && !any(ln) && all(vapply(W, function(w) any(grepl("line numbering=0;", w, fixed = TRUE)), TRUE)) && any(grepl("at most two pages each=True", W[[1]], fixed = TRUE)) &&
    sum(grepl("^(abstract|introduction|discussion|body of text) .*: [0-9,]+ \\(limit [0-9,]+\\) OK$", wc)) == 4 && nrow(P) > 0 && all(sprintf("p. %s", P$p) %in% unlist(regmatches(gd, gregexpr("p[.] [0-9]+", gd)))) && !any(grepl("p[.] 000", gd))
  chk("V38c", "v8c 的三份 docx 都没有行号；正文每张表不超过两页、四项字数不超过上限；核心补充材料导读的页码与 Word 测得的相同", ok_c,
      paste(c(sprintf("行号：%s", paste(ifelse(ln, "有", "无"), collapse = "/")), grep("^table pages", W[[1]], value = TRUE), sub("^([a-z]+)[^:]*: ([0-9,]+) \\(limit ([0-9,]+)\\).*$", "\\1 \\2/\\3", grep("^(abstract|introduction|discussion|body of text) ", wc, value = TRUE))), collapse = "；"))
})

# V42（U42，2026-10-31；只追加，不改 V28d）：更正 m_segments_d3 之后，附录 E 的冻结文件中只有 R/U28_lib_m.R 改变，且只改了这一个函数
#   (i) 冻结 tag（附录 E 的 Tag 行）中的 R/U28_lib_m.R 仍等于附录 E 的记录；(ii) HEAD 与工作区中的 R/U28_lib_m.R 等于 tag u42-d3fix-code-r1 中的版本；
#   (iii) 两者相比，只有 m_segments_d3 的定义不同（其余顶层语句逐个 deparse 后相同；注释不比较）；(iv) 附录 E 中其余文件在 HEAD 与工作区中都与记录相同
#   V28d 在 U42 后预期不通过（R/U28_lib_m.R 已按 U42 更正），由 V42 代替
local({
  fe <- "protocol/appendix/Appendix_E.md"; el <- if (file.exists(fe)) readLines(fe, encoding = "UTF-8", warn = FALSE) else character()
  rows <- regmatches(el, regexec("^[|] `([^`]+)` [|] `([0-9a-f]{64})` [|]$", el)); rows <- do.call(rbind, rows[lengths(rows) == 3])
  tm <- regmatches(el, regexec("^- [*][*]Tag:[*][*] `([^`]+)`$", el)); tm <- tm[lengths(tm) == 2]; tg <- if (length(tm) == 1) tm[[1]][2] else NA_character_
  blob <- function(ref, f) { tf <- tempfile(); ok <- system2("git", c("cat-file", "blob", paste0(ref, ":", f)), stdout = tf, stderr = FALSE) == 0; if (ok) tf else NA_character_ }
  sha <- function(tf) if (is.na(tf)) NA_character_ else digest::digest(file = tf, algo = "sha256")
  top <- function(tf) { ex <- parse(tf, encoding = "UTF-8", keep.source = FALSE)
    nm <- vapply(ex, function(e) if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]])) as.character(e[[2]]) else "", "")
    setNames(vapply(ex, function(e) paste(deparse(e, width.cutoff = 500L), collapse = "\n"), ""), ifelse(nzchar(nm), nm, paste0(".stmt", seq_along(ex)))) }
  ok42 <- FALSE; det42 <- "附录 E 不存在、没有文件表或没有唯一的 Tag 行"; LIB <- "R/U28_lib_m.R"; FIX <- "u42-d3fix-code-r1"
  if (!is.null(rows) && nrow(rows) > 0 && !is.na(tg) && LIB %in% rows[, 2]) {
    fz <- blob(tg, LIB); fx <- blob(FIX, LIB); hd <- blob("HEAD", LIB)
    k1 <- identical(sha(fz), rows[rows[, 2] == LIB, 3])
    k2 <- !is.na(fx) && identical(sha(hd), sha(fx)) && system2("git", c("diff", "--quiet", FIX, "--", LIB), stdout = FALSE, stderr = FALSE) == 0
    a <- if (!is.na(fz)) top(fz) else character(); b <- if (!is.na(fx)) top(fx) else character()
    dif <- union(setdiff(names(a), names(b)), setdiff(names(b), names(a))); com <- intersect(names(a), names(b)); dif <- c(dif, com[a[com] != b[com]])
    k3 <- length(a) > 0 && identical(sort(unique(dif)), "m_segments_d3")
    oth <- rows[rows[, 2] != LIB, , drop = FALSE]; shaH <- vapply(oth[, 2], function(f) sha(blob("HEAD", f)), "")
    k4 <- all(shaH == oth[, 3]) && system2("git", c("diff", "--quiet", "HEAD", "--", oth[, 2]), stdout = FALSE, stderr = FALSE) == 0
    ok42 <- k1 && k2 && k3 && k4
    det42 <- sprintf("(i) 冻结 tag %s 中的 %s 与附录 E 记录相同：%s；(ii) HEAD 与工作区等于 %s 中的版本：%s；(iii) 定义不同的顶层语句：%s；(iv) 其余 %d 个文件与记录相同、工作区未改动：%s（V28d：U42 后预期不通过，由 V42 代替）",
                     tg, LIB, if (k1) "是" else "否", FIX, if (k2) "是" else "否", if (length(dif)) paste(sort(unique(dif)), collapse = "、") else "无", nrow(oth), if (k4) "是" else "否") }
  chk("V42", "U42 更正后：冻结版本仍在 tag 中且与附录 E 相同；HEAD 的 R/U28_lib_m.R 为 u42-d3fix-code-r1 中的版本，与冻结版本只差 m_segments_d3；附录 E 其余文件不变", ok42, det42)
})

# V46（U46 / R18，2026-11-02；只追加）：稿件 v9
#   V46a（R18 指令第 3 节的 V44）：正文与 S11.8 中 U44 的每个数字与精确数版一致（U46_v44_check 结论 PASS），且核对的是当前版本
#   V46b：v8c → v9 的完整性（U46_v8h_check 结论 PASS：v8c 中不再出现的行都属于登记过的改动），且核对的是当前版本
#   V46c：v9 的图按最终宽度的字号满足要求（报告晚于图）；三份 v9 docx 都没有行号；正文每张表不超过两页；四项字数不超过上限；核心补充材料导读的页码与 Word 测得的相同
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  mdok <- function(x) { m <- regmatches(x, gregexpr("([a-z_0-9]+_v9[.]md)（MD5 ([0-9a-f]{32})）", x)); m <- unique(unlist(m)); if (!length(m)) return(FALSE)
    all(vapply(m, function(z) { f <- file.path(MS, sub("（MD5.*$", "", z)); file.exists(f) && unname(tools::md5sum(f)) == sub("^.*MD5 ([0-9a-f]{32}).*$", "\\1", z) }, TRUE)) }
  x <- rdm(file.path(OUT_DIR, "U46_v44_check.md")); ok_a <- any(startsWith(x, "结论：PASS")) && mdok(x)
  chk("V46a", "V44：正文与 S11.8 中 U44 的每个数字与精确数版一致（U46_v44_check 结论 PASS），且核对的是当前版本", ok_a, paste(grep("^结论", x, value = TRUE), if (mdok(x)) "被核对文件 MD5 与当前相同" else "被核对文件 MD5 与当前不同"))
  x <- rdm(file.path(OUT_DIR, "U46_v8h_check.md")); ok_b <- any(x == "结论：PASS") && mdok(x)
  chk("V46b", "v8c → v9 的完整性（U46_v8h_check）结论 PASS：v8c 中不再逐字出现的行都属于登记过的改动，新行都是登记过的新文字或被改的行，且核对的是当前版本", ok_b,
      paste(grep("^\\| (补充材料|在线档案) \\|", x, value = TRUE), collapse = "；"))
  f <- file.path(OUT_DIR, "U46_figure_check.md"); y <- rdm(f); figs <- list.files(file.path(MS, "figures_v9"), "[.]png$", full.names = TRUE)
  newer <- length(figs) == 8 && file.exists(f) && all(file.info(f)$mtime >= file.info(figs)$mtime - 5)
  xmlnum <- function(d) { if (!file.exists(d)) return(NA); td <- tempfile(); utils::unzip(d, "word/document.xml", exdir = td); grepl("<w:lnNumType", paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""), fixed = TRUE) }
  D <- file.path(MS, paste0(c("manuscript", "supplement", "online_archive"), "_v9.docx")); ln <- vapply(D, xmlnum, NA)
  W <- lapply(c("manuscript", "supplement", "online_archive"), function(n) rdm(file.path(OUT_DIR, sprintf("U46_docx_word_%s_v9.txt", n))))
  wc <- rdm(file.path(MS, "_v9_build", "wordcount.txt")); s <- rdm(file.path(MS, "supplement_v9.md")); pf <- file.path(OUT_DIR, "U46_docx_pages.txt")
  P <- if (file.exists(pf)) read.delim(pf, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(t = character(), p = character())
  g0 <- which(s == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", s)); gd <- if (length(g0) == 1 && length(g1) == 1) s[g0:g1] else character()
  ok_c <- any(y == "字号要求：满足") && newer && all(!is.na(ln)) && !any(ln) && all(vapply(W, function(w) any(grepl("line numbering=0;", w, fixed = TRUE)), TRUE)) && any(grepl("at most two pages each=True", W[[1]], fixed = TRUE)) &&
    sum(grepl("^(abstract|introduction|discussion|body of text) .*: [0-9,]+ \\(limit [0-9,]+\\) OK$", wc)) == 4 && nrow(P) > 0 && all(sprintf("p. %s", P$p) %in% unlist(regmatches(gd, gregexpr("p[.] [0-9]+", gd)))) && !any(grepl("p[.] 000", gd))
  chk("V46c", "v9 的图字号满足要求（报告晚于图）；三份 v9 docx 都没有行号；正文每张表不超过两页、四项字数不超过上限；核心补充材料导读的页码与 Word 测得的相同", ok_c,
      paste(c(sprintf("行号：%s", paste(ifelse(ln, "有", "无"), collapse = "/")), grep("^table pages", W[[1]], value = TRUE), sub("^([a-z]+)[^:]*: ([0-9,]+) \\(limit ([0-9,]+)\\).*$", "\\1 \\2/\\3", grep("^(abstract|introduction|discussion|body of text) ", wc, value = TRUE))), collapse = "；"))
})

# V48（U48 / R18b，2026-11-02；只追加）：稿件 v9b
#   V48a：V44 按 v9b 重跑（U48_v44_check 结论 PASS），且核对的是当前版本；V48b：v9 → v9b 的逐行核对（U48_v8h_check 结论 PASS），且核对的是当前版本
#   V48c：v9b 的三份 docx 与 STROBE / RECORD 清单 docx 都生成两遍、逐个部分相同（读回核对）；三份 v9b docx 都没有行号；正文每张表不超过两页；四项字数不超过上限；导读的页码与 Word 测得的相同
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  mdok <- function(x) { m <- unique(unlist(regmatches(x, gregexpr("([a-z_0-9]+_v9b[.]md)（MD5 ([0-9a-f]{32})）", x)))); if (!length(m)) return(FALSE)
    all(vapply(m, function(z) { f <- file.path(MS, sub("（MD5.*$", "", z)); file.exists(f) && unname(tools::md5sum(f)) == sub("^.*MD5 ([0-9a-f]{32}).*$", "\\1", z) }, TRUE)) }
  x <- rdm(file.path(OUT_DIR, "U48_v44_check.md")); chk("V48a", "V44（稿件 v9b）：正文与 S11.8 中 U44 的每个数字与精确数版一致，且核对的是当前版本", any(startsWith(x, "结论：PASS")) && mdok(x), paste(grep("^结论", x, value = TRUE), collapse = ""))
  x <- rdm(file.path(OUT_DIR, "U48_v8h_check.md")); chk("V48b", "v9 → v9b 的逐行核对（U48_v8h_check）结论 PASS，且核对的是当前版本", any(x == "结论：PASS") && mdok(x), paste(grep("^- ", x, value = TRUE), collapse = "；"))
  rb <- c(rdm(file.path(OUT_DIR, "U48_readback_docx_pass2.md")), rdm(file.path(OUT_DIR, "U48_readback_checklists.md")))
  xmlnum <- function(d) { if (!file.exists(d)) return(NA); td <- tempfile(); utils::unzip(d, "word/document.xml", exdir = td); grepl("<w:lnNumType", paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""), fixed = TRUE) }
  D <- file.path(MS, paste0(c("manuscript", "supplement", "online_archive"), "_v9b.docx")); ln <- vapply(D, xmlnum, NA)
  W <- lapply(c("manuscript", "supplement", "online_archive"), function(n) rdm(file.path(OUT_DIR, sprintf("U48_docx_word_%s_v9b.txt", n))))
  wc <- rdm(file.path(MS, "_v9b_build", "wordcount.txt")); s <- rdm(file.path(MS, "supplement_v9b.md")); pf <- file.path(OUT_DIR, "U48_docx_pages.txt")
  P <- if (file.exists(pf)) read.delim(pf, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(t = character(), p = character())
  g0 <- which(s == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", s)); gd <- if (length(g0) == 1 && length(g1) == 1) s[g0:g1] else character()
  ok_c <- sum(grepl("^结论：PASS", rb)) == 2 && all(!is.na(ln)) && !any(ln) && all(vapply(W, function(w) any(grepl("line numbering=0;", w, fixed = TRUE)), TRUE)) && any(grepl("at most two pages each=True", W[[1]], fixed = TRUE)) &&
    sum(grepl("^(abstract|introduction|discussion|body of text) .*: [0-9,]+ \\(limit [0-9,]+\\) OK$", wc)) == 4 && nrow(P) > 0 && all(sprintf("p. %s", P$p) %in% unlist(regmatches(gd, gregexpr("p[.] [0-9]+", gd)))) && !any(grepl("p[.] 000", gd))
  chk("V48c", "v9b 的 docx 与清单 docx 两遍生成逐个部分相同；三份 v9b docx 都没有行号；正文每张表不超过两页、四项字数不超过上限；导读的页码与 Word 测得的相同", ok_c,
      paste(c(sprintf("读回核对 PASS %d / 2", sum(grepl("^结论：PASS", rb))), sprintf("行号：%s", paste(ifelse(ln, "有", "无"), collapse = "/")), grep("^table pages", W[[1]], value = TRUE),
              sub("^([a-z]+)[^:]*: ([0-9,]+) \\(limit ([0-9,]+)\\).*$", "\\1 \\2/\\3", grep("^(abstract|introduction|discussion|body of text) ", wc, value = TRUE))), collapse = "；"))
})

# V49（U49 / R19，2026-11-03；只追加）：稿件 v10
#   V49a：V44 按 v10 重跑（U49_v44_check 结论 PASS），且核对的是当前版本；V49b：v9b → v10 的逐行核对（U49_v8h_check 结论 PASS），且核对的是当前版本
#   V49c：v10 的三份 docx 都生成两遍、逐个部分相同（每遍的读回核对都 PASS）；三份 v10 docx 都没有行号；正文每张表不超过两页；四项字数不超过上限；导读的页码与 Word 最后量得的相同
#   V49d：figures_v10 的每个文件与 figures_v9 的同名文件 MD5 相同（R19 不改图），补充材料 v10 只引用 figures_v10
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  mdok <- function(x) { m <- unique(unlist(regmatches(x, gregexpr("([a-z_0-9]+_v10[.]md)（MD5 ([0-9a-f]{32})）", x)))); if (!length(m)) return(FALSE)
    all(vapply(m, function(z) { f <- file.path(MS, sub("（MD5.*$", "", z)); file.exists(f) && unname(tools::md5sum(f)) == sub("^.*MD5 ([0-9a-f]{32}).*$", "\\1", z) }, TRUE)) }
  x <- rdm(file.path(OUT_DIR, "U49_v44_check.md")); chk("V49a", "V44（稿件 v10）：正文与 S11.8 中 U44 的每个数字与精确数版一致，且核对的是当前版本", any(startsWith(x, "结论：PASS")) && mdok(x), paste(grep("^结论", x, value = TRUE), collapse = ""))
  x <- rdm(file.path(OUT_DIR, "U49_v8h_check.md")); chk("V49b", "v9b → v10 的逐行核对（U49_v8h_check）结论 PASS，且核对的是当前版本", any(x == "结论：PASS") && mdok(x), paste(grep("^- ", x, value = TRUE), collapse = "；"))
  rf <- list.files(OUT_DIR, pattern = "^U49_readback_docx_pass[0-9]+[.]md$", full.names = TRUE); rb <- unlist(lapply(rf, rdm))
  xmlnum <- function(d) { if (!file.exists(d)) return(NA); td <- tempfile(); utils::unzip(d, "word/document.xml", exdir = td); grepl("<w:lnNumType", paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""), fixed = TRUE) }
  D <- file.path(MS, paste0(c("manuscript", "supplement", "online_archive"), "_v10.docx")); ln <- vapply(D, xmlnum, NA)
  W <- lapply(c("manuscript", "supplement", "online_archive"), function(n) rdm(file.path(OUT_DIR, sprintf("U49_docx_word_%s_v10.txt", n))))
  wc <- rdm(file.path(MS, "_v10_build", "wordcount.txt")); s <- rdm(file.path(MS, "supplement_v10.md")); pf <- file.path(OUT_DIR, "U49_docx_pages.txt")
  P <- if (file.exists(pf)) read.delim(pf, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(t = character(), p = character())
  g0 <- which(s == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", s)); gd <- if (length(g0) == 1 && length(g1) == 1) s[g0:g1] else character()
  ok_c <- length(rf) >= 1 && file.path(OUT_DIR, "U49_readback_docx_pass1.md") %in% rf && sum(grepl("^结论：PASS", rb)) == length(rf) && all(!is.na(ln)) && !any(ln) &&
    all(vapply(W, function(w) any(grepl("line numbering=0;", w, fixed = TRUE)), TRUE)) && any(grepl("at most two pages each=True", W[[1]], fixed = TRUE)) &&
    sum(grepl("^(abstract|introduction|discussion|body of text) .*: [0-9,]+ \\(limit [0-9,]+\\) OK$", wc)) == 4 && nrow(P) > 0 && all(sprintf("p. %s", P$p) %in% unlist(regmatches(gd, gregexpr("p[.] [0-9]+", gd)))) && !any(grepl("p[.] 000", gd))
  chk("V49c", "v10 的 docx 每遍生成两次逐个部分相同；三份 v10 docx 都没有行号；正文每张表不超过两页、四项字数不超过上限；导读的页码与 Word 测得的相同", ok_c,
      paste(c(sprintf("读回核对 PASS %d / %d", sum(grepl("^结论：PASS", rb)), length(rf)), sprintf("行号：%s", paste(ifelse(ln, "有", "无"), collapse = "/")), grep("^table pages", W[[1]], value = TRUE),
              sub("^([a-z]+)[^:]*: ([0-9,]+) \\(limit ([0-9,]+)\\).*$", "\\1 \\2/\\3", grep("^(abstract|introduction|discussion|body of text) ", wc, value = TRUE))), collapse = "；"))
  f9 <- list.files(file.path(MS, "figures_v9")); f10 <- list.files(file.path(MS, "figures_v10"))
  ok_d <- length(f9) > 0 && length(f9) == length(f10) && setequal(f9, f10) && all(unname(tools::md5sum(file.path(MS, "figures_v9", f9))) == unname(tools::md5sum(file.path(MS, "figures_v10", f9)))) &&
    !any(grepl("figures_v9/", s, fixed = TRUE)) && sum(grepl("figures_v10/", s, fixed = TRUE)) == 4
  chk("V49d", "figures_v10 与 figures_v9 逐个文件 MD5 相同（R19 不改图）；补充材料 v10 只引用 figures_v10", ok_d, sprintf("文件 %d / %d", length(f10), length(f9)))
})

# V50（U50 / R20，2026-11-03；只追加）：稿件 v11
#   V50a：V44 按 v11 重跑（U50_v44_check 结论 PASS），且核对的是当前版本；V50b：v10 → v11 的逐行核对（U50_v8h_check 结论 PASS），且核对的是当前版本
#   V50c：v11 的三份 docx 每遍生成两次、逐个部分相同；三份都没有行号；正文每张表不超过两页；四项字数不超过上限（正文主体另按 J4 的 3,950）；导读的页码与 Word 测得的相同
#   V50d：r20 的文献：35 篇编号连续，正文上标第一次出现的顺序为 1–35，Li 为第 21 篇（R20 补充 01 第 2 节）；补充材料 v11 仍只引用 figures_v10（J4 不改图）
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  mdok <- function(x) { m <- unique(unlist(regmatches(x, gregexpr("([a-z_0-9]+_v11[.]md)（MD5 ([0-9a-f]{32})）", x)))); if (!length(m)) return(FALSE)
    all(vapply(m, function(z) { f <- file.path(MS, sub("（MD5.*$", "", z)); file.exists(f) && unname(tools::md5sum(f)) == sub("^.*MD5 ([0-9a-f]{32}).*$", "\\1", z) }, TRUE)) }
  x <- rdm(file.path(OUT_DIR, "U50_v44_check.md")); chk("V50a", "V44（稿件 v11）：正文与 S11.8 中 U44 的每个数字与精确数版一致，且核对的是当前版本", any(startsWith(x, "结论：PASS")) && mdok(x), paste(grep("^结论", x, value = TRUE), collapse = ""))
  x <- rdm(file.path(OUT_DIR, "U50_v8h_check.md")); chk("V50b", "v10 → v11 的逐行核对（U50_v8h_check）结论 PASS，且核对的是当前版本", any(x == "结论：PASS") && mdok(x), paste(grep("^- ", x, value = TRUE), collapse = "；"))
  rf <- list.files(OUT_DIR, pattern = "^U50_readback_docx_pass[0-9]+[.]md$", full.names = TRUE); rb <- unlist(lapply(rf, rdm))
  # 第 1 遍补充材料的一份写坏（rb_pass1_a 的 document.xml 不是完好的 XML），补做读回（R20_summary 第 7 节）：c 与 d、b 与 c 都 PASS 时，第 1 遍按 PASS 计
  rr <- c(rdm(file.path(OUT_DIR, "U50_readback_docx_pass1_rerun_cd.md")), rdm(file.path(OUT_DIR, "U50_readback_docx_pass1_rerun_bc.md")))
  if (sum(grepl("^结论：PASS", rr)) == 2) { k1 <- which(rf == file.path(OUT_DIR, "U50_readback_docx_pass1.md")); if (length(k1) == 1 && !any(grepl("^结论：PASS", rdm(rf[k1])))) rb <- c(rb, "结论：PASS（补做）") }
  xmlnum <- function(d) { if (!file.exists(d)) return(NA); td <- tempfile(); utils::unzip(d, "word/document.xml", exdir = td); grepl("<w:lnNumType", paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""), fixed = TRUE) }
  D <- file.path(MS, paste0(c("manuscript", "supplement", "online_archive"), "_v11.docx")); ln <- vapply(D, xmlnum, NA)
  W <- lapply(c("manuscript", "supplement", "online_archive"), function(n) rdm(file.path(OUT_DIR, sprintf("U50_docx_word_%s_v11.txt", n))))
  wc <- rdm(file.path(MS, "_v11_build", "wordcount.txt")); s <- rdm(file.path(MS, "supplement_v11.md")); pf <- file.path(OUT_DIR, "U50_docx_pages.txt")
  P <- if (file.exists(pf)) read.delim(pf, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(t = character(), p = character())
  g0 <- which(s == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", s)); gd <- if (length(g0) == 1 && length(g1) == 1) s[g0:g1] else character()
  bw <- suppressWarnings(as.integer(sub("^body of text .*: ([0-9]+) \\(limit.*$", "\\1", grep("^body of text ", wc, value = TRUE))))
  ok_c <- length(rf) >= 1 && file.path(OUT_DIR, "U50_readback_docx_pass1.md") %in% rf && sum(grepl("^结论：PASS", rb)) == length(rf) && all(!is.na(ln)) && !any(ln) &&
    all(vapply(W, function(w) any(grepl("line numbering=0;", w, fixed = TRUE)), TRUE)) && any(grepl("at most two pages each=True", W[[1]], fixed = TRUE)) &&
    sum(grepl("^(abstract|introduction|discussion|body of text) .*: [0-9,]+ \\(limit [0-9,]+\\) OK$", wc)) == 4 && length(bw) == 1 && !is.na(bw) && bw <= 3950 &&
    nrow(P) > 0 && all(sprintf("p. %s", P$p) %in% unlist(regmatches(gd, gregexpr("p[.] [0-9]+", gd)))) && !any(grepl("p[.] 000", gd))
  chk("V50c", "v11 的 docx 每遍生成两次逐个部分相同；三份 v11 docx 都没有行号；正文每张表不超过两页、四项字数不超过上限（正文主体 ≤3,950）；导读的页码与 Word 测得的相同", ok_c,
      paste(c(sprintf("读回核对 PASS %d / %d", sum(grepl("^结论：PASS", rb)), length(rf)), sprintf("行号：%s", paste(ifelse(ln, "有", "无"), collapse = "/")), grep("^table pages", W[[1]], value = TRUE),
              sub("^([a-z]+)[^:]*: ([0-9,]+) \\(limit ([0-9,]+)\\).*$", "\\1 \\2/\\3", grep("^(abstract|introduction|discussion|body of text) ", wc, value = TRUE))), collapse = "；"))
  m <- rdm(file.path(MS, "manuscript_v11.md")); r0 <- which(m == "## References"); r1 <- r0 + which(grepl("^## ", m[(r0 + 1):length(m)]))[1]
  rl <- m[seq_along(m) > r0 & seq_along(m) < r1 & grepl("^[0-9]+[.] ", m)]; bd <- m[which(m == "## Abstract"):(which(m == "## Declarations") - 1)]
  tk <- unlist(lapply(gsub("</?sup>", "", unlist(regmatches(bd, gregexpr("<sup>[0-9][0-9,-]*</sup>", bd)))), function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))))
  ok_d <- length(r0) == 1 && identical(as.integer(sub("^([0-9]+)[.] .*$", "\\1", rl)), 1:35) && identical(unique(tk), 1:35) && startsWith(rl[21], "21. Li G, Freundlich RE") &&
    sum(grepl("figures_v10/", s, fixed = TRUE)) == 4 && !any(grepl("figures_v1[1-9]/", s))
  chk("V50d", "r20 的文献 35 篇编号连续、正文上标第一次出现的顺序为 1–35、Li 为第 21 篇；补充材料 v11 只引用 figures_v10（不改图）", ok_d, sprintf("文献 %d 篇；上标第一次出现的顺序：%s", length(rl), paste(unique(tk), collapse = " ")))
})

# V51（U51 / R20b，2026-11-03；只追加）：稿件 v11b（只改补充材料 S1 中 STROBE 16(a)、16(c) 的段号与版本名；R20 补充 02）
#   V51a：V44 按 v11b 重跑（U51_v44_check 结论 PASS），且核对的是当前版本；V51b：v11 → v11b 的逐行核对（U51_v8h_check 结论 PASS），且核对的是当前版本
#   V51c：v11b 的三份 docx 每遍都有两份生成逐个部分相同（不一致时多生成，见 R20b_summary）；三份都没有行号；正文每张表不超过两页；四项字数不超过上限；导读的页码与 Word 测得的相同
#   V51d：清单 v11（STROBE / RECORD docx 与位置表）生成两遍逐个部分相同；补充材料 v11b 的 S1 与新出的 S1 清单逐行相同，Q2 的两格为 paragraphs 1–2
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  mdok <- function(x) { m <- unique(unlist(regmatches(x, gregexpr("([a-z_0-9]+_v11b[.]md)（MD5 ([0-9a-f]{32})）", x)))); if (!length(m)) return(FALSE)
    all(vapply(m, function(z) { f <- file.path(MS, sub("（MD5.*$", "", z)); file.exists(f) && unname(tools::md5sum(f)) == sub("^.*MD5 ([0-9a-f]{32}).*$", "\\1", z) }, TRUE)) }
  x <- rdm(file.path(OUT_DIR, "U51_v44_check.md")); chk("V51a", "V44（稿件 v11b）：正文与 S11.8 中 U44 的每个数字与精确数版一致，且核对的是当前版本", any(startsWith(x, "结论：PASS")) && mdok(x), paste(grep("^结论", x, value = TRUE), collapse = ""))
  x <- rdm(file.path(OUT_DIR, "U51_v8h_check.md")); chk("V51b", "v11 → v11b 的逐行核对（U51_v8h_check）结论 PASS，且核对的是当前版本", any(x == "结论：PASS") && mdok(x), paste(grep("^- ", x, value = TRUE), collapse = "；"))
  fp <- suppressWarnings(as.integer(rdm(file.path(MS, "_v11b_build", "U51_pages_final_pass.txt")))); if (!length(fp) || is.na(fp)) fp <- 0L
  passok <- vapply(seq_len(max(fp, 1L)), function(p) any(vapply(list.files(OUT_DIR, pattern = sprintf("^U51_readback_docx_pass%d(_try[0-9]+_[0-9]+)?[.]md$", p), full.names = TRUE), function(f) any(grepl("^结论：PASS", rdm(f))), TRUE)), TRUE)
  xmlnum <- function(d) { if (!file.exists(d)) return(NA); td <- tempfile(); utils::unzip(d, "word/document.xml", exdir = td); grepl("<w:lnNumType", paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""), fixed = TRUE) }
  D <- file.path(MS, paste0(c("manuscript", "supplement", "online_archive"), "_v11b.docx")); ln <- vapply(D, xmlnum, NA)
  W <- lapply(c("manuscript", "supplement", "online_archive"), function(n) rdm(file.path(OUT_DIR, sprintf("U51_docx_word_%s_v11b.txt", n))))
  wc <- rdm(file.path(MS, "_v11b_build", "wordcount.txt")); s <- rdm(file.path(MS, "supplement_v11b.md")); pf <- file.path(OUT_DIR, "U51_docx_pages.txt")
  P <- if (file.exists(pf)) read.delim(pf, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(t = character(), p = character())
  g0 <- which(s == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", s)); gd <- if (length(g0) == 1 && length(g1) == 1) s[g0:g1] else character()
  ok_c <- fp >= 1 && all(passok) && all(!is.na(ln)) && !any(ln) && all(vapply(W, function(w) any(grepl("line numbering=0;", w, fixed = TRUE)), TRUE)) && any(grepl("at most two pages each=True", W[[1]], fixed = TRUE)) &&
    sum(grepl("^(abstract|introduction|discussion|body of text) .*: [0-9,]+ \\(limit [0-9,]+\\) OK$", wc)) == 4 && nrow(P) > 0 && all(sprintf("p. %s", P$p) %in% unlist(regmatches(gd, gregexpr("p[.] [0-9]+", gd)))) && !any(grepl("p[.] 000", gd))
  chk("V51c", "v11b 的 docx 每遍都有两份生成逐个部分相同；三份 v11b docx 都没有行号；正文每张表不超过两页、四项字数不超过上限；导读的页码与 Word 测得的相同", ok_c,
      paste(c(sprintf("导读页码第 %d 遍收敛；各遍读回 %s", fp, paste(ifelse(passok, "PASS", "FAIL"), collapse = "/")), sprintf("行号：%s", paste(ifelse(ln, "有", "无"), collapse = "/")), grep("^table pages", W[[1]], value = TRUE),
              sub("^([a-z]+)[^:]*: ([0-9,]+) \\(limit ([0-9,]+)\\).*$", "\\1 \\2/\\3", grep("^(abstract|introduction|discussion|body of text) ", wc, value = TRUE))), collapse = "；"))
  CL <- file.path(MS, "checklists", c("STROBE_cohort_v11_completed.docx", "RECORD_v11_completed.docx", "checklist_locations_v11.csv")); rbc <- rdm(file.path(OUT_DIR, "U51_readback_checklists.md"))
  s1 <- if (length(g1) == 1) { b <- which(grepl("^## S2[.] ", s)); s[(g1 + 1):(b - 1)] } else character(); S1N <- gsub("analysed", "analyzed", rdm(file.path(MS, "_supp_parts", "U51_S1_checklist.md")), fixed = TRUE); S1N <- S1N[nzchar(S1N)]   # 补充材料自 v8c 起用美式拼写
  ok_d <- all(file.exists(CL)) && any(grepl("^结论：PASS", rbc)) && length(S1N) > 0 && all(S1N %in% s1) && sum(grepl("Results, Q2, paragraphs 1–2", s1, fixed = TRUE)) == 2 && !any(grepl("Results, Q2, paragraphs 1–3", s1, fixed = TRUE))
  chk("V51d", "清单 v11 生成两遍逐个部分相同；补充材料 v11b 的 S1 与新出的 S1 清单逐行相同，STROBE 16(a)、16(c) 为 Results, Q2, paragraphs 1–2", ok_d, paste(grep("^结论", rbc, value = TRUE), collapse = ""))
})

# V59（U59 / R21，2026-11-04；只追加）：稿件 v12（r21：替换表第 2 版的 20 处；补充材料三处与版本名；在线档案只换文件名）
#   V59a：V44 按 v12 重跑（U59_v44_check 结论 PASS），且核对的是当前版本；V59b：r20 → r21、v11b → v12 的逐行核对（U59_v8h_check 结论 PASS），且核对的是当前版本
#   V59c：v12 的三份 docx 每遍都有两份生成逐个部分相同；三份都没有行号；正文每张表不超过两页；四项字数不超过上限（正文主体 ≤3,950）；导读的页码与 Word 测得的相同
#   V59d：清单 v12 生成两遍逐个部分相同；补充材料 v12 的 S1 与新出的 S1 清单逐行相同，STROBE 16(a)、16(c) 为 Results, Q2, paragraphs 1–2
#   V59e：r21 的组装记录（U59_text：数字多重集合只差「15」−1、「65」+1，段数、U44 三句与 r20 相同，只有替换的行不同）；V8c、V8e、V8g 结论 PASS 且核对的是 v12；语义核对（U59_semantic，补充 01 第 2 节）5 项通过，且核对的是当前的 docx
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  mdok <- function(x) { m <- unique(unlist(regmatches(x, gregexpr("([a-z_0-9]+_v12[.](md|docx))（MD5 ([0-9a-f]{32})）", x)))); if (!length(m)) return(FALSE)
    all(vapply(m, function(z) { f <- file.path(MS, sub("（MD5.*$", "", z)); file.exists(f) && unname(tools::md5sum(f)) == sub("^.*MD5 ([0-9a-f]{32}).*$", "\\1", z) }, TRUE)) }
  curok <- function(x, nm) all(vapply(nm, function(n) { l <- x[grepl(sprintf("^MD5 [0-9a-f]{32} manuscript/%s$", n), x)]; length(l) == 1 && file.exists(file.path(MS, n)) && sub("^MD5 ([0-9a-f]{32}) .*$", "\\1", l) == unname(tools::md5sum(file.path(MS, n))) }, TRUE))
  x <- rdm(file.path(OUT_DIR, "U59_v44_check.md")); chk("V59a", "V44（稿件 v12）：正文与 S11.8 中 U44 的每个数字与精确数版一致，且核对的是当前版本", any(startsWith(x, "结论：PASS")) && mdok(x), paste(grep("^结论", x, value = TRUE), collapse = ""))
  x <- rdm(file.path(OUT_DIR, "U59_v8h_check.md")); chk("V59b", "r20 → r21、v11b → v12 的逐行核对（U59_v8h_check）结论 PASS，且核对的是当前版本", any(x == "结论：PASS") && mdok(x), paste(grep("^- ", x, value = TRUE), collapse = "；"))
  fp <- suppressWarnings(as.integer(rdm(file.path(MS, "_v12_build", "U59_pages_final_pass.txt")))); if (!length(fp) || is.na(fp)) fp <- 0L
  passok <- vapply(seq_len(max(fp, 1L)), function(p) any(vapply(list.files(OUT_DIR, pattern = sprintf("^U59_readback_docx_pass%d(_try[0-9]+_[0-9]+)?[.]md$", p), full.names = TRUE), function(f) any(grepl("^结论：PASS", rdm(f))), TRUE)), TRUE)
  xmlnum <- function(d) { if (!file.exists(d)) return(NA); td <- tempfile(); utils::unzip(d, "word/document.xml", exdir = td); grepl("<w:lnNumType", paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""), fixed = TRUE) }
  D <- file.path(MS, paste0(c("manuscript", "supplement", "online_archive"), "_v12.docx")); ln <- vapply(D, xmlnum, NA)
  W <- lapply(c("manuscript", "supplement", "online_archive"), function(n) rdm(file.path(OUT_DIR, sprintf("U59_docx_word_%s_v12.txt", n))))
  wc <- rdm(file.path(MS, "_v12_build", "wordcount.txt")); s <- rdm(file.path(MS, "supplement_v12.md")); pf <- file.path(OUT_DIR, "U59_docx_pages.txt")
  P <- if (file.exists(pf)) read.delim(pf, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(t = character(), p = character())
  g0 <- which(s == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", s)); gd <- if (length(g0) == 1 && length(g1) == 1) s[g0:g1] else character()
  bw <- suppressWarnings(as.integer(sub("^body of text [^:]*: ([0-9]+) .*$", "\\1", wc[startsWith(wc, "body of text ")])))
  ok_c <- fp >= 1 && all(passok) && all(!is.na(ln)) && !any(ln) && all(vapply(W, function(w) any(grepl("line numbering=0;", w, fixed = TRUE)), TRUE)) && any(grepl("at most two pages each=True", W[[1]], fixed = TRUE)) &&
    sum(grepl("^(abstract|introduction|discussion|body of text) .*: [0-9,]+ \\(limit [0-9,]+\\) OK$", wc)) == 4 && length(bw) == 1 && !is.na(bw) && bw <= 3950 &&
    nrow(P) > 0 && all(sprintf("p. %s", P$p) %in% unlist(regmatches(gd, gregexpr("p[.] [0-9]+", gd)))) && !any(grepl("p[.] 000", gd))
  chk("V59c", "v12 的 docx 每遍都有两份生成逐个部分相同；三份 v12 docx 都没有行号；正文每张表不超过两页、四项字数不超过上限（正文主体 ≤3,950）；导读的页码与 Word 测得的相同", ok_c,
      paste(c(sprintf("导读页码第 %d 遍收敛；各遍读回 %s", fp, paste(ifelse(passok, "PASS", "FAIL"), collapse = "/")), sprintf("行号：%s", paste(ifelse(ln, "有", "无"), collapse = "/")), grep("^table pages", W[[1]], value = TRUE),
              sub("^([a-z]+)[^:]*: ([0-9,]+) \\(limit ([0-9,]+)\\).*$", "\\1 \\2/\\3", grep("^(abstract|introduction|discussion|body of text) ", wc, value = TRUE))), collapse = "；"))
  CL <- file.path(MS, "checklists", c("STROBE_cohort_v12_completed.docx", "RECORD_v12_completed.docx", "checklist_locations_v12.csv")); rbc <- rdm(file.path(OUT_DIR, "U59_readback_checklists.md"))
  s1 <- if (length(g1) == 1) { b <- which(grepl("^## S2[.] ", s)); s[(g1 + 1):(b - 1)] } else character(); S1N <- gsub("analysed", "analyzed", rdm(file.path(MS, "_supp_parts", "U59_S1_checklist.md")), fixed = TRUE); S1N <- S1N[nzchar(S1N)]   # 补充材料自 v8c 起用美式拼写
  ok_d <- all(file.exists(CL)) && any(grepl("^结论：PASS", rbc)) && length(S1N) > 0 && all(S1N %in% s1) && sum(grepl("Results, Q2, paragraphs 1–2", s1, fixed = TRUE)) == 2 && !any(grepl("Results, Q2, paragraphs 1–3", s1, fixed = TRUE)) &&
    any(grepl("draft v12 and to sections of this file", s1, fixed = TRUE))
  chk("V59d", "清单 v12 生成两遍逐个部分相同；补充材料 v12 的 S1 与新出的 S1 清单逐行相同，STROBE 16(a)、16(c) 为 Results, Q2, paragraphs 1–2", ok_d, paste(grep("^结论", rbc, value = TRUE), collapse = ""))
  t <- rdm(file.path(OUT_DIR, "U59_text.md")); r21 <- file.path(MS, "v4_input", "manuscript_v4_draft_r21.md")
  ok_t <- !any(grepl("^[*][*]停下", t)) && any(grepl(sprintf("r21 MD5 %s；manuscript_v12.md MD5 %s", unname(tools::md5sum(r21)), unname(tools::md5sum(file.path(MS, "manuscript_v12.md")))), t, fixed = TRUE)) &&
    any(grepl("符合预期（「15」−1、「65」+1）：是", t, fixed = TRUE)) && any(grepl("各节段数与 r20 相同（21 节）：是", t, fixed = TRUE)) && any(grepl("在 r21 中各恰好一次：是", t, fixed = TRUE)) && any(grepl("没有其他行不同：是", t, fixed = TRUE)) &&
    any(grepl("都不超过上限（400、400、1,000、3,950）", t, fixed = TRUE))
  # 2026-11-04 changed with supervisor authorization (R22b_补充_01): reads frozen _v12 copies because the shared reports are rerun for each draft.
  v8 <- lapply(c(c = "U25b_number_check_v12.txt", e = "U25b_v8e_check_v12.txt", g = "U25g_consistency_v12.md"), function(f) rdm(file.path(OUT_DIR, f)))
  ok_v8 <- any(v8$c == "结论：PASS") && any(v8$e == "结论：PASS") && any(v8$g == "结论：PASS") && curok(v8$c, "manuscript_v12.md") && curok(v8$e, c("manuscript_v12.md", "supplement_v12.md", "online_archive_v12.md")) &&
    curok(v8$g, c("manuscript_v12.md", "supplement_v12.md", "online_archive_v12.md"))
  sm <- rdm(file.path(OUT_DIR, "U59_semantic.md")); ok_s <- any(startsWith(sm, "结论：PASS（5 项中通过 5 项）")) && mdok(sm)
  chk("V59e", "r21 的组装记录（数字多重集合只差「15」−1、「65」+1；段数、U44 三句与 r20 相同；只有替换的行不同；字数不超限）；V8c、V8e、V8g 结论 PASS 且核对的是 v12；语义核对 5 项通过且核对的是当前的 docx", ok_t && ok_v8 && ok_s,
      sprintf("组装记录 %s；V8c/V8e/V8g %s；语义核对 %s", if (ok_t) "符合" else "不符", if (ok_v8) "PASS" else "不符", paste(grep("^结论", sm, value = TRUE), collapse = "")))
})

# V60（U60 / R22b，2026-11-04；只追加）：稿件 v13（正文 r22b：R22 的语言重写与审核的 9 处、文献 21 期号、AI 声明出处；投稿格式的正文 docx；补充材料改版本名与 S2.2；在线档案只换文件名）
#   V60a：V44 按 v13 重跑（U60_v44_check 结论 PASS），且核对的是当前版本；V60b：r22 → r22b → v13、v12 → v13 的逐行核对（U60_v8h_check 结论 PASS），且核对的是当前版本
#   V60c：投稿版 manuscript_v13.docx 的读回核对（U60_submission_check：文字、组装改动、与 Claude 组装的投稿版逐段相同、版式、Word、两次生成）结论 PASS，且核对的是当前的 docx；
#         Word 量得的表页数没有触发停下条件（表 1 连同表注不超过 3 页、表 2 不超过 2 页）
#   V60d：补充材料与在线档案的 docx 每遍都有两份生成逐个部分相同；没有行号；导读的页码与 Word 测得的相同；字数四项不超过上限（正文主体 ≤3,950）；补充材料 S1 与 S1 清单逐行相同（说明一行为 draft v13）
#   V60e：组装记录（U60_text：在 r22 上独立做的 11 处替换与 r22b 相同，字数不超限）；V8c、V8e、V8g 结论 PASS 且核对的是 v13；语义核对 5 项通过且核对的是当前的 docx
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  mdok <- function(x) { m <- unique(unlist(regmatches(x, gregexpr("([a-z_0-9]+_v13[.](md|docx))（MD5 ([0-9a-f]{32})）", x)))); if (!length(m)) return(FALSE)
    all(vapply(m, function(z) { f <- file.path(MS, sub("（MD5.*$", "", z)); file.exists(f) && unname(tools::md5sum(f)) == sub("^.*MD5 ([0-9a-f]{32}).*$", "\\1", z) }, TRUE)) }
  curok <- function(x, nm) all(vapply(nm, function(n) { l <- x[grepl(sprintf("^MD5 [0-9a-f]{32} manuscript/%s$", n), x)]; length(l) == 1 && file.exists(file.path(MS, n)) && sub("^MD5 ([0-9a-f]{32}) .*$", "\\1", l) == unname(tools::md5sum(file.path(MS, n))) }, TRUE))
  x <- rdm(file.path(OUT_DIR, "U60_v44_check.md")); chk("V60a", "V44（稿件 v13）：正文与 S11.8 中 U44 的每个数字与精确数版一致，且核对的是当前版本", any(startsWith(x, "结论：PASS")) && mdok(x), paste(grep("^结论", x, value = TRUE), collapse = ""))
  x <- rdm(file.path(OUT_DIR, "U60_v8h_check.md")); chk("V60b", "r22 → r22b → v13、v12 → v13 的逐行核对（U60_v8h_check）结论 PASS，且核对的是当前版本", any(x == "结论：PASS") && mdok(x), paste(grep("^- ", x, value = TRUE), collapse = "；"))
  x <- rdm(file.path(OUT_DIR, "U60_submission_check.md")); stopw <- any(grepl("停下条件（表 1 >3 页或表 2 >2 页）：**触发**", x, fixed = TRUE))
  chk("V60c", "投稿版 manuscript_v13.docx 的读回核对（U60_submission_check）结论 PASS，且核对的是当前的 docx；Word 量得的表页数没有触发停下条件", any(x == "结论：PASS") && mdok(x) && !stopw && any(grepl("：未触发$", x)),
      paste(grep("^Word 量得的表页数", x, value = TRUE), collapse = ""))
  fp <- suppressWarnings(as.integer(rdm(file.path(MS, "_v13_build", "U60_pages_final_pass.txt")))); if (!length(fp) || is.na(fp)) fp <- 0L
  passok <- vapply(seq_len(max(fp, 1L)), function(p) any(vapply(list.files(OUT_DIR, pattern = sprintf("^U60_readback_docx_pass%d(_try[0-9]+_[0-9]+)?[.]md$", p), full.names = TRUE), function(f) any(grepl("^结论：PASS", rdm(f))), TRUE)), TRUE)
  xmlnum <- function(d) { if (!file.exists(d)) return(NA); td <- tempfile(); utils::unzip(d, "word/document.xml", exdir = td); grepl("<w:lnNumType", paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""), fixed = TRUE) }
  D <- file.path(MS, paste0(c("supplement", "online_archive"), "_v13.docx")); ln <- vapply(D, xmlnum, NA)
  W <- lapply(c("supplement", "online_archive"), function(n) rdm(file.path(OUT_DIR, sprintf("U60_docx_word_%s_v13.txt", n))))
  wc <- rdm(file.path(MS, "_v13_build", "wordcount.txt")); s <- rdm(file.path(MS, "supplement_v13.md")); pf <- file.path(OUT_DIR, "U60_docx_pages.txt")
  P <- if (file.exists(pf)) read.delim(pf, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(t = character(), p = character())
  g0 <- which(s == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", s)); gd <- if (length(g0) == 1 && length(g1) == 1) s[g0:g1] else character()
  bw <- suppressWarnings(as.integer(sub("^body of text [^:]*: ([0-9]+) .*$", "\\1", wc[startsWith(wc, "body of text ")])))
  s1 <- if (length(g1) == 1) { b <- which(grepl("^## S2[.] ", s)); s[(g1 + 1):(b - 1)] } else character()
  S1N <- gsub("analysed", "analyzed", gsub("Locations refer to sections of draft v12 ", "Locations refer to sections of draft v13 ", rdm(file.path(MS, "_supp_parts", "U59_S1_checklist.md")), fixed = TRUE), fixed = TRUE); S1N <- S1N[nzchar(S1N)]   # 补充材料自 v8c 起用美式拼写
  ok_d <- fp >= 1 && all(passok) && all(!is.na(ln)) && !any(ln) && all(vapply(W, function(w) any(grepl("line numbering=0;", w, fixed = TRUE)), TRUE)) &&
    sum(grepl("^(abstract|introduction|discussion|body of text) .*: [0-9,]+ \\(limit [0-9,]+\\) OK$", wc)) == 4 && length(bw) == 1 && !is.na(bw) && bw <= 3950 && grepl("manuscript_v13.md", wc[1], fixed = TRUE) &&
    nrow(P) > 0 && all(sprintf("p. %s", P$p) %in% unlist(regmatches(gd, gregexpr("p[.] [0-9]+", gd)))) && !any(grepl("p[.] 000", gd)) && length(S1N) > 0 && all(S1N %in% s1)
  chk("V60d", "补充材料与在线档案 v13 的 docx 每遍都有两份生成逐个部分相同；没有行号；导读的页码与 Word 测得的相同；字数四项不超过上限（正文主体 ≤3,950）；补充材料 S1 与 S1 清单逐行相同（draft v13）", ok_d,
      paste(c(sprintf("导读页码第 %d 遍收敛；各遍读回 %s", fp, paste(ifelse(passok, "PASS", "FAIL"), collapse = "/")), sprintf("行号：%s", paste(ifelse(ln, "有", "无"), collapse = "/")),
              sub("^([a-z]+)[^:]*: ([0-9,]+) \\(limit ([0-9,]+)\\).*$", "\\1 \\2/\\3", grep("^(abstract|introduction|discussion|body of text) ", wc, value = TRUE))), collapse = "；"))
  t <- rdm(file.path(OUT_DIR, "U60_text.md"))
  ok_t <- !any(grepl("^[*][*]停下", t)) && any(grepl(sprintf("manuscript_v13.md MD5 %s", unname(tools::md5sum(file.path(MS, "manuscript_v13.md")))), t, fixed = TRUE)) &&
    any(grepl("结果与 r22b 逐行相同（第 1 行与字数行，即第 12 行，除外）：是", t, fixed = TRUE)) && any(grepl("都不超过上限（400、400、1,000、3,950）", t, fixed = TRUE))
  # 读 v13 的三份报告另存的副本（U60_v8c_check.txt 等），不读共用的 U25b_number_check.txt 等：共用报告在下一版重跑后就改为下一版（V59e 读共用报告，所以 v13 重跑后它不再通过，见 R22b_待决定.md）
  v8 <- lapply(c(c = "U60_v8c_check.txt", e = "U60_v8e_check.txt", g = "U60_v8g_check.md"), function(f) rdm(file.path(OUT_DIR, f)))
  ok_v8 <- any(v8$c == "结论：PASS") && any(v8$e == "结论：PASS") && any(v8$g == "结论：PASS") && curok(v8$c, "manuscript_v13.md") && curok(v8$e, c("manuscript_v13.md", "supplement_v13.md", "online_archive_v13.md")) &&
    curok(v8$g, c("manuscript_v13.md", "supplement_v13.md", "online_archive_v13.md"))
  sm <- rdm(file.path(OUT_DIR, "U60_semantic.md")); ok_s <- any(startsWith(sm, "结论：PASS（5 项中通过 5 项）")) && mdok(sm)
  chk("V60e", "v13 的组装记录（在 r22 上独立做的 11 处替换与 r22b 相同；字数不超限）；V8c、V8e、V8g 结论 PASS 且核对的是 v13；语义核对 5 项通过且核对的是当前的 docx", ok_t && ok_v8 && ok_s,
      sprintf("组装记录 %s；V8c/V8e/V8g %s；语义核对 %s", if (ok_t) "符合" else "不符", if (ok_v8) "PASS" else "不符", paste(grep("^结论", sm, value = TRUE), collapse = "")))
})

# V61a（U60 / R22b 补充 01 第 3 步，2026-11-04；只追加）：正文 AI 声明末句「Tool names, versions where known, and a record of use are in Supplementary File 2」的指向有核对依据：
#   在线档案 v13 中有标题为「Record of AI tool use」的一节（A14），A14.1 的表中列出四个工具（Claude Code、Claude、Claude Science、ChatGPT）各一行；docx 中有这一节；
#   在线档案 v13 与 v12 相比只多出 A14 及其目录行（U60_v8h_check）；放入 A14 后的在线档案 docx 两次生成逐部分相同（U60_readback_archive_a14），Word 报告晚于 docx
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  s <- rdm(file.path(MS, "online_archive_v13.md")); h <- which(s == "## A14. Record of AI tool use")
  sec <- if (length(h) == 1) { e <- h + which(grepl("^## ", s[(h + 1):length(s)]))[1]; if (is.na(e)) e <- length(s) + 1; s[h:(e - 1)] } else character()
  tools <- c("| Claude Code (Anthropic)", "| Claude (Anthropic; claude.ai)", "| Claude Science (Anthropic)", "| ChatGPT (OpenAI)"); nt <- vapply(tools, function(t) sum(startsWith(sec, t)), 0L)
  ma <- grepl("Tool names, versions where known, and a record of use are in Supplementary File 2.", paste(rdm(file.path(MS, "manuscript_v13.md")), collapse = " "), fixed = TRUE)
  D <- file.path(MS, "online_archive_v13.docx"); dx <- if (file.exists(D)) { td <- tempfile(); utils::unzip(D, "word/document.xml", exdir = td); gsub("<[^>]+>", "", paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = "")) } else ""
  rb <- rdm(file.path(OUT_DIR, "U60_readback_archive_a14.md")); wf <- file.path(OUT_DIR, "U60_docx_word_online_archive_v13.txt"); vh <- rdm(file.path(OUT_DIR, "U60_v8h_check.md"))
  ok <- length(h) == 1 && all(nt == 1) && ma && grepl("A14. Record of AI tool use", dx, fixed = TRUE) && any(grepl("^结论：PASS", rb)) && file.exists(wf) && file.exists(D) && file.info(wf)$mtime > file.info(D)$mtime &&
    any(grepl("只多出 A14 及其两行目录行（v12 的每一行原样保留、顺序不变）：是", vh, fixed = TRUE))
  chk("V61a", "在线档案 v13 有「Record of AI tool use」一节（A14），表中列出 Claude Code、Claude、Claude Science、ChatGPT 四个工具；docx 中有这一节；档案只比 v12 多出 A14 及其目录行；docx 两次生成逐部分相同", ok,
      sprintf("A14 标题 %d 处；四个工具各 %s 行；正文 AI 声明末句 %s；docx 中 %s；读回 %s", length(h), paste(nt, collapse = "/"), if (ma) "在" else "不在", if (grepl("A14. Record of AI tool use", dx, fixed = TRUE)) "有" else "没有", paste(grep("^结论", rb, value = TRUE), collapse = "")))
})

# V62（U62 / R23，2026-11-04；只追加）：稿件 v14（正文 r23：Claude Science 第七批审阅 CS19 的 30 处替换；补充材料的 10 处注改为 *Note.*；在线档案 A14 第 3 版、A2 的 U44 一句）
#   V62a–V62f 为 R23 指令第 7 步规定的检查：
#   V62a：R23_replacements.json 的 30 处新文都在 manuscript_v14.docx 中，原文都不在（D1 新文为空只查原文；R4 新文包含原文，查新文之外；T1、T2 的中文占位按投稿版换成英文占位；W1 只比字数行的四个数）
#   V62b：结果 Q1 中与「6.3–14.6」同句的 kappa 是「0.695–0.835」；摘要中与「6.3–11.6」同句的是「0.740–0.835」（docx）
#   V62c：摘要含「registered after discovery-cohort results were known」；V62d：AI 声明含「made or proposed analytic and process decisions」与「run by Claude Code or by the first author」
#   V62e：图 4 图注含「selected post hoc」；V62f：在线档案 A14 中 Claude Science 一行含「4 November 2026」，A14.2 的表有三行（md 与 docx）
#   V62g–V62k 为 v14 的组装、读回与核对报告（同 V60a–V60e 的写法，读 v14 专用的报告，不读共用报告）：
#   V62g：V44（U62_v44_check）PASS 且核对的是当前版本；V62h：逐行核对（U62_v8h_check：r22b → r23 → v14、v13 → v14、deviations.md）PASS 且核对的是当前版本
#   V62i：投稿版 manuscript_v14.docx 的读回核对（U62_submission_check）PASS，Word 量得的表页数没有触发停下条件
#   V62j：补充材料与在线档案 v14 的 docx 每遍都有两份生成逐部分相同；没有行号；导读的页码与 Word 测得的相同；字数不超过上限；补充材料 S1 与 v14 的 S1 清单相同（draft v14）
#   V62k：组装记录（U62_text：在 r22b 上独立做的 30 处替换与 r23 相同，字数不超限）；V8c、V8e、V8g 结论 PASS 且核对的是 v14（另存的 U62_v8c_check.txt 等）；语义核对 5 项通过且核对的是当前的 docx
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  md5f <- function(f) unname(tools::md5sum(f))
  dtx <- function(d) { if (!file.exists(d)) return(character()); td <- tempfile("v62_"); dir.create(td); utils::unzip(d, "word/document.xml", exdir = td)
    x <- paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""); ch <- strsplit(x, "</w:p>", fixed = TRUE)[[1]]; ch <- ch[-length(ch)]
    p <- vapply(ch, function(s) paste(gsub("<[^>]+>", "", regmatches(s, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", s, perl = TRUE))[[1]]), collapse = ""), "", USE.NAMES = FALSE)
    E <- rbind(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&apos;", "'"), c("&amp;", "&")); for (k in seq_len(nrow(E))) p <- gsub(E[k, 1], E[k, 2], p, fixed = TRUE); chartr("’‘“” ", "''\"\" ", p) }
  nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
  mdq <- function(s) { s <- gsub("<sup>([^<]*)</sup>", "\\1", s); s <- gsub("**", "", s, fixed = TRUE); s <- gsub("*", "", s, fixed = TRUE); s <- gsub("\n+", "\n", s); gsub("(^|\n)- ", "\\1", s) }
  tw <- function(s) gsub("^[\\h\\v]+|[\\h\\v]+$", "", s, perl = TRUE)
  DM <- file.path(MS, "manuscript_v14.docx"); PM <- dtx(DM); JM <- paste(PM, collapse = "\n")
  # ---------- V62a ----------
  FJ <- file.path(MS, "v4_input", "R23_replacements.json"); J <- if (file.exists(FJ) && md5f(FJ) == "60f10eb2b7fba37e84794d9564a7d1c0") jsonlite::fromJSON(FJ) else NULL
  PHT <- rbind(c("[待确认：按 A&A 作者须知 8.1 版分开写经费与利益冲突；没有时分别写 \"Financial Disclosures: None.\" 和 \"Conflicts of interest: None.\"；投稿当天对照作者须知原文核对]",
                 "[Financial disclosures and conflicts of interest, stated separately as in the A&A Instructions for Authors (version 8.1); if none, \"Financial Disclosures: None.\" and \"Conflicts of interest: None.\" Check against the instructions on the day of submission]"),
               c("[待确认：按 A&A 格式逐人写 \"Author Name: This author helped …\"；如另附 CRediT，放在其后]", "[Contribution of each author in the A&A form \"Author Name: This author helped …\"; a CRediT list may follow]"))
  tx <- function(s, id) { for (k in seq_len(nrow(PHT))) s <- gsub(PHT[k, 1], PHT[k, 2], s, fixed = TRUE); if (id == "W1") s <- sub("^Word counts: (abstract .* references [0-9,]+) \\(limits .*$", "\\1", s); chartr("’‘“” ", "''\"\" ", s) }
  a <- if (!is.null(J) && nrow(J) == 30 && length(PM)) t(vapply(seq_len(nrow(J)), function(i) { nw <- tx(mdq(J$new[i]), J$id[i]); ol <- tx(mdq(J$old[i]), J$id[i]); emp <- !nzchar(tw(nw))
    c(new_ok = emp || nocc(JM, nw) >= 1, old_ok = nocc(if (emp) JM else gsub(nw, "\u0001", JM, fixed = TRUE), ol) == 0) }, c(new_ok = TRUE, old_ok = TRUE))) else matrix(FALSE, 1, 2, dimnames = list(NULL, c("new_ok", "old_ok")))
  chk("V62a", "R23 的 30 处新文都在 manuscript_v14.docx 中，原文都不在（D1 只查原文；R4 查新文之外；T1、T2 按投稿版的英文占位；W1 比字数行的四个数）", !is.null(J) && nrow(a) == 30 && all(a),
      sprintf("新文在 %d/30；原文不在 %d/30%s", sum(a[, "new_ok"]), sum(a[, "old_ok"]), if (!is.null(J) && nrow(a) == 30 && !all(a)) paste0("；不符：", paste(J$id[!(a[, 1] & a[, 2])], collapse = "、")) else ""))
  # ---------- V62b ----------
  sec <- function(h0, h1) { a <- which(PM == h0); b <- which(PM == h1); if (length(a) == 1 && length(b) == 1 && b > a) PM[(a + 1):(b - 1)] else character() }
  sents <- function(p) unlist(strsplit(p, "(?<=[.])\\s+(?=[A-Z])", perl = TRUE))
  kap <- function(ss, key) { s <- ss[grepl(key, ss, fixed = TRUE)]; if (length(s) != 1) return(NA_character_); m <- regmatches(s, regexpr("kappa [0-9.]+–[0-9.]+", s)); if (length(m) != 1) NA_character_ else sub("kappa ", "", m) }
  kR <- kap(sents(sec("Q1: is the indicator measured consistently?", "Q2: do reclassified patients differ in outcome risk?")), "6.3–14.6"); kA <- kap(sents(sec("Abstract", "Key Points")), "6.3–11.6")
  chk("V62b", "结果 Q1 中与「6.3–14.6」同句的 kappa 是「0.695–0.835」；摘要中与「6.3–11.6」同句的是「0.740–0.835」（manuscript_v14.docx）", identical(kR, "0.695–0.835") && identical(kA, "0.740–0.835"),
      sprintf("结果 Q1：%s；摘要：%s", kR, kA))
  # ---------- V62c、V62d、V62e ----------
  # AI 声明：Declarations 一节的五行在 md 中之间没有空行，pandoc 把它们合成一段（v13 起如此），所以取含这一标签的段落中、从标签起的文字（2026-11-05：第 1 次运行时按「以标签开头的段落」查找，找到 0 段）
  aiL <- "Declaration of generative AI and AI-assisted technologies:"; ai <- PM[grepl(aiL, PM, fixed = TRUE)]; ai <- if (length(ai) == 1) substring(ai, regexpr(aiL, ai, fixed = TRUE)) else ai
  ab <- paste(sec("Abstract", "Key Points"), collapse = "\n"); f4 <- PM[startsWith(PM, "Figure 4.")]
  chk("V62c", "摘要含「registered after discovery-cohort results were known」（manuscript_v14.docx）", nocc(ab, "registered after discovery-cohort results were known") == 1, sprintf("%d 处", nocc(ab, "registered after discovery-cohort results were known")))
  chk("V62d", "AI 声明含「made or proposed analytic and process decisions」与「run by Claude Code or by the first author」（manuscript_v14.docx）",
      length(ai) == 1 && grepl("made or proposed analytic and process decisions", ai, fixed = TRUE) && grepl("run by Claude Code or by the first author", ai, fixed = TRUE),
      sprintf("AI 声明 %d 段；两句：%s、%s", length(ai), if (length(ai) == 1 && grepl("made or proposed analytic and process decisions", ai, fixed = TRUE)) "在" else "不在", if (length(ai) == 1 && grepl("run by Claude Code or by the first author", ai, fixed = TRUE)) "在" else "不在"))
  chk("V62e", "图 4 图注含「selected post hoc」（manuscript_v14.docx）", length(f4) == 1 && grepl("selected post hoc", f4, fixed = TRUE), sprintf("图 4 图注 %d 段；%s", length(f4), if (length(f4) == 1 && grepl("selected post hoc", f4, fixed = TRUE)) "含" else "不含"))
  # ---------- V62f ----------
  s <- rdm(file.path(MS, "online_archive_v14.md")); h <- which(s == "## A14. Record of AI tool use")
  A14 <- if (length(h) == 1) s[h:length(s)] else character()
  cs <- A14[startsWith(A14, "| Claude Science (Anthropic)")]
  h2 <- which(startsWith(A14, "### A14.2 ")); h3 <- which(startsWith(A14, "### A14.3 "))
  t2 <- if (length(h2) == 1 && length(h3) == 1) A14[(h2 + 1):(h3 - 1)] else character(); t2 <- t2[startsWith(t2, "| ") & !startsWith(t2, "| Date | Entry |")]
  PA <- dtx(file.path(MS, "online_archive_v14.docx")); da <- which(PA == "A14.2 Revisions of the main text by AI tools after draft v12"); db <- which(PA == "A14.3 Cross-check of the computation rules by a separate AI implementation")
  ndx <- if (length(da) == 1 && length(db) == 1) sum(PA[(da + 1):(db - 1)] == "4 November 2026") else NA
  okf <- length(h) == 1 && length(cs) == 1 && grepl("4 November 2026", cs, fixed = TRUE) && length(t2) == 3 && all(startsWith(t2, "| 4 November 2026 | ")) && identical(ndx, 3L)
  chk("V62f", "在线档案 v14 的 A14：Claude Science 一行含「4 November 2026」，A14.2 的表有三行（md；docx 中 A14.2 的表也是三行）", okf,
      sprintf("Claude Science 一行 %d 行，含该日期：%s；A14.2 表 %d 行；docx 中 A14.2 的日期格 %s 个", length(cs), if (length(cs) == 1 && grepl("4 November 2026", cs, fixed = TRUE)) "是" else "否", length(t2), ndx))
  # ---------- V62g–V62k ----------
  mdok <- function(x) { m <- unique(unlist(regmatches(x, gregexpr("([a-z_0-9]+_v14[.](md|docx))（MD5 ([0-9a-f]{32})）", x)))); if (!length(m)) return(FALSE)
    all(vapply(m, function(z) { f <- file.path(MS, sub("（MD5.*$", "", z)); file.exists(f) && md5f(f) == sub("^.*MD5 ([0-9a-f]{32}).*$", "\\1", z) }, TRUE)) }
  curok <- function(x, nm) all(vapply(nm, function(n) { l <- x[grepl(sprintf("^MD5 [0-9a-f]{32} manuscript/%s$", n), x)]; length(l) == 1 && file.exists(file.path(MS, n)) && sub("^MD5 ([0-9a-f]{32}) .*$", "\\1", l) == md5f(file.path(MS, n)) }, TRUE))
  x <- rdm(file.path(OUT_DIR, "U62_v44_check.md")); chk("V62g", "V44（稿件 v14）：正文与 S11.8 中 U44 的每个数字与精确数版一致，且核对的是当前版本", any(startsWith(x, "结论：PASS")) && mdok(x), paste(grep("^结论", x, value = TRUE), collapse = ""))
  x <- rdm(file.path(OUT_DIR, "U62_v8h_check.md")); chk("V62h", "r22b → r23 → v14、v13 → v14、deviations.md 的逐行核对（U62_v8h_check）结论 PASS，且核对的是当前版本", any(x == "结论：PASS") && mdok(x), paste(grep("^- ", x, value = TRUE), collapse = "；"))
  x <- rdm(file.path(OUT_DIR, "U62_submission_check.md")); stopw <- any(grepl("停下条件（表 1 >3 页或表 2 >2 页）：**触发**", x, fixed = TRUE))
  chk("V62i", "投稿版 manuscript_v14.docx 的读回核对（U62_submission_check）结论 PASS，且核对的是当前的 docx；Word 量得的表页数没有触发停下条件", any(x == "结论：PASS") && mdok(x) && !stopw && any(grepl("：未触发$", x)),
      paste(grep("^Word 量得的表页数", x, value = TRUE), collapse = ""))
  fp <- suppressWarnings(as.integer(rdm(file.path(MS, "_v14_build", "U62_pages_final_pass.txt")))); if (!length(fp) || is.na(fp)) fp <- 0L
  passok <- vapply(seq_len(max(fp, 1L)), function(p) any(vapply(list.files(OUT_DIR, pattern = sprintf("^U62_readback_docx_pass%d(_try[0-9]+_[0-9]+)?[.]md$", p), full.names = TRUE), function(f) any(grepl("^结论：PASS", rdm(f))), TRUE)), TRUE)
  xmlnum <- function(d) { if (!file.exists(d)) return(NA); td <- tempfile(); utils::unzip(d, "word/document.xml", exdir = td); grepl("<w:lnNumType", paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""), fixed = TRUE) }
  D <- file.path(MS, paste0(c("supplement", "online_archive"), "_v14.docx")); ln <- vapply(D, xmlnum, NA)
  W <- lapply(c("supplement", "online_archive"), function(n) rdm(file.path(OUT_DIR, sprintf("U62_docx_word_%s_v14.txt", n))))
  wc <- rdm(file.path(MS, "_v14_build", "wordcount.txt")); s <- rdm(file.path(MS, "supplement_v14.md")); pf <- file.path(OUT_DIR, "U62_docx_pages.txt")
  P <- if (file.exists(pf)) read.delim(pf, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(t = character(), p = character())
  g0 <- which(s == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", s)); gd <- if (length(g0) == 1 && length(g1) == 1) s[g0:g1] else character()
  bw <- suppressWarnings(as.integer(sub("^body of text [^:]*: ([0-9]+) .*$", "\\1", wc[startsWith(wc, "body of text ")])))
  s1 <- if (length(g1) == 1) { b <- which(grepl("^## S2[.] ", s)); s[(g1 + 1):(b - 1)] } else character()
  S1N <- gsub("analysed", "analyzed", rdm(file.path(MS, "_supp_parts", "U62_S1_checklist.md")), fixed = TRUE); S1N <- S1N[nzchar(S1N)]   # 补充材料自 v8c 起用美式拼写
  ok_d <- fp >= 1 && all(passok) && all(!is.na(ln)) && !any(ln) && all(vapply(W, function(w) any(grepl("line numbering=0;", w, fixed = TRUE)), TRUE)) &&
    sum(grepl("^(abstract|introduction|discussion|body of text) .*: [0-9,]+ \\(limit [0-9,]+\\) OK$", wc)) == 4 && length(bw) == 1 && !is.na(bw) && bw <= 3950 && grepl("manuscript_v14.md", wc[1], fixed = TRUE) &&
    nrow(P) > 0 && all(sprintf("p. %s", P$p) %in% unlist(regmatches(gd, gregexpr("p[.] [0-9]+", gd)))) && !any(grepl("p[.] 000", gd)) && length(S1N) > 0 && all(S1N %in% s1) && any(grepl("draft v14", S1N, fixed = TRUE))
  chk("V62j", "补充材料与在线档案 v14 的 docx 每遍都有两份生成逐个部分相同；没有行号；导读的页码与 Word 测得的相同；字数四项不超过上限（正文主体 ≤3,950）；补充材料 S1 与 S1 清单逐行相同（draft v14）", ok_d,
      paste(c(sprintf("导读页码第 %d 遍收敛；各遍读回 %s", fp, paste(ifelse(passok, "PASS", "FAIL"), collapse = "/")), sprintf("行号：%s", paste(ifelse(ln, "有", "无"), collapse = "/")),
              sub("^([a-z]+)[^:]*: ([0-9,]+) \\(limit ([0-9,]+)\\).*$", "\\1 \\2/\\3", grep("^(abstract|introduction|discussion|body of text) ", wc, value = TRUE))), collapse = "；"))
  t <- rdm(file.path(OUT_DIR, "U62_text.md"))
  ok_t <- !any(grepl("^[*][*]停下", t)) && any(grepl(sprintf("manuscript_v14.md MD5 %s", md5f(file.path(MS, "manuscript_v14.md"))), t, fixed = TRUE)) &&
    any(grepl("结果与 r23 逐行相同（只有第 1 行除外）：是", t, fixed = TRUE)) && any(grepl("都不超过上限（400、400、1,000、3,950）", t, fixed = TRUE))
  v8 <- lapply(c(c = "U62_v8c_check.txt", e = "U62_v8e_check.txt", g = "U62_v8g_check.md"), function(f) rdm(file.path(OUT_DIR, f)))
  ok_v8 <- any(v8$c == "结论：PASS") && any(v8$e == "结论：PASS") && any(v8$g == "结论：PASS") && curok(v8$c, "manuscript_v14.md") && curok(v8$e, c("manuscript_v14.md", "supplement_v14.md", "online_archive_v14.md")) &&
    curok(v8$g, c("manuscript_v14.md", "supplement_v14.md", "online_archive_v14.md"))
  sm <- rdm(file.path(OUT_DIR, "U62_semantic.md")); ok_s <- any(startsWith(sm, "结论：PASS（5 项中通过 5 项）")) && mdok(sm)
  chk("V62k", "v14 的组装记录（在 r22b 上独立做的 30 处替换与 r23 相同；字数不超限）；V8c、V8e、V8g 结论 PASS 且核对的是 v14；语义核对 5 项通过且核对的是当前的 docx", ok_t && ok_v8 && ok_s,
      sprintf("组装记录 %s；V8c/V8e/V8g %s；语义核对 %s", if (ok_t) "符合" else "不符", if (ok_v8) "PASS" else "不符", paste(grep("^结论", sm, value = TRUE), collapse = "")))
})

# V63a（U63 / R23b，2026-11-05；只追加）：正文 v14b 只在 Declarations 五项之间各加一个空行（文字不变）。
#   v14b 投稿版（manuscript_v14b.docx）中 Declarations 标题之后有 5 个段落，依次以 Authors' contributions:、Acknowledgments:、Disclosures:、Data availability:、
#   Declaration of generative AI and AI-assisted technologies: 开头；5 段以一个空格连起来，与 v14 投稿版（manuscript_v14.docx）中合成一段的 Declarations（v14 第 59 段）逐字相同
local({
  dtx <- function(d) { if (!file.exists(d)) return(character()); td <- tempfile("v63_"); dir.create(td); utils::unzip(d, "word/document.xml", exdir = td)
    x <- paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""); ch <- strsplit(x, "</w:p>", fixed = TRUE)[[1]]; ch <- ch[-length(ch)]
    p <- vapply(ch, function(s) paste(gsub("<[^>]+>", "", regmatches(s, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", s, perl = TRUE))[[1]]), collapse = ""), "", USE.NAMES = FALSE)
    E <- rbind(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&apos;", "'"), c("&amp;", "&")); for (k in seq_len(nrow(E))) p <- gsub(E[k, 1], E[k, 2], p, fixed = TRUE); chartr("’‘“” ", "''\"\" ", p) }
  LAB <- c("Authors' contributions:", "Acknowledgments:", "Disclosures:", "Data availability:", "Declaration of generative AI and AI-assisted technologies:")
  P14 <- dtx(file.path(MS, "manuscript_v14.docx")); P14b <- dtx(file.path(MS, "manuscript_v14b.docx"))
  h <- which(P14b == "Declarations"); five <- if (length(h) == 1 && length(P14b) >= h + 5) P14b[(h + 1):(h + 5)] else character()
  o <- P14[startsWith(P14, LAB[1])]
  okl <- length(five) == 5 && all(mapply(startsWith, five, LAB)); okj <- length(o) == 1 && length(five) == 5 && identical(paste(five, collapse = " "), o)
  chk("V63a", "v14b 投稿版 Declarations 标题之后有 5 个段落，依次以五个标签开头；5 段以一个空格连起来与 v14 投稿版中合成的那一段逐字相同", okl && okj,
      sprintf("Declarations 标题 %d 处；之后 5 段依次以五个标签开头：%s；连起来与 v14 的那一段（%d 段）相同：%s", length(h), if (okl) "是" else "否", length(o), if (okj) "是" else "否"))
})

# V65（U64 / R24，2026-11-05；只追加）：稿件 v15（正文 r24：参考文献核对后的 21 处替换；投稿版 docx 换文献 8 的占位；补充材料改版本名与 S2.2；在线档案 A14 第 4 版）
#   V65a–V65e 为 R24 指令第 5 步规定的检查：
#   V65a：R24_replacements.json 的 21 处新文都在 manuscript_v15.docx 中，原文都不在（F5 新文包含原文，查新文之外；F8 的中文占位按投稿版换成英文占位；文献编号不在 docx 文字中；W1 比字数行的四个数）
#   V65b：正文（摘要至讨论）中不再出现「public specification」；「public version」只出现在「2020 public version」中（md 与 docx）
#   V65c：AI 声明含「Claude Science and ChatGPT checked the cited references」，[待确认] 句（docx 中为黄色英文占位）中不再有「checked each cited reference」
#   V65d：文献 8 含「final rule (CMS-1848-F)」，文献 25 含「82(3):667」（md 的参考文献表；docx 中也有）
#   V65e：在线档案 v15 的 A14.2 有 5 行；Claude Science 一行含「5 November 2026」（md；docx 中 A14.2 的日期格也是 5 个）
#   V65f–V65j 为 v15 的组装、读回与核对报告（同 V62g–V62k 的写法，读 v15 专用的报告，不读共用报告）
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  md5f <- function(f) unname(tools::md5sum(f))
  dtx <- function(d) { if (!file.exists(d)) return(character()); td <- tempfile("v65_"); dir.create(td); utils::unzip(d, "word/document.xml", exdir = td)
    x <- paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""); ch <- strsplit(x, "</w:p>", fixed = TRUE)[[1]]; ch <- ch[-length(ch)]
    p <- vapply(ch, function(s) paste(gsub("<[^>]+>", "", regmatches(s, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", s, perl = TRUE))[[1]]), collapse = ""), "", USE.NAMES = FALSE)
    E <- rbind(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&apos;", "'"), c("&amp;", "&")); for (k in seq_len(nrow(E))) p <- gsub(E[k, 1], E[k, 2], p, fixed = TRUE); chartr("’‘“” ", "''\"\" ", p) }
  nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
  mdq <- function(s) { s <- gsub("<sup>([^<]*)</sup>", "\\1", s); s <- gsub("**", "", s, fixed = TRUE); s <- gsub("*", "", s, fixed = TRUE); s <- gsub("\n+", "\n", s); gsub("(^|\n)- ", "\\1", s) }
  tw <- function(s) gsub("^[\\h\\v]+|[\\h\\v]+$", "", s, perl = TRUE)
  DM <- file.path(MS, "manuscript_v15.docx"); PM <- dtx(DM); JM <- paste(PM, collapse = "\n"); M <- rdm(file.path(MS, "manuscript_v15.md"))
  # ---------- V65a ----------
  FJ <- file.path(MS, "v4_input", "R24_replacements.json"); J <- if (file.exists(FJ) && md5f(FJ) == "0e5ef140f5c29a62c3a08b38eb24c11c") jsonlite::fromJSON(FJ) else NULL
  PH8 <- c("[待核对：2026-11-09 正式刊登后，改为 Fed Regist. 2026;91(期):起讫页]", "[Update to the Federal Register citation (volume, issue, pages) after publication on 9 November 2026]")
  tx <- function(s, id) { s <- gsub(PH8[1], PH8[2], s, fixed = TRUE); s <- sub("^[0-9]+[.] ", "", s); if (id == "W1") s <- sub("^Word counts: ", "", s); chartr("’‘“” ", "''\"\" ", tw(s)) }
  a <- if (!is.null(J) && nrow(J) == 21 && length(PM)) t(vapply(seq_len(nrow(J)), function(i) { nw <- tx(mdq(J$new[i]), J$id[i]); ol <- tx(mdq(J$old[i]), J$id[i])
    c(new_ok = nzchar(nw) && nocc(JM, nw) >= 1, old_ok = nocc(gsub(nw, "\u0001", JM, fixed = TRUE), ol) == 0) }, c(new_ok = TRUE, old_ok = TRUE))) else matrix(FALSE, 1, 2, dimnames = list(NULL, c("new_ok", "old_ok")))
  chk("V65a", "R24 的 21 处新文都在 manuscript_v15.docx 中，原文都不在（F5 查新文之外；F8 按投稿版的英文占位；文献编号不在 docx 文字中；W1 比字数行的四个数）", !is.null(J) && nrow(a) == 21 && all(a),
      sprintf("新文在 %d/21；原文不在 %d/21%s", sum(a[, "new_ok"]), sum(a[, "old_ok"]), if (!is.null(J) && nrow(a) == 21 && !all(a)) paste0("；不符：", paste(J$id[!(a[, 1] & a[, 2])], collapse = "、")) else ""))
  # ---------- V65b ----------
  bm <- { i <- which(M == "## Abstract"); j <- which(M == "## Declarations"); if (length(i) == 1 && length(j) == 1) paste(M[i:(j - 1)], collapse = "\n") else "" }
  bd <- { i <- which(PM == "Abstract"); j <- which(PM == "Declarations"); if (length(i) == 1 && length(j) == 1) paste(PM[i:(j - 1)], collapse = "\n") else "" }
  cnt <- function(s) c(ps = nocc(s, "public specification"), pv = nocc(s, "public version"), pv20 = nocc(s, "2020 public version"))
  cm <- cnt(bm); cd <- cnt(bd)
  chk("V65b", "正文（摘要至讨论）中不再出现「public specification」；「public version」只出现在「2020 public version」中（md 与 docx）",
      nzchar(bm) && nzchar(bd) && cm[["ps"]] == 0 && cd[["ps"]] == 0 && cm[["pv"]] == cm[["pv20"]] && cd[["pv"]] == cd[["pv20"]],
      sprintf("md：public specification %d，public version %d（其中 2020 public version %d）；docx：%d，%d（%d）", cm[["ps"]], cm[["pv"]], cm[["pv20"]], cd[["ps"]], cd[["pv"]], cd[["pv20"]]))
  # ---------- V65c ----------
  aiL <- "Declaration of generative AI and AI-assisted technologies:"; ai <- PM[grepl(aiL, PM, fixed = TRUE)]; ai <- if (length(ai) == 1) substring(ai, regexpr(aiL, ai, fixed = TRUE)) else ai
  phd <- if (length(ai) == 1) regmatches(ai, regexpr("\\[Keep only after the authors have done all of the following:[^]]*\\]", ai)) else character()
  aim <- M[startsWith(M, "**Declaration of generative AI and AI-assisted technologies:**")]
  phm <- if (length(aim) == 1) regmatches(aim, regexpr("\\[待确认：作者完成以下各项后保留此句：[^]]*\\]", aim)) else character()
  okc <- length(ai) == 1 && grepl("Claude Science and ChatGPT checked the cited references", ai, fixed = TRUE) && length(phd) == 1 && !grepl("checked each cited reference", phd, fixed = TRUE) &&
    !grepl("checked each cited reference", ai, fixed = TRUE) && length(phm) == 1 && !grepl("checked each cited reference", phm, fixed = TRUE)
  chk("V65c", "AI 声明含「Claude Science and ChatGPT checked the cited references」；[待确认] 句（md 与 docx 的黄色英文占位）中不再有「checked each cited reference」", okc,
      sprintf("AI 声明 %d 段；新句 %s；占位句 docx %d 处、md %d 处；占位句中「checked each cited reference」：%s", length(ai), if (length(ai) == 1 && grepl("Claude Science and ChatGPT checked the cited references", ai, fixed = TRUE)) "在" else "不在",
        length(phd), length(phm), if ((length(phd) && grepl("checked each cited reference", phd, fixed = TRUE)) || (length(phm) && grepl("checked each cited reference", phm, fixed = TRUE))) "有" else "没有"))
  # ---------- V65d ----------
  r0 <- which(M == "## References"); RL <- if (length(r0) == 1) M[(r0 + 1):length(M)] else character(); RL <- RL[cumsum(grepl("^## ", RL)) == 0]
  r8 <- RL[startsWith(RL, "8. ")]; r25 <- RL[startsWith(RL, "25. ")]
  okd <- length(r8) == 1 && length(r25) == 1 && grepl("final rule (CMS-1848-F)", r8, fixed = TRUE) && grepl("82(3):667", r25, fixed = TRUE) && nocc(JM, "final rule (CMS-1848-F)") == 1 && nocc(JM, "82(3):667") == 1
  chk("V65d", "文献 8 含「final rule (CMS-1848-F)」，文献 25 含「82(3):667」（md 的参考文献表；docx 中各 1 处）", okd,
      sprintf("文献 8：%s；文献 25：%s；docx 中 %d、%d 处", if (length(r8) == 1 && grepl("final rule (CMS-1848-F)", r8, fixed = TRUE)) "含" else "不含", if (length(r25) == 1 && grepl("82(3):667", r25, fixed = TRUE)) "含" else "不含",
        nocc(JM, "final rule (CMS-1848-F)"), nocc(JM, "82(3):667")))
  # ---------- V65e ----------
  s <- rdm(file.path(MS, "online_archive_v15.md")); h <- which(s == "## A14. Record of AI tool use"); A14 <- if (length(h) == 1) s[h:length(s)] else character()
  cs <- A14[startsWith(A14, "| Claude Science (Anthropic)")]
  h2 <- which(startsWith(A14, "### A14.2 ")); h3 <- which(startsWith(A14, "### A14.3 "))
  t2 <- if (length(h2) == 1 && length(h3) == 1) A14[(h2 + 1):(h3 - 1)] else character(); t2 <- t2[startsWith(t2, "| ") & !startsWith(t2, "| Date | Entry |")]
  PA <- dtx(file.path(MS, "online_archive_v15.docx")); da <- which(startsWith(PA, "A14.2 ")); db <- which(startsWith(PA, "A14.3 "))
  ndx <- if (length(da) == 1 && length(db) == 1) sum(grepl("^[0-9]{1,2} November 2026$", PA[(da + 1):(db - 1)])) else NA
  oke <- length(h) == 1 && length(cs) == 1 && grepl("5 November 2026", cs, fixed = TRUE) && length(t2) == 5 && identical(ndx, 5L)
  chk("V65e", "在线档案 v15 的 A14.2 有 5 行；Claude Science 一行含「5 November 2026」（md；docx 中 A14.2 的日期格也是 5 个）", oke,
      sprintf("A14.2 表 %d 行；Claude Science 一行 %d 行，含该日期：%s；docx 中 A14.2 的日期格 %s 个", length(t2), length(cs), if (length(cs) == 1 && grepl("5 November 2026", cs, fixed = TRUE)) "是" else "否", ndx))
  # ---------- V65f–V65j ----------
  mdok <- function(x) { m <- unique(unlist(regmatches(x, gregexpr("([a-z_0-9]+_v15[.](md|docx))（MD5 ([0-9a-f]{32})）", x)))); if (!length(m)) return(FALSE)
    all(vapply(m, function(z) { f <- file.path(MS, sub("（MD5.*$", "", z)); file.exists(f) && md5f(f) == sub("^.*MD5 ([0-9a-f]{32}).*$", "\\1", z) }, TRUE)) }
  curok <- function(x, nm) all(vapply(nm, function(n) { l <- x[grepl(sprintf("^MD5 [0-9a-f]{32} manuscript/%s$", n), x)]; length(l) == 1 && file.exists(file.path(MS, n)) && sub("^MD5 ([0-9a-f]{32}) .*$", "\\1", l) == md5f(file.path(MS, n)) }, TRUE))
  x <- rdm(file.path(OUT_DIR, "U64_v44_check.md")); chk("V65f", "V44（稿件 v15）：正文与 S11.8 中 U44 的每个数字与精确数版一致，且核对的是当前版本", any(startsWith(x, "结论：PASS")) && mdok(x), paste(grep("^结论", x, value = TRUE), collapse = ""))
  x <- rdm(file.path(OUT_DIR, "U64_v8h_check.md")); chk("V65g", "r23b → r24 → v15、v14 → v15、deviations.md 的逐行核对（U64_v8h_check）结论 PASS，且核对的是当前版本", any(x == "结论：PASS") && mdok(x), paste(grep("^- ", x, value = TRUE), collapse = "；"))
  x <- rdm(file.path(OUT_DIR, "U64_submission_check.md")); stopw <- any(grepl("停下条件（表 1 >3 页或表 2 >2 页）：**触发**", x, fixed = TRUE))
  chk("V65h", "投稿版 manuscript_v15.docx 的读回核对（U64_submission_check）结论 PASS，且核对的是当前的 docx；Word 量得的表页数没有触发停下条件", any(x == "结论：PASS") && mdok(x) && !stopw && any(grepl("：未触发$", x)),
      paste(grep("^Word 量得的表页数", x, value = TRUE), collapse = ""))
  fp <- suppressWarnings(as.integer(rdm(file.path(MS, "_v15_build", "U64_pages_final_pass.txt")))); if (!length(fp) || is.na(fp)) fp <- 0L
  passok <- vapply(seq_len(max(fp, 1L)), function(p) any(vapply(list.files(OUT_DIR, pattern = sprintf("^U64_readback_docx_pass%d(_try[0-9]+_[0-9]+)?[.]md$", p), full.names = TRUE), function(f) any(grepl("^结论：PASS", rdm(f))), TRUE)), TRUE)
  xmlnum <- function(d) { if (!file.exists(d)) return(NA); td <- tempfile(); utils::unzip(d, "word/document.xml", exdir = td); grepl("<w:lnNumType", paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""), fixed = TRUE) }
  D <- file.path(MS, paste0(c("supplement", "online_archive"), "_v15.docx")); ln <- vapply(D, xmlnum, NA)
  W <- lapply(c("supplement", "online_archive"), function(n) rdm(file.path(OUT_DIR, sprintf("U64_docx_word_%s_v15.txt", n))))
  wc <- rdm(file.path(MS, "_v15_build", "wordcount.txt")); sp <- rdm(file.path(MS, "supplement_v15.md")); pf <- file.path(OUT_DIR, "U64_docx_pages.txt")
  P <- if (file.exists(pf)) read.delim(pf, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(t = character(), p = character())
  g0 <- which(sp == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", sp)); gd <- if (length(g0) == 1 && length(g1) == 1) sp[g0:g1] else character()
  bw <- suppressWarnings(as.integer(sub("^body of text [^:]*: ([0-9]+) .*$", "\\1", wc[startsWith(wc, "body of text ")])))
  s1 <- if (length(g1) == 1) { b <- which(grepl("^## S2[.] ", sp)); sp[(g1 + 1):(b - 1)] } else character()
  S1N <- gsub("analysed", "analyzed", rdm(file.path(MS, "_supp_parts", "U64_S1_checklist.md")), fixed = TRUE); S1N <- S1N[nzchar(S1N)]
  ok_d <- fp >= 1 && all(passok) && all(!is.na(ln)) && !any(ln) && all(vapply(W, function(w) any(grepl("line numbering=0;", w, fixed = TRUE)), TRUE)) &&
    sum(grepl("^(abstract|introduction|discussion|body of text) .*: [0-9,]+ \\(limit [0-9,]+\\) OK$", wc)) == 4 && length(bw) == 1 && !is.na(bw) && bw <= 3950 && grepl("manuscript_v15.md", wc[1], fixed = TRUE) &&
    nrow(P) > 0 && all(sprintf("p. %s", P$p) %in% unlist(regmatches(gd, gregexpr("p[.] [0-9]+", gd)))) && !any(grepl("p[.] 000", gd)) && length(S1N) > 0 && all(S1N %in% s1) && any(grepl("draft v15", S1N, fixed = TRUE))
  chk("V65i", "补充材料与在线档案 v15 的 docx 每遍都有两份生成逐个部分相同；没有行号；导读的页码与 Word 测得的相同；字数四项不超过上限（正文主体 ≤3,950）；补充材料 S1 与 S1 清单逐行相同（draft v15）", ok_d,
      paste(c(sprintf("导读页码第 %d 遍收敛；各遍读回 %s", fp, paste(ifelse(passok, "PASS", "FAIL"), collapse = "/")), sprintf("行号：%s", paste(ifelse(ln, "有", "无"), collapse = "/")),
              sub("^([a-z]+)[^:]*: ([0-9,]+) \\(limit ([0-9,]+)\\).*$", "\\1 \\2/\\3", grep("^(abstract|introduction|discussion|body of text) ", wc, value = TRUE))), collapse = "；"))
  t <- rdm(file.path(OUT_DIR, "U64_text.md"))
  ok_t <- !any(grepl("^[*][*]停下", t)) && any(grepl(sprintf("manuscript_v15.md MD5 %s", md5f(file.path(MS, "manuscript_v15.md"))), t, fixed = TRUE)) &&
    any(grepl("结果与 r24 逐行相同（只有第 1 行除外）：是", t, fixed = TRUE)) && any(grepl("都不超过上限（400、400、1,000、3,950）", t, fixed = TRUE)) && any(grepl("正文首次引用顺序为 1–35：是", t, fixed = TRUE))
  v8 <- lapply(c(c = "U64_v8c_check.txt", e = "U64_v8e_check.txt", g = "U64_v8g_check.md"), function(f) rdm(file.path(OUT_DIR, f)))
  ok_v8 <- any(v8$c == "结论：PASS") && any(v8$e == "结论：PASS") && any(v8$g == "结论：PASS") && curok(v8$c, "manuscript_v15.md") && curok(v8$e, c("manuscript_v15.md", "supplement_v15.md", "online_archive_v15.md")) &&
    curok(v8$g, c("manuscript_v15.md", "supplement_v15.md", "online_archive_v15.md"))
  sm <- rdm(file.path(OUT_DIR, "U64_semantic.md")); ok_s <- any(startsWith(sm, "结论：PASS（5 项中通过 5 项）")) && mdok(sm)
  chk("V65j", "v15 的组装记录（在 r23b 上独立做的 21 处替换与 r24 相同；字数不超限；首次引用顺序 1–35）；V8c、V8e、V8g 结论 PASS 且核对的是 v15；语义核对 5 项通过且核对的是当前的 docx", ok_t && ok_v8 && ok_s,
      sprintf("组装记录 %s；V8c/V8e/V8g %s；语义核对 %s", if (ok_t) "符合" else "不符", if (ok_v8) "PASS" else "不符", paste(grep("^结论", sm, value = TRUE), collapse = "")))
})

# V66（U65，2026-11-07；只追加）：「无法判定」的补充描述（事后、描述性；计划 protocol/U65_plan.md，tag u65-plan-r1）
#   V66a：A 部分 >15 的 9 格与 S11.3 A 相同；V66b：B 部分各层 N 之和等于队列人数，各层三种状态之和等于该层 N，合计等于第 4 项；
#   V66c：C 部分三组人数等于第 4 项；V66d：U65 的全部输出与脚本中不出现结局字段名（Table 1 Outcomes 各行与计划第 5 节列出的字段）
#   读 derived_local/U65/run1 的汇总 CSV 与 u42-d3fix-r1 更正后的模块 M 第 4 项（u42-J1 克隆；同 R/U46_number_check.R 第 9 行）
local({
  R1 <- file.path("derived_local", "U65", "run1"); P3 <- c("R0", "C", "VDB"); ST <- c("flag", "indet", "noflag")
  J1 <- file.path(dirname(normalizePath(".", winslash = "/")), "repro_20261027", "u42-J1", "derived_local", "U29_real", "run1")
  rdf <- function(f) if (file.exists(f)) fread(f, encoding = "UTF-8") else NULL
  NCOH <- c(R0 = 730L, C = 1690L, VDB = 1363L)
  EXP_A <- list(R0 = c(148, 22, 11, 0, 21, 5, 0, 9, 104), C = c(183, 48, 17, 2, 33, 6, 1, 22, 222), VDB = c(241, 47, 5, 5, 112, 13, 0, 69, 253))
  a_ok <- vapply(P3, function(p) { a <- rdf(file.path(R1, sprintf("U65_%s_A.csv", p))); if (is.null(a)) return(FALSE); a <- a[boundary == "gt15"][order(match(from, ST), match(to, ST))]
    nrow(a) == 9 && identical(as.integer(a$n), as.integer(EXP_A[[p]])) }, TRUE)
  chk("V66a", "U65 A 部分：动脉线病例全分辨率 × 五分钟中位数 >15 的 9 格与补充材料 S11.3 A 逐格相同（三个队列）", all(a_ok), paste(sprintf("%s %s", P3, ifelse(a_ok, "相同", "不同")), collapse = "；"))
  i4 <- function(p, rule, sub) { x <- rdf(file.path(J1, sprintf("M_%s_item4.csv", p))); if (is.null(x)) return(rep(NA_integer_, 3)); r <- x[规则 == rule & 子集 == sub & 边界 == ">15"]
    if (nrow(r) != 1) return(rep(NA_integer_, 3)); as.integer(c(r$一定标记, r$无法确定, r$一定不标记)) }
  SL <- c("[0.50, 0.70)", "[0.70, 0.90)", "[0.90, 1.00]"); SUBL <- c(all = "全部", arterial = "动脉线", other = "其他")
  b_ok <- vapply(P3, function(p) { b <- rdf(file.path(R1, sprintf("U65_%s_B.csv", p))); if (is.null(b)) return(FALSE)
    all(vapply(names(SUBL), function(u) { x <- b[kind == "coverage" & subset == u & stratum %in% SL]
      nrow(x) == 3 && all(x$spec_flag + x$spec_indet + x$spec_noflag == x$N) && all(x$eng_flag + x$eng_indet + x$eng_noflag == x$N) &&
        identical(as.integer(c(sum(x$spec_flag), sum(x$spec_indet), sum(x$spec_noflag))), i4(p, "规格组合", SUBL[[u]])) &&
        identical(as.integer(c(sum(x$eng_flag), sum(x$eng_indet), sum(x$eng_noflag))), i4(p, "引擎组合", SUBL[[u]])) &&
        (u != "all" || sum(x$N) == NCOH[[p]]) }, TRUE)) }, TRUE)
  chk("V66b", "U65 B 部分：各覆盖率层 N 之和等于队列人数，各层三种状态之和等于该层 N，规格组合与引擎组合的合计等于第 4 项（全部、动脉线、其他）", all(b_ok), paste(sprintf("%s %s", P3, ifelse(b_ok, "相符", "不符")), collapse = "；"))
  c_ok <- vapply(P3, function(p) { x <- rdf(file.path(R1, sprintf("U65_%s_C.csv", p))); if (is.null(x)) return(FALSE)
    g <- x[variable == "Age, yr"][match(ST, group)]$n_group; identical(as.integer(g), i4(p, "规格组合", "全部")) && sum(g) == NCOH[[p]] }, TRUE)
  chk("V66c", "U65 C 部分：三组（明确超标、无法判定、明确未超标）的人数等于第 4 项（规格组合，全部，>15）", all(c_ok), paste(sprintf("%s %s", P3, ifelse(c_ok, "相符", "不符")), collapse = "；"))
  BAN <- c("HOSP_DISCH_TIME", "DISCH_DISP", "death_inhosp", "stay_h", "nonhome", "reop", "mover_quantities", "vdb_quantities", "r0_outcomes", "vdb_outcome1", "C1_estimates",
           "Prolonged stay or in-hospital death", "Non-home discharge among survivors", "Return to theatre", "Composite of death")
  FS <- c(file.path("R", c("U65_run.R", "U65_finalize.R")), file.path("output_safe", c("U65_results.md", "U65_runs_compare.md")), file.path("manuscript", "_supp_parts", "U65_results_exact.md"),
          list.files(file.path("derived_local", "U65", "run1"), full.names = TRUE, all.files = TRUE, no.. = TRUE), list.files(file.path("derived_local", "U65", "run2"), full.names = TRUE, all.files = TRUE, no.. = TRUE))
  ex <- file.exists(FS)
  # 2026-11-07 第 1 次运行（14:47）时用子串匹配，命中 "reop"——它是协变量列名 preop_htn、preop_dm、preop_cr、preop_hb（术前）的一部分，不是结局字段。
  #   改为：字段名与函数名按整个标识符匹配（前后不是字母、数字或下划线），带空格的标签照旧逐字匹配；名单与文件范围不变（R23b 答复第 4 条的规则）
  idm <- function(b, s) if (grepl(" ", b, fixed = TRUE)) grepl(b, s, fixed = TRUE) else grepl(sprintf("(?<![A-Za-z0-9_])%s(?![A-Za-z0-9_])", b), s, perl = TRUE)
  hits <- if (all(ex)) unlist(lapply(FS, function(f) { s <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    c(BAN[vapply(BAN, function(b) idm(b, s), TRUE)], if (grepl("L_[A-Za-z0-9]+_[A-Za-z]+_describe", s)) "L_*_describe") })) else "（有文件不存在）"
  chk("V66d", "U65 的脚本与全部输出（报告、比较报告、两次运行的汇总 CSV）中不出现结局字段名（Table 1 Outcomes 各行与计划第 5 节列出的字段）", all(ex) && length(FS) >= 5 + 2 * 13 && !length(hits),
      sprintf("文件 %d 个（不存在 %d 个）；命中 %s", length(FS), sum(!ex), if (length(hits)) paste(unique(hits), collapse = "、") else "0"))
})

# V67（U66 / R25 与补充 01–03，2026-11-07；只追加）：稿件 v16（正文 r25b：23 处替换；图 3 六个分面；补充材料加 S11.9、S12.0；在线档案 A14 第 5 版与 A2 的 U65 一行）
#   V67a–V67h 为 R25 指令第 6 步与补充 01 第 4 节、补充 02 第 4、6 条规定的检查：
#   V67a：R25b 的 23 处新文都在 manuscript_v16.docx 中，原文都不在（W1 比字数行的四个数；F3 按 docx 侧的写法；M1 新文为空，只查原文不在）
#   V67b：结果 Q2 两段中有三个队列的引擎标记 OR（1.54、0.95、1.13）、确认队列与 VitalDB 失去标记组的风险（46.5%、21.1%）与发现队列的 "(<11 events) were too few"（md 与 docx）
#   V67c：图 3 有六个分面 A–F，每个画出的估计等于 S12.1（读回核对 output_safe/U66_figure3_check.md 结论 PASS 且核对的是当前的图文件；分面数据中六个标题依次以 A–F 开头）；投稿版中的图 3 即 figures_v16/Figure3.png
#   V67d：补充材料 S11.9 与 U65 精确数版做 E1–E5 之后逐行相同；S12.0 与 R25_S12_0_summary_tables_v2.md 逐行相同，且每一格与模块 L 结果相同（R/U66_s12_0_cells.R，读 derived_local/U29_real/run1 的汇总表）
#   V67e：补充材料中不再有 FigureS12_1a 的图片行；导读中有 S11.9 与 S12.0 两行
#   V67f：在线档案 A14.2 有 6 行，最后一行以 "7 November 2026" 开头（md；docx 中 A14.2 的日期格也是 6 个）；A2 有 U65 一行
#   V67g：V66d 的匹配函数（从本文件中 V66d 一段原样取出）的阳性对照：合成名单，preop_htn、preop_dm、preop_cr、preop_hb 应放行，LOS、HOSP_DISCH_TIME、DISCH_DISP 与 nonhome（U65 审计表中的结局列名）应拦截
#   V67h：正文（摘要至讨论，含 Key Points）中 "prolonged stay or death" 与 "prolonged stay or in-hospital death" 每次出现时，同一段中有 "almost entirely prolonged stay"、"almost all events were prolonged stays" 或 "<11 of 423 events were deaths"；
#         例外：方法中结局的定义、引言末段主要假设的陈述；需要满足条件的应为摘要结论、Key Points 与讨论结论三处（md 与 docx）
#   V67i–V67m 为 v16 的组装、读回与核对报告（同 V65f–V65j 的写法，读 v16 专用的报告）
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  md5f <- function(f) unname(tools::md5sum(f))
  dtx <- function(d) { if (!file.exists(d)) return(character()); td <- tempfile("v67_"); dir.create(td); utils::unzip(d, "word/document.xml", exdir = td)
    x <- paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""); ch <- strsplit(x, "</w:p>", fixed = TRUE)[[1]]; ch <- ch[-length(ch)]
    p <- vapply(ch, function(s) paste(gsub("<[^>]+>", "", regmatches(s, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", s, perl = TRUE))[[1]]), collapse = ""), "", USE.NAMES = FALSE)
    E <- rbind(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&apos;", "'"), c("&amp;", "&")); for (k in seq_len(nrow(E))) p <- gsub(E[k, 1], E[k, 2], p, fixed = TRUE); chartr("’‘“” ", "''\"\" ", p) }
  nocc <- function(s, a) lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))
  mdq <- function(s) { s <- gsub("<sup>([^<]*)</sup>", "\\1", s); s <- gsub("**", "", s, fixed = TRUE); s <- gsub("*", "", s, fixed = TRUE); s <- gsub("\n+", "\n", s); gsub("(^|\n)- ", "\\1", s) }
  tw <- function(s) gsub("^[\\h\\v]+|[\\h\\v]+$", "", s, perl = TRUE)
  nz <- function(s) chartr("’‘“” ", "''\"\" ", s)
  wn <- function(s) { m <- regmatches(s, regexec("abstract ([0-9]+), introduction ([0-9]+), discussion ([0-9]+), body of text excluding abstract and references ([0-9,]+)", s))[[1]]; if (length(m)) m[-1] else character() }
  DM <- file.path(MS, "manuscript_v16.docx"); PM <- dtx(DM); JM <- paste(PM, collapse = "\n"); M <- rdm(file.path(MS, "manuscript_v16.md")); SP <- rdm(file.path(MS, "supplement_v16.md"))
  # ---------- V67a ----------
  FJ <- file.path(MS, "v4_input", "R25b_replacements.json"); J <- if (file.exists(FJ) && md5f(FJ) == "854f607f595fd24e687f8d080b6eab33") jsonlite::fromJSON(FJ) else NULL
  wl <- PM[startsWith(PM, "Word counts:")]
  a <- if (!is.null(J) && nrow(J) == 23 && length(PM)) t(vapply(seq_len(nrow(J)), function(i) {
      if (J$id[i] == "W1") return(c(new_ok = length(wl) == 1 && identical(wn(wl), wn(J$new[i])), old_ok = length(wl) == 1 && !identical(wn(wl), wn(J$old[i]))))
      nw <- nz(tw(sub("^[0-9]+[.] ", "", mdq(J$new[i])))); ol <- nz(tw(sub("^[0-9]+[.] ", "", mdq(J$old[i]))))
      c(new_ok = !nzchar(nw) && J$id[i] == "M1" || nzchar(nw) && nocc(JM, nw) >= 1, old_ok = nocc(if (nzchar(nw)) gsub(nw, "\u0001", JM, fixed = TRUE) else JM, ol) == 0) }, c(new_ok = TRUE, old_ok = TRUE))) else matrix(FALSE, 1, 2, dimnames = list(NULL, c("new_ok", "old_ok")))
  chk("V67a", "R25b 的 23 处新文都在 manuscript_v16.docx 中，原文都不在（W1 比字数行的四个数；F3 按 docx 侧的写法；M1 新文为空，只查原文不在）", !is.null(J) && nrow(a) == 23 && all(a),
      sprintf("新文在 %d/23；原文不在 %d/23%s", sum(a[, "new_ok"]), sum(a[, "old_ok"]), if (!is.null(J) && nrow(a) == 23 && !all(a)) paste0("；不符：", paste(J$id[!(a[, 1] & a[, 2])], collapse = "、")) else ""))
  # ---------- V67b ----------
  q2d <- { i <- which(PM == "Q2: do reclassified patients differ in outcome risk?"); j <- which(PM == "Q3: are the discovery associations confirmed?"); if (length(i) == 1 && length(j) == 1) PM[(i + 1):(j - 1)] else character() }; q2d <- q2d[nzchar(tw(q2d))]
  q2m <- { i <- which(M == "### Q2: do reclassified patients differ in outcome risk?"); j <- which(M == "### Q3: are the discovery associations confirmed?"); if (length(i) == 1 && length(j) == 1) M[(i + 1):(j - 1)] else character() }; q2m <- mdq(q2m[nzchar(q2m)])
  NB <- c("1.54 (1.18–2.01)", "0.95 (0.63–1.45)", "1.13 (0.84–1.50)", "46.5%", "21.1%", "(<11 events) were too few")
  okb <- length(q2d) == 2 && length(q2m) == 2 && all(vapply(NB, function(s) any(grepl(s, q2d, fixed = TRUE)) && any(grepl(s, q2m, fixed = TRUE)), TRUE))
  chk("V67b", "结果 Q2 两段中有三个队列的引擎标记 OR（1.54、0.95、1.13）、确认队列与 VitalDB 失去标记组的风险（46.5%、21.1%）与发现队列的「(<11 events) were too few」（md 与 docx）", okb,
      sprintf("Q2 段数 docx %d、md %d；%s", length(q2d), length(q2m), paste(sprintf("%s %s", NB, vapply(NB, function(s) if (any(grepl(s, q2d, fixed = TRUE)) && any(grepl(s, q2m, fixed = TRUE))) "在" else "**不在**", "")), collapse = "；")))
  # ---------- V67c ----------
  x <- rdm(file.path(OUT_DIR, "U66_figure3_check.md")); F3 <- file.path(MS, "figures_v16", paste0("Figure3.", c("png", "pdf", "tif")))
  f3ok <- all(file.exists(F3)) && all(vapply(seq_along(F3), function(i) any(grepl(sprintf("%s（MD5 %s）", basename(F3[i]), md5f(F3[i])), x, fixed = TRUE)), TRUE))
  ZP <- file.path(MS, "_v16_build", "U66_figure3_panels.rds"); Z <- if (file.exists(ZP)) readRDS(ZP) else NULL
  tl <- if (!is.null(Z)) vapply(Z$title, function(s) as.character(s)[1], "") else character()
  pok <- length(tl) == 6 && all(startsWith(tl, paste0(LETTERS[1:6], "  "))) && identical(names(Z$SEL3), LETTERS[1:6])
  med <- if (file.exists(DM)) { n <- utils::unzip(DM, list = TRUE)$Name; n[startsWith(n, "word/media/")] } else character()
  mm <- vapply(med, function(f) { td <- tempfile(); dir.create(td); utils::unzip(DM, files = f, exdir = td); md5f(file.path(td, f)) }, "")
  chk("V67c", "图 3 有六个分面 A–F，每个画出的估计等于 S12.1（读回核对 U66_figure3_check 结论 PASS 且核对的是当前的图文件）；投稿版中的图 3 即 figures_v16/Figure3.png", any(x == "结论：PASS") && f3ok && pok && file.exists(F3[1]) && md5f(F3[1]) %in% mm,
      sprintf("读回核对 %s；图文件与报告的 MD5 相同：%s；分面标题 %s；投稿版中含 figures_v16/Figure3.png：%s", paste(grep("^结论", x, value = TRUE), collapse = ""), if (f3ok) "是" else "否", paste(substr(tl, 1, 1), collapse = ""), if (file.exists(F3[1]) && md5f(F3[1]) %in% mm) "是" else "否"))
  # ---------- V67d ----------
  blk <- function(x, a, b) { i <- which(x == a); j <- which(startsWith(x, b)); if (length(i) != 1 || length(j) != 1 || j <= i) return(character()); y <- x[i:(j - 1)]; while (length(y) && !nzchar(y[length(y)])) y <- y[-length(y)]; y }
  trb <- function(y) { while (length(y) && !nzchar(y[length(y)])) y <- y[-length(y)]; y }
  E5 <- rbind(c("using exposure data and baseline covariates only", "using exposure data and the non-outcome variables of Table 1 only", "1"),
    c("**C. Characteristics of flagged, indeterminate and not flagged cases.**", "**C. Patient, operative and monitoring characteristics of flagged, indeterminate and not flagged cases.**", "1"),
    c("Standardized differences compare the indeterminate group with each of the other two groups (continuous:", "Standardized differences compare the indeterminate group with each of the other two groups, as the indeterminate group minus the comparison group (continuous:", "1"),
    c(": characteristics by classification.", ": patient, operative and monitoring characteristics by classification.", "3"),
    c("*Post hoc descriptive comparison of baseline characteristics; no outcome data were read. Groups are defined by the specification approximation at full resolution (>15 minutes).*",
      "*Post hoc descriptive comparison of patient, operative and monitoring characteristics; no outcome data were read. Groups are defined by the specification approximation at full resolution (>15 minutes). Differences between groups describe how the groups were composed and monitored; they do not indicate lower or higher patient risk.*", "1"))
  FU <- file.path(MS, "_supp_parts", "U65_results_exact.md"); UX <- rdm(FU); en <- vapply(seq_len(nrow(E5)), function(i) sum(nocc(paste(UX, collapse = "\n"), E5[i, 1])), 0L); for (i in seq_len(nrow(E5))) UX <- gsub(E5[i, 1], E5[i, 2], UX, fixed = TRUE)
  s119 <- blk(SP, "### S11.9 Indeterminate classifications: transitions under aggregation, coverage strata and characteristics (post hoc)", "## S12. ")
  ok119 <- file.exists(FU) && md5f(FU) == "9b6475f2e94eee5983a98464dc571cc0" && identical(as.character(en), E5[, 3]) && length(s119) > 0 && identical(s119, trb(UX))
  FS0 <- file.path(MS, "v4_input", "R25_S12_0_summary_tables_v2.md"); s120 <- blk(SP, "### S12.0 Summary across the three cohorts", "### S12.1 ")
  ok120 <- file.exists(FS0) && md5f(FS0) == "364ba7ea33e64d32d4fd1407e8ed49a7" && length(s120) > 0 && identical(s120, trb(rdm(FS0)))
  cells <- tryCatch({ e <- new.env(); sys.source(file.path("R", "U66_s12_0_cells.R"), envir = e, keep.source = FALSE); e$u66_s12_0(s120, SP, file.path(LOCAL_DIR, "U29_real", "run1")) }, error = function(err) NULL)
  okc <- !is.null(cells) && nrow(cells) == 85 && all(cells$ok) && all(cells$s121 %in% c(TRUE, NA))
  chk("V67d", "补充材料 S11.9 与 U65 精确数版做 E1–E5 之后逐行相同；S12.0 与 R25_S12_0_summary_tables_v2.md 逐行相同，且每一格与模块 L 结果相同（85 格）", ok119 && ok120 && okc,
      sprintf("S11.9（E1–E5 原文 %s 次）：%s；S12.0 与输入文件：%s；逐格：%s", paste(en, collapse = "、"), if (ok119) "相同" else "不同", if (ok120) "相同" else "不同", if (is.null(cells)) "（运行出错）" else sprintf("%d 格中相同 %d 格，与 S12.1 一致 %d / %d", nrow(cells), sum(cells$ok), sum(cells$s121, na.rm = TRUE), sum(!is.na(cells$s121)))))
  # ---------- V67e ----------
  g0 <- which(SP == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", SP)); gd <- if (length(g0) == 1 && length(g1) == 1) SP[g0:g1] else character()
  r9 <- gd[startsWith(gd, "| Indeterminate classifications: transitions under aggregation, coverage strata and characteristics (post hoc) | S11.9 (Tables S11.9a–S11.9j) | p. ")]
  r0 <- gd[startsWith(gd, "| Reclassification and outcome risk | S12.0 (Tables S12.0a–S12.0c, summary across cohorts); S12.1; main text Fig. 3 | p. ")]
  nfig <- sum(grepl("FigureS12_1a", SP, fixed = TRUE))
  chk("V67e", "补充材料中不再有 FigureS12_1a 的图片行；导读中有 S11.9 与 S12.0 两行", length(SP) > 0 && nfig == 0 && length(r9) == 1 && length(r0) == 1,
      sprintf("FigureS12_1a %d 处；导读中 S11.9 一行 %d 行、S12.0 一行 %d 行", nfig, length(r9), length(r0)))
  # ---------- V67f ----------
  s <- rdm(file.path(MS, "online_archive_v16.md")); h <- which(s == "## A14. Record of AI tool use"); A14 <- if (length(h) == 1) s[h:length(s)] else character()
  h2 <- which(startsWith(A14, "### A14.2 ")); h3 <- which(startsWith(A14, "### A14.3 "))
  t2 <- if (length(h2) == 1 && length(h3) == 1) A14[(h2 + 1):(h3 - 1)] else character(); t2 <- t2[startsWith(t2, "| ") & !startsWith(t2, "| Date | Entry |")]
  ka <- which(startsWith(s, "## A2. ")); kb <- which(startsWith(s, "## A3. ")); u65 <- if (length(ka) == 1 && length(kb) == 1) sum(startsWith(s[ka:kb], "| 2026-11-07 | [U65: ")) else 0L
  PA <- dtx(file.path(MS, "online_archive_v16.docx")); da <- which(startsWith(PA, "A14.2 ")); db <- which(startsWith(PA, "A14.3 "))
  ndx <- if (length(da) == 1 && length(db) == 1) sum(grepl("^[0-9]{1,2} November 2026$", PA[(da + 1):(db - 1)])) else NA
  okf <- length(t2) == 6 && startsWith(sub("^\\| ", "", t2[length(t2)]), "7 November 2026") && u65 == 1 && identical(ndx, 6L)
  chk("V67f", "在线档案 v16 的 A14.2 有 6 行，最后一行以「7 November 2026」开头（md；docx 中 A14.2 的日期格也是 6 个）；A2 有 U65 一行", okf,
      sprintf("A14.2 表 %d 行，最后一行以「%s」开头；A2 中 U65 一行 %d 行；docx 中 A14.2 的日期格 %s 个", length(t2), if (length(t2)) substr(sub("^\\| ", "", t2[length(t2)]), 1, 15) else "", u65, ndx))
  # ---------- V67g ----------
  V <- readLines("99_verify.R", encoding = "UTF-8", warn = FALSE)
  ki <- which(startsWith(V, "  idm <- function(b, s) if (grepl(\" \", b, fixed = TRUE))")); kB <- which(startsWith(V, "  BAN <- c(\"HOSP_DISCH_TIME\", \"DISCH_DISP\""))
  okg <- FALSE; dg <- "V66d 的匹配函数或名单找不到"
  if (length(ki) == 1 && length(kB) == 1) { e <- new.env(); eval(parse(text = c(V[ki], V[kB], V[kB + 1]), encoding = "UTF-8"), envir = e)
    PASSN <- c("preop_htn", "preop_dm", "preop_cr", "preop_hb"); BLOCKN <- c("LOS", "HOSP_DISCH_TIME", "DISCH_DISP", "nonhome")
    bans <- unique(c(e$BAN, BLOCKN)); txt <- function(n) sprintf("x <- d[, .(%s)]; y <- d$%s", n, n)
    pass <- vapply(PASSN, function(n) !any(vapply(bans, function(b) e$idm(b, txt(n)), TRUE)), TRUE)
    block <- vapply(BLOCKN, function(n) e$idm(n, txt(n)) && !e$idm(n, txt(paste0("pre", n))) && !e$idm(n, txt(paste0(n, "_x"))), TRUE)
    okg <- all(pass) && all(block) && "reop" %in% e$BAN
    dg <- sprintf("放行：%s；拦截：%s；V66d 的名单中已有：%s（LOS 不在 V66d 的名单中，此处加入合成名单检验匹配函数）", paste(sprintf("%s %s", PASSN, ifelse(pass, "放行", "**被拦截**")), collapse = "、"),
      paste(sprintf("%s %s", BLOCKN, ifelse(block, "拦截", "**放行**")), collapse = "、"), paste(BLOCKN[BLOCKN %in% e$BAN], collapse = "、")) }
  chk("V67g", "V66d 匹配函数的阳性对照（合成名单，不用数据）：preop_htn、preop_dm、preop_cr、preop_hb 放行；LOS、HOSP_DISCH_TIME、DISCH_DISP、nonhome 拦截（按整个标识符匹配，前后加字母或下划线时不匹配）", okg, dg)
  # ---------- V67h ----------
  PH <- c("prolonged stay or death", "prolonged stay or in-hospital death"); OKP <- c("almost entirely prolonged stay", "almost all events were prolonged stays", "<11 of 423 events were deaths")
  HYP <- "is associated with prolonged stay or in-hospital death, in the direction seen in the discovery cohort"
  i0 <- which(M == "## Abstract"); i1 <- which(M == "## Declarations"); bm <- if (length(i0) == 1 && length(i1) == 1) i0:(i1 - 1) else integer()
  hd <- vapply(bm, function(i) { k <- max(which(startsWith(M[seq_len(i)], "## "))); sub("^## ", "", M[k]) }, "")
  hit <- bm[vapply(bm, function(i) any(vapply(PH, function(p) grepl(p, M[i], fixed = TRUE), TRUE)), TRUE)]
  cls <- vapply(hit, function(i) { sec <- hd[bm == i]; if (sec == "Methods" || sec %in% c("Ethics and registration", "Data and cohorts")) "例外：方法（结局的定义）" else if (sec == "Introduction" && grepl(HYP, M[i], fixed = TRUE)) "例外：引言末段的主要假设" else "需要" }, "")
  sat <- vapply(hit, function(i) any(vapply(OKP, function(p) grepl(p, M[i], fixed = TRUE), TRUE)), TRUE)
  where <- vapply(hit, function(i) { sec <- hd[bm == i]; if (sec == "Abstract") (if (startsWith(M[i], "**Conclusions.**")) "摘要结论" else "摘要") else if (sec == "Key Points") "Key Points" else if (sec == "Discussion" && startsWith(M[i], "In conclusion")) "讨论结论" else sec }, "")
  need <- cls == "需要"
  bd <- { i <- which(PM == "Abstract"); j <- which(PM == "Declarations"); if (length(i) == 1 && length(j) == 1) PM[i:(j - 1)] else character() }
  hd2 <- bd[vapply(bd, function(p) any(vapply(PH, function(q) grepl(q, p, fixed = TRUE), TRUE)), TRUE)]
  ok_d <- length(hd2) == length(hit) && all(vapply(hd2[!grepl(HYP, hd2, fixed = TRUE)], function(p) any(vapply(OKP, function(q) grepl(q, p, fixed = TRUE), TRUE)), TRUE))
  okh <- length(hit) > 0 && all(sat[need]) && identical(sort(where[need]), sort(c("Key Points", "摘要结论", "讨论结论"))) && ok_d
  chk("V67h", "正文（摘要至讨论，含 Key Points）中「prolonged stay or death」「prolonged stay or in-hospital death」每次出现时，同一段中有「almost entirely prolonged stay」「almost all events were prolonged stays」或「<11 of 423 events were deaths」（例外：方法中结局的定义、引言末段的主要假设）；需要满足的为摘要结论、Key Points 与讨论结论三处（md 与 docx）", okh,
      paste(c(sprintf("%s（md 第 %d 行）：%s%s", where, hit, cls, ifelse(need, ifelse(sat, "，满足", "，**不满足**"), "")), sprintf("docx 中 %d 段，除引言假设外都满足：%s", length(hd2), if (ok_d) "是" else "否")), collapse = "；"))
  # ---------- V67i–V67m ----------
  mdok <- function(x) { m <- unique(unlist(regmatches(x, gregexpr("([a-z_0-9]+_v16[.](md|docx))（MD5 ([0-9a-f]{32})）", x)))); if (!length(m)) return(FALSE)
    all(vapply(m, function(z) { f <- file.path(MS, sub("（MD5.*$", "", z)); file.exists(f) && md5f(f) == sub("^.*MD5 ([0-9a-f]{32}).*$", "\\1", z) }, TRUE)) }
  curok <- function(x, nm) all(vapply(nm, function(n) { l <- x[grepl(sprintf("^MD5 [0-9a-f]{32} manuscript/%s$", n), x)]; length(l) == 1 && file.exists(file.path(MS, n)) && sub("^MD5 ([0-9a-f]{32}) .*$", "\\1", l) == md5f(file.path(MS, n)) }, TRUE))
  x <- rdm(file.path(OUT_DIR, "U66_v44_check.md")); chk("V67i", "V44（稿件 v16）：正文与 S11.8 中 U44 的每个数字与精确数版一致，且核对的是当前版本", any(startsWith(x, "结论：PASS")) && mdok(x), paste(grep("^结论", x, value = TRUE), collapse = ""))
  x <- rdm(file.path(OUT_DIR, "U66_v8h_check.md")); chk("V67j", "v15 → r25b → v16、补充材料与在线档案 v15 → v16、deviations.md 的逐行核对（U66_v8h_check）结论 PASS，且核对的是当前版本", any(x == "结论：PASS") && mdok(x), paste(grep("^- ", x, value = TRUE), collapse = "；"))
  x <- rdm(file.path(OUT_DIR, "U66_submission_check.md")); stopw <- any(grepl("停下条件（表 1 >3 页或表 2 >2 页）：**触发**", x, fixed = TRUE))
  chk("V67k", "投稿版 manuscript_v16.docx 的读回核对（U66_submission_check）结论 PASS，且核对的是当前的 docx；Word 量得的表页数没有触发停下条件", any(x == "结论：PASS") && mdok(x) && !stopw && any(grepl("：未触发$", x)),
      paste(grep("^Word 量得的表页数", x, value = TRUE), collapse = ""))
  fp <- suppressWarnings(as.integer(rdm(file.path(MS, "_v16_build", "U66_pages_final_pass.txt")))); if (!length(fp) || is.na(fp)) fp <- 0L
  passok <- vapply(seq_len(max(fp, 1L)), function(p) any(vapply(list.files(OUT_DIR, pattern = sprintf("^U66_readback_docx_pass%d(_try[0-9]+_[0-9]+)?[.]md$", p), full.names = TRUE), function(f) any(grepl("^结论：PASS", rdm(f))), TRUE)), TRUE)
  xmlnum <- function(d) { if (!file.exists(d)) return(NA); td <- tempfile(); utils::unzip(d, "word/document.xml", exdir = td); grepl("<w:lnNumType", paste(readLines(file.path(td, "word", "document.xml"), encoding = "UTF-8", warn = FALSE), collapse = ""), fixed = TRUE) }
  D <- file.path(MS, paste0(c("supplement", "online_archive"), "_v16.docx")); ln <- vapply(D, xmlnum, NA)
  W <- lapply(c("supplement", "online_archive"), function(n) rdm(file.path(OUT_DIR, sprintf("U66_docx_word_%s_v16.txt", n))))
  wc <- rdm(file.path(MS, "_v16_build", "wordcount.txt")); pf <- file.path(OUT_DIR, "U66_docx_pages.txt")
  P <- if (file.exists(pf)) read.delim(pf, header = FALSE, sep = "\t", quote = "", col.names = c("t", "p"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(t = character(), p = character())
  bw <- suppressWarnings(as.integer(sub("^body of text [^:]*: ([0-9]+) .*$", "\\1", wc[startsWith(wc, "body of text ")])))
  s1 <- if (length(g1) == 1) { b <- which(grepl("^## S2[.] ", SP)); SP[(g1 + 1):(b - 1)] } else character()
  S1N <- gsub("analysed", "analyzed", rdm(file.path(MS, "_supp_parts", "U66_S1_checklist.md")), fixed = TRUE); S1N <- S1N[nzchar(S1N)]
  used <- rdm(file.path(MS, "_v16_build", "U66_docx_pages_used.txt"))
  ok_d <- fp >= 1 && all(passok) && all(!is.na(ln)) && !any(ln) && all(vapply(W, function(w) any(grepl("line numbering=0;", w, fixed = TRUE)), TRUE)) &&
    sum(grepl("^(abstract|introduction|discussion|body of text) .*: [0-9,]+ \\(limit [0-9,]+\\) OK$", wc)) == 4 && length(bw) == 1 && !is.na(bw) && bw <= 3950 && grepl("manuscript_v16.md", wc[1], fixed = TRUE) &&
    nrow(P) > 0 && all(sprintf("p. %s", P$p) %in% unlist(regmatches(gd, gregexpr("p[.] [0-9]+", gd)))) && identical(used, sprintf("%s\t%s", P$t, P$p)) && !any(grepl("p[.] 000", gd)) &&
    length(S1N) > 0 && all(S1N %in% s1) && any(grepl("draft v16", S1N, fixed = TRUE))
  chk("V67l", "补充材料与在线档案 v16 的 docx 每遍都有两份生成逐个部分相同；没有行号；导读的页码与 Word 测得的相同；字数四项不超过上限（正文主体 ≤3,950）；补充材料 S1 与 S1 清单逐行相同（draft v16）", ok_d,
      paste(c(sprintf("导读页码第 %d 遍收敛；各遍读回 %s", fp, paste(ifelse(passok, "PASS", "FAIL"), collapse = "/")), sprintf("行号：%s", paste(ifelse(ln, "有", "无"), collapse = "/")),
              sub("^([a-z]+)[^:]*: ([0-9,]+) \\(limit ([0-9,]+)\\).*$", "\\1 \\2/\\3", grep("^(abstract|introduction|discussion|body of text) ", wc, value = TRUE))), collapse = "；"))
  t <- rdm(file.path(OUT_DIR, "U66_text.md"))
  ok_t <- !any(grepl("^[*][*]停下", t)) && any(grepl(sprintf("manuscript_v16.md MD5 %s", md5f(file.path(MS, "manuscript_v16.md"))), t, fixed = TRUE)) &&
    any(grepl("结果与 r25b（去掉第 1–2 行）逐行相同：是", t, fixed = TRUE)) && any(grepl("都不超过上限（400、400、1,000、3,950）", t, fixed = TRUE)) && any(grepl("正文首次引用顺序为 1–35：是", t, fixed = TRUE))
  v8 <- lapply(c(c = "U66_v8c_check.txt", e = "U66_v8e_check.txt", g = "U66_v8g_check.md"), function(f) rdm(file.path(OUT_DIR, f)))
  ok_v8 <- any(v8$c == "结论：PASS") && any(v8$e == "结论：PASS") && any(v8$g == "结论：PASS") && curok(v8$c, "manuscript_v16.md") && curok(v8$e, c("manuscript_v16.md", "supplement_v16.md", "online_archive_v16.md")) &&
    curok(v8$g, c("manuscript_v16.md", "supplement_v16.md", "online_archive_v16.md"))
  sm <- rdm(file.path(OUT_DIR, "U66_semantic.md")); ok_s <- any(startsWith(sm, "结论：PASS（5 项中通过 5 项）")) && mdok(sm)
  sc <- rdm(file.path(OUT_DIR, "U66_s12_0_check.md")); ok_c <- any(sc == "结论：PASS") && any(grepl("格数：85（", sc, fixed = TRUE)) && any(grepl("supplement_v16.md 中 S12.0 一节与输入文件逐行相同：是", sc, fixed = TRUE)) && mdok(sc)
  chk("V67m", "v16 的组装记录（在 v15 上独立做的 23 处替换与 r25b 相同；字数不超限；首次引用顺序 1–35）；V8c、V8e、V8g 结论 PASS 且核对的是 v16；语义核对 5 项通过且核对的是当前的 docx；S12.0 逐格核对 85 格 PASS 且核对的是当前的补充材料", ok_t && ok_v8 && ok_s && ok_c,
      sprintf("组装记录 %s；V8c/V8e/V8g %s/%s/%s；语义核对 %s；S12.0 逐格核对 %s", if (ok_t) "符合" else "不符", paste(grep("^结论", v8$c, value = TRUE), collapse = ""), paste(grep("^结论", v8$e, value = TRUE), collapse = ""),
        paste(grep("^结论", v8$g, value = TRUE), collapse = ""), paste(grep("^结论", sm, value = TRUE), collapse = ""), paste(grep("^结论", sc, value = TRUE), collapse = "")))
})

# V68（U67，2026-11-07；只追加）：因血压数据不足而被排除的病例（事后、描述性；计划 protocol/U67_plan.md，tag u67-plan-r1）
#   V68a：三个队列的「之前 / 合格 / 被排除」与计划第 2 节的表相同；V68b：B 部分中最终队列病例的分类与模块 M 登记结果逐例相同（运行中的断言，报告相同的例数）；
#   V68c：B 部分各行类别之和等于该行人数，合格 + 被排除 = 合计，动脉线 + 其他 = 全部；
#   V68d：U67 的脚本与输出中不出现结局字段名（V66d 的整词匹配，从本文件 V66d 一段原样取出；名单 = R25 补充 01 第 1 节 + V66d 的名单），附阳性对照（preop_htn 放行；LOS、DISCH_DISP 拦截）
#   读 derived_local/U67/run1 的汇总 CSV（两次运行逐字节相同，见 output_safe/U67_runs_compare.md）
local({
  R1 <- file.path("derived_local", "U67", "run1"); P3 <- c("C", "R0", "VDB")
  rdf <- function(f) if (file.exists(f)) fread(f, encoding = "UTF-8") else NULL
  EXP <- list(C = c(before_cases = 2010L, before_patients = 1923L, adequate_cases = 1776L, adequate_patients = 1732L, excluded_cases = 234L),
              R0 = c(before_cases = 823L, before_patients = 780L, adequate_cases = 758L, adequate_patients = 735L, excluded_cases = 65L), VDB = c(before_cases = 1372L, adequate_cases = 1363L, excluded_cases = 9L))
  a_ok <- vapply(P3, function(p) { x <- rdf(file.path(R1, sprintf("U67_%s_flow.csv", p))); if (is.null(x)) return(FALSE); e <- EXP[[p]]; identical(as.integer(x$n[match(names(e), x$item)]), unname(e)) }, TRUE)
  chk("V68a", "U67：三个队列的「之前 / 合格 / 被排除」与计划第 2 节的表相同（确认队列 2,010 / 1,776 / 234 台，发现队列 823 / 758 / 65 台，VitalDB 1,372 / 1,363 / 9 例；MOVER 另核患者数）", all(a_ok),
      paste(sprintf("%s %s", P3, ifelse(a_ok, "相同", "不同")), collapse = "；"))
  NF <- c(C = 1690L, R0 = 730L, VDB = 1363L)
  b_n <- vapply(P3, function(p) { x <- rdf(file.path(R1, sprintf("U67_%s_checks.csv", p))); if (is.null(x)) return(NA_integer_); v <- x$value[x$item == "B_final_cohort_equal_module_M_cases"]; if (length(v) == 1) as.integer(v) else NA_integer_ }, 0L)
  chk("V68b", "U67 B 部分：最终队列病例的规格分类（spec_defined、spec_H、spec_U、>15 与 ≥15 的分类、动脉线）与模块 M 登记结果（u42-d3fix-r1）逐例相同", identical(unname(b_n), unname(NF)),
      paste(sprintf("%s 相同 %s 例（最终队列 %s 例）", P3, b_n, NF), collapse = "；"))
  CAT <- c("flag", "indet", "noflag", "uncomputable")
  c_ok <- vapply(P3, function(p) { b <- rdf(file.path(R1, sprintf("U67_%s_B.csv", p))); if (is.null(b) || nrow(b) != 18) return(FALSE)
    s1 <- all(b$flag + b$indet + b$noflag + b$uncomputable == b$N)
    s2 <- all(vapply(c("gt", "ge"), function(bb) all(vapply(c("all", "arterial", "other"), function(u) { z <- b[boundary == bb & subset == u]
      all(unlist(z[row == "adequate", c(CAT, "N"), with = FALSE]) + unlist(z[row == "excluded", c(CAT, "N"), with = FALSE]) == unlist(z[row == "total", c(CAT, "N"), with = FALSE])) }, TRUE)), TRUE))
    s3 <- all(vapply(c("gt", "ge"), function(bb) all(vapply(c("adequate", "excluded", "total"), function(r) { z <- b[boundary == bb & row == r]
      all(unlist(z[subset == "arterial", c(CAT, "N"), with = FALSE]) + unlist(z[subset == "other", c(CAT, "N"), with = FALSE]) == unlist(z[subset == "all", c(CAT, "N"), with = FALSE])) }, TRUE)), TRUE))
    s1 && s2 && s3 }, TRUE)
  chk("V68c", "U67 B 部分：各行类别之和等于该行人数；合格 + 被排除 = 合计；动脉线 + 其他 = 全部（>15 与 ≥15）", all(c_ok), paste(sprintf("%s %s", P3, ifelse(c_ok, "相符", "不符")), collapse = "；"))
  V <- readLines("99_verify.R", encoding = "UTF-8", warn = FALSE)
  ki <- which(startsWith(V, "  idm <- function(b, s) if (grepl(\" \", b, fixed = TRUE))")); kB <- which(startsWith(V, "  BAN <- c(\"HOSP_DISCH_TIME\", \"DISCH_DISP\""))
  okd <- FALSE; dd <- "V66d 的匹配函数或名单找不到"
  if (length(ki) == 1 && length(kB) == 1) { e <- new.env(); eval(parse(text = c(V[ki], V[kB], V[kB + 1]), encoding = "UTF-8"), envir = e)
    BAN <- unique(c("LOS", "HOSP_DISCH_TIME", "HOSP_ADMSN_TIME", "DISCH_DISP", "DISCH_DISP_C", "ICU_ADMIN_FLAG", "院内死亡", "回手术室", "O1", "O2", "O3", "O4", "dis", "adm", "icu_days", "death_inhosp", e$BAN))
    ctl <- !any(vapply(BAN, function(b) e$idm(b, "x <- d$preop_htn"), TRUE)) && e$idm("LOS", "x <- d$LOS") && e$idm("DISCH_DISP", "y <- d[, .(DISCH_DISP)]")
    FS <- c(file.path("R", c("U67_run.R", "U67_finalize.R")), file.path("output_safe", c("U67_results.md", "U67_runs_compare.md")), file.path("manuscript", "_supp_parts", "U67_results_exact.md"),
            list.files(file.path("derived_local", "U67", "run1"), full.names = TRUE, all.files = TRUE, no.. = TRUE), list.files(file.path("derived_local", "U67", "run2"), full.names = TRUE, all.files = TRUE, no.. = TRUE))
    ex <- file.exists(FS)
    hits <- if (all(ex)) unique(unlist(lapply(FS, function(f) { s <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n"); BAN[vapply(BAN, function(b) e$idm(b, s), TRUE)] }))) else "（有文件不存在）"
    okd <- ctl && all(ex) && length(FS) >= 5 + 2 * 13 && !length(hits)
    dd <- sprintf("阳性对照（preop_htn 放行；LOS、DISCH_DISP 拦截）：%s；名单 %d 个；文件 %d 个（不存在 %d 个）；命中 %s", if (ctl) "通过" else "**不通过**", length(BAN), length(FS), sum(!ex), if (length(hits)) paste(hits, collapse = "、") else "0") }
  chk("V68d", "U67 的脚本与全部输出（报告、比较报告、两次运行的汇总 CSV）中不出现结局字段名（V66d 的整词匹配；名单 = R25 补充 01 第 1 节 + V66d 的名单；附阳性对照）", okd, dd)
})

# V69（U68，2026-11-07；只追加）：核心算法与统计代码的手工核对（合成测例；计划 protocol/U68_plan.md，tag u68-plan-r1；程序结果 tag u68-program-r1）
#   V69a：封存文件 U68_expected_sealed.zip 的 MD5 与指令相同；R/U68_compare.R 的首次提交晚于 tag u68-program-r1（tag 是它的祖先，且不是同一提交）
#   V69b：A–C 脚本中不出现计划第 1.3 节的真实数据路径或文件名（derived_local/ 只允许 derived_local/U68/；U_REAL_OUTCOME 只出现在检查为空的一行），附阳性对照；
#         两次运行的 6 个运行日志都有「输入路径检查通过」与「U_REAL_OUTCOME 为空」两行
#   V69c：A–C 两次运行（derived_local/U68/run1、run2）的全部输出逐字节相同（9 个文件），且 output_safe/U68/ 中的副本与 run1 相同
#   V69d：比较表 output_safe/U68_comparison_rows.csv 各部分的行数等于期望值表的行数（统计部分 = 期望值 JSON 中除 label 以外的叶子数）；每行的结果为相同、不符或未运行；不符的行都有归类（a、b、c）
#   V69e：manuscript/_supp_parts/U68_figure_data/ 的每个 CSV 都注明了脚本、作图对象、图文件与输入文件，且所注的 MD5 与当前文件相同
local({
  md5 <- function(f) unname(tools::md5sum(f))
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  gl <- function(...) suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE))
  ZIP <- file.path(MS, "v4_input", "U68_expected_sealed.zip"); zok <- file.exists(ZIP) && md5(ZIP) == "1949fd8544c879c3e8cbd0037e16b305"
  fc <- tail(gl("log", "--diff-filter=A", "--format=%H", "--", "R/U68_compare.R"), 1); tg <- gl("rev-list", "-n", "1", "u68-program-r1")
  anc <- length(fc) == 1 && length(tg) == 1 && nzchar(fc) && fc != tg && system2("git", c("merge-base", "--is-ancestor", tg, fc)) == 0L
  chk("V69a", "U68：封存的期望值文件 MD5 与指令相同；比较脚本 R/U68_compare.R 的首次提交晚于 tag u68-program-r1", zok && anc,
      sprintf("封存文件 MD5 %s；比较脚本首次提交 %s；u68-program-r1 = %s；tag 是其祖先且不同：%s", if (zok) "相同" else "**不同或不存在**", substr(paste(fc, collapse = ""), 1, 7), substr(paste(tg, collapse = ""), 1, 7), if (anc) "是" else "**否**"))
  SC <- file.path("R", c("U68_run_A.R", "U68_run_B.R", "U68_run_C.R"))
  BAN <- c("vitaldb_local", "C:/vitaldb", "patient_information", "patient_visit", "patient_history", "patient_labs", "patient_medications", "patient_post_op", "flow_bp_parts", "uc0b_bp_parts",
           "uc0b2_bp_parts", "clinical_data", "bp_readings_r2", "trks_raw", "EPIC_MRN_PAT_ID", "U26_results", "U29_real", "exposure_ioh", "analysis_data", "C0b3_confirm", "find_file(", "VITALDB_DIR", "DATA_DIR", "LOCAL_DIR")
  scan1 <- function(s) { h <- BAN[vapply(BAN, function(b) any(grepl(b, s, fixed = TRUE)), TRUE)]
    if (any(grepl("derived_local/", gsub("derived_local/U68/", "", s, fixed = TRUE), fixed = TRUE))) h <- c(h, "derived_local/")
    u <- grep("U_REAL_OUTCOME", s, fixed = TRUE); if (length(u) != 1 || !grepl("nzchar(Sys.getenv(\"U_REAL_OUTCOME\"))", s[u], fixed = TRUE) || grepl("Sys.setenv", s[u], fixed = TRUE)) h <- c(h, "U_REAL_OUTCOME")
    h }
  ctl <- setequal(scan1(c('x <- fread("derived_local/U29_real/a.csv")', 'if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) stop("x")')), c("U29_real", "derived_local/")) &&
    !length(scan1(c('OUT <- "derived_local/U68/run1"', 'if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) stop("x")'))) && identical(scan1(c('y <- 1', 'z <- 2')), "U_REAL_OUTCOME")
  hits <- lapply(SC, function(f) if (file.exists(f)) scan1(readLines(f, encoding = "UTF-8", warn = FALSE)) else "（文件不存在）"); names(hits) <- basename(SC)
  LG <- as.vector(outer(file.path("derived_local", "U68", c("run1", "run2")), c("U68_run_A_log.md", "U68_run_B_log.md", "U68_run_C_log.md"), file.path))
  lg_ok <- vapply(LG, function(f) { x <- rdm(f); any(grepl("输入路径检查通过", x, fixed = TRUE)) && any(x == "- U_REAL_OUTCOME 为空") }, TRUE)
  chk("V69b", "U68 的 A–C 脚本中不出现真实数据的路径或文件名（计划第 1.3 节的名单；derived_local/ 只允许 derived_local/U68/；U_REAL_OUTCOME 只在检查为空的一行），附阳性对照；6 个运行日志都有「输入路径检查通过」「U_REAL_OUTCOME 为空」",
      ctl && all(lengths(hits) == 0) && all(lg_ok),
      sprintf("阳性对照 %s；命中：%s；运行日志 %d / %d 含两行", if (ctl) "通过" else "**不通过**", paste(sprintf("%s %s", names(hits), vapply(hits, function(h) if (length(h)) paste(h, collapse = "、") else "无", "")), collapse = "；"), sum(lg_ok), length(LG)))
  R1 <- file.path("derived_local", "U68", "run1"); R2 <- file.path("derived_local", "U68", "run2"); OS <- file.path(OUT_DIR, "U68")
  EXPF <- c("U68_program_exposure.csv", "U68_program_traces.csv", "U68_program_eligibility.csv", "U68_run_A_log.md", "U68_program_outcomes.csv", "U68_program_covariates.csv",
            "U68_run_B_log.md", "U68_program_stats.json", "U68_run_C_log.md")
  f1 <- sort(list.files(R1, all.files = TRUE, no.. = TRUE)); f2 <- sort(list.files(R2, all.files = TRUE, no.. = TRUE)); f3 <- sort(list.files(OS, all.files = TRUE, no.. = TRUE))
  c_ok <- setequal(f1, EXPF) && identical(f1, f2) && identical(f1, f3) && identical(md5(file.path(R1, f1)), md5(file.path(R2, f2))) && identical(md5(file.path(R1, f1)), md5(file.path(OS, f3)))
  chk("V69c", "U68：A–C 两次独立运行的全部输出逐字节相同（9 个文件），output_safe/U68/ 的副本与 run1 相同", c_ok, sprintf("run1 %d 个、run2 %d 个、output_safe/U68 %d 个文件；逐字节相同：%s", length(f1), length(f2), length(f3), if (c_ok) "是" else "**否**"))
  EX <- file.path(MS, "v4_input", "U68_expected"); CR <- file.path(OUT_DIR, "U68_comparison_rows.csv")
  d_ok <- FALSE; dd <- "比较表或期望值文件不存在"
  if (file.exists(CR) && dir.exists(EX)) { R <- fread(CR, encoding = "UTF-8", colClasses = "character")
    nr <- function(f) nrow(fread(file.path(EX, f), colClasses = "character"))
    lv <- function(x) if (is.list(x) && length(x)) sum(vapply(x, lv, 0)) else 1
    J <- jsonlite::fromJSON(file.path(EX, "synthetic_stats_expected.json"), simplifyVector = FALSE)
    NE <- c("A 暴露" = nr("expected_exposure.csv"), "A 纳入标准" = nr("expected_eligibility.csv"), "B1 结局" = nr("outcome_expected.csv"), "B2 协变量" = nr("covariate_expected.csv"), "C 统计" = lv(J[setdiff(names(J), "label")]))
    NR <- vapply(names(NE), function(p) sum(R$part == p), 0L)
    r_ok <- all(R$result %in% c("相同", "不符", "未运行")); cl_ok <- all(R[result == "不符"]$class %in% c("a", "b", "c")); u_ok <- !anyDuplicated(R$row_id)
    d_ok <- identical(unname(NR), unname(as.integer(NE))) && setequal(unique(R$part), names(NE)) && r_ok && cl_ok && u_ok
    dd <- sprintf("行数（比较表 / 期望值）：%s；结果都是相同、不符或未运行：%s；不符 %d 行都有归类：%s；行号唯一：%s；相同 %d、不符 %d、未运行 %d",
                  paste(sprintf("%s %d / %d", names(NE), NR, NE), collapse = "；"), if (r_ok) "是" else "**否**", sum(R$result == "不符"), if (cl_ok) "是" else "**否**", if (u_ok) "是" else "**否**",
                  sum(R$result == "相同"), sum(R$result == "不符"), sum(R$result == "未运行")) }
  chk("V69d", "U68 比较表：各部分行数等于期望值表的行数；每行为相同、不符或未运行；不符的行都有归类（a、b、c）", d_ok, dd)
  FD <- file.path(MS, "_supp_parts", "U68_figure_data"); FF <- list.files(FD, "\\.csv$", full.names = TRUE)
  e_ok <- vapply(FF, function(f) { x <- rdm(f); h <- x[startsWith(x, "#")]
    rf <- regmatches(h, regexec("^# (input|figure_file): (.+) md5 ([0-9a-f]{32})$", h)); rf <- rf[lengths(rf) == 4]
    has <- any(startsWith(h, "# script: ")) && any(startsWith(h, "# object: ")) && sum(vapply(rf, `[`, "", 2) == "input") >= 1 && sum(vapply(rf, `[`, "", 2) == "figure_file") == 1
    has && all(vapply(rf, function(z) file.exists(z[3]) && md5(z[3]) == z[4], TRUE)) }, TRUE)
  chk("V69e", "U68_figure_data 的每个 CSV 都注明了脚本、作图对象、图文件与输入文件，且所注的 MD5 与当前文件相同", length(FF) == 11 && all(e_ok),
      sprintf("文件 %d 个（应为 11）；注明来源且 MD5 相同 %d 个%s", length(FF), sum(e_ok), if (any(!e_ok)) paste0("；不符：", paste(basename(FF)[!e_ok], collapse = "、")) else ""))
})

# V70（R26，2026-11-07；只追加）：v17 的组装（R26 指令第 7 步与补充 01 第 9 节）
#   V70a：25 处新文都在 v17 docx 中、原文都不在（D1 在内；W1 比字数行的四个数；MD、DD 按段）——读语义核对第 1 项（output_safe/U69_semantic.md），且报告所记的 docx MD5 是当前的
#   V70b：字数四项不超上限、正文主体 ≤3,950；首次引用顺序 1–35；R26 第 1 步所列逐字不变的句子与短语都在且与 v16 相同（读 output_safe/U69_text.md，且所记的 v17 MD5 是当前的；引用顺序另行计算）
#   V70c：R26 第 S7 节的 24 个字符串都在补充材料 v17 中
#   V70d：补充材料 S11.10 与 U67 精确数版做 E1–E4 之后逐行相同（读逐行核对 output_safe/U69_v8h_check.md，所记的 MD5 是当前的）；导读中有 S11.10 一行；S2.7 有 U67 条目
#   V70e：S7 中 O4 的新文在、原文不在；R26_summary.md 引用了 R/U28_lib_c1.R 第 47–49 行，并写明与新文一致
#   V70f：图 1 的三行新文字与第 S8 节逐字相同、数字与 S11.10a 及其表注相同（读 output_safe/U69_figure1_check.md，所记的 PNG MD5 是当前的）；图 1 图注是 L1 的新文
#   V70g：图 3 图注是 L3 的新文；其中 1,326、1,363、725、745 与 S7 相同
#   V70h：代码包 r7 包含 U67 的计划与脚本，以及补充 01 第 8 节所列的 U68 文件；r7 再扫描问题 0 处
#   V70i：揭盲顺序：tag u68-program-r1 的提交时间早于 manuscript/v4_input/U68_expected 文件夹的创建时间（Windows CreationTime），也早于包含该文件夹任一文件的第一次提交；R26_summary.md 写出这三个时间
#   V70j：D1、D2 的新文在 v17 正文 md 与 docx 中各出现一次；字数行的四个数等于组装脚本的计数（398、383、995、3,888）
#   V70k：S2.8 的标题、首句与新段同补充 01 第 4 节逐字；S2.7 有 U68 一条；S2.2 的三行 U68 tag，提交号与日期与仓库相同
#   V70l：S7「Adequate blood-pressure data」的新文在、原文不在；R26_summary.md 引用了补充 01 第 3 节四条所对应的代码行，并写明与新文一致
#   V70m：Box S1 的四处新文都在；「3.1 to 8.7」不在
local({
  md5 <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else ""
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  noc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  V4 <- file.path(MS, "v4_input"); M17 <- rdm(file.path(MS, "manuscript_v17.md")); S17 <- rdm(file.path(MS, "supplement_v17.md"))
  J <- jsonlite::fromJSON(file.path(V4, "R26_replacements_v2.json")); S01 <- rdm(file.path(V4, "R26_补充_01_20261107.md")); R26 <- rdm(file.path(V4, "R26_补充材料与图的改动_20261107.md"))
  SUM <- rdm(file.path(V4, "R26_summary.md")); SUMJ <- paste(SUM, collapse = "\n")
  blocks <- function(L, a, b) { f <- which(grepl("^ *```", L) & seq_along(L) >= a & seq_along(L) <= b); if (length(f) %% 2) return(list())
    lapply(seq(1, length(f), 2), function(j) { ind <- nchar(sub("```.*$", "", L[f[j]])); z <- L[(f[j] + 1):(f[j + 1] - 1)]; ifelse(nzchar(z), substring(z, ind + 1), z) }) }
  sec <- function(L, h) { a <- which(startsWith(L, h))[1]; if (is.na(a)) return(c(1L, 0L)); nx <- which(grepl("^##+ ", L) & seq_along(L) > a & nchar(sub(" .*$", "", L)) <= nchar(sub(" .*$", "", L[a])))[1]; c(a, if (is.na(nx)) length(L) else nx - 1L) }
  dtext <- function(d) { if (!file.exists(d)) return(character()); td <- tempfile("v70_"); dir.create(td); utils::unzip(d, "word/document.xml", exdir = td)
    x <- paste(rdm(file.path(td, "word", "document.xml")), collapse = ""); ch <- strsplit(x, "</w:p>", fixed = TRUE)[[1]]; ch <- ch[-length(ch)]
    p <- vapply(ch, function(s) paste(gsub("<[^>]+>", "", regmatches(s, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", s, perl = TRUE))[[1]]), collapse = ""), "", USE.NAMES = FALSE)
    for (e in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&apos;", "'"), c("&amp;", "&"))) p <- gsub(e[1], e[2], p, fixed = TRUE); chartr("’‘“” ", "''\"\" ", p) }
  DX <- file.path(MS, "manuscript_v17.docx"); PD <- dtext(DX); PDJ <- paste(PD, collapse = "\n")
  # V70a
  SEM <- rdm(file.path(OUT_DIR, "U69_semantic.md"))
  okA <- nrow(J) == 25 && "D1" %in% J$id && any(grepl("^### 1[.] .*：通过$", SEM)) && any(grepl(sprintf("manuscript_v17.docx（MD5 %s）", md5(DX)), SEM, fixed = TRUE))
  chk("V70a", "R26：25 处新文都在 v17 docx 中、原文都不在（含 D1；W1 比字数行四个数；MD、DD 按段）——语义核对第 1 项通过，且核对的是当前的 docx", okA,
      sprintf("替换 %d 处；语义核对第 1 项：%s；报告所记 docx MD5 是当前的：%s", nrow(J), paste(grep("^### 1[.] ", SEM, value = TRUE), collapse = ""), if (any(grepl(md5(DX), SEM, fixed = TRUE))) "是" else "**否**"))
  # V70b
  TX <- rdm(file.path(OUT_DIR, "U69_text.md"))
  rngM <- function(y) { a <- which(y == "## Abstract"); b <- which(y == "## Declarations"); if (length(a) != 1 || length(b) != 1) character() else y[a:(b - 1)] }
  cites <- function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- as.integer(strsplit(u, "-")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))
  sup <- unlist(regmatches(rngM(M17), gregexpr("<sup>[^<]+</sup>", rngM(M17)))); ord <- unique(unlist(lapply(gsub("</?sup>", "", sup), cites)))
  okB <- any(grepl(sprintf("manuscript_v17.md MD5 %s", md5(file.path(MS, "manuscript_v17.md"))), TX, fixed = TRUE)) && any(grepl("都不超过上限（400、400、1,000、3,950）", TX, fixed = TRUE)) &&
    any(grepl("U44 三句（方法 Q1 一句、结果 Q1 两句）与 v16 逐字相同：是", TX, fixed = TRUE)) && any(startsWith(TX, "- 应逐字不变的句子与短语：")) && !any(grepl("**否**", TX[startsWith(TX, "- 应逐字不变的句子与短语：")], fixed = TRUE)) &&
    identical(ord, 1:35)
  chk("V70b", "R26：字数四项不超上限、正文主体 ≤3,950；首次引用顺序 1–35；第 1 步所列逐字不变的句子与短语都在且与 v16 相同", okB,
      sprintf("首次引用顺序 1–35：%s；组装报告：%s", if (identical(ord, 1:35)) "是" else "**否**", paste(substr(grep("^- 字数（组装脚本的计数）", TX, value = TRUE), 1, 120), collapse = "")))
  # V70c
  s7 <- sec(R26, "## S7. "); B7 <- blocks(R26, s7[1], s7[2]); S7S <- if (length(B7)) B7[[1]] else character()
  inS <- vapply(S7S, function(s) noc(S17, s) > 0, TRUE)
  chk("V70c", "R26：第 S7 节的 24 个字符串（主文移出的细节）都在补充材料 v17 中", length(S7S) == 24 && all(inS), sprintf("%d / %d 个在", sum(inS), length(S7S)))
  # V70d
  VH <- rdm(file.path(OUT_DIR, "U69_v8h_check.md"))
  okD <- any(grepl("^- 补充材料 S11.10 与 U67 精确数版做 E1–E4.*逐行相同：是$", VH)) && any(grepl(sprintf("supplement_v17.md（MD5 %s）", md5(file.path(MS, "supplement_v17.md"))), VH, fixed = TRUE)) &&
    sum(startsWith(S17, "| Cases excluded for inadequate blood-pressure data (post hoc) | S11.10 (Tables S11.10a–S11.10i) | p. ")) == 1 && sum(startsWith(S17, "- U67 (post hoc and descriptive, plan committed before running;")) == 1
  chk("V70d", "R26：补充材料 S11.10 与 U67 精确数版做 E1–E4 之后逐行相同（逐行核对，当前文件）；导读中有 S11.10 一行；S2.7 有 U67 条目", okD,
      paste(substr(grep("^- 补充材料 S11.10 与", VH, value = TRUE), 1, 160), collapse = ""))
  # V70e
  s5 <- sec(R26, "## S5. "); B5 <- blocks(R26, s5[1], s5[2])
  okE <- length(B5) == 2 && noc(S17, B5[[2]]) == 1 && noc(S17, B5[[1]]) == 0 && grepl("R/U28_lib_c1.R", SUMJ, fixed = TRUE) && grepl("第 47–49 行", SUMJ, fixed = TRUE) && grepl("O4 的写法与 S7 新文一致", SUMJ, fixed = TRUE)
  chk("V70e", "R26：S7 中 O4 的新文在、原文不在；R26_summary.md 引用了 R/U28_lib_c1.R 第 47–49 行，并写明与新文一致", okE,
      sprintf("新文 %d 处、原文 %d 处；summary 引用代码行并写明一致：%s", if (length(B5) == 2) noc(S17, B5[[2]]) else NA, if (length(B5) == 2) noc(S17, B5[[1]]) else NA, if (grepl("O4 的写法与 S7 新文一致", SUMJ, fixed = TRUE)) "是" else "**否**"))
  # V70f
  F1 <- rdm(file.path(OUT_DIR, "U69_figure1_check.md")); png1 <- file.path(MS, "figures_v17", "Figure1.png"); L1 <- J$new[J$id == "L1"]
  okF <- any(F1 == "结论：PASS") && any(grepl(sprintf("manuscript/figures_v17/Figure1.png（MD5 %s）", md5(png1)), F1, fixed = TRUE)) && length(L1) == 1 && noc(M17, L1) == 1
  chk("V70f", "R26：图 1 的三行新文字与第 S8 节逐字相同、数字与 S11.10a 及其表注相同（读回核对，当前的 PNG）；图 1 图注是 L1 的新文", okF,
      sprintf("读回 %s；PNG MD5 %s；L1 新文在正文中 %d 处", paste(grep("^结论", F1, value = TRUE), collapse = ""), md5(png1), if (length(L1) == 1) noc(M17, L1) else NA))
  # V70g
  L3 <- J$new[J$id == "L3"]; s7s <- sec(S17, "## S7. "); S7T <- S17[s7s[1]:s7s[2]]
  okG <- length(L3) == 1 && noc(M17, L3) == 1 && all(vapply(c("1,326", "1,363", "725", "745"), function(v) grepl(v, L3, fixed = TRUE), TRUE)) &&
    noc(S7T, "1,326 of 1,363 (primary contrast); 725 of 745 (secondary contrast)") == 1
  chk("V70g", "R26：图 3 图注是 L3 的新文；其中 1,326、1,363、725、745 与 S7（Complete cases 一行）相同", okG, sprintf("L3 新文在正文中 %d 处；S7 的 Complete cases 一行：%s", if (length(L3) == 1) noc(M17, L3) else NA,
      if (noc(S7T, "1,326 of 1,363 (primary contrast); 725 of 745 (secondary contrast)") == 1) "相同" else "**不同**"))
  # V70h
  R7 <- "C:/mover/release/public_release_r7"; fin7 <- if (dir.exists(R7)) list.files(R7, recursive = TRUE, all.files = TRUE, no.. = TRUE) else character()
  N7 <- c("protocol/U67_plan.md", "R/U67_run.R", "R/U67_finalize.R", "protocol/U68_plan.md", "R/U68_run_A.R", "R/U68_run_B.R", "R/U68_run_C.R", "R/U68_finalize.R", "R/U68_compare.R", "R/U68_figure_data.R", "manuscript/_u68_build/U68_run.sh",
          "output_safe/U68_runs_compare.md", "output_safe/U68_comparison.md", "output_safe/U68_comparison_rows.csv")
  cnt7 <- c(cases = sum(grepl("^manuscript/v4_input/U68_cases/", fin7)), expected = sum(grepl("^manuscript/v4_input/U68_expected/", fin7)), out = sum(grepl("^output_safe/U68/", fin7)), fig = sum(grepl("^manuscript/_supp_parts/U68_figure_data/.*[.]csv$", fin7)))
  RP7 <- rdm(file.path(OUT_DIR, "U69_release_post.md"))
  okH <- all(N7 %in% fin7) && identical(unname(cnt7), c(10L, 8L, 9L, 11L)) && !any(grepl("_u68_build/(dev|figure_rerun)", fin7)) && any(grepl("对整个草稿再扫描：**问题 0 处**", RP7, fixed = TRUE))
  chk("V70h", "R26：代码包 r7 包含 U67 的计划与脚本，以及补充 01 第 8 节所列的 U68 文件（合成输入 10、期望值 8、output_safe/U68 9、比较报告 3、图中数值 11）；再扫描问题 0 处", okH,
      sprintf("草稿 %d 个文件；所需文件缺 %d 个；各类 %s；再扫描问题 0 处：%s", length(fin7), sum(!N7 %in% fin7), paste(sprintf("%s %d", names(cnt7), cnt7), collapse = "、"), if (any(grepl("**问题 0 处**", RP7, fixed = TRUE))) "是" else "**否**"))
  # V70i
  gl <- function(...) suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE))
  tP <- as.numeric(gl("log", "-1", "--format=%ct", "u68-program-r1^{commit}"))
  fa <- tail(gl("log", "--diff-filter=A", "--format=%H %ct", "--", "manuscript/v4_input/U68_expected"), 1); tA <- if (length(fa)) as.numeric(sub("^[0-9a-f]+ ", "", fa)) else NA
  tC <- suppressWarnings(as.numeric(system2("powershell", c("-NoProfile", "-Command", shQuote("[DateTimeOffset]::new((Get-Item 'manuscript/v4_input/U68_expected').CreationTimeUtc).ToUnixTimeSeconds()")), stdout = TRUE)))
  fmt <- function(t) format(as.POSIXct(t, origin = "1970-01-01", tz = "Asia/Shanghai"), "%Y-%m-%d %H:%M:%S")
  okI <- length(tP) == 1 && length(tC) == 1 && !is.na(tA) && !is.na(tC) && tP < tC && tP < tA && all(vapply(c(fmt(tP), fmt(tC), fmt(tA)), function(s) grepl(s, SUMJ, fixed = TRUE), TRUE))
  chk("V70i", "R26（U68 揭盲顺序）：tag u68-program-r1 的提交早于 U68_expected 文件夹的创建时间，也早于包含其中文件的第一次提交；R26_summary.md 写出这三个时间", okI,
      sprintf("u68-program-r1 提交 %s；文件夹创建 %s；第一次包含其文件的提交 %s（%s）；summary 写出三个时间：%s", if (length(tP)) fmt(tP) else "—", if (length(tC) && !is.na(tC)) fmt(tC) else "—", if (!is.na(tA)) fmt(tA) else "—",
        substr(paste(fa, collapse = ""), 1, 7), if (all(vapply(c(fmt(tP), if (length(tC) && !is.na(tC)) fmt(tC) else "x", if (!is.na(tA)) fmt(tA) else "x"), function(s) grepl(s, SUMJ, fixed = TRUE), TRUE))) "是" else "**否**"))
  # V70j
  s2 <- sec(S01, "## 2. "); B2 <- blocks(S01, s2[1], s2[2]); nzq <- function(s) chartr("’‘“” ", "''\"\" ", s)
  wnum <- function(s) regmatches(s, regexec("abstract ([0-9]+), introduction ([0-9]+), discussion ([0-9,]+), body of text excluding abstract and references ([0-9,]+)", s))[[1]][-1]
  TRC <- tryCatch(readRDS(file.path(MS, "_v17_build", "U69_text_record.rds")), error = function(e) NULL)
  wl <- M17[startsWith(M17, "**Word counts:**")]
  okJ <- length(B2) == 2 && all(vapply(B2, function(b) length(b) == 1 && noc(M17, b) == 1 && noc(PDJ, nzq(b)) == 1, TRUE)) && length(wl) == 1 && identical(wnum(wl), c("398", "383", "995", "3,888")) &&
    !is.null(TRC) && identical(as.numeric(unlist(TRC$W[c("abs", "intro", "disc", "body")])), c(398, 383, 995, 3888))
  chk("V70j", "R26：D1、D2 的新文在 v17 正文 md 与 docx 中各出现一次；字数行的四个数等于组装脚本的计数（398、383、995、3,888）", okJ,
      sprintf("D1、D2 在 md 中 %s 次、docx 中 %s 次；字数行 %s", paste(vapply(B2, function(b) noc(M17, b), 0), collapse = "/"), paste(vapply(B2, function(b) noc(PDJ, nzq(b)), 0), collapse = "/"), paste(wnum(wl), collapse = "、")))
  # V70k
  s4 <- sec(S01, "## 4. "); B4 <- blocks(S01, s4[1], s4[2]); s5b <- sec(S01, "## 5. "); B5b <- blocks(S01, s5b[1], s5b[2])
  P28 <- if (length(B4) == 5) B4[[5]][nzchar(B4[[5]])] else character()
  rows <- if (length(B5b) == 2) B5b[[1]] else character(); rok <- vapply(c("u68-plan-r1", "u68-program-r1", "u68-r1"), function(t) { r <- rows[startsWith(rows, sprintf("| `%s` | ", t))]
    c1 <- gl("rev-parse", "--short", paste0(t, "^{commit}")); d1 <- gl("log", "-1", "--format=%cd", "--date=format:%Y-%m-%d", paste0(t, "^{commit}"))
    length(r) == 1 && startsWith(r, sprintf("| `%s` | %s | %s | ", t, c1, d1)) && sum(S17 == r) == 1 }, TRUE)
  okK <- length(B4) == 5 && sum(S17 == B4[[2]]) == 1 && noc(S17, B4[[4]]) == 1 && noc(S17, B4[[3]]) == 0 && sum(S17 == B4[[1]]) == 0 && length(P28) == 3 && all(vapply(P28, function(p) sum(S17 == p) == 1, TRUE)) &&
    length(B5b) == 2 && sum(S17 == B5b[[2]]) == 1 && all(rok)
  chk("V70k", "R26：S2.8 的标题、首句与新段同补充 01 第 4 节逐字；S2.7 有 U68 一条；S2.2 的三行 U68 tag，提交号与日期与仓库相同", okK,
      sprintf("标题 %s；首句 %s；新段 %d / 3；S2.7 的 U68 一条 %s；S2.2 三行 %s", if (length(B4) == 5 && sum(S17 == B4[[2]]) == 1) "在" else "**不在**", if (length(B4) == 5 && noc(S17, B4[[4]]) == 1) "在" else "**不在**",
        sum(vapply(P28, function(p) sum(S17 == p) == 1, TRUE)), if (length(B5b) == 2 && sum(S17 == B5b[[2]]) == 1) "在" else "**不在**", paste(ifelse(rok, "相符", "**不符**"), collapse = "/")))
  # V70l
  s3 <- sec(S01, "## 3. "); B3 <- blocks(S01, s3[1], s3[2]); N3 <- if (length(B3) == 2) sub("`R_exposure_engine.R:<行号>`", "`R_exposure_engine.R:35`", B3[[2]], fixed = TRUE) else ""
  okL <- length(B3) == 2 && noc(S17, N3) == 1 && noc(S17, B3[[1]]) == 0 && grepl("R_exposure_engine.R", SUMJ, fixed = TRUE) && grepl("第 3 节四条", SUMJ, fixed = TRUE) && grepl("与 S7「Adequate blood-pressure data」新文一致", SUMJ, fixed = TRUE)
  chk("V70l", "R26：S7「Adequate blood-pressure data」的新文在、原文不在；R26_summary.md 引用了补充 01 第 3 节四条所对应的代码行，并写明与新文一致", okL,
      sprintf("新文 %d 处、原文 %d 处；summary 引用代码行并写明一致：%s", noc(S17, N3), if (length(B3) == 2) noc(S17, B3[[1]]) else NA, if (grepl("与 S7「Adequate blood-pressure data」新文一致", SUMJ, fixed = TRUE)) "是" else "**否**"))
  # V70m
  s7b <- sec(S01, "## 7. "); B7b <- blocks(S01, s7b[1], s7b[2])
  okM <- length(B7b) == 5 && noc(S17, B7b[[2]]) == 1 && noc(S17, B7b[[4]]) == 1 && all(vapply(B7b[[5]], function(r) sum(S17 == r) == 1, TRUE)) && noc(S17, "3.1 to 8.7") == 0
  chk("V70m", "R26：Box S1 的四处新文都在；「3.1 to 8.7」不在", okM, sprintf("新文 %s；「3.1 to 8.7」%d 处", if (length(B7b) == 5) paste(c(noc(S17, B7b[[2]]), noc(S17, B7b[[4]]), vapply(B7b[[5]], function(r) sum(S17 == r), 0L)), collapse = "/") else "—", noc(S17, "3.1 to 8.7")))
})

# 2026-11-08（U69 / R26；Claude 对 R26 待决定第零节第 2 条的答复 (b)；校验脚本只追加，上面的定义与检查保留不动）：
#   V70i 用 system2() 调用 git 时，参数「--format=%H %ct」含空格而没有加引号，git 报错（状态 128），取不到「第一次包含 U68_expected 中文件的提交」的时间，所以 V70i 总是不通过。
#   V70i 不改，记作已知不通过项，与 V28d 并列；此后 99_verify 中只允许 V28d、V70i 不通过。
#   V70n：与 V70i 同一检查、同一判断（u68-program-r1 的提交早于 U68_expected 文件夹的创建时间，也早于包含其中文件的第一次提交；R26_summary.md 写出这三个时间），只把该参数用 shQuote() 加上引号
local({
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  SUMJ <- paste(rdm(file.path(MS, "v4_input", "R26_summary.md")), collapse = "\n")
  gl <- function(...) suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE))
  tP <- as.numeric(gl("log", "-1", "--format=%ct", "u68-program-r1^{commit}"))
  fa <- tail(gl("log", "--diff-filter=A", shQuote("--format=%H %ct"), "--", "manuscript/v4_input/U68_expected"), 1); tA <- if (length(fa)) as.numeric(sub("^[0-9a-f]+ ", "", fa)) else NA
  tC <- suppressWarnings(as.numeric(system2("powershell", c("-NoProfile", "-Command", shQuote("[DateTimeOffset]::new((Get-Item 'manuscript/v4_input/U68_expected').CreationTimeUtc).ToUnixTimeSeconds()")), stdout = TRUE)))
  fmt <- function(t) format(as.POSIXct(t, origin = "1970-01-01", tz = "Asia/Shanghai"), "%Y-%m-%d %H:%M:%S")
  okN <- length(tP) == 1 && length(tC) == 1 && !is.na(tA) && !is.na(tC) && tP < tC && tP < tA && all(vapply(c(fmt(tP), fmt(tC), fmt(tA)), function(s) grepl(s, SUMJ, fixed = TRUE), TRUE))
  chk("V70n", "R26（U68 揭盲顺序；接替 V70i，参数加引号）：tag u68-program-r1 的提交早于 U68_expected 文件夹的创建时间，也早于包含其中文件的第一次提交；R26_summary.md 写出这三个时间", okN,
      sprintf("u68-program-r1 提交 %s；文件夹创建 %s；第一次包含其文件的提交 %s（%s）；summary 写出三个时间：%s", if (length(tP)) fmt(tP) else "—", if (length(tC) && !is.na(tC)) fmt(tC) else "—", if (!is.na(tA)) fmt(tA) else "—",
        substr(paste(fa, collapse = ""), 1, 7), if (!is.na(tA) && length(tC) && !is.na(tC) && all(vapply(c(fmt(tP), fmt(tC), fmt(tA)), function(s) grepl(s, SUMJ, fixed = TRUE), TRUE))) "是" else "**否**"))
})

# V71（U68b，2026-11-08；U68b 指令第 6 节；只追加）：作者手算的 3 个新测例（合成数据；计划 protocol/U68b_plan.md，tag u68b-plan-r1）
#   V71a：U68b_expected_sealed.zip 的 MD5 与 U68b_MD5.txt 相同；v4_input/U68b_expected 文件夹的创建时间（Windows CreationTime）与第一次包含其中文件的提交，都晚于 tag u68b-program-r1
#   V71b：tag u68b-author-r1 早于 u68b-program-r1（时间早，且是其祖先），也早于 R/U68b_run_A.R 的第一次运行（运行链第一次运行的控制台记录 U68b_run1_A_try1.txt 的创建时间；运行链日志有 START；
#         没有 manuscript/_u68b_build/dev* 调试运行）
#   V71c：两次运行（derived_local/U68b/run1、run2）的全部输出逐字节相同（4 个文件），output_safe/U68b/ 的副本与 run1 相同；R/U68b_run_A.R 中不出现真实数据的路径（同 V69b 的名单；
#         derived_local/ 只允许 derived_local/U68b/；U_REAL_OUTCOME 只在检查为空的一行；附阳性对照）；两次运行的日志都有「输入路径检查通过」「U_REAL_OUTCOME 为空」
#   git 参数中含空格的都用 shQuote()（V70i 的教训）
local({
  md5 <- function(f) unname(tools::md5sum(f))
  rdm <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  gl <- function(...) suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE))
  ct <- function(p) suppressWarnings(as.numeric(system2("powershell", c("-NoProfile", "-Command", shQuote(sprintf("[DateTimeOffset]::new((Get-Item '%s').CreationTimeUtc).ToUnixTimeSeconds()", p))), stdout = TRUE)))
  fmt <- function(t) if (length(t) == 1 && !is.na(t)) format(as.POSIXct(t, origin = "1970-01-01", tz = "Asia/Shanghai"), "%Y-%m-%d %H:%M:%S") else "—"
  V4 <- file.path(MS, "v4_input")
  # V71a
  ML <- rdm(file.path(V4, "U68b_MD5.txt")); mz <- sub("\\s.*$", "", grep("U68b_expected_sealed.zip$", ML, value = TRUE))
  ZIP <- file.path(V4, "U68b_expected_sealed.zip"); zok <- length(mz) == 1 && file.exists(ZIP) && md5(ZIP) == mz
  tP <- as.numeric(gl("log", "-1", "--format=%ct", "u68b-program-r1^{commit}"))
  fa <- tail(gl("log", "--diff-filter=A", shQuote("--format=%H %ct"), "--", "manuscript/v4_input/U68b_expected"), 1); tE <- if (length(fa) == 1) as.numeric(sub("^[0-9a-f]+ ", "", fa)) else NA
  tC <- ct("manuscript/v4_input/U68b_expected")
  okA <- zok && length(tP) == 1 && length(tC) == 1 && !is.na(tC) && !is.na(tE) && tC > tP && tE > tP
  chk("V71a", "U68b：封存的期望值 MD5 与 U68b_MD5.txt 相同；U68b_expected 文件夹的创建与第一次包含其文件的提交都晚于 tag u68b-program-r1", okA,
      sprintf("封存文件 MD5 %s；u68b-program-r1 提交 %s；文件夹创建 %s；第一次包含其文件的提交 %s（%s）", if (zok) "相同" else "**不同或不存在**", fmt(tP), fmt(tC), fmt(tE), substr(paste(fa, collapse = ""), 1, 7)))
  # V71b
  tAu <- as.numeric(gl("log", "-1", "--format=%ct", "u68b-author-r1^{commit}"))
  anc <- system2("git", c("merge-base", "--is-ancestor", "u68b-author-r1", "u68b-program-r1")) == 0L
  B <- file.path(MS, "_u68b_build"); T1 <- file.path(B, "U68b_run1_A_try1.txt"); tR <- if (file.exists(T1)) ct(T1) else NA
  dev <- list.files(B, "^dev[0-9]+$", include.dirs = TRUE); RL <- rdm(file.path(B, "U68b_run_log.txt"))
  okB <- length(tAu) == 1 && length(tP) == 1 && tAu < tP && anc && length(tR) == 1 && !is.na(tR) && tAu < tR && !length(dev) && any(grepl("] START$", RL))
  chk("V71b", "U68b：tag u68b-author-r1 早于 u68b-program-r1（且是其祖先），也早于 R/U68b_run_A.R 的第一次运行；没有调试运行", okB,
      sprintf("u68b-author-r1 提交 %s；第一次运行（U68b_run1_A_try1.txt 创建）%s；u68b-program-r1 提交 %s；祖先：%s；调试运行目录 %d 个", fmt(tAu), fmt(tR), fmt(tP), if (anc) "是" else "**否**", length(dev)))
  # V71c
  R1 <- file.path("derived_local", "U68b", "run1"); R2 <- file.path("derived_local", "U68b", "run2"); OS <- file.path(OUT_DIR, "U68b")
  EXPF <- c("U68_program_eligibility.csv", "U68_program_exposure.csv", "U68_program_traces.csv", "U68_run_A_log.md")
  f1 <- sort(list.files(R1, all.files = TRUE, no.. = TRUE)); f2 <- sort(list.files(R2, all.files = TRUE, no.. = TRUE)); f3 <- sort(list.files(OS, all.files = TRUE, no.. = TRUE))
  c_ok <- setequal(f1, EXPF) && identical(f1, f2) && identical(f1, f3) && identical(md5(file.path(R1, f1)), md5(file.path(R2, f2))) && identical(md5(file.path(R1, f1)), md5(file.path(OS, f3)))
  BAN <- c("vitaldb_local", "C:/vitaldb", "patient_information", "patient_visit", "patient_history", "patient_labs", "patient_medications", "patient_post_op", "flow_bp_parts", "uc0b_bp_parts",
           "uc0b2_bp_parts", "clinical_data", "bp_readings_r2", "trks_raw", "EPIC_MRN_PAT_ID", "U26_results", "U29_real", "exposure_ioh", "analysis_data", "C0b3_confirm", "find_file(", "VITALDB_DIR", "DATA_DIR", "LOCAL_DIR")
  scan1 <- function(s) { h <- BAN[vapply(BAN, function(b) any(grepl(b, s, fixed = TRUE)), TRUE)]
    if (any(grepl("derived_local/", gsub("derived_local/U68b/", "", s, fixed = TRUE), fixed = TRUE))) h <- c(h, "derived_local/")
    u <- grep("U_REAL_OUTCOME", s, fixed = TRUE); if (length(u) != 1 || !grepl("nzchar(Sys.getenv(\"U_REAL_OUTCOME\"))", s[u], fixed = TRUE) || grepl("Sys.setenv", s[u], fixed = TRUE)) h <- c(h, "U_REAL_OUTCOME")
    h }
  ctl <- setequal(scan1(c('x <- fread("derived_local/U29_real/a.csv")', 'if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) stop("x")')), c("U29_real", "derived_local/")) &&
    !length(scan1(c('OUT <- "derived_local/U68b/run1"', 'if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) stop("x")'))) && identical(scan1(c('y <- 1', 'z <- 2')), "U_REAL_OUTCOME")
  SC <- file.path("R", "U68b_run_A.R"); hits <- if (file.exists(SC)) scan1(rdm(SC)) else "（文件不存在）"
  lg_ok <- vapply(file.path(c(R1, R2), "U68_run_A_log.md"), function(f) { x <- rdm(f); any(grepl("输入路径检查通过", x, fixed = TRUE)) && any(x == "- U_REAL_OUTCOME 为空") }, TRUE)
  chk("V71c", "U68b：两次运行的全部输出逐字节相同（4 个文件），output_safe/U68b/ 的副本与 run1 相同；R/U68b_run_A.R 中不出现真实数据的路径（同 V69b 的名单，附阳性对照）；两次运行的日志都有「输入路径检查通过」「U_REAL_OUTCOME 为空」",
      c_ok && ctl && !length(hits) && all(lg_ok),
      sprintf("run1 %d 个、run2 %d 个、output_safe/U68b %d 个文件，逐字节相同：%s；阳性对照 %s；脚本命中 %s；运行日志 %d / 2 含两行", length(f1), length(f2), length(f3), if (c_ok) "是" else "**否**",
        if (ctl) "通过" else "**不通过**", if (length(hits)) paste(hits, collapse = "、") else "无", sum(lg_ok)))
})

# V71d、V72（U71，2026-11-08；只追加）：作者从原始记录人工核对 6 例真实病例（方案 protocol/U71_plan.md，tag u71-plan-r1；补充说明 protocol/U71_plan_addendum_01.md，tag u71-plan-add1）
#   V71d（U71 补充 01 第 3 项）：tag u71-plan-add1 中的 protocol/U71_plan_addendum_01.md 的 MD5 与输入相同（d0113c3c…），且该 tag 的提交时间早于 u71-author-r1（后者还不存在时只核对前一半）
#   V72a–V72c 是 U71 指令第 2 版第 6 节的「V71a–V71c」：这三个编号已由 U68b 使用（上一段），所以改用 V72a–V72c，内容照指令
#   V72a：tag u71-plan-r1（或 u71-plan-r2）中的 protocol/U71_plan.md 与方案第 2 版的 MD5 相同（5534efcf…）
#   V72b：git 中没有 derived_local/ 下的任何文件（当前索引与全部引用的历史）
#   V72c：output_safe/ 中以 U71 开头的文件不含病例单中的任何病例键（在内存中读取病例单，全词检索，只报告命中数，应为 0）；另检索 manuscript/_u71_build/、protocol/U71*、
#         U71_summary.md 与 u71-plan-r1 之后的提交信息（只报告命中数）
local({
  md5 <- function(f) unname(tools::md5sum(f))
  gl <- function(...) suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE))
  gshow_md5 <- function(spec) { tf <- tempfile(); st <- suppressWarnings(system2("git", c("show", spec), stdout = tf, stderr = FALSE)); if (!identical(as.integer(st), 0L) || !file.exists(tf)) return(NA_character_); md5(tf) }
  tct <- function(tag) { x <- gl("log", "-1", "--format=%ct", paste0(tag, "^{commit}")); if (length(x) == 1 && grepl("^[0-9]+$", x)) as.numeric(x) else NA_real_ }
  fmt <- function(t) if (!is.na(t)) format(as.POSIXct(t, origin = "1970-01-01", tz = "Asia/Shanghai"), "%Y-%m-%d %H:%M:%S") else "—"
  # V71d
  mA <- gshow_md5("u71-plan-add1:protocol/U71_plan_addendum_01.md"); tA <- tct("u71-plan-add1"); tAu <- tct("u71-author-r1")
  okD <- identical(mA, "d0113c3c0f7267b13b99e5d39462d7b6") && !is.na(tA) && (is.na(tAu) || tA < tAu)
  chk("V71d", "U71 补充 01：tag u71-plan-add1 中的补充说明 MD5 与输入相同，且该 tag 的提交早于 u71-author-r1（后者不存在时只核对前一半）", okD,
      sprintf("补充说明 MD5 %s；u71-plan-add1 提交 %s；u71-author-r1 %s", if (is.na(mA)) "—" else mA, fmt(tA), if (is.na(tAu)) "还不存在（只核对前一半）" else sprintf("提交 %s，早于它：%s", fmt(tAu), if (!is.na(tA) && tA < tAu) "是" else "**否**")))
  # V72a
  tagp <- if (length(gl("tag", "-l", "u71-plan-r2"))) "u71-plan-r2" else "u71-plan-r1"; mP <- gshow_md5(paste0(tagp, ":protocol/U71_plan.md"))
  chk("V72a", "U71（指令第 2 版的 V71a）：tag u71-plan-r1（或 r2）中的 protocol/U71_plan.md 与方案第 2 版的 MD5 相同", identical(mP, "5534efcf82a9e79d36f824246de457d7"),
      sprintf("%s：MD5 %s", tagp, if (is.na(mP)) "—" else mP))
  # V72b
  lsf <- gl("ls-files", "--", "derived_local"); hist <- gl("log", "--all", "--format=%H", "--name-only", "--", "derived_local"); hist <- hist[nzchar(hist)]
  chk("V72b", "U71（指令第 2 版的 V71b）：git 中没有 derived_local/ 下的任何文件（当前索引与全部引用的历史）", !length(lsf) && !length(hist),
      sprintf("当前索引 %d 个；全部历史中涉及的记录 %d 条", length(lsf), length(hist)))
  # V72c
  FL <- file.path("derived_local", "U71", "U71_病例单.csv")
  keys <- if (file.exists(FL)) unique(data.table::fread(FL, colClasses = "character", encoding = "UTF-8", showProgress = FALSE)[["病例键"]]) else character()
  hitn <- function(txt) sum(vapply(keys, function(k) sum(lengths(regmatches(txt, gregexpr(sprintf("(?<![[:alnum:]_.,])%s(?![[:alnum:]_]|[.,][0-9])", k), txt, perl = TRUE)))), 0L))
  rdt <- function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  F1 <- list.files(OUT_DIR, "^U71", full.names = TRUE); F1 <- F1[!dir.exists(F1)]
  F2 <- c(list.files(file.path(MS, "_u71_build"), full.names = TRUE), list.files("protocol", "^U71", full.names = TRUE), file.path(MS, "v4_input", "U71_summary.md")); F2 <- F2[file.exists(F2) & !dir.exists(F2)]
  msg <- paste(gl("log", "--format=%B", "u71-plan-r1^..HEAD"), collapse = "\n")
  h1 <- sum(vapply(F1, function(f) hitn(rdt(f)), 0L)); h2 <- sum(vapply(F2, function(f) hitn(rdt(f)), 0L)); h3 <- hitn(msg)
  okC <- length(keys) == 6L && length(F1) >= 1 && h1 == 0 && h2 == 0 && h3 == 0
  chk("V72c", "U71（指令第 2 版的 V71c）：output_safe/ 中以 U71 开头的文件不含病例单中的任何病例键（另检索 _u71_build、protocol/U71*、U71_summary 与本轮提交信息）；只报告命中数", okC,
      sprintf("病例单读入 %d 个键（不显示）；output_safe/U71* %d 个文件，命中 %d；其他 %d 个文件，命中 %d；提交信息命中 %d", length(keys), length(F1), h1, length(F2), h2, h3))
})

# V72d（U71 补充 02 第 1 节，2026-11-09；只追加；V72d 是下一个空号）：tag u71-plan-add2 中的 protocol/U71_plan_addendum_02.md 的 MD5 与输入相同（e526cf41…），
#   且该 tag 的提交时间早于 u71-author-r1（后者还不存在时只核对前一半）
local({
  md5 <- function(f) unname(tools::md5sum(f))
  gl <- function(...) suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE))
  gshow_md5 <- function(spec) { tf <- tempfile(); st <- suppressWarnings(system2("git", c("show", spec), stdout = tf, stderr = FALSE)); if (!identical(as.integer(st), 0L) || !file.exists(tf)) return(NA_character_); md5(tf) }
  tct <- function(tag) { x <- gl("log", "-1", "--format=%ct", paste0(tag, "^{commit}")); if (length(x) == 1 && grepl("^[0-9]+$", x)) as.numeric(x) else NA_real_ }
  fmt <- function(t) if (!is.na(t)) format(as.POSIXct(t, origin = "1970-01-01", tz = "Asia/Shanghai"), "%Y-%m-%d %H:%M:%S") else "—"
  m2 <- gshow_md5("u71-plan-add2:protocol/U71_plan_addendum_02.md"); t2 <- tct("u71-plan-add2"); tAu <- tct("u71-author-r1")
  ok <- identical(m2, "e526cf41b0d5f8d733cf08f283155ac2") && !is.na(t2) && (is.na(tAu) || t2 < tAu)
  chk("V72d", "U71 补充 02：tag u71-plan-add2 中的补充说明 02 MD5 与输入相同，且该 tag 的提交早于 u71-author-r1（后者不存在时只核对前一半）", ok,
      sprintf("补充说明 02 MD5 %s；u71-plan-add2 提交 %s；u71-author-r1 %s", if (is.na(m2)) "—" else m2, fmt(t2), if (is.na(tAu)) "还不存在（只核对前一半）" else sprintf("提交 %s，早于它：%s", fmt(tAu), if (!is.na(t2) && t2 < tAu) "是" else "**否**")))
})

# V72e（U71 补充 03 第 1 节，2026-11-09；只追加；V72e 是下一个空号）：tag u71-plan-add3 中的 protocol/U71_plan_addendum_03.md 的 MD5 与输入相同（7aa4b444…），
#   且该 tag 的提交时间早于 u71-author-r1（后者还不存在时只核对前一半）
local({
  md5 <- function(f) unname(tools::md5sum(f))
  gl <- function(...) suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE))
  gshow_md5 <- function(spec) { tf <- tempfile(); st <- suppressWarnings(system2("git", c("show", spec), stdout = tf, stderr = FALSE)); if (!identical(as.integer(st), 0L) || !file.exists(tf)) return(NA_character_); md5(tf) }
  tct <- function(tag) { x <- gl("log", "-1", "--format=%ct", paste0(tag, "^{commit}")); if (length(x) == 1 && grepl("^[0-9]+$", x)) as.numeric(x) else NA_real_ }
  fmt <- function(t) if (!is.na(t)) format(as.POSIXct(t, origin = "1970-01-01", tz = "Asia/Shanghai"), "%Y-%m-%d %H:%M:%S") else "—"
  m3 <- gshow_md5("u71-plan-add3:protocol/U71_plan_addendum_03.md"); t3 <- tct("u71-plan-add3"); tAu <- tct("u71-author-r1")
  ok <- identical(m3, "7aa4b44435a43f5bba7b36675f26e696") && !is.na(t3) && (is.na(tAu) || t3 < tAu)
  chk("V72e", "U71 补充 03：tag u71-plan-add3 中的补充说明 03 MD5 与输入相同，且该 tag 的提交早于 u71-author-r1（后者不存在时只核对前一半）", ok,
      sprintf("补充说明 03 MD5 %s；u71-plan-add3 提交 %s；u71-author-r1 %s", if (is.na(m3)) "—" else m3, fmt(t3), if (is.na(tAu)) "还不存在（只核对前一半）" else sprintf("提交 %s，早于它：%s", fmt(tAu), if (!is.na(t3) && t3 < tAu) "是" else "**否**")))
})

# V72f–V72n（v18 试组装第 8 步，2026-11-15；只追加；V72f 是下一个空号）
# V72f：输入文件（manuscript/v18_input/）的 MD5 与指令及补充 01 所列相同
local({
  md5 <- function(f) unname(tools::md5sum(f)); P <- file.path("manuscript", "v18_input")
  EXP <- c("main_text_r30b.md" = "5b05fe63cae6f931ecac36285edf76f6", "补充材料改动稿_S1-S30_20261115.md" = "1f3621fad40e1c76d916f9f5158cfff1", "A14_AI使用记录_合并稿.md" = "884b58751a7c7bceef1314570a4c82d6",
           "v18待改清单_作者改写之外.md" = "a9226de080675966f146ba7660eefa72", "给ClaudeCode的指令_v18试组装_20261115.md" = "24c8cef1f58d855be500f1a72b394f70", "给ClaudeCode的指令_v18试组装_补充01_20261115.md" = "cf03c1d0a8a23b9f8de34f3c617ffaac")
  got <- vapply(names(EXP), function(f) if (file.exists(file.path(P, f))) md5(file.path(P, f)) else NA_character_, "")
  chk("V72f", "v18 试组装：输入的四个文件与指令、补充 01 的 MD5 与指令所列相同", identical(unname(got), unname(EXP)), paste(sprintf("%s %s", names(EXP), ifelse(got == EXP, "相同", "**不同**")), collapse = "；"))
})
# V72g、V72j、V72k：正文 v18-pre 与 r30b 只差 R18-1、R18-2；四句各恰好一次；[待确认 10 处
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  R30 <- rd(file.path("manuscript", "v18_input", "main_text_r30b.md")); V <- rd(file.path("manuscript", "manuscript_v18pre.md"))
  a1 <- "[待确认：作者审阅并批准全部分析决定后保留此句：] "; a2 <- "(1,326 of 1,363 in C; 725 of 745 in F)."; b2 <- "(1,326 of 1,363 in C; 725 of 745 in F; Supplement S7)."
  X <- gsub(a2, b2, gsub(a1, "", R30, fixed = TRUE), fixed = TRUE)
  chk("V72g", "正文 v18-pre：r30b 去掉 R18-1 的占位、R18-2 加「; Supplement S7」之后逐行相同（两处原文在 r30b 中各恰好一次）", nocc(R30, a1) == 1 && nocc(R30, a2) == 1 && identical(X, V), sprintf("%d 行；逐行相同：%s", length(V), if (identical(X, V)) "是" else "**否**"))
  FOUR <- c("we sampled reconstructed arterial records at the cuff recording times of other MOVER patients and compared 5- and 15-minute arterial-only carry-forward.",
    "of masked replicates of reference-flagged arterial records were classified as not flagged regardless in the confirmation, discovery and VitalDB cohorts (127, 88 and 225 patients).",
    "changed the indeterminate proportion by −12.4, −12.8 and −14.7 percentage points among all eligible records and classification as not flagged regardless among masked replicates of reference-flagged records by 2.0, 1.0 and 2.8 points (paired 95% CIs, Supplement S11).",
    "The range from H to H + U can err in both directions: uncovered minutes count as possibly below 65 mmHg, even between normal readings, while carry-forward can undercount or overcount hypotensive minutes.")
  n4 <- vapply(FOUR, function(s) nocc(V, s), 0); n4r <- vapply(FOUR, function(s) nocc(R30, s), 0)
  chk("V72j", "正文 v18-pre：U44 三句与讨论 two directions 一句各恰好一次，与 r30b 逐字相同", all(n4 == 1) && all(n4r == 1), sprintf("v18-pre %s；r30b %s", paste(n4, collapse = "/"), paste(n4r, collapse = "/")))
  chk("V72k", "正文 v18-pre：「[待确认」恰好 10 处（删去 R18-1 之后）", nocc(V, "[待确认") == 10, sprintf("%d 处", nocc(V, "[待确认")))
})
# V72h：字数（项目的字数脚本与按空格分词两种）与上限；正文主体项目计数不超过 3,958（补充 01：管上限的是较大的一种，两种都 ≤4,000）
local({
  x <- readLines(file.path(OUT_DIR, "U72_text.md"), encoding = "UTF-8", warn = FALSE)
  p <- x[grepl("^- 字数（组装脚本的算法）：", x)]; s <- x[grepl("^- 按空格分词", x)]
  num <- function(l) as.numeric(gsub(",", "", regmatches(l, gregexpr("[0-9][0-9,]*", sub("；指令.*$", "", sub("^.*）：", "", l))))[[1]][1:4]))
  ok <- length(p) == 1 && length(s) == 1 && { a <- num(p); b <- num(s); all(!is.na(c(a, b))) && all(pmax(a, b) <= c(400, 400, 1000, 4000)) && a[4] <= 3958 }
  chk("V72h", "字数：项目脚本与按空格分词两种都不超过上限（400、400、1,000、4,000）；项目脚本的正文主体不超过 3,958", ok, paste(c(p, s), collapse = "；"))
})
# V72i：正文首次引用顺序 1–38，参考文献 38 条
local({
  V <- readLines(file.path("manuscript", "manuscript_v18pre.md"), encoding = "UTF-8", warn = FALSE)
  a <- which(V == "## Abstract"); b <- which(V == "## References"); e <- which(V == "---" & seq_along(V) > b)[1]
  sup <- unlist(regmatches(V[a:(b - 1)], gregexpr("<sup>[^<]+</sup>", V[a:(b - 1)]))); sup <- gsub("<sup>|</sup>", "", sup)
  ex <- unlist(lapply(strsplit(sup, ","), function(z) unlist(lapply(trimws(z), function(t) { r <- as.integer(strsplit(t, "[-–]")[[1]]); if (length(r) == 2) r[1]:r[2] else r }))))
  first <- unique(ex); nref <- sum(grepl("^[0-9]+[.] ", V[b:e]))
  chk("V72i", "正文 v18-pre：首次引用顺序为 1–38，参考文献 38 条", !anyNA(ex) && identical(first, 1:38) && nref == 38, sprintf("首次引用 %d 个不同编号；顺序为 1–%d：%s；参考文献 %d 条", length(first), length(first), if (identical(first, seq_along(first))) "是" else "否", nref))
})
# V72l：补充材料与在线档案中没有被取代各版的新文（改动稿：S-2 (c) 的 U71 段、S-7 各版、S-9 与 S-9（补）、S-10 第 1、2 版、S-14 第 2、3 版）
local({
  rd <- function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  S <- rd(file.path("manuscript", "supplement_v18pre.md")); A <- rd(file.path("manuscript", "online_archive_v18pre.md"))
  BAD <- c("Recomputation of study cases by the first author", "the most recent public version of BP-03 that states its artifact and baseline rules", "whose artifact and baseline rules can be read without sign-in",
    "its exclusions list a baseline MAP below 60 mmHg", "Simulated independent peer review of draft v17; received the main text with figures and Supplementary File 1 only",
    "the first author reviewed in depth the [N] analytic decisions", "were checked for terms on third-party software and cloud services before submission", "[AUTHOR: result of checking the signed agreements",
    "under either rule, classifications changed only from not flagged regardless to indeterminate", "uncovered time rose in up to 31, 21 and [n_V]")
  hit <- BAD[vapply(BAD, function(b) grepl(b, S, fixed = TRUE) || grepl(b, A, fixed = TRUE), TRUE)]
  chk("V72l", "补充材料与在线档案 v18-pre 中没有被取代各版（与待定各条）的新文", !length(hit), if (length(hit)) paste(hit, collapse = "；") else sprintf("查 %d 个特征句，0 处", length(BAD)))
})
# V72m：代码仓库干净版本的标识符扫描为零命中，清单已写；V72n：S-22 补扫为零命中；汉字检查通过
local({
  rd <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  r1 <- rd(file.path(OUT_DIR, "U72_repo_scan.md")); inv <- file.path("manuscript", "submission", "10_records_internal", "代码仓库清单_v18试组装.md")
  chk("V72m", "代码仓库干净版本（C:/mover/ioh-indicator-computation）的标识符扫描为零命中，清单已写", any(r1 == "结论：所有对象都没有命中。") && file.exists(inv), paste(grep("^扫描时间|^结论", r1, value = TRUE), collapse = "；"))
  r2 <- rd(file.path(OUT_DIR, "U72_id_rescan.md")); r3 <- rd(file.path(OUT_DIR, "U72_han_check.md"))
  chk("V72n", "S-22 补扫为零命中；试组装的汉字只在 [待确认…]、[待定：…]、[v18：…] 之内", any(r2 == "结论：所有对象都没有命中。") && any(startsWith(r3, "结论：PASS")),
      paste(c(grep("^扫描时间|^结论", r2, value = TRUE), grep("^结论", r3, value = TRUE)), collapse = "；"))
})
# V72o：V44（U72_v44_check：v18-pre，含表 S11.8i 的另加一项）与文献核对（U72_ref_check：六篇对 Crossref，参考文献 1–38）结论 PASS；V44 核对的是当前三个 md
local({
  rd <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  v <- rd(file.path(OUT_DIR, "U72_v44_check.md")); r <- rd(file.path(OUT_DIR, "U72_ref_check.md"))
  f3 <- file.path("manuscript", c("manuscript_v18pre.md", "supplement_v18pre.md", "online_archive_v18pre.md"))
  cur <- all(vapply(f3, function(f) any(grepl(sprintf("%s（MD5 %s）", basename(f), unname(tools::md5sum(f))), v, fixed = TRUE)), TRUE))
  chk("V72o", "V44（v18-pre；表 S11.8i 另加一项）与文献核对（六篇对 Crossref，参考文献 1–38）结论 PASS；V44 核对的是当前三个 md", any(startsWith(v, "结论：PASS")) && any(grepl("结论：PASS", r, fixed = TRUE)) && cur,
      paste(c(grep("^结论", v, value = TRUE), sub("^.*(结论：[A-Z]+).*$", "\\1", grep("结论：", r, value = TRUE, fixed = TRUE)[1]), if (cur) "V44 的 MD5 与当前三个 md 相同" else "V44 的 MD5 与当前不同"), collapse = "；"))
})
# V72p（v18 试组装补充 02 第一节 3）：字数的核对，改正 V72h 的取数——从改过的字符串中取数（V72h 用原字符串按改过的字符串中的位置取字，取出的数是 NA）；判断要求与 V72h 相同。
#   V72h 不改，记作已知不通过项（取数代码有误，已由 V72p 取代），与 V28d、V70i 并列；此后 99_verify 中只允许 V28d、V70i、V72h 不通过
local({
  x <- readLines(file.path(OUT_DIR, "U72_text.md"), encoding = "UTF-8", warn = FALSE)
  p <- x[grepl("^- 字数（组装脚本的算法）：", x)]; s <- x[grepl("^- 按空格分词", x)]
  num <- function(l) { l2 <- sub("；指令.*$", "", sub("^.*）：", "", l)); as.numeric(gsub(",", "", regmatches(l2, gregexpr("[0-9][0-9,]*", l2))[[1]][1:4])) }
  a <- if (length(p) == 1) num(p) else rep(NA_real_, 4); b <- if (length(s) == 1) num(s) else rep(NA_real_, 4)
  ok <- length(p) == 1 && length(s) == 1 && all(!is.na(c(a, b))) && all(pmax(a, b) <= c(400, 400, 1000, 4000)) && a[4] <= 3958
  chk("V72p", "字数（改正 V72h 的取数；V72h 取数代码有误，由本项取代）：项目脚本与按空格分词两种都不超过上限（400、400、1,000、4,000）；项目脚本的正文主体不超过 3,958", ok,
      sprintf("项目脚本 %s；按空格分词 %s（摘要、引言、讨论、正文主体）", paste(format(a, big.mark = ",", trim = TRUE), collapse = " / "), paste(format(b, big.mark = ",", trim = TRUE), collapse = " / ")))
})
# V72q–V72t（v18 试组装补充 03，2026-11-15；只追加，上面各项不改）
#   V72g 写死了「只差 R18-1、R18-2」：R18-3 于 11-15 加入，V72g 已由 V72q 取代，记作已知不通过项；此后 99_verify 中只允许 V28d、V70i、V72h、V72g 不通过
# V72q：正文 v18-pre = r30b 加 R18-1、R18-2、R18-3（三处原文在 r30b 中各恰好一次），且与 r30c 逐字节相同
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  R30 <- rd(file.path("manuscript", "v18_input", "main_text_r30b.md")); FV <- file.path("manuscript", "manuscript_v18pre.md"); V <- rd(FV); FC <- file.path("manuscript", "v18_input", "main_text_r30c_s03.md")
  a1 <- "[待确认：作者审阅并批准全部分析决定后保留此句：] "; a2 <- "(1,326 of 1,363 in C; 725 of 745 in F)."; b2 <- "(1,326 of 1,363 in C; 725 of 745 in F; Supplement S7)."
  a3 <- "Accessed November 8, 2026. https://measures.mpog.org/Spec/Public/34"; b3 <- paste0(a3, ". Sign-in required when checked on November 15, 2026.")
  X <- gsub(a3, b3, gsub(a2, b2, gsub(a1, "", R30, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  n <- c(nocc(R30, a1), nocc(R30, a2), nocc(R30, a3)); same_c <- identical(readBin(FC, "raw", file.size(FC)), readBin(FV, "raw", file.size(FV)))
  chk("V72q", "正文 v18-pre：r30b 加 R18-1、R18-2、R18-3 之后逐行相同（三处原文在 r30b 中各恰好一次），且与 r30c 逐字节相同（取代 V72g）", all(n == 1) && identical(X, V) && same_c,
      sprintf("三处原文 %s 次；逐行相同：%s；与 r30c 逐字节相同：%s（MD5 %s）", paste(n, collapse = "/"), if (identical(X, V)) "是" else "否", if (same_c) "是" else "否", unname(tools::md5sum(FV))))
})
# V72r：补充 03 的新输入（manuscript/v18_input/ 中加 _s03 的文件）的 MD5 与补充 03 所列相同
local({
  P <- file.path("manuscript", "v18_input")
  EXP <- c("main_text_r30c_s03.md" = "e77dcaa7449e1606d3ea0907a4c84432", "补充材料改动稿_S1-S31_20261115_s03.md" = "74430d7293b3d4a3bf4c1a456a6153c8",
           "A14_AI使用记录_合并稿_s03.md" = "962d809d2a803649c7e6e26fb28e8c3d", "给ClaudeCode的指令_v18试组装_补充03_20261115_s03.md" = "036704bf7a55b9b1a498a879288c2d9f")
  got <- vapply(names(EXP), function(f) if (file.exists(file.path(P, f))) unname(tools::md5sum(file.path(P, f))) else NA_character_, "")
  chk("V72r", "v18 试组装补充 03：新输入（r30c、改动稿 S1-S31、A14 合并稿 11-15 20:46 一版、补充 03）的 MD5 与补充 03 所列相同", identical(unname(got), unname(EXP)), paste(sprintf("%s %s", names(EXP), ifelse(!is.na(got) & got == EXP, "相同", "**不同**")), collapse = "；"))
})
# V72s：S-7 定稿（改动稿 S-31）：S11.4 的首段、末句与表后脚注与 v17 原文逐字相同；补充材料与在线档案中没有 [待定：S-7]；补充 03 第三节 3 列出的 S-7 被取代各版的五句都不在（V72l 的句子写死在代码中，只含其中三句，故另加本项）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
  S <- rd(file.path("manuscript", "supplement_v18pre.md")); A <- rd(file.path("manuscript", "online_archive_v18pre.md")); S17 <- rd(file.path("manuscript", "supplement_v17.md"))
  s114 <- function(x) { a <- which(startsWith(x, "### S11.4 ")); b <- which(startsWith(x, "### S11.5 ")); if (length(a) != 1 || length(b) != 1) return(character()); x[a:(b - 1)] }
  X17 <- s114(S17); X18 <- s114(S)
  Q3 <- c("the most recent public specification of BP-03 that needs no sign-in", "phenotypes that require sign-in", "phenotypes that require sign-in and could not be checked.")
  ok3 <- vapply(Q3, function(q) { a <- X17[grepl(q, X17, fixed = TRUE)]; length(a) >= 1 && identical(a, X18[grepl(q, X18, fixed = TRUE)]) }, TRUE)
  BAD7 <- c("the most recent public version of BP-03 that states its artifact and baseline rules", "its revision history records that the exclusion was modified",
            "phenotypes whose definitions are not shown on the public page", "its exclusions list a baseline MAP below 60 mmHg", "whose artifact and baseline rules can be read without sign-in")
  hit <- BAD7[vapply(BAD7, function(b) any(grepl(b, c(S, A), fixed = TRUE)), TRUE)]; nm <- sum(grepl("[待定：S-7]", c(S, A), fixed = TRUE))
  chk("V72s", "S-7 定稿：S11.4 的首段、末句与表后脚注与 v17 原文逐字相同；补充材料与在线档案中没有 [待定：S-7]；被取代的 S-7 各版五句都不在", all(ok3) && nm == 0 && !length(hit),
      sprintf("三处与 v17 相同：%s；[待定：S-7] %d 处；被取代的句子 %s", paste(ifelse(ok3, "是", "否"), collapse = "/"), nm, if (length(hit)) paste(hit, collapse = "；") else "0 处"))
})
# V72t：网址（补充 03 第二节 2）：U72_link_check 结论 PASS——正文文献 5 的网址只到 /34 为止；Word 与 PDF 中凡指向 measures.mpog.org 的链接，目标恰好是 /34；且核对的是当前的正文 md、docx 与 PDF
local({
  x <- if (file.exists(file.path(OUT_DIR, "U72_link_check.md"))) readLines(file.path(OUT_DIR, "U72_link_check.md"), encoding = "UTF-8", warn = FALSE) else character()
  F <- c(file.path("manuscript", "manuscript_v18pre.docx"), file.path("manuscript", "_v18_build", "manuscript_v18pre.pdf"), file.path("manuscript", "supplement_v18pre.docx"), file.path("manuscript", "_v18_build", "supplement_v18pre.pdf"),
         file.path("manuscript", "online_archive_v18pre.docx"), file.path("manuscript", "_v18_build", "online_archive_v18pre.pdf"))
  cur <- all(vapply(F, function(f) any(grepl(sprintf("| `%s` | %s |", f, unname(tools::md5sum(f))), x, fixed = TRUE)), TRUE))
  chk("V72t", "网址：正文文献 5 的网址只到 /34 为止；Word 与 PDF 中指向 measures.mpog.org 的链接目标恰好是 /34（U72_link_check 结论 PASS），且核对的是当前的 docx 与 PDF", any(grepl("结论：PASS", x, fixed = TRUE)) && cur,
      paste(c(sub("^.*(结论：[A-Z]+).*$", "\\1", grep("结论：", x, value = TRUE, fixed = TRUE)[1]), if (cur) "MD5 与当前六个文件相同" else "MD5 与当前不同"), collapse = "；"))
})
# V72u、V72w（v18 试组装补充 04、05 与今晚的整合指令，2026-11-16；只追加）
# V72u：新输入的 MD5 与 v18试组装_MD5.txt 所列相同：A14 合并稿 _s04 版（11-15 23:08，取代补充 03 的 _s03 版；_s03 版照补充 04 留着，仍由 V72r 核对）、补充 04、补充 05、今晚的整合指令
local({
  P <- file.path("manuscript", "v18_input")
  EXP <- c("A14_AI使用记录_合并稿_s04.md" = "81745eda3dda2778838f02ab82d1248b", "给ClaudeCode的指令_v18试组装_补充04_20261115.md" = "27c0f016b44504a710c4405bf2b49fb4",
           "给ClaudeCode的指令_v18试组装_补充05_20261115.md" = "514f8bbc5c4e9ac9732ac8ba82aa7800", "给ClaudeCode的指令_v18试组装_今晚整合执行_补充03-05_20261116.md" = "3c959018c05ef4e3ce75cc44d31935fb")
  got <- vapply(names(EXP), function(f) if (file.exists(file.path(P, f))) unname(tools::md5sum(file.path(P, f))) else NA_character_, "")
  chk("V72u", "v18 试组装补充 04、05：新输入（A14 合并稿 _s04 版、补充 04、补充 05、今晚的整合指令）的 MD5 与所列相同", identical(unname(got), unname(EXP)), paste(sprintf("%s %s", names(EXP), ifelse(!is.na(got) & got == EXP, "相同", "**不同**")), collapse = "；"))
})
# V72w：干净代码仓库（项目文件夹旁的 ioh-indicator-computation）改用 noreply 地址（补充 05）：所有提交的作者与提交者邮箱都等于新地址；所有可达提交（文件内容与提交说明）中没有旧邮箱的域名（域名在运行时拼出，不写进本文件）
local({
  RD <- file.path(dirname(normalizePath(".", winslash = "/")), "ioh-indicator-computation"); NEW <- "356874467+DocDu-1101@users.noreply.github.com"; DOM <- paste("privaterelay", "appleid", "com", sep = ".")
  ok <- dir.exists(file.path(RD, ".git"))
  if (ok) { ae <- system2("git", c("-C", RD, "log", "--all", "--format=%ae"), stdout = TRUE); ce <- system2("git", c("-C", RD, "log", "--all", "--format=%ce"), stdout = TRUE)
    revs <- system2("git", c("-C", RD, "rev-list", "--all"), stdout = TRUE); hc <- suppressWarnings(system2("git", c("-C", RD, "grep", "-l", "-I", "-F", shQuote(DOM), revs), stdout = TRUE))
    hm <- sum(grepl(DOM, system2("git", c("-C", RD, "log", "--all", "--format=%B"), stdout = TRUE), fixed = TRUE)) } else { ae <- ce <- revs <- hc <- character(); hm <- NA }
  chk("V72w", "干净代码仓库：所有提交的作者与提交者邮箱都是 noreply 新地址；所有可达提交的文件内容与提交说明中没有旧邮箱的域名（补充 05）",
      ok && length(ae) >= 1 && all(ae == NEW) && all(ce == NEW) && !length(hc) && identical(hm, 0L),
      sprintf("提交 %d 个；作者邮箱都是新地址：%s；提交者邮箱都是新地址：%s；旧域名：文件 %d 处、提交说明 %s 处", length(revs), if (length(ae) && all(ae == NEW)) "是" else "否", if (length(ce) && all(ce == NEW)) "是" else "否", length(hc), hm))
})

# V72x–V73g（v18 试组装补充 08，2026-11-17；只追加，上面各项不改；V72x 是下一个空号——V72v 在第 2 轮未使用，不补用）：正文换为 r32d 的第 3 轮试组装（ms-draft-v18-pre3）
#   本轮没有被取代的原有项：上面各项核对的都是第 2 轮的文件（*_v18pre.*、U72_* 报告），本轮不改它们；此后 99_verify 中仍只允许 V28d、V70i、V72h、V72g 不通过
# V72x：本轮五个输入（manuscript/v18_input/ 中加 _s08 的文件）的 MD5 与补充 08 所列相同
local({
  P <- file.path("manuscript", "v18_input")
  EXP <- c("main_text_r32d_s08.md" = "ba413ab3b292bfa31c97b49098270f7e", "补充材料改动稿_S1-S34_20261117_s08.md" = "642aa4bbaa6115a34fb8cc0f2847498d",
           "A14_AI使用记录_合并稿_s08.md" = "8e73ac34fe981bda232d78c3403b4074", "v18待改清单_作者改写之外_s08.md" = "f0ecc37517438791b82399f457cacc6a",
           "给ClaudeCode的指令_v18试组装_补充08_正文r32d_20261117_s08.md" = "7777d82044c1e4ca1e2af53eb50ab900")
  got <- vapply(names(EXP), function(f) if (file.exists(file.path(P, f))) unname(tools::md5sum(file.path(P, f))) else NA_character_, "")
  chk("V72x", "v18 试组装补充 08：本轮五个输入（r32d、改动稿 S1-S34、A14 合并稿 11-17 00:16 一版、待改清单、补充 08）的 MD5 与补充 08 所列相同", identical(unname(got), unname(EXP)),
      paste(sprintf("%s %s", names(EXP), ifelse(!is.na(got) & got == EXP, "相同", "**不同**")), collapse = "；"))
})
# V72y：正文 v18-pre3（manuscript/manuscript_v18pre3.md）与 r32d 逐字节相同
local({
  FV <- file.path("manuscript", "manuscript_v18pre3.md"); FR <- file.path("manuscript", "v18_input", "main_text_r32d_s08.md")
  same <- file.exists(FV) && identical(readBin(FV, "raw", file.size(FV)), readBin(FR, "raw", file.size(FR)))
  chk("V72y", "正文 v18-pre3 与 r32d（v18_input/main_text_r32d_s08.md）逐字节相同", same, sprintf("MD5 %s", if (file.exists(FV)) unname(tools::md5sum(FV)) else "—"))
})
# V72z：字数（补充 08 第 1 步）：项目脚本与按空格分词两种，摘要、引言 ≤400、讨论 ≤1,000、正文主体 ≤4,000；按空格分词连 13 个小标题 ≤3,958（为伦理一句与 U71 一句留 42 词）
#   按空格分词在本项中独立重算（同 R/U73_text.R 的规则：去掉 <sup> 上标、标题行、分隔线与作者的「[待…]」占位）；项目脚本的数取自 output_safe/U73_text.md，并核对该报告写的是当前正文的 MD5
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); FV <- file.path("manuscript", "manuscript_v18pre3.md"); y <- rd(FV)
  u50 <- rd("R/U50_text.R"); a <- which(startsWith(u50, "drop_ph <- function")); stopifnot(length(a) == 1); eval(parse(text = u50[a], encoding = "UTF-8"))
  one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }
  para <- function(h) { a <- one(y == h); b <- a + which(grepl("^## ", y[(a + 1):length(y)]))[1] - 1; z <- y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  ws <- function(s) { s <- drop_ph(gsub("<sup>[^<]*</sup>", "", s)); tk <- unlist(strsplit(s, "[[:space:]]+")); sum(nzchar(tk)) }
  a1 <- one(y == "## Introduction"); b1 <- one(y == "## Declarations"); bd <- y[a1:(b1 - 1)]; hd <- bd[grepl("^#+ ", bd)]; bd <- bd[nzchar(bd) & !grepl("^#+ |^---$", bd)]
  ab <- y[one(grepl("^\\*\\*Background\\.\\*\\*", y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", y))]; ab <- ab[nzchar(ab)]
  W <- c(abs = ws(ab), intro = ws(para("## Introduction")), disc = ws(para("## Discussion")), body = ws(bd)); WH <- W[["body"]] + ws(sub("^#+ ", "", hd))
  x <- if (file.exists(file.path(OUT_DIR, "U73_text.md"))) rd(file.path(OUT_DIR, "U73_text.md")) else character()
  cur <- any(grepl(sprintf("`manuscript/manuscript_v18pre3.md`（MD5 %s，", unname(tools::md5sum(FV))), x, fixed = TRUE))
  p <- x[startsWith(x, "- 字数（项目脚本）：")]; pv <- if (length(p) == 1) { l <- sub("；Claude 所给.*$", "", sub("^- 字数（项目脚本）：", "", p)); as.numeric(gsub(",", "", regmatches(l, gregexpr("[0-9][0-9,]*", l))[[1]])) } else rep(NA_real_, 6)
  ok <- cur && length(pv) == 6 && !anyNA(pv) && length(hd) == 13 && all(c(pv[c(1, 2, 5)], W[c("abs", "intro", "disc")]) <= c(400, 400, 1000, 400, 400, 1000)) && max(pv[6], W[["body"]]) <= 4000 && WH <= 3958
  chk("V72z", "字数（补充 08）：项目脚本与按空格分词两种，摘要、引言 ≤400、讨论 ≤1,000、正文主体 ≤4,000；按空格分词连 13 个小标题 ≤3,958；项目脚本的数来自写着当前正文 MD5 的 U73_text 报告", ok,
      sprintf("项目脚本（摘要、引言、方法、结果、讨论、正文主体）%s；按空格分词（摘要、引言、讨论、正文主体）%s，连 %d 个小标题 %s；报告是当前版本：%s", paste(format(pv, big.mark = ",", trim = TRUE), collapse = " / "),
              paste(format(W, big.mark = ",", trim = TRUE), collapse = " / "), length(hd), format(WH, big.mark = ","), if (cur) "是" else "否"))
})
# V73a：正文 v18-pre3：首次引用顺序 1–38、参考文献 38 条；四句各恰好一次；「[待确认」10 处、「[v18：」1 处
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))); y <- rd(file.path("manuscript", "manuscript_v18pre3.md"))
  r0 <- which(y == "## Abstract"); r1 <- which(y == "## Declarations"); rf <- which(y == "## References"); body <- y[r0:(r1 - 1)]
  sp <- gsub("</?sup>", "", unlist(regmatches(body, gregexpr("<sup>[^<]+</sup>", body))))
  ex <- unlist(lapply(sp, function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- suppressWarnings(as.integer(strsplit(trimws(u), "[-–]")[[1]])); if (length(r) == 2) r[1]:r[2] else r }))))
  first <- unique(ex); z <- y[(rf + 1):length(y)]; nref <- sum(grepl("^[0-9]+\\. ", z) & cumsum(grepl("^## ", z)) == 0)
  FOUR <- c("In a post hoc masking stress test using exposure data only, as in masking of intensive-care records,<sup>21</sup> we sampled reconstructed arterial records at the cuff recording times of other MOVER patients and compared 5- and 15-minute arterial-only carry-forward.",
    "In the masking stress test (post hoc), with 5-minute carry-forward, 1.3% (95% CI, 0.8%–1.8%), 0.8% (0.1%–1.9%) and 1.9% (1.3%–2.6%) of masked replicates of reference-flagged arterial records were classified as not flagged regardless in the confirmation, discovery and VitalDB cohorts (127, 88 and 225 patients).",
    "Extending carry-forward to 15 minutes, which by construction can only resolve indeterminate classifications, changed the indeterminate proportion by −12.4, −12.8 and −14.7 percentage points among all eligible records and classification as not flagged regardless among masked replicates of reference-flagged records by 2.0, 1.0 and 2.8 points (paired 95% CIs, Supplement S11).",
    "The range from H to H + U can err in both directions: uncovered minutes count as possibly below 65 mmHg, even between normal readings, while carry-forward can undercount or overcount hypotensive minutes.")
  n4 <- vapply(FOUR, function(s) nocc(y, s), 0)
  chk("V73a", "正文 v18-pre3：首次引用顺序为 1–38、参考文献 38 条；四句各恰好一次；「[待确认」10 处、「[v18：」1 处", !anyNA(ex) && identical(first, 1:38) && nref == 38 && all(n4 == 1) && nocc(y, "[待确认") == 10 && nocc(y, "[v18：") == 1,
      sprintf("首次引用顺序为 1–38：%s；参考文献 %d 条；四句 %s；[待确认 %d 处、[v18： %d 处", if (!anyNA(ex) && identical(first, 1:38)) "是" else "否", nref, paste(n4, collapse = "/"), nocc(y, "[待确认"), nocc(y, "[v18：")))
})
# V73b：补充 08 第 1 步的「不出现的字符串」：正文 v18-pre3 的 md 与投稿版 docx 中都是 0 处
local({
  BADS <- c("screened patients", "missing readings", "point-thinning", "unblinding", "No prior study", "increases the odds", "uncovered monitoring time", "under the chosen rules", "public registration", "Sign-in required when checked on", "r32")
  y <- paste(readLines(file.path("manuscript", "manuscript_v18pre3.md"), encoding = "UTF-8", warn = FALSE), collapse = "\n"); dx <- file.path("manuscript", "manuscript_v18pre3.docx")
  td <- tempfile("v73b_"); dir.create(td); utils::unzip(dx, files = "word/document.xml", exdir = td); X <- rawToChar(readBin(file.path(td, "word", "document.xml"), "raw", file.size(file.path(td, "word", "document.xml")))); Encoding(X) <- "UTF-8"
  T <- paste(gsub("<[^>]+>", "", regmatches(X, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", X, perl = TRUE))[[1]]), collapse = "")
  nm <- vapply(BADS, function(s) sum(lengths(regmatches(y, gregexpr(s, y, fixed = TRUE)))), 0); nd <- vapply(BADS, function(s) sum(lengths(regmatches(T, gregexpr(s, T, fixed = TRUE)))), 0)
  chk("V73b", "正文 v18-pre3（md 与投稿版 docx）中不出现补充 08 第 1 步所列的 11 个字符串", all(nm == 0) && all(nd == 0), sprintf("md %d 处；docx %d 处", sum(nm), sum(nd)))
})
# V73c：文献：38 条与 r30c 逐条比较只有文献 5 不同；文献 5 以补充 08 所给的写法结尾
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
  refs <- function(y) { r0 <- which(y == "## References"); z <- y[(r0 + 1):length(y)]; z <- z[cumsum(grepl("^## ", z)) == 0]; z[grepl("^[0-9]+\\. ", z)] }
  A <- refs(rd(file.path("manuscript", "manuscript_v18pre3.md"))); B <- refs(rd(file.path("manuscript", "v18_input", "main_text_r30c_s03.md")))
  d <- if (length(A) == length(B)) which(A != B) else NA_integer_; END5 <- "Accessed November 8, 2026 (sign-in required when checked November 15, 2026). https://measures.mpog.org/Spec/Public/34"
  chk("V73c", "文献：v18-pre3 的 38 条与 r30c 逐条比较只有文献 5 不同，文献 5 以「Accessed November 8, 2026 (sign-in required when checked November 15, 2026). https://measures.mpog.org/Spec/Public/34」结尾",
      length(A) == 38 && length(B) == 38 && identical(d, 5L) && endsWith(A[5], END5), sprintf("%d / %d 条；不同的：%s；文献 5 结尾符合：%s", length(A), length(B), paste(d, collapse = "、"), if (length(A) >= 5 && endsWith(A[5], END5)) "是" else "否"))
})
# V73d：补充材料 v18-pre3：S11.5 的 b3 一行（"Five-minute medians: minutes below 65 that became uncovered …"）三个值与 S11.3「b3 validity」一行相同（改动稿 S-32 (f)；补充 07）
local({
  S <- readLines(file.path("manuscript", "supplement_v18pre3.md"), encoding = "UTF-8", warn = FALSE); cells <- function(r) trimws(strsplit(r, "|", fixed = TRUE)[[1]])[-1]
  sec <- function(a, b) { i <- which(startsWith(S, a)); j <- which(startsWith(S, b)); if (length(i) != 1 || length(j) != 1) character() else S[i:(j - 1)] }
  x3 <- sec("### S11.3 ", "### S11.4 "); x5 <- sec("### S11.5 ", "### S11.6 ")
  r3 <- x3[startsWith(x3, "| &nbsp;&nbsp;b3 validity: invalid window, no cuff value (uncovered) |")]; r5 <- x5[startsWith(x5, "| Five-minute medians: minutes below 65 that became uncovered")]
  ok <- length(r3) == 1 && length(r5) == 1 && identical(tail(cells(r3), 3), tail(cells(r5), 3))
  chk("V73d", "补充材料 v18-pre3：S11.5 的 b3 一行三个值与 S11.3「b3 validity」一行相同（S-32 (f)）", ok,
      if (ok) paste(tail(cells(r5), 3), collapse = " / ") else sprintf("S11.3 %d 行、S11.5 %d 行%s", length(r3), length(r5), if (length(r3) == 1 && length(r5) == 1) sprintf("：%s 对 %s", paste(tail(cells(r3), 3), collapse = " / "), paste(tail(cells(r5), 3), collapse = " / ")) else ""))
})
# V73e：清单的题目（补充 08 第 6 步）：两份清单 docx 写「Completed for draft v18 of: <正文 v18-pre3 的题目>.」；补充材料 S1 提到题目时与正文相同；本轮全部输出中不出现旧题目（Measurement robustness）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); MS <- "manuscript"; B <- file.path(MS, "_v18_build")
  y <- rd(file.path(MS, "manuscript_v18pre3.md")); TITLE <- sub("^# ", "", y[grepl("^# ", y)]); want <- paste0("Completed for draft v18 of: ", TITLE, ".")
  dtx <- function(f) { td <- tempfile("v73e_"); dir.create(td); utils::unzip(f, files = "word/document.xml", exdir = td); X <- rawToChar(readBin(file.path(td, "word", "document.xml"), "raw", file.size(file.path(td, "word", "document.xml")))); Encoding(X) <- "UTF-8"
    p <- regmatches(X, gregexpr("<w:p[ >](?:(?!</w:p>).)*</w:p>", X, perl = TRUE))[[1]]; vapply(p, function(s) paste(gsub("<[^>]+>", "", regmatches(s, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", s, perl = TRUE))[[1]]), collapse = ""), "", USE.NAMES = FALSE) }
  CL <- file.path(MS, "checklists", c("STROBE_cohort_v18pre3_completed.docx", "RECORD_v18pre3_completed.docx")); okc <- all(file.exists(CL)) && all(vapply(CL, function(f) any(grepl(want, dtx(f), fixed = TRUE)), TRUE))
  S <- rd(file.path(MS, "supplement_v18pre3.md")); a <- which(S == "## S1. STROBE and RECORD checklists"); b <- which(startsWith(S, "## S2. ")); S1 <- c(S[a:(b - 1)], rd(file.path(MS, "_supp_parts", "U73_S1_checklist.md")))
  t1 <- S1[grepl("How computation rules|Completed for", S1)]; oks1 <- all(grepl(TITLE, t1[grepl("How computation rules", t1)], fixed = TRUE))
  OUTS <- c(file.path(MS, c("manuscript_v18pre3.md", "supplement_v18pre3.md", "online_archive_v18pre3.md")), CL)
  old_md <- sum(vapply(OUTS[1:3], function(f) sum(grepl("Measurement robustness", rd(f), fixed = TRUE)), 0)); old_dx <- sum(vapply(c(file.path(MS, c("manuscript_v18pre3.docx", "supplement_v18pre3.docx", "online_archive_v18pre3.docx")), CL), function(f) sum(grepl("Measurement robustness", dtx(f), fixed = TRUE)), 0))
  old_pdf <- sum(vapply(file.path(B, c("manuscript_v18pre3.pdf", "supplement_v18pre3.pdf", "online_archive_v18pre3.pdf")), function(f) sum(grepl("Measurementrobustness", gsub("[[:space:]]+", "", paste(pdftools::pdf_text(f), collapse = "")), fixed = TRUE)), 0))
  chk("V73e", "清单的题目：两份清单写「Completed for draft v18 of: <正文题目>.」；补充材料 S1 提到题目时与正文相同；本轮的 md、docx、PDF 与清单中不出现旧题目", okc && oks1 && old_md == 0 && old_dx == 0 && old_pdf == 0,
      sprintf("两份清单：%s；S1 中的题目：%s；旧题目 md %d、docx %d、PDF %d 处", if (okc) "是" else "否", if (length(t1)) (if (oks1) "相同" else "不同") else "S1 不写题目", old_md, old_dx, old_pdf))
})
# V73f：在线档案 v18-pre3：没有 [P12；P 编号的方括号恰好 7 处（P01、P02、P04–P07 与 [P11]）
local({
  A <- readLines(file.path("manuscript", "online_archive_v18pre3.md"), encoding = "UTF-8", warn = FALSE)
  P <- unlist(regmatches(A, gregexpr("\\[P[0-9]{2}(?::[^]]*)?\\]", A, perl = TRUE))); n12 <- sum(lengths(regmatches(A, gregexpr("[P12", A, fixed = TRUE))))
  chk("V73f", "在线档案 v18-pre3：没有「[P12」；P 编号的方括号恰好 7 处（P01、P02、P04–P07 与 [P11]）", n12 == 0 && length(P) == 7 && identical(sort(sub("^\\[(P[0-9]{2}).*$", "\\1", P)), c("P01", "P02", "P04", "P05", "P06", "P07", "P11")),
      sprintf("[P12 %d 处；P 编号 %d 处（%s）", n12, length(P), paste(sort(sub("^\\[(P[0-9]{2}).*$", "\\1", P)), collapse = "、")))
})
# V73g：第 3 轮的读回与核对报告（output_safe/U73_*）结论都是 PASS（标识符补扫为零命中），且晚于各自核对的文件
local({
  rd <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character(); O <- function(n) file.path(OUT_DIR, n); MS <- "manuscript"
  R <- list(submission = c(O("U73_submission_check.md"), file.path(MS, "manuscript_v18pre3.docx")), figure = c(O("U73_figure_check.md"), file.path(MS, "manuscript_v18pre3.md")),
            checklist = c(O("U73_checklist_check.md"), file.path(MS, "checklists", "STROBE_cohort_v18pre3_completed.docx")), v8h = c(O("U73_v8h_check.md"), file.path(MS, "supplement_v18pre3.md")),
            semantic = c(O("U73_semantic.md"), file.path(MS, "supplement_v18pre3.docx")), han = c(O("U73_han_check.md"), file.path(MS, "online_archive_v18pre3.docx")),
            pdf = c(O("U73_pdf_readback.md"), file.path(MS, "_v18_build", "supplement_v18pre3.pdf")), link = c(O("U73_link_check.md"), file.path(MS, "_v18_build", "online_archive_v18pre3.pdf")),
            ref = c(O("U73_ref_check.md"), file.path(MS, "manuscript_v18pre3.md")), v44 = c(O("U73_v44_check.md"), file.path(MS, "supplement_v18pre3.md")),
            fig3 = c(O("U73_v8c_fig3_22_23.md"), file.path(MS, "manuscript_v18pre3.md")), idscan = c(O("U73_id_rescan.md"), file.path(MS, "online_archive_v18pre3.docx")))
  st <- vapply(names(R), function(k) { x <- rd(R[[k]][1]); pass <- if (k == "idscan") any(x == "结论：所有对象都没有命中。") else any(grepl("结论：PASS", x, fixed = TRUE))
    pass && file.exists(R[[k]][2]) && file.mtime(R[[k]][1]) >= file.mtime(R[[k]][2]) }, TRUE)
  chk("V73g", "第 3 轮的读回与核对报告（投稿版、图、清单、逐行、语义、汉字、PDF、网址、文献、V44、图 3 的 22 vs 23、标识符补扫）结论都是 PASS 或零命中，且晚于各自核对的文件", all(st),
      paste(sprintf("%s %s", names(st), ifelse(st, "是", "**否**")), collapse = "；"))
})

# V73h–V73j（v18 试组装补充 09，2026-11-17；只追加，上面各项不改）：第 3 轮收尾（补充 09 答复待决定第 5 版）
#   V8e 不改，记作已知不通过项：V8e → V73h（E3 的配对单位）——V8e 的 E3 按整句配对，r32d 结果 Q1 同一句中的两处 S11 引用分不开；V73h 只在整句对上多于一条预设时改用分段（补充 09 第一节）
#   此后 99_verify 中只允许 V28d、V70i、V72h、V72g、V8e 不通过（V28d → V42，V70i → V70n，V72h → V72p，V72g → V72q，V8e → V73h）
#   沿用的字数断言（R/U46_wordcount.R：标题页的字数行等于项目脚本的数）不是 99_verify 的项，不改；定稿的核对链不再调用它，由 V73i 取代（补充 09 第二节）
# V73h：补充编号核对，E3 换为 E3b（R/U73_v8e_e3b.R → output_safe/U73_v73h_check.md）：E1、E2、E4–E9 与 V8e 重跑的结果逐项相同；48 处引用与 48 条预设一一对上，结果 Q1 的三处各自对上；
#   要求报告结论 PASS，且报告末尾记录的 5 个文件（正文、补充材料、在线档案、清单位置与 V8e 的报告）的 MD5 与当前文件相同
local({
  f <- file.path(OUT_DIR, "U73_v73h_check.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]
  md_ok <- length(m) == 5 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  ok <- any(x == "结论：PASS") && md_ok && any(x == "- E1、E2、E4–E9 与 V8e 重跑的结果逐项相同：是") && any(x == "- 引用 48 处、预设 48 条，一一对上：是") && any(x == "- 结果 Q1 的三处：是")
  chk("V73h", "补充编号核对（取代 V8e；E3 换为 E3b：所在句按引用的实际位置取，整句对上多于一条预设时用分段）：48 处引用与 48 条预设一一对上，结果 Q1 的三处各自对上；E1、E2、E4–E9 与 V8e 重跑的结果逐项相同；核对的是当前版本", ok,
      sprintf("%s；被核对文件与 V8e 报告的 MD5 %s", if (length(x)) grep("^合计", x, value = TRUE)[1] else "缺少报告", if (md_ok) "与当前相同" else "与当前不同"))
})
# V73i：标题页的字数行（补充 09 第二节；取代沿用的 wc 断言）：五个数等于按空格分词从 manuscript_v18pre3.md 算得的数（摘要 395、引言 372、讨论 942、正文主体 3,911、连小标题 3,952）
#   算法用 R/U73_text.R 中算这些数的同一段代码：取出该脚本的 rd、one 两行与「ub <- rd("R/U25b_manuscript.R")」到「nH <- length(HB)」各行，在本项自己的环境中运行
local({
  u <- readLines("R/U73_text.R", encoding = "UTF-8", warn = FALSE); i1 <- function(p) { k <- which(startsWith(u, p)); if (length(k) == 1) k else NA_integer_ }
  ia <- c(i1("rd <- function(f)"), i1("one <- function(p)"), i1('ub <- rd("R/U25b_manuscript.R")'), i1("nH <- length(HB)"))
  e <- new.env(); e$Y <- readLines(file.path("manuscript", "manuscript_v18pre3.md"), encoding = "UTF-8", warn = FALSE)
  okc <- !anyNA(ia) && ia[4] > ia[3]
  if (okc) eval(parse(text = c(u[ia[1]], u[ia[2]], u[ia[3]:ia[4]]), encoding = "UTF-8"), envir = e)
  WL <- e$Y[startsWith(e$Y, "**Word counts:**")]
  num <- function(re) { if (length(WL) != 1) return(NA_real_); z <- regmatches(WL, regexec(re, WL, perl = TRUE))[[1]]; if (length(z) == 2) as.numeric(gsub(",", "", z[2])) else NA_real_ }
  T5 <- c(num("abstract ([0-9][0-9,]*)"), num("introduction ([0-9][0-9,]*)"), num("discussion ([0-9][0-9,]*)"), num("references ([0-9][0-9,]*)"), num("\\(([0-9][0-9,]*) including headings"))
  C5 <- if (okc) unname(c(e$WS[c("abs", "intro", "disc", "body")], e$WSH)) else rep(NA_real_, 5); G5 <- c(395, 372, 942, 3911, 3952)
  ok <- okc && length(WL) == 1 && !anyNA(c(T5, C5)) && all(T5 == C5) && all(C5 == G5) && identical(e$nH, 13L)
  f5 <- function(v) paste(format(v, big.mark = ",", trim = TRUE), collapse = " / ")
  chk("V73i", "标题页的字数行（取代沿用的 wc 断言）：摘要、引言、讨论、正文主体、连小标题五个数，等于按空格分词从 v18-pre3 正文算得的数（R/U73_text.R 的同一段代码），即 395、372、942、3,911、3,952", ok,
      sprintf("标题页 %s；按空格分词 %s（小标题 %s 个）", f5(T5), f5(C5), if (okc) e$nH else "—"))
})
# V73j：模块 L 主要对比一句的标法（补充 09 第三节）：正文 v18-pre3 中「In the primary contrast (prespecified in the confirmation cohort; post hoc in the discovery and VitalDB cohorts;」恰好出现一次
local({
  y <- paste(readLines(file.path("manuscript", "manuscript_v18pre3.md"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  P <- "In the primary contrast (prespecified in the confirmation cohort; post hoc in the discovery and VitalDB cohorts;"
  n <- lengths(regmatches(y, gregexpr(P, y, fixed = TRUE)))
  chk("V73j", "模块 L 主要对比一句的标法：正文 v18-pre3 中「In the primary contrast (prespecified in the confirmation cohort; post hoc in the discovery and VitalDB cohorts;」恰好出现一次", n == 1, sprintf("%d 处", n))
})

# V73k–V74b（v18 试组装第 4 轮，2026-11-21；只追加，上面各项不改）：正文 r35、补充材料 S-35 至 S-40、重画图、小计数扫描（第 4 轮指令第 10 步）
#   编号：指令所列的第一项「本轮输入的 MD5」等用 V73l 起的号，V73k 照指令留给标题页字数一项
#   本轮被取代的原有项（原样保留，加进允许不通过的名单）：V73h → V74b（本轮按 v18-pre4 重跑 V8e，V73h 报告中记的 V8e 报告 MD5 不再是当前的；V74b 是同一核对按 v18-pre4 做，另把 E9 的位置写法换为 E9b）
#   此后 99_verify 中只允许 V28d、V70i、V72h、V72g、V8e、V73h 不通过（V28d → V42，V70i → V70n，V72h → V72p，V72g → V72q，V8e → V73h → V74b）；本轮另有因跳过而不通过的项写在 summary 与待决定第 7 版
# V73k：标题页字数一行的五个数等于第 4 轮第 1 步的算法（按空格分词；<sup> 的内容并入前一个词；方法第一段的伦理占位 11 词不算；摘要连四个小标签）算得的数；连 13 个小标题不超过 3,970
#   算法在本项中独立重算（同 R/U74_text.R 的 ws_k 与各段的取法）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }
  Y <- rd(file.path("manuscript", "manuscript_v18pre4.md")); ETH <- "[Insert local Institutional Review Board determination, reference number, and consent status.]"
  ws_k <- function(s) { s <- gsub(ETH, " ", s, fixed = TRUE); s <- gsub("[[:space:]]*<sup>([^<]*)</sup>", "\\1", s); tk <- unlist(strsplit(s, "[[:space:]]+")); sum(nzchar(tk)) }
  para <- function(h) { a <- one(Y == h); b <- a + which(grepl("^## ", Y[(a + 1):length(Y)]))[1] - 1; z <- Y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  a1 <- one(Y == "## Introduction"); b1 <- one(Y == "## Declarations"); bd <- Y[a1:(b1 - 1)]; hd <- bd[grepl("^#+ ", bd)]; bd <- bd[nzchar(bd) & !grepl("^#+ |^---$", bd)]
  ab <- Y[one(grepl("^\\*\\*Background\\.\\*\\*", Y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", Y))]; ab <- ab[nzchar(ab)]
  W <- c(ws_k(ab), ws_k(para("## Introduction")), ws_k(para("## Discussion")), ws_k(bd)); WH <- W[4] + ws_k(sub("^#+ ", "", hd))
  WL <- Y[startsWith(Y, "**Word counts:**")]
  num <- function(re) { if (length(WL) != 1) return(NA_real_); z <- regmatches(WL, regexec(re, WL, perl = TRUE))[[1]]; if (length(z) == 2) as.numeric(gsub(",", "", z[2])) else NA_real_ }
  T5 <- c(num("Abstract ([0-9][0-9,]*)"), num("Introduction ([0-9][0-9,]*)"), num("Discussion ([0-9][0-9,]*)"), num("references ([0-9][0-9,]*)"), num("\\(([0-9][0-9,]*) including section headings"))
  C5 <- c(W, WH); ok <- !anyNA(T5) && all(T5 == C5) && length(hd) == 13 && WH <= 3970 && all(W[1:3] <= c(400, 400, 1000))
  f5 <- function(v) paste(format(v, big.mark = ",", trim = TRUE), collapse = " / ")
  chk("V73k", "标题页字数一行（摘要、引言、讨论、正文主体、连小标题）等于第 4 轮第 1 步的算法算得的数（伦理占位不算）；连 13 个小标题不超过 3,970；摘要、引言 ≤400，讨论 ≤1,000", ok,
      sprintf("标题页 %s；算得 %s（小标题 %d 个）", f5(T5), f5(C5), length(hd)))
})
# V73l：本轮输入（manuscript/v18_input/ 中加 _r4 的文件）的 MD5 与第 4 轮指令所列相同（指令本身与 v18试组装_MD5.txt 所列相同）
local({
  P <- file.path("manuscript", "v18_input")
  EXP <- c("main_text_r35_r4.md" = "b4479d6c0ffadf30294978733edc3687", "正文_r35_作者版式_20261121_r4.docx" = "566e58de6f1b4d4943de6c4c1cb8f3f9", "R35_edits_r4.json" = "ffb12f1c1731648180977d4f60258489",
           "补充材料改动稿_S1-S40_20261121_r4.md" = "480aea358e852905ce4c125a907a90c6", "A14_AI使用记录_合并稿_r4.md" = "7ca6b1e2d9e1faf36cca8f31c134eaf7", "v18待改清单_作者改写之外_r4.md" = "3192f146d0ed5cf4a486fbed854a5dcd",
           "Gemini意见的修改结果总表_第6与第7步_20261121_r4.md" = "f2fe2264407060b8ec570df169197cc3", "给ClaudeCode的指令_v18试组装_第4轮_20261121_r4.md" = "4462d03a1d33a9f844be3bbe01e720c0")
  got <- vapply(names(EXP), function(f) if (file.exists(file.path(P, f))) unname(tools::md5sum(file.path(P, f))) else NA_character_, "")
  chk("V73l", "v18 试组装第 4 轮：本轮输入（r35、作者版式 docx、R35_edits、改动稿 S1-S40、A14 合并稿 11-21 17:05 一版、待改清单、Gemini 总表、本指令）的 MD5 与所列相同", identical(unname(got), unname(EXP)),
      paste(sprintf("%s %s", names(EXP), ifelse(!is.na(got) & got == EXP, "相同", "**不同**")), collapse = "；"))
})
# V73m：正文 v18-pre4 的 md 与 r35 逐字节相同；投稿版 docx 与作者版式文件逐字节相同
local({
  same <- function(a, b) file.exists(a) && file.exists(b) && identical(readBin(a, "raw", file.size(a)), readBin(b, "raw", file.size(b)))
  a <- same(file.path("manuscript", "manuscript_v18pre4.md"), file.path("manuscript", "v18_input", "main_text_r35_r4.md")); b <- same(file.path("manuscript", "manuscript_v18pre4.docx"), file.path("manuscript", "v18_input", "正文_r35_作者版式_20261121_r4.docx"))
  chk("V73m", "正文 v18-pre4 的 md 与 r35 逐字节相同；投稿版 docx（manuscript_v18pre4.docx）与作者版式文件逐字节相同", a && b, sprintf("md：%s；docx：%s", if (a) "相同" else "不同", if (b) "相同" else "不同"))
})
# V73n：投稿版 docx 与 md 逐段相同（第 3 步的比较规则；R/U74_docx_compare.R 结论 PASS，且报告记的 md、docx、PDF 的 MD5 与当前相同）；V73s：Key Points 在投稿版摘要的正下方，与 md 相同（同一报告）
local({
  f <- file.path(OUT_DIR, "U74_docx_compare.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]; md_ok <- length(m) == 3 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  okc <- any(x == "结论：PASS") && md_ok && all(vapply(c("参考文献之前：", "参考文献：", "表 1：", "表 2：", "图注："), function(p) any(startsWith(x, paste0("- ", p)) & endsWith(x, "：是。")), TRUE))
  chk("V73n", "投稿版 docx 与正文 md 逐段相同（参考文献之前逐段、参考文献 38 条、表 1 与表 2 每一格、三段图注；统一写法后比较；U74_docx_compare 结论 PASS，且核对的是当前的 md、docx 与 PDF）", okc,
      paste(sub("^- ", "", x[startsWith(x, "- 参考文献之前：") | startsWith(x, "- 参考文献：") | startsWith(x, "- 图注：")]), collapse = "；"))
  kp <- x[startsWith(x, "- Key Points 在摘要正下方")]
  chk("V73s", "Key Points 在投稿版摘要的正下方，与 md 相同（U74_docx_compare，核对的是当前的 docx）", md_ok && length(kp) == 1 && endsWith(kp, "：是。"), if (length(kp)) sub("^- ", "", kp) else "缺少报告")
})
# V73o：正文 v18-pre4：首次引用 1–38；四句（同 R/U72_text.R）各恰好一次；占位恰好 6 处（第 4 轮指令所列）；没有 [待确认、[v18：、[待定；没有汉字（U+3400–U+9FFF）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))); y <- rd(file.path("manuscript", "manuscript_v18pre4.md")); T <- paste(y, collapse = "\n")
  r0 <- which(y == "## Abstract"); r1 <- which(y == "## Declarations"); body <- y[r0:(r1 - 1)]
  sp <- gsub("</?sup>", "", unlist(regmatches(body, gregexpr("<sup>[^<]+</sup>", body))))
  ex <- unlist(lapply(sp, function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- suppressWarnings(as.integer(strsplit(trimws(u), "[-–]")[[1]])); if (length(r) == 2) r[1]:r[2] else r }))))
  u72 <- rd("R/U72_text.R"); k <- which(startsWith(u72, "FOUR <- c(")); FOUR <- eval(parse(text = paste(u72[k + 0:4], collapse = "\n"), encoding = "UTF-8"))
  n4 <- vapply(FOUR, function(s) nocc(T, s), 0)
  PH6 <- c("[Update word count after inserting institutional ethics statement]", "[Insert local Institutional Review Board determination, reference number, and consent status.]", "[Insert acknowledgments if applicable, or delete this line before submission.]",
           "[confirm public status at submission]", "[insert \", as well as six study cases\" if manual check is completed]", "[Confirm after coauthor review and final approval: The authors critically reviewed and revised the manuscript and approved the submitted version.]")
  n6 <- vapply(PH6, function(s) nocc(T, s), 0); allph <- unlist(regmatches(T, gregexpr("\\[(?:Insert|insert|Update|update|Confirm|confirm|Add|add|TBD|To be)[^]]*\\]", T, perl = TRUE)))
  HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]"); nh <- lengths(regmatches(T, gregexpr(HANX, T))); old <- nocc(T, "[待确认") + nocc(T, "[v18：") + nocc(T, "[待定")
  ok <- !anyNA(ex) && identical(unique(ex), 1:38) && length(FOUR) == 4 && all(n4 == 1) && all(n6 == 1) && length(allph) == 6 && old == 0 && nh == 0
  chk("V73o", "正文 v18-pre4：首次引用顺序 1–38；四句各恰好一次；占位恰好那 6 处；没有 [待确认、[v18：、[待定；没有汉字", ok,
      sprintf("首次引用 1–38：%s；四句 %s；占位 %s（方括号占位共 %d）；旧占位 %d；汉字 %d", if (!anyNA(ex) && identical(unique(ex), 1:38)) "是" else "否", paste(n4, collapse = "/"), paste(n6, collapse = "/"), length(allph), old, nh))
})
# V73p：第 4 轮第 1 步「不出现的字符串」（第 3 轮的 11 个，加 draft v、r33、r34、r35、for reviewers）：正文 md 与投稿版 docx 中都是 0 处
local({
  BADS <- c("screened patients", "missing readings", "point-thinning", "unblinding", "No prior study", "increases the odds", "uncovered monitoring time", "under the chosen rules", "public registration", "Sign-in required when checked on", "r32",
            "draft v", "r33", "r34", "r35", "for reviewers")
  y <- paste(readLines(file.path("manuscript", "manuscript_v18pre4.md"), encoding = "UTF-8", warn = FALSE), collapse = "\n"); dx <- file.path("manuscript", "manuscript_v18pre4.docx")
  td <- tempfile("v73p_"); dir.create(td); utils::unzip(dx, files = "word/document.xml", exdir = td); X <- rawToChar(readBin(file.path(td, "word", "document.xml"), "raw", file.size(file.path(td, "word", "document.xml")))); Encoding(X) <- "UTF-8"
  T <- paste(gsub("<[^>]+>", "", regmatches(X, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", X, perl = TRUE))[[1]]), collapse = "")
  nm <- vapply(BADS, function(s) sum(lengths(regmatches(y, gregexpr(s, y, fixed = TRUE)))), 0); nd <- vapply(BADS, function(s) sum(lengths(regmatches(T, gregexpr(s, T, fixed = TRUE)))), 0)
  chk("V73p", "正文 v18-pre4（md 与投稿版 docx）中不出现第 4 轮第 1 步所列的 16 个字符串", all(nm == 0) && all(nd == 0), sprintf("md %d 处；docx %d 处", sum(nm), sum(nd)))
})
# V73q：文献：38 条与 r32d 逐条比较只有 5、6、20 不同；文献 5 在网址之后写 (sign-in required as of November 15, 2026)
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
  refs <- function(y) { r0 <- which(y == "## References"); z <- y[(r0 + 1):length(y)]; z <- z[cumsum(grepl("^## ", z)) == 0]; z[grepl("^[0-9]+\\. ", z)] }
  A <- refs(rd(file.path("manuscript", "manuscript_v18pre4.md"))); B <- refs(rd(file.path("manuscript", "v18_input", "main_text_r32d_s08.md"))); d <- if (length(A) == length(B)) which(A != B) else NA_integer_
  r5 <- length(A) >= 5 && grepl("https://measures.mpog.org/Spec/Public/34. (sign-in required as of November 15, 2026)", A[5], fixed = TRUE) || (length(A) >= 5 && grepl("https://measures.mpog.org/Spec/Public/34 (sign-in required as of November 15, 2026)", A[5], fixed = TRUE))
  chk("V73q", "文献：v18-pre4 的 38 条与 r32d 逐条比较只有 5、6、20 不同；文献 5 在网址之后写 (sign-in required as of November 15, 2026)", length(A) == 38 && length(B) == 38 && identical(d, c(5L, 6L, 20L)) && r5,
      sprintf("%d / %d 条；不同的：%s；文献 5 的写法：%s", length(A), length(B), paste(d, collapse = "、"), if (r5) "符合" else "不符"))
})
# V73r：表 2 新加两行的 18 个数等于结果文件按表 2 规则取舍后的值（R/U74_table2_rows.R 结论 PASS，且核对的是当前的 md 与报告）
local({
  f <- file.path(OUT_DIR, "U74_table2_rows.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]; md_ok <- length(m) == 4 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  rows <- x[grepl("^\\| (≥15 min|2020 public rules) \\|", x)]
  chk("V73r", "表 2 新加两行的 18 个数等于结果文件（U29_results.md、U33_results.md）按表 2 的取舍函数取舍后的值，与 r35 表 2、S11.1 Item 1、S11.4 表 B 三处相同（U74_table2_rows 结论 PASS，核对的是当前版本）",
      any(x == "结论：PASS") && md_ok && length(rows) == 6 && all(endsWith(rows, "| 是 |")), sprintf("6 行中相同 %d 行；MD5 %s", sum(endsWith(rows, "| 是 |")), if (md_ok) "与当前相同" else "与当前不同"))
})
# V73t–V73v：图（第 4 步）。新图写在 manuscript/figures_v18r4/；作图要读 derived_local/ 的图照规则跳过（原图照用），对应的项不通过，写在待决定
local({
  FD <- file.path("manuscript", "figures_v18r4"); ptx <- function(f) if (file.exists(f)) paste(pdftools::pdf_text(f), collapse = " ") else NA_character_
  f3 <- ptx(file.path(FD, "Figure3.pdf"))
  chk("V73t", "图 3（第 4 轮重画，figures_v18r4/Figure3.pdf）的标注中没有 events", !is.na(f3) && !grepl("events", f3, fixed = TRUE), if (is.na(f3)) "figures_v18r4 中没有图 3（第 4 步跳过：作图要读 derived_local/）" else "已查")
  R <- c(Figure1 = "U74_figure1_check.md", Figure2 = "U74_figure2_check.md", Figure3 = "U74_figure3_check.md", FigureS11_1a = "U74_figureS11_1a_check.md")
  st <- vapply(names(R), function(k) { f <- file.path(OUT_DIR, R[[k]]); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character(); any(x == "结论：PASS") && file.exists(file.path(FD, paste0(k, ".pdf"))) }, TRUE)
  chk("V73u", "四张新图（图 1、2、3、S11.1a）的作图数据表与原图相同（写明的改动除外；各图核对报告结论 PASS，新图在 figures_v18r4）", all(st), paste(sprintf("%s %s", names(st), ifelse(st, "是", "**否**")), collapse = "；"))
  f2 <- ptx(file.path(FD, "Figure2.pdf")); fs <- ptx(file.path(FD, "FigureS11_1a.pdf")); sq <- function(s) gsub("[[:space:]]+", "", s)
  ok2 <- !is.na(f2) && grepl(sq("MOVER: eligible adult anesthetics (post hoc)"), sq(f2), fixed = TRUE) && grepl(sq("VitalDB: eligible cases with an arterial channel (post hoc)"), sq(f2), fixed = TRUE)
  oks <- !is.na(fs) && !grepl("Invasive preferred", fs, fixed = TRUE) && grepl("Invasive only", fs, fixed = TRUE)
  chk("V73v", "图 2B 的两个分面标题（MOVER: eligible adult anesthetics (post hoc)；VitalDB: eligible cases with an arterial channel (post hoc)）；图 S11.1a 没有 Invasive preferred", ok2 && oks,
      sprintf("图 2：%s；图 S11.1a：%s", if (is.na(f2)) "figures_v18r4 中没有（第 4 步跳过）" else if (ok2) "是" else "否", if (is.na(fs)) "figures_v18r4 中没有（第 4 步跳过）" else if (oks) "是" else "否"))
})
# V73w：补充材料 v18-pre4：没有汉字；占位恰好 S-40 (d) 的 3 处（两处 [final tag]、一处 [date of final tag]）；与第 3 轮相比只差写明的各条（R/U74_supplement.R 的记录：新出现与不再出现的行都由记录的改动写出，没有跳过的条目）
local({
  S <- readLines(file.path("manuscript", "supplement_v18pre4.md"), encoding = "UTF-8", warn = FALSE); HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
  PH <- unlist(regmatches(S, gregexpr("\\[(?:final tag|date of final tag)\\]", S, perl = TRUE))); PHX <- unlist(regmatches(S, gregexpr("\\[(?:待定|待确认|v18)[^]]*\\]", S, perl = TRUE))); nh <- sum(lengths(regmatches(S, gregexpr(HANX, S))))
  rr <- file.path("manuscript", "_v18_build", "r4", "U74_supp_record.rds"); r <- if (file.exists(rr)) readRDS(rr) else NULL
  okd <- !is.null(r) && isTRUE(r$ok_new) && isTRUE(r$ok_old) && !length(r$SKIP) && r$DV != "<D>"
  ok <- nh == 0 && identical(sort(PH), sort(c("[date of final tag]", "[final tag]", "[final tag]"))) && !length(PHX) && okd
  chk("V73w", "补充材料 v18-pre4：没有汉字；占位恰好 S-40 (d) 的 3 处；与第 3 轮相比只差写明的各条（没有跳过的条目；S2.5 的 <D> 已填）", ok,
      sprintf("汉字 %d；占位 %s；记录：%s", nh, paste(PH, collapse = "、"), if (is.null(r)) "缺少" else sprintf("新行 %s、旧行 %s、跳过 %d、<D> = %s", r$ok_new, r$ok_old, length(r$SKIP), r$DV)))
})
# V73x：在线档案 v18-pre4：汉字只在 A11 的 [v18：…] 备注中；P 编号方括号 8 处；A14 与合并稿的英文部分只差两处（Working copy 一段与 A14.4 的一句）；与第 3 轮相比只差写明的各条
# V73y：在线档案 v18-pre4 全文中没有 "for reviewers" 与 "Note added in draft"（第 4 轮指令第 10 步；照实核对全文）
local({
  A <- readLines(file.path("manuscript", "online_archive_v18pre4.md"), encoding = "UTF-8", warn = FALSE); HANX <- paste0("[", intToUtf8(0x3400), "-", intToUtf8(0x9FFF), "]")
  a11 <- which(startsWith(A, "## A11. ")); a12 <- which(startsWith(A, "## A12. ")); hl <- which(grepl(HANX, A)); note <- unlist(regmatches(A, gregexpr("\\[v18：[^]]*\\]", A)))
  okh <- length(note) == 1 && length(a11) == 1 && all(hl > a11 & hl < a12) && !any(grepl(HANX, gsub("\\[v18：[^]]*\\]", "", A)))
  PST <- unlist(regmatches(A, gregexpr("\\[P[0-9]{2}[]:]", A, perl = TRUE))); okp <- identical(sort(PST), sort(c("[P02:", "[P04:", "[P05:", "[P01:", "[P06:", "[P06]", "[P07:", "[P11]")))
  rr <- file.path("manuscript", "_v18_build", "r4", "U74_archive_record.rds"); r <- if (file.exists(rr)) readRDS(rr) else NULL
  oka <- !is.null(r) && isTRUE(r$ok_a14) && !length(r$SKIP) && r$DV != "<D>" && r$NV != "<n>"
  chk("V73x", "在线档案 v18-pre4：汉字只在 A11 的 [v18：…] 备注中；P 编号方括号 8 处；A14 与合并稿的英文部分只差 Working copy 一段与 A14.4 的一句；没有跳过的条目（<D>、<n> 已填）", okh && okp && oka,
      sprintf("汉字：%s；P 编号 %d 处；A14：%s；跳过 %s", if (okh) "只在 A11 备注" else "**别处也有**", length(PST), if (!is.null(r) && isTRUE(r$ok_a14)) "只差两处" else "**否**", if (is.null(r)) "—" else length(r$SKIP)))
  nr <- sum(lengths(regmatches(A, gregexpr("for reviewers|For reviewers", A)))); nn <- sum(lengths(regmatches(A, gregexpr("Note added in draft", A, fixed = TRUE))))
  chk("V73y", "在线档案 v18-pre4 全文中没有 \"for reviewers\" 与 \"Note added in draft\"", nr == 0 && nn == 0, sprintf("for reviewers %d 处；Note added in draft %d 处（A11 决策记录与 A14.6 改动表中引的原文、A11 中描述编者注的一句，见待决定第 7 版）", nr, nn))
})
# V73z：两份清单：「Completed for: <题目>.」（不带版本号）；位置栏不再有 Q1、Q2、Q3（docx 与位置 csv）
local({
  TITLE <- sub("^# ", "", grep("^# ", readLines(file.path("manuscript", "manuscript_v18pre4.md"), encoding = "UTF-8", warn = FALSE), value = TRUE)); want <- paste0("Completed for: ", TITLE, ".")
  CK <- file.path("manuscript", "checklists"); F <- file.path(CK, c("STROBE_cohort_v18pre4_completed.docx", "RECORD_v18pre4_completed.docx"))
  txt <- function(f) { td <- tempfile("v73z_"); dir.create(td); utils::unzip(f, files = "word/document.xml", exdir = td); X <- rawToChar(readBin(file.path(td, "word", "document.xml"), "raw", file.size(file.path(td, "word", "document.xml")))); Encoding(X) <- "UTF-8"
    gsub("<[^>]+>", "", regmatches(X, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", X, perl = TRUE))[[1]]) }
  okf <- all(file.exists(F)); T <- if (okf) lapply(F, txt) else list()
  cf <- okf && all(vapply(T, function(t) sum(grepl(want, t, fixed = TRUE)) == 1 && !any(grepl("Completed for draft", t, fixed = TRUE)), TRUE)); q <- okf && !any(vapply(T, function(t) any(grepl("(Methods|Results), Q[1-3]", t)), TRUE))
  cv <- utils::read.csv(file.path(CK, "checklist_locations_v18pre4.csv"), stringsAsFactors = FALSE, encoding = "UTF-8"); qc <- !any(grepl("Q[1-3]", cv$location))
  chk("V73z", "两份清单的「Completed for」一行写「Completed for: <题目>.」；位置栏（docx 与 checklist_locations_v18pre4.csv）不再有 Q1、Q2、Q3", cf && q && qc,
      sprintf("Completed for：%s；docx 中的 Q1–Q3：%s；csv 中的 Q1–Q3：%s", if (cf) "是" else "否", if (q) "没有" else "有", if (qc) "没有" else "有"))
})
# V74a：标识符补扫 0 命中（第 4 轮第 9 步：output_safe/U74_id_rescan.md 与对重新生成的文件再补扫的 U74_id_rescan_b.md）
local({
  st <- vapply(c("U74_id_rescan.md", "U74_id_rescan_b.md"), function(n) { f <- file.path(OUT_DIR, n); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character(); any(x == "结论：所有对象都没有命中。") }, TRUE)
  chk("V74a", "标识符补扫（第 4 轮：11-17 上次补扫之后写的全部文件；重新生成之后再补扫一次）都是 0 命中", all(st), paste(sprintf("%s %s", names(st), ifelse(st, "0 命中", "**缺少或有命中**")), collapse = "；"))
})
# V74b：补充编号核对按 v18-pre4（取代 V73h；R/U74_v8e_e3b.R → output_safe/U74_v73h_check.md）：E3b 与 E9b，引用与预设一一对上，结果一段的三处与句子没变的引用都照验收；
#   要求报告结论 PASS，且报告记的 5 个文件（正文、补充材料、在线档案、清单位置与 V8e 的报告）的 MD5 与当前相同
local({
  f <- file.path(OUT_DIR, "U74_v73h_check.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]; md_ok <- length(m) == 5 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V74b", "补充编号核对按 v18-pre4（取代 V73h；E3 换为 E3b、E9 换为 E9b；引用与预设一一对上；结果一段三处与句子没变的引用照验收；核对的是当前版本）", any(x == "结论：PASS") && md_ok,
      sprintf("%s；MD5 %s", if (length(x)) grep("^合计", x, value = TRUE)[1] else "缺少报告", if (md_ok) "与当前相同" else "与当前不同"))
})
# V75a–V75j（v18 试组装补充 10，2026-11-21；只追加，上面各项不改）：答复待决定第 7 版，套用 S-41，正文 r36，重画图 2、3 与图 S11.1a（补充 10 第二节第 9 步）
#   本轮被取代的原有项（原样保留，加进允许不通过的名单）：V73y → V75d（在线档案 3 处历史原文照留，补充 10 第一节第 2 条）；V74b → V75j（V8e 按 v18-pre4b 重跑后，V74b 记的 V8e 报告 MD5 不再是当前的；V75j 是同一核对按 v18-pre4b 做）
#   此后 99_verify 中只允许 V28d、V70i、V72h、V72g、V8e、V73h、V73y、V74b 不通过（V28d → V42，V70i → V70n，V72h → V72p，V72g → V72q，V8e → V73h → V74b → V75j，V73y → V75d）
# V75a：本轮输入（manuscript/v18_input/ 中加 _r4b 的文件）的 MD5 与补充 10 所列相同（指令本身与 v18试组装_MD5.txt 所列相同）
local({
  P <- file.path("manuscript", "v18_input")
  EXP <- c("main_text_r36_r4b.md" = "5cef4acbf8cf9a264e3cae4f3ab56692", "正文_r36_作者版式_20261121_r4b.docx" = "78e588d3f91b7c4eee80830fa0d335d4", "R36_edits_r4b.json" = "4524e0f79cba70fe093b79478f81a40e",
           "补充材料改动稿_S1-S41_20261121_r4b.md" = "219611d42b9c24b218a9e9dfcb2c0c9a", "S-41_改动清单_20261121_r4b.json" = "a4a8fc5fab532992f711ca2214f847bf", "A14_AI使用记录_合并稿_r4b.md" = "1ce50462a52f62c7b721ef2c1e9e2458",
           "v18待改清单_作者改写之外_r4b.md" = "95713a64cc6bb2066085c3861d248222", "给ClaudeCode的指令_v18试组装_补充10_第4轮补完_20261121_r4b.md" = "ca861700ffff0ab74621587124f987d5")
  got <- vapply(names(EXP), function(f) if (file.exists(file.path(P, f))) unname(tools::md5sum(file.path(P, f))) else NA_character_, "")
  chk("V75a", "v18 试组装补充 10：本轮输入（r36、作者版式 docx、R36_edits、改动稿 S1-S41、S-41 改动清单、A14 合并稿 21:38 一版、待改清单、本指令）的 MD5 与所列相同", identical(unname(got), unname(EXP)),
      paste(sprintf("%s %s", names(EXP), ifelse(!is.na(got) & got == EXP, "相同", "**不同**")), collapse = "；"))
})
# V75b：正文 v18-pre4b（照第 4 轮的 V73k、V73m、V73n、V73o、V73p 改认 r36）：md 与 docx 与 r36 逐字节相同；docx 与 md 逐段相同（U75_docx_compare 结论 PASS，核对的是当前版本）；
#   标题页字数一行等于算得的数（伦理占位不算），连 13 个小标题不超过 3,970；首次引用 1–38；四句各恰好一次；占位恰好 6 处；不出现的字符串（第 4 轮的 16 个加 r36）在 md 与 docx 中 0 处
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }; nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  same <- function(a, b) file.exists(a) && file.exists(b) && identical(readBin(a, "raw", file.size(a)), readBin(b, "raw", file.size(b)))
  FM <- file.path("manuscript", "manuscript_v18pre4b.md"); FD <- file.path("manuscript", "manuscript_v18pre4b.docx")
  s1 <- same(FM, file.path("manuscript", "v18_input", "main_text_r36_r4b.md")) && same(FD, file.path("manuscript", "v18_input", "正文_r36_作者版式_20261121_r4b.docx"))
  f <- file.path(OUT_DIR, "U75_docx_compare.md"); x <- if (file.exists(f)) rd(f) else character(); m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]
  s2 <- any(x == "结论：PASS") && length(m) == 3 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  Y <- rd(FM); T <- paste(Y, collapse = "\n"); ETH <- "[Insert local Institutional Review Board determination, reference number, and consent status.]"
  ws_k <- function(s) { s <- gsub(ETH, " ", s, fixed = TRUE); s <- gsub("[[:space:]]*<sup>([^<]*)</sup>", "\\1", s); tk <- unlist(strsplit(s, "[[:space:]]+")); sum(nzchar(tk)) }
  para <- function(h) { a <- one(Y == h); b <- a + which(grepl("^## ", Y[(a + 1):length(Y)]))[1] - 1; z <- Y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  a1 <- one(Y == "## Introduction"); b1 <- one(Y == "## Declarations"); bd <- Y[a1:(b1 - 1)]; hd <- bd[grepl("^#+ ", bd)]; bd <- bd[nzchar(bd) & !grepl("^#+ |^---$", bd)]
  ab <- Y[one(grepl("^\\*\\*Background\\.\\*\\*", Y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", Y))]; ab <- ab[nzchar(ab)]
  W <- c(ws_k(ab), ws_k(para("## Introduction")), ws_k(para("## Discussion")), ws_k(bd)); WH <- W[4] + ws_k(sub("^#+ ", "", hd)); WL <- Y[startsWith(Y, "**Word counts:**")]
  num <- function(re) { if (length(WL) != 1) return(NA_real_); z <- regmatches(WL, regexec(re, WL, perl = TRUE))[[1]]; if (length(z) == 2) as.numeric(gsub(",", "", z[2])) else NA_real_ }
  T5 <- c(num("Abstract ([0-9][0-9,]*)"), num("Introduction ([0-9][0-9,]*)"), num("Discussion ([0-9][0-9,]*)"), num("references ([0-9][0-9,]*)"), num("\\(([0-9][0-9,]*) including section headings"))
  s3 <- !anyNA(T5) && all(T5 == c(W, WH)) && length(hd) == 13 && WH <= 3970 && all(W[1:3] <= c(400, 400, 1000))
  body <- Y[one(Y == "## Abstract"):(one(Y == "## Declarations") - 1)]; sp <- gsub("</?sup>", "", unlist(regmatches(body, gregexpr("<sup>[^<]+</sup>", body))))
  ex <- unlist(lapply(sp, function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- suppressWarnings(as.integer(strsplit(trimws(u), "[-–]")[[1]])); if (length(r) == 2) r[1]:r[2] else r }))))
  u72 <- rd("R/U72_text.R"); k <- which(startsWith(u72, "FOUR <- c(")); FOUR <- eval(parse(text = paste(u72[k + 0:4], collapse = "\n"), encoding = "UTF-8")); n4 <- vapply(FOUR, function(s) nocc(T, s), 0)
  PH6 <- c("[Update word count after inserting institutional ethics statement]", ETH, "[Insert acknowledgments if applicable, or delete this line before submission.]", "[confirm public status at submission]",
           "[insert \", as well as six study cases\" if manual check is completed]", "[Confirm after coauthor review and final approval: The authors critically reviewed and revised the manuscript and approved the submitted version.]")
  n6 <- vapply(PH6, function(s) nocc(T, s), 0); allph <- unlist(regmatches(T, gregexpr("\\[(?:Insert|insert|Update|update|Confirm|confirm|Add|add|TBD|To be)[^]]*\\]", T, perl = TRUE)))
  s4 <- !anyNA(ex) && identical(unique(ex), 1:38) && all(n4 == 1) && all(n6 == 1) && length(allph) == 6
  BADS <- c("screened patients", "missing readings", "point-thinning", "unblinding", "No prior study", "increases the odds", "uncovered monitoring time", "under the chosen rules", "public registration", "Sign-in required when checked on", "r32",
            "draft v", "r33", "r34", "r35", "r36", "for reviewers")
  td <- tempfile("v75b_"); dir.create(td); utils::unzip(FD, files = "word/document.xml", exdir = td); X <- rawToChar(readBin(file.path(td, "word", "document.xml"), "raw", file.size(file.path(td, "word", "document.xml")))); Encoding(X) <- "UTF-8"
  TX <- paste(gsub("<[^>]+>", "", regmatches(X, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", X, perl = TRUE))[[1]]), collapse = "")
  nb <- sum(vapply(BADS, function(s) nocc(T, s) + nocc(TX, s), 0)); s5 <- nb == 0
  f5 <- function(v) paste(format(v, big.mark = ",", trim = TRUE), collapse = " / ")
  chk("V75b", "正文 v18-pre4b：md 与 docx 与 r36 逐字节相同；docx 与 md 逐段相同；字数一行；首次引用 1–38；四句；占位 6 处；不出现的字符串（照第 4 轮的 V73k–V73p 改认 r36）", s1 && s2 && s3 && s4 && s5,
      sprintf("逐字节 %s；docx 对照 %s；字数 %s（算得 %s）；引用、四句、占位 %s；不出现的字符串 %d 处", if (s1) "相同" else "**不同**", if (s2) "PASS" else "**否**", f5(T5), f5(c(W, WH)), if (s4) "是" else "**否**", nb))
})
# V75c：S-41 的底子与结果的 MD5（补充材料、在线档案换 A14 之前），各两个；套用报告结论 PASS
local({
  md5 <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else NA_character_; B <- file.path("manuscript", "_v18_build", "r4b")
  got <- c(md5(file.path("manuscript", "supplement_v18pre4.md")), md5(file.path(B, "supplement_v18pre4_s41.md")), md5(file.path("manuscript", "online_archive_v18pre4.md")), md5(file.path(B, "online_archive_v18pre4_s41.md")))
  want <- c("a65299fe401723c988e2622b6f9446b1", "de9a211849449d4e009e3a7a40f77528", "2cdec4bd6c30f65b7792979185b0dcb2", "115bd623dfdf4f25670f3d86e81d2ae3")
  f <- file.path(OUT_DIR, "U75_s41.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  chk("V75c", "S-41：补充材料与在线档案的底子（第 4 轮的 md）与套用后的结果（换 A14 之前）的 MD5 与 S-41 所列相同；184 处逐处核对相符（R/U75_s41.R 结论 PASS）", identical(got, want) && any(startsWith(x, "结论：PASS")),
      sprintf("底子与结果：%s；套用报告：%s", paste(ifelse(!is.na(got) & got == want, "相同", "**不同**"), collapse = "/"), if (any(startsWith(x, "结论：PASS"))) "PASS" else "**否**"))
})
# V75d：在线档案 v18-pre4b："for reviewers" 恰好 2 处、"Note added in draft" 恰好 1 处，都在补充 10 第一节第 2 条所列的 3 处（A11 第 17、97 条，A14.6 改动表第 16 行）；封面与导读中没有；编者注都写 "Note added later:"（8 处）（取代 V73y）
local({
  A <- readLines(file.path("manuscript", "online_archive_v18pre4b.md"), encoding = "UTF-8", warn = FALSE); a1 <- which(startsWith(A, "## A1. ")); stopifnot(length(a1) == 1)
  secof <- function(i) { h <- which(grepl("^#{2,3} ", A[seq_len(i)])); sub("^#+ ", "", A[max(h)]) }; top2 <- function(i) { h <- which(grepl("^## ", A[seq_len(i)])); sub("^## ", "", A[max(h)]) }; rowno <- function(i) sub("^\\| ([0-9]+) \\|.*$", "\\1", A[i])
  wr <- which(grepl("for reviewers", A, ignore.case = TRUE)); wn <- which(grepl("Note added in draft", A, fixed = TRUE))
  nr <- sum(lengths(regmatches(A, gregexpr("for reviewers|For reviewers", A)))); nn <- sum(lengths(regmatches(A, gregexpr("Note added in draft", A, fixed = TRUE)))); nl <- sum(lengths(regmatches(A, gregexpr("[Note added later:", A, fixed = TRUE))))
  okp <- nr == 2 && length(wr) == 2 && startsWith(top2(wr[1]), "A11. ") && rowno(wr[1]) == "17" && startsWith(secof(wr[2]), "A14.6 ") && rowno(wr[2]) == "16" && nn == 1 && length(wn) == 1 && startsWith(top2(wn), "A11. ") && rowno(wn) == "97"
  okc <- !any(grepl("for reviewers|Note added in draft", A[seq_len(a1 - 1)], ignore.case = TRUE)) && nl == 8
  chk("V75d", "在线档案 v18-pre4b：\"for reviewers\" 恰好 2 处、\"Note added in draft\" 恰好 1 处，都在 A11 第 17、97 条与 A14.6 改动表第 16 行（历史原文照留）；封面与导读中没有；编者注 \"[Note added later:\" 8 处（取代 V73y）", okp && okc,
      sprintf("for reviewers %d 处（%s）；Note added in draft %d 处（%s）；封面与导读：%s；[Note added later: %d 处", nr, paste(sprintf("%s 第 %s 行", vapply(wr, function(i) if (startsWith(top2(i), "A11. ")) "A11" else secof(i), ""), vapply(wr, rowno, "")), collapse = "；"), nn,
              paste(sprintf("%s 第 %s 行", vapply(wn, function(i) if (startsWith(top2(i), "A11. ")) "A11" else secof(i), ""), vapply(wn, rowno, "")), collapse = "；"), if (okc) "没有" else "**有**", nl))
})
# V75e：逐行核对 v18-pre4 → v18-pre4b（R/U75_v8h_check.R，含第 4 轮的规则 (d)–(f)）：补充材料每一行变动都归到 S-41、图 S11.1a 的路径或导读页码；在线档案每一行变动都归到 S-41 或 A14；报告结论 PASS，核对的是当前版本
local({
  f <- file.path(OUT_DIR, "U75_v8h_check.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]; md_ok <- length(m) == 6 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V75e", "逐行核对 v18-pre4 → v18-pre4b（规则 (d)–(f) 照第 4 轮，另以 S-41 的 json 逐处重做）：补充材料的变动都归到 S-41、图 S11.1a 的路径或导读页码；在线档案的变动都归到 S-41 或 A14（U75_v8h_check 结论 PASS，核对的是当前版本）",
      any(x == "结论：PASS") && md_ok, sprintf("%s；MD5 %s", if (length(x)) paste(sub(" —— .*$", "", x[grepl("^\\[(PASS|FAIL)\\] [23] ", x)]), collapse = "；") else "缺少报告", if (md_ok) "与当前相同" else "**与当前不同**"))
})
# V75f：图（figures_v18r4）：图 3 中没有 "events"，六个分图标出的人数（已画的组旁与分图下方未达规则的组）与 S12.1 各组的 n 相同；图 2B 两个分面标题都有 "eligible"；图 S11.1a 有 4 处 "Invasive only"、没有 "Invasive preferred"；
#   三张图 (c) 的像素比较成立（U75_figures_check 结论 PASS，且报告记的新图 MD5 与当前相同）
local({
  FD <- file.path("manuscript", "figures_v18r4"); ptx <- function(f) if (file.exists(f)) paste(pdftools::pdf_text(f), collapse = "\n") else NA_character_; sq <- function(s) gsub("[[:space:]]+", "", s)
  f3 <- ptx(file.path(FD, "Figure3.pdf")); f2 <- ptx(file.path(FD, "Figure2.pdf")); fs <- ptx(file.path(FD, "FigureS11_1a.pdf"))
  n3 <- if (is.na(f3)) integer() else sort(as.integer(gsub(",", "", sub("^n = ", "", unlist(regmatches(f3, gregexpr("n = [0-9][0-9,]*", f3)))))))
  S <- readLines(file.path("manuscript", "supplement_v18pre4b.md"), encoding = "UTF-8", warn = FALSE); a <- which(startsWith(S, "### S12.1 ")); b <- which(startsWith(S, "### S12.2 ")); z <- S[a:b]
  rr <- z[grepl("^\\| (Concordant not flagged|Concordant flagged|Flagged only under the reference rule|Flagged only under the comparison rule) \\| [0-9,]+ \\| [^|]+ \\| [a-z]+ \\| [^|]+ \\| [^|]+ \\| [^|]+ \\| (Reported|Fewer than 40 patients or fewer than 10 events; described only) \\|", z)]
  n12 <- sort(as.integer(gsub(",", "", vapply(strsplit(rr, "|", fixed = TRUE), function(v) trimws(v[3]), ""))))
  ok3 <- !is.na(f3) && !grepl("events", f3, fixed = TRUE) && length(n3) > 0 && identical(n3, n12)
  ok2 <- !is.na(f2) && grepl(sq("MOVER: eligible adult anesthetics (post hoc)"), sq(f2), fixed = TRUE) && grepl(sq("VitalDB: eligible cases with an arterial channel (post hoc)"), sq(f2), fixed = TRUE)
  ninv <- if (is.na(fs)) NA else sum(lengths(regmatches(fs, gregexpr("Invasive only", fs, fixed = TRUE)))); oks <- !is.na(fs) && ninv == 4 && !grepl("Invasive preferred", fs, fixed = TRUE)
  rp <- file.path(OUT_DIR, "U75_figures_check.md"); x <- if (file.exists(rp)) readLines(rp, encoding = "UTF-8", warn = FALSE) else character()
  pc <- x[startsWith(x, "**(c) 原画法：**")]; mm <- regmatches(x, gregexpr("`manuscript/figures_v18r4/[^`]+`（MD5 [0-9a-f]{32}）", x)); mm <- unlist(mm)
  md_ok <- length(mm) == 7 && all(vapply(mm, function(s) { p <- sub("^`([^`]+)`.*$", "\\1", s); h <- sub("^.*MD5 ([0-9a-f]{32}).*$", "\\1", s); file.exists(p) && unname(tools::md5sum(p)) == h }, TRUE))
  okc <- any(x == "结论：PASS（三张图都重画了）") && length(pc) == 3 && all(grepl("最大差 0（应 ≤ 0.1）：是。|最大差 0\\.0[0-9]+（应 ≤ 0.1）：是。", pc)) && md_ok
  chk("V75f", "图：图 3 没有 events、六个分图的人数（含未达规则、只列人数的组）与 S12.1 相同；图 2B 两个分面标题有 eligible；图 S11.1a 有 4 处 Invasive only、没有 Invasive preferred；三张图 (c) 的像素比较成立（核对报告 PASS，新图 MD5 与当前相同）",
      ok3 && ok2 && oks && okc, sprintf("图 3：%s（标出的 n %d 个，S12.1 的组 %d 个）；图 2B：%s；图 S11.1a：Invasive only %s 处，%s；(c)：%s", if (ok3) "是" else "**否**", length(n3), length(n12), if (ok2) "是" else "**否**", ninv, if (oks) "是" else "**否**", if (okc) "成立" else "**否**"))
})
# V75g：r36 的 3 处（R36_edits.json）：表 2 新行名 1 处、旧行名 0 处；表注新句 1 处；图 2 图注 "Abbreviation: MOVER" 1 处（md 与投稿版 docx）
local({
  nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE)))); T <- paste(readLines(file.path("manuscript", "manuscript_v18pre4b.md"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  td <- tempfile("v75g_"); dir.create(td); utils::unzip(file.path("manuscript", "manuscript_v18pre4b.docx"), files = "word/document.xml", exdir = td); X <- rawToChar(readBin(file.path(td, "word", "document.xml"), "raw", file.size(file.path(td, "word", "document.xml")))); Encoding(X) <- "UTF-8"
  TX <- gsub("&amp;", "&", paste(gsub("<[^>]+>", "", regmatches(X, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", X, perl = TRUE))[[1]]), collapse = ""), fixed = TRUE)
  N1 <- "Sources combined first vs other order: difference in flagged proportion, all / arterial line"; O1 <- "Other order vs sources combined first"
  N2a <- "apply the baseline exclusion of the 2020 public version of BP-03"; N2b <- "(MOVER only) and its artifact rule to the specification side (Supplement S11.4)."; N3 <- "Abbreviation: MOVER, Medical Informatics Operating Room Vitals and Events Repository."
  cnt <- function(t) c(nocc(t, N1), nocc(t, O1), nocc(t, N2a), nocc(t, N2b), nocc(t, N3)); cm <- cnt(T); cd <- cnt(TX)
  chk("V75g", "r36 的 3 处：表 2 新行名 1 处、旧行名 0 处；表注新句 1 处；图 2 图注 Abbreviation: MOVER 1 处（md 与投稿版 docx）", all(cm == c(1, 0, 1, 1, 1)) && all(cd == c(1, 0, 1, 1, 1)),
      sprintf("md %s；docx %s（新行名 / 旧行名 / 表注新句两段 / 图注）", paste(cm, collapse = "/"), paste(cd, collapse = "/")))
})
# V75h：在线档案 v18-pre4b 的 A14 与合并稿 _r4b（21:38）只差两处：开头的 Working copy 一段与 --- 之后的组装备注（标题降一级不计）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); nh <- function(x) sub("^#+ ", "", x)
  A <- rd(file.path("manuscript", "online_archive_v18pre4b.md")); k <- which(A == "## A14. Record of AI tool use"); M <- rd(file.path("manuscript", "v18_input", "A14_AI使用记录_合并稿_r4b.md")); kd <- which(M == "---")
  ok <- length(k) == 1 && length(kd) == 1 && any(M[(kd + 1):length(M)] == "**组装备注｜不进入投稿稿件**") && { EN <- M[seq_len(kd - 1)]; while (!nzchar(EN[length(EN)])) EN <- EN[-length(EN)]
    kw <- which(startsWith(EN, "**Working copy for author review")); length(kw) == 1 && identical(nh(A[k:length(A)]), nh(EN[-(kw:(kw + 1))])) }
  chk("V75h", "在线档案 v18-pre4b 的 A14 与合并稿 _r4b（2026-11-21 21:38 的一版）只差开头的 Working copy 一段与 --- 之后的组装备注（标题降一级不计）", isTRUE(ok), if (isTRUE(ok)) "只差这两处" else "**有别的差别**")
})
# V75i：标识符补扫（补充 10 第二节第 8 步：20:33 那次补扫之后写的全部文件，含本轮输出）0 命中
local({
  f <- file.path(OUT_DIR, "U75_id_rescan.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  chk("V75i", "标识符补扫（补充 10：第 4 轮 20:33 那次补扫之后写的全部文件，含本轮输出）0 命中", any(x == "结论：所有对象都没有命中。"), if (any(x == "结论：所有对象都没有命中。")) "0 命中" else "**缺少报告或有命中**")
})
# V75j：补充编号核对按 v18-pre4b（取代 V74b；R/U75_v8e_e3b.R → output_safe/U75_v73h_check.md）：E3b、E8b、E9b，引用与预设一一对上；报告结论 PASS，且报告记的 5 个文件的 MD5 与当前相同
local({
  f <- file.path(OUT_DIR, "U75_v73h_check.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]; md_ok <- length(m) == 5 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V75j", "补充编号核对按 v18-pre4b（取代 V74b；E3 换为 E3b、E8 换为 E8b、E9 换为 E9b；引用与预设一一对上；核对的是当前版本）", any(x == "结论：PASS") && md_ok,
      sprintf("%s；MD5 %s", if (length(x)) grep("^合计", x, value = TRUE)[1] else "缺少报告", if (md_ok) "与当前相同" else "与当前不同"))
})
# V76a–V76k（v18 试组装补充 12「定稿预演」，2026-11-23；只追加，上面各项不改）：套用 S-42 与 S-43，A14 换为 11-22 合并稿，图 1、图 3 各改一处标注，新的 R 启动规则，子集与合计相减（补充 12 第 8 步）
#   本轮被取代的原有项（原样保留，加进允许不通过的名单）：V75j → V76k（V8e 按 v18-pre5 重跑后，V75j 记的 V8e 报告 MD5 不再是当前的；V76k 是同一核对按 v18-pre5 做）
#   此后 99_verify 中只允许 V28d、V70i、V72h、V72g、V8e、V73h、V73y、V74b、V75j 不通过（V28d → V42，V70i → V70n，V72h → V72p，V72g → V72q，V8e → V73h → V74b → V75j → V76k，V73y → V75d）
# V76a：本轮输入（manuscript/v18_input/ 中加 _r5 的文件）的 MD5 与补充 12 所列相同
local({
  P <- file.path("manuscript", "v18_input")
  EXP <- c("main_text_r36_r5.md" = "5cef4acbf8cf9a264e3cae4f3ab56692", "正文_r36_作者版式_20261121_r5.docx" = "78e588d3f91b7c4eee80830fa0d335d4", "补充材料改动稿_S1-S43_20261123_r5.md" = "ecf0f1c1df66e0a38b366fa03e88a433",
           "S-42_改动清单_20261122_r5.json" = "80f2ea6985b9c24677ae4aa5a7dcb507", "S-43_改动清单_20261123_r5.json" = "7cfd478d14bf8d5d575d2dff784cea91", "A14_AI使用记录_合并稿_r5.md" = "fcd5eaf310adaa2f90366f1f9af10365",
           "ClaudeCode_补充11报告_处理_20261122_r5.md" = "a159e3203ab7e584a2c510c1c870b696", "v18待改清单_作者改写之外_r5.md" = "cb4038d26aa2c898ded0125f9bb37c62",
           "给ClaudeCode的指令_v18试组装_补充12_定稿预演_20261123_r5.md" = "444b3f00dc34b6ea304f81dfc0fca122", "v18试组装_MD5_r5.txt" = "f68a5a448a395725f7cc67d94ba88994")
  got <- vapply(names(EXP), function(f) if (file.exists(file.path(P, f))) unname(tools::md5sum(file.path(P, f))) else NA_character_, "")
  chk("V76a", "v18 试组装补充 12：本轮输入（r36、作者版式 docx、改动稿 S1-S43、S-42 与 S-43 改动清单、A14 合并稿 11-22 一版、补充 11 报告的处理、待改清单、本指令、MD5 清单）的 MD5 与所列相同", identical(unname(got), unname(EXP)),
      paste(sprintf("%s %s", names(EXP), ifelse(!is.na(got) & got == EXP, "相同", "**不同**")), collapse = "；"))
})
# V76b：正文 v18-pre5（照补充 10 的 V75b、V75g 改认 v18-pre5）：md 与 docx 与 r36 逐字节相同；docx 与 md 逐段相同（U76_docx_compare 结论 PASS，核对的是当前版本）；字数一行（正文 3,926、连小标题 3,961）；
#   首次引用 1–38；四句各恰好一次；占位恰好 6 处；不出现的字符串在 md 与 docx 中 0 处；r36 的 3 处（表 2 新行名、表注新句、图 2 图注）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }; nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  same <- function(a, b) file.exists(a) && file.exists(b) && identical(readBin(a, "raw", file.size(a)), readBin(b, "raw", file.size(b)))
  FM <- file.path("manuscript", "manuscript_v18pre5.md"); FD <- file.path("manuscript", "manuscript_v18pre5.docx")
  s1 <- same(FM, file.path("manuscript", "v18_input", "main_text_r36_r5.md")) && same(FD, file.path("manuscript", "v18_input", "正文_r36_作者版式_20261121_r5.docx"))
  f <- file.path(OUT_DIR, "U76_docx_compare.md"); x <- if (file.exists(f)) rd(f) else character(); m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]
  s2 <- any(x == "结论：PASS") && length(m) == 3 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  Y <- rd(FM); T <- paste(Y, collapse = "\n"); ETH <- "[Insert local Institutional Review Board determination, reference number, and consent status.]"
  ws_k <- function(s) { s <- gsub(ETH, " ", s, fixed = TRUE); s <- gsub("[[:space:]]*<sup>([^<]*)</sup>", "\\1", s); tk <- unlist(strsplit(s, "[[:space:]]+")); sum(nzchar(tk)) }
  para <- function(h) { a <- one(Y == h); b <- a + which(grepl("^## ", Y[(a + 1):length(Y)]))[1] - 1; z <- Y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  a1 <- one(Y == "## Introduction"); b1 <- one(Y == "## Declarations"); bd <- Y[a1:(b1 - 1)]; hd <- bd[grepl("^#+ ", bd)]; bd <- bd[nzchar(bd) & !grepl("^#+ |^---$", bd)]
  ab <- Y[one(grepl("^\\*\\*Background\\.\\*\\*", Y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", Y))]; ab <- ab[nzchar(ab)]
  W <- c(ws_k(ab), ws_k(para("## Introduction")), ws_k(para("## Discussion")), ws_k(bd)); WH <- W[4] + ws_k(sub("^#+ ", "", hd)); WL <- Y[startsWith(Y, "**Word counts:**")]
  num <- function(re) { if (length(WL) != 1) return(NA_real_); z <- regmatches(WL, regexec(re, WL, perl = TRUE))[[1]]; if (length(z) == 2) as.numeric(gsub(",", "", z[2])) else NA_real_ }
  T5 <- c(num("Abstract ([0-9][0-9,]*)"), num("Introduction ([0-9][0-9,]*)"), num("Discussion ([0-9][0-9,]*)"), num("references ([0-9][0-9,]*)"), num("\\(([0-9][0-9,]*) including section headings"))
  s3 <- !anyNA(T5) && all(T5 == c(W, WH)) && length(hd) == 13 && WH <= 3970 && all(W[1:3] <= c(400, 400, 1000)) && W[4] == 3926 && WH == 3961
  body <- Y[one(Y == "## Abstract"):(one(Y == "## Declarations") - 1)]; sp <- gsub("</?sup>", "", unlist(regmatches(body, gregexpr("<sup>[^<]+</sup>", body))))
  ex <- unlist(lapply(sp, function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- suppressWarnings(as.integer(strsplit(trimws(u), "[-–]")[[1]])); if (length(r) == 2) r[1]:r[2] else r }))))
  u72 <- rd("R/U72_text.R"); k <- which(startsWith(u72, "FOUR <- c(")); FOUR <- eval(parse(text = paste(u72[k + 0:4], collapse = "\n"), encoding = "UTF-8")); n4 <- vapply(FOUR, function(s) nocc(T, s), 0)
  PH6 <- c("[Update word count after inserting institutional ethics statement]", ETH, "[Insert acknowledgments if applicable, or delete this line before submission.]", "[confirm public status at submission]",
           "[insert \", as well as six study cases\" if manual check is completed]", "[Confirm after coauthor review and final approval: The authors critically reviewed and revised the manuscript and approved the submitted version.]")
  n6 <- vapply(PH6, function(s) nocc(T, s), 0); allph <- unlist(regmatches(T, gregexpr("\\[(?:Insert|insert|Update|update|Confirm|confirm|Add|add|TBD|To be)[^]]*\\]", T, perl = TRUE)))
  s4 <- !anyNA(ex) && identical(unique(ex), 1:38) && all(n4 == 1) && all(n6 == 1) && length(allph) == 6
  BADS <- c("screened patients", "missing readings", "point-thinning", "unblinding", "No prior study", "increases the odds", "uncovered monitoring time", "under the chosen rules", "public registration", "Sign-in required when checked on", "r32",
            "draft v", "r33", "r34", "r35", "r36", "for reviewers")
  td <- tempfile("v76b_"); dir.create(td); utils::unzip(FD, files = "word/document.xml", exdir = td); X <- rawToChar(readBin(file.path(td, "word", "document.xml"), "raw", file.size(file.path(td, "word", "document.xml")))); Encoding(X) <- "UTF-8"
  TX0 <- paste(gsub("<[^>]+>", "", regmatches(X, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", X, perl = TRUE))[[1]]), collapse = ""); TX <- gsub("&amp;", "&", TX0, fixed = TRUE)
  nb <- sum(vapply(BADS, function(s) nocc(T, s) + nocc(TX0, s), 0)); s5 <- nb == 0
  N1 <- "Sources combined first vs other order: difference in flagged proportion, all / arterial line"; O1 <- "Other order vs sources combined first"
  N2a <- "apply the baseline exclusion of the 2020 public version of BP-03"; N2b <- "(MOVER only) and its artifact rule to the specification side (Supplement S11.4)."; N3 <- "Abbreviation: MOVER, Medical Informatics Operating Room Vitals and Events Repository."
  cnt <- function(t) c(nocc(t, N1), nocc(t, O1), nocc(t, N2a), nocc(t, N2b), nocc(t, N3)); cm <- cnt(T); cd <- cnt(TX); s6 <- all(cm == c(1, 0, 1, 1, 1)) && all(cd == c(1, 0, 1, 1, 1))
  f5 <- function(v) paste(format(v, big.mark = ",", trim = TRUE), collapse = " / ")
  chk("V76b", "正文 v18-pre5：md 与 docx 与 r36 逐字节相同；docx 与 md 逐段相同；字数一行（正文 3,926、连小标题 3,961）；首次引用 1–38；四句；占位 6 处；不出现的字符串；r36 的 3 处（照补充 10 的 V75b、V75g 改认 v18-pre5）", s1 && s2 && s3 && s4 && s5 && s6,
      sprintf("逐字节 %s；docx 对照 %s；字数 %s（算得 %s）；引用、四句、占位 %s；不出现的字符串 %d 处；r36 的 3 处 md %s、docx %s", if (s1) "相同" else "**不同**", if (s2) "PASS" else "**否**", f5(T5), f5(c(W, WH)), if (s4) "是" else "**否**", nb,
              paste(cm, collapse = "/"), paste(cd, collapse = "/")))
})
# V76c：MD5 链 5 个值（补充材料：底子、S-42 后、S-43 后；在线档案：底子、S-42 后即换 A14 之前）与 S-42、S-43 所列相同；套用报告 U76_s42 结论 PASS
local({
  md5 <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else NA_character_; B <- file.path("manuscript", "_v18_build", "r5")
  got <- c(md5(file.path("manuscript", "supplement_v18pre4b.md")), md5(file.path(B, "supplement_v18pre4b_s42.md")), md5(file.path(B, "supplement_v18pre4b_s43.md")),
           md5(file.path("manuscript", "online_archive_v18pre4b.md")), md5(file.path(B, "online_archive_v18pre4b_s42.md")))
  want <- c("f6a6ed8501606429f08b2d944e186089", "e691bc85444c8226caef1bee530ecf0a", "613c8d58cc2ab04afd18698da5f63e18", "36954dd6da61db92b5bf8e98ee691047", "6399f7fa20f089d1087ce35cc7a7a73a")
  f <- file.path(OUT_DIR, "U76_s42.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  chk("V76c", "S-42 与 S-43 的 MD5 链（补充材料：底子、S-42 后、S-43 后；在线档案：底子、S-42 后即换 A14 之前）与所列相同；22 + 6 项逐项核对相符（R/U76_s42.R 结论 PASS）", identical(got, want) && any(startsWith(x, "结论：PASS")),
      sprintf("5 个值：%s；套用报告：%s", paste(ifelse(!is.na(got) & got == want, "相同", "**不同**"), collapse = "/"), if (any(startsWith(x, "结论：PASS"))) "PASS" else "**否**"))
})
# V76d：逐行核对 v18-pre4b → v18-pre5（R/U76_v8h_check.R，含规则 (d)–(f)，另以 S-42、S-43 的 json 独立重做）：补充材料每一行变动都归到 S-42、S-43 或导读页码；在线档案每一行变动都归到 S-42 或 A14；报告结论 PASS，核对的是当前版本
local({
  f <- file.path(OUT_DIR, "U76_v8h_check.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]; md_ok <- length(m) == 6 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V76d", "逐行核对 v18-pre4b → v18-pre5（规则 (d)–(f) 照第 4 轮，另以 S-42、S-43 的 json 独立重做）：补充材料的变动都归到 S-42、S-43 或导读页码；在线档案的变动都归到 S-42 或 A14（U76_v8h_check 结论 PASS，核对的是当前版本）",
      any(x == "结论：PASS") && md_ok, sprintf("%s；MD5 %s", if (length(x)) paste(sub(" —— .*$", "", x[grepl("^\\[(PASS|FAIL)\\] [1-4] ", x)]), collapse = "；") else "缺少报告", if (md_ok) "与当前相同" else "**与当前不同**"))
})
# V76e：图（figures_v18r5）：图 1 中 "Inpatient surgery; age ≥18 yr" 1 处、没有 "Excluding outpatient surgery"；图 3 中没有 "(not estimated)"，"(not reported)" 的处数与 figures_v18r4 的图 3 中 "(not estimated)" 的相同（按 PDF 中的词数，六个分图各 1 处），仍没有 "events"；
#   图 1 与图 3 都按 PDF 中的词序列数（三栏并排，pdf_text 按行读出时各栏文字交错）；新旧作图数据表只差这两处文字（图 1：一格；图 3 的作图数据表中没有说明文字，新旧逐格相同，说明的改动由图的核对报告的全部文字对照查）；图 2、图 S11.1a（PDF、TIFF、PNG）与 figures_v18r4 的 MD5 相同；两份图的核对报告结论 PASS
local({
  F5 <- file.path("manuscript", "figures_v18r5"); F4 <- file.path("manuscript", "figures_v18r4"); md5 <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else NA_character_
  ptx <- function(f) if (file.exists(f)) paste(pdftools::pdf_text(f), collapse = "\n") else NA_character_; sq <- function(s) gsub("[[:space:]]+", "", s); nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  t1 <- ptx(file.path(F5, "Figure1.pdf")); t3 <- ptx(file.path(F5, "Figure3.pdf")); t34 <- ptx(file.path(F4, "Figure3.pdf"))
  wd <- function(f) if (file.exists(f)) pdftools::pdf_data(f)[[1]]$text else NA_character_; wseq <- function(w, s) sum(vapply(seq_len(max(0, length(w) - length(s) + 1)), function(i) all(w[i + seq_along(s) - 1] == s), TRUE))
  w1 <- wd(file.path(F5, "Figure1.pdf")); w14 <- wd(file.path(F4, "Figure1.pdf")); n14 <- wseq(w14, c("Excluding", "outpatient", "surgery;", "age", "≥18", "yr"))
  n1i <- wseq(w1, c("Inpatient", "surgery;", "age", "≥18", "yr")); n1x <- wseq(w1, c("Excluding", "outpatient")) + sum(w1 == "outpatient") + if (is.na(t1)) NA else nocc(sq(t1), "Excludingoutpatient")
  # 图 3 的三栏并排，pdf_text 按行读出时各栏文字交错，"(not" 与后一词常被别栏的字隔开，所以按 pdf_data 的词数："(not" 之后的 "estimated):" 与 "reported):" 各自成词
  w3 <- wd(file.path(F5, "Figure3.pdf")); w34 <- wd(file.path(F4, "Figure3.pdf"))
  sp1 <- function(s) gsub("[[:space:]]+", " ", s); ne5 <- sum(w3 == "estimated):") + if (is.na(t3)) NA else nocc(sp1(t3), "(not estimated)"); nr5 <- sum(w3 == "reported):"); ne4 <- sum(w34 == "estimated):")
  ok1 <- isTRUE(n1i == 1 && n1x == 0 && n14 == 1); ok3 <- isTRUE(ne5 == 0 && nr5 == ne4 && ne4 == 6 && sum(w3 == "(not") == 6 && !grepl("events", t3, fixed = TRUE) && !any(grepl("events", w3, fixed = TRUE)))
  rdc <- function(f) if (file.exists(f)) utils::read.csv(f, colClasses = "character", check.names = FALSE, encoding = "UTF-8") else NULL
  dcmp <- function(a, b, fun) { if (is.null(a) || is.null(b) || !identical(dim(a), dim(b)) || !identical(names(a), names(b))) return(NA_integer_); A <- as.matrix(a); B <- as.matrix(b); A[is.na(A)] <- ""; B[is.na(B)] <- ""
    d <- which(A != B); if (!all(B[d] == fun(A[d]))) return(-1L); length(d) }
  d1 <- dcmp(rdc(file.path(OUT_DIR, "U74_figure1_data_new.csv")), rdc(file.path(OUT_DIR, "U76_figure1_data_new.csv")), function(v) ifelse(grepl("Excluding outpatient surgery;", v, fixed = TRUE), sub("Excluding outpatient surgery;", "Inpatient surgery;", v, fixed = TRUE), paste0(v, "\u0001")))
  d3 <- dcmp(rdc(file.path(OUT_DIR, "U76_figure3_data_r4.csv")), rdc(file.path(OUT_DIR, "U76_figure3_data_new.csv")), function(v) ifelse(grepl("(not estimated)", v, fixed = TRUE), gsub("(not estimated)", "(not reported)", v, fixed = TRUE), paste0(v, "\u0001")))
  okd <- isTRUE(d1 == 1) && isTRUE(d3 == 0)
  CP <- c("Figure2.pdf", "Figure2.tif", "FigureS11_1a.pdf", "FigureS11_1a.tif", "FigureS11_1a.png"); cpm <- vapply(CP, function(f) isTRUE(md5(file.path(F5, f)) == md5(file.path(F4, f))), TRUE)
  r1 <- file.path(OUT_DIR, "U76_figure1_check.md"); r3 <- file.path(OUT_DIR, "U76_figure3_check.md"); x1 <- if (file.exists(r1)) readLines(r1, encoding = "UTF-8", warn = FALSE) else character(); x3 <- if (file.exists(r3)) readLines(r3, encoding = "UTF-8", warn = FALSE) else character()
  okr <- any(x1 == "补充 12 结论：PASS") && any(startsWith(x3, "结论：PASS"))
  chk("V76e", "图（figures_v18r5）：图 1 \"Inpatient surgery; age ≥18 yr\" 1 处、\"Excluding outpatient surgery\" 0 处；图 3 \"(not estimated)\" 0 处、\"(not reported)\" 与原 \"(not estimated)\" 处数相同、没有 events；新旧作图数据表只差这两处文字；图 2、图 S11.1a 与 figures_v18r4 的 MD5 相同；核对报告 PASS",
      ok1 && ok3 && okd && all(cpm) && okr,
      sprintf("图 1：Inpatient %s 处、Excluding %s 处；图 3：not estimated %s 处、not reported %s 处（原 not estimated %s 处），events %s；数据表不同的格：图 1 %s、图 3 %s；图 2、图 S11.1a 的 %d 个文件 MD5 %s；报告 %s",
              n1i, n1x, ne5, nr5, ne4, if (!is.na(t3) && !grepl("events", t3, fixed = TRUE)) "0 处" else "**有**", d1, d3, length(CP), if (all(cpm)) "相同" else "**不同**", if (okr) "PASS" else "**否**"))
})
# V76f：在线档案 v18-pre5 的 A14 与合并稿 _r5（11-22）只差两处：开头的 Working copy 一段与 --- 之后的组装备注（标题降一级不计）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); nh <- function(x) sub("^#+ ", "", x)
  A <- rd(file.path("manuscript", "online_archive_v18pre5.md")); k <- which(A == "## A14. Record of AI tool use"); M <- rd(file.path("manuscript", "v18_input", "A14_AI使用记录_合并稿_r5.md")); kd <- which(M == "---")
  ok <- length(k) == 1 && length(kd) == 1 && any(M[(kd + 1):length(M)] == "**组装备注｜不进入投稿稿件**") && { EN <- M[seq_len(kd - 1)]; while (!nzchar(EN[length(EN)])) EN <- EN[-length(EN)]
    kw <- which(startsWith(EN, "**Working copy for author review")); length(kw) == 1 && identical(nh(A[k:length(A)]), nh(EN[-(kw:(kw + 1))])) }
  chk("V76f", "在线档案 v18-pre5 的 A14 与合并稿 _r5（11-22 的一版）只差开头的 Working copy 一段与 --- 之后的组装备注（标题降一级不计）", isTRUE(ok), if (isTRUE(ok)) "只差这两处" else "**有别的差别**")
})
# V76g：R 启动规则（补充 11 处理记录第二节）：新门控 rgate_r5.sh 设了 RENV_CONFIG_REPOS_OVERRIDE=file:///C:/mover/no_network_repo、做了 renv 版本检查（项目库 DESCRIPTION 与 renv.lock），该文件夹没有建；
#   试启动的两项结果对（.libPaths()[1] 指向项目的 renv/library，renv 1.3.1）；本轮日志中没有 bootstrap 或 cloud.r-project.org 的提示（有的话写明处数，都已照随机错误记进 rand_errors.txt 的算通过）
local({
  rd <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character(); B <- file.path("manuscript", "_v18_build")
  G <- rd(file.path(B, "rgate_r5.sh")); W <- rd(file.path(B, "rwait_r5.sh"))
  okg <- any(grepl("export RENV_CONFIG_REPOS_OVERRIDE=file:///C:/mover/no_network_repo", G, fixed = TRUE)) && any(grepl("renv/library/windows/R-4.6/x86_64-w64-mingw32/renv/DESCRIPTION", G, fixed = TRUE)) &&
    any(grepl("renv.lock", G, fixed = TRUE)) && any(grepl("exit 98", G, fixed = TRUE)) && any(grepl("rgate_r5.sh", W, fixed = TRUE)) && !dir.exists("C:/mover/no_network_repo")
  TL <- rd(file.path(B, "r5", "U76_trial_launch.txt")); lp <- sub("^\\.libPaths\\(\\)\\[1\\] = ", "", TL[startsWith(TL, ".libPaths()[1] = ")]); rv <- sub("^packageVersion\\(\"renv\"\\) = ", "", TL[startsWith(TL, "packageVersion(\"renv\") = ")])
  okt <- length(lp) == 1 && grepl("mover_gi_project/renv/library/", trimws(lp), fixed = TRUE) && length(rv) == 1 && trimws(rv) == "1.3.1"
  LF <- c(file.path(B, "U76_chain_docx_log.txt"), list.files(file.path(B, "r5"), pattern = "(log|launch).*\\.txt$", full.names = TRUE))
  LX <- unlist(lapply(LF, rd)); nb <- sum(grepl("bootstrap", LX, ignore.case = TRUE)); nc <- sum(grepl("cloud.r-project.org", LX, fixed = TRUE))
  RE <- rd(file.path(OUT_DIR, "U44_runs", "logs", "rand_errors.txt")); nre <- sum(grepl("U76", RE, fixed = TRUE) & grepl("bootstrap|cloud\\.r-project", RE))
  okl <- (nb + nc) == 0 || nre >= 1
  chk("V76g", "R 启动规则：rgate_r5.sh 设了 RENV_CONFIG_REPOS_OVERRIDE 并做 renv 版本检查（no_network_repo 文件夹没有建）；试启动 .libPaths()[1] 指向项目 renv/library、renv 1.3.1；本轮日志没有 bootstrap 或 cloud.r-project.org 的提示（有的已照随机错误处理）",
      okg && okt && okl, sprintf("门控：%s；试启动：%s（renv %s）；日志 %d 个，bootstrap %d 处、cloud.r-project.org %d 处%s", if (okg) "是" else "**否**", if (okt) "对" else "**不对**", if (length(rv)) trimws(rv) else "缺", length(LF), nb, nc,
                               if (nb + nc > 0) sprintf("（rand_errors.txt 中记了 %d 行）", nre) else ""))
})
# V76h：子集与合计相减（R/U76_subset.R）：两份新 md 中没有差在 1–10 的地方；S-42 的 (a)、(i)、(k) 三处写作 masked，不在差的表中；记录核对的是当前版本
local({
  f <- file.path("manuscript", "_v18_build", "r5", "U76_subset.rds"); z <- if (file.exists(f)) readRDS(f) else NULL
  cur <- c(unname(tools::md5sum(file.path("manuscript", "supplement_v18pre5.md"))), unname(tools::md5sum(file.path("manuscript", "online_archive_v18pre5.md"))))
  ok <- !is.null(z) && identical(unname(z$md5), cur) && NROW(z$H) == 0 && (z$nrow + z$ntxt) > 0 && isTRUE(z$ok_aik)
  chk("V76h", "子集与合计相减（补充 12 第 6 步第 2 项）：补充材料与在线档案 v18-pre5 中没有差在 1–10 的地方；S-42 的 (a)、(i)、(k) 三处写作 masked（核对的是当前版本）", ok,
      if (is.null(z)) "缺少记录" else sprintf("查了表中 %d 处、行文 %d 处；差在 1–10 的 %d 处；S-42 (a)(i)(k) %s；MD5 %s", z$nrow, z$ntxt, NROW(z$H), if (isTRUE(z$ok_aik)) "都写作 masked" else "**否**", if (identical(unname(z$md5), cur)) "与当前相同" else "**与当前不同**"))
})
# V76i：标识符补扫（补充 12 第 7 步：补充 10 那次补扫之后写的全部文件，含本轮输出）0 命中
local({
  f <- file.path(OUT_DIR, "U76_id_rescan.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  chk("V76i", "标识符补扫（补充 12：补充 10 那次补扫之后写的全部文件，含本轮输出）0 命中", any(x == "结论：所有对象都没有命中。"), if (any(x == "结论：所有对象都没有命中。")) "0 命中" else "**缺少报告或有命中**")
})
# V76j：补充材料 v18-pre5 中不再有 "draft v"、"N4/N5"、"C0b r3"；"N1"（整词）只有 S8.11 代码块中注释行的一处
local({
  S <- readLines(file.path("manuscript", "supplement_v18pre5.md"), encoding = "UTF-8", warn = FALSE); nocc <- function(a) sum(lengths(regmatches(S, gregexpr(a, S, fixed = TRUE))))
  fence <- cumsum(startsWith(S, "```")) %% 2 == 1 & !startsWith(S, "```"); secof <- function(i) { h <- which(grepl("^#{2,4} ", S[seq_len(i)]) & !fence[seq_len(i)]); sub("^#+ ", "", S[max(h)]) }
  hn <- which(grepl("\\bN1\\b", S, perl = TRUE)); nn <- sum(lengths(regmatches(S, gregexpr("\\bN1\\b", S, perl = TRUE))))
  okn <- nn == 1 && length(hn) == 1 && fence[hn] && startsWith(secof(hn), "S8.11 ") && grepl("^ *[0-9]+ \\| *#", S[hn])
  n3 <- c(nocc("draft v"), nocc("N4/N5"), nocc("C0b r3"))
  chk("V76j", "补充材料 v18-pre5：\"draft v\"、\"N4/N5\"、\"C0b r3\" 各 0 处；\"N1\" 只有 S8.11 代码块中注释行的一处", all(n3 == 0) && okn,
      sprintf("draft v %d、N4/N5 %d、C0b r3 %d 处；N1 %d 处%s", n3[1], n3[2], n3[3], nn, if (length(hn) == 1) sprintf("（第 %d 行，%s，%s）", hn, secof(hn), if (fence[hn]) "代码块中" else "**不在代码块中**") else ""))
})
# V76k：补充编号核对按 v18-pre5（取代 V75j；R/U76_v8e_e3b.R → output_safe/U76_v73h_check.md）：E3b、E8b、E9b，引用与预设一一对上；报告结论 PASS，且报告记的 5 个文件的 MD5 与当前相同
local({
  f <- file.path(OUT_DIR, "U76_v73h_check.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]; md_ok <- length(m) == 5 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V76k", "补充编号核对按 v18-pre5（取代 V75j；E3 换为 E3b、E8 换为 E8b、E9 换为 E9b；引用与预设一一对上；核对的是当前版本）", any(x == "结论：PASS") && md_ok,
      sprintf("%s；MD5 %s", if (length(x)) grep("^合计", x, value = TRUE)[1] else "缺少报告", if (md_ok) "与当前相同" else "与当前不同"))
})
# V77a–V77k（v18 试组装补充 13「r37 预演」，2026-11-24；只追加，上面各项不改）：正文换为 r37，在线档案套用 S-44、删去 A11 的中文备注（S-38 (e)）、A14 换为 11-23 合并稿；图不重画；补充材料不变
#   本轮被取代的原有项（原样保留，加进允许不通过的名单）：V76k → V77j（V8e 按 v18-pre6 重跑后，V76k 记的报告 MD5 不再是当前的；V77j 是同一核对按 v18-pre6 做）
#   此后 99_verify 中只允许 V28d、V70i、V72h、V72g、V8e、V73h、V73y、V74b、V75j、V76k 不通过（V28d → V42，V70i → V70n，V72h → V72p，V72g → V72q，V8e → V73h → V74b → V75j → V76k → V77j，V73y → V75d）
# V77a：本轮输入（manuscript/v18_input/ 中加 _r6 的文件）的 MD5 与补充 13 及 v18试组装_MD5.txt 所列相同
local({
  P <- file.path("manuscript", "v18_input")
  EXP <- c("main_text_r37_r6.md" = "494cd193d618efa4e2f48adb979a6982", "正文_r37_作者版式_20261123_r6.docx" = "169d95c27081bdc88a0010f637a18646", "R37_edits_r6.json" = "23f9b6a476cbd3444b769b0de6773ce4",
           "S-44_改动清单_20261123_r6.json" = "e107f885feff81ba4ea5664f1f3dd3b8", "补充材料改动稿_S1-S44_20261123_r6.md" = "27d130c5445048618e7d6f827dec02c9", "A14_AI使用记录_合并稿_r6.md" = "b0bbdea35b8586134a126122e65db977",
           "v18待改清单_作者改写之外_r6.md" = "97eea2928199354c04333684d35f2dbe", "给ClaudeCode的指令_v18试组装_补充13_夜间_r37预演_20261123_r6.md" = "c0f4afd9c89fade601ff726950275ca5", "v18试组装_MD5_r6.txt" = "b999da940e5fd5206a0f93b10a4ee3de")
  got <- vapply(names(EXP), function(f) if (file.exists(file.path(P, f))) unname(tools::md5sum(file.path(P, f))) else NA_character_, "")
  chk("V77a", "v18 试组装补充 13：本轮输入（r37、作者版式 docx、R37_edits、S-44 改动清单、改动稿 S1-S44、A14 合并稿 11-23 一版、待改清单、本指令、MD5 清单）的 MD5 与所列相同", identical(unname(got), unname(EXP)),
      paste(sprintf("%s %s", names(EXP), ifelse(!is.na(got) & got == EXP, "相同", "**不同**")), collapse = "；"))
})
# V77b：正文 v18-pre6（照补充 12 的 V76b 改认 v18-pre6）：md 与 docx 与 r37 逐字节相同；docx 与 md 逐段相同（U77_docx_compare 结论 PASS，核对的是当前版本）；
#   字数：标题页字数一行的五个数与按标题页算法（V73k）算得的相同，且摘要 396、正文主体 3,896、连小标题 3,931（补充 13 所给）；首次引用 1–38；四句各恰好一次；占位恰好 6 处；不出现的字符串（另加 r37）0 处；r36 的 3 处仍各一次
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }; nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  same <- function(a, b) file.exists(a) && file.exists(b) && identical(readBin(a, "raw", file.size(a)), readBin(b, "raw", file.size(b)))
  FM <- file.path("manuscript", "manuscript_v18pre6.md"); FD <- file.path("manuscript", "manuscript_v18pre6.docx")
  s1 <- same(FM, file.path("manuscript", "v18_input", "main_text_r37_r6.md")) && same(FD, file.path("manuscript", "v18_input", "正文_r37_作者版式_20261123_r6.docx"))
  f <- file.path(OUT_DIR, "U77_docx_compare.md"); x <- if (file.exists(f)) rd(f) else character(); m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]
  s2 <- any(x == "结论：PASS") && length(m) == 3 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  Y <- rd(FM); T <- paste(Y, collapse = "\n"); ETH <- "[Insert local Institutional Review Board determination, reference number, and consent status.]"
  ws_k <- function(s) { s <- gsub(ETH, " ", s, fixed = TRUE); s <- gsub("[[:space:]]*<sup>([^<]*)</sup>", "\\1", s); tk <- unlist(strsplit(s, "[[:space:]]+")); sum(nzchar(tk)) }
  para <- function(h) { a <- one(Y == h); b <- a + which(grepl("^## ", Y[(a + 1):length(Y)]))[1] - 1; z <- Y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  a1 <- one(Y == "## Introduction"); b1 <- one(Y == "## Declarations"); bd <- Y[a1:(b1 - 1)]; hd <- bd[grepl("^#+ ", bd)]; bd <- bd[nzchar(bd) & !grepl("^#+ |^---$", bd)]
  ab <- Y[one(grepl("^\\*\\*Background\\.\\*\\*", Y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", Y))]; ab <- ab[nzchar(ab)]
  W <- c(ws_k(ab), ws_k(para("## Introduction")), ws_k(para("## Discussion")), ws_k(bd)); WH <- W[4] + ws_k(sub("^#+ ", "", hd)); WL <- Y[startsWith(Y, "**Word counts:**")]
  num <- function(re) { if (length(WL) != 1) return(NA_real_); z <- regmatches(WL, regexec(re, WL, perl = TRUE))[[1]]; if (length(z) == 2) as.numeric(gsub(",", "", z[2])) else NA_real_ }
  T5 <- c(num("Abstract ([0-9][0-9,]*)"), num("Introduction ([0-9][0-9,]*)"), num("Discussion ([0-9][0-9,]*)"), num("references ([0-9][0-9,]*)"), num("\\(([0-9][0-9,]*) including section headings"))
  s3 <- !anyNA(T5) && all(T5 == c(W, WH)) && length(hd) == 13 && WH <= 3970 && all(W[1:3] <= c(400, 400, 1000)) && W[1] == 396 && W[4] == 3896 && WH == 3931
  body <- Y[one(Y == "## Abstract"):(one(Y == "## Declarations") - 1)]; sp <- gsub("</?sup>", "", unlist(regmatches(body, gregexpr("<sup>[^<]+</sup>", body))))
  ex <- unlist(lapply(sp, function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- suppressWarnings(as.integer(strsplit(gsub("^[[:space:]]+|[[:space:]]+$", "", u), "[-–]")[[1]])); if (length(r) == 2) r[1]:r[2] else r }))))
  u72 <- rd("R/U72_text.R"); k <- which(startsWith(u72, "FOUR <- c(")); FOUR <- eval(parse(text = paste(u72[k + 0:4], collapse = "\n"), encoding = "UTF-8")); n4 <- vapply(FOUR, function(s) nocc(T, s), 0)
  PH6 <- c("[Update word count after inserting institutional ethics statement]", ETH, "[Insert acknowledgments if applicable, or delete this line before submission.]", "[confirm public status at submission]",
           "[insert \", as well as six study cases\" if manual check is completed]", "[Confirm after coauthor review and final approval: The authors critically reviewed and revised the manuscript and approved the submitted version.]")
  n6 <- vapply(PH6, function(s) nocc(T, s), 0); allph <- unlist(regmatches(T, gregexpr("\\[(?:Insert|insert|Update|update|Confirm|confirm|Add|add|TBD|To be)[^]]*\\]", T, perl = TRUE)))
  s4 <- !anyNA(ex) && identical(unique(ex), 1:38) && all(n4 == 1) && all(n6 == 1) && length(allph) == 6
  BADS <- c("screened patients", "missing readings", "point-thinning", "unblinding", "No prior study", "increases the odds", "uncovered monitoring time", "under the chosen rules", "public registration", "Sign-in required when checked on", "r32",
            "draft v", "r33", "r34", "r35", "r36", "r37", "for reviewers")
  td <- tempfile("v77b_"); dir.create(td); utils::unzip(FD, files = "word/document.xml", exdir = td); X <- rawToChar(readBin(file.path(td, "word", "document.xml"), "raw", file.size(file.path(td, "word", "document.xml")))); Encoding(X) <- "UTF-8"
  TX0 <- paste(gsub("<[^>]+>", "", regmatches(X, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", X, perl = TRUE))[[1]]), collapse = ""); TX <- gsub("&amp;", "&", TX0, fixed = TRUE)
  nb <- sum(vapply(BADS, function(s) nocc(T, s) + nocc(TX0, s), 0)); s5 <- nb == 0
  N1 <- "Sources combined first vs other order: difference in flagged proportion, all / arterial line"; O1 <- "Other order vs sources combined first"
  N2a <- "apply the baseline exclusion of the 2020 public version of BP-03"; N2b <- "(MOVER only) and its artifact rule to the specification side (Supplement S11.4)."; N3 <- "Abbreviation: MOVER, Medical Informatics Operating Room Vitals and Events Repository."
  cnt <- function(t) c(nocc(t, N1), nocc(t, O1), nocc(t, N2a), nocc(t, N2b), nocc(t, N3)); cm <- cnt(T); cd <- cnt(TX); s6 <- all(cm == c(1, 0, 1, 1, 1)) && all(cd == c(1, 0, 1, 1, 1))
  f5 <- function(v) paste(format(v, big.mark = ",", trim = TRUE), collapse = " / ")
  chk("V77b", "正文 v18-pre6：md 与 docx 与 r37 逐字节相同；docx 与 md 逐段相同；字数一行（与标题页算法算得的相同；摘要 396、正文 3,896、连小标题 3,931）；首次引用 1–38；四句；占位 6 处；不出现的字符串；r36 的 3 处（照补充 12 的 V76b 改认 v18-pre6）", s1 && s2 && s3 && s4 && s5 && s6,
      sprintf("逐字节 %s；docx 对照 %s；字数一行 %s（算得 %s）%s；引用、四句、占位 %s；不出现的字符串 %d 处；r36 的 3 处 md %s、docx %s", if (s1) "相同" else "**不同**", if (s2) "PASS" else "**否**", f5(T5), f5(c(W, WH)),
              if (!anyNA(T5) && !all(T5 == c(W, WH))) sprintf("（**不同的：%s**）", paste(c("摘要", "引言", "讨论", "正文主体", "连小标题")[T5 != c(W, WH)], collapse = "、")) else "", if (s4) "是" else "**否**", nb,
              paste(cm, collapse = "/"), paste(cd, collapse = "/")))
})
# V77c：正文 v18-pre6 与 v18-pre5 的差别恰好是 R37_edits_r6.json 的 27 项（独立重做：每项的 old 在 v18-pre5 中恰好一次，依次套上，结果与 v18-pre6 逐行相同；U77_text 的结论相同）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  M5 <- rd(file.path("manuscript", "manuscript_v18pre5.md")); M6 <- rd(file.path("manuscript", "manuscript_v18pre6.md")); ED <- jsonlite::fromJSON(file.path("manuscript", "v18_input", "R37_edits_r6.json"), simplifyVector = FALSE)
  Z <- M5; okz <- length(ED) == 27; n1 <- 0L
  for (e in ED) { k <- which(vapply(Z, function(l) nocc(l, e$old) == 1, TRUE)); if (length(k) == 1 && nocc(paste(Z, collapse = "\n"), e$old) == 1 && !identical(e$old, e$new)) { Z[k] <- sub(e$old, e$new, Z[k], fixed = TRUE); n1 <- n1 + 1L } else okz <- FALSE }
  f <- file.path(OUT_DIR, "U77_text.md"); x <- if (file.exists(f)) rd(f) else character()
  ok <- okz && identical(Z, M6) && any(startsWith(x, "结论：r37 与 r36 只差这 27 项"))
  chk("V77c", "正文 v18-pre6 与 v18-pre5 的差别恰好是 R37_edits 的 27 项（独立重做，结果与 v18-pre6 逐行相同）", ok,
      sprintf("27 项中可唯一定位并套上的 %d 项；套上后与 v18-pre6 逐行相同：%s；变了的行 %d 行；U77_text 结论：%s", n1, if (identical(Z, M6)) "是" else "**否**", sum(M5 != M6), if (any(startsWith(x, "结论：r37 与 r36 只差这 27 项"))) "相同" else "**不同或缺**"))
})
# V77d：MD5 链：补充材料 v18-pre6 = v18-pre5（613c8d58…）；在线档案：底子 v18-pre5、S-44 后、S-38 (e) 后三个值与补充 13 所列相同；套用报告 U77_s44 结论 PASS
local({
  md5 <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else NA_character_; B <- file.path("manuscript", "_v18_build", "r6")
  got <- c(md5(file.path("manuscript", "supplement_v18pre6.md")), md5(file.path("manuscript", "supplement_v18pre5.md")), md5(file.path("manuscript", "online_archive_v18pre5.md")), md5(file.path(B, "online_archive_v18pre5_s44.md")), md5(file.path(B, "online_archive_v18pre5_s44_s38e.md")))
  want <- c("613c8d58cc2ab04afd18698da5f63e18", "613c8d58cc2ab04afd18698da5f63e18", "fd2d6bf1b048dc0c2e62c1ae3db6ef8b", "1efa44124ba93776484a48fadb40c724", "b1d4c3b298fcd9f405eacd350fc39f9b")
  f <- file.path(OUT_DIR, "U77_s44.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  chk("V77d", "MD5 链：补充材料 v18-pre6 与 v18-pre5 相同；在线档案的底子、S-44 后、S-38 (e) 后三个值与所列相同；S-44 的 37 项与 S-38 (e) 逐项核对相符（R/U77_s44.R 结论 PASS）", identical(got, want) && any(startsWith(x, "结论：PASS")),
      sprintf("5 个值：%s；套用报告：%s", paste(ifelse(!is.na(got) & got == want, "相同", "**不同**"), collapse = "/"), if (any(startsWith(x, "结论：PASS"))) "PASS" else "**否**"))
})
# V77e：在线档案 v18-pre6 的 A14 与合并稿 _r6（11-23）只差开头的 Working copy 一段与 --- 之后的组装备注（标题降一级不计）；A11 标题之后（到 A12 之前）不再有以 "[v18：" 开头的行，全文也没有
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); nh <- function(x) sub("^#+ ", "", x)
  A <- rd(file.path("manuscript", "online_archive_v18pre6.md")); k <- which(A == "## A14. Record of AI tool use"); M <- rd(file.path("manuscript", "v18_input", "A14_AI使用记录_合并稿_r6.md")); kd <- which(M == "---")
  ok <- length(k) == 1 && length(kd) == 1 && any(M[(kd + 1):length(M)] == "**组装备注｜不进入投稿稿件**") && { EN <- M[seq_len(kd - 1)]; while (!nzchar(EN[length(EN)])) EN <- EN[-length(EN)]
    kw <- which(startsWith(EN, "**Working copy for author review")); length(kw) == 1 && identical(nh(A[k:length(A)]), nh(EN[-(kw:(kw + 1))])) }
  a11 <- which(startsWith(A, "## A11. ")); a12 <- which(startsWith(A, "## A12. ")); n11 <- if (length(a11) == 1 && length(a12) == 1) sum(startsWith(A[a11:a12], "[v18：")) else NA; nall <- sum(startsWith(A, "[v18："))
  chk("V77e", "在线档案 v18-pre6 的 A14 与合并稿 _r6（11-23 的一版）只差开头的 Working copy 一段与 --- 之后的组装备注（标题降一级不计）；A11 标题之后不再有以 \"[v18：\" 开头的一行（全文也没有）",
      isTRUE(ok) && isTRUE(n11 == 0) && nall == 0, sprintf("A14：%s；A11 中以 [v18： 开头的行 %s 行，全文 %d 行", if (isTRUE(ok)) "只差这两处" else "**有别的差别**", n11, nall))
})
# V77f：四张图：投稿文件夹 05_tables_figures/v18试组装_pre6/ 中的 PDF 与 TIFF（8 个文件）与 manuscript/figures_v18r5/ 的 MD5 相同（本轮不重画）
local({
  md5 <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else NA_character_; D <- file.path("manuscript", "submission", "05_tables_figures", "v18试组装_pre6"); R5 <- file.path("manuscript", "figures_v18r5")
  FF <- as.vector(outer(c("Figure1", "Figure2", "Figure3", "FigureS11_1a"), c(".pdf", ".tif"), paste0)); sm <- vapply(FF, function(f) isTRUE(md5(file.path(D, f)) == md5(file.path(R5, f))), TRUE)
  chk("V77f", "四张图（05_tables_figures/v18试组装_pre6/ 的 8 个 PDF 与 TIFF）与 manuscript/figures_v18r5/ 的 MD5 相同（本轮不重画）", all(sm), sprintf("%d 个文件中相同的 %d 个%s", length(FF), sum(sm), if (all(sm)) "" else paste0("；**不同：", paste(FF[!sm], collapse = "、"), "**")))
})
# V77g：子集与合计相减（R/U77_subset.R）：两份 v18-pre6 的 md 中没有差在 1–10 的地方；S-42 的 (a)、(i)、(k) 三处写作 masked；记录核对的是当前版本
local({
  f <- file.path("manuscript", "_v18_build", "r6", "U77_subset.rds"); z <- if (file.exists(f)) readRDS(f) else NULL
  cur <- c(unname(tools::md5sum(file.path("manuscript", "supplement_v18pre6.md"))), unname(tools::md5sum(file.path("manuscript", "online_archive_v18pre6.md"))))
  ok <- !is.null(z) && identical(unname(z$md5), cur) && NROW(z$H) == 0 && (z$nrow + z$ntxt) > 0 && isTRUE(z$ok_aik)
  chk("V77g", "子集与合计相减（补充 13 第 6 步）：补充材料与在线档案 v18-pre6 中没有差在 1–10 的地方；S-42 的 (a)、(i)、(k) 三处写作 masked（核对的是当前版本）", ok,
      if (is.null(z)) "缺少记录" else sprintf("查了表中 %d 处、行文 %d 处；差在 1–10 的 %d 处；S-42 (a)(i)(k) %s；MD5 %s", z$nrow, z$ntxt, NROW(z$H), if (isTRUE(z$ok_aik)) "都写作 masked" else "**否**", if (identical(unname(z$md5), cur)) "与当前相同" else "**与当前不同**"))
})
# V77h：标识符补扫（补充 13 第 7 步：补充 12 那次补扫之后写的全部文件，含本轮输出）0 命中
local({
  f <- file.path(OUT_DIR, "U77_id_rescan.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  chk("V77h", "标识符补扫（补充 13：补充 12 那次补扫之后写的全部文件，含本轮输出）0 命中", any(x == "结论：所有对象都没有命中。"), if (any(x == "结论：所有对象都没有命中。")) "0 命中" else "**缺少报告或有命中**")
})
# V77i：正文 v18-pre6 的 AI 声明（Declarations 中的一段）中有 "Gemini (Google)" 1 处（全文也只有这 1 处；投稿版 docx 中也是 1 处）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  Y <- rd(file.path("manuscript", "manuscript_v18pre6.md")); kd <- which(Y == "## Declarations"); kr <- which(Y == "## References")
  dec <- if (length(kd) == 1 && length(kr) == 1) Y[(kd + 1):(kr - 1)] else character(); kg <- which(grepl("Gemini (Google)", dec, fixed = TRUE))
  ai <- length(kg) == 1 && grepl("generative|artificial intelligence|AI", dec[kg], ignore.case = FALSE)
  FD <- file.path("manuscript", "manuscript_v18pre6.docx"); td <- tempfile("v77i_"); dir.create(td); utils::unzip(FD, files = "word/document.xml", exdir = td)
  X <- rawToChar(readBin(file.path(td, "word", "document.xml"), "raw", file.size(file.path(td, "word", "document.xml")))); Encoding(X) <- "UTF-8"
  TX <- paste(gsub("<[^>]+>", "", regmatches(X, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", X, perl = TRUE))[[1]]), collapse = "")
  nm <- nocc(paste(Y, collapse = "\n"), "Gemini (Google)"); nd <- nocc(TX, "Gemini (Google)")
  chk("V77i", "正文 v18-pre6 的 AI 声明中有 \"Gemini (Google)\" 1 处（全文与投稿版 docx 中也都是 1 处）", ai && nm == 1 && nd == 1,
      sprintf("Declarations 中 %d 处%s；md 全文 %d 处；docx %d 处", length(kg), if (ai) "（在 AI 声明一段）" else "", nm, nd))
})
# V77j：补充编号核对按 v18-pre6（取代 V76k；R/U77_v8e_e3b.R → output_safe/U77_v73h_check.md）：E3b、E8b、E9b，引用与预设一一对上；报告结论 PASS，且报告记的 5 个文件的 MD5 与当前相同
local({
  f <- file.path(OUT_DIR, "U77_v73h_check.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]; md_ok <- length(m) == 5 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V77j", "补充编号核对按 v18-pre6（取代 V76k；E3 换为 E3b、E8 换为 E8b、E9 换为 E9b；引用与预设一一对上；核对的是当前版本）", any(x == "结论：PASS") && md_ok,
      sprintf("%s；MD5 %s", if (length(x)) grep("^合计", x, value = TRUE)[1] else "缺少报告", if (md_ok) "与当前相同" else "与当前不同"))
})
# V77k：逐行核对 v18-pre5 → v18-pre6（R/U77_v8h_check.R）：正文的每一行变动都归到 R37_edits；补充材料没有变动；在线档案的每一行变动都归到 S-44、S-38 (e) 或 A14（报告结论 PASS，核对的是当前版本）
local({
  f <- file.path(OUT_DIR, "U77_v8h_check.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]; md_ok <- length(m) == 7 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V77k", "逐行核对 v18-pre5 → v18-pre6：正文的变动都归到 R37_edits；补充材料没有变动；在线档案的变动都归到 S-44、S-38 (e) 或 A14（U77_v8h_check 结论 PASS，核对的是当前版本）",
      any(x == "结论：PASS") && md_ok, sprintf("%s；MD5 %s", if (length(x)) paste(sub(" —— .*$", "", x[grepl("^\\[(PASS|FAIL)\\] [1-4] ", x)]), collapse = "；") else "缺少报告", if (md_ok) "与当前相同" else "**与当前不同**"))
})
# V78a–V78m（v18 试组装补充 14「r37a」，2026-11-24；只追加，上面各项不改）：正文换为 r37a（补充 13 两项跳过的改正：引言 "under the rules used"、标题页讨论 959），在线档案 A14 换为 11-24 合并稿（P09 定论）；补充材料不变；图不重画
#   本轮被取代的原有项（原样保留，加进允许不通过的名单）：V77b → V78b（V77b 核对的是 r37 的数，r37 的标题页讨论 958 与算法的 959 不同；V78b 是同一核对按 r37a 与 v18-pre7 做）；
#     V77j → V78l（V8e 按 v18-pre7 重跑后，V77j 记的 V8e 报告 MD5 不再是当前的；V78l 是同一核对按 v18-pre7 做）
#   此后 99_verify 中只允许 V28d、V70i、V72h、V72g、V8e、V73h、V73y、V74b、V75j、V76k、V77b、V77j 不通过（V28d → V42，V70i → V70n，V72h → V72p，V72g → V72q，V8e → V73h → V74b → V75j → V76k → V77j → V78l，V73y → V75d，V77b → V78b）
# V78a：本轮输入（manuscript/v18_input/ 中加 _r7 的文件）的 MD5 与补充 14 及 v18试组装_MD5.txt 所列相同
local({
  P <- file.path("manuscript", "v18_input")
  EXP <- c("main_text_r37a_r7.md" = "5b9102e6489f2f41933c1625d2f898be", "正文_r37a_作者版式_20261124_r7.docx" = "9a8471fa27a9e44d9a9cd662854a4b9a", "R37a_edits_r7.json" = "343b0ceb7950266a3955b10a85301bf9",
           "A14_AI使用记录_合并稿_r7.md" = "307d88d852f0ac9282228f8cb1224074", "给ClaudeCode的指令_v18试组装_补充14_r37a_20261124_r7.md" = "2eaeb17a9b4b8b482776394f823b4c18", "v18试组装_MD5_r7.txt" = "7fbd0ee0bbcbca443878c740f813fca2")
  got <- vapply(names(EXP), function(f) if (file.exists(file.path(P, f))) unname(tools::md5sum(file.path(P, f))) else NA_character_, "")
  ml <- if (file.exists(file.path(P, "v18试组装_MD5_r7.txt"))) readLines(file.path(P, "v18试组装_MD5_r7.txt"), encoding = "UTF-8", warn = FALSE) else character()
  inl <- any(startsWith(ml, EXP[[5]]))   # 补充 14 的输入表：4 个输入的 MD5 写在指令中，指令本身的 MD5 见 v18试组装_MD5.txt
  chk("V78a", "v18 试组装补充 14：本轮输入（r37a、作者版式 docx、R37a_edits、A14 合并稿 11-24 一版、本指令、MD5 清单）的 MD5 与补充 14 所列相同，本指令的 MD5 在 MD5 清单中", identical(unname(got), unname(EXP)) && inl,
      paste(c(sprintf("%s %s", names(EXP), ifelse(!is.na(got) & got == EXP, "相同", "**不同**")), sprintf("本指令在 MD5 清单中：%s", if (inl) "是" else "**否**")), collapse = "；"))
})
# V78b：正文 v18-pre7（取代 V77b，改认 r37a 的数）：md 与 docx 与 r37a 逐字节相同；docx 与 md 逐段相同（U78_docx_compare 结论 PASS，核对的是当前版本）；
#   字数：标题页字数一行的五个数与按标题页算法（V73k）算得的相同，且摘要 396、讨论 959、正文主体 3,897、连小标题 3,932（补充 14 所给）；首次引用 1–38；四句各恰好一次；占位恰好 6 处；不出现的字符串（另加 r37a）0 处；r36 的 3 处仍各一次
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }; nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  same <- function(a, b) file.exists(a) && file.exists(b) && identical(readBin(a, "raw", file.size(a)), readBin(b, "raw", file.size(b)))
  FM <- file.path("manuscript", "manuscript_v18pre7.md"); FD <- file.path("manuscript", "manuscript_v18pre7.docx")
  s1 <- same(FM, file.path("manuscript", "v18_input", "main_text_r37a_r7.md")) && same(FD, file.path("manuscript", "v18_input", "正文_r37a_作者版式_20261124_r7.docx"))
  f <- file.path(OUT_DIR, "U78_docx_compare.md"); x <- if (file.exists(f)) rd(f) else character(); m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]
  s2 <- any(x == "结论：PASS") && length(m) == 3 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE)) && any(vapply(m, function(z) z[3] == FM, TRUE))
  Y <- rd(FM); T <- paste(Y, collapse = "\n"); ETH <- "[Insert local Institutional Review Board determination, reference number, and consent status.]"
  ws_k <- function(s) { s <- gsub(ETH, " ", s, fixed = TRUE); s <- gsub("[[:space:]]*<sup>([^<]*)</sup>", "\\1", s); tk <- unlist(strsplit(s, "[[:space:]]+")); sum(nzchar(tk)) }
  para <- function(h) { a <- one(Y == h); b <- a + which(grepl("^## ", Y[(a + 1):length(Y)]))[1] - 1; z <- Y[(a + 1):b]; z[nzchar(z) & !grepl("^#+ |^---$", z)] }
  a1 <- one(Y == "## Introduction"); b1 <- one(Y == "## Declarations"); bd <- Y[a1:(b1 - 1)]; hd <- bd[grepl("^#+ ", bd)]; bd <- bd[nzchar(bd) & !grepl("^#+ |^---$", bd)]
  ab <- Y[one(grepl("^\\*\\*Background\\.\\*\\*", Y)):one(grepl("^\\*\\*Conclusions\\.\\*\\*", Y))]; ab <- ab[nzchar(ab)]
  W <- c(ws_k(ab), ws_k(para("## Introduction")), ws_k(para("## Discussion")), ws_k(bd)); WH <- W[4] + ws_k(sub("^#+ ", "", hd)); WL <- Y[startsWith(Y, "**Word counts:**")]
  num <- function(re) { if (length(WL) != 1) return(NA_real_); z <- regmatches(WL, regexec(re, WL, perl = TRUE))[[1]]; if (length(z) == 2) as.numeric(gsub(",", "", z[2])) else NA_real_ }
  T5 <- c(num("Abstract ([0-9][0-9,]*)"), num("Introduction ([0-9][0-9,]*)"), num("Discussion ([0-9][0-9,]*)"), num("references ([0-9][0-9,]*)"), num("\\(([0-9][0-9,]*) including section headings"))
  s3 <- !anyNA(T5) && all(T5 == c(W, WH)) && length(hd) == 13 && WH <= 3970 && all(W[1:3] <= c(400, 400, 1000)) && W[1] == 396 && W[3] == 959 && W[4] == 3897 && WH == 3932
  body <- Y[one(Y == "## Abstract"):(one(Y == "## Declarations") - 1)]; sp <- gsub("</?sup>", "", unlist(regmatches(body, gregexpr("<sup>[^<]+</sup>", body))))
  ex <- unlist(lapply(sp, function(t) unlist(lapply(strsplit(t, ",")[[1]], function(u) { r <- suppressWarnings(as.integer(strsplit(gsub("^[[:space:]]+|[[:space:]]+$", "", u), "[-–]")[[1]])); if (length(r) == 2) r[1]:r[2] else r }))))
  u72 <- rd("R/U72_text.R"); k <- which(startsWith(u72, "FOUR <- c(")); FOUR <- eval(parse(text = paste(u72[k + 0:4], collapse = "\n"), encoding = "UTF-8")); n4 <- vapply(FOUR, function(s) nocc(T, s), 0)
  PH6 <- c("[Update word count after inserting institutional ethics statement]", ETH, "[Insert acknowledgments if applicable, or delete this line before submission.]", "[confirm public status at submission]",
           "[insert \", as well as six study cases\" if manual check is completed]", "[Confirm after coauthor review and final approval: The authors critically reviewed and revised the manuscript and approved the submitted version.]")
  n6 <- vapply(PH6, function(s) nocc(T, s), 0); allph <- unlist(regmatches(T, gregexpr("\\[(?:Insert|insert|Update|update|Confirm|confirm|Add|add|TBD|To be)[^]]*\\]", T, perl = TRUE)))
  s4 <- !anyNA(ex) && identical(unique(ex), 1:38) && all(n4 == 1) && all(n6 == 1) && length(allph) == 6
  BADS <- c("screened patients", "missing readings", "point-thinning", "unblinding", "No prior study", "increases the odds", "uncovered monitoring time", "under the chosen rules", "public registration", "Sign-in required when checked on", "r32",
            "draft v", "r33", "r34", "r35", "r36", "r37", "r37a", "for reviewers")
  td <- tempfile("v78b_"); dir.create(td); utils::unzip(FD, files = "word/document.xml", exdir = td); X <- rawToChar(readBin(file.path(td, "word", "document.xml"), "raw", file.size(file.path(td, "word", "document.xml")))); Encoding(X) <- "UTF-8"
  TX0 <- paste(gsub("<[^>]+>", "", regmatches(X, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", X, perl = TRUE))[[1]]), collapse = ""); TX <- gsub("&amp;", "&", TX0, fixed = TRUE)
  nb <- sum(vapply(BADS, function(s) nocc(T, s) + nocc(TX0, s), 0)); s5 <- nb == 0
  N1 <- "Sources combined first vs other order: difference in flagged proportion, all / arterial line"; O1 <- "Other order vs sources combined first"
  N2a <- "apply the baseline exclusion of the 2020 public version of BP-03"; N2b <- "(MOVER only) and its artifact rule to the specification side (Supplement S11.4)."; N3 <- "Abbreviation: MOVER, Medical Informatics Operating Room Vitals and Events Repository."
  cnt <- function(t) c(nocc(t, N1), nocc(t, O1), nocc(t, N2a), nocc(t, N2b), nocc(t, N3)); cm <- cnt(T); cd <- cnt(TX); s6 <- all(cm == c(1, 0, 1, 1, 1)) && all(cd == c(1, 0, 1, 1, 1))
  f5 <- function(v) paste(format(v, big.mark = ",", trim = TRUE), collapse = " / ")
  chk("V78b", "正文 v18-pre7（取代 V77b）：md 与 docx 与 r37a 逐字节相同；docx 与 md 逐段相同；字数一行（与标题页算法算得的相同；摘要 396、讨论 959、正文 3,897、连小标题 3,932）；首次引用 1–38；四句；占位 6 处；不出现的字符串；r36 的 3 处", s1 && s2 && s3 && s4 && s5 && s6,
      sprintf("逐字节 %s；docx 对照 %s；字数一行 %s（算得 %s）%s；引用、四句、占位 %s；不出现的字符串 %d 处；r36 的 3 处 md %s、docx %s", if (s1) "相同" else "**不同**", if (s2) "PASS" else "**否**", f5(T5), f5(c(W, WH)),
              if (!anyNA(T5) && !all(T5 == c(W, WH))) sprintf("（**不同的：%s**）", paste(c("摘要", "引言", "讨论", "正文主体", "连小标题")[T5 != c(W, WH)], collapse = "、")) else "", if (s4) "是" else "**否**", nb,
              paste(cm, collapse = "/"), paste(cd, collapse = "/")))
})
# V78c：正文 v18-pre7 与 v18-pre6 的差别恰好是 R37a_edits_r7.json 的 2 项（独立重做：每项的 old 在 v18-pre6 中恰好一次，依次套上，结果与 v18-pre7 逐行相同；U78_text 的结论相同）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  M6 <- rd(file.path("manuscript", "manuscript_v18pre6.md")); M7 <- rd(file.path("manuscript", "manuscript_v18pre7.md")); ED <- jsonlite::fromJSON(file.path("manuscript", "v18_input", "R37a_edits_r7.json"), simplifyVector = FALSE)
  Z <- M6; okz <- length(ED) == 2; n1 <- 0L
  for (e in ED) { k <- which(vapply(Z, function(l) nocc(l, e$old) == 1, TRUE)); if (length(k) == 1 && nocc(paste(Z, collapse = "\n"), e$old) == 1 && !identical(e$old, e$new)) { Z[k] <- sub(e$old, e$new, Z[k], fixed = TRUE); n1 <- n1 + 1L } else okz <- FALSE }
  f <- file.path(OUT_DIR, "U78_text.md"); x <- if (file.exists(f)) rd(f) else character(); cx <- any(startsWith(x, "结论：r37a 与 r37 只差这 2 项"))
  ok <- okz && identical(Z, M7) && cx
  chk("V78c", "正文 v18-pre7 与 v18-pre6 的差别恰好是 R37a_edits 的 2 项（独立重做，结果与 v18-pre7 逐行相同）", ok,
      sprintf("2 项中可唯一定位并套上的 %d 项；套上后与 v18-pre7 逐行相同：%s；变了的行 %d 行；U78_text 结论：%s", n1, if (identical(Z, M7)) "是" else "**否**", sum(M6 != M7), if (cx) "相同" else "**不同或缺**"))
})
# V78d：标题页字数一行的讨论写 959，与约定的标题页算法（V73k：按空格分词，<sup> 的内容并入前一个词，"H + U" 的 "+" 也算一个词）算得的讨论字数相同（补充 13 跳过的第 1 项）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); one <- function(p) { i <- which(p); stopifnot(length(i) == 1); i }
  Y <- rd(file.path("manuscript", "manuscript_v18pre7.md")); WL <- Y[startsWith(Y, "**Word counts:**")]
  ws_k <- function(s) { s <- gsub("[[:space:]]*<sup>([^<]*)</sup>", "\\1", s); tk <- unlist(strsplit(s, "[[:space:]]+")); sum(nzchar(tk)) }
  a <- one(Y == "## Discussion"); b <- a + which(grepl("^## ", Y[(a + 1):length(Y)]))[1] - 1; z <- Y[(a + 1):b]; z <- z[nzchar(z) & !grepl("^#+ |^---$", z)]; wd <- ws_k(z)
  td <- if (length(WL) == 1) { m <- regmatches(WL, regexec("Discussion ([0-9][0-9,]*)", WL))[[1]]; if (length(m) == 2) as.numeric(gsub(",", "", m[2])) else NA_real_ } else NA_real_
  chk("V78d", "标题页字数一行的讨论为 959，与标题页算法（V73k）算得的讨论字数相同", isTRUE(td == 959) && isTRUE(wd == 959), sprintf("标题页 %s；算得 %d", format(td), wd))
})
# V78e：V8g 第 4 组通过（R18 补充 03 第 1 条：「time without a valid reading」在 Abstract 与 Introduction 中第一次出现时带 "under the (specified) processing rules" 或 "under the rules used"）；
#   U25g_consistency.md 中第 4 组各行都是 PASS（含 Introduction 一行），且报告核对的是 v18-pre7 的三个 md 的当前版本
local({
  f <- file.path(OUT_DIR, "U25g_consistency.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  g4 <- x[startsWith(x, "| 4 | ")]; res <- vapply(strsplit(g4, " | ", fixed = TRUE), function(v) if (length(v) >= 4) v[3] else "", ""); intro <- grepl("在Introduction中第一次出现时", g4, fixed = TRUE)
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]
  cur <- length(m) == 3 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE)) && setequal(vapply(m, `[`, "", 3), file.path("manuscript", c("manuscript_v18pre7.md", "supplement_v18pre7.md", "online_archive_v18pre7.md")))
  ok <- length(g4) >= 2 && all(res == "PASS") && sum(intro) == 1 && res[intro] == "PASS" && cur
  chk("V78e", "V8g 第 4 组通过（引言中「time without a valid reading」第一次出现时写 \"under the rules used\"，补充 13 跳过的第 2 项）；核对的是 v18-pre7 的当前版本", ok,
      sprintf("第 4 组 %d 行：%s；Introduction 一行 %s；MD5 %s", length(g4), paste(res, collapse = "/"), if (sum(intro) == 1) res[intro] else "**缺**", if (cur) "与 v18-pre7 当前相同" else "**不是 v18-pre7 的当前版本**"))
})
# V78f：在线档案 v18-pre7 的 A14 与合并稿 _r7（11-24）只差开头的 Working copy 一段与 --- 之后的组装备注（标题降一级不计）；全文没有以 "[v18：" 开头的行；A14 中没有 "[P09:"（P09 已定论）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); nh <- function(x) sub("^#+ ", "", x); nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  A <- rd(file.path("manuscript", "online_archive_v18pre7.md")); k <- which(A == "## A14. Record of AI tool use"); M <- rd(file.path("manuscript", "v18_input", "A14_AI使用记录_合并稿_r7.md")); kd <- which(M == "---")
  ok <- length(k) == 1 && length(kd) == 1 && any(M[(kd + 1):length(M)] == "**组装备注｜不进入投稿稿件**") && { EN <- M[seq_len(kd - 1)]; while (!nzchar(EN[length(EN)])) EN <- EN[-length(EN)]
    kw <- which(startsWith(EN, "**Working copy for author review")); length(kw) == 1 && identical(nh(A[k:length(A)]), nh(EN[-(kw:(kw + 1))])) }
  nall <- sum(startsWith(A, "[v18：")); n09 <- if (length(k) == 1) nocc(A[k:length(A)], "[P09:") else NA
  chk("V78f", "在线档案 v18-pre7 的 A14 与合并稿 _r7（11-24 的一版）只差开头的 Working copy 一段与 --- 之后的组装备注（标题降一级不计）；全文没有以 \"[v18：\" 开头的行；A14 中没有 \"[P09:\"",
      isTRUE(ok) && nall == 0 && isTRUE(n09 == 0), sprintf("A14：%s；以 [v18： 开头的行 %d 行；A14 中 [P09: %s 处", if (isTRUE(ok)) "只差这两处" else "**有别的差别**", nall, n09))
})
# V78g：MD5 链：补充材料 v18-pre7 = v18-pre6 = 613c8d58…；在线档案的底子 v18-pre6 为 86f6ab20…，v18-pre7 在 A14 之前与 v18-pre6 逐行相同（只在 A14 内不同）；U78_archive 结论 PASS
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else NA_character_
  got <- c(md5(file.path("manuscript", "supplement_v18pre7.md")), md5(file.path("manuscript", "supplement_v18pre6.md")), md5(file.path("manuscript", "online_archive_v18pre6.md")))
  want <- c("613c8d58cc2ab04afd18698da5f63e18", "613c8d58cc2ab04afd18698da5f63e18", "86f6ab201e90e1c35e11b1b5551584c5")
  A6 <- rd(file.path("manuscript", "online_archive_v18pre6.md")); A7 <- rd(file.path("manuscript", "online_archive_v18pre7.md")); k6 <- which(A6 == "## A14. Record of AI tool use"); k7 <- which(A7 == "## A14. Record of AI tool use")
  pre <- length(k6) == 1 && length(k7) == 1 && identical(A6[seq_len(k6 - 1)], A7[seq_len(k7 - 1)])
  f <- file.path(OUT_DIR, "U78_archive.md"); x <- if (file.exists(f)) rd(f) else character()
  chk("V78g", "MD5 链：补充材料 v18-pre7 与 v18-pre6 相同（613c8d58…）；在线档案底子 v18-pre6 为 86f6ab20…，v18-pre7 在 A14 之前与它逐行相同；R/U78_archive.R 结论 PASS", identical(got, want) && pre && any(x == "结论：PASS"),
      sprintf("3 个值：%s；A14 之前 %s；档案报告：%s", paste(ifelse(!is.na(got) & got == want, "相同", "**不同**"), collapse = "/"), if (pre) "逐行相同" else "**不同**", if (any(x == "结论：PASS")) "PASS" else "**否**"))
})
# V78h：四张图：投稿文件夹 05_tables_figures/v18试组装_pre7/ 中的 PDF 与 TIFF（8 个文件）与 manuscript/figures_v18r5/ 的 MD5 相同（本轮不重画）
local({
  md5 <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else NA_character_; D <- file.path("manuscript", "submission", "05_tables_figures", "v18试组装_pre7"); R5 <- file.path("manuscript", "figures_v18r5")
  FF <- as.vector(outer(c("Figure1", "Figure2", "Figure3", "FigureS11_1a"), c(".pdf", ".tif"), paste0)); sm <- vapply(FF, function(f) isTRUE(md5(file.path(D, f)) == md5(file.path(R5, f))), TRUE)
  chk("V78h", "四张图（05_tables_figures/v18试组装_pre7/ 的 8 个 PDF 与 TIFF）与 manuscript/figures_v18r5/ 的 MD5 相同（本轮不重画）", all(sm), sprintf("%d 个文件中相同的 %d 个%s", length(FF), sum(sm), if (all(sm)) "" else paste0("；**不同：", paste(FF[!sm], collapse = "、"), "**")))
})
# V78i：子集与合计相减（R/U78_subset.R）：两份 v18-pre7 的 md 中没有差在 1–10 的地方；S-42 的 (a)、(i)、(k) 三处写作 masked；记录核对的是当前版本
local({
  f <- file.path("manuscript", "_v18_build", "r7", "U78_subset.rds"); z <- if (file.exists(f)) readRDS(f) else NULL
  cur <- c(unname(tools::md5sum(file.path("manuscript", "supplement_v18pre7.md"))), unname(tools::md5sum(file.path("manuscript", "online_archive_v18pre7.md"))))
  ok <- !is.null(z) && identical(unname(z$md5), cur) && NROW(z$H) == 0 && (z$nrow + z$ntxt) > 0 && isTRUE(z$ok_aik)
  chk("V78i", "子集与合计相减（补充 14 第 6 步）：补充材料与在线档案 v18-pre7 中没有差在 1–10 的地方；S-42 的 (a)、(i)、(k) 三处写作 masked（核对的是当前版本）", ok,
      if (is.null(z)) "缺少记录" else sprintf("查了表中 %d 处、行文 %d 处；差在 1–10 的 %d 处；S-42 (a)(i)(k) %s；MD5 %s", z$nrow, z$ntxt, NROW(z$H), if (isTRUE(z$ok_aik)) "都写作 masked" else "**否**", if (identical(unname(z$md5), cur)) "与当前相同" else "**与当前不同**"))
})
# V78j：标识符补扫（补充 14 第 7 步：补充 13 那次补扫之后写的全部文件，含本轮输出）0 命中
local({
  f <- file.path(OUT_DIR, "U78_id_rescan.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  chk("V78j", "标识符补扫（补充 14：补充 13 那次补扫之后写的全部文件，含本轮输出）0 命中", any(x == "结论：所有对象都没有命中。"), if (any(x == "结论：所有对象都没有命中。")) "0 命中" else "**缺少报告或有命中**")
})
# V78k：正文 v18-pre7 的 AI 声明（Declarations 中的一段）中有 "Gemini (Google)" 1 处（全文也只有这 1 处；投稿版 docx 中也是 1 处）
local({
  rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); nocc <- function(s, a) sum(lengths(regmatches(s, gregexpr(a, s, fixed = TRUE))))
  Y <- rd(file.path("manuscript", "manuscript_v18pre7.md")); kd <- which(Y == "## Declarations"); kr <- which(Y == "## References")
  dec <- if (length(kd) == 1 && length(kr) == 1) Y[(kd + 1):(kr - 1)] else character(); kg <- which(grepl("Gemini (Google)", dec, fixed = TRUE))
  ai <- length(kg) == 1 && grepl("generative|artificial intelligence|AI", dec[kg], ignore.case = FALSE)
  FD <- file.path("manuscript", "manuscript_v18pre7.docx"); td <- tempfile("v78k_"); dir.create(td); utils::unzip(FD, files = "word/document.xml", exdir = td)
  X <- rawToChar(readBin(file.path(td, "word", "document.xml"), "raw", file.size(file.path(td, "word", "document.xml")))); Encoding(X) <- "UTF-8"
  TX <- paste(gsub("<[^>]+>", "", regmatches(X, gregexpr("<w:t(?: [^>]*)?>[^<]*</w:t>", X, perl = TRUE))[[1]]), collapse = "")
  nm <- nocc(paste(Y, collapse = "\n"), "Gemini (Google)"); nd <- nocc(TX, "Gemini (Google)")
  chk("V78k", "正文 v18-pre7 的 AI 声明中有 \"Gemini (Google)\" 1 处（全文与投稿版 docx 中也都是 1 处）", ai && nm == 1 && nd == 1,
      sprintf("Declarations 中 %d 处%s；md 全文 %d 处；docx %d 处", length(kg), if (ai) "（在 AI 声明一段）" else "", nm, nd))
})
# V78l：补充编号核对按 v18-pre7（取代 V77j；R/U78_v8e_e3b.R → output_safe/U78_v73h_check.md）：E3b、E8b、E9b，引用与预设一一对上；报告结论 PASS，且报告记的 5 个文件的 MD5 与当前相同
local({
  f <- file.path(OUT_DIR, "U78_v73h_check.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]; md_ok <- length(m) == 5 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V78l", "补充编号核对按 v18-pre7（取代 V77j；E3 换为 E3b、E8 换为 E8b、E9 换为 E9b；引用与预设一一对上；核对的是当前版本）", any(x == "结论：PASS") && md_ok,
      sprintf("%s；MD5 %s", if (length(x)) grep("^合计", x, value = TRUE)[1] else "缺少报告", if (md_ok) "与当前相同" else "与当前不同"))
})
# V78m：逐行核对 v18-pre6 → v18-pre7（R/U78_v8h_check.R）：正文的每一行变动都归到 R37a_edits；补充材料没有变动；在线档案只在 A14 内变动，且都归到两份合并稿（报告结论 PASS，核对的是当前版本）
local({
  f <- file.path(OUT_DIR, "U78_v8h_check.md"); x <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]; md_ok <- length(m) == 7 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  chk("V78m", "逐行核对 v18-pre6 → v18-pre7：正文的变动都归到 R37a_edits；补充材料没有变动；在线档案只在 A14 内变动（U78_v8h_check 结论 PASS，核对的是当前版本）",
      any(x == "结论：PASS") && md_ok, sprintf("%s；MD5 %s", if (length(x)) paste(sub(" —— .*$", "", x[grepl("^\\[(PASS|FAIL)\\] [1-4] ", x)]), collapse = "；") else "缺少报告", if (md_ok) "与当前相同" else "**与当前不同**"))
})

# V80a–V80k（v18 试组装补充 16「图 1–3 重画」，2026-11-29；只追加，上面各项不改；V79 留给补充 15）：图 1A、图 2、图 3 照新版式用 R 重画（R/U77_figure1.R、U77_figure2.R、U77_figure3.R），画的数不变 → manuscript/figures_v19/；
#   核对由 R/U77_figures_check.R 写进 output_safe/U77_figures_check.md（a–k 各一行）。下面各项要求该行为 PASS，且报告末尾记的 6 个图文件的 MD5 与当前相同；V80a、V80i 另直接重算
#   补充 16 只跑 V80 各项，不跑全套（全套在定稿组装时跑）。本轮没有新的「被取代的原有项」
local({
  f <- file.path(OUT_DIR, "U77_figures_check.md"); X <- if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  m <- regmatches(X, regexec("^MD5 ([0-9a-f]{32}) (.+)$", X)); m <- m[lengths(m) == 3]; CUR <- length(m) == 6 && all(vapply(m, function(z) file.exists(z[3]) && unname(tools::md5sum(z[3])) == z[2], TRUE))
  LN <- function(k) { l <- X[startsWith(X, sprintf("[PASS] %s ", k)) | startsWith(X, sprintf("[FAIL] %s ", k))]; if (length(l) == 1) l else NA_character_ }
  P <- function(k) isTRUE(startsWith(LN(k), "[PASS]")); D <- function(k) { l <- LN(k); if (is.na(l)) "缺少这一行" else sub("^.*?—— ", "", l) }
  md5 <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else NA_character_
  INP <- c(file.path("manuscript", "v18_input", "给ClaudeCode的指令_v18试组装_补充16_图1至图3重画_20261129_f16.md"), file.path("manuscript", "v18_input", "main_text_r37c_f16.md"), file.path("manuscript", "submission", "12_tasks_for_tools", "补充16_参考图", "MD5.txt"))
  okA <- identical(unname(vapply(INP, md5, "")), c("4f3b3cbf128e8722112240a47619db76", "7222f0f6e92039548fe50d3dd89bbd08", "3368423d6e95644628568432a79a10e2"))
  chk("V80a", "补充 16 的输入：本指令与 r37c 的 _f16 副本、参考图文件夹的 MD5.txt 的 MD5 与 v18试组装_MD5.txt 所列相同；参考图 14 个文件照该 MD5.txt 相同（U77_figures_check a）", okA && P("a"), sprintf("重算 %s；%s", if (okA) "相同" else "**不同**", D("a")))
  chk("V80b", "图 3：新旧数据表的数值部分全精度逐格相同（23 组的人数、14 个画出组的点估计与区间、6 个失败次数）；图中的人数、注中的人数与失败次数由这张表生成（U77_figures_check b，核对的是当前的图）", P("b") && CUR, sprintf("%s；图文件 MD5 %s", D("b"), if (CUR) "与当前相同" else "**与当前不同**"))
  chk("V80c", "图 3 对 S12.1（supplement_v18pre7.md，照补充 10 (b)）：23 行加 6 个失败次数；百分比按 1 位小数（U77_figures_check c）", P("c") && CUR, D("c"))
  chk("V80d", "图 3 的文字：\"Failed resamples:\" 6 处、\"Not plotted:\" 6 处；没有 events、(not estimated)、(not reported)、Below the reporting rule；组名只有三种（U77_figures_check d）", P("d") && CUR, D("d"))
  chk("V80e", "图 2：新旧数据表全精度逐格相同；21 个百分比与 7 个人数的显示文字与 figures_v18r5/Figure2 相同；对表 2、S11.6 与 S11.9d 的 All 行再核一次（U77_figures_check e）", P("e") && CUR, D("e"))
  chk("V80f", "图 1：B 部分的代码与 U76 相同（只差画 A 部分的一句）；B 部分的区域与 figures_v18r5/Figure1 同分辨率栅格化，最大差 ≤ 0.1；A 部分的日期与 U76 的日期表相同；文字只差一个连字符（U77_figures_check f）", P("f") && CUR, D("f"))
  chk("V80g", "版式：尺寸（宽 7.0；高 图 3 ≤7.5、图 1 与图 2 ≤9）、字体嵌入（Arial）、TIFF 500 dpi 与 LZW；颜色与对比度逐色列出；最小字号 audit_pdf_text.py 三张都 PASS（U77_figures_check g）", P("g") && CUR, substr(D("g"), 1, 600))
  chk("V80h", "黑白：TIFF 转灰度后图 3 三种点、图 2 三段的灰度值已列出；图 3 三类靠形状可分，图 2 的不确定段有斜线（U77_figures_check h）", P("h") && CUR, D("h"))
  F5 <- c(Figure1.pdf = "dfbf41929a75a8d07791704fda29d7c8", Figure1.tif = "31d69ec6c3f02cefe95b667375540a89", Figure2.pdf = "521bf6d76aaa2cc4da4532d9bfec0b20", Figure2.tif = "a8a91125a7713458546f96b45af42f86",
          Figure3.pdf = "4c2ba5a4f48c452b4a20b4a1aa483de1", Figure3.tif = "9e06ed64e334985eb6677edcc1ff0ffa", FigureS11_1a.pdf = "60184bbc420c1261060b5ea56b71acd7", FigureS11_1a.png = "cce8e61df560729ca65524e84dbcdc4c", FigureS11_1a.tif = "ff736bdfaae3f4af4874d9282f3c7f7d")
  okI <- all(vapply(names(F5), function(x) isTRUE(md5(file.path("manuscript", "figures_v18r5", x)) == F5[[x]]), TRUE)) && isTRUE(md5(file.path("manuscript", "figures_v19", "FigureS11_1a.pdf")) == F5[["FigureS11_1a.pdf"]]) &&
    isTRUE(md5(file.path("manuscript", "figures_v19", "FigureS11_1a.tif")) == F5[["FigureS11_1a.tif"]])
  chk("V80i", "不该动的没动：figures_v18r5/ 各文件的 MD5 不变；R/U74_*、R/U75_*、R/U76_* 在 git 中没有改动；图 S11.1a 由 figures_v18r5 原样复制到 figures_v19（U77_figures_check i，并直接重算 MD5）", okI && P("i"), sprintf("重算 %s；%s", if (okI) "相同" else "**不同**", D("i")))
  chk("V80j", "R 启动规则（照 V76g）：rgate_r5.sh 没有改；试启动 .libPaths()[1] 指向项目 renv/library、renv 1.3.1；本轮日志没有 bootstrap 或 cloud.r-project.org 的提示；三个作图脚本的日志各记一次 sessionInfo()（U77_figures_check j）", P("j"), D("j"))
  chk("V80k", "目看：PDF 的词框两两不重叠、不出页面，图 3 的点与区间在 0–60 之内（自动）；150 dpi 预览的人工目看见补充 16 报告（U77_figures_check k）", P("k") && CUR, D("k"))
})


# V81a–V81t（补充 18「定稿组装（正式版）」，2026-12-09；只追加，上面各项不改。V80 已由补充 16 用去，本轮从 V81 起）：正文 r38b（改动链 R37b–R38b），补充材料 S-45、S-46、S-49、S-48，在线档案 S-49、A14（12-09 合并稿）、S48-A1；
#   图仍用 figures_v19（补充 16）；投稿文件夹 40_投稿文件_final_20261211；标识符扫描 650 个文件。核对多由 R/F18_*.R 写进 output_safe/F18_*.md，下面各项要求其结论 PASS，且报告记的文件 MD5 与当前相同；输入 MD5 等另直接重算
#   指令第 7 条第 2 种改认：V8c、V69e（deviations.md 的 MD5）由 V81p 取代（F19 在 deviations.md 末尾追加了 1 行，新预期 = f19-real-r1 时该文件的 MD5）
#   本轮没有对旧核对做第 1 种改认（见补充 18 报告）；因此 V8c 等按 v18-final 重跑而不通过的旧项，不加进允许名单，照「跳过」处理，不打 tag
local({
  md5 <- function(f) vapply(f, function(x) if (file.exists(x)) unname(tools::md5sum(x)) else NA_character_, "", USE.NAMES = FALSE); rd <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  cur <- function(x, n = NULL) { m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}) (.+)$", x)); m <- m[lengths(m) == 3]; (is.null(n) || length(m) == n) && length(m) > 0 && all(vapply(m, function(z) isTRUE(md5(z[3]) == z[2]), TRUE)) }
  pass <- function(x) any(x == "结论：PASS")
  B <- file.path("manuscript", "_v18_build", "final"); I <- file.path("manuscript", "v18_input"); SB <- file.path("manuscript", "submission")
  IN <- if (file.exists(file.path(B, "F18_inputs.tsv"))) read.delim(file.path(B, "F18_inputs.tsv"), header = FALSE, sep = "\t", quote = "", col.names = c("f", "m"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(f = character(), m = character())
  cp <- vapply(IN$f, function(f) { b <- basename(f); e <- sub("^.*[.]", "", b); file.path(I, sprintf("%s_final.%s", sub("[.][^.]*$", "", b), e)) }, "")
  okA <- nrow(IN) == 22 && all(md5(cp) == IN$m) && isTRUE(md5(file.path(I, "给ClaudeCode的指令_补充18_定稿组装_正式版_20261209_final.md")) == "362ce3cabfe2f274372de302572df07a")
  chk("V81a", "补充 18：本轮 22 个输入（manuscript/v18_input/*_final.*）的 MD5 与指令第 2 节和 v18试组装_MD5.txt 所列相同", okA, sprintf("%d 个中相同的 %d 个", nrow(IN), sum(md5(cp) == IN$m)))
  same <- function(a, b) file.exists(a) && file.exists(b) && identical(readBin(a, "raw", file.size(a)), readBin(b, "raw", file.size(b)))
  FM <- file.path("manuscript", "manuscript_v18final.md"); x <- rd(file.path(OUT_DIR, "F18_docx_compare.md"))
  okB <- same(FM, file.path(I, "main_text_r38b_final.md")) && same(file.path("manuscript", "manuscript_v18final.docx"), file.path(I, "正文_r38b_作者版式_20261209_final.docx")) &&
    same(file.path("manuscript", "manuscript_v18final_lineno.docx"), file.path(I, "正文_r38b_作者版式_带行号_20261209_final.docx")) && pass(x) && cur(x, 3)
  chk("V81b", "正文 v18-final：md 与 r38b、两份 docx 与作者版式文件（含带行号版）逐字节相同；docx 与 md 逐段相同（F18_docx_compare 结论 PASS，3 张表，核对的是当前版本）", okB, sprintf("md %s；docx 对照 %s", md5(FM), if (pass(x)) "PASS" else "**不是 PASS**"))
  x <- rd(file.path(OUT_DIR, "F18_text.md")); tr <- if (file.exists(file.path(B, "F18_text_record.rds"))) readRDS(file.path(B, "F18_text_record.rds")) else list()
  chk("V81c", "改动链（指令第 3 条）：pre7 → R37b–R37f → r37f（738d8b4f）→ R38（35 项）与附件 17 项（check 都成立）→ r38（8251c372）→ R38a → r38a（e1daf0d0）→ R38b → r38b（0e1adc1f），每项 old 恰好一次（F18_text 结论 PASS）",
      pass(x) && isTRUE(tr$ok_chain) && isTRUE(tr$ok_chk), sprintf("r37f %s；check %s；r38 %s；r38a %s；r38b %s", isTRUE(tr$ok_r37f), isTRUE(tr$ok_chk), isTRUE(tr$ok_r38), isTRUE(tr$ok_r38a), isTRUE(tr$ok_r38bc)))
  ck <- if (file.exists(file.path(B, "F18_checks_record.rds"))) readRDS(file.path(B, "F18_checks_record.rds")) else list(RES = logical(), DET = list(), md5 = character())
  xc <- rd(file.path(OUT_DIR, "F18_checks.md")); okcur <- cur(xc, 7)
  C <- function(k) isTRUE(ck$RES[[k]]) && okcur; D <- function(k) if (is.null(ck$DET[[k]])) "缺少记录" else ck$DET[[k]]
  chk("V81d", "字数一行 397、361、995、3,972（V73k）；正文没有方括号占位、【W】【C】、six study cases；参考文献 40 条、首次引用 1–40、上标都在 1–40（F18_checks c03，核对的是当前版本）", C("c03"), D("c03"))
  chk("V81e", "补充材料各步 MD5：底子 613c8d58、S-45 后 825ef59c、S-46 后 dd507011、S-49 后 583c306b；与 pre7 只差指令第 4 条第 7 项所列（F18_checks c04；V8h 第 2 项）", C("c04"), D("c04"))
  chk("V81f", "在线档案：底子 c4fe5d1f、S-49 后 a406f6ce；只在 S49-A1、S49-A2、A14 内与 S48-A1 一处不同；A14 中没有 \"[P\"；全文没有汉字（F18_checks c05；V8h 第 3 项）", C("c05"), D("c05"))
  chk("V81g", "F19 的数：表 2 的 12 个 kappa 区间、6 个来源顺序差与区间，表 1 恶性肿瘤与非择期，Table S11.1a、S10.3 事后样条表与 f19-a-r1、f19-real-r1 的输出相同；表 2 聚合双向计数与 S11.1 冻结输出相同（F18_checks c06）", C("c06"), D("c06"))
  chk("V81h", "AI 声明：声明 v19 第 6 节与正文 Declarations 的 AI 声明逐字相同；投稿信 \"Second,\" 一段提到的工具都在声明中（F18_checks c07）", C("c07"), D("c07"))
  chk("V81i", "跨文件：字段 v11 的摘要与正文摘要相同（397 词）；投稿信正文中的数字都在正文中；正文、投稿信、字段三处题目相同（F18_checks c08）", C("c08"), D("c08"))
  chk("V81j", "伦理一句三处相同：正文方法第一句、投稿信 \"Third, \" 一段第一句、声明 v19 第 1 节（F18_checks c09）", C("c09"), D("c09"))
  chk("V81k", "Zenodo DOI 三处相同（https://doi.org/10.5281/zenodo.25007104）；投稿信没有方括号（F18_checks c10）", C("c10"), D("c10"))
  chk("V81l", "急性肾损伤：正文局限段一句在；补充材料 S8.7 新段的 17.0% 与 S8.7 表中 Creatinine within 30 days before surgery 一行相同（F18_checks c11）", C("c11"), D("c11"))
  chk("V81m", "缩写（check_acronyms.py 的三条规则自写）与数字追溯已跑，结果见 F18_checks c12、c13（多出的缩写与找不到的数列进待决定，不停）", C("c12") && C("c13"), paste(D("c12"), D("c13"), sep = "；"))
  chk("V81n", "表 1 注的两句在；补充材料与在线档案开头关于小于 11 的规则说明与 pre7 相同；表 1 新增的行中 MOVER 计数没有 1–10（F18_checks c14）", C("c14"), D("c14"))
  x1 <- rd(file.path(OUT_DIR, "F18_id_rescan.md")); x2 <- rd(file.path(OUT_DIR, "F18_id_rescan_2.md"))
  ok1 <- any(x1 == "结论：所有对象都没有命中。")
  m2 <- regmatches(x2, regexec("^\\| `([^`]+)` \\| ([0-9a-f]{32}) \\|", x2)); m2 <- m2[lengths(m2) == 3]; c2 <- length(m2) >= 2 && all(vapply(m2, function(z) isTRUE(md5(z[2]) == z[3]), TRUE))
  chk("V81o", "标识符扫描（第 9 条）：12-01 第二次备份之后的会话记录、manuscript/、submission/、R/ 与 protocol/ 中的文件与本轮输出 0 命中；记号写进之后对补充材料与在线档案（md、docx、PDF 与投稿文件夹中的副本）再扫一次 0 命中，扫的是当前版本",
      ok1 && any(grepl("^结论：[0-9]+ 个文件都没有命中。$", x2)) && c2, sprintf("第 1 次 %s；第 2 次 %s（%d 个文件，MD5 %s）", if (ok1) "0 命中" else "**缺少报告或有命中**", if (any(grepl("没有命中", x2))) "0 命中" else "**缺少报告或有命中**", length(m2), if (c2) "与当前相同" else "**与当前不同**"))
  git <- function(...) suppressWarnings(system2("git", c(...), stdout = TRUE)); dv <- git("show", "f19-real-r1:deviations.md"); tf <- tempfile(); writeLines(dv, tf, useBytes = TRUE)
  okQ <- system2("git", c("diff", "--quiet", "f19-real-r1", "--", "deviations.md")) == 0 && system2("git", c("diff", "--quiet", "HEAD", "--", "deviations.md")) == 0
  xh <- rd(file.path(OUT_DIR, "F18_v8h_check.md")); l4 <- xh[startsWith(xh, "[PASS] 4 ") | startsWith(xh, "[FAIL] 4 ")]
  chk("V81p", "deviations.md（取代 V8c、V69e 中 deviations.md 的 MD5，指令第 7 条第 2 种改认）：与 tag f19-real-r1、与 HEAD 中的相同；ms-draft-v18-pre7 → f19-real-r1 只在末尾新增关于 F19 的行，没有删改旧行（V8h 第 4 项）",
      okQ && length(l4) == 1 && startsWith(l4, "[PASS]"), sprintf("MD5 %s；%s", md5("deviations.md"), if (length(l4)) sub("^.*—— ", "", l4) else "缺少 V8h 第 4 项"))
  chk("V81q", "逐行核对 v18-pre7 → v18-final（R/F18_v8h_check.R，独立重做）：正文的变动都归到改动链；补充材料只差清单所列与导读页码；在线档案只在所列几处不同；deviations.md 只追加（结论 PASS，核对的是当前版本）", pass(xh) && cur(xh, 9),
      if (length(xh)) paste(sub(" —— .*$", "", xh[grepl("^\\[(PASS|FAIL)\\] [1-4] ", xh)]), collapse = "；") else "缺少报告")
  D40 <- file.path(SB, "40_投稿文件_final_20261211"); xm <- rd(file.path(D40, "MD5.txt")); mm <- regmatches(xm, regexec("^([0-9a-f]{32}) [* ](.+)$", xm)); mm <- mm[lengths(mm) == 3]
  okm <- length(mm) >= 17 && all(vapply(mm, function(z) isTRUE(md5(file.path(D40, z[3])) == z[2]), TRUE))
  F5 <- c("Figure_1.pdf" = "18578b77c9eef3c3864acbefbf4771ec", "Figure_1.tif" = "f4fc534acd31c08977e7837bf5491887", "Figure_2.pdf" = "262300395f3a2dbeb0d4e81fdb630c26", "Figure_2.tif" = "097184c9716818fa2ab0e105a56c0b74", "Figure_3.pdf" = "daf0b329282ceb07f07275cfc4e2e345", "Figure_3.tif" = "1bb4a35d7b9e7544c1b7070272bd6f20")
  okf <- all(vapply(names(F5), function(f) isTRUE(md5(file.path(D40, "Figures", f)) == F5[[f]]), TRUE))
  okd <- same(file.path(D40, "Manuscript.docx"), file.path(I, "正文_r38b_作者版式_20261209_final.docx")) && same(file.path(D40, "Manuscript_With_Line_Numbers.docx"), file.path(I, "正文_r38b_作者版式_带行号_20261209_final.docx")) &&
    same(file.path(D40, "Cover_Letter.docx"), file.path(I, "Cover_Letter_v17_20261211_final.docx")) && same(file.path(D40, "Supplemental_Digital_Content.pdf"), file.path(D40, "medRxiv", "Supplemental_Digital_Content.pdf")) &&
    same(file.path(D40, "Supplementary_File_2.pdf"), file.path(D40, "medRxiv", "Supplementary_File_2.pdf"))
  xr <- rd(file.path(OUT_DIR, "F18_medrxiv.md"))
  chk("V81r", "投稿文件夹 40_投稿文件_final_20261211：MD5.txt 所列各文件与当前相同；正文两份 Word 与投稿信与输入逐字节相同；图 1–3 的 PDF 与 TIFF 与补充 16 的 MD5 相同；medRxiv/ 中两份补充文件与投稿版相同，预印本版正文只差通讯作者一行（F18_medrxiv 结论 PASS）",
      okm && okf && okd && pass(xr), sprintf("MD5.txt %d 个，相同：%s；图 %s；Word 与投稿信 %s；预印本版 %s", length(mm), okm, okf, okd, if (pass(xr)) "PASS" else "**不是 PASS**"))
  xk <- rd(file.path(OUT_DIR, "F18_checklist_review.md"))
  chk("V81s", "STROBE 与 RECORD 清单：r38b 与 pre7 各节节名、次序、段数相同，段落对应不变，位置栏引用都在，表 1、表 2 编号不变；三个文件由 pre7 逐字节复制（F18_checklist_review 结论 PASS）", pass(xk) &&
      isTRUE(md5(file.path("manuscript", "checklists", "STROBE_cohort_v18final_completed.docx")) == md5(file.path("manuscript", "checklists", "STROBE_cohort_v18pre7_completed.docx"))) &&
      isTRUE(md5(file.path("manuscript", "checklists", "RECORD_v18final_completed.docx")) == md5(file.path("manuscript", "checklists", "RECORD_v18pre7_completed.docx"))), if (length(xk)) grep("^结论", xk, value = TRUE)[1] else "缺少报告")
  sr <- if (file.exists(file.path(B, "F18_supp_record.rds"))) readRDS(file.path(B, "F18_supp_record.rds")) else list(TOK = list())
  tg <- git("tag", "-l", "ms-draft-v18-pre*"); after3 <- setdiff(tg, c("ms-draft-v18-pre", "ms-draft-v18-pre2", "ms-draft-v18-pre3")); td <- vapply(after3, function(t) git("log", "-1", "--format=%ad", "--date=short", t), ""); after3 <- after3[order(td, after3)]
  st <- if (file.exists(file.path(B, "F18_scan_tokens.txt"))) read.delim(file.path(B, "F18_scan_tokens.txt"), header = FALSE, sep = "\t", quote = "", col.names = c("k", "v"), encoding = "UTF-8", stringsAsFactors = FALSE) else data.frame(k = character(), v = character())
  T <- sr$TOK; okU <- identical(T[["{{FINAL_TAG}}"]], "ms-final-v18") && identical(T[["{{PRE_TAGS}}"]], paste(sprintf("`%s`", after3), collapse = ", ")) &&
    identical(T[["{{PRE_COMMITS}}"]], paste(vapply(after3, function(t) substr(git("rev-list", "-n", "1", t), 1, 7), ""), collapse = ", ")) && identical(T[["{{PRE_DATES}}"]], paste(unique(range(td)), collapse = " to ")) &&
    identical(T[["{{SCAN_DATE}}"]], st$v[st$k == "SCAN_DATE"]) && identical(T[["{{SCAN_N}}"]], st$v[st$k == "SCAN_N"]) && identical(T[["{{FINAL_TAG_DATE}}"]], git("log", "-1", "--format=%ad", "--date=short", "HEAD")) &&
    !any(grepl("{{", rd(file.path("manuscript", "supplement_v18final.md")), fixed = TRUE)) && !any(grepl("{{", rd(file.path("manuscript", "online_archive_v18final.md")), fixed = TRUE))
  chk("V81t", "S-48 的 7 个记号：取值与 git（pre* tag 的名、提交号与日期；tag 名；HEAD 提交的日期）和第 9 条扫描记录相同；补充材料与在线档案中没有 {{（打 tag 前另核 tag 所指提交的日期）", okU,
      paste(sprintf("%s = %s", names(T), unlist(T)), collapse = "；"))
})

# V82a–V82l（补充 21「补充 18 的改认与收尾」，2026-12-10；只追加，上面各项不改）：预期全部取自 Claude 写的 json（manuscript/v18_input/补充21_预期_F21_expectations_20261210_f21.json），
#   由 R/F21_checks.R 比对，写进 output_safe/F21_checks.md 与 manuscript/_v18_build/final21/F21_checks_record.rds；下面各项要求该报告结论 PASS、记的 12 个文件 MD5 与当前相同。
#   允许名单（补充 21 第 4 条）：V8c → V82a；V8g → V82d、V82i 与 V81d；V78e → V82i；V78l → V82c；V13c → V82h；V81n → V82j。V81t 不进允许名单，要通过
local({
  md5 <- function(f) vapply(f, function(x) if (file.exists(x)) unname(tools::md5sum(x)) else NA_character_, "", USE.NAMES = FALSE)
  rd <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE) else character()
  x <- rd(file.path(OUT_DIR, "F21_checks.md")); m <- regmatches(x, regexec("^MD5 ([0-9a-f]{32}|NA) (.+)$", x)); m <- m[lengths(m) == 3]
  okcur <- length(m) == 12 && all(vapply(m, function(z) isTRUE(md5(z[3]) == z[2]), TRUE)) && any(x == "结论：PASS")
  rf <- file.path("manuscript", "_v18_build", "final21", "F21_checks_record.rds"); ck <- if (file.exists(rf)) readRDS(rf) else list(RES = list(), DET = list())
  C <- function(k) isTRUE(ck$RES[[k]]) && okcur; D <- function(k) paste0(if (is.null(ck$DET[[k]])) "缺少记录" else ck$DET[[k]], if (okcur) "" else "；**报告不是 PASS 或记的 MD5 与当前不同**")
  jf <- file.path("manuscript", "v18_input", "补充21_预期_F21_expectations_20261210_f21.json")
  chk("V82a", "补充 21：正文各节的数与 json 相同（22 节的 n_pre7、n_final、新增与去掉的数；seq_same 的节逐个按顺序相同；json 中「核：」的字符串）；取代 V8c；json MD5 99944f2a",
      C("V82a") && isTRUE(md5(jf) == "99944f2a4b0a07ccb0e9b05cd867aa37"), D("V82a"))
  chk("V82b", "补充 21：补充材料 4 句（S1、S8 节标题、S6、S11）旧写法在 pre7 一次、定稿 0 次，新写法在定稿 md 与 docx 中各恰好一次，数相同；取代 V8e 的 E4", C("V82b"), D("V82b"))
  chk("V82c", "补充 21：正文引用的补充材料节号 59 处（pre7 50），新增 9 处与 json 相同，被引节号在补充材料中都有同号标题；取代补充编号 E3b 与 V78l", C("V82c"), D("V82c"))
  chk("V82d", "补充 21：V8g 不通过的 kappa 两行与 Q2 一句按 json 核过（点估计相同，Q2 句中无 post hoc），参考文献两项由 V81d 取代，V8g 其余 44 项通过；取代 V8g 的这 4 项", C("V82d"), D("V82d"))
  chk("V82e", "补充 21：V44 不通过的 2 句新写法各恰好一次、数与旧句逐个相同，V44 其余 22 项通过；取代 V44 的这 2 项", C("V82e"), D("V82e"))
  chk("V82f", "补充 21：文献核对按 json 的改号对照表重跑（R/F21_ref_check.R，换号 7 处，总数 38 → 40）结论 PASS", C("V82f"), D("V82f"))
  chk("V82g", "补充 21：语义核对第 1 项（13 项恰好一次、12 项被后一项再改，54 处照旧）、第 4 项三句、第 5 项字数一行按 json 核过；取代语义核对第 1、4、5 项", C("V82g"), D("V82g"))
  chk("V82h", "补充 21：ms-draft-v18-pre7 之后新加的脚本前缀都在 U、F18_、F19_、F21_、G1205_ 之中；取代 V13c", C("V82h"), D("V82h"))
  chk("V82i", "补充 21：V8g 第 4 组在 12-10 重出之后各行都通过；取代 V78e", C("V82i"), D("V82i"))
  chk("V82j", "补充 21：补充材料定稿第 3 行与 S-45 之后（825ef59c）第 3 行逐字节相同，在线档案的规则说明与 pre7 相同，表 1 注两句在；取代 V81n", C("V82j"), D("V82j"))
  chk("V82k", "补充 21：{{FINAL_TAG_DATE}} = 2026-12-10，重出的补充材料与补充 18 版只差这一格（与导读页码格）；V81t 另要通过", C("V82k"), D("V82k"))
  chk("V82l", "补充 21：表 3 表注 5 处规则常数各与补充材料中的写法对上（json 的 5 对）", C("V82l"), D("V82l"))
})
# ---------- 汇总 ----------
R <- rbindlist(RES)
w("\n合计：", nrow(R), " 项；PASS ", sum(R$result == "PASS"), "；FAIL ", sum(R$result == "FAIL"))
fwrite(R, file.path(OUT_DIR, "tables", "R14_verify.csv"))
rep_$close()
if (any(R$result == "FAIL")) quit(status = 1)
