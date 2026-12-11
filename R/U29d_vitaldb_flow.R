# ============================================================
# U29d 第 0 项（Claude 对 U25d 待决定 1 的决定 (b)）：VitalDB 主分析人群的流程表 → output_safe/vitaldb_flow_primary.csv（英文；列为 step、remaining）
#   来源：output_safe/U3_vitaldb_cohort.md 第二轮的「### 主分析人群（结直肠 + 胃 + 胰腺）」表（Figure 1 原来读的就是这张表；该报告是内部中文工作记录，不进公开包）
#   只取步骤与剩余例数，步骤译成英文（原步骤文字中的「3 人，全部 6 例手术」一类说明不带入）；排除数不写入
#   核对：9 行的剩余例数与原表逐格相同；Figure 1 用到的 5 个数（全部病例、opname、术式组、多次手术、血压合格）与原表相同 → output_safe/U29d_vitaldb_flow_check.md
#   只读汇总报告，不读任何数据。运行：Rscript --vanilla R/U29d_vitaldb_flow.R
# ============================================================
F <- file.path("output_safe", "U3_vitaldb_cohort.md"); x <- readLines(F, encoding = "UTF-8", warn = FALSE)
H <- "### 主分析人群（结直肠 + 胃 + 胰腺）"; i <- which(x == H); stopifnot(length(i) == 1)
j <- i + 1; while (!grepl("^[|]", x[j])) j <- j + 1; k <- j; while (k <= length(x) && grepl("^[|]", x[k])) k <- k + 1
rows <- x[j:(k - 1)]; rows <- rows[!grepl("^[|][ -]*-", rows)]
cells <- lapply(strsplit(rows, "|", fixed = TRUE), function(r) gsub("^ +| +$", "", r[-1])); hdr <- cells[[1]]; body <- cells[-1]
stopifnot(identical(hdr, c("步骤", "排除", "剩余")), length(body) == 9)
ZH <- vapply(body, `[`, "", 1); REM <- as.integer(gsub("[^0-9]", "", vapply(body, `[`, "", 3)))
EN <- c("^VitalDB 全部病例$" = "All VitalDB cases",
        "^白名单范围" = "Whitelist scope (general surgery with four operation types; thoracic surgery cases mentioning the oesophagus)",
        "^dx 为「纳入」$" = "Diagnosis on the inclusion whitelist",
        "^opname 为「纳入」（切除术）$" = "Operation name on the inclusion whitelist (resections)",
        "^术式组为结直肠、胃、胰腺$" = "Procedure group colorectal, gastric or pancreatic",
        "^排除出院早于手术结束（数据错误）$" = "Excluding discharge before the end of surgery (data error)",
        "^排除在本队列中有 ≥2 例手术的患者" = "Excluding patients with two or more operations in this cohort",
        "^有 ART_MBP 或 NIBP_MBP 通道$" = "With an ART_MBP or NIBP_MBP track",
        "^麻醉时间窗内血压合格" = "Adequate blood pressure in the anaesthesia window (at least 10 per-minute readings, coverage at least 50%)")
m <- vapply(names(EN), function(p) { w <- grep(p, ZH, perl = TRUE); stopifnot(length(w) == 1); w }, 0L); stopifnot(identical(unname(m), 1:9))
out <- data.frame(step = unname(EN), remaining = REM, stringsAsFactors = FALSE)
write.csv(out, file.path("output_safe", "vitaldb_flow_primary.csv"), row.names = FALSE, fileEncoding = "UTF-8")
back <- read.csv(file.path("output_safe", "vitaldb_flow_primary.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
FIG <- c("^VitalDB 全部病例" = "^All VitalDB cases", "^opname" = "^Operation name on the inclusion whitelist", "^术式组" = "^Procedure group colorectal",
         "^排除在本队列中有" = "^Excluding patients with two or more operations", "^麻醉时间窗内血压合格" = "^Adequate blood pressure")      # R/U25b_figures.R 的 pick() 所用的 5 个匹配词 → 新 CSV 中的匹配词
pz <- function(p) { r <- which(grepl(p, ZH)); REM[r[length(r)]] }; pe <- function(p) { r <- which(grepl(p, back$step)); back$remaining[r[length(r)]] }
fig <- data.frame(zh = names(FIG), en = unname(FIG), md = vapply(names(FIG), pz, 0L), csv = vapply(unname(FIG), pe, 0L))
ok <- identical(back$remaining, REM) && identical(back$step, unname(EN)) && all(fig$md == fig$csv)
L <- c("# U29d：VitalDB 主分析人群流程表（vitaldb_flow_primary.csv）的核对", "", sprintf("生成时间：%s。脚本 `R/U29d_vitaldb_flow.R`。来源 `%s`（MD5 `%s`）的「%s」表。", format(Sys.time(), "%Y-%m-%d %H:%M"), F, unname(tools::md5sum(F)), H), "",
       "| 原表步骤（中文） | CSV 步骤（英文） | 原表剩余 | CSV 剩余 | 相同 |", "|---|---|---|---|---|",
       sprintf("| %s | %s | %s | %s | %s |", ZH, back$step, format(REM, big.mark = ","), format(back$remaining, big.mark = ","), ifelse(REM == back$remaining, "是", "**否**")), "",
       "Figure 1 的 VitalDB 流程框所用的 5 个数（`R/U25b_figures.R` 第 67–71 行的 pick）：", "",
       "| 原匹配词 | 新匹配词 | 原表 | CSV | 相同 |", "|---|---|---|---|---|", sprintf("| `%s` | `%s` | %s | %s | %s |", fig$zh, fig$en, format(fig$md, big.mark = ","), format(fig$csv, big.mark = ","), ifelse(fig$md == fig$csv, "是", "**否**")), "",
       "说明：CSV 只有步骤与剩余例数两列；原表的排除数与步骤说明中的小计数没有写入。Figure 1 由新包装 `R/U29d_figures.R` 改读这个 CSV 后重画，PNG 与上一版逐像素比较见 `output_safe/U29d_figure_check.md`。", "",
       sprintf("结论：%s", if (ok) "PASS" else "FAIL"), "", sprintf("MD5 %s output_safe/vitaldb_flow_primary.csv", unname(tools::md5sum(file.path("output_safe", "vitaldb_flow_primary.csv")))))
writeLines(L, file.path("output_safe", "U29d_vitaldb_flow_check.md"), useBytes = TRUE)
cat("rows", nrow(back), "; ok", ok, "\n"); print(back)
