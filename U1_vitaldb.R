# ============================================================
# 升级第 1 批（U1）：VitalDB 可行性，只看临床信息表的汇总，不计算任何暴露与结局的关联
# 数据：PhysioNet 版 VitalDB 1.0.0（CC BY 4.0），https://physionet.org/content/vitaldb/1.0.0/
# 只下载 6 个小文件（临床信息、检验、参数说明、波形通道名、许可），不下载 vital_files 或整个 ZIP
# 存放在 config.R 的 VITALDB_DIR（项目外；按 derived_local 同样规则：不读、不打印逐行数据）
# 输出：output_safe/U1_vitaldb.txt、output_safe/tables/U1_vitaldb_*.csv（只含汇总，计数 <11 显示为 <11）
# ============================================================
source("config.R")
dir.create(VITALDB_DIR, showWarnings = FALSE, recursive = TRUE)
VDB_URL <- "https://physionet.org/files/vitaldb/1.0.0/"
VDB_FILES <- c("clinical_data.csv", "clinical_parameters.csv", "lab_data.csv", "lab_parameters.csv", "track_names.csv", "LICENSE.txt")
options(timeout = 3600)                # PhysioNet 下载较慢，默认 60 秒会中断
for (fn in VDB_FILES) {
  f <- file.path(VITALDB_DIR, fn)
  if (file.exists(f)) next
  tmp <- paste0(f, ".tmp")
  unlink(tmp)
  # 下载不完整时 download.file 只给警告，这里把警告升级为错误，避免留下截断的文件
  withCallingHandlers(download.file(paste0(VDB_URL, fn), tmp, mode = "wb", quiet = TRUE),
                      warning = function(e) stop("下载不完整：", fn, "（", conditionMessage(e), "）。请重新运行。"))
  file.rename(tmp, f)                  # 写完才改名，中断不会留下半成品
}
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)
cp <- fread(file.path(VITALDB_DIR, "clinical_parameters.csv"))   # 参数说明表（元数据，不含患者数据）

options(width = 200)
rep_ <- open_report(file.path(OUT_DIR, "U1_vitaldb.txt"))
w <- rep_$w
w("VitalDB 临床信息表（PhysioNet 1.0.0）：可行性汇总（不涉及关联）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
w("本地文件大小（字节）：", paste(sprintf("%s %s", VDB_FILES, format(file.size(file.path(VITALDB_DIR, VDB_FILES)), big.mark = ",")), collapse = "；"))
w("clinical_data.csv：行数 ", fmt_n(nrow(cs)), "；列数 ", ncol(cs), "；caseid 唯一值 ", fmt_n(uniqueN(cs$caseid)))
w("lab_data.csv 行数：", fmt_n(nrow(fread(file.path(VITALDB_DIR, "lab_data.csv"), select = 1L))),
  "；track_names.csv 行数：", fmt_n(nrow(fread(file.path(VITALDB_DIR, "track_names.csv")))))
w("列名：", paste(names(cs), collapse = ", "))
w("\n参数说明表中相关字段：")
w(table_text(cp[cp[[1]] %in% c("caseid", "casestart", "opstart", "opend", "adm", "dis", "los_postop", "death_inhosp",
                                "department", "optype", "dx", "aline1")]))

w("\n## 1. department 分布"); w(table_text(safe_freq(cs$department)))
w("\n## 2. optype 分布");     w(table_text(safe_freq(cs$optype)))
w("\n## 3. department = General surgery 中的 optype 分布")
gs <- cs[department == "General surgery"]
w(table_text(safe_freq(gs$optype)))

# ---------- 4. 目标亚组 ----------
# 癌症：dx 含 cancer，或含独立的单词 ca（如 "Stomach ca"、"ca of pancreas"）；不匹配 "cardiac" 等词中的 ca
GI_TYPES <- c("Colorectal", "Stomach", "Biliary/Pancreas", "Hepatic")
is_ca <- function(x) grepl("cancer|\\bca\\b", x, ignore.case = TRUE)
w("\n## 4. 目标亚组（逐步筛选）")
steps <- data.table(步骤 = c("全部病例", "department = General surgery", "且 dx 含 cancer 或 ca",
                           paste0("且 optype ∈ {", paste(GI_TYPES, collapse = ", "), "}")),
                    例数 = fmt_n(c(nrow(cs), nrow(gs), sum(is_ca(gs$dx)), sum(is_ca(gs$dx) & gs$optype %in% GI_TYPES))))
w(table_text(steps))
sub <- gs[is_ca(dx) & optype %in% GI_TYPES]
w("\n  -- 亚组按 optype"); w(table_text(safe_freq(sub$optype)))
w("说明：General surgery 中其余 optype 见第 3 节；若要纳入其他类型（如 Major resection、Others），需要看 dx/opname 后再定。")

# ---------- 5. 动脉置管 ----------
has_aline <- function(x) !is.na(x) & trimws(x) != ""
w("\n## 5. aline1 非空比例（有动脉置管记录）")
AL <- rbind(
  data.table(范围 = "全部病例", 例数 = fmt_n(nrow(cs)), aline1非空 = fmt_n(sum(has_aline(cs$aline1))), 比例 = fmt_pct(sum(has_aline(cs$aline1)), nrow(cs))),
  data.table(范围 = "目标亚组", 例数 = fmt_n(nrow(sub)), aline1非空 = fmt_n(sum(has_aline(sub$aline1))), 比例 = fmt_pct(sum(has_aline(sub$aline1)), nrow(sub))))
w(table_text(AL))
w("目标亚组 aline1 取值（部位）："); w(table_text(safe_freq(sub$aline1)))
for (o in GI_TYPES) { s <- sub[optype == o]; if (nrow(s))
  w(sprintf("  %s：%s 例，aline1 非空 %s（%s%%）", o, fmt_n(nrow(s)), fmt_n(sum(has_aline(s$aline1))), fmt_pct(sum(has_aline(s$aline1)), nrow(s)))) }

# ---------- 6. 时间字段 ----------
w("\n## 6. adm、dis、opstart、opend、casestart、caseend：单位与缺失率")
w("文档定义（vitaldb.net 参数表，与上面 PhysioNet 的参数说明表对照）：adm = 入院时间、dis = 出院时间，均为相对 casestart 的秒数；opstart/opend 为手术开始/结束，相对 casestart 的秒数；casestart 恒为 0。")
tcols <- intersect(c("casestart", "caseend", "anestart", "aneend", "opstart", "opend", "adm", "dis"), names(cs))
TM <- rbindlist(lapply(tcols, function(v) { x <- suppressWarnings(as.numeric(cs[[v]]))
  q <- quantile(x, c(.05, .5, .95), na.rm = TRUE, names = FALSE)
  data.table(字段 = v, 类型 = class(cs[[v]])[1], 缺失率 = sprintf("%.1f%%", 100 * mean(is.na(x))),
             P5_秒 = q[1], 中位_秒 = q[2], P95_秒 = q[3], 中位_换算天 = round(q[2] / 86400, 2)) }))
w(table_text(TM))
x_adm <- as.numeric(cs$adm); x_dis <- as.numeric(cs$dis); x_ope <- as.numeric(cs$opend)
w("单位核对：adm ≤ 0 的比例 ", sprintf("%.1f%%", 100 * mean(x_adm <= 0, na.rm = TRUE)),
  "；dis ≥ opend 的比例 ", sprintf("%.1f%%", 100 * mean(x_dis >= x_ope, na.rm = TRUE)))
if ("los_postop" %in% names(cs)) {
  d <- (x_dis - x_ope) / 86400 - as.numeric(cs$los_postop)
  w("(dis − opend)/86400 与 los_postop（天）之差：中位 ", sprintf("%.2f", median(d, na.rm = TRUE)),
    "；|差| ≤ 1 天的比例 ", sprintf("%.1f%%", 100 * mean(abs(d) <= 1, na.rm = TRUE)))
}
w("目标亚组缺失率：adm ", sprintf("%.1f%%", 100 * mean(is.na(as.numeric(sub$adm)))),
  "；dis ", sprintf("%.1f%%", 100 * mean(is.na(as.numeric(sub$dis)))),
  "；opend ", sprintf("%.1f%%", 100 * mean(is.na(as.numeric(sub$opend)))))

# ---------- 7. 院内死亡总数（只报告总数，不与任何暴露关联） ----------
w("\n## 7. death_inhosp")
dh <- suppressWarnings(as.numeric(cs$death_inhosp))
w("全部病例：死亡 ", fmt_n(sum(dh == 1, na.rm = TRUE)), " / ", fmt_n(nrow(cs)), "；缺失 ", fmt_n(sum(is.na(dh))))
w("目标亚组：死亡 ", fmt_n(sum(as.numeric(sub$death_inhosp) == 1, na.rm = TRUE)), " / ", fmt_n(nrow(sub)))

fwrite(steps, file.path(OUT_DIR, "tables", "U1_vitaldb_selection.csv"))
fwrite(TM, file.path(OUT_DIR, "tables", "U1_vitaldb_time_fields.csv"))
rep_$close()
