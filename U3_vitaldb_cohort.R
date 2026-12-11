# ============================================================
# 升级第 3 批（U3）：VitalDB 队列流程与血压暴露的描述性分布
# 不计算任何暴露与结局的关联，也不计算按暴露分组的结局。
# 规则（用户 2026-10-11 决定，看任何关联之前）：
#   - 疾病与手术：U3_whitelist.R 的固定文本白名单
#   - 主分析：结直肠、胃、胆胰三类；肝切除只进入「全部类别」的次要分析
#   - 出院早于手术结束：数据错误，排除
#   - 多次手术：主分析排除同一 subjectid 在本队列中有 ≥2 例手术的患者；敏感性分析每人随机保留一次（种子 20261011）
#   - 术后住院 <1 天：主分析保留，敏感性分析排除
#   - 年龄「>99」按 99
#   - 血压来源按通道是否存在判定（Solar8000/ART_MBP、Solar8000/NIBP_MBP），不按 aline1
# 血压：只下载候选病例的 ART_MBP / NIBP_MBP 数值通道（api.vitaldb.net/<tid>），存 vitaldb_local/trk/（已 .gitignore）
# 暴露计算复用 R_exposure_engine.R 的 bp_metrics()（与 MOVER 相同的算法）
# 输出：output_safe/U3_whitelist.md、output_safe/U3_vitaldb_cohort.txt、output_safe/tables/U3_*.csv（只含汇总）
# ============================================================
source("config.R")
need_pkgs("arrow")
suppressPackageStartupMessages(library(arrow))
source("R_exposure_engine.R")
source("U3_whitelist.R")
options(width = 220, timeout = 3600)
LOC <- "vitaldb_local"; TRK_DIR <- file.path(LOC, "trk")
dir.create(TRK_DIR, recursive = TRUE, showWarnings = FALSE)
SEED <- 20261011
MAIN_TYPES <- c("Colorectal", "Stomach", "Biliary/Pancreas")
ALL_TYPES  <- c(MAIN_TYPES, "Hepatic")
TR <- c(art = "Solar8000/ART_MBP", nibp = "Solar8000/NIBP_MBP")

cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)
cs[, `:=`(dx = trimws(dx), opname = trimws(opname))]
n_age_top <- sum(grepl("^>", cs$age))
cs[, age_num := suppressWarnings(as.numeric(fifelse(grepl("^>", age), "99", age)))]   # 「>99」按 99
cs[, los_d := (as.numeric(dis) - as.numeric(opend)) / 86400]
lab <- function(x, WL, DEF) { m <- WL[match(x, WL$text)]
  data.table(label = fifelse(is.na(m$label), DEF$label, m$label), reason = fifelse(is.na(m$reason), DEF$reason, m$reason)) }
cs[, c("dx_lab", "dx_why") := lab(dx, DX_WL, DX_DEFAULT)]
cs[, c("op_lab", "op_why") := lab(opname, OP_WL, OP_DEFAULT)]
pool <- cs[department == "General surgery" & optype %in% ALL_TYPES]

# ---------- 白名单完整性检查 ----------
TUMOR_WORDS <- paste0("cancer|carcin|malig|neoplas|tumou?r|mass|sarcoma|lymphoma|leuk|melanoma|metasta|gist|stromal|",
                      "carcinoid|endocrine|adenoma|polyp|\\bcyst|pseudocyst|mucocele|\\bca\\b|hcc|klatskin|paget|insulinoma|schwannoma|paraganglioma")
leak <- unique(pool[!dx %in% DX_WL$text & grepl(TUMOR_WORDS, dx, ignore.case = TRUE, perl = TRUE)]$dx)
if (length(leak)) stop("以下疑似肿瘤的 dx 未在白名单中逐条标注：\n", paste(leak, collapse = "\n"))
op_miss <- unique(pool[!opname %in% OP_WL$text]$opname)
if (length(op_miss)) stop("以下 opname 未在手术白名单中标注：\n", paste(op_miss, collapse = "\n"))

# ---------- A. 白名单清单（供复核） ----------
cand_u1 <- pool[grepl("cancer|\\bca\\b", dx, ignore.case = TRUE)]$caseid    # U1/U2 的 1,549 例
wl_tab <- function(v, labv, whyv) {
  d <- pool[, .(全部 = .N, 主分析三类 = sum(optype %in% MAIN_TYPES), U2候选 = sum(caseid %in% cand_u1)),
            by = .(text = get(v), label = get(labv), reason = get(whyv))]
  d[, ord := match(label, c("纳入", "不确定", "敏感性", "排除"))][order(ord, -全部, text)][, ord := NULL][]
}
DXT <- wl_tab("dx", "dx_lab", "dx_why"); OPT <- wl_tab("opname", "op_lab", "op_why")
md_tab <- function(d, nm) c(paste0("| # | ", nm, " | 标签 | 理由 | 例数（4 类） | 其中主分析三类 | 其中 U2 候选 |"),
  "| --- | --- | --- | --- | --- | --- | --- |",
  paste0("| ", seq_len(nrow(d)), " | ", gsub("\\|", "/", d$text), " | ", d$label, " | ", d$reason, " | ",
         fmt_n(d$全部), " | ", fmt_n(d$主分析三类), " | ", fmt_n(d$U2候选), " |"))
lab_sum <- function(d) { s <- d[, .(文本数 = .N, 例数 = sum(全部)), by = label]
  paste0("| ", s$label, " | ", s$文本数, " | ", fmt_n(s$例数), " |") }
md <- c("# U3：VitalDB 疾病与手术白名单（供复核）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　白名单定义：`U3_whitelist.R`（固定文本列表）　　生成脚本：`U3_vitaldb_cohort.R`"), "",
  paste0("范围：department = General surgery 且 optype 为 Colorectal / Stomach / Biliary/Pancreas / Hepatic 的全部 ", fmt_n(nrow(pool)),
         " 例（不论 dx），因此覆盖 U2 清单中的全部文本（U2 的 1,549 例候选、新规则新增和含不确定词的文本）。"),
  "标签：**纳入** = 消化道原发恶性肿瘤 / 切除术；**不确定** = 主分析排除、敏感性分析纳入（GIST、神经内分泌肿瘤，以及需要你决定的条目）；**敏感性** = 只写 tumor / mass 等未写明性质，主分析排除、敏感性分析纳入；**排除**。",
  "未在白名单中出现的 dx 默认为「排除：非肿瘤性或良性疾病」；脚本会检查没有任何含肿瘤相关词的文本落入默认类别（已通过）。计数 <11 显示为 <11。", "",
  "## 汇总", "", "| dx 标签 | 文本数 | 例数 |", "| --- | --- | --- |", lab_sum(DXT), "",
  "| opname 标签 | 文本数 | 例数 |", "| --- | --- | --- |", lab_sum(OPT), "",
  sprintf("## A. dx：%d 种文本", nrow(DXT)), "", md_tab(DXT, "dx"), "",
  sprintf("## B. opname：%d 种文本", nrow(OPT)), "", md_tab(OPT, "opname"), "",
  "## C. dx 标签 × opname 标签（例数，4 类 optype）", "")
X <- dcast(pool[, .N, by = .(dx_lab, op_lab)], dx_lab ~ op_lab, value.var = "N", fill = 0)
md <- c(md, paste0("| dx \\ opname | ", paste(names(X)[-1], collapse = " | "), " |"), paste0("| ", paste(rep("---", ncol(X)), collapse = " | "), " |"),
        apply(X, 1, function(r) paste0("| ", r[1], " | ", paste(fmt_n(as.integer(r[-1])), collapse = " | "), " |")))
writeLines(md, file.path(OUT_DIR, "U3_whitelist.md"))

# ---------- B. 下载血压数值通道（只取可能进入任何分析的病例） ----------
tf <- file.path(VITALDB_DIR, "trks_raw")
trk <- suppressWarnings(fread(text = readLines(gzfile(tf), warn = FALSE)))
trk <- trk[tname %in% TR]
need <- pool[dx_lab %in% c("纳入", "不确定", "敏感性") & op_lab %in% c("纳入", "不确定") & !(los_d < 0) %in% TRUE]
dl <- trk[caseid %in% need$caseid]
todo <- dl[!file.exists(file.path(TRK_DIR, paste0(tid, ".raw")))]
message(sprintf("通道：需要 %d 个，已有 %d 个，待下载 %d 个", nrow(dl), nrow(dl) - nrow(todo), nrow(todo)))
for (i in seq_len(nrow(todo))) {
  f <- file.path(TRK_DIR, paste0(todo$tid[i], ".raw")); tmp <- paste0(f, ".tmp")
  ok <- FALSE
  for (k in 1:5) {
    unlink(tmp)
    ok <- tryCatch({ withCallingHandlers(download.file(paste0("https://api.vitaldb.net/", todo$tid[i]), tmp, mode = "wb", quiet = TRUE),
                                         warning = function(e) stop(conditionMessage(e))); TRUE }, error = function(e) FALSE)
    if (ok) break
    Sys.sleep(5 * k)
  }
  if (!ok) stop("下载失败（已重试 5 次）：第 ", i, " 个通道。请重新运行，已下载的会跳过。")
  file.rename(tmp, f)
  if (i %% 100 == 0) message(sprintf("  %s 已下载 %d / %d", format(Sys.time(), "%H:%M"), i, nrow(todo)))
}

# ---------- C. 读入并整理读数 ----------
rd_file <- file.path(LOC, "bp_readings.parquet")
if (!file.exists(rd_file)) {
  rd <- rbindlist(lapply(seq_len(nrow(dl)), function(i) {
    f <- file.path(TRK_DIR, paste0(dl$tid[i], ".raw"))
    d <- suppressWarnings(fread(text = readLines(gzfile(f), warn = FALSE)))
    if (!nrow(d)) return(NULL)
    setnames(d, c("sec", "val")); d <- d[!is.na(sec) & !is.na(val)]
    if (dl$tname[i] == TR["nibp"]) {
      # NIBP_MBP 每 2 秒写一行、数值保持到下一次测量：只保留数值改变的行（即每次测量一行）
      d <- d[c(TRUE, diff(val) != 0)]
    }
    d[, `:=`(caseid = dl$caseid[i], src = names(TR)[match(dl$tname[i], TR)])]
  }))
  write_parquet(rd, rd_file)
} else rd <- as.data.table(read_parquet(rd_file))

# 时间换算为 POSIXct（任意起点；VitalDB 只有相对 casestart 的秒数，没有真实日期）
T0 <- as.POSIXct("2000-01-01", tz = "UTC")
win <- pool[, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))]
win <- win[!is.na(win_start) & !is.na(win_end) & win_end > win_start]
mk_bp <- function(r) r[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE,
                           source = fifelse(src == "art", "有创动脉", "无创袖带"))]
bp_native <- mk_bp(rd)
# 每分钟版本（与 MOVER flowsheet 的 1 分钟分辨率一致）：同一来源每分钟取中位数，时间记为该分钟起点
rd_min <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
bp_min <- mk_bp(rd_min)
e_min <- bp_metrics(bp_min, win, carry = 15)
e_nat <- bp_metrics(bp_native, win, carry = 15)
wmin <- win[, .(LOG_ID, win_min = as.numeric(difftime(win_end, win_start, units = "mins")))]
e_min <- merge(e_min, wmin, by = "LOG_ID"); e_min[, coverage := monitored_min / win_min]
e_min[, adequate := n_readings >= 10 & coverage >= 0.5]

# ---------- D. 流程 ----------
rep_ <- open_report(file.path(OUT_DIR, "U3_vitaldb_cohort.txt"))
w <- rep_$w
w("U3 VitalDB 队列流程与血压暴露描述（不涉及关联）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
w("年龄为「>99」形式的病例（全库）：", fmt_n(n_age_top), "，按 99 处理")
w("通道下载：需要 ", fmt_n(nrow(dl)), " 个（ART_MBP ", fmt_n(sum(dl$tname == TR["art"])), "，NIBP_MBP ", fmt_n(sum(dl$tname == TR["nibp"])),
  "）；本地占用 ", sprintf("%.1f MB", sum(file.size(file.path(TRK_DIR, paste0(dl$tid, ".raw")))) / 1024^2))

has_trk <- unique(trk[, .(caseid, tname)])
flow <- function(types, dx_ok = "纳入", op_ok = "纳入", repeat_rule = c("exclude", "random"), drop_short_los = FALSE) {
  repeat_rule <- match.arg(repeat_rule)
  s <- list(); d <- cs
  add <- function(step, dd) { s[[length(s) + 1]] <<- data.table(步骤 = step, 剩余 = nrow(dd)); dd }
  d <- add("VitalDB 全部病例", d)
  d <- add("department = General surgery", d[department == "General surgery"])
  d <- add(paste0("optype ∈ {", paste(types, collapse = ", "), "}"), d[optype %in% types])
  d <- add(paste0("dx 标签 ∈ {", paste(dx_ok, collapse = "、"), "}"), d[dx_lab %in% dx_ok])
  d <- add(paste0("opname 标签 ∈ {", paste(op_ok, collapse = "、"), "}"), d[op_lab %in% op_ok])
  d <- add("排除出院早于手术结束（数据错误）", d[!(los_d < 0) %in% TRUE])
  if (repeat_rule == "exclude") {
    rep_ids <- d[, .N, by = subjectid][N > 1]$subjectid
    d <- add("排除在本队列中有 ≥2 例手术的患者（全部手术）", d[!subjectid %in% rep_ids])
  } else {
    set.seed(SEED)
    d <- add("同一患者随机保留一例（种子 20261011）", d[d[, .I[if (.N == 1) 1L else sample(.N, 1)], by = subjectid]$V1])
  }
  if (drop_short_los) d <- add("排除术后住院 <1 天", d[!(los_d < 1) %in% TRUE])
  d <- add("有 ART_MBP 或 NIBP_MBP 通道", d[caseid %in% has_trk$caseid])
  d <- add("麻醉时间窗内血压合格（每分钟读数 ≥10 个，且覆盖 ≥50% 麻醉时长）", d[as.character(caseid) %in% e_min[adequate == TRUE]$LOG_ID])
  S <- rbindlist(s); S[, 排除 := c(NA, -diff(剩余))]
  list(steps = S[, .(步骤, 排除 = fifelse(is.na(排除), "", fmt_n(排除)), 剩余 = fmt_n(剩余))], ids = d$caseid)
}
F_main <- flow(MAIN_TYPES); F_all <- flow(ALL_TYPES)
w("\n## 1. 主分析人群（结直肠、胃、胆胰）"); w(table_text(F_main$steps))
w("\n## 2. 全部类别（含肝切除；次要分析）"); w(table_text(F_all$steps))

# 多次手术患者的细节（主分析，排除前的人群）
pre <- cs[department == "General surgery" & optype %in% MAIN_TYPES & dx_lab == "纳入" & op_lab == "纳入" & !(los_d < 0) %in% TRUE]
rp <- pre[, .N, by = subjectid][N > 1]
w("\n主分析：多次手术的患者 ", fmt_n(nrow(rp)), " 人，涉及 ", fmt_n(sum(rp$N)), " 例手术（每人 2 例 ", fmt_n(sum(rp$N == 2)), " 人，≥3 例 ", fmt_n(sum(rp$N >= 3)), " 人）")
preA <- cs[department == "General surgery" & optype %in% ALL_TYPES & dx_lab == "纳入" & op_lab == "纳入" & !(los_d < 0) %in% TRUE]
rpA <- preA[, .N, by = subjectid][N > 1]
w("全部类别：多次手术的患者 ", fmt_n(nrow(rpA)), " 人，涉及 ", fmt_n(sum(rpA$N)), " 例手术")

# 敏感性人群（最终例数）
SENS <- list(
  "主分析（参照）" = F_main,
  "敏感性：多次手术者随机保留一例" = flow(MAIN_TYPES, repeat_rule = "random"),
  "敏感性：排除术后住院 <1 天" = flow(MAIN_TYPES, drop_short_los = TRUE),
  "敏感性：dx 加入「不确定」（GIST、神经内分泌肿瘤等）" = flow(MAIN_TYPES, dx_ok = c("纳入", "不确定")),
  "敏感性：dx 加入「敏感性」（只写 tumor / mass）" = flow(MAIN_TYPES, dx_ok = c("纳入", "敏感性")),
  "敏感性：dx 加入「不确定」与「敏感性」" = flow(MAIN_TYPES, dx_ok = c("纳入", "不确定", "敏感性")),
  "待决定：opname 加入「不确定」（胆囊癌根治、胆管/小肠切除、胃楔形切除）" = flow(MAIN_TYPES, op_ok = c("纳入", "不确定")),
  "全部类别（含肝切除）" = F_all)
SEN <- data.table(人群 = names(SENS), 最终例数 = fmt_n(vapply(SENS, function(x) length(x$ids), integer(1))))
w("\n## 3. 敏感性与待决定人群的最终例数（步骤与主分析相同）"); w(table_text(SEN))

# 术后住院 <1 天（主分析最终人群中，供敏感性分析）
fin <- cs[caseid %in% F_main$ids]
w("\n主分析最终人群中术后住院 <1 天：", fmt_n(sum(fin$los_d < 1, na.rm = TRUE)))

# ---------- E. 血压来源与暴露的描述性分布（不涉及结局） ----------
desc <- function(ids, e, lab) {
  x <- e[LOG_ID %in% as.character(ids)]
  q <- function(v, d = 0) { z <- quantile(v, c(.25, .5, .75), na.rm = TRUE); sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f)"), z[2], z[1], z[3]) }
  data.table(人群 = lab, 例数 = fmt_n(nrow(x)),
             有创来源 = sprintf("%s (%s%%)", fmt_n(sum(x$bp_source == "有创动脉")), fmt_pct(sum(x$bp_source == "有创动脉"), nrow(x))),
             读数_中位IQR = q(x$n_readings), 监测分钟_中位IQR = q(x$monitored_min), MAP中位数_中位IQR = q(x$map_median),
             MAP65分钟_中位IQR = q(x$min_below, 1), 任一低于65 = sprintf("%.1f%%", 100 * mean(x$min_below > 0)),
             至少15分钟 = sprintf("%.1f%%", 100 * mean(x$min_below >= 15)), MAP55分钟_中位IQR = q(x$min_below55, 1),
             TWA65_中位IQR = q(x$twa, 2))
}
w("\n## 4. 血压来源与暴露的描述性分布（麻醉开始至结束；延续上限 15 分钟；有创读数 ≥10 个的病例整台用有创，否则用袖带）")
w("主版本 = 每分钟中位数（与 MOVER flowsheet 的 1 分钟分辨率一致）；对照版本 = 原始 2 秒读数（袖带为每次测量一行）")
DESC <- rbind(desc(F_main$ids, e_min, "主分析 · 每分钟"), desc(F_main$ids, e_nat, "主分析 · 原始 2 秒"),
              desc(F_all$ids, e_min, "全部类别 · 每分钟"), desc(F_all$ids, e_nat, "全部类别 · 原始 2 秒"))
w(table_text(DESC))
for (tp in MAIN_TYPES) w(table_text(desc(cs[caseid %in% F_main$ids & optype == tp]$caseid, e_min, paste0("主分析 · 每分钟 · ", tp))))
xm <- e_min[LOG_ID %in% as.character(F_main$ids)]
cuts <- cut(xm$min_below, c(-Inf, 0, 5, 15, 30, Inf), labels = c("0", ">0–5", ">5–15", ">15–30", ">30"))
w("\n  -- 主分析（每分钟版本）MAP<65 累计分钟分组（与 MOVER Table 1 分组相同）")
w(table_text(safe_freq(as.character(cuts))))
qc <- quantile(xm$coverage, c(.05, .25, .5), na.rm = TRUE)
w("主分析覆盖率（监测分钟 / 麻醉时长）：P5 ", sprintf("%.1f%%", 100 * qc[1]), "，P25 ", sprintf("%.1f%%", 100 * qc[2]), "，中位 ", sprintf("%.1f%%", 100 * qc[3]))
nb <- rd[src == "nibp" & caseid %in% F_main$ids]
setorder(nb, caseid, sec)
gp <- nb[, .(g = diff(sec) / 60), by = caseid]$g
w("主分析袖带测量间隔（分钟，同一病例内相邻两次数值改变）：中位 ", sprintf("%.1f", median(gp)), "，P95 ", sprintf("%.1f", quantile(gp, .95)),
  "（相邻两次测量数值相同时会被合并，间隔因此偏长）")

fwrite(rbindlist(list(main = F_main$steps, all = F_all$steps), idcol = "cohort"), file.path(OUT_DIR, "tables", "U3_flow.csv"))
fwrite(SEN, file.path(OUT_DIR, "tables", "U3_sensitivity_n.csv"))
fwrite(DESC, file.path(OUT_DIR, "tables", "U3_exposure_desc.csv"))
rep_$close()
