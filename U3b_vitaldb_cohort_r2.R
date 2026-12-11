# ============================================================
# 升级第 3 批第二轮（U3b）：VitalDB 队列流程（按 MOVER 五组术式）与血压暴露的描述性分布
# 不计算任何暴露与结局的关联，也不计算按暴露分组的结局。
# 与第一轮（U3_vitaldb_cohort.R，输出保留不动）的区别（用户 2026-10-11 复核后决定，看任何关联之前）：
#   - 白名单第二轮（U3_whitelist.R）：5 条笼统 dx 改为「敏感性」；新增胸外科食管癌与食管切除
#   - 术式按 opname 映射到 MOVER 五组（结直肠、胃、胰腺、肝胆、食管）；主分析 = 结直肠 + 胃 + 胰腺；
#     「全部类别」= 五组全部；胃楔形切除、小肠切除只进入敏感性分析
#   - 白名单范围：General surgery × 4 类 optype，加上胸外科中 dx 或 opname 含 esoph 的病例
#   - VitalDB 流程计数报告实际数字（公开数据，CC BY 4.0；见 UPGRADE_RULES.md）
#   - 袖带「只保留数值改变的行」：量化测量间隔分布与因相邻相同数值被合并而丢失的测量比例
# 计算细则（用户认可）：麻醉开始至结束的时间窗；有创压按每分钟取中位数；合格标准同 MOVER（≥10 个读数、覆盖 ≥50%）
# 输出：output_safe/U3b_whitelist_r2.md、output_safe/U3b_vitaldb_cohort_r2.txt、output_safe/tables/U3b_*.csv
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
MAIN_GROUPS <- c("结直肠", "胃", "胰腺")
ALL_GROUPS  <- c(MAIN_GROUPS, "肝胆", "食管")
TR <- c(art = "Solar8000/ART_MBP", nibp = "Solar8000/NIBP_MBP")
n_real <- function(n) format(n, big.mark = ",")   # VitalDB 流程计数：实际数字

cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)
cs[, `:=`(dx = trimws(dx), opname = trimws(opname))]
cs[, age_num := suppressWarnings(as.numeric(fifelse(grepl("^>", age), "99", age)))]   # 「>99」按 99
cs[, los_d := (as.numeric(dis) - as.numeric(opend)) / 86400]
m_dx <- DX_WL[match(cs$dx, DX_WL$text)]; m_op <- OP_WL[match(cs$opname, OP_WL$text)]
cs[, `:=`(dx_lab = fifelse(is.na(m_dx$label), DX_DEFAULT$label, m_dx$label), dx_why = fifelse(is.na(m_dx$reason), DX_DEFAULT$reason, m_dx$reason),
          op_lab = fifelse(is.na(m_op$label), OP_DEFAULT$label, m_op$label), op_why = fifelse(is.na(m_op$reason), OP_DEFAULT$reason, m_op$reason),
          grp = m_op$group)]
# 白名单范围
cs[, in_scope := (department == "General surgery" & optype %in% c("Colorectal", "Stomach", "Biliary/Pancreas", "Hepatic")) |
                 (department == "Thoracic surgery" & (grepl("esoph", dx, ignore.case = TRUE) | grepl("esoph", opname, ignore.case = TRUE)))]
pool <- cs[in_scope == TRUE]

# ---------- 白名单完整性检查 ----------
TUMOR_WORDS <- paste0("cancer|carcin|malig|neoplas|tumou?r|mass|sarcoma|lymphoma|leuk|melanoma|metasta|gist|stromal|leiomyoma|",
                      "carcinoid|endocrine|adenoma|polyp|\\bcyst|pseudocyst|mucocele|\\bca\\b|hcc|klatskin|paget|insulinoma|schwannoma|paraganglioma")
leak <- unique(pool[!dx %in% DX_WL$text & grepl(TUMOR_WORDS, dx, ignore.case = TRUE, perl = TRUE)]$dx)
if (length(leak)) stop("以下疑似肿瘤的 dx 未在白名单中逐条标注：\n", paste(leak, collapse = "\n"))
op_miss <- unique(pool[!opname %in% OP_WL$text]$opname)
if (length(op_miss)) stop("以下 opname 未在手术白名单中标注：\n", paste(op_miss, collapse = "\n"))
# 白名单中纳入的切除术不应出现在范围以外（否则范围定义会漏掉病例）
out_scope <- cs[in_scope == FALSE & op_lab %in% c("纳入", "敏感性") & dx_lab %in% c("纳入", "敏感性", "不确定"), .N]

# ---------- A. 白名单第二轮清单 ----------
DXT <- pool[, .(全部 = .N, 胸外科 = sum(department == "Thoracic surgery")), by = .(text = dx, label = dx_lab, reason = dx_why)]
OPT <- pool[, .(全部 = .N, 胸外科 = sum(department == "Thoracic surgery")), by = .(text = opname, label = op_lab, group = grp, reason = op_why)]
ordl <- function(d) d[order(match(label, c("纳入", "不确定", "敏感性", "排除")), -全部, text)]
DXT <- ordl(DXT); OPT <- ordl(OPT)
esc <- function(x) gsub("\\|", "/", x)
md <- c("# U3b：VitalDB 疾病与手术白名单（第二轮，供复核）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　定义：`U3_whitelist.R`（第二轮）　　生成脚本：`U3b_vitaldb_cohort_r2.R`"), "",
  paste0("范围：General surgery × optype 为 Colorectal / Stomach / Biliary/Pancreas / Hepatic，加上胸外科中 dx 或 opname 含 esoph 的病例，共 ",
         n_real(nrow(pool)), " 例（其中胸外科 ", n_real(sum(pool$department == "Thoracic surgery")), " 例）。第一轮清单（U3_whitelist.md）保留不动。"),
  "白名单文本清单中的例数沿用「<11」显示（只有流程计数报告实际数字）。", "",
  "## A. 胸外科（食管）部分：dx", "", "| dx | 标签 | 理由 | 例数 |", "| --- | --- | --- | --- |",
  with(DXT[胸外科 > 0], paste0("| ", esc(text), " | ", label, " | ", reason, " | ", fmt_n(胸外科), " |")), "",
  "## B. 胸外科（食管）部分：opname", "", "| opname | 标签 | 组 | 理由 | 例数 |", "| --- | --- | --- | --- | --- |",
  with(OPT[胸外科 > 0], paste0("| ", esc(text), " | ", label, " | ", fifelse(is.na(group), "—", group), " | ", reason, " | ", fmt_n(胸外科), " |")), "",
  "## C. 第二轮改动的条目", "", "| 类型 | 文本 | 第二轮标签 | 组 | 理由 | 例数 |", "| --- | --- | --- | --- | --- | --- |",
  with(DXT[grepl("2026-10-11|第二轮", reason)], paste0("| dx | ", esc(text), " | ", label, " | — | ", reason, " | ", fmt_n(全部), " |")),
  with(OPT[grepl("2026-10-11|第二轮", reason)], paste0("| opname | ", esc(text), " | ", label, " | ", fifelse(is.na(group), "—", group), " | ", reason, " | ", fmt_n(全部), " |")), "",
  "## D. 全部 opname 及其 MOVER 分组", "", "| # | opname | 标签 | 组 | 例数 |", "| --- | --- | --- | --- | --- |",
  with(OPT, paste0("| ", seq_along(text), " | ", esc(text), " | ", label, " | ", fifelse(is.na(group), "—", group), " | ", fmt_n(全部), " |")), "",
  sprintf("（dx 的完整清单与第一轮相同，见 U3_whitelist.md；第二轮只改动了 C 节所列条目，新增了 A 节的胸外科文本。白名单外的 dx 中纳入/敏感性切除术出现在范围以外的病例数：%s。）", n_real(out_scope)))
writeLines(md, file.path(OUT_DIR, "U3b_whitelist_r2.md"))

# ---------- B. 血压通道（补下载第二轮新增的病例） ----------
trk <- suppressWarnings(fread(text = readLines(gzfile(file.path(VITALDB_DIR, "trks_raw")), warn = FALSE)))[tname %in% TR]
need <- pool[dx_lab %in% c("纳入", "不确定", "敏感性") & op_lab %in% c("纳入", "敏感性") & !(los_d < 0) %in% TRUE]
dl <- trk[caseid %in% need$caseid]
todo <- dl[!file.exists(file.path(TRK_DIR, paste0(tid, ".raw")))]
message(sprintf("通道：需要 %d 个，已有 %d 个，待下载 %d 个", nrow(dl), nrow(dl) - nrow(todo), nrow(todo)))
for (i in seq_len(nrow(todo))) {
  f <- file.path(TRK_DIR, paste0(todo$tid[i], ".raw")); tmp <- paste0(f, ".tmp"); ok <- FALSE
  for (k in 1:5) {
    unlink(tmp)
    ok <- tryCatch({ withCallingHandlers(download.file(paste0("https://api.vitaldb.net/", todo$tid[i]), tmp, mode = "wb", quiet = TRUE),
                                         warning = function(e) stop(conditionMessage(e))); TRUE }, error = function(e) FALSE)
    if (ok) break
    Sys.sleep(5 * k)
  }
  if (!ok) stop("下载失败（已重试 5 次）。请重新运行，已下载的会跳过。")
  file.rename(tmp, f)
}

# ---------- C. 读数 ----------
rd_file <- file.path(LOC, "bp_readings_r2.parquet")
if (!file.exists(rd_file)) {
  rd <- rbindlist(lapply(seq_len(nrow(dl)), function(i) {
    d <- suppressWarnings(fread(text = readLines(gzfile(file.path(TRK_DIR, paste0(dl$tid[i], ".raw"))), warn = FALSE)))
    if (!nrow(d)) return(NULL)
    setnames(d, c("sec", "val")); d <- d[!is.na(sec) & !is.na(val)]
    n_raw <- nrow(d)
    if (dl$tname[i] == TR["nibp"]) d <- d[c(TRUE, diff(val) != 0)]   # 每次测量一行
    d[, `:=`(caseid = dl$caseid[i], src = names(TR)[match(dl$tname[i], TR)], n_raw = n_raw)]
  }))
  write_parquet(rd, rd_file)
} else rd <- as.data.table(read_parquet(rd_file))
T0 <- as.POSIXct("2000-01-01", tz = "UTC")   # 任意起点：VitalDB 只有相对秒数
win <- pool[, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))][
  !is.na(win_start) & !is.na(win_end) & win_end > win_start]
mk_bp <- function(r) r[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE,
                           source = fifelse(src == "art", "有创动脉", "无创袖带"))]
rd_min <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
e_min <- bp_metrics(mk_bp(rd_min), win, carry = 15)
e_nat <- bp_metrics(mk_bp(rd), win, carry = 15)
e_min <- merge(e_min, win[, .(LOG_ID, win_min = as.numeric(difftime(win_end, win_start, units = "mins")))], by = "LOG_ID")
e_min[, `:=`(coverage = monitored_min / win_min, adequate = n_readings >= 10 & monitored_min / win_min >= 0.5)]

# ---------- D. 流程（实际数字） ----------
rep_ <- open_report(file.path(OUT_DIR, "U3b_vitaldb_cohort_r2.txt"))
w <- rep_$w
w("U3b VitalDB 队列流程（MOVER 五组术式）与血压暴露描述（不涉及关联）    生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"))
w("流程计数为实际数字（VitalDB 为公开数据，CC BY 4.0）；其余汇总仍按 <11 规则。")
w("白名单范围以外、但 dx 与 opname 均在白名单中的病例：", n_real(out_scope), "（应为 0，表示范围定义没有漏掉病例）")
w("通道：需要 ", n_real(nrow(dl)), " 个（ART_MBP ", n_real(sum(dl$tname == TR["art"])), "，NIBP_MBP ", n_real(sum(dl$tname == TR["nibp"])),
  "）；本次补下载 ", n_real(nrow(todo)), " 个")
has_trk <- unique(trk$caseid)
flow <- function(groups, dx_ok = "纳入", op_ok = "纳入", repeat_rule = c("exclude", "random"), drop_short_los = FALSE) {
  repeat_rule <- match.arg(repeat_rule)
  s <- list()
  add <- function(step, dd) { s[[length(s) + 1]] <<- data.table(步骤 = step, 剩余 = nrow(dd)); dd }
  d <- add("VitalDB 全部病例", cs)
  d <- add("白名单范围（General surgery × 4 类 optype；胸外科含 esoph 的病例）", d[in_scope == TRUE])
  d <- add(paste0("dx 标签 ∈ {", paste(dx_ok, collapse = "、"), "}"), d[dx_lab %in% dx_ok])
  d <- add(paste0("opname 标签 ∈ {", paste(op_ok, collapse = "、"), "}"), d[op_lab %in% op_ok])
  d <- add(paste0("术式组 ∈ {", paste(groups, collapse = "、"), "}"), d[grp %in% groups])
  d <- add("排除出院早于手术结束（数据错误）", d[!(los_d < 0) %in% TRUE])
  if (repeat_rule == "exclude") {
    rid <- d[, .N, by = subjectid][N > 1]$subjectid
    d <- add("排除在本队列中有 ≥2 例手术的患者（全部手术）", d[!subjectid %in% rid])
  } else {
    set.seed(SEED)
    d <- add("同一患者随机保留一例（种子 20261011）", d[d[, .I[if (.N == 1) 1L else sample(.N, 1)], by = subjectid]$V1])
  }
  if (drop_short_los) d <- add("排除术后住院 <1 天", d[!(los_d < 1) %in% TRUE])
  d <- add("有 ART_MBP 或 NIBP_MBP 通道", d[caseid %in% has_trk])
  d <- add("麻醉时间窗内血压合格（每分钟读数 ≥10 个，覆盖 ≥50% 麻醉时长）", d[as.character(caseid) %in% e_min[adequate == TRUE]$LOG_ID])
  S <- rbindlist(s); S[, 排除 := c(NA, -diff(剩余))]
  list(steps = S[, .(步骤, 排除 = fifelse(is.na(排除), "", n_real(排除)), 剩余 = n_real(剩余))], ids = d$caseid, d = d)
}
F_main <- flow(MAIN_GROUPS); F_all <- flow(ALL_GROUPS)
# 队列编号只存本地（vitaldb_local/，已 .gitignore），供后续 U 脚本使用
fwrite(rbind(F_main$d[, .(caseid, grp, cohort = "main")], F_all$d[, .(caseid, grp, cohort = "all")]), file.path(LOC, "cohort_r2_ids.csv"))
w("\n## 1. 主分析人群（结直肠 + 胃 + 胰腺）"); w(table_text(F_main$steps))
w("\n## 2. 全部类别（五组：结直肠、胃、胰腺、肝胆、食管）"); w(table_text(F_all$steps))
BYG <- rbind(F_all$d[, .(n = .N), by = grp][, 人群 := "全部类别"], F_main$d[, .(n = .N), by = grp][, 人群 := "主分析"])
w("\n  -- 最终人群按术式组（实际数字）"); w(table_text(dcast(BYG, grp ~ 人群, value.var = "n", fill = 0)[order(match(grp, ALL_GROUPS))]))
rp <- function(groups) { d <- cs[in_scope == TRUE & dx_lab == "纳入" & op_lab == "纳入" & grp %in% groups & !(los_d < 0) %in% TRUE]
  x <- d[, .N, by = subjectid][N > 1]; sprintf("%s 人，涉及 %s 例手术", n_real(nrow(x)), n_real(sum(x$N))) }
w("多次手术的患者：主分析 ", rp(MAIN_GROUPS), "；全部类别 ", rp(ALL_GROUPS))

SENS <- list(
  "主分析（参照）" = F_main,
  "敏感性：多次手术者随机保留一例" = flow(MAIN_GROUPS, repeat_rule = "random"),
  "敏感性：排除术后住院 <1 天" = flow(MAIN_GROUPS, drop_short_los = TRUE),
  "敏感性：dx 加入「不确定」（GIST、神经内分泌肿瘤）" = flow(MAIN_GROUPS, dx_ok = c("纳入", "不确定")),
  "敏感性：dx 加入「敏感性」（tumor / mass 及 5 条笼统诊断）" = flow(MAIN_GROUPS, dx_ok = c("纳入", "敏感性")),
  "敏感性：dx 加入「不确定」与「敏感性」" = flow(MAIN_GROUPS, dx_ok = c("纳入", "不确定", "敏感性")),
  "敏感性：opname 加入「敏感性」（胃楔形切除、小肠切除）" = flow(c(MAIN_GROUPS, "小肠"), op_ok = c("纳入", "敏感性")),
  "全部类别（五组）" = F_all)
SEN <- data.table(人群 = names(SENS), 最终例数 = n_real(vapply(SENS, function(x) length(x$ids), integer(1))))
# 全部敏感性人群的编号只存本地，供 U6 模块 B 使用
fwrite(rbindlist(lapply(seq_along(SENS), function(i) SENS[[i]]$d[, .(caseid, grp, pop = names(SENS)[i])])), file.path(LOC, "cohort_r2_sens_ids.csv"))
w("\n## 3. 敏感性人群的最终例数（步骤与主分析相同）"); w(table_text(SEN))
w("主分析最终人群中术后住院 <1 天：", n_real(sum(cs[caseid %in% F_main$ids]$los_d < 1, na.rm = TRUE)))

# ---------- E. 暴露描述（不涉及结局） ----------
desc <- function(ids, e, lab) {
  x <- e[LOG_ID %in% as.character(ids)]
  q <- function(v, d = 0) { z <- quantile(v, c(.25, .5, .75), na.rm = TRUE); sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f)"), z[2], z[1], z[3]) }
  data.table(人群 = lab, 例数 = fmt_n(nrow(x)),
             有创来源 = sprintf("%s (%s%%)", fmt_n(sum(x$bp_source == "有创动脉")), fmt_pct(sum(x$bp_source == "有创动脉"), nrow(x))),
             监测分钟_中位IQR = q(x$monitored_min), MAP中位数_中位IQR = q(x$map_median), MAP65分钟_中位IQR = q(x$min_below, 1),
             任一低于65 = sprintf("%.1f%%", 100 * mean(x$min_below > 0)), 至少15分钟 = sprintf("%.1f%%", 100 * mean(x$min_below >= 15)),
             TWA65_中位IQR = q(x$twa, 2))
}
w("\n## 4. 血压暴露的描述性分布（麻醉开始至结束；主版本 = 每分钟中位数；对照 = 原始 2 秒）")
DESC <- rbind(desc(F_main$ids, e_min, "主分析 · 每分钟"), desc(F_main$ids, e_nat, "主分析 · 原始 2 秒"),
              desc(F_all$ids, e_min, "全部类别 · 每分钟"), desc(F_all$ids, e_nat, "全部类别 · 原始 2 秒"),
              rbindlist(lapply(ALL_GROUPS, function(g) desc(F_all$d[grp == g]$caseid, e_min, paste0("全部类别 · 每分钟 · ", g)))))
w(table_text(DESC))
xm <- e_min[LOG_ID %in% as.character(F_main$ids)]
w("\n  -- 主分析（每分钟）MAP<65 累计分钟分组")
w(table_text(safe_freq(as.character(cut(xm$min_below, c(-Inf, 0, 5, 15, 30, Inf), labels = c("0", ">0–5", ">5–15", ">15–30", ">30"))))))

# ---------- F. 袖带：只保留数值改变的行——测量间隔与丢失比例 ----------
w("\n## 5. 袖带（NIBP_MBP）：只保留数值改变的行后的测量间隔，以及因相邻相同数值被合并而丢失的测量比例")
nb <- merge(rd[src == "nibp" & caseid %in% F_main$ids], pool[, .(caseid, a0 = as.numeric(anestart), a1 = as.numeric(aneend))], by = "caseid")
nb <- nb[sec >= a0 & sec <= a1][order(caseid, sec)]
nb[, g := c(diff(sec), NA) / 60, by = caseid]
nb[, dv := c(diff(val), NA), by = caseid]
iv <- nb[!is.na(g)]
T_case <- iv[, .(T = median(g)), by = caseid]                 # 每例的常见周期（相邻测量间隔的中位数）
iv <- merge(iv, T_case, by = "caseid"); iv[, r := g / T]
w("纳入的病例（主分析、有袖带通道、麻醉时间窗内 ≥2 次测量）：", fmt_n(uniqueN(iv$caseid)), "；推算的测量 ", fmt_n(nrow(nb)), " 次，相邻间隔 ", fmt_n(nrow(iv)), " 个")
qg <- quantile(iv$g, c(.05, .25, .5, .75, .95))
w(sprintf("推算的测量间隔（分钟）：P5 %.1f，P25 %.1f，中位 %.1f，P75 %.1f，P95 %.1f", qg[1], qg[2], qg[3], qg[4], qg[5]))
TT <- T_case[, .N, by = .(周期_分钟 = round(T * 2) / 2)][order(-N)]
w("每例常见周期（相邻间隔中位数，四舍五入到 0.5 分钟）的分布（前 6 位）："); w(table_text(head(TT[, .(周期_分钟, 病例数 = fmt_n(N))], 6)))
band <- function(lo, hi) mean(iv$r >= lo & iv$r < hi)
w(sprintf("间隔 / 本例周期：0.8–1.2 倍 %.1f%%；1.8–2.2 倍（疑似合并 1 次）%.1f%%；2.7–3.3 倍（疑似合并 2 次）%.1f%%；其余 %.1f%%",
          100 * band(.8, 1.2), 100 * band(1.8, 2.2), 100 * band(2.7, 3.3), 100 * (1 - band(.8, 1.2) - band(1.8, 2.2) - band(2.7, 3.3))))
lost_k <- with(iv, sum((r >= 1.8 & r < 2.2) * 1 + (r >= 2.7 & r < 3.3) * 2))
est1 <- lost_k / (nrow(nb) + lost_k)
# 方法二（与周期无关）：周期为 1 倍的相邻测量中，数值相差恰好 ±1 mmHg 的比例 /2 ≈ 数值相同的比例（差值分布在 0 附近近似平坦）
one <- iv[r >= .8 & r < 1.2 & !is.na(dv)]
p1 <- mean(abs(one$dv) == 1); p2 <- mean(abs(one$dv) == 2)
est2 <- (p1 / 2) / (1 + p1 / 2)
w(sprintf("估计的丢失比例：方法一（间隔约为周期 2 倍、3 倍的计为合并 1、2 次）%.1f%%；方法二（相邻差值 ±1 mmHg 的比例 %.1f%%、±2 mmHg 的比例 %.1f%%，按差值分布在 0 附近近似平坦，推算差值为 0 的比例约 %.1f%%）%.1f%%",
          100 * est1, 100 * p1, 100 * p2, 100 * p1 / 2, 100 * est2))
w("说明：方法一是上限（周期改变或人为暂停也会产生 2 倍间隔）；方法二是模型推算（假设差值分布在 0 附近平坦）。合并只会让一个读数代表更长时间（延续上限 15 分钟），不会改变数值。")
NB <- data.table(指标 = c("P5", "P25", "中位", "P75", "P95"), 间隔_分钟 = round(qg, 2))
fwrite(rbindlist(list(main = F_main$steps, all = F_all$steps), idcol = "cohort"), file.path(OUT_DIR, "tables", "U3b_flow.csv"))
fwrite(SEN, file.path(OUT_DIR, "tables", "U3b_sensitivity_n.csv"))
fwrite(DESC, file.path(OUT_DIR, "tables", "U3b_exposure_desc.csv"))
fwrite(NB, file.path(OUT_DIR, "tables", "U3b_nibp_interval.csv"))
rep_$close()
