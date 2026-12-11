# ============================================================
# v2.1 第一批 T4：全库扩展的可行性评估（2026-10-11；只评估，不正式提取；不涉及结局与暴露的关联）
# (a) MOVER 全库（EPIC 部分）：按 R0 规则以有创血压为来源、满足质量标准的手术数——R0 只扫描了候选队列的 flowsheet，
#     全库数字需要重新扫描 150 GB flowsheet，本脚本不提取；报告：候选队列中按 R0 规则的实际计数、全库中有动脉导管记录（LDA）
#     的手术数（替代指标）、按术式大类（关键词粗分类）；并用最小的 flowsheet 文件做一次只计数的速度测试，估算全库扫描的时间、磁盘、内存
# (b) VitalDB 全库：6,388 例中有 Solar8000/ART_MBP 通道的病例数（按 optype）；本地已下载数值轨迹的病例中按同一质量标准的计数；
#     确认本地 PhysioNet 文件是否包含全部病例的数值轨迹
# (c) 同一患者多次手术的比例；(d) 住院时长与院内死亡字段的缺失比例；(e) 日间手术或术后住院 <1 天的比例
# 输出：output_safe/U9_T4_feasibility.md（只含汇总；MOVER 计数 <11 隐藏）
# ============================================================
source("config.R")
need_pkgs(c("arrow", "dplyr"))
suppressPackageStartupMessages({ library(arrow); library(dplyr, warn.conflicts = FALSE) })
source("R_exposure_engine.R"); source("U_vitaldb_prep.R"); source("U9_tools.R")   # hide_part() 在 U9_tools.R
options(width = 220)
mdt <- function(dt) { cols <- names(dt); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                                           apply(dt, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
pct <- function(k, n) sprintf("%.1f%%", 100 * k / n)

# ================= MOVER =================
info <- unique(fread(find_file("patient_information"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE,
                     select = c("LOG_ID", "MRN", "HOSP_ADMSN_TIME", "HOSP_DISCH_TIME", "LOS", "DISCH_DISP", "PATIENT_CLASS_NM", "PRIMARY_PROCEDURE_NM",
                                "IN_OR_DTTM", "OUT_OR_DTTM")), by = "LOG_ID")
N_M <- nrow(info)
# 术式大类：消化道大手术沿用 02_feasibility.R 的名称规则；其余为关键词粗分类（未经人工核对，只用于估算规模）
pn <- tolower(info$PRIMARY_PROCEDURE_NM)
gi <- list("消化道：食管" = "esophagectomy|esophagogastrectomy|ivor lewis|mckeown", "消化道：胃" = "gastrectomy",
           "消化道：胰腺" = "pancreaticoduodenectomy|whipple|pancreatectomy",
           "消化道：肝胆" = "hepatectomy|hepatic lobectomy|liver resection|radical cholecystectomy|bile duct excision",
           "消化道：结直肠" = "colectomy|sigmoidectomy|low anterior|abdominoperineal|proctectomy|proctocolectomy|rectal resection|resection, (colon|rectum|rectosigmoid)")
gi_excl <- "sleeve|bariatric|gastric bypass|roux-en-y gastric|closure, (ileostomy|colostomy)|takedown"
other <- list("心脏" = "cabg|coronary artery bypass|valve|cardiac|maze|ventricular assist|heart transplant",
              "胸科" = "lobectomy|pneumonectomy|thoracotomy|thoracoscop|segmentectomy|wedge resection, lung",
              "血管" = "aneurysm|endarterectomy|aorto|femoral-popliteal|fem-pop|bypass, (femoral|popliteal)|evar|tevar",
              "神经外科与脊柱" = "craniotomy|craniectomy|laminectomy|discectomy|spinal fusion|fusion, spine|spine",
              "移植（非心脏）" = "transplant",
              "泌尿与妇科大手术" = "nephrectomy|prostatectomy|cystectomy|hysterectomy|oophorectomy",
              "骨科关节" = "arthroplasty|hip replacement|knee replacement")
info[, cat := NA_character_]
for (g in names(gi)) info[is.na(cat) & grepl(gi[[g]], pn) & !grepl(gi_excl, pn), cat := g]
for (g in names(other)) info[is.na(cat) & grepl(other[[g]], pn), cat := g]
info[is.na(cat), cat := "其他（未归类）"]
lda <- fread(find_file("patient_lda"), colClasses = "character", select = c("LOG_ID", "Line_Group_Name"), showProgress = FALSE)
art_ids <- unique(lda[Line_Group_Name == "ART Line"]$LOG_ID)
info[, art_lda := LOG_ID %in% art_ids]
CATS <- c(names(gi), names(other), "其他（未归类）")
TA <- info[, .(手术数 = .N, 有动脉导管LDA记录 = sum(art_lda)), by = cat][match(CATS, cat)]
TA[is.na(手术数), `:=`(手术数 = 0L, 有动脉导管LDA记录 = 0L)]
TA <- data.table(术式大类 = CATS, 手术数 = hide_part(TA$手术数), 有动脉导管LDA记录 = hide_part(TA$有动脉导管LDA记录),
                 比例 = ifelse(TA$有动脉导管LDA记录 < MIN_CELL | TA$手术数 - TA$有动脉导管LDA记录 < MIN_CELL, "—", pct(TA$有动脉导管LDA记录, TA$手术数)))
TA <- rbind(TA, data.table(术式大类 = "合计", 手术数 = format(N_M, big.mark = ","), 有动脉导管LDA记录 = format(sum(info$art_lda), big.mark = ","), 比例 = pct(sum(info$art_lda), N_M)))
# 候选队列中按 R0 规则的实际计数（03 的 exposure_ioh.csv：来源与质量标准；只读汇总）
ex <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), colClasses = list(character = "LOG_ID"), select = c("LOG_ID", "bp_source", "adequate"))
cc <- fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character", select = c("LOG_ID", "proc_group"))
cc <- merge(unique(cc, by = "LOG_ID"), ex, by = "LOG_ID", all.x = TRUE)
cc[, ok := !is.na(adequate) & adequate %in% c(TRUE, "TRUE")]
cc[, art_lda := LOG_ID %in% art_ids]
GRP <- c("结直肠", "胰腺", "胃", "食管", "肝胆")
TC <- rbindlist(lapply(GRP, function(g) { d <- cc[proc_group == g]
  data.table(术式 = g, 候选手术 = nrow(d), 满足质量标准 = sum(d$ok), 其中有创来源 = sum(d$ok & d$bp_source == "有创动脉"), 有动脉导管LDA记录 = sum(d$art_lda)) }))
TCs <- TC[, lapply(.SD, hide_part), .SDcols = -"术式"][, 术式 := TC$术式]
setcolorder(TCs, "术式")
TCs <- rbind(TCs, data.table(术式 = "合计", 候选手术 = format(sum(TC$候选手术), big.mark = ","), 满足质量标准 = format(sum(TC$满足质量标准), big.mark = ","),
                             其中有创来源 = format(sum(TC$其中有创来源), big.mark = ","), 有动脉导管LDA记录 = format(sum(TC$有动脉导管LDA记录), big.mark = ",")))
# 替代指标（LDA）与 R0 规则在候选队列中的一致性
okc <- cc[ok == TRUE]
lda_agree <- c(both = sum(okc$art_lda & okc$bp_source == "有创动脉"), lda_only = sum(okc$art_lda & okc$bp_source != "有创动脉"),
               r0_only = sum(!okc$art_lda & okc$bp_source == "有创动脉"), neither = sum(!okc$art_lda & okc$bp_source != "有创动脉"))

# 速度测试：最小的 flowsheet 文件（part3），只计数、不保存任何行
fs <- list_data_files(); fs <- fs[grepl("flowsheet", basename(fs))]
fsz <- file.size(fs); f_small <- fs[which.min(abs(fsz - median(fsz)))]   # 大小居中的典型文件（最小的 part3 不含任何血压记录，不能代表）
need_types <- arrow::schema(LOG_ID = utf8(), MRN = utf8(), FLO_NAME = utf8(), FLO_DISPLAY_NAME = utf8(),
                            RECORD_TYPE = utf8(), RECORDED_TIME = utf8(), MEAS_VALUE = utf8(), UNITS = utf8())
invisible(gc(reset = TRUE)); pool <- arrow::default_memory_pool()
t0 <- Sys.time()
# arrow 25：首列表头为空（fread 读作 V1），空列名会使筛选报错，因此给出完整的 9 列模式并跳过表头行
full_schema <- arrow::schema(V1 = utf8(), LOG_ID = utf8(), MRN = utf8(), FLO_NAME = utf8(), FLO_DISPLAY_NAME = utf8(),
                             RECORD_TYPE = utf8(), RECORDED_TIME = utf8(), MEAS_VALUE = utf8(), UNITS = utf8())
stopifnot(identical(names(fread(f_small, nrows = 0)), names(full_schema)))
bench <- open_dataset(f_small, format = "csv", schema = full_schema,
                      read_options = csv_read_options(block_size = 4L * 1024L * 1024L, skip_rows = 1L, column_names = names(full_schema))) |>
  filter(grepl("MAP|BP", FLO_DISPLAY_NAME)) |> mutate(art_intra = RECORD_TYPE == "INTRA-OP" & grepl("ART|A-line", FLO_DISPLAY_NAME)) |>
  group_by(LOG_ID) |> summarise(n_bp = n(), n = sum(art_intra)) |> collect()   # 每台手术的计数（只在内存中汇总，不保存）
secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
r_mem <- sum(gc()[, ncol(gc())])                         # R 的 max used（Mb，gc() 的最后一列）
a_mem <- pool$max_memory / 1e6
bench_rows <- sum(bench$n); bench_bp <- sum(bench$n_bp); bench_ids <- sum(bench$n > 0); bench_ids10 <- sum(bench$n >= 10); rm(bench)
gb_small <- file.size(f_small) / 1e9; gb_all <- sum(fsz) / 1e9
# R0 已提取部分的存储密度（每行字节）：flow_bp_parts 的大小与行数（行数取自 03 报告）
parts <- list.files(file.path(LOCAL_DIR, "flow_bp_parts"), "\\.parquet$", full.names = TRUE)
parts_mb <- sum(file.size(parts)) / 1e6
r0_rows <- 1391958                                         # output_safe/03_exposure_summary.txt「筛出的血压相关记录行数」
bytes_row <- parts_mb * 1e6 / r0_rows
est_rows <- bench_rows / gb_small * gb_all

# (c)(d)(e) MOVER
info[, `:=`(disch = parse_dt(HOSP_DISCH_TIME), out_or = parse_dt(OUT_OR_DTTM), adm = parse_dt(HOSP_ADMSN_TIME))]
info[, post_los_d := as.numeric(difftime(disch, out_or, units = "days"))]
mrn_n <- info[, .N, by = MRN]
MV <- list(
  pat = nrow(mrn_n), multi_pat = sum(mrn_n$N >= 2), multi_surg = sum(mrn_n[N >= 2]$N),
  miss = c(入院时间 = mean(is.na(info$adm)), 出院时间 = mean(is.na(info$disch)), 出手术室时间 = mean(is.na(info$out_or)),
           `LOS 字段` = mean(is.na(info$LOS)), `术后住院时长（可计算）` = mean(is.na(info$post_los_d)), `出院去向（含 Expired）` = mean(is.na(info$DISCH_DISP))),
  outpt = sum(info$PATIENT_CLASS_NM == "Hospital Outpatient Surgery", na.rm = TRUE),
  los1 = sum(info$post_los_d < 1, na.rm = TRUE), los_ok = sum(!is.na(info$post_los_d)),
  either = sum(info$PATIENT_CLASS_NM %in% "Hospital Outpatient Surgery" | (info$post_los_d < 1 & !is.na(info$post_los_d))))

# ================= VitalDB =================
cs <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), na.strings = NA_STRINGS)
N_V <- nrow(cs)
trk <- suppressWarnings(fread(text = readLines(gzfile(file.path(VITALDB_DIR, "trks_raw")), warn = FALSE)))
art_cases <- unique(trk[tname == "Solar8000/ART_MBP"]$caseid); nibp_cases <- unique(trk[tname == "Solar8000/NIBP_MBP"]$caseid)
cs[, `:=`(has_art = caseid %in% art_cases, has_nibp = caseid %in% nibp_cases)]
# 本地已有数值轨迹的病例（bp_readings_r2：U3b 下载的候选病例）中，按 R0 规则（来源选择、≥10 个读数且覆盖 ≥50% 麻醉时长）的计数
rd <- as.data.table(read_parquet(file.path("vitaldb_local", "bp_readings_r2.parquet")))
loc_ids <- unique(rd$caseid)
T0 <- as.POSIXct("2000-01-01", tz = "UTC")
win <- cs[caseid %in% loc_ids, .(LOG_ID = as.character(caseid), win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend))][!is.na(win_start) & !is.na(win_end) & win_end > win_start]
rdm <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]
eL <- bp_metrics(rdm[, .(LOG_ID = as.character(caseid), t = T0 + sec, map = as.numeric(val), is_map = TRUE, source = fifelse(src == "art", "有创动脉", "无创袖带"))], win, carry = 15)
eL <- merge(eL, win[, .(LOG_ID, dur = as.numeric(difftime(win_end, win_start, units = "mins")))], by = "LOG_ID")
eL[, ok := n_readings >= 10 & monitored_min >= 0.5 * dur]
cs[, `:=`(local = caseid %in% loc_ids, loc_art_ok = caseid %in% as.integer(eL[ok & bp_source == "有创动脉"]$LOG_ID))]
OPT <- sort(unique(cs$optype))
fmtv <- function(k) ifelse(k > 0 & k < MIN_CELL, "<11", format(k, big.mark = ",", trim = TRUE))
TB <- rbindlist(lapply(OPT, function(o) { d <- cs[optype == o]
  data.table(optype = o, 病例数 = nrow(d), 有ART_MBP通道 = sum(d$has_art), 有NIBP_MBP通道 = sum(d$has_nibp), 本地有数值轨迹 = sum(d$local), 本地_有创来源且满足质量标准 = sum(d$loc_art_ok)) }))
TB <- TB[order(-病例数)]
TBs <- cbind(TB[, .(optype)], TB[, lapply(.SD, fmtv), .SDcols = -"optype"])
TBs <- rbind(TBs, data.table(optype = "合计", 病例数 = format(N_V, big.mark = ","), 有ART_MBP通道 = format(sum(cs$has_art), big.mark = ","),
                             有NIBP_MBP通道 = format(sum(cs$has_nibp), big.mark = ","), 本地有数值轨迹 = format(sum(cs$local), big.mark = ","),
                             本地_有创来源且满足质量标准 = format(sum(cs$loc_art_ok), big.mark = ",")))
vfiles <- list.files(VITALDB_DIR)
subj <- cs[, .N, by = subjectid]
cs[, post_los_d := (as.numeric(dis) - as.numeric(opend)) / 86400]
VV <- list(pat = nrow(subj), multi_pat = sum(subj$N >= 2), multi_surg = sum(subj[N >= 2]$N),
  miss = c(`adm（入院）` = mean(is.na(cs$adm)), `dis（出院）` = mean(is.na(cs$dis)), `opend（手术结束）` = mean(is.na(cs$opend)),
           `术后住院时长（可计算）` = mean(is.na(cs$post_los_d)), death_inhosp = mean(is.na(cs$death_inhosp))),
  los1 = sum(cs$post_los_d < 1, na.rm = TRUE), los_ok = sum(!is.na(cs$post_los_d)))
# 下载量估计：U2 报告的 ART_MBP 每例中位 19.3 KB（候选 849 例合计 16.0 MB）
need_dl <- sum(cs$has_art & !cs$local)

# ================= 报告 =================
missf <- function(x) sprintf("%.2f%%", 100 * x)
md <- c("# U9 T4：全库扩展的可行性评估（v2.1 第一批；只评估，不正式提取）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U9_T4_feasibility.R`"), "",
  "本报告只含汇总计数与比例；没有提取任何新的血压数据，没有涉及结局与暴露的关联。MOVER 计数 <11 显示为「<11」（有合计的一组计数中，若只隐藏了一个格子或被隐藏格子的合计 <11，再依次隐藏其余最小的格子，防止由合计相减得出）。VitalDB 的流程以外汇总同样按 <11 显示（UPGRADE_RULES）。", "",
  "## (a) MOVER 全库（EPIC 部分）", "",
  sprintf("EPIC 部分共 %s 台手术（LOG_ID 去重）。", format(N_M, big.mark = ",")), "",
  "**按 R0 规则的「有创来源且满足质量标准」只能在扫描 flowsheet 之后计算。** R0 只扫描了候选队列（823 台）的 flowsheet，全库的这一数字本批没有计算（按要求不提取）。下面给出两类已有信息：", "",
  "### (a1) 候选队列中按 R0 规则的实际计数（03 已提取的数据）", "", mdt(TCs), "",
  do.call(sprintf, c(list("替代指标与 R0 规则的一致性（候选队列中满足质量标准的手术，合计 %s 台）：两者都判为有创 %s；只有 LDA 动脉导管记录 %s；只有 R0 判为有创 %s；两者都不是 %s。**LDA 记录严重漏记**：R0 判为有创的手术中只有很少一部分有 LDA 动脉导管记录，所以下面 (a2) 的全库 LDA 计数会大大低估有创监测的手术数，只能作为下限参考。"),
          format(sum(lda_agree), big.mark = ","), as.list(hide_part(lda_agree)))), "",
  "### (a2) 全库：有动脉导管 LDA 记录的手术（替代指标），按术式大类", "",
  "LDA（lines/drains/airways）表中 Line_Group_Name 为「ART Line」的记录。它只说明本次就诊有动脉导管记录，不等于术中有 ≥10 个有创读数、覆盖 ≥50%；上面 (a1) 给出了它与 R0 规则的一致程度。术式大类：消化道 5 组沿用 02_feasibility.R 的名称规则，其余为关键词粗分类（未经人工核对，只用于估算规模）。", "",
  mdt(TA), "",
  "### (a3) 重新扫描 flowsheet 的资源估算", "",
  sprintf("- flowsheet：%d 个文件，共 %.1f GB（最大的 part1 %.1f GB）。", length(fs), gb_all, max(fsz) / 1e9),
  sprintf("- 速度测试（本次运行，只计数、不保存行）：大小居中的典型文件 `%s`（%.2f GB；最小的 part3 不含任何血压记录，不能代表），用与 R0 相同的 arrow 逐块读取，按 LOG_ID 计数名称含 MAP 或 BP 的全部记录，以及其中术中（INTRA-OP）、名称含 ART 或 A-line 的记录。用时 %.0f 秒（%.1f 秒/GB）；MAP/BP 记录 %s 行；术中有创 %s 行，涉及 %s 台手术，其中 ≥10 行的 %s 台（只是这一个文件中的计数，同一手术的记录可能分布在多个文件中）。",
          basename(f_small), gb_small, secs, secs / gb_small, format(bench_bp, big.mark = ","), format(bench_rows, big.mark = ","), fmt_n(bench_ids), fmt_n(bench_ids10)),
  sprintf("- **时间**：按同样速度线性外推，扫描全部 %.0f GB 约 %.0f 分钟（part1 单个文件约 %.0f 分钟）。注意：速度测试可能受操作系统文件缓存影响而偏快——本次会话中一次诊断计数首次读取同样大小的 part5（5.87 GB）用了 29 秒（约 5 秒/GB），按这一冷读速度全库约 %.0f 分钟。再加上写出 parquet、解析时间与计算暴露，保守估计全库重新提取在 1 小时以内到数小时之间，可逐文件断点续跑（R0 的做法）。",
          gb_all, secs / gb_small * gb_all / 60, secs / gb_small * max(fsz) / 1e9 / 60, 5 * gb_all / 60),
  sprintf("- **磁盘**：R0 提取的候选队列血压行（%s 行，含术前、术中、术后及袖带）存为 parquet 共 %.1f MB，约 %.0f 字节/行。按速度测试的行密度外推到全部 %.0f GB：术中有创 MAP/BP 约 %s 行（约 %.0f MB）；按 R0 的做法保留全部 MAP/BP 记录（以便按 R0 规则选来源）约 %s 行（约 %.0f MB）。临时空间需求小（逐文件写出）。",
          format(r0_rows, big.mark = ","), parts_mb, bytes_row, gb_all, format(round(est_rows, -3), big.mark = ","), est_rows * bytes_row / 1e6,
          format(round(bench_bp / gb_small * gb_all, -3), big.mark = ","), bench_bp / gb_small * gb_all * bytes_row / 1e6),
  sprintf("- **内存**：速度测试中 R 的峰值约 %.0f MB，arrow 内存池峰值约 %.0f MB（逐块读取，与文件大小基本无关）。按 R0 规则计算暴露时需把读数读入内存：全部 MAP/BP 记录约 %.1f GB（按每行约 120 字节的 data.table 粗估），可按 LOG_ID 分批计算以降低峰值。",
          r_mem, a_mem, bench_bp / gb_small * gb_all * 120 / 1e9),
  "- 速度测试的线性外推假设各文件的行密度与读取速度相近；part1 的结构可能不同，实际时间可能偏离。", "",
  "## (b) VitalDB 全库", "",
  sprintf("**本地 PhysioNet 文件**：`%s` 中只有 %s。这些都是临床信息、化验与通道名称表，**不包含任何病例的数值轨迹**。PhysioNet 版的数值与波形数据在完整压缩包（94.2 GB，含 .vital 文件）中，没有下载。另有 `trks_raw`（api.vitaldb.net 的通道列表，13.9 MB）记录每例有哪些通道。",
          VITALDB_DIR, paste(vfiles, collapse = "、")),
  sprintf("本地的数值轨迹只有 U3/U3b 从 api.vitaldb.net 下载的候选病例的 ART_MBP 与 NIBP_MBP（%s 例，存于 vitaldb_local/）。因此「满足质量标准」只能在这些病例中计算；其余有 ART_MBP 通道的 %s 例需要先下载（按 U2 的每例中位 19.3 KB 估计，约 %.0f MB，每例一个文件）。",
          format(length(loc_ids), big.mark = ","), format(need_dl, big.mark = ","), need_dl * 19.3 / 1000), "",
  mdt(TBs), "",
  "「本地_有创来源且满足质量标准」：本地有轨迹的病例中，按 R0 规则（有创读数 ≥10 则整台用有创；读数为每分钟中位数）选为有创来源，且 ≥10 个读数、覆盖 ≥50% 麻醉时长。有通道不等于满足质量标准。", "",
  "## (c) 同一患者有多次手术的比例", "",
  mdt(data.table(数据库 = c("MOVER（EPIC）", "VitalDB"), 手术数 = format(c(N_M, N_V), big.mark = ","), 患者数 = format(c(MV$pat, VV$pat), big.mark = ","),
                 有多次手术的患者 = c(pct(MV$multi_pat, MV$pat), pct(VV$multi_pat, VV$pat)),
                 这些患者的手术占全部手术 = c(pct(MV$multi_surg, N_M), pct(VV$multi_surg, N_V)))), "",
  "MOVER 按 MRN、VitalDB 按 subjectid 计。", "",
  "## (d) 住院时长与院内死亡字段的缺失比例", "",
  mdt(rbind(data.table(数据库 = "MOVER（EPIC）", 字段 = names(MV$miss), 缺失比例 = missf(MV$miss)),
            data.table(数据库 = "VitalDB", 字段 = names(VV$miss), 缺失比例 = missf(VV$miss)))), "",
  "MOVER 的时间字段按 `parse_dt()` 解析，解析失败也计为缺失；院内死亡由出院去向（Expired）判断。VitalDB 的院内死亡为 death_inhosp。", "",
  "## (e) 日间手术或术后住院 <1 天", "",
  mdt(data.table(数据库 = c("MOVER（EPIC）", "MOVER（EPIC）", "MOVER（EPIC）", "VitalDB"),
                 指标 = c("PATIENT_CLASS_NM 为「Hospital Outpatient Surgery」", "术后住院 <1 天（出院 − 出手术室，可计算者）", "两者之一（占全部手术）", "术后住院 <1 天（dis − opend，可计算者）"),
                 比例 = c(pct(MV$outpt, N_M), pct(MV$los1, MV$los_ok), pct(MV$either, N_M), pct(VV$los1, VV$los_ok)))), "",
  "VitalDB 没有门诊 / 日间手术标记，只能用术后住院时长。", "",
  "## 小结", "",
  "- MOVER 全库：按 R0 规则的有创来源计数需要重新扫描全部 flowsheet（估算见 (a3)，资源需求不大）；LDA 动脉导管记录严重漏记（候选队列中 R0 判为有创的手术大多没有 LDA 记录），只能作为下限，不能代替扫描。",
  "- VitalDB 全库：有 ART_MBP 通道的病例数已知；质量标准需要先下载其余病例的 ART_MBP 数值通道（或 PhysioNet 完整包）。",
  "- 两库的多次手术、字段缺失与日间手术比例见 (c)–(e)。是否进行全库扩展需要你决定。")
writeLines(md, file.path(OUT_DIR, "U9_T4_feasibility.md"))
message("完成：output_safe/U9_T4_feasibility.md")
