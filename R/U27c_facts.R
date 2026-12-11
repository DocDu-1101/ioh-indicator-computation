# ============================================================
# U27c（作者指令 2026-10-22 11:10）：方案定稿所需的代码事实——只引用代码与已有输出，并数成员身份 → output_safe/U27c_code_facts.md
#   一 重叠人数：并入 R/U27c_overlap.R 的输出（output_safe/U27c_overlap.md），另引用 N1、N2、N3 的脚本与报告原文
#   二 R0 引擎；三 模块 A 的 D3；四 VitalDB 暴露；五 R0 结局的实现——一律引用「文件名、行号、原文」（脚本读取源文件的这些行，并核对每段含有预期的语句，对不上即停止）
#   第二部分另在 R0（730 台）中数：时间戳格式（数字一律换成 9 后的「形状」）、动脉记录的条数与时刻数、同一时刻多条记录——只数条数，不计算任何 MAP 阈值
#   第五部分在 R0 中数结局实现涉及的几种情况（R0 的结局早已分析过，作者指令允许报告）：须设置 U_REAL_OUTCOME=YES_AFTER_OSF_V2（只在运行命令的进程中设置）
# 不读、不算、不连接人群 C 的任何结局；不计算任何低血压分钟数、BP-03 状态或标记比例。计数 1–10 写 <11，0 写 0
# ============================================================
if (!identical(Sys.getenv("U_REAL_OUTCOME"), "YES_AFTER_OSF_V2")) stop("已拦截：未设置读取真实结局的口令（第五部分要数 R0 的结局）")
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
suppressPackageStartupMessages(library(arrow))
say <- function(...) message(format(Sys.time(), "%H:%M:%S "), ...)
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
fn <- function(n) vapply(n, function(x) if (is.na(x)) "NA" else if (x == 0) "0" else fmt_n(x), "")
NS <- "C:/mover/N1_timing_feasibility/"
# 原文引用：读取 f 的第 a–b 行；每个 must 必须在这几行中出现（固定字符串），否则停止
Q <- function(f, a, b, must, lang = "r") { x <- readLines(f, encoding = "UTF-8", warn = FALSE); seg <- x[a:b]
  miss <- must[!vapply(must, function(p) any(grepl(p, seg, fixed = TRUE)), TRUE)]
  if (length(miss)) stop("引用的行号对不上：", f, " 第 ", a, "–", b, " 行没有：", paste(miss, collapse = " | "))
  c(sprintf("`%s` 第 %d–%d 行（原文）：", sub(NS, "C:/mover/N1_timing_feasibility/", f, fixed = TRUE), a, b), "", paste0("```", lang), sprintf("%4d | %s", a:b, seg), "```", "") }

# ---------- R0 的 730 台（与 U12_lib.R::pop_R0 相同的完整病例规则；不读低血压列） ----------
cand_r0 <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
aR <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "age", "female", "asa", "proc_group", "mis", "case_min", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia",
                                                                 "death", "post_los", "los_grp", "los_p75", "los_prolonged", "primary", "nonhome"), colClasses = list(character = "LOG_ID"))
n_ad <- nrow(aR); aR <- aR[LOG_ID %in% cand_r0$LOG_ID]
aR[, `:=`(asa3 = asa3_of(asa), proc = factor(proc_group, levels = names(GRP_LAB)), log_dur = log(case_min))]
r0 <- aR[complete.cases(aR[, COV_FULL, with = FALSE])]; stopifnot(nrow(r0) == 730)
info <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM", "AN_START_DATETIME", "AN_STOP_DATETIME", "HOSP_DISCH_TIME", "DISCH_DISP"),
                     colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% r0$LOG_ID]
info[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"), an_s = parse_dt(AN_START_DATETIME, "AN_START_DATETIME"),
            an_e = parse_dt(AN_STOP_DATETIME, "AN_STOP_DATETIME"))]
info[, win_start := fifelse(!is.na(in_or) & !is.na(out_or), in_or, an_s)][, win_end := fifelse(!is.na(in_or) & !is.na(out_or), out_or, an_e)]       # 03 第 125–126 行
info[!is.na(win_start) & !is.na(win_end) & win_end <= win_start, c("win_start", "win_end") := .(NA, NA)]

# ---------- 第二部分：R0 的数据事实（只数条数） ----------
say("R0 血压行")
raw <- rbindlist(lapply(list.files(file.path(LOCAL_DIR, "flow_bp_parts"), "\\.parquet$", full.names = TRUE), function(p) as.data.table(read_parquet(p))), fill = TRUE)[LOG_ID %in% r0$LOG_ID]
shape <- raw[, .N, by = .(形状 = gsub("[0-9]", "9", RECORDED_TIME))][order(-N)]
bp <- prep_bp_rows(raw); rm(raw)                                                    # 与 03 第 135–145、115 行相同（R_exposure_engine.R 第 46–56 行）
b <- merge(bp[map >= 20 & map <= 200], info[!is.na(win_start), .(LOG_ID, win_start, win_end)], by = "LOG_ID")[t >= win_start & t <= win_end]
sec_nz <- sum(as.numeric(b$t) %% 60 != 0)                                           # 秒不为 0 的记录
same_min <- b[, .(k = uniqueN(t)), by = .(LOG_ID, source, mn = floor(as.numeric(t) / 60))][k > 1, .N]
art <- b[source == "有创动脉"]
na <- art[, .(rows = .N, ts = uniqueN(t)), by = LOG_ID]
both_ts <- art[, .(m = any(is_map), p = any(!is_map)), by = .(LOG_ID, t)]
src10 <- na[rows >= 10]$LOG_ID
flip <- na[rows >= 10 & ts < 10, .N]
art_nm <- art[, .(记录 = .N, 手术 = uniqueN(LOG_ID)), by = .(FLO_DISPLAY_NAME, 类型 = fifelse(is_map, "MAP 记录", "收缩压/舒张压记录"))][order(-记录)]
cuff_nm <- b[source == "无创袖带", .(记录 = .N, 手术 = uniqueN(LOG_ID)), by = .(FLO_DISPLAY_NAME, 类型 = fifelse(is_map, "MAP 记录", "收缩压/舒张压记录"))][order(-记录)]
sel <- b[(LOG_ID %in% src10 & source == "有创动脉") | (!LOG_ID %in% src10 & source == "无创袖带")]  # 03 第 159 行的选择
sel[, keep := is_map == max(is_map), by = .(LOG_ID, t)]; kept <- sel[keep == TRUE]
multi <- kept[, .N, by = .(LOG_ID, t)][N > 1]
F2 <- data.table(项目 = c("R0 手术（时间窗同 03）", "时间窗内有效（20–200 mmHg）的血压记录", "RECORDED_TIME 秒不为 0 的有效记录",
                          "同一手术、同一来源、同一分钟内有两个以上不同时刻", "有创记录（行）", "有创记录的不同时刻",
                          "有创时刻中同时有 MAP 记录与收缩压/舒张压记录的（这类时刻在条数中算两条）",
                          "有创记录 ≥10 条的手术（= 以有创为数据源，03 的规则）", "若改按「有创不同时刻 ≥10」计", "两种计法不一致的手术（记录 ≥10 而时刻 <10）",
                          "选定来源后，同一时刻在「直接 MAP 优先」之后仍有两条以上记录的时刻（取中位数）", "涉及的手术"),
                 计数 = c(fn(730), fn(nrow(b)), fn(sec_nz), fn(same_min), fn(nrow(art)), fn(nrow(both_ts)), fn(sum(both_ts$m & both_ts$p)),
                          fn(length(src10)), fn(sum(na$ts >= 10)), fn(flip), fn(nrow(multi)), fn(uniqueN(multi$LOG_ID))))
src_chk <- length(src10) == 320

# ---------- 第五部分：R0 结局实现涉及的情况（R0，730 台） ----------
say("R0 结局")
o <- merge(r0[, .(LOG_ID, death, post_los, los_grp, los_p75, los_prolonged, primary, nonhome)], info[, .(LOG_ID, out_or, HOSP_DISCH_TIME, DISCH_DISP)], by = "LOG_ID")
o[, disch := parse_dt(HOSP_DISCH_TIME, "HOSP_DISCH_TIME")][, raw_los := as.numeric(difftime(disch, out_or, units = "days"))]
p75 <- o[!is.na(post_los), .(n = .N, 其中院内死亡 = sum(death == 1), P75_type7 = quantile(post_los, .75, names = FALSE, type = 7), 已保存 = los_p75[1]), by = los_grp]
p75_ok <- max(abs(p75$P75_type7 - p75$已保存)) < 1e-12
F5 <- data.table(情况 = c("R0 手术", "院内死亡（DISCH_DISP = Expired）", "其中术后住院天数可算、因而参与 P75 计算的", "出院时间缺失（住院天数算不出来）",
                           "出院早于出手术室（住院天数设为缺失）", "术后住院天数缺失（合计）", "出院去向缺失（全部）", "出院去向缺失（存活者）",
                           "非回家出院为缺失（= 死亡 + 存活者中去向缺失）", "主要结局 O1 为缺失", "参与 P75 计算的手术（术后住院天数非缺失）"),
                 台数 = c(fn(730), fn(sum(o$death == 1)), fn(sum(o$death == 1 & !is.na(o$post_los))), fn(sum(is.na(o$disch))), fn(sum(o$raw_los < 0, na.rm = TRUE)),
                          fn(sum(is.na(o$post_los))), fn(sum(is.na(o$DISCH_DISP))), fn(sum(is.na(o$DISCH_DISP) & o$death == 0)), fn(sum(is.na(o$nonhome))),
                          fn(sum(is.na(o$primary))), fn(sum(!is.na(o$post_los)))))
p75t <- p75[, .(手术类型 = los_grp, `参与计算（台）` = fn(n), 其中院内死亡 = fn(其中院内死亡), `P75（天；type 7 重算）` = sprintf("%.2f", P75_type7), `与 analysis_data 已保存值相同` = fifelse(abs(P75_type7 - 已保存) < 1e-12, "是", "否"))]

# ---------- 报告 ----------
say("写报告")
ov <- file.path(OUT_DIR, "U27c_overlap.md"); stopifnot(file.exists(ov))
L <- c("# U27c：方案定稿所需的代码事实与重叠人数", "",
  sprintf("生成时间：%s　　脚本：`R/U27c_overlap.R`（第一部分计数）、`R/U27c_facts.R`（其余）。作者指令 2026-10-22 11:10。", format(Sys.time(), "%Y-%m-%d %H:%M")),
  "本批只引用代码与已有输出，并数成员身份。所有原文引用由脚本直接读取源文件的指定行，并核对每段含有预期的语句（对不上即停止），所以行号与原文一致。没有读取、计算或连接人群 C 的任何结局；没有计算任何低血压分钟数、BP-03 状态或标记比例。计数 1–10 写 <11，0 写 0。", "",
  readLines(ov, encoding = "UTF-8"),
  "### N1、N2 汇总过哪些结局；有没有按时段或场景拆分", "",
  "**N1 汇总过的结局**（报告 C 节；三个队列各自整体，手术名称与诊断都符合者）：住院天数（LOS）缺失、出院去向缺失、院内死亡（DISCH_DISP = Expired）、OUT_OR 与 HOSP_DISCH 都有钟点、ICU_ADMIN_FLAG = Yes、麻醉事件（patient_post_op_complications 非 None）、同次住院再次手术；另有术后 7 天内化验、术中血压与其他术中照护记录的**覆盖率**（C5–C9，有无记录，不是取值）。",
  Q(paste0(NS, "N1_timing_feasibility.md"), 424, 432, c("只报整体，不按时段分组", "院内死亡_Expired", "同次住院再次手术"), "text"),
  "**N2 汇总过的结局**（报告第 4.5 节与附表 R6；D1 ∪ D3 整体）：住院天数缺失、院内死亡（166 人／192 台）、非回家出院（1,769 人／1,938 台）、出院去向缺失，以及出院去向各取值的台数（R6）；另有术后 7 天内肌酐等的**覆盖率**。",
  Q(paste0(NS, "N2_offhours_feasibility.md"), 154, 177, c("## 4. 数据覆盖（D1 ∪ D3 整体，不按时段）", "166 人 ／ 192 台", "1,769 人 ／ 1,938 台"), "text"),
  Q(paste0(NS, "N2_offhours_feasibility.md"), 551, 551, "### R6. 出院去向（DISCH_DISP）的归类（D1 ∪ D3）", "text"),
  "**有没有按时段或场景拆分任何结局或术中指标：没有。** 核对了两份报告的全部章节：",
  "- 按时段（钟点、星期）的表只有台数：N1 的 A2–A3（全库按 PATIENT_CLASS_NM 的台数）、B6（三个队列各时段的台数）；N2 的第 3 节（3.1–3.6，各人群、外科类别 × 时段的台数与手术名称）。",
  "- 结局与术中数据的覆盖只在整体层面：N1 按三个队列（阑尾、胆囊、肠梗阻相关——这是三个病种队列，不是时段或场景），C 节标题写明「只报整体，不按时段分组」；N2 只对 D1 ∪ D3 整体，第 4 节标题写明「D1 ∪ D3 整体，不按时段」。N2 没有按 D1、D2、D3 或外科类别拆分任何结局。",
  "- 脚本开头的规则也写明了这一点：", "",
  Q(paste0(NS, "N1_timing_feasibility.R"), 3, 5, "不按时段或星期报告任何结局或术中指标"),
  Q(paste0(NS, "N2_offhours_feasibility.R"), 3, 5, "不按时段报告任何结局或术中指标的取值（按时段只报台数）"),
  Q(paste0(NS, "N2_offhours_feasibility.md"), 56, 63, c("## 3. 按时段的台数（只报台数", "| 人群 | 台数 | 病人数 |"), "text"),
  Q(paste0(NS, "N1_timing_feasibility.md"), 413, 419, c("### B6. 按星期或时段的台数（只报台数）"), "text"),
  "- N3 不碰任何结局（脚本第 5 行），人群就是 N2 的基础人群（第 6 行）；N4 的结局只在探索半数中按时段分析，N5 只在封存半数的 D 级择期手术中打开了再次手术与非回家出院（见 N4、N5 的报告与 tag）。", "",
  Q(paste0(NS, "N3_urgency_hours.R"), 5, 6, c("低血压、升压药、住院天数、死亡等一律不碰", "人群：N2 的基础人群")),
  "**重建人群时照搬的代码**（行号为原脚本）：", "",
  Q(paste0(NS, "N1_timing_feasibility.R"), 104, 109, c("ad <- info[!is.na(age) & age >= 18 & !is.na(inor)]", "first_of <- function(flag)", "C1 <- lapply")),
  Q(paste0(NS, "N1_timing_feasibility.R"), 116, 119, c("DX <- list(", "appx = function(v)")),
  Q(paste0(NS, "N1_timing_feasibility.R"), 138, 138, "COH2[[k]] <- x[LOG_ID %in% conf]"),
  Q(paste0(NS, "N2_offhours_feasibility.R"), 99, 112, c("base <- ad[rem]", "D3 = !PATIENT_CLASS_NM %in% ELEC")),
  Q(paste0(NS, "N2_offhours_feasibility.R"), 128, 128, "ed = unique(d[is_ed == TRUE & t >= inor - 86400 & t < inor]$LOG_ID)"),
  Q(paste0(NS, "N2_offhours_feasibility.R"), 153, 153, "base[, D1 := LOG_ID %in% ED_IDS]; base[, U := D1 | D3]"),

  "## 二、R0 引擎的几条规则（03_intraop_bp_exposure.R；R_exposure_engine.R 是从 03 抽出的同一规则）", "",
  "R0 的暴露由 `03_intraop_bp_exposure.R` 计算（输出 derived_local/exposure_ioh.csv）。`R_exposure_engine.R::bp_metrics()` 是后来从 03 抽出的同一规则（文件头写明「规则与 03_intraop_bp_exposure.R 完全相同」），C0b r3 用它在 R0 上重算 730 台累计分钟，逐台最大差 0（deviations.md 2026-10-21 C0b r3 一行）。下面引用 03 的原文。", "",
  Q("03_intraop_bp_exposure.R", 26, 32, c("CARRY_MAX    <- 15", "ART_MIN_N    <- 10", "MAP_RANGE    <- c(20, 200)", "MIN_COVERAGE <- 0.5")),
  "### 1. 「以有创为数据源」的条件", "",
  Q("03_intraop_bp_exposure.R", 134, 149, c("is_map  := grepl(\"MAP\", nm)", "is_pair := !is_map & grepl(\"^BP$|^NIBP$|BP \\\\(ART\\\\)|BP-ART\", nm)", "source  := fifelse(grepl(\"ART|A-line\", nm, ignore.case = TRUE)", "map >= MAP_RANGE[1] & map <= MAP_RANGE[2]")),
  Q("03_intraop_bp_exposure.R", 152, 159, c("bp <- bp[t >= win_start & t <= win_end]", "src_n <- bp[, .(n_art = sum(source == \"有创动脉\")), by = LOG_ID]", "n_art >= ART_MIN_N & source == \"有创动脉\"")),
  "- **计数的对象是流程表记录的行，不是去重后的时刻，也不是所有动脉记录**：只计 FLO_DISPLAY_NAME 含「ART」或「A-line」（不分大小写）、且是 MAP 记录（名称含「MAP」）或收缩压/舒张压记录（名称为 BP、NIBP，或含「BP (ART)」「BP-ART」）的行；该行必须能得到 MAP（MAP 记录的数值，或「收缩压/舒张压」且收缩压 > 舒张压时按 (SBP + 2 × DBP)/3 换算），MAP 在 20–200 mmHg 之内，记录时间在时间窗（进出手术室；缺失时麻醉起止）之内。这一步在同一时刻去重（第 161–163 行）**之前**，所以同一时刻的一条 MAP 记录和一条收缩压/舒张压记录算两条。**阈值：≥10 条**（第 30、159 行）。",
  "- **与稿件 Methods 的核对**：「至少 10 条动脉流程表记录，同一时间的平均压记录和收缩／舒张压记录算两条」——条数、阈值与「算两条」都对；需要补充的限定是：只计能换算出 MAP、且 MAP 在 20–200 mmHg、记录时间在手术时间窗内的记录（无法解析、超出范围或时间窗外的动脉记录不计）。下表是这条规则在 R0 中的实际情况：", "",
  mdt(F2), "",
  sprintf("- 按记录 ≥10 条得到的有创手术 %s 台，与已报告的 R0 有创 320 台一致：%s。", fn(length(src10)), if (src_chk) "是" else "**否**"),
  "**R0 时间窗内计入的有创记录名称**（名称是元数据）：", "", mdt(art_nm[, .(FLO_DISPLAY_NAME, 类型, 记录 = fn(记录), 手术 = fn(手术))]), "",
  "**同上，计为袖带的记录名称**：", "", mdt(cuff_nm[, .(FLO_DISPLAY_NAME, 类型, 记录 = fn(记录), 手术 = fn(手术))]), "",
  "### 2. 同一时刻（同一分钟）同一来源有多个读数时怎样取值", "",
  Q("03_intraop_bp_exposure.R", 160, 163, c("keep := is_map == max(is_map), by = .(LOG_ID, t)", "map = median(map)")),
  "- 按**完全相同的时间戳**分组（不是按分钟取整后分组）：该时刻有直接 MAP 记录时只用直接 MAP 记录（丢弃由收缩压/舒张压换算的），再对剩下的取**中位数**。来源已在前一步按整台选定，所以这里只有一个来源。",
  "- 时间戳的实际分辨率见第 3 项：R0 的记录时间都在整分钟上，所以「同一时间戳」就是「同一分钟」。", "",
  "### 3. 时间戳怎样取整到分钟", "",
  Q("03_intraop_bp_exposure.R", 114, 115, "bp[, t := parse_dt(RECORDED_TIME, \"RECORDED_TIME\")]"),
  Q("config.R", 193, 209, c("parse_dt <- function(x, what = \"时间\")")),
  sprintf("- **代码里没有任何取整**：RECORDED_TIME 用 `parse_dt()` 按识别出的格式直接解析，之后的沿用与时长都用连续时间（`difftime(..., units = \"mins\")`）。时间戳本身的格式（数字换成 9 后）：%s；时间窗内有效记录中秒不为 0 的 %s 条，同一手术、同一来源、同一分钟内有两个以上不同时刻的 %s 处——即 R0 的记录时间本来就在整分钟上。",
          paste(sprintf("「%s」%s 行", head(shape$形状, 5), fn(head(shape$N, 5))), collapse = "；"), fn(sec_nz), fn(same_min)), "",
  "### 4. 沿用（carry-forward）的实现", "",
  Q("03_intraop_bp_exposure.R", 165, 169, c("t_next := shift(t, type = \"lead\")", "t + CARRY_MAX * 60", "difftime(t_stop, t, units = \"mins\")")),
  "- **从读数自己的时间戳开始**（不是从下一分钟开始），延续到「下一个读数的时刻」「读数时刻 + 15 分钟」「时间窗末端」三者中最早的一个；最多 15 分钟（第 29 行）。",
  "- 两个读数相隔超过 15 分钟时，超出的部分不计入任何类别（既不算低血压，也不算正常；第 29 行注释），也不计入监测分钟。",
  "- **时间窗末尾**：最后一个读数延续到 min(读数时刻 + 15 分钟, 时间窗末端)，不会越过时间窗末端。时间窗开始前的读数在第 153–154 行已经去掉，不会延续进时间窗；时间窗开始到第一个读数之间不计。", "",
  "### 5. 有创与无创之间怎样切换", "",
  "- **整台手术只用一个来源**（第 156–159 行）：有创记录 ≥10 条的手术整台只用有创记录，否则整台只用袖带记录；不逐分钟切换。`R_exposure_engine.R::bp_metrics()` 另有 `mode = \"hybrid\"`（逐时刻有有创用有创），只用于 post hoc 敏感性分析，R0 主分析不用：", "",
  Q("R_exposure_engine.R", 1, 13, c("规则与 03_intraop_bp_exposure.R 完全相同", "mode = \"hybrid\" 时，每个时间点有有创读数就用有创")),
  Q("03_intraop_bp_exposure.R", 171, 183, c("n_readings   = .N", "monitored_min = sum(dur)", "adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= MIN_COVERAGE)")),

  "## 三、模块 A 的 D3（五分钟中位数）", "",
  "模块 A 由 `U5_moduleA_versions.R` 构建（`U9_moduleA_rebuild.R` 逐行照抄它重建区间，并与 U5 已保存的结果逐项核对）。", "",
  Q("U5_moduleA_versions.R", 3, 10, c("D3：R1 读数的 5 分钟窗口中位数（起点 0–4 分钟；窗口内 R1 观测 ≥80% 才有效）", "模块 A 窗口")),
  Q("U5_moduleA_versions.R", 24, 31, c("R1 <- readings_to_iv(r1_rd, win, carry = 2 * M)", "V$D3 <- setNames(lapply(0:4, function(p) window_medians(R1, r1_rd, win, len = 5 * M, phase = p * M)), 0:4)")),
  Q("U_moduleA_engine.R", 40, 54, c("window_medians <- function(ref_iv, ref_rd, win, len = 300, phase = 0, min_frac = 0.8)", "obs >= min_frac * len - 1e-9 & !is.na(map)")),
  "### 1. 作用于哪个序列", "",
  Q("U5_moduleA_versions.R", 43, 58, c("idsM <- ana[bp_source == \"有创动脉\"]$LOG_ID", "art <- bp[source == \"有创动脉\"]", "artM <- dedupe_readings", "VM <- make_versions(artM, winM)")),
  Q("U5_moduleA_versions.R", 83, 92, c("artV <- merge(rd[src == \"art\"", "r1V <- artV[, .(map = median(map)), by = .(LOG_ID, t = ws + floor((t - ws) / M) * M)]", "VV <- make_versions(r1V, winV")),
  "- **只作用于动脉序列 R1，不是合并后的序列**。人群只有以有创为数据源的手术（MOVER：analysis_data 的 bp_source 为有创，320 台；VitalDB：745 例）。",
  "- MOVER 的 R1 = 时间窗内的有创流程表 MAP 读数（只取来源为有创的行，按完全相同的时间戳「直接 MAP 优先，再取中位数」去重，`U_moduleA_engine.R::dedupe_readings()`；约每分钟一条）；VitalDB 的 R1 = 麻醉窗内原始 ART_MBP（20–200）按分钟取中位数，分钟格**与模块 A 窗口起点（首个有效有创读数）对齐**（第 89 行），不是按 casestart 的整分钟。",
  "- 模块 A 的时间窗 = 首个到末个有效有创读数（第 56、86 行），不是进出手术室或麻醉起止本身。", "",
  "### 2. 「80% 有效」的定义", "",
  "- 一个 5 分钟（300 秒）窗口有效，要同时满足：R1 在窗口内的**观测时长** ≥ 0.8 × 300 = 240 秒（观测时长 = R1 区间与窗口的重叠；R1 的每个读数延续到下一读数、最多 2 分钟，第 25 行），且窗口内至少有一个 R1 读数（中位数不是缺失；第 53 行 `!is.na(map)`）。",
  "- 分母按**完整窗口长度 300 秒**算（第 41 行注释），所以开头、结尾不足 5 分钟的残窗通常无效；起点为 4 分钟时开头残窗长 240 秒，只有完全被观测时才有效。", "",
  "### 3. 五个起点的定义", "",
  "- phase = 0、1、2、3、4 分钟（第 29 行 `lapply(0:4, ... phase = p * M)`）。窗口边界 = 模块 A 窗口起点 ws，加上 ws + phase + k × 300 秒（k = 0, 1, 2, …，不超过窗口末端 we），再加上 we（第 44 行）；于是 phase > 0 时开头有一个长 phase 分钟的残窗，末尾也可能有残窗。", "",
  "### 4. 中位数序列之后是否还有沿用", "",
  "- **没有**。有效窗口的值 = 窗口内 R1 原始读数（时刻落在 [w0, w1) 内）的中位数，这个值**只覆盖该窗口 [w0, w1) 本身**（第 42、53 行：输出区间 t0 = w0、t1 = w1）；无效窗口不产生区间、视为未观测，前一个窗口的值不会延续进去。", "",
  Q("U_moduleA_engine.R", 13, 28, c("readings_to_iv <- function(r, win, carry)", "dedupe_readings <- function(r, rng = c(20, 200))")),

  "## 四、VitalDB 的暴露", "",
  "### 1. 时间窗用哪两个字段", "",
  "- **anestart 与 aneend**（麻醉开始到麻醉结束）。v1.1 的 VitalDB 人群与暴露由 `U3b_vitaldb_cohort_r2.R` 建立，模块 B（v1.1）在 `U6_moduleB_vitaldb.R` 中用同一写法计算，v2.0 的 `U12_lib.R::pop_VDB()` 也相同：", "",
  Q("U3b_vitaldb_cohort_r2.R", 106, 115, c("win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend)", "rd_min <- rd[val >= 20 & val <= 200, .(val = median(val)), by = .(caseid, src, sec = floor(sec / 60) * 60)]",
                                           "e_min <- bp_metrics(mk_bp(rd_min), win, carry = 15)", "adequate = n_readings >= 10 & monitored_min / win_min >= 0.5")),
  Q("U6_moduleB_vitaldb.R", 50, 54, c("win_start = T0 + as.numeric(anestart), win_end = T0 + as.numeric(aneend)", "floor(sec / 60) * 60", "eV <- bp_metrics(bp_loose, winV, carry = 15)")),
  Q("U12_lib.R", 50, 52, c("win_start = T0_U12 + as.numeric(anestart)", "floor(sec / 60) * 60", "carry = 15")),
  "### 2. 每分钟序列怎样从原始信号得到", "",
  "- **中位数**：在有效值（20–200 mmHg）中，按 `floor(sec / 60) * 60`（相对 casestart 的整分钟）分组，ART 与 NIBP 各自取每分钟的**中位数**（U3b 第 111 行；U6 第 51 行）。不是均值，也不是取一个点。得到的每分钟序列再交给 R0 引擎（`bp_metrics()`，沿用 ≤15 分钟，整台选来源），与 MOVER 相同。",
  "- NIBP 通道每 2 秒写一行、数值保持到下一次测量，下载时只保留数值改变的行（每次测量一行）：", "",
  Q("U3b_vitaldb_cohort_r2.R", 96, 103, c("if (dl$tname[i] == TR[\"nibp\"]) d <- d[c(TRUE, diff(val) != 0)]")),
  "### 3. 「同样的质量规则」的具体实现：745 人怎样得到", "",
  Q("U3b_vitaldb_cohort_r2.R", 144, 145, "麻醉时间窗内血压合格（每分钟读数 ≥10 个，覆盖 ≥50% 麻醉时长）"),
  Q("U5_moduleA_versions.R", 66, 78, c("ids <- fread(file.path(LOC, \"cohort_r2_ids.csv\"))[cohort == \"main\"]", "e_src <- bp_metrics(rd_min_all", "idsV <- as.integer(e_src[bp_source == \"有创动脉\"]$LOG_ID)")),
  "- 第一步（主要人群 1,363 例，U3b 第 145 行）：麻醉窗内按每分钟序列、R0 引擎计算，**选定来源的读数 ≥10 个、且监测分钟 ≥50% 麻醉时长**（与 MOVER 的 03 规则相同：读数 ≥10、覆盖 ≥50%，只是 MOVER 的读数是流程表记录，这里是每分钟中位数）。",
  "- 第二步（745 例，U5 第 74–78 行）：在这 1,363 例中，用同一每分钟序列再跑一次 R0 引擎，**麻醉窗内 ART 每分钟中位数 ≥10 个**的整台选为有创来源（`bp_source == \"有创动脉\"`），即 745 例；没有另外的质量条件（覆盖率条件已在第一步）。U27b 用同一规则独立重算，得到的也是 745 例。", "",

  "## 五、R0 结局的实现", "",
  Q("04_outcomes_covariates.R", 39, 39, "LOS_GRP_MIN <- 30"),
  Q("04_outcomes_covariates.R", 49, 51, c("HOSP_DISCH_TIME, DISCH_DISP")),
  Q("04_outcomes_covariates.R", 238, 250, c("post_los := as.numeric(difftime(disch, out_or, units = \"days\"))", "a[post_los < 0, post_los := NA]",
                                            "los_p75 = quantile(post_los, .75, names = FALSE)", "primary := fifelse(death == 1, 1L, los_prolonged)",
                                            "nonhome := fifelse(death == 1 | is.na(DISCH_DISP), NA_integer_, as.integer(!grepl(\"^Home\", DISCH_DISP)))")),
  "### 1. O1 的 75 百分位", "",
  "- **分位数算法**：`quantile(post_los, .75, names = FALSE)` 没有指定 `type`，即 R 的默认 **type 7**（第 246 行）。下面用 type 7 重算，与 analysis_data 已保存的 los_p75 逐组相同。",
  "- **院内死亡参与计算**：计算 P75 的唯一条件是术后住院天数非缺失（第 246 行 `a[!is.na(post_los), ...]`），没有排除死亡；死亡者的住院天数可算时就参与 P75。死亡者的 O1 直接记为 1（第 249 行），与其住院天数无关。",
  "- **住院天数算不出来时**：术后住院天数 = 出院时间 − 出手术室时间（天，连续值；第 240 行）。出院时间缺失时为缺失；出院早于出手术室时设为缺失（第 241–242 行）。住院天数缺失的存活者 O1 为缺失（第 248–249 行：`post_los > los_p75` 为 NA）。P75 按手术类型分组计算，例数 <30 的类型并为「其他」（第 39、244–245 行）。",
  "### 2. 出院去向缺失时，非回家出院怎样处理", "",
  "- 设为**缺失**（第 250 行）：院内死亡者与出院去向缺失者的非回家出院都是 NA，不计入分母；其余按 DISCH_DISP 是否以「Home」开头判定（Home 开头 = 回家，含居家护理）。",
  "### 3. R0（730 台）中这几种情况各有多少", "",
  mdt(F5), "",
  sprintf("- analysis_data.csv 共 %s 行，与 R0 的 730 台相同；P75 就是在这 730 台中、术后住院天数非缺失者里按手术类型计算的。", fn(n_ad)),
  "", "**各手术类型的 P75**（type 7 重算；04 当时的输出 output_safe/04_cohort_outcomes.txt 第 43–50 行报告的是保留一位小数的同一组数）：", "", mdt(p75t), "",
  sprintf("- P75 用 type 7 重算与已保存值逐组相同：%s。", if (p75_ok) "是" else "**否**"))
writeLines(L, file.path(OUT_DIR, "U27c_code_facts.md"), useBytes = TRUE)
say("完成")
