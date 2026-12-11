# ============================================================
# U31F：按一份无法核实的 BP-03 排除标准重算模块 M 第 1、2、4 项（事后稳健性检查，只用暴露数据；计划 protocol/U31F_plan.md，tag u31f-plan-r1）
#   运行：U31F_OUT=derived_local/U31F/run1 Rscript R/U31F_run.R <R0|C|VDB>（两次独立运行 run1、run2，每个队列一个进程）
#   数据读取同 R/U28_m.R；排除变体 F1（ASA 5–6 + 名称规则识别的器官获取）、F2（基线 MAP <60，三级来源）、F3（两者并集）；年龄 <18 与心脏手术只核对计数
#   每个变体：输入（读数、时间界限、动脉线、引擎参照）限制在剩下的病例，调用冻结的 R/U28_lib_m.R::m_population（不修改）；
#     逐台结果与登记文件 M_<队列>_cases.csv（v3-real-r1，derived_local/U29_real/run1）核对，不符即停止；没有排除任何病例的变体不重算
#   输出（U31F_OUT）：U31F_<队列>_exclusions.csv（各条排除的人数）、U31F_<队列>_<变体>_status.csv、U31F_<队列>_<变体>_{item1,item1_minutes,item2,item4,meta}.csv；只写汇总
#   不读取结局字段，不设置真实模式口令，不打印逐行数据
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
source("R/U28_lib_m.R"); source("R/U28_data.R")
eval(parse(text = grep("^(NBOOT|SEED_BOOT) <-", readLines("R/U28_lib_c1.R", encoding = "UTF-8"), value = TRUE)))   # 只取冻结文件中的两个常数（2,000 次、种子）；不载入 C1 用的 logistf、Hmisc（本机载入时常出 locked binding 错误）
stopifnot(NBOOT == 2000, SEED_BOOT == 20261101L)
pop <- commandArgs(TRUE)[1]; stopifnot(pop %in% c("R0", "C", "VDB"))
OUT <- gsub("\\\\", "/", Sys.getenv("U31F_OUT")); stopifnot(grepl("^derived_local/U31F/run[12]$", OUT)); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
of <- function(...) file.path(OUT, ...)
REG <- file.path(LOCAL_DIR, "U29_real", "run1")                                    # v3-real-r1 的模块 M 结果
RX_PROC <- "PROCUREMENT|BRAIN[ -]?DEAD|CADAVER|DECEASED DONOR|ORGAN HARVEST|HARVEST(ING)? OF ORGAN"   # 计划 F1：器官获取（两个库都没有 CPT 字段）
RX_CARD <- "CARDIAC|CORONARY|CABG|CARDIOPULMONARY BYPASS|AORTIC VALVE|MITRAL|TRICUSPID|HEART TRANSPLANT|STERNOTOMY"   # 计划：心脏手术只核对计数
BASE_LO <- 60                                                                      # 计划 F2：基线 MAP <60 mmHg
num <- function(x) suppressWarnings(as.numeric(x))

# ---------- 暴露数据（同 R/U28_m.R）与排除所需字段 ----------
if (pop %in% c("C", "R0")) {
  if (pop == "C") { d <- load_C(); ids <- d$LOG_ID; raw <- raw_C(ids); art_ref <- d[art == 1]$LOG_ID; eng_ref <- d[, .(LOG_ID, Href = H1)]; n_art <- 534L }
  if (pop == "R0") { a <- r0_ids(); ids <- a$LOG_ID; raw <- raw_R0(ids); art_ref <- a[bp_source == "有创动脉"]$LOG_ID
    eng_ref <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), select = c("LOG_ID", "min_below65"), colClasses = list(character = "LOG_ID"))[LOG_ID %in% ids, .(LOG_ID, Href = min_below65)]; n_art <- 320L }
  rd <- m_readings_mover(copy(raw)); it <- info_times(ids); fl <- TRUE
  tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e)
  pi <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "ASA_RATING_C", "BIRTH_DATE", "PRIMARY_PROCEDURE_NM"), colClasses = "character",
                     na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[match(ids, LOG_ID)]
  stopifnot(identical(pi$LOG_ID, ids))
  X <- data.table(LOG_ID = ids, asa = num(pi$ASA_RATING_C), age = num(pi$BIRTH_DATE), proc = grepl(RX_PROC, pi$PRIMARY_PROCEDURE_NM, ignore.case = TRUE),
                  card = grepl(RX_CARD, pi$PRIMARY_PROCEDURE_NM, ignore.case = TRUE), dept_other = FALSE)
  # 第 1 级：PRE-OP 记录，进室前 24 小时内（含进室时刻）的中位数（05_main_analysis.R::baseline_map 的写法；MAP 换算同模块 M 第 1 步）
  pb <- prep_bp_rows(raw)[RECORD_TYPE == "PRE-OP" & map >= MAP_LO & map <= MAP_HI, .(LOG_ID, t = as.numeric(t), map)]
  io <- it[, .(LOG_ID, io = as.numeric(in_or))]
  L1 <- merge(pb, io, by = "LOG_ID")[!is.na(io) & t <= io & t >= io - 24 * 3600, .(b1 = median(map)), by = LOG_ID]
  w2 <- merge(io, tm[, .(LOG_ID, we = spec_we)], by = "LOG_ID")[, .(LOG_ID, ws = io, we)]   # 第 2 级：进室起，到规格时间窗终点
}
if (pop == "VDB") {
  v <- vdb_main(); rd <- m_readings_vitaldb(v$rd)
  tm <- m_tm_vitaldb(v$cs$caseid, v$cs$casestart, v$cs$caseend, v$cs$anestart, v$cs$aneend)
  T0 <- as.POSIXct("2000-01-01", tz = "UTC")
  ev <- bp_metrics(rd[, .(LOG_ID, t = T0 + t, map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))], tm[!is.na(eng_ws), .(LOG_ID, win_start = T0 + eng_ws, win_end = T0 + eng_we)], carry = 15)
  eng_ref <- ev[, .(LOG_ID, Href = min_below)]; art_ref <- ev[bp_source == "有创动脉"]$LOG_ID; n_art <- 745L; fl <- FALSE; ids <- tm$LOG_ID
  vc <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "asa", "age", "department", "optype", "opname"), colClasses = "character", na.strings = NA_STRINGS)[match(ids, caseid)]
  stopifnot(identical(vc$caseid, ids))
  nm <- paste(vc$opname, vc$optype)
  X <- data.table(LOG_ID = ids, asa = num(vc$asa), age = num(vc$age), proc = grepl(RX_PROC, nm, ignore.case = TRUE), card = grepl(RX_CARD, nm, ignore.case = TRUE),
                  dept_other = !(vc$department %in% "General surgery"))
  L1 <- data.table(LOG_ID = character(), b1 = numeric())                             # 第 1 级：VitalDB 没有术前血压字段
  w2 <- merge(v$cs[, .(LOG_ID = as.character(caseid), ws = as.numeric(casestart))], tm[, .(LOG_ID, we = spec_we)], by = "LOG_ID")   # 第 2 级：casestart 代替进室
}
stopifnot(length(art_ref) == n_art, length(ids) == nrow(X))

# ---------- 基线 MAP：第 2 级（进室后第一个 MAP，冻结的 m_points；最早时刻两个来源取较高值，同 m_population 的 first_map）、第 3 级（登记的 first_map） ----------
w2 <- w2[!is.na(ws) & !is.na(we) & we > ws]
p2 <- m_points(rd, w2, FALSE)$p
L2 <- if (nrow(p2)) p2[p2[, .I[t == min(t)], by = LOG_ID]$V1][, .(b2 = max(map)), by = LOG_ID] else data.table(LOG_ID = character(), b2 = numeric())
reg <- fread(file.path(REG, sprintf("M_%s_cases.csv", pop)), colClasses = list(character = "LOG_ID")); setorder(reg, LOG_ID)
stopifnot(setequal(reg$LOG_ID, ids), nrow(reg) == length(ids))
X <- merge(merge(merge(X, L1, by = "LOG_ID", all.x = TRUE), L2, by = "LOG_ID", all.x = TRUE), reg[, .(LOG_ID, b3 = first_map)], by = "LOG_ID", all.x = TRUE)
X[, level := fifelse(!is.na(b1), 1L, fifelse(!is.na(b2), 2L, fifelse(!is.na(b3), 3L, NA_integer_)))]
X[, base := fifelse(level %in% 1L, b1, fifelse(level %in% 2L, b2, fifelse(level %in% 3L, b3, NA_real_)))]
X[, `:=`(art = LOG_ID %in% art_ref, asa5 = asa >= 5 & !is.na(asa))]
X[, `:=`(ex1 = asa5 | proc, ex2 = !is.na(base) & base < BASE_LO)][, ex3 := ex1 | ex2]
setorder(X, LOG_ID)

# ---------- 各条排除的人数 ----------
cnt <- function(item, v) data.table(队列 = pop, 项 = item, 全部 = sum(v), 动脉线 = sum(v & X$art))
EXC <- rbind(cnt("病例", rep(TRUE, nrow(X))),
             cnt("F1：ASA ≥5", X$asa5), cnt("F1：ASA 缺失（不排除）", is.na(X$asa)), cnt("F1：器官获取（名称规则）", X$proc), cnt("F1：排除合计", X$ex1),
             cnt("F2：基线第 1 级（术前 PRE-OP 记录）", X$level %in% 1L), cnt("F2：基线第 2 级（进室后第一个 MAP）", X$level %in% 2L),
             cnt("F2：基线第 3 级（规格时间窗内第一个有效 MAP，近似）", X$level %in% 3L), cnt("F2：三级都没有（不排除）", is.na(X$level)),
             cnt("F2：基线 <60，第 1 级", X$ex2 & X$level %in% 1L), cnt("F2：基线 <60，第 2 级", X$ex2 & X$level %in% 2L), cnt("F2：基线 <60，第 3 级", X$ex2 & X$level %in% 3L),
             cnt("F2：排除合计", X$ex2), cnt("F3：排除合计（F1 或 F2）", X$ex3), cnt("F3：两条都符合", X$ex1 & X$ex2),
             cnt("核对：年龄 <18", X$age < 18 & !is.na(X$age)), cnt("核对：年龄无法转为数值", is.na(X$age)),
             cnt("核对：心脏手术（名称规则）", X$card), cnt("核对：科室不是 General surgery（只适用于 VitalDB）", X$dept_other))
fwrite(EXC, of(sprintf("U31F_%s_exclusions.csv", pop)))

# ---------- 每个变体：剩下的病例中调用冻结的 m_population ----------
for (vv in c("F1", "F2", "F3")) {
  if (file.exists(of(sprintf(".done_%s_%s", pop, vv)))) next                      # 环境错误后原样重跑时，已完成的变体不再重算
  exv <- X[[paste0("ex", substr(vv, 2, 2))]]; keep <- X$LOG_ID[!exv]; ak <- intersect(art_ref, keep)
  st <- data.table(队列 = pop, 变体 = vv, 排除 = sum(exv), 剩下 = length(keep), 剩下动脉线 = length(ak), 重算 = any(exv))
  if (any(exv)) {
    R <- m_population(rd[LOG_ID %in% keep], tm[LOG_ID %in% keep], ak, eng_ref[LOG_ID %in% keep], fl, NBOOT, SEED_BOOT)
    rc <- reg[LOG_ID %in% keep]; x <- R$cases                                       # 实现检查 2：逐台结果与登记文件相同
    stopifnot(identical(names(x), names(rc)), identical(x$LOG_ID, rc$LOG_ID), sum(x$art) == length(ak), R$meta$病例 == length(keep))
    for (cn in setdiff(names(x), "LOG_ID")) { p <- x[[cn]]; q <- rc[[cn]]
      chr <- function(z) { z <- as.character(z); z[is.na(z)] <- ""; z }               # fwrite 把 NA 写成空字段，fread 读回字符列时为 ""：两者视为相同
      ok <- if (is.numeric(p) && is.numeric(q)) all((is.na(p) & is.na(q)) | abs(p - q) < 1e-9) else identical(chr(p), chr(q))
      if (!isTRUE(ok)) stop(sprintf("逐台核对不符：%s %s，列 %s", pop, vv, cn)) }
    for (nm in c("item1", "item1_minutes", "item2", "item4", "meta")) fwrite(R[[nm]], of(sprintf("U31F_%s_%s_%s.csv", pop, vv, nm)))
  }
  fwrite(st, of(sprintf("U31F_%s_%s_status.csv", pop, vv)))
  writeLines("done", of(sprintf(".done_%s_%s", pop, vv)))
  message("U31F ", pop, " ", vv, if (any(exv)) ": recomputed, per-case check passed" else ": no case excluded, not recomputed")
}
writeLines("done", of(paste0(".done_", pop)))
message("U31F ", pop, " done")
