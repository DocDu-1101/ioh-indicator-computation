# ============================================================
# U33：按 MPOG BP-03 最近一份公开版本（SDF Appendix 2, Version 2020）的规则重算模块 M 第 1、2、4 项（事后稳健性检查，只用暴露数据；计划 protocol/U33_plan.md，tag u33-plan-r1）
#   运行：U33_OUT=derived_local/U33/run1 Rscript R/U33_run.R <R0|C|VDB>（两次独立运行 run1、run2，每个队列一个进程）
#   G1：基线 = 进室前 24 小时内 PRE-OP 记录的最高 MAP（20–200），<65 排除；没有术前记录不排除（VitalDB 不适用）
#   G2：规格一侧的读数改用公开版伪差规则：同一病例、来源、时刻的读数中，成对行的收缩压与舒张压相差 <5 mmHg 时剔除整个读数；MAP <10 剔除、不设上限
#       （冻结的 m_readings_mover / m_readings_vitaldb，只换它们查找常数 MAP_LO、MAP_HI 的环境）；引擎一侧仍用登记读数
#       （冻结的 m_population 用 deparse 取出，只加参数 rd_eng，引擎组合那一行改用 rd_eng）
#   G3：G1 的排除加 G2 的读数
#   实现检查（不符即停止）：G1 剩下病例逐台与登记 M_<队列>_cases.csv 相同；G2/G3 引擎各列逐台相同，读数没有改变的病例全部列相同
#   输出（U33_OUT）：U33_<队列>_counts.csv（排除与伪差计数）、U33_<队列>_<变体>_status.csv、U33_<队列>_<变体>_{item1,item1_minutes,item2,item4,meta}.csv；只写汇总
#   不读取结局字段，不设置真实模式口令，不打印逐行数据
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
source("R/U28_lib_m.R"); source("R/U28_data.R")
eval(parse(text = grep("^(NBOOT|SEED_BOOT) <-", readLines("R/U28_lib_c1.R", encoding = "UTF-8"), value = TRUE)))   # 只取冻结文件中的两个常数（同 R/U31F_run.R）
stopifnot(NBOOT == 2000, SEED_BOOT == 20261101L)
pop <- commandArgs(TRUE)[1]; stopifnot(pop %in% c("R0", "C", "VDB"))
OUT <- gsub("\\\\", "/", Sys.getenv("U33_OUT")); stopifnot(grepl("^derived_local/U33/run[12]$", OUT)); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
of <- function(...) file.path(OUT, ...)
REG <- file.path(LOCAL_DIR, "U29_real", "run1")                                    # v3-real-r1 的模块 M 结果
BASE_THR <- 65; G2_LO <- 10; G2_DIFF <- 5                                          # 公开版：基线 <65；MAP <10 剔除；收缩压与舒张压至少相差 5

# ---------- 冻结函数的 G2 用法 ----------
s <- deparse(m_population); i <- grep('m_run(rd, W, "eng"', s, fixed = TRUE); stopifnot(length(i) == 1, grepl("^function \\(rd, tm, art_ref, eng_ref, fl, B, seed\\)", s[1]))
s[1] <- sub("function (rd, tm, art_ref, eng_ref, fl, B, seed)", "function (rd, tm, art_ref, eng_ref, fl, B, seed, rd_eng = rd)", s[1], fixed = TRUE)
s[i] <- sub('m_run(rd, W, "eng"', 'm_run(rd_eng, W, "eng"', s[i], fixed = TRUE)
m_population_g2 <- eval(parse(text = s))                                           # 只有引擎组合用 rd_eng，其余同冻结函数
with_g2 <- function(f) { g <- f; environment(g) <- list2env(list(MAP_LO = G2_LO, MAP_HI = Inf), parent = environment(f)); g }   # 函数体不变，只换常数
m_readings_mover_g2 <- with_g2(m_readings_mover); m_readings_vitaldb_g2 <- with_g2(m_readings_vitaldb)
rowdiff <- function(a, b) fsetdiff(a, b, all = TRUE)                                # a 中有、b 中没有的行（按重数）
# G2 的读数规则（MOVER 原始行）：读数 = 同一病例、来源、时刻；成对行可解析且收缩压 − 舒张压 <5 → 剔除整个读数（名称、来源与解析的写法同 prep_bp_rows）
g2_bad <- function(raw) {
  nm <- raw$FLO_DISPLAY_NAME; v <- raw$MEAS_VALUE
  r_is_map <- grepl("MAP", nm); r_is_pair <- !r_is_map & grepl("^BP$|^NIBP$|BP \\(ART\\)|BP-ART", nm)
  srcx <- fifelse(grepl("ART|A-line", nm, ignore.case = TRUE), "art", "cuff")
  sys <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*/.*$", "\\1", v))); dia <- suppressWarnings(as.numeric(sub("^.*/\\s*([0-9.]+)\\s*$", "\\1", v)))
  tt <- as.numeric(parse_dt(raw$RECORDED_TIME, "RECORDED_TIME")); key <- paste(raw$LOG_ID, srcx, tt)
  bad <- r_is_pair & grepl("/", v) & !is.na(sys) & !is.na(dia) & !is.na(tt) & (sys - dia) < G2_DIFF
  list(drop = key %in% unique(key[bad]), readings = unique(data.table(LOG_ID = raw$LOG_ID[bad], t = tt[bad], src = srcx[bad]))) }
local({                                                                             # 合成数据自检（不涉及真实数据）
  tf <- format(as.POSIXct("2001-02-03 10:00:00", tz = "UTC") + 60 * 0:4, "%m/%d/%y %H:%M")
  s1 <- data.table(LOG_ID = "x", FLO_DISPLAY_NAME = c("NIBP", "NIBP MAP", "NIBP", "NIBP MAP", "BP-ART", "ART MAP", "NIBP MAP", "NIBP MAP", "NIBP", "NIBP"),
                   RECORD_TYPE = "INTRA-OP", RECORDED_TIME = tf[c(1, 1, 2, 2, 2, 2, 3, 4, 5, 5)],
                   MEAS_VALUE = c("82/79", "80", "120/80", "93", "110/70", "15", "250", "8", "70/70", "90/60"))
  g <- g2_bad(s1)
  stopifnot(identical(g$drop, c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE)), nrow(g$readings) == 2)   # 82/79 与 70/70 所在读数整个剔除；同时刻的直接 MAP 一起剔除
  r <- m_readings_mover_g2(copy(s1[!g$drop])); r0 <- m_readings_mover(copy(s1))
  stopifnot(setequal(r$map, c(93, 15, 250, (120 + 160) / 3, (110 + 140) / 3)), !(8 %in% r$map), !(15 %in% r0$map), !(250 %in% r0$map), 80 %in% r0$map) })

# ---------- 暴露数据（同 R/U28_m.R）、G1 基线与 G2 读数 ----------
CNT <- list(); add <- function(item, all, art = NA_integer_) CNT[[length(CNT) + 1]] <<- data.table(队列 = pop, 项 = item, 全部 = as.integer(all), 动脉线 = as.integer(art))
if (pop %in% c("C", "R0")) {
  if (pop == "C") { d <- load_C(); ids <- d$LOG_ID; raw <- raw_C(ids); art_ref <- d[art == 1]$LOG_ID; eng_ref <- d[, .(LOG_ID, Href = H1)]; n_art <- 534L }
  if (pop == "R0") { a <- r0_ids(); ids <- a$LOG_ID; raw <- raw_R0(ids); art_ref <- a[bp_source == "有创动脉"]$LOG_ID
    eng_ref <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), select = c("LOG_ID", "min_below65"), colClasses = list(character = "LOG_ID"))[LOG_ID %in% ids, .(LOG_ID, Href = min_below65)]; n_art <- 320L }
  rd <- m_readings_mover(copy(raw)); it <- info_times(ids); fl <- TRUE
  tm <- m_tm_mover(it$LOG_ID, it$in_or, it$out_or, it$an_s, it$an_e)
  # G1：PRE-OP 记录（prep_bp_rows 换算，20–200），进室前 24 小时内（含进室时刻）的最高 MAP
  pb <- prep_bp_rows(copy(raw))[RECORD_TYPE == "PRE-OP" & map >= MAP_LO & map <= MAP_HI, .(LOG_ID, t = as.numeric(t), map)]
  io <- it[, .(LOG_ID, io = as.numeric(in_or))]
  B1 <- merge(pb, io, by = "LOG_ID")[!is.na(io) & t <= io & t >= io - 24 * 3600, .(base = max(map)), by = LOG_ID]
  # G2：读数 = 同一病例、来源、时刻；成对行可解析且收缩压 − 舒张压 <5 → 剔除整个读数（解析与来源判定同 prep_bp_rows）
  g <- g2_bad(raw); rd2 <- m_readings_mover_g2(copy(raw[!g$drop])); kbw <- g$readings
  inwin <- function(x) { b <- tm[match(x$LOG_ID, tm$LOG_ID)]; (x$t >= b$spec_lo & x$t <= b$spec_we) %in% TRUE }   # 与 x 逐行对应；界限缺失为否
  more <- rowdiff(rd, rd2); less <- rowdiff(rd2, rd)
  add("G2：因收缩压与舒张压相差 <5 mmHg 而剔除的读数（同一病例、来源、时刻）", nrow(kbw), sum(kbw$LOG_ID %in% art_ref))
  add("G2：同上，在规格时间窗界限内", sum(inwin(kbw)), sum(inwin(kbw) & kbw$LOG_ID %in% art_ref))
  add("G2：多剔除的读数行（登记保留、G2 剔除）", nrow(more), sum(more$LOG_ID %in% art_ref)); add("G2：同上，在规格时间窗界限内", sum(inwin(more)), sum(inwin(more) & more$LOG_ID %in% art_ref))
  add("G2：少剔除的读数行，MAP 10–19（登记剔除、G2 保留）", sum(less$map < MAP_LO), sum(less$map < MAP_LO & less$LOG_ID %in% art_ref))
  add("G2：少剔除的读数行，MAP >200", sum(less$map > MAP_HI), sum(less$map > MAP_HI & less$LOG_ID %in% art_ref))
  add("G2：少剔除的读数行，在规格时间窗界限内", sum(inwin(less)), sum(inwin(less) & less$LOG_ID %in% art_ref))
  stopifnot(all(less$map < MAP_LO | less$map > MAP_HI))                            # 少剔除的只能是 20–200 之外的值
}
if (pop == "VDB") {
  v <- vdb_main(); rd <- m_readings_vitaldb(v$rd); rd2 <- m_readings_vitaldb_g2(v$rd)
  tm <- m_tm_vitaldb(v$cs$caseid, v$cs$casestart, v$cs$caseend, v$cs$anestart, v$cs$aneend)
  T0 <- as.POSIXct("2000-01-01", tz = "UTC")
  ev <- bp_metrics(rd[, .(LOG_ID, t = T0 + t, map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))], tm[!is.na(eng_ws), .(LOG_ID, win_start = T0 + eng_ws, win_end = T0 + eng_we)], carry = 15)
  eng_ref <- ev[, .(LOG_ID, Href = min_below)]; art_ref <- ev[bp_source == "有创动脉"]$LOG_ID; n_art <- 745L; fl <- FALSE; ids <- tm$LOG_ID
  B1 <- data.table(LOG_ID = character(), base = numeric())                         # G1 不适用：没有术前血压字段
  rv <- v$rd; ra <- as.character(rv$caseid) %in% art_ref
  add("G2：少剔除的原始值，10–19（登记剔除、G2 保留；没有成对的收缩压与舒张压，相差 5 mmHg 一条不适用）", sum(rv$val >= G2_LO & rv$val < MAP_LO, na.rm = TRUE), sum(rv$val >= G2_LO & rv$val < MAP_LO & ra, na.rm = TRUE))
  add("G2：少剔除的原始值，>200", sum(rv$val > MAP_HI, na.rm = TRUE), sum(rv$val > MAP_HI & ra, na.rm = TRUE))
  more <- rowdiff(rd, rd2); less <- rowdiff(rd2, rd)
  add("G2：每分钟序列中只在登记读数里的行", nrow(more), sum(more$LOG_ID %in% art_ref)); add("G2：每分钟序列中只在 G2 读数里的行", nrow(less), sum(less$LOG_ID %in% art_ref))
}
stopifnot(length(art_ref) == n_art, length(ids) == nrow(tm))
reg <- fread(file.path(REG, sprintf("M_%s_cases.csv", pop)), colClasses = list(character = "LOG_ID")); setorder(reg, LOG_ID)
stopifnot(setequal(reg$LOG_ID, ids), nrow(reg) == length(ids))
X <- merge(data.table(LOG_ID = ids), B1, by = "LOG_ID", all.x = TRUE)[, art := LOG_ID %in% art_ref][, ex1 := !is.na(base) & base < BASE_THR]; setorder(X, LOG_ID)
chg <- unique(c(more$LOG_ID, less$LOG_ID))                                        # G2 读数与登记读数不同的病例
add("病例", nrow(X), sum(X$art))
add("G1：有术前 PRE-OP 基线", if (pop == "VDB") NA else sum(!is.na(X$base)), if (pop == "VDB") NA else sum(!is.na(X$base) & X$art))
add("G1：没有术前基线（不排除）", if (pop == "VDB") NA else sum(is.na(X$base)), if (pop == "VDB") NA else sum(is.na(X$base) & X$art))
add("G1：基线 <65，排除", sum(X$ex1), sum(X$ex1 & X$art))
add("G2：读数改变的病例", length(chg), sum(chg %in% art_ref))
fwrite(rbindlist(CNT), of(sprintf("U33_%s_counts.csv", pop)))

# ---------- 每个变体 ----------
chr <- function(z) { z <- as.character(z); z[is.na(z)] <- ""; z }                 # NA 与空字段视为相同（同 U31F）
same_col <- function(p, q, rows) { p <- p[rows]; q <- q[rows]; if (is.numeric(p) && is.numeric(q)) all((is.na(p) & is.na(q)) | abs(p - q) < 1e-9) else identical(chr(p), chr(q)) }
VAR <- list(G1 = list(ex = X$ex1, g2 = FALSE), G2 = list(ex = rep(FALSE, nrow(X)), g2 = TRUE), G3 = list(ex = X$ex1, g2 = TRUE))
for (vv in names(VAR)) {
  if (file.exists(of(sprintf(".done_%s_%s", pop, vv)))) next                      # 环境错误后原样重跑时，已完成的变体不重算
  exv <- VAR[[vv]]$ex; g2 <- VAR[[vv]]$g2; keep <- X$LOG_ID[!exv]; ak <- intersect(art_ref, keep)
  nchg <- if (g2) sum(chg %in% keep) else 0L
  same_as <- if (vv == "G3" && !any(X$ex1)) "G2" else ""                          # G1 没有排除任何病例时 G3 即 G2
  todo <- (any(exv) || nchg > 0) && same_as == ""
  st <- data.table(队列 = pop, 变体 = vv, 排除 = sum(exv), 剩下 = length(keep), 剩下动脉线 = length(ak), 读数改变的病例 = nchg, 重算 = todo, 同 = same_as)
  if (todo) {
    k <- function(x) x[LOG_ID %in% keep]
    R <- if (g2) m_population_g2(k(rd2), k(tm), ak, k(eng_ref), fl, NBOOT, SEED_BOOT, rd_eng = k(rd)) else m_population(k(rd), k(tm), ak, k(eng_ref), fl, NBOOT, SEED_BOOT)
    rc <- k(reg); x <- R$cases
    stopifnot(identical(names(x), names(rc)), identical(x$LOG_ID, rc$LOG_ID), sum(x$art) == length(ak), R$meta$病例 == length(keep))
    unch <- !(x$LOG_ID %in% chg); allr <- rep(TRUE, nrow(x))
    for (cn in setdiff(names(x), "LOG_ID")) {
      rows <- if (!g2 || startsWith(cn, "eng_")) allr else unch                    # G1：全部病例全部列；G2/G3：引擎各列全部病例，其余列只在读数未变的病例
      if (!isTRUE(same_col(x[[cn]], rc[[cn]], rows))) stop(sprintf("逐台核对不符：%s %s，列 %s", pop, vv, cn)) }
    for (nm2 in c("item1", "item1_minutes", "item2", "item4", "meta")) fwrite(R[[nm2]], of(sprintf("U33_%s_%s_%s.csv", pop, vv, nm2)))
  }
  fwrite(st, of(sprintf("U33_%s_%s_status.csv", pop, vv)))
  writeLines("done", of(sprintf(".done_%s_%s", pop, vv)))
  message("U33 ", pop, " ", vv, if (todo) ": recomputed, per-case check passed" else if (nzchar(same_as)) ": same as G2" else ": nothing changed, not recomputed")
}
writeLines("done", of(paste0(".done_", pop)))
message("U33 ", pop, " done")
