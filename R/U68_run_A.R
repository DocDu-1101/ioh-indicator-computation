# ============================================================
# U68 A：暴露算法——冻结函数对合成测例的程序结果（计划 protocol/U68_plan.md 第 2 节，tag u68-plan-r1）
#   沿用 R/U41_acceptance_run.R 第 A.3 节的适配方式（新写；U41 的文件不改）。只做格式转换、调用冻结函数、收集输出，不重新实现任何计时逻辑
#   只读 manuscript/v4_input/U68_cases/ 中的合成文件（全部经由 rin() 读入）；不读任何真实数据，不设置真实模式口令
#   用法：Rscript R/U68_run_A.R derived_local/U68/<run1|run2>（调试：manuscript/_u68_build/dev<k>）
#   输出：U68_program_exposure.csv、U68_program_traces.csv、U68_program_eligibility.csv、U68_run_A_log.md（运行日志与报告）
# ============================================================
OUT <- gsub("\\\\", "/", commandArgs(TRUE)[1]); stopifnot(!is.na(OUT), grepl("^(derived_local/U68/run[12]|manuscript/_u68_build/dev[0-9]+)$", OUT))   # 正式运行 run1、run2；调试运行写到 _u68_build（只含合成数据的结果）
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
CHK <- character()
if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) stop("停止：U_REAL_OUTCOME 不为空") else CHK <- c(CHK, "- U_REAL_OUTCOME 为空")
IN <- "manuscript/v4_input/U68_cases"; INB <- normalizePath(IN, winslash = "/", mustWork = TRUE)
IN_FILES <- c("cases.csv", "readings.csv", "vitaldb_cases.csv", "vitaldb_readings.csv")
rin <- function(f) { p <- normalizePath(file.path(IN, f), winslash = "/", mustWork = TRUE)
  if (!startsWith(p, paste0(INB, "/"))) stop("停止：输入路径不在 ", IN, "/ 之下：", f); p }
invisible(lapply(IN_FILES, rin))
CHK <- c(CHK, sprintf("- 输入路径检查通过：%d 个输入文件（%s）都在 `%s/` 之下；全部经由 rin() 读入", length(IN_FILES), paste(IN_FILES, collapse = "、"), IN))

# ---------- 冻结文件（HEAD 与 tag 逐字节相同；不同即停止） ----------
FROZEN <- data.frame(path = c("config.R", "U_moduleA_engine.R", "R_exposure_engine.R", "R/U28_lib_m.R", "R/U33_run.R", "R/UC0b3_exposure.R", "U3b_vitaldb_cohort_r2.R"),
  tag = c("v3-prereal-freeze-r2", "v3-prereal-freeze-r2", "c0b-exposure-r3", "u42-d3fix-r1", "u33-r1", "c0b-exposure-r3", "c0b-exposure-r3"),
  use = c("source（parse_dt）", "source（readings_to_iv、window_medians）", "source（bp_metrics、prep_bp_rows）", "source（模块 M，U42 更正后）",
          "只取第 22、29–30、33–40 行（G2 的常数与函数）", "只取第 59 行（纳入标准原式）", "只取第 107–112、114–115 行（VitalDB 纳入标准原式）"),
  md5 = c("3f3062ed9fdcf64b75d80a29684b69c3", "3dd8e49ad0a0092396683158807cd6b3", "4296304458e32cf478348f0e40d18087", "1afd9ab155700547bf5fc313752710ca",
          "105e431c06524a6b740cec264e3208c1", "77b9b0a19a88dabe280069b4ba96e005", "1e078e77a7ba95dd36d3636e985d7623"))
FROZEN$head <- unname(tools::md5sum(FROZEN$path)); stopifnot(identical(FROZEN$head, FROZEN$md5))
FROZEN$same_tag <- vapply(seq_len(nrow(FROZEN)), function(i) system2("git", c("diff", "--quiet", FROZEN$tag[i], "--", FROZEN$path[i])) == 0L, TRUE); stopifnot(all(FROZEN$same_tag))
source("config.R"); source("U_moduleA_engine.R"); source("R_exposure_engine.R"); source("R/U28_lib_m.R")
# U33 的 G2（只取定义行；U33 其余部分读真实数据，不 source）
U33L <- readLines("R/U33_run.R", encoding = "UTF-8"); G2_AT <- c(22, 29, 30, 33:40)
stopifnot(startsWith(U33L[22], "BASE_THR <- 65; G2_LO <- 10; G2_DIFF <- 5"), startsWith(U33L[29], "with_g2 <- function(f)"),
          startsWith(U33L[30], "m_readings_mover_g2 <- with_g2(m_readings_mover)"), startsWith(U33L[33], "g2_bad <- function(raw) {"), startsWith(U33L[40], "  list(drop = key %in% unique(key[bad])"))
eval(parse(text = U33L[G2_AT], encoding = "UTF-8"))
# 纳入标准原式（照抄：直接取冻结文件中的原文执行）
ELIG_M <- readLines("R/UC0b3_exposure.R", encoding = "UTF-8")[59]
stopifnot(identical(ELIG_M, "d[, coverage := monitored_min / case_min][, adequate := (!is.na(n_readings) & n_readings >= 10 & coverage >= 0.5) %in% TRUE]"))
U3BL <- readLines("U3b_vitaldb_cohort_r2.R", encoding = "UTF-8"); ELIG_V_AT <- c(107:112, 114:115); ELIG_V <- U3BL[ELIG_V_AT]
stopifnot(startsWith(U3BL[106], "T0 <- as.POSIXct(\"2000-01-01\", tz = \"UTC\")"), startsWith(U3BL[107], "win <- pool[, .(LOG_ID = as.character(caseid)"), startsWith(U3BL[109], "mk_bp <- function(r)"),
          startsWith(U3BL[111], "rd_min <- rd[val >= 20 & val <= 200"), startsWith(U3BL[112], "e_min <- bp_metrics(mk_bp(rd_min), win, carry = 15)"), startsWith(U3BL[113], "e_nat <- "),
          startsWith(U3BL[114], "e_min <- merge(e_min, win[, .(LOG_ID, win_min"), startsWith(U3BL[115], "e_min[, `:=`(coverage = monitored_min / win_min"))

# ---------- 输入（合成）与格式转换 ----------
cs <- fread(rin("cases.csv"), colClasses = "character"); rg <- fread(rin("readings.csv"), colClasses = "character")
vc <- fread(rin("vitaldb_cases.csv")); vr <- fread(rin("vitaldb_readings.csv"))
stopifnot(identical(names(rg), c("case_id", "time", "source", "map", "sbp", "dbp")), all(rg$source %in% c("ART", "NIBP")), !anyDuplicated(cs$case_id),
          all(c("case_id", "in_room", "out_room", "anes_start", "anes_end") %in% names(cs)), all(c("caseid", "casestart", "caseend", "anestart", "aneend") %in% names(vc)),
          identical(names(vr), c("caseid", "src", "sec", "val")), all(vr$src %in% c("ART", "NIBP")))
tt <- function(x, what) { x[x == ""] <- NA_character_; parse_dt(x, what) }
DISP_MAP <- c(ART = "MAP-ART A-line", NIBP = "NIBP - MAP")                        # 真实 MOVER 中两个直接 MAP 的名称（03_exposure_summary.txt）
DISP_PAIR <- c(ART = "BP-ART A-line", NIBP = "NIBP")                              # 真实 MOVER 中成对（收缩压/舒张压）记录的名称（同上）
k_map <- rg$map != ""; k_pair <- rg$sbp != "" & rg$dbp != ""; k_none <- !k_map & !k_pair
raw <- rbind(data.table(LOG_ID = rg$case_id, FLO_DISPLAY_NAME = unname(DISP_MAP[rg$source]), MEAS_VALUE = rg$map, RECORDED_TIME = rg$time)[k_map | k_none],
             data.table(LOG_ID = rg$case_id, FLO_DISPLAY_NAME = unname(DISP_PAIR[rg$source]), MEAS_VALUE = paste0(rg$sbp, "/", rg$dbp), RECORDED_TIME = rg$time)[k_pair])
local({ z <- prep_bp_rows(data.table(LOG_ID = "z", FLO_DISPLAY_NAME = c(DISP_MAP, DISP_PAIR), MEAS_VALUE = c("70", "70", "120/60", "120/60"), RECORDED_TIME = "2001-01-01 10:00:00"))
  stopifnot(identical(z$is_map, c(TRUE, TRUE, FALSE, FALSE)), identical(z$is_pair, c(FALSE, FALSE, TRUE, TRUE)), identical(z$source, c("有创动脉", "无创袖带", "有创动脉", "无创袖带")), isTRUE(all.equal(z$map, c(70, 70, 80, 80)))) })
rd <- m_readings_mover(copy(raw))
tm <- m_tm_mover(cs$case_id, tt(cs$in_room, "in_room"), tt(cs$out_room, "out_room"), tt(cs$anes_start, "anes_start"), tt(cs$anes_end, "anes_end"))
vr2 <- copy(vr)[, src := tolower(src)]                                             # VitalDB 的来源标签：ART → art、NIBP → nibp（提取文件中的写法）
rdV <- m_readings_vitaldb(vr2)
tmV <- m_tm_vitaldb(vc$caseid, vc$casestart, vc$caseend, vc$anestart, vc$aneend)

WARN <- character()
wcap <- function(label, expr) withCallingHandlers(expr, warning = function(w) { WARN <<- c(WARN, sprintf("%s：%s", label, conditionMessage(w))); invokeRestart("muffleWarning") })
.CAP <- new.env(); .FRZ <- list(m_count = m_count, m_d3 = m_d3, m_points = m_points)
m_count <- function(S, win) { .CAP$S <- S; .CAP$win <- win; .FRZ$m_count(S, win) }
m_d3 <- function(art_p, win, phase_min) { r <- .FRZ$m_d3(art_p, win, phase_min); .CAP$IV <- r; r }
m_points <- function(rd, win, floor_min = FALSE) { r <- .FRZ$m_points(rd, win, floor_min); .CAP$pp <- r; r }
cls_gt <- function(H, U) ifelse(H > 15, "flagged", ifelse(H + U <= 15, "not_flagged", "indeterminate"))
cls_ge <- function(H, U) ifelse(H >= 15, "flagged", ifelse(H + U < 15, "not_flagged", "indeterminate"))
B2C <- c(flag = "flagged", noflag = "not_flagged", indet = "indeterminate")

# ---------- 一个人群（MOVER 或 VitalDB）的全部实现方式 ----------
# IMPL：impl、set（all / art / H15）、inp（reg / g2）、src、cf、res、sep；fl：MOVER 规格一侧取整；T0：秒 → POSIXct 的原点
run_pop <- function(pop, rd, tm, fl, T0, IMPL, ALT = list()) {
  ids <- tm$LOG_ID; W <- m_windows(rd, tm); INP <- c(list(reg = list(rd = rd, W = W)), ALT)
  tn <- function(x) as.numeric(x) - as.numeric(T0)
  bpE <- rd[, .(LOG_ID, t = T0 + t, map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))]
  winE <- tm[!is.na(eng_ws), .(LOG_ID, win_start = T0 + eng_ws, win_end = T0 + eng_we)]
  kb <- length(as.list(body(bp_metrics)))
  invisible(trace("bp_metrics", tracer = quote(.CAP$b <- data.table::copy(b)), at = kb, print = FALSE, where = globalenv()))
  ev <- wcap(paste(pop, "ENG"), bp_metrics(bpE, winE, carry = 15))
  untrace("bp_metrics", where = globalenv()); bE <- .CAP$b
  art_ref <- ev[bp_source == "有创动脉"]$LOG_ID; ART <- setNames(ids %in% art_ref, ids)
  EM <- wcap(paste(pop, "模块 M 引擎组合（核对用）"), m_run(rd, W, "eng", "eng", CARRY_ENG, "full", FALSE, FALSE))
  set_ids <- function(s) switch(s, all = ids, art = ids[ART], H15 = intersect("H15", ids))
  RUN <- lapply(seq_len(nrow(IMPL)), function(i) { x <- IMPL[i, ]; inp <- INP[[x$inp]]
    if (is.null(inp)) return(list(ok = FALSE, why = ALT_WHY[[x$inp]]))
    s <- set_ids(x$set); rdx <- inp$rd[LOG_ID %in% s]; Wx <- inp$W[LOG_ID %in% s]; .CAP$IV <- NULL; .CAP$S <- NULL
    o <- tryCatch(wcap(paste(pop, x$impl), m_run(rdx, Wx, "spec", x$src, x$cf, x$res, x$sep, fl)), error = function(e) e)
    if (inherits(o, "error")) return(list(ok = FALSE, why = paste("冻结函数报错：", conditionMessage(o))))
    list(ok = TRUE, o = o, W = Wx, seg = copy(.CAP$S$seg), win = copy(.CAP$win), IV = if (is.null(.CAP$IV)) NULL else copy(.CAP$IV), pp = copy(.CAP$pp$p)) })
  names(RUN) <- IMPL$impl
  why_spec <- function(cid, Wx) { w <- Wx[LOG_ID == cid]
    if (!nrow(w) || is.na(w$spec_lo) || is.na(w$spec_we)) "specification window not defined (m_windows: lower bound or end missing)" else
      "specification window not defined (m_windows: no valid reading at or after the later of anaesthesia start and in-room up to the end, or start not before end)" }
  row1 <- function(cid, impl, Wm, H, cov, U, note) data.table(pop = pop, case_id = cid, impl = impl, art_line = ART[[cid]], Wm = Wm, Hm = H, NHm = cov - H, Um = U, note = note)
  R <- list()
  for (cid in ids) { w <- tm[LOG_ID == cid]; e <- ev[LOG_ID == cid]
    R[[length(R) + 1]] <- if (is.na(w$eng_ws)) row1(cid, "ENG", NA, NA, NA, NA, "engine window not defined (m_tm)") else if (!nrow(e))
      row1(cid, "ENG", NA, NA, NA, NA, "bp_metrics returned no row (no valid reading in the engine window)") else {
      Wm <- (w$eng_we - w$eng_ws) / 60
      row1(cid, "ENG", Wm, e$min_below, e$monitored_min, Wm - e$monitored_min, sprintf("bp_metrics (carry 15; source %s); U_min derived as W - monitored_min; NH_min = monitored_min - min_below", if (e$bp_source == "有创动脉") "invasive" else "cuff")) } }
  for (k in names(RUN)) { x <- IMPL[IMPL$impl == k, ]; X <- RUN[[k]]
    for (cid in set_ids(x$set)) {
      if (!X$ok) { R[[length(R) + 1]] <- row1(cid, k, NA, NA, NA, NA, paste("未运行：", X$why)); next }
      r <- X$o[LOG_ID == cid]
      R[[length(R) + 1]] <- if (!nrow(r)) row1(cid, k, NA, NA, NA, NA, why_spec(cid, X$W)) else {
        chk <- B2C[[r$gt_bound]] == cls_gt(r$H, r$U) && B2C[[r$ge_bound]] == cls_ge(r$H, r$U) && r$gt == (r$H > 15) && r$ge == (r$H >= 15)
        row1(cid, k, r$dur, r$H, r$cov, r$U, if (chk) "" else "flag/class differ from m_count's own gt/ge/bound") } } }
  RES <- rbindlist(R); RES[, ord := match(impl, c("ENG", IMPL$impl))]; setorder(RES, case_id, ord)
  # 时间段
  CAND <- function(k, art_src) { x <- IMPL[IMPL$impl == k, ]; d3 <- x$res != "full"
    if (x$src == "eng") { if (d3) { if (art_src) "MED" else "NIBP" } else { if (art_src) "ART" else "NIBP" } } else if (d3) c("MED", "NIBP") else c("ART", "NIBP") }
  origin_of <- function(cid, a, v, cand, pp, IV) { o <- character()
    if ("MED" %in% cand && !is.null(IV)) { m <- IV[LOG_ID == cid & t0 <= a & a < t1]; if (nrow(m) && any(abs(m$map - v) < 1e-9)) o <- c(o, "MED") }
    for (s in intersect(cand, c("ART", "NIBP"))) { p <- pp[LOG_ID == cid & src == (if (s == "ART") "art" else "cuff") & t <= a + 1e-9]
      if (nrow(p) && abs(p$map[which.max(p$t)] - v) < 1e-9) o <- c(o, s) }
    if (length(o)) paste(o, collapse = "|") else "?" }
  tile <- function(cid, impl, ws, we, seg) {
    out <- list(); cur <- ws; ok <- TRUE
    for (i in seq_len(nrow(seg))) { s <- seg[i]; if (s$a < cur - 1e-9 || s$b > we + 1e-9) ok <- FALSE
      if (s$a > cur + 1e-9) out[[length(out) + 1]] <- data.table(a = cur, b = s$a, state = "U", v = NA_real_, origin = "")
      out[[length(out) + 1]] <- data.table(a = s$a, b = s$b, state = if (s$v < THR) "H" else "NH", v = s$v, origin = s$origin); cur <- s$b }
    if (we > cur + 1e-9) out[[length(out) + 1]] <- data.table(a = cur, b = we, state = "U", v = NA_real_, origin = "")
    x <- rbindlist(out); if (!nrow(x)) x <- data.table(a = ws, b = we, state = "U", v = NA_real_, origin = "")
    g <- cumsum(c(TRUE, !(abs(x$a[-1] - x$b[-nrow(x)]) < 1e-9 & x$state[-1] == x$state[-nrow(x)] & ((is.na(x$v[-1]) & is.na(x$v[-nrow(x)])) | (!is.na(x$v[-1]) & !is.na(x$v[-nrow(x)]) & x$v[-1] == x$v[-nrow(x)])) & x$origin[-1] == x$origin[-nrow(x)])))
    x <- x[, .(a = a[1], b = b[.N], state = state[1], v = v[1], origin = origin[1]), by = .(g = g)][, g := NULL]
    list(tr = x[, .(pop = pop, case_id = cid, impl = impl, a, b, state, v, origin)], ok = ok) }
  TR <- list(); TOK <- list()
  for (cid in ids) { w <- tm[LOG_ID == cid]; if (is.na(w$eng_ws) || !nrow(ev[LOG_ID == cid])) next
    s <- bE[LOG_ID == cid & dur > 0, .(a = tn(t), b = tn(t_stop), v = map, origin = fifelse(source == "有创动脉", "ART", "NIBP"))]; setorder(s, a)
    z <- tile(cid, "ENG", w$eng_ws, w$eng_we, s); TR[[length(TR) + 1]] <- z$tr; TOK[[length(TOK) + 1]] <- data.table(case_id = cid, impl = "ENG", ok = z$ok) }
  for (k in names(RUN)) { X <- RUN[[k]]; if (!X$ok) next
    for (cid in unique(X$o$LOG_ID)) { w <- X$win[LOG_ID == cid]; a_s <- X$o[LOG_ID == cid]$art_src
      s <- X$seg[LOG_ID == cid, .(a, b, v)]; setorder(s, a); s[, origin := vapply(seq_len(.N), function(i) origin_of(cid, a[i], v[i], CAND(k, a_s), X$pp, X$IV), "")]
      z <- tile(cid, k, w$ws, w$we, s); TR[[length(TR) + 1]] <- z$tr; TOK[[length(TOK) + 1]] <- data.table(case_id = cid, impl = k, ok = z$ok) } }
  TRS <- rbindlist(TR); TRS[, ord := match(impl, c("ENG", IMPL$impl))]; setorder(TRS, case_id, ord, a)
  ce <- merge(ev[, .(LOG_ID, Hb = min_below, srcb = bp_source == "有创动脉")], EM[, .(LOG_ID, Hm = H, srcm = art_src)], by = "LOG_ID", all = TRUE)
  list(RES = RES, TRS = TRS, TOKS = rbindlist(TOK), ce = ce, art_ref = art_ref, W = W) }

# ---------- MOVER ----------
IMPL_M <- data.frame(impl = c("SPEC", "SPEC_ORD2", "SPEC_CF15", "F_inv_5_full", "F_inv_15_full", "F_hi_5_med0", "SPEC_G2"),
                     set = c("all", "all", "all", "art", "art", "art", "H15"), inp = c("reg", "reg", "reg", "reg", "reg", "reg", "g2"),
                     src = c("spec", "spec", "spec", "eng", "eng", "spec", "spec"), cf = c(5, 5, 15, 5, 15, 5, 5), res = c("full", "full", "full", "full", "full", "0", "full"),
                     sep = c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
ALT_WHY <- list(g2 = "")
G2 <- tryCatch({ g <- g2_bad(copy(raw)); rd2 <- m_readings_mover_g2(copy(raw[!g$drop])); list(rd = rd2, W = m_windows(rd2, tm), n_bad = nrow(g$readings), n_drop = sum(g$drop)) }, error = function(e) e)
if (inherits(G2, "error")) { ALT_WHY$g2 <- paste("U33 的 G2 函数报错：", conditionMessage(G2)); ALT_M <- list() } else ALT_M <- list(g2 = G2[c("rd", "W")])
PM <- run_pop("MOVER", rd, tm, TRUE, as.POSIXct(0, origin = "1970-01-01", tz = "UTC"), IMPL_M, ALT_M)
# ---------- VitalDB ----------
IMPL_V <- data.frame(impl = c("SPEC", "SPEC_ORD2"), set = "all", inp = "reg", src = "spec", cf = 5, res = "full", sep = c(FALSE, TRUE))
PV <- run_pop("VitalDB", rdV, tmV, FALSE, as.POSIXct("2000-01-01", tz = "UTC"), IMPL_V)

# ---------- 结果表 ----------
RES <- rbind(PM$RES, PV$RES)
RES[, `:=`(flag_gt15 = Hm > 15, flag_ge15 = Hm >= 15, class_gt15 = cls_gt(Hm, Um), class_ge15 = cls_ge(Hm, Um))]
f2 <- function(x) ifelse(is.na(x), "NA", sprintf("%.2f", x)); fl <- function(x) ifelse(is.na(x), "NA", ifelse(x, "TRUE", "FALSE")); fc <- function(x) ifelse(is.na(x), "NA", x)
OUTR <- RES[, .(case_id, impl, art_line = fl(art_line), W_min = f2(Wm), H_min = f2(Hm), NH_min = f2(NHm), U_min = f2(Um), flag_gt15 = fl(flag_gt15), flag_ge15 = fl(flag_ge15),
                class_gt15 = fc(class_gt15), class_ge15 = fc(class_ge15), notes = note)]
fwrite(OUTR, file.path(OUT, "U68_program_exposure.csv"))
TRS <- rbind(PM$TRS, PV$TRS)
hmsM <- function(x) format(as.POSIXct(x, origin = "1970-01-01", tz = "UTC"), "%H:%M:%S")
fwrite(TRS[, .(case_id, impl, start = ifelse(pop == "MOVER", hmsM(a), as.character(a)), end = ifelse(pop == "MOVER", hmsM(b), as.character(b)), state,
               value = ifelse(is.na(v), "", as.character(round(v, 4))), origin)], file.path(OUT, "U68_program_traces.csv"))

# ---------- 纳入标准 ----------
# MOVER：R/UC0b3_exposure.R 第 57–59 行的写法（第 56 行的 uc0_windows 要解析入院时间一列，合成输入没有；时间窗与 case_min 改用 m_tm_mover 的引擎时间窗，定义相同）
bpEl <- prep_bp_rows(copy(raw))
d <- tm[, .(LOG_ID, win_start = as.POSIXct(eng_ws, origin = "1970-01-01", tz = "UTC"), win_end = as.POSIXct(eng_we, origin = "1970-01-01", tz = "UTC"), case_min = (eng_we - eng_ws) / 60)]
e <- wcap("MOVER 纳入标准", bp_metrics(bpEl[LOG_ID %in% d$LOG_ID], d[, .(LOG_ID, win_start, win_end)], 15))
d <- merge(d, e, by = "LOG_ID", all.x = TRUE)
eval(parse(text = ELIG_M, encoding = "UTF-8"))
ELM <- d[, .(case_id = LOG_ID, cohort = "MOVER", n_readings, monitored_min, case_min, coverage, adequate, bp_source)]
# VitalDB：U3b_vitaldb_cohort_r2.R 第 107–112、114–115 行原文（第 113 行 e_nat 不需要），在合成的 pool（时间界限）与 rd（提取的读数）上执行
EV3 <- new.env(parent = globalenv()); EV3$pool <- copy(vc); EV3$rd <- copy(vr2); EV3$T0 <- as.POSIXct("2000-01-01", tz = "UTC")
wcap("VitalDB 纳入标准", eval(parse(text = ELIG_V, encoding = "UTF-8"), envir = EV3))
ELV <- merge(data.table(LOG_ID = as.character(vc$caseid)), EV3$e_min, by = "LOG_ID", all.x = TRUE)[, .(case_id = LOG_ID, cohort = "VitalDB", n_readings, monitored_min, case_min = win_min, coverage, adequate, bp_source)]
EL <- rbind(ELM, ELV); EL[, bp_source := fifelse(is.na(bp_source), NA_character_, fifelse(bp_source == "有创动脉", "invasive", "cuff"))]
setorder(EL, cohort, case_id)
fwrite(EL, file.path(OUT, "U68_program_eligibility.csv"), na = "NA")

# ---------- 自检 ----------
ck_sum <- RES[!is.na(Wm), .(case_id, impl, dd = abs(Wm - (Hm + NHm + Um)))]
TS <- TRS[, .(Wt = sum(b - a) / 60, Ht = sum((b - a)[state == "H"]) / 60, NHt = sum((b - a)[state == "NH"]) / 60, Ut = sum((b - a)[state == "U"]) / 60), by = .(pop, case_id, impl)]
ck_tr <- merge(RES[!is.na(Wm), .(pop, case_id, impl, Wm, Hm, NHm, Um)], TS, by = c("pop", "case_id", "impl"), all.x = TRUE)
ck_tr[, ok := !is.na(Wt) & abs(Wm - Wt) < 1e-9 & abs(Hm - Ht) < 1e-9 & abs(NHm - NHt) < 1e-9 & abs(Um - Ut) < 1e-9]
TOKS <- rbind(PM$TOKS, PV$TOKS); CE <- rbind(PM$ce[, pop := "MOVER"], PV$ce[, pop := "VitalDB"])
NA_ROWS <- RES[is.na(Wm), .(case_id, impl, note)]

# ---------- 运行日志与报告 ----------
nconv <- rg[, .(直接MAP = sum(map != ""), 收缩压舒张压 = sum(sbp != "" & dbp != ""), 两者都空 = sum(map == "" & !(sbp != "" & dbp != ""))), by = case_id][收缩压舒张压 > 0 | 两者都空 > 0]
L <- c("# U68 A：暴露算法——冻结函数对合成测例的程序结果（运行日志与报告）", "",
  "计划 `protocol/U68_plan.md` 第 2 节（tag u68-plan-r1）。输入为合成数据 `manuscript/v4_input/U68_cases/`。程序给出什么就报告什么；与期望值的比较在 tag u68-program-r1 之后另做。", "",
  "## 0. 运行前的检查", "", CHK, "",
  "## 1. 冻结文件（运行时核对 MD5，并与 tag 比较）", "", "| 文件 | tag | 用法 | MD5（HEAD） | 与 tag 逐字节相同 |", "|---|---|---|---|---|",
  sprintf("| `%s` | %s | %s | %s | %s |", FROZEN$path, FROZEN$tag, FROZEN$use, FROZEN$head, ifelse(FROZEN$same_tag, "是", "否")), "",
  "## 2. 各实现方式调用的函数与参数", "", "| 人群 | impl | 调用 | 病例 |", "|---|---|---|---|",
  "| MOVER、VitalDB | ENG | `bp_metrics(bp, win, carry = 15)`，其余参数为默认值；`win` = `m_tm_mover` / `m_tm_vitaldb` 的引擎时间窗；VitalDB 的读数为 `m_readings_vitaldb` 的每分钟中位数序列（v1.1 的写法，`R/U28_m.R` 第 19–21 行） | 全部 |",
  sprintf("| MOVER | %s | `m_run(%s, %s, \"spec\", \"%s\", %d, \"%s\", %s, TRUE)` | %s |", IMPL_M$impl, ifelse(IMPL_M$inp == "g2", "rd2", ifelse(IMPL_M$set == "art", "rda", "rd")),
          ifelse(IMPL_M$inp == "g2", "W2", ifelse(IMPL_M$set == "art", "Wa", "W")), IMPL_M$src, as.integer(IMPL_M$cf), IMPL_M$res, ifelse(IMPL_M$sep, "TRUE", "FALSE"),
          c(all = "全部", art = "动脉线病例", H15 = "只算 H15")[IMPL_M$set]),
  sprintf("| VitalDB | %s | `m_run(rdV, WV, \"spec\", \"spec\", 5, \"full\", %s, FALSE)` | 全部 |", IMPL_V$impl, ifelse(IMPL_V$sep, "TRUE", "FALSE")), "",
  sprintf("- 动脉线条件：`bp_metrics` 的 `bp_source == \"有创动脉\"`（写法同 U41 与 `R/U28_m.R`）。MOVER 动脉线病例 %d 个：%s；VitalDB %d 个：%s。", length(PM$art_ref), paste(sort(PM$art_ref), collapse = "、"),
          length(PV$art_ref), if (length(PV$art_ref)) paste(sort(PV$art_ref), collapse = "、") else "无"),
  "- `rda`、`Wa`：动脉线病例的读数与规格时间窗（同 `m_population`）。",
  if (inherits(G2, "error")) sprintf("- SPEC_G2：未运行（%s）。", ALT_WHY$g2) else
    sprintf("- SPEC_G2：从 `R/U33_run.R` 取第 22、29–30、33–40 行（常数 `G2_LO = 10`、`G2_DIFF = 5`；`with_g2`、`m_readings_mover_g2`、`g2_bad`）执行；`rd2 = m_readings_mover_g2(raw[!g2_bad(raw)$drop])`，`W2 = m_windows(rd2, tm)`（同 U33 第 64 行起的写法）。合成输入中被 `g2_bad` 判为收缩压与舒张压相差 <5 mmHg 的读数 %d 个，剔除原始行 %d 行。", G2$n_bad, G2$n_drop), "",
  "## 3. 格式转换（不改变任何数值）", "",
  sprintf("- 直接 MAP 的读数 → 流程表行：`FLO_DISPLAY_NAME` = `%s`（ART）或 `%s`（NIBP），`MEAS_VALUE` = map，`RECORDED_TIME` = time，`LOG_ID` = case_id。", DISP_MAP[["ART"]], DISP_MAP[["NIBP"]]),
  sprintf("- 收缩压/舒张压读数（`map` 为空，`sbp`、`dbp` 有值）→ `FLO_DISPLAY_NAME` = `%s`（ART）或 `%s`（NIBP），`MEAS_VALUE` = `<sbp>/<dbp>`。这是真实 MOVER 中成对记录的名称（`output_safe/03_exposure_summary.txt`）；`prep_bp_rows` 的识别已用 4 行合成记录核对（直接 MAP 与成对、来源、换算 (收缩压 + 2 × 舒张压)/3）。", DISP_PAIR[["ART"]], DISP_PAIR[["NIBP"]]),
  sprintf("- 读数：输入 %d 条（直接 MAP %d 条、收缩压/舒张压 %d 条、两者都空 %d 条，两者都空的按直接 MAP 写入，`prep_bp_rows` 解析为缺失后去掉）；流程表行 %d 行；`m_readings_mover` 之后 %d 条（有创 %d、袖带 %d）。",
          nrow(rg), sum(k_map), sum(k_pair), sum(k_none), nrow(raw), nrow(rd), sum(rd$src == "art"), sum(rd$src == "cuff")),
  if (nrow(nconv)) c("", "  含收缩压/舒张压或空读数的病例：", "", "  | case_id | 直接 MAP | 收缩压/舒张压 | 两者都空 |", "  |---|---|---|---|", sprintf("  | %s | %d | %d | %d |", nconv$case_id, nconv$直接MAP, nconv$收缩压舒张压, nconv$两者都空), "") else character(),
  "- 同一时刻的两条记录都保留（同 README）；同一来源同一时刻有直接 MAP 时只用直接 MAP，是冻结函数自己的规则（`bp_metrics`、`m_points`）。",
  "- 病例时间：`parse_dt`（`%Y-%m-%d %H:%M:%OS`，UTC 读入，只用作钟面时间）；空格为缺失。→ `m_tm_mover` → `m_windows`。",
  sprintf("- VitalDB：来源标签 `ART` → `art`、`NIBP` → `nibp`（提取文件中的写法）；时间为相对 casestart 的秒。原始值 %d 条，每分钟中位数序列 %d 条。轨迹文件中 VitalDB 的 start、end 为秒，MOVER 为钟面时间。", nrow(vr), nrow(rdV)),
  "- 各列：模块 M 的 W、H、U 取 `m_count` 的 `dur`、`H`、`U`，NH = `cov` − `H`；ENG 的 W 为引擎时间窗长度，H = `min_below`，NH = `monitored_min` − `min_below`，U = W − `monitored_min`。flag 与 class 由 H、U 计算（>15 与 ≥15）。分钟保留 2 位小数。",
  "- 时间段：模块 M 取 `m_count` 的输入 `S$seg`；ENG 取 `bp_metrics` 的中间表 b（用 `trace()` 在汇总前另存，计算不变）的每个读数 [t, t_stop)。origin 按数值反查，只是标签（同 U41）。", "",
  "## 4. 纳入标准", "",
  "MOVER：`bp_metrics(prep_bp_rows 的结果, 引擎时间窗, 15)`，与 `case_min`（引擎时间窗长度）合并（`all.x = TRUE`），然后执行 `R/UC0b3_exposure.R` 第 59 行原文：", "", "```r", ELIG_M, "```", "",
  "第 56 行的 `uc0_windows()` 要解析入院时间一列，合成输入没有，所以时间窗与 `case_min` 改用 `m_tm_mover()` 的引擎时间窗（进出手术室，缺失时麻醉起止；起止颠倒为缺失；定义同 `uc0_windows`）。", "",
  "VitalDB：在合成的 `pool`（vitaldb_cases）与 `rd`（vitaldb_readings，来源标签转为小写）上执行 `U3b_vitaldb_cohort_r2.R` 第 107–112、114–115 行原文（第 106 行的 T0 相同；第 113 行 `e_nat` 不需要）。指令写第 125–131 行；当前文件中这段代码在第 107–115 行。", "", "```r", ELIG_V, "```", "",
  "`U68_program_eligibility.csv` 的 `case_min` 对 VitalDB 为 `win_min`；`bp_metrics` 没有返回行的病例 n_readings 等为 NA，合格为 FALSE（MOVER 原式中的 `%in% TRUE`；VitalDB 原式没有这一步，NA 照原样写出）。", "",
  "## 5. NA 的行", "", if (nrow(NA_ROWS)) c("| case_id | impl | 原因 |", "|---|---|---|", sprintf("| %s | %s | %s |", NA_ROWS$case_id, NA_ROWS$impl, NA_ROWS$note)) else "无。", "",
  "## 6. 自检（同 U41 第 A.4 节；不通过只报告）", "",
  sprintf("- 每行 W = H + NH + U（差 <1e-9 分钟）：%d 行中 %d 行成立。", nrow(ck_sum), sum(ck_sum$dd < 1e-9)),
  sprintf("- 时间段铺满时间窗且互不重叠：%d 组中 %d 组成立；各状态时长之和等于结果表的 W、H、NH、U：%d 组中 %d 组成立。", nrow(TOKS), sum(TOKS$ok), nrow(ck_tr), sum(ck_tr$ok)),
  sprintf("- flag 与 class 与 `m_count` 自己的判定相同：模块 M 的 %d 行中 %d 行（不同的行在 notes 中注明）。", sum(RES$impl != "ENG" & !is.na(RES$Wm)), sum(RES$impl != "ENG" & !is.na(RES$Wm) & RES$note == "")),
  vapply(c("MOVER", "VitalDB"), function(p) { x <- CE[pop == p]; both <- x[!is.na(Hb) & !is.na(Hm)]; one <- x[is.na(Hb) != is.na(Hm)]
    sprintf("- ENG（`bp_metrics`）与模块 M 引擎组合（`m_run(rd, W, \"eng\", \"eng\", 15, \"full\", FALSE, FALSE)`）逐例比较，%s：两者都有结果 %d 例，其中 H 相同 %d 例、来源相同 %d 例；只有一方有结果 %d 例%s。",
            p, nrow(both), sum(abs(both$Hb - both$Hm) < 1e-9), sum(both$srcb == both$srcm), nrow(one),
            if (nrow(one)) paste0("（", paste(sprintf("%s：%s", one$LOG_ID, ifelse(is.na(one$Hb), sprintf("`bp_metrics` 没有返回行，模块 M 给出 H = %.2f", one$Hm), "模块 M 没有返回行")), collapse = "；"), "）") else "") }, ""),
  sprintf("- origin 写 `?` 的时间段：%d 个；含多个来源（`|`）的：%d 个。", sum(TRS$origin == "?"), sum(grepl("|", TRS$origin, fixed = TRUE))), "",
  sprintf("U68_program_exposure.csv %d 行；U68_program_traces.csv %d 行；U68_program_eligibility.csv %d 行。", nrow(OUTR), nrow(TRS), nrow(EL)), "",
  "## 7. 冻结函数运行中的警告（只记录，没有处理）", "",
  if (length(WARN)) { tw <- table(WARN); c("| 来源：内容 | 次数 |", "|---|---|", sprintf("| %s | %d |", names(tw), as.integer(tw))) } else "无。", "",
  sprintf("R %s；data.table %s。", paste(R.version$major, R.version$minor, sep = "."), as.character(packageVersion("data.table"))))
writeLines(L, file.path(OUT, "U68_run_A_log.md"), useBytes = TRUE)
cat(sprintf("U68 A: exposure %d rows, traces %d, eligibility %d, NA rows %d, sum-check %d/%d, trace-check %d/%d\n", nrow(OUTR), nrow(TRS), nrow(EL), nrow(NA_ROWS),
            sum(ck_sum$dd < 1e-9), nrow(ck_sum), sum(ck_tr$ok), nrow(ck_tr)))
