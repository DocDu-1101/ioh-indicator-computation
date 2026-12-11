# ============================================================
# U41 A：算法验收——用冻结的函数跑合成测例（计划 protocol/U41_plan.md 第 A 节，运行前提交 34ebd35）
#   只做三件事：把合成输入转换成冻结函数需要的结构；按 TASK_README.md 的清单调用冻结函数；收集输出。不重新实现任何计时逻辑
#   冻结文件：R_exposure_engine.R（c0b-exposure-r3）、R/U28_lib_m.R 与 U_moduleA_engine.R、config.R（v3-prereal-freeze-r2）；HEAD 与 tag 逐字节相同，运行时再核对 MD5
#   时间段只来自冻结函数自己的中间结果：模块 M 把 m_count、m_d3、m_points 各包一层（只另存参数或返回值，原样调用冻结函数）；
#     bp_metrics 用 trace() 在最后一步之前另存中间表 b（计算不变）。origin 按数值反查，只是标签
#   全部是合成数据（manuscript/v4_input/U41_testcases/），不涉及任何真实数据
#   用法：Rscript R/U41_acceptance_run.R <输出文件夹> → results.csv、traces.csv、run.md
# ============================================================
OUT <- commandArgs(TRUE)[1]; stopifnot(!is.na(OUT)); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
FROZEN <- data.frame(path = c("R_exposure_engine.R", "R/U28_lib_m.R", "U_moduleA_engine.R", "config.R"),
                     tag = c("c0b-exposure-r3", "u42-d3fix-code-r1（更正后）", "v3-prereal-freeze-r2", "v3-prereal-freeze-r2"),
                     md5 = c("4296304458e32cf478348f0e40d18087", "1afd9ab155700547bf5fc313752710ca", "3dd8e49ad0a0092396683158807cd6b3", "3f3062ed9fdcf64b75d80a29684b69c3"))
FROZEN$head <- unname(tools::md5sum(FROZEN$path)); stopifnot(identical(FROZEN$head, FROZEN$md5))
source("config.R"); source("U_moduleA_engine.R"); source("R_exposure_engine.R"); source("R/U28_lib_m.R")

# ---------- 输入（合成） ----------
TD <- file.path("manuscript", "v4_input", "U41_testcases")
cs <- fread(file.path(TD, "cases.csv"), colClasses = "character"); rg <- fread(file.path(TD, "readings.csv"), colClasses = "character")
stopifnot(all(rg$source %in% c("ART", "NIBP")), !anyDuplicated(cs$case_id))
tt <- function(x, what) { x[x == ""] <- NA_character_; parse_dt(x, what) }
# 第 1 步：读数 → MOVER 流程表行（真实 MOVER 中两个直接 MAP 的名称）→ m_readings_mover（prep_bp_rows + 20–200 mmHg）
DISP <- c(ART = "MAP-ART A-line", NIBP = "NIBP - MAP")
raw <- data.table(LOG_ID = rg$case_id, FLO_DISPLAY_NAME = unname(DISP[rg$source]), MEAS_VALUE = rg$map, RECORDED_TIME = rg$time)
rd <- m_readings_mover(raw)
# 时间界限与规格时间窗
tm <- m_tm_mover(cs$case_id, tt(cs$in_room, "in_room"), tt(cs$out_room, "out_room"), tt(cs$anes_start, "anes_start"), tt(cs$anes_end, "anes_end"))
W <- m_windows(rd, tm)

# 冻结函数运行中的警告：只记录（来源与内容），不改变计算
WARN <- character()
wcap <- function(label, expr) withCallingHandlers(expr, warning = function(w) { WARN <<- c(WARN, sprintf("%s：%s", label, conditionMessage(w))); invokeRestart("muffleWarning") })

# ---------- 收集中间结果：包一层，原样调用冻结函数 ----------
.CAP <- new.env(); .FRZ <- list(m_count = m_count, m_d3 = m_d3, m_points = m_points)
m_count <- function(S, win) { .CAP$S <- S; .CAP$win <- win; .FRZ$m_count(S, win) }
m_d3 <- function(art_p, win, phase_min) { r <- .FRZ$m_d3(art_p, win, phase_min); .CAP$IV <- r; r }
m_points <- function(rd, win, floor_min = FALSE) { r <- .FRZ$m_points(rd, win, floor_min); .CAP$pp <- r; r }

# ---------- ENG：冻结的引擎 bp_metrics（写法同 R/U28_m.R、tests/test_U28_pipeline.R） ----------
P2 <- function(x) as.POSIXct(x, origin = "1970-01-01", tz = "UTC")
bpE <- rd[, .(LOG_ID, t = P2(t), map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))]
winE <- tm[!is.na(eng_ws), .(LOG_ID, win_start = P2(eng_ws), win_end = P2(eng_we))]
kb <- length(as.list(body(bp_metrics)))                                                   # 最后一步（汇总）之前：中间表 b 已有 t、t_stop、dur
invisible(trace("bp_metrics", tracer = quote(.CAP$b <- data.table::copy(b)), at = kb, print = FALSE, where = globalenv()))
ev <- wcap("ENG", bp_metrics(bpE, winE, carry = 15))
untrace("bp_metrics", where = globalenv())
bE <- .CAP$b
art_ref <- ev[bp_source == "有创动脉"]$LOG_ID                                              # 动脉线条件（R/U28_m.R 写法）
ART <- setNames(cs$case_id %in% art_ref, cs$case_id)
# 模块 M 的引擎组合（m_population 中的核对：逐台重现冻结的引擎分钟数）
EM <- wcap("模块 M 引擎组合（核对用）", m_run(rd, W, "eng", "eng", CARRY_ENG, "full", FALSE, FALSE))

# ---------- 模块 M 的各实现方式 ----------
IMPL <- rbind(data.frame(impl = "SPEC", all = TRUE, src = "spec", cf = 5, res = "full", sep = FALSE),
              data.frame(impl = "SPEC_ORD2", all = TRUE, src = "spec", cf = 5, res = "full", sep = TRUE),
              do.call(rbind, lapply(c("inv", "hi"), function(s) do.call(rbind, lapply(c(15, 5), function(cfv) do.call(rbind, lapply(c("full", "med0"), function(r)
                data.frame(impl = sprintf("F_%s_%d_%s", s, cfv, r), all = FALSE, src = if (s == "inv") "eng" else "spec", cf = cfv, res = if (r == "full") "full" else "0", sep = FALSE))))))),
              data.frame(impl = sprintf("SPEC_med_s%d", 1:4), all = FALSE, src = "spec", cf = 5, res = as.character(1:4), sep = FALSE))
rda <- rd[LOG_ID %in% art_ref]; Wa <- W[LOG_ID %in% art_ref]
RUN <- lapply(seq_len(nrow(IMPL)), function(i) { x <- IMPL[i, ]; .CAP$IV <- NULL; .CAP$S <- NULL
  res <- if (x$res == "full") "full" else if (x$res == "0") "0" else as.numeric(x$res)           # m_population：组合用 "0"，五个起点用数值
  o <- wcap(x$impl, if (x$all) m_run(rd, W, "spec", x$src, x$cf, res, x$sep, TRUE) else m_run(rda, Wa, "spec", x$src, x$cf, res, x$sep, TRUE))
  list(o = o, seg = copy(.CAP$S$seg), win = copy(.CAP$win), IV = if (is.null(.CAP$IV)) NULL else copy(.CAP$IV), pp = copy(.CAP$pp$p)) }); names(RUN) <- IMPL$impl

# ---------- 结果表 ----------
cls_gt <- function(H, U) ifelse(H > 15, "flagged", ifelse(H + U <= 15, "not_flagged", "indeterminate"))
cls_ge <- function(H, U) ifelse(H >= 15, "flagged", ifelse(H + U < 15, "not_flagged", "indeterminate"))
B2C <- c(flag = "flagged", noflag = "not_flagged", indet = "indeterminate")
why_spec <- function(id) { w <- W[LOG_ID == id]
  if (!nrow(w) || is.na(w$spec_lo) || is.na(w$spec_we)) "specification window not defined (m_windows: lower bound or end missing)" else
    "specification window not defined (m_windows: no valid reading at or after the later of anaesthesia start and in-room up to the end, or start not before end)" }
row1 <- function(id, impl, Wm, H, cov, U, note) data.table(case_id = id, impl = impl, art_line = ART[[id]], W = Wm, H = H, NH = cov - H, U = U, note = note)
R <- list()
for (id in cs$case_id) {                                                                   # ENG
  w <- tm[LOG_ID == id]; e <- ev[LOG_ID == id]
  R[[length(R) + 1]] <- if (is.na(w$eng_ws)) row1(id, "ENG", NA, NA, NA, NA, "engine window not defined (m_tm_mover)") else if (!nrow(e))
    row1(id, "ENG", NA, NA, NA, NA, "bp_metrics returned no row (no valid reading in the engine window)") else {
    Wm <- (w$eng_we - w$eng_ws) / 60
    row1(id, "ENG", Wm, e$min_below, e$monitored_min, Wm - e$monitored_min, sprintf("bp_metrics (carry 15; source %s); U_min derived as W - monitored_min; NH_min = monitored_min - min_below", if (e$bp_source == "有创动脉") "invasive" else "cuff")) } }
for (k in names(RUN)) { x <- IMPL[IMPL$impl == k, ]; o <- RUN[[k]]$o; ids <- if (x$all) cs$case_id else cs$case_id[ART]
  for (id in ids) { r <- o[LOG_ID == id]
    R[[length(R) + 1]] <- if (!nrow(r)) row1(id, k, NA, NA, NA, NA, why_spec(id)) else {
      chk <- B2C[[r$gt_bound]] == cls_gt(r$H, r$U) && B2C[[r$ge_bound]] == cls_ge(r$H, r$U) && r$gt == (r$H > 15) && r$ge == (r$H >= 15)
      row1(id, k, r$dur, r$H, r$cov, r$U, if (chk) "" else "flag/class differ from m_count's own gt/ge/bound") } } }
RES <- rbindlist(R)
RES[, ord := match(impl, c("ENG", IMPL$impl))]; setorder(RES, case_id, ord)
RES[, `:=`(flag_gt15 = H > 15, flag_ge15 = H >= 15, class_gt15 = cls_gt(H, U), class_ge15 = cls_ge(H, U))]
f2 <- function(x) ifelse(is.na(x), "NA", sprintf("%.2f", x)); fl <- function(x) ifelse(is.na(x), "NA", ifelse(x, "TRUE", "FALSE")); fc <- function(x) ifelse(is.na(x), "NA", x)
OUTR <- RES[, .(case_id, impl, art_line = fl(art_line), W_min = f2(W), H_min = f2(H), NH_min = f2(NH), U_min = f2(U), flag_gt15 = fl(flag_gt15), flag_ge15 = fl(flag_ge15),
                class_gt15 = fc(class_gt15), class_ge15 = fc(class_ge15), notes = note)]
fwrite(OUTR, file.path(OUT, "results.csv"))

# ---------- 时间段 ----------
CAND <- function(k, art_src) { x <- IMPL[IMPL$impl == k, ]; d3 <- x$res != "full"           # 冻结函数在这种实现方式下实际使用的来源（只用于标签）
  if (x$src == "eng") { if (d3) { if (art_src) "MED" else "NIBP" } else { if (art_src) "ART" else "NIBP" } } else if (d3) c("MED", "NIBP") else c("ART", "NIBP") }
origin_of <- function(id, a, v, cand, pp, IV) { o <- character()
  if ("MED" %in% cand && !is.null(IV)) { m <- IV[LOG_ID == id & t0 <= a & a < t1]; if (nrow(m) && any(abs(m$map - v) < 1e-9)) o <- c(o, "MED") }
  for (s in intersect(cand, c("ART", "NIBP"))) { p <- pp[LOG_ID == id & src == (if (s == "ART") "art" else "cuff") & t <= a + 1e-9]
    if (nrow(p) && abs(p$map[which.max(p$t)] - v) < 1e-9) o <- c(o, s) }
  if (length(o)) paste(o, collapse = "|") else "?" }
tile <- function(id, impl, ws, we, seg) {                                                  # seg：a、b、v、origin（按 a 排序、互不重叠）→ 铺满 [ws, we)
  out <- list(); cur <- ws; ok <- TRUE
  for (i in seq_len(nrow(seg))) { s <- seg[i]; if (s$a < cur - 1e-9 || s$b > we + 1e-9) ok <- FALSE
    if (s$a > cur + 1e-9) out[[length(out) + 1]] <- data.table(a = cur, b = s$a, state = "U", v = NA_real_, origin = "")
    out[[length(out) + 1]] <- data.table(a = s$a, b = s$b, state = if (s$v < THR) "H" else "NH", v = s$v, origin = s$origin); cur <- s$b }
  if (we > cur + 1e-9) out[[length(out) + 1]] <- data.table(a = cur, b = we, state = "U", v = NA_real_, origin = "")
  x <- rbindlist(out); if (!nrow(x)) x <- data.table(a = ws, b = we, state = "U", v = NA_real_, origin = "")
  g <- cumsum(c(TRUE, !(abs(x$a[-1] - x$b[-nrow(x)]) < 1e-9 & x$state[-1] == x$state[-nrow(x)] & ((is.na(x$v[-1]) & is.na(x$v[-nrow(x)])) | (!is.na(x$v[-1]) & !is.na(x$v[-nrow(x)]) & x$v[-1] == x$v[-nrow(x)])) & x$origin[-1] == x$origin[-nrow(x)])))
  x <- x[, .(a = a[1], b = b[.N], state = state[1], v = v[1], origin = origin[1]), by = .(g = g)][, g := NULL]
  list(tr = x[, .(case_id = id, impl = impl, a, b, state, v, origin)], ok = ok) }
TR <- list(); TOK <- list()
for (id in cs$case_id) { w <- tm[LOG_ID == id]; if (is.na(w$eng_ws) || !nrow(ev[LOG_ID == id])) next                 # ENG：每个读数的 [t, t_stop)
  s <- bE[LOG_ID == id & dur > 0, .(a = as.numeric(t), b = as.numeric(t_stop), v = map, origin = fifelse(source == "有创动脉", "ART", "NIBP"))]; setorder(s, a)
  z <- tile(id, "ENG", w$eng_ws, w$eng_we, s); TR[[length(TR) + 1]] <- z$tr; TOK[[length(TOK) + 1]] <- data.table(case_id = id, impl = "ENG", ok = z$ok) }
for (k in names(RUN)) { X <- RUN[[k]]
  for (id in unique(X$o$LOG_ID)) { w <- X$win[LOG_ID == id]; a_s <- X$o[LOG_ID == id]$art_src
    s <- X$seg[LOG_ID == id, .(a, b, v)]; setorder(s, a); s[, origin := vapply(seq_len(.N), function(i) origin_of(id, a[i], v[i], CAND(k, a_s), X$pp, X$IV), "")]
    z <- tile(id, k, w$ws, w$we, s); TR[[length(TR) + 1]] <- z$tr; TOK[[length(TOK) + 1]] <- data.table(case_id = id, impl = k, ok = z$ok) } }
TRS <- rbindlist(TR); TRS[, ord := match(impl, c("ENG", IMPL$impl))]; setorder(TRS, case_id, ord, a)
hms <- function(x) format(P2(x), "%H:%M:%S")
fwrite(TRS[, .(case_id, impl, start = hms(a), end = hms(b), state, value = ifelse(is.na(v), "", as.character(round(v, 4))), origin)], file.path(OUT, "traces.csv"))

# ---------- 自检 ----------
ck_sum <- RES[!is.na(W), .(case_id, impl, d = abs(W - (H + NH + U)))]
TS <- TRS[, .(W = sum(b - a) / 60, H = sum((b - a)[state == "H"]) / 60, NH = sum((b - a)[state == "NH"]) / 60, U = sum((b - a)[state == "U"]) / 60), by = .(case_id, impl)]
ck_tr <- merge(RES[!is.na(W), .(case_id, impl, W, H, NH, U)], TS, by = c("case_id", "impl"), suffixes = c("", "_tr"), all.x = TRUE)
ck_tr[, ok := !is.na(W_tr) & abs(W - W_tr) < 1e-9 & abs(H - H_tr) < 1e-9 & abs(NH - NH_tr) < 1e-9 & abs(U - U_tr) < 1e-9]
TOKS <- rbindlist(TOK)
ce <- merge(ev[, .(LOG_ID, Hb = min_below, srcb = bp_source == "有创动脉")], EM[, .(LOG_ID, Hm = H, srcm = art_src)], by = "LOG_ID", all = TRUE)
NA_ROWS <- RES[is.na(W), .(case_id, impl, note)]

# ---------- 元数据（指令 A 第 6 项：只报文件名、哈希与提交信息） ----------
ZIP <- file.path("protocol", "registration", "v3_frozen_analysis_code.zip"); CH <- "protocol/U28_implementation_choices.md"; CHE <- "protocol/U28_implementation_choices_en.md"
zl <- utils::unzip(ZIP, list = TRUE); zf <- zl[!grepl("/$", zl$Name), ]
zd <- file.path(tempdir(), "u41_zip"); utils::unzip(ZIP, files = intersect(c(FROZEN$path, CH), zf$Name), exdir = zd)
zsame <- vapply(FROZEN$path, function(p) if (p %in% zf$Name) identical(unname(tools::md5sum(file.path(zd, p))), unname(tools::md5sum(p))) else NA, TRUE)
sha_zip <- unname(tools::sha256sum(ZIP)); sha_ch <- unname(tools::sha256sum(CH))
gl <- function(...) system2("git", c(...), stdout = TRUE)
ch_first <- gl("log", "--follow", "--diff-filter=A", "--format=%H%x20%ad", "--date=iso", "--", CH); ch_all <- gl("log", "--follow", "--format=%H%x20%ad", "--date=iso", "--", CH)
appE <- regmatches(grep("U28_implementation_choices[.]md", readLines(file.path("protocol", "appendix", "Appendix_E.md"), encoding = "UTF-8", warn = FALSE), value = TRUE), regexpr("[0-9a-f]{64}", grep("U28_implementation_choices[.]md", readLines(file.path("protocol", "appendix", "Appendix_E.md"), encoding = "UTF-8", warn = FALSE), value = TRUE)))
zch_same <- if (CH %in% zf$Name) identical(unname(tools::md5sum(file.path(zd, CH))), unname(tools::md5sum(CH))) else NA
EN_REC <- "8b1ba6d45779cf75406a72ad2606f316"                                                    # 云端登记记录中英文版的 MD5
yn <- function(x) if (is.na(x)) "（不在包中）" else if (x) "相同" else "**不同**"
META <- c(sprintf("- `protocol/registration/v3_frozen_analysis_code.zip`：SHA-256 `%s`（指令给出的值：%s）；条目 %d 个，其中文件 %d 个（另 %d 个为目录）。", sha_zip,
                  if (sha_zip == "c2e036a6d0f44c15abb6c976530e84c6b5da1f25faea5dae878edecfe63918c8") "相同" else "**不同**", nrow(zl), nrow(zf), nrow(zl) - nrow(zf)),
  sprintf("- 包中的文件与本次实际 source 的文件逐字节比较：%s。", paste(sprintf("`%s` %s", FROZEN$path, vapply(zsame, yn, "")), collapse = "；")), "",
  "包中的文件清单：", "", "| 文件 | 字节 |", "|---|---|", sprintf("| `%s` | %s |", zf$Name, format(zf$Length, big.mark = ",", trim = TRUE)), "",
  sprintf("- 中文版 `%s`：MD5 `%s`；SHA-256 `%s`（登记副本附录 E 记录的 SHA-256 `%s`：%s）。", CH, unname(tools::md5sum(CH)), sha_ch, appE, if (identical(sha_ch, appE)) "相同" else "**不同**"),
  sprintf("- 提交历史（共 %d 次）：首次提交 `%s`；最后一次修改提交 `%s`。", length(ch_all), ch_first, ch_all[1]),
  sprintf("- 是否在 OSF 登记的附件中：据云端登记记录（U40 资料包中的 `D_方案与登记/OSF登记记录_补充方案v3.0.md`），随登记存档的附件是 `OSF_protocol_v3.0_registration_copy.pdf`、`U28_implementation_choices_en.md`（记录的 MD5 %s；本机文件 %s：%s）与 `v3_frozen_analysis_code.zip`（39 个文件）。中文版不是单独的附件，但它是冻结代码包中的一个文件（包中副本与本机文件%s），它的 SHA-256 也列在登记副本附录 E 中。",
          EN_REC, unname(tools::md5sum(CHE)), if (unname(tools::md5sum(CHE)) == EN_REC) "相同" else "**不同**", if (isTRUE(zch_same)) "逐字节相同" else "不同或不在包中"))

# ---------- 报告 ----------
L <- c("# U41 A：算法验收——冻结函数对合成测例的程序结果", "",
  "计划 `protocol/U41_plan.md` 第 A 节（运行前提交 34ebd35）。输入为合成数据 `manuscript/v4_input/U41_testcases/`（20 个病例、399 条读数），视为 MOVER 病例。程序给出什么就报告什么；与独立实现的对比由 Claude 另做。", "",
  "## 1. 冻结文件（运行时核对 MD5）", "", "| 文件 | tag | 冻结版本 MD5 | HEAD MD5 | 相同 |", "|---|---|---|---|---|",
  sprintf("| `%s` | %s | %s | %s | %s |", FROZEN$path, FROZEN$tag, FROZEN$md5, FROZEN$head, ifelse(FROZEN$md5 == FROZEN$head, "是", "否")), "",
  "HEAD 与 tag 逐字节相同，直接 source，没有 checkout。", "",
  "## 2. 各实现方式调用的函数与参数", "", "| impl | 调用 | 病例 |", "|---|---|---|",
  "| ENG | `bp_metrics(bp, win, carry = 15)`；其余参数为默认值（`thr = 65`、`rng = c(20, 200)`、`art_min = 10`、`mode = \"case\"`）；`win` = `m_tm_mover` 的引擎时间窗（进出手术室，缺失时麻醉起止） | 全部 |",
  sprintf("| %s | `m_run(%s, %s, \"spec\", \"%s\", %d, %s, %s, TRUE)` | %s |", IMPL$impl, ifelse(IMPL$all, "rd", "rda"), ifelse(IMPL$all, "W", "Wa"), IMPL$src, as.integer(IMPL$cf),
          ifelse(IMPL$res == "full", "\"full\"", ifelse(IMPL$res == "0", "\"0\"", IMPL$res)), ifelse(IMPL$sep, "TRUE", "FALSE"), ifelse(IMPL$all, "全部", "动脉线病例")), "",
  sprintf("动脉线条件：`bp_metrics` 的 `bp_source == \"有创动脉\"`（引擎时间窗内有效有创记录 ≥10 条；写法同 `R/U28_m.R`）。动脉线病例 %d 个：%s。", length(art_ref), paste(sort(art_ref), collapse = "、")),
  "`rda`、`Wa`：动脉线病例的读数与规格时间窗（与 `m_population` 相同）。MOVER 规格一侧 `floor_min = TRUE`（与 `R/U28_m.R` 对人群 R0、C 相同）。", "",
  "## 3. 格式转换", "",
  "- 读数 → MOVER 流程表行：`LOG_ID` = case_id；`FLO_DISPLAY_NAME` = `MAP-ART A-line`（ART）或 `NIBP - MAP`（NIBP）——真实 MOVER 数据中两个直接 MAP 的名称（`output_safe/03_exposure_summary.txt`）；`MEAS_VALUE` = map；`RECORDED_TIME` = time。然后 `m_readings_mover`（`prep_bp_rows` 按名称判定直接 MAP 与来源；`parse_dt`；20–200 mmHg）。",
  sprintf("- 读数：输入 %d 条，`m_readings_mover` 之后 %d 条（伪差范围以外的去掉）；其中有创 %d 条、袖带 %d 条。", nrow(rg), nrow(rd), sum(rd$src == "art"), sum(rd$src == "cuff")),
  "- 病例时间：`parse_dt`（`%Y-%m-%d %H:%M:%OS`，UTC 读入，只用作钟面时间）；空格为缺失。→ `m_tm_mover` → `m_windows`。",
  "- 引擎一侧：读数转为 `t`（POSIXct）、`source`（有创动脉／无创袖带），窗口转为 `win_start`、`win_end`（POSIXct），与 `R/U28_m.R`、`tests/test_U28_pipeline.R` 相同。",
  "- 各列：模块 M 的 W、H、U 取 `m_count` 输出的 `dur`、`H`、`U`，NH = `cov` − `H`（`cov` 为覆盖时间）；ENG 的 W 为引擎时间窗长度，H = `min_below`，NH = `monitored_min` − `min_below`，U = W − `monitored_min`（derived）。flag 与 class 按 TASK_README 由 H、U 计算。分钟保留 2 位小数。",
  "- 时间段：模块 M 取 `m_count` 的输入 `S$seg`（包一层，原样调用冻结函数）；ENG 取 `bp_metrics` 的中间表 b（用 `trace()` 在汇总前另存，计算不变）的每个读数 [t, t_stop)。时间窗内没有被覆盖的部分为 U。origin 按数值反查（只是标签）：五分钟中位数区间（取自 `m_d3` 的返回值）或该来源在区段起点或之前最近的一个点（取自 `m_points` 的返回值）的取值等于区段取值；限于冻结函数在这种实现方式下实际使用的来源；多个符合时用 `|` 连接，都不符合写 `?`。", "",
  "## 4. NA 的行", "", if (nrow(NA_ROWS)) c("| case_id | impl | 原因 |", "|---|---|---|", sprintf("| %s | %s | %s |", NA_ROWS$case_id, NA_ROWS$impl, NA_ROWS$note)) else "无。", "",
  "## 5. 自检", "",
  sprintf("- 每行 W = H + NH + U（差 <1e-9 分钟）：%d 行中 %d 行成立。", nrow(ck_sum), sum(ck_sum$d < 1e-9)),
  sprintf("- 时间段铺满时间窗且互不重叠：%d 组中 %d 组成立；各状态时长之和等于 results 的 W、H、NH、U：%d 组中 %d 组成立。", nrow(TOKS), sum(TOKS$ok), nrow(ck_tr), sum(ck_tr$ok)),
  sprintf("- flag 与 class 与 `m_count` 自己的判定相同：模块 M 的 %d 行中 %d 行（不同的行在 notes 中注明）。", sum(RES$impl != "ENG" & !is.na(RES$W)), sum(RES$impl != "ENG" & !is.na(RES$W) & RES$note == "")),
  sprintf("- ENG（`bp_metrics`）与模块 M 引擎组合（`m_run(rd, W, \"eng\", \"eng\", 15, \"full\", FALSE, FALSE)`）逐台比较：%d 台，H 相同 %d 台，来源相同 %d 台。", nrow(ce), sum(!is.na(ce$Hb) & !is.na(ce$Hm) & abs(ce$Hb - ce$Hm) < 1e-9), sum(!is.na(ce$srcb) & !is.na(ce$srcm) & ce$srcb == ce$srcm)),
  sprintf("- origin 写 `?` 的时间段：%d 个；含多个来源（`|`）的：%d 个。", sum(TRS$origin == "?"), sum(grepl("|", TRS$origin, fixed = TRUE))), "",
  sprintf("results.csv %d 行；traces.csv %d 行。", nrow(OUTR), nrow(TRS)), "",
  "## 6. 冻结函数运行中的警告（只记录，没有处理）", "",
  if (length(WARN)) { tw <- table(WARN); c("| 来源：内容 | 次数 |", "|---|---|", sprintf("| %s | %d |", names(tw), as.integer(tw))) } else "无。", "",
  "这些是冻结函数中对空集合取 max、min 的警告（R 返回 -Inf、Inf）。产生警告的具体位置没有逐一追查；第 5 节的自检全部照实列出。", "",
  "## 7. 元数据（指令 A 第 6 项）", "", META)
writeLines(L, file.path(OUT, "run.md"), useBytes = TRUE)
cat(sprintf("U41 A: results %d rows, traces %d rows, NA rows %d, sum-check %d/%d, trace-check %d/%d\n", nrow(OUTR), nrow(TRS), nrow(NA_ROWS), sum(ck_sum$d < 1e-9), nrow(ck_sum), sum(ck_tr$ok), nrow(ck_tr)))
