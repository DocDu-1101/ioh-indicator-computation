# ============================================================
# U28 模块 M 的单元测试（OSF v3.0 §5、§7）：人工构造的血压序列，答案可以手算；最后一项核对人群 C 的血压记录时间戳（只用暴露数据）
#   时间单位：秒；窗口与读数都写成「分钟 × 60」
# 输出：output_safe/U9_tables/U28_m_tests.txt
# ============================================================
source("config.R"); source("R_exposure_engine.R"); source("U_moduleA_engine.R"); source("R/U28_lib_m.R")
suppressPackageStartupMessages(library(arrow))
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
M <- 60
R <- function(id, tmin, map, src = "cuff", is_map = TRUE) data.table(LOG_ID = id, t = tmin * M, map = map, is_map = is_map, src = src)
WIN <- function(id, a, b) data.table(LOG_ID = id, eng_ws = a * M, eng_we = b * M, spec_lo = a * M, spec_we = b * M)
# 例子都在给定的时间窗 [a, b] 上计算（用 m_windows 的「引擎」一栏承载）；规格时间窗起点的取法单独在 M2、M3 中测试
run1 <- function(rd, W, src = "spec", carry = 5, res = "full", sep = FALSE, kind = "eng", floor_min = FALSE) m_run(rd, m_windows(rd, W), kind, src, carry, res, sep, floor_min)
eq <- function(a, b, tol = 1e-9) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = tol, check.attributes = FALSE))

# M1 两种时间窗（MOVER）
tm <- m_tm_mover(c("a", "b", "c"), in_or = c(100, NA, 500), out_or = c(200, 300, 400), an_s = c(90, 80, 450), an_e = c(210, 310, 600))
rec("M1", "MOVER 时间窗：引擎 = 进出手术室，缺失时麻醉起止，终点不晚于起点则无定义；规格下界 = 麻醉开始与进手术室中较晚者，终点 = 出手术室（缺失时麻醉结束）",
    eq(tm$eng_ws, c(100, 80, NA)) && eq(tm$eng_we, c(200, 310, NA)) && eq(tm$spec_lo, c(100, 80, 500)) && eq(tm$spec_we, c(200, 300, 400)),
    sprintf("引擎起点 %s；规格下界 %s", paste(tm$eng_ws, collapse = "/"), paste(tm$spec_lo, collapse = "/")))
# M2–M3 VitalDB 规格时间窗与起点上的并列
tv <- m_tm_vitaldb(c(1, 2), casestart = c(0, 0), caseend = c(6000, 6000), anestart = c(-600, 300), aneend = c(5400, 5400))
rv <- rbind(R("1", c(-2, 2, 3), c(70, 70, 70)), R("2", c(4, 5, 6), c(70, 70, 70)))
wv <- m_windows(rv, tv)
rec("M2", "VitalDB 规格时间窗：下界 = anestart 与 casestart 中较晚者（anestart −600 → 0），起点 = 其后第一个读数（2 分钟），终点 = caseend；引擎 = anestart–aneend",
    eq(wv[LOG_ID == "1"]$spec_lo, 0) && eq(wv[LOG_ID == "1"]$spec_ws, 120) && eq(wv[LOG_ID == "1"]$spec_we, 6000) && eq(wv[LOG_ID == "1"]$eng_ws, -600))
rec("M3", "时间窗起点上的并列：读数时间恰好等于下界（300 秒）时计入并作为起点", eq(wv[LOG_ID == "2"]$spec_ws, 300))
# M4 同一时间戳多个读数
r4 <- rbind(R("x", 0, 70, "art", TRUE), R("x", 0, 60, "art", FALSE), R("x", 1, 70, "art", TRUE), R("x", 1, 80, "art", TRUE))
p4 <- m_points(r4, data.table(LOG_ID = "x", ws = 0, we = 600))$p
rec("M4", "同一来源同一时刻：有直接 MAP 时只用直接 MAP（70，丢弃换算的 60），再取中位数（70 与 80 → 75）", eq(p4[t == 0]$map, 70) && eq(p4[t == 60]$map, 75))
# M5 先合并后沿用 vs 先各自沿用后取较高值
r5 <- rbind(R("y", 0, 80, "art"), R("y", 2, 60, "cuff")); W5 <- WIN("y", 0, 10)
a5 <- run1(r5, W5); b5 <- run1(r5, W5, sep = TRUE)
rec("M5", "先合并后沿用（H = 5：80 覆盖 0–2，60 覆盖 2–7）与先各自沿用再取较高值（H = 2：80 覆盖 0–5，60 只剩 5–7）结果不同；两者 U 都是 3",
    eq(a5$H, 5) && eq(b5$H, 2) && eq(a5$U, 3) && eq(b5$U, 3), sprintf("H %.1f / %.1f；U %.1f / %.1f", a5$H, b5$H, a5$U, b5$U))
# M6 沿用的三种终止；时间窗之前的读数不延续进来
r6 <- rbind(R("z", c(5, 12, 20), c(60, 60, 70)), R("w", 8, 60)); W6 <- rbind(WIN("z", 10, 40), WIN("w", 0, 10))
a6 <- run1(r6, W6, src = "eng", carry = 15, kind = "eng")
rec("M6", "沿用终止：到下一读数（12→20，低 8 分钟）、到上限（20→35，15 分钟）、到时间窗末端（w：8→10）；时间窗前（5 分钟）的读数不延续进来（10–12 未覆盖）",
    eq(a6[LOG_ID == "z"]$H, 8) && eq(a6[LOG_ID == "z"]$U, 7) && eq(a6[LOG_ID == "w"]$H, 2) && eq(a6[LOG_ID == "w"]$U, 8),
    sprintf("z：H %.1f U %.1f；w：H %.1f U %.1f", a6[LOG_ID == "z"]$H, a6[LOG_ID == "z"]$U, a6[LOG_ID == "w"]$H, a6[LOG_ID == "w"]$U))
# M7 D3：窗口有效的条件；中位数不沿用；无效窗口计入 U
r7 <- rbind(R("d", c(5, 7), c(60, 62), "art"), R("e", c(5, 5 + 100 / 60), c(60, 62), "art")); W7 <- rbind(WIN("d", 0, 15), WIN("e", 0, 15))
a7 <- run1(r7, W7, res = 0)
rec("M7", "D3：观测正好 240 秒且有读数 → 有效（中位数 61 覆盖 5–10 分钟，H = 5，U = 10，不沿用进 10–15）；观测 220 秒 → 无效（H = 0，U = 15）",
    eq(a7[LOG_ID == "d"]$H, 5) && eq(a7[LOG_ID == "d"]$U, 10) && eq(a7[LOG_ID == "e"]$H, 0) && eq(a7[LOG_ID == "e"]$U, 15),
    sprintf("d：H %.2f U %.2f；e：H %.2f U %.2f", a7[LOG_ID == "d"]$H, a7[LOG_ID == "d"]$U, a7[LOG_ID == "e"]$H, a7[LOG_ID == "e"]$U))
# M8 恰好 15 分钟
a8 <- run1(R("f", 0, 50), WIN("f", 0, 15), src = "eng", carry = 15, kind = "eng")
rec("M8", "恰好 15 分钟：>15 不标记，≥15 标记", eq(a8$H, 15) && !a8$gt && a8$ge)
# M9 无效中位数窗口在规格来源规则下被袖带值覆盖
r9 <- rbind(R("g", 0:4, rep(70, 5), "art"), R("g", 6, 60, "cuff")); a9 <- run1(r9, WIN("g", 0, 10), res = 0)
rec("M9", "D3 第二个窗口（5–10 分钟）无效，6 分钟的袖带值在规格来源规则下覆盖 6–10（H = 4），5–6 未覆盖（U = 1）", eq(a9$H, 4) && eq(a9$U, 1),
    sprintf("H %.2f U %.2f", a9$H, a9$U))
# M10 H 与 U 的三类病例，两种边界
segs <- rbind(data.table(LOG_ID = "f1", a = 0, b = 960, v = 60), data.table(LOG_ID = "n1", a = c(0, 300), b = c(300, 900), v = c(60, 70)),
              data.table(LOG_ID = "i1", a = c(0, 600), b = c(600, 1200), v = c(60, 70)), data.table(LOG_ID = "e1", a = 0, b = 900, v = 60),
              data.table(LOG_ID = "e2", a = c(0, 600), b = c(600, 900), v = c(60, 70)))
w10 <- data.table(LOG_ID = c("f1", "n1", "i1", "e1", "e2"), ws = 0, we = c(960, 1200, 1800, 900, 1200))
c10 <- m_count(list(seg = segs, slot = segs[, .(LOG_ID, g = a, v)]), w10)[order(match(LOG_ID, w10$LOG_ID))]
rec("M10", "H/U：一定标记（H 16）、一定不标记（H 5，U 5）、无法确定（H 10，U 10）；边界：H 15 U 0 → >15 不标记、≥15 标记；H 10 U 5 → >15 不标记（H+U = 15 ≤ 15）、≥15 无法确定",
    identical(c10$gt_bound, c("flag", "noflag", "indet", "noflag", "noflag")) && identical(c10$ge_bound, c("flag", "noflag", "indet", "flag", "indet")),
    sprintf(">15：%s；≥15：%s", paste(c10$gt_bound, collapse = "/"), paste(c10$ge_bound, collapse = "/")))
# M11 规格来源规则：同一分钟取较高值
a11 <- run1(rbind(R("h", 0, 60, "art"), R("h", 0, 70, "cuff")), WIN("h", 0, 5))
rec("M11", "规格来源规则：同一分钟有创 60、袖带 70 → 取 70（H = 0）", eq(a11$H, 0) && eq(a11$U, 0))
# M12 引擎来源规则：整台一个来源
r12 <- rbind(R("k", 0:9, rep(70, 10), "art"), R("k", 10, 50, "cuff")); W12 <- WIN("k", 0, 15)
a12e <- run1(r12, W12, src = "eng", carry = 15); a12s <- run1(r12, W12, src = "spec", carry = 5)
rec("M12", "引擎来源规则：有创 ≥10 条 → 整台只用有创（袖带 50 被忽略，H = 0）；规格来源规则：袖带 50 覆盖 10–15（H = 5）",
    eq(a12e$H, 0) && a12e$art_src && eq(a12s$H, 5), sprintf("引擎 H %.1f，规格 H %.1f", a12e$H, a12s$H))
# M13 引擎组合与 R_exposure_engine.R::bp_metrics 逐例相同（随机构造）
set.seed(2813); ids <- sprintf("r%02d", 1:40)
rr <- rbindlist(lapply(ids, function(i) { n <- sample(5:60, 1); tt <- sort(sample(0:300, n)); s <- if (runif(1) < .5) "art" else "cuff"
  x <- data.table(LOG_ID = i, t = tt * M, map = round(runif(n, 40, 110)), is_map = TRUE, src = sample(c(s, "art", "cuff"), n, TRUE, c(.8, .1, .1)))
  rbind(x, x[sample(.N, .N %/% 3)][, `:=`(is_map = FALSE, map = map + 5)]) }))
w13 <- data.table(LOG_ID = ids, eng_ws = sample(0:20, 40, TRUE) * M, eng_we = sample(200:320, 40, TRUE) * M); w13[, `:=`(spec_lo = eng_ws, spec_we = eng_we)]
a13 <- run1(rr, w13, src = "eng", carry = 15, kind = "eng")
T0 <- as.POSIXct("2000-01-01", tz = "UTC")
b13 <- bp_metrics(rr[, .(LOG_ID, t = T0 + t, map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))], w13[, .(LOG_ID, win_start = T0 + eng_ws, win_end = T0 + eng_we)], carry = 15)
k13 <- merge(a13, b13, by = "LOG_ID"); x13 <- a13[!LOG_ID %in% b13$LOG_ID]                 # bp_metrics 对时间窗内没有读数的病例不输出一行
rec("M13", "引擎组合（引擎时间窗、整台一个来源、沿用 15、全分辨率）与 03 的引擎（bp_metrics）逐例相同：低于 65 的分钟、监测分钟、数据源；时间窗内没有读数的病例覆盖为 0",
    nrow(k13) == nrow(b13) && nrow(k13) + nrow(x13) == 40 && all(x13$cov == 0) && max(abs(k13$H - k13$min_below)) < 1e-9 &&
      max(abs(k13$cov - k13$monitored_min)) < 1e-9 && identical(k13$art_src, k13$bp_source == "有创动脉"),
    sprintf("两边都有 %d 例；最大差 %.1e / %.1e；只在 M 引擎中（没有读数）%d 例", nrow(k13), max(abs(k13$H - k13$min_below)), max(abs(k13$cov - k13$monitored_min)), nrow(x13)))
# M14 发作、<55 分钟与最低 MAP
a14 <- run1(R("p", c(0, 5, 10, 15), c(60, 62, 70, 54)), WIN("p", 0, 20))
rec("M14", "发作：0–10 分钟连续低于 65（一段 10 分钟）与 15–20（一段 5 分钟）→ 2 段，最长 10；<55 分钟 = 5；最低 MAP = 54",
    a14$n_ep == 2 && eq(a14$longest, 10) && eq(a14$H55, 5) && eq(a14$min_map, 54), sprintf("段数 %d，最长 %.1f，H55 %.1f，最低 %.0f", a14$n_ep, a14$longest, a14$H55, a14$min_map))
# M15 读数正好在时间窗末端
a15 <- run1(R("q", c(0, 10), c(70, 50)), WIN("q", 0, 10))
rec("M15", "读数正好在时间窗末端（10 分钟）时覆盖长度为 0：H = 0，U = 5（0 分钟的读数沿用到 5 分钟）", eq(a15$H, 0) && eq(a15$U, 5))
# M16 D3 的五个起点：起点 2 分钟
a16 <- run1(R("s", 0:14, rep(60, 15), "art"), WIN("s", 0, 15), res = 2)
rec("M16", "D3 起点 2 分钟：窗口 0–2（残窗 120 秒，无效）、2–7、7–12（有效）、12–15（残窗 180 秒，无效）→ H = 10，U = 5", eq(a16$H, 10) && eq(a16$U, 5),
    sprintf("H %.1f U %.1f", a16$H, a16$U))
# M17 比较的度量
ref <- c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE); comp <- c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE); em <- c(25, 12, 14, 3, 30, 18)
rc <- reclass(ref, comp, em, B = 200, seed = 1)
rec("M17", "重新分类：标记 → 不标记 1、不标记 → 标记 1、重新分类比例 2/6、净差 0、kappa = 1/3；10–20 分钟子集 3 例、各 1",
    rc$flag_to_not == 1 && rc$not_to_flag == 1 && eq(rc$reclass_prop, 2 / 6) && eq(rc$net_diff, 0) && eq(rc$kappa, 1 / 3) && rc$near_n == 3 && rc$near_flag_to_not == 1 && rc$near_not_to_flag == 1)

# M19 MOVER 规格一侧：时间窗按精确时间戳定位，之后每个时间戳归入所在分钟（方案 §5 第 3 步，作者修订）
r19 <- rbind(data.table(LOG_ID = "u", t = c(0, 60, 120), map = c(70, 60, 70), is_map = TRUE, src = "art"), data.table(LOG_ID = "u", t = c(43, 80), map = c(60, 80), is_map = TRUE, src = "cuff"))
W19 <- data.table(LOG_ID = "u", eng_ws = 30, eng_we = 600, spec_lo = 30, spec_we = 600); w19 <- m_windows(r19, W19)
f19 <- m_run(r19, w19, "spec", "spec", 5, "full", FALSE, TRUE); x19 <- m_run(r19, w19, "spec", "spec", 5, "full", FALSE, FALSE)
rec("M19", "规格时间窗起点 = 精确时间戳的第一条读数（43 秒，下界 30 秒）；取整后 43 秒 → 0 分钟（覆盖从 43 秒起算，低 17 秒）、80 秒 → 1 分钟并与同一分钟有创 60 取较高值 80（不低）：H = 17 秒；不取整时 H = 37 秒；U = 3 分钟",
    eq(w19$spec_ws, 43) && eq(f19$H, 17 / 60) && eq(x19$H, 37 / 60) && eq(f19$U, 3) && eq(f19$dur, 557 / 60),
    sprintf("起点 %.0f 秒；H 取整 %.4f / 不取整 %.4f 分钟；U %.4f", w19$spec_ws, f19$H, x19$H, f19$U))

# M20 D3（方案 §5 第 4–6 步，2026-10-22 作者更正）：被中位数覆盖的分钟算作有记录值，沿用在那里停止，不跨过中位数窗口；中位数本身不沿用
#   有创 0–4 分钟（60）→ 窗口 0–5 有效，中位数 60；窗口 5–10 无效；袖带 2 分钟（80）：0–2 为 60、2–3 为 80、3–5 为 60（低 4 分钟），
#   2 分钟的袖带值沿用到 3 分钟（下一分钟被中位数覆盖）即停止；5–10 没有记录值 → 未覆盖：H = 4，U = 5
r20 <- rbind(R("v", 0:4, rep(60, 5), "art"), R("v", 2, 80, "cuff")); a20 <- run1(r20, WIN("v", 0, 10), res = 0)
rec("M20", "D3：袖带 80 落在中位数 60 的窗口中间，只影响它所在的那一分钟；沿用在中位数覆盖的下一分钟停止，窗口之后的无效窗口没有记录值、计入 U：H = 4，U = 5",
    eq(a20$H, 4) && eq(a20$U, 5), sprintf("H %.2f U %.2f", a20$H, a20$U))

# M21 D3：无效窗口里记录了袖带值，从它起按 5 分钟上限沿用；沿用遇到被中位数覆盖的时间即停止
#   w：有创 0–4 分钟（70）→ 窗口 0–5 有效，中位数 70；窗口 5–10、10–15 无效；袖带 6 分钟（50）沿用到 11 分钟（上限 5 分钟）：H = 5，U = 1（5–6）+ 4（11–15）= 5
#   x：另有有创 11–14 分钟（70）→ 窗口 10–15 观测 240 秒、有效，中位数 70；6 分钟的袖带值沿用到 10 分钟即停止：H = 4，U = 1
r21w <- rbind(R("w", 0:4, rep(70, 5), "art"), R("w", 6, 50, "cuff")); a21w <- run1(r21w, WIN("w", 0, 15), res = 0)
r21x <- rbind(R("x", c(0:4, 11:14), rep(70, 9), "art"), R("x", 6, 50, "cuff")); a21x <- run1(r21x, WIN("x", 0, 15), res = 0)
rec("M21", "D3：无效窗口中 6 分钟的袖带 50 按 5 分钟上限沿用到 11 分钟（H = 5，U = 5）；10–15 窗口有效时沿用在 10 分钟停止（H = 4，U = 1）",
    eq(a21w$H, 5) && eq(a21w$U, 5) && eq(a21x$H, 4) && eq(a21x$U, 1), sprintf("w：H %.2f U %.2f；x：H %.2f U %.2f", a21w$H, a21w$U, a21x$H, a21x$U))

# ---------- 时间戳（人群 C，只用暴露数据）：不在整分钟上的血压记录条数 ----------
cid <- fread(file.path(LOCAL_DIR, "C0b3_confirm_ids.csv"), colClasses = "character")$LOG_ID; stopifnot(length(cid) == 1690)
ids_r1 <- fread(file.path(LOCAL_DIR, "uc0b_candidate_ids.csv"), colClasses = "character")$LOG_ID
rd_parts <- function(dir) rbindlist(lapply(list.files(file.path(LOCAL_DIR, dir), "\\.parquet$", full.names = TRUE), function(p) as.data.table(read_parquet(p))), fill = TRUE)
raw <- rbind(rd_parts("uc0b_bp_parts"), rd_parts("uc0b2_bp_parts")[!LOG_ID %in% ids_r1], fill = TRUE)[LOG_ID %in% cid]
bpC <- prep_bp_rows(raw); rm(raw)
nz <- bpC[as.numeric(t) %% 60 != 0]
# 方案 §5 第 3 步（作者修订后）记录了这一核对的结果：961 条、104 台，全部为手工录入的袖带记录；本项核对数字与方案相同
rec("M18", "人群 C 的血压记录（能得到 MAP 的流程表行）中不在整分钟上的条数与方案 §5 第 3 步记录的相同（961 条、104 台，全部为袖带「BP」「MAP (mmHg)」）",
    nrow(nz) == 961 && uniqueN(nz$LOG_ID) == 104 && all(nz$source == "无创袖带") && setequal(unique(nz$FLO_DISPLAY_NAME), c("BP", "MAP (mmHg)")),
    sprintf("不在整分钟上 %d 条（共 %s 条），%d 台；来源 %s", nrow(nz), format(nrow(bpC), big.mark = ","), uniqueN(nz$LOG_ID), paste(unique(nz$source), collapse = "、")))

n_ok <- sum(unlist(res)); n <- length(res)
writeLines(c(paste0("U28 模块 M 单元测试（", format(Sys.time(), "%Y-%m-%d %H:%M"), "）"), out, sprintf("合计 %d 项，通过 %d 项，失败 %d 项", n, n_ok, n - n_ok)),
           file.path(OUT_DIR, "U9_tables", "U28_m_tests.txt"), useBytes = TRUE)
