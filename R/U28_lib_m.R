# ============================================================
# U28 模块 M 的处理算法（OSF v3.0 方案 protocol/OSF_protocol_v3.0_registration.md §5「Processing algorithm」，步骤顺序不变）
#   1 读数 → 2 时间窗 → 3 每个来源每个时间点一个值 → 4 分辨率（D3） → 5 来源（规格规则：先合并） → 6 沿用 → 7 计数（H、U、分类）
# 时间一律用「秒」（numeric）。需先 source R_exposure_engine.R（prep_bp_rows）与 U_moduleA_engine.R（readings_to_iv、window_medians，v1.1 模块 A，不改）
# 由 Claude 选定、方案没有逐字规定的写法（回报中列出）：
#   a VitalDB 的「读数」= 由原始信号得到的每分钟中位数序列（§5 规则表下注：In VitalDB, "recorded readings" means the per-minute series），
#     分钟格为 floor(sec / 60) * 60（与 v1.1 的 VitalDB 暴露相同）；第 2 步的窗口起点落在这个序列上，第 3 步对 VitalDB 不再改变数值
#   b D3 的 5 分钟网格以所用时间窗的起点 ws 为基准（模块 A 以首个有创读数为基准；这里的时间窗起点本身就是一个读数时刻）
#   c D3（作者 2026-10-22 确认的写法）：每一分钟的候选值 = 覆盖这一分钟的有效五分钟中位数，与这一分钟记录的袖带值；规格规则下取较高者；
#     两者都没有的时间，才由最近一个袖带值按沿用上限（从该值的时间戳起算）填补；中位数不沿用；沿用不进入已被中位数覆盖的时间（m_segments_d3）。
#     U42 更正（2026-10-30；U41 验收发现）：袖带值所在的这一分钟全部被同一个有效中位数窗口覆盖、且中位数高于袖带值时，这一分钟取中位数，
#     袖带值没有被采用，因此不沿用（方案 §5 第 4 步「medians are not carried forward」、第 5 步「Sources are combined before carry-forward」、
#     第 6 步「Each value of the combined series is carried forward」；U28 第 4 条：窗口之后的无效窗口只有其中记录了袖带值才会被覆盖，否则计入 U）。
#     袖带值与中位数相等时按「被采用」处理，照旧沿用（假设）；赢得这一分钟的袖带值照旧沿用（冻结写法，登记文本前后不一致，U42 另做敏感性计数）。
#     冻结版本保留在 tag v3-prereal-freeze-r2
#     全分辨率时同理：有记录值的分钟取较高者，沿用只填补没有记录值的时间（m_segments）
#   d 规格时间窗：下界 = 麻醉开始与进手术室中较晚者（有一个缺失时用另一个；两个都缺失时规格时间窗无定义，该病例不参与规格侧比较并计数）
#   e 引擎来源规则用于规格时间窗时（第 3 项的 8 种组合），有创条件（≥10 条有效有创记录，去重前计数）在所用时间窗内计数
# ============================================================
MAP_LO <- 20; MAP_HI <- 200                     # §5 第 1 步：R0 伪差规则（20–200 mmHg）
THR <- 65; THR55 <- 55                          # §3、§6：MAP < 65；<55 分钟（L 的描述项）
CARRY_ENG <- 15; CARRY_SPEC <- 5                # §3 引擎 15 分钟；§3 规格 5 分钟
ART_MIN_N <- 10                                 # §2 动脉线条件：≥10 条
D3_LEN <- 300; D3_MINOBS <- 240; D3_R1_CARRY <- 120   # §5 第 4 步：5 分钟窗口，观测 ≥240 秒（模块 A 的区间引擎：R1 读数延续 ≤2 分钟）
FLAG_MIN <- 15                                  # §3：>15 分钟为失败，≥15 为敏感性分析
PHASES <- 0:4                                   # §5 第 2 项：五个窗口起点（分钟）

# ---------- 第 1 步：读数 ----------
# MOVER：流程表行 → MAP（直接记录或由收缩压/舒张压换算；R_exposure_engine.R::prep_bp_rows，与 03 相同）→ 20–200 mmHg
m_readings_mover <- function(raw) {
  bp <- prep_bp_rows(raw)
  bp <- bp[map >= MAP_LO & map <= MAP_HI]
  bp[, .(LOG_ID, t = as.numeric(t), map, is_map, src = fifelse(source == "有创动脉", "art", "cuff"))] }
# VitalDB：原始数值（ART_MBP、NIBP_MBP）→ 20–200 → 每个来源每分钟取中位数（写法 a）
m_readings_vitaldb <- function(rd, t0 = 0) {
  r <- rd[val >= MAP_LO & val <= MAP_HI, .(map = median(val)), by = .(LOG_ID = as.character(caseid), src, t = floor(sec / 60) * 60 + t0)]
  stopifnot(all(r$src %in% c("art", "nibp")))
  r[, `:=`(is_map = TRUE, src = fifelse(src == "art", "art", "cuff"))][, .(LOG_ID, t, map, is_map, src)] }   # VitalDB 的袖带来源标签为 nibp，统一为 cuff

# ---------- 第 2 步：时间窗 ----------
# tm：LOG_ID、eng_ws、eng_we（引擎时间窗）、spec_lo（规格下界：较晚者）、spec_we（规格终点）；秒
# 规格时间窗起点 = spec_lo 当时或之后的第一个有效读数（任一来源；「at or after」）；终点 = spec_we；起点晚于终点或没有读数 → 无定义（NA）
m_windows <- function(rd, tm) {
  w <- copy(tm)
  f <- merge(rd[, .(LOG_ID, t)], w[!is.na(spec_lo) & !is.na(spec_we), .(LOG_ID, spec_lo, spec_we)], by = "LOG_ID")[t >= spec_lo & t <= spec_we, .(spec_ws = min(t)), by = LOG_ID]
  w <- merge(w, f, by = "LOG_ID", all.x = TRUE)
  w[!is.na(spec_ws) & !(spec_we > spec_ws), spec_ws := NA_real_]
  w[] }
# MOVER 的时间界限（秒）：引擎 = 进出手术室，缺失时麻醉起止（03 第 125–128 行）；规格下界 = 麻醉开始与进手术室中较晚者（写法 d），终点 = 出手术室，缺失时麻醉结束（§3）
m_tm_mover <- function(LOG_ID, in_or, out_or, an_s, an_e) {
  n <- function(x) as.numeric(x)
  both <- !is.na(in_or) & !is.na(out_or)
  tm <- data.table(LOG_ID = LOG_ID, eng_ws = fifelse(both, n(in_or), n(an_s)), eng_we = fifelse(both, n(out_or), n(an_e)),
                   spec_lo = suppressWarnings(pmax(n(an_s), n(in_or), na.rm = TRUE)), spec_we = fifelse(!is.na(out_or), n(out_or), n(an_e)))
  tm[!is.na(eng_ws) & !is.na(eng_we) & eng_we <= eng_ws, c("eng_ws", "eng_we") := .(NA_real_, NA_real_)][] }
# VitalDB 的时间界限（秒，相对 casestart = 0）：引擎 = anestart–aneend（v1.1）；规格下界 = anestart 与 casestart 中较晚者，终点 = caseend（§3）
m_tm_vitaldb <- function(caseid, casestart, caseend, anestart, aneend, t0 = 0) {
  n <- function(x) as.numeric(x) + t0
  tm <- data.table(LOG_ID = as.character(caseid), eng_ws = n(anestart), eng_we = n(aneend), spec_lo = pmax(n(anestart), n(casestart)), spec_we = n(caseend))
  tm[!is.na(eng_ws) & !is.na(eng_we) & eng_we <= eng_ws, c("eng_ws", "eng_we") := .(NA_real_, NA_real_)][] }
# 选一个时间窗：kind = "eng" 或 "spec" → LOG_ID、ws、we（无定义的去掉）
m_win <- function(w, kind) { x <- if (kind == "eng") w[, .(LOG_ID, ws = eng_ws, we = eng_we)] else w[, .(LOG_ID, ws = spec_ws, we = spec_we)]
  x[!is.na(ws) & !is.na(we) & we > ws] }

# ---------- 第 3 步：每个来源每个时间点一个值 ----------
# 时间窗内的读数（按精确时间戳筛选）；同一来源同一时刻：有直接 MAP 时只用直接 MAP，再取中位数（与 03 第 161–163 行相同）。另返回每台每个来源去重前的条数（动脉线条件用）
# floor_min = TRUE（MOVER 规格一侧；方案 §5 第 3 步，作者 2026-10-22 修订）：时间窗按精确时间戳定位之后，每个时间戳归入所在分钟（向下取整），
#   同一来源同一分钟的读数再按上面的写法合并。引擎一侧 floor_min = FALSE，保留精确时间戳（与 c0b-exposure-r3 冻结的引擎相同）
m_points <- function(rd, win, floor_min = FALSE) {
  b <- merge(rd, win, by = "LOG_ID")[t >= ws & t <= we]
  nrec <- b[, .(n = .N), by = .(LOG_ID, src)]
  if (floor_min) b[, t := floor(t / 60) * 60]
  b[, keep := is_map == max(is_map), by = .(LOG_ID, src, t)]
  p <- b[keep == TRUE, .(map = median(map)), by = .(LOG_ID, src, t)]
  list(p = p, nrec = nrec) }

# ---------- 第 4 步：分辨率（D3：五分钟中位数，只替换有创序列） ----------
# 有效窗口：有创序列在窗口内的观测 ≥240 秒（模块 A 区间引擎：R1 = 读数延续 ≤120 秒）且窗口内至少一个读数；中位数只覆盖它自己的窗口
m_d3 <- function(art_p, win, phase_min) {
  if (!nrow(art_p)) return(data.table(LOG_ID = character(), t0 = numeric(), t1 = numeric(), map = numeric()))
  r <- art_p[, .(LOG_ID, t, map)]; w <- win[LOG_ID %in% r$LOG_ID, .(LOG_ID, ws, we)]
  R1 <- readings_to_iv(r, w, carry = D3_R1_CARRY)
  window_medians(R1, r, w, len = D3_LEN, phase = phase_min * 60, min_frac = D3_MINOBS / D3_LEN) }

# ---------- 第 5–6 步：来源与沿用 → 覆盖区段 ----------
# P：第 3 步的点（LOG_ID、src、t、map）；IV：第 4 步的有创中位数区间（或 NULL）；win：所用时间窗；
# src_rule = "eng"（整台一个来源：有创条件成立用有创，否则袖带）或 "spec"（同一分钟两个来源取较高值，先合并后沿用）；carry_min：沿用上限
# art_case：引擎来源规则下以有创为来源的 LOG_ID
# 返回 list(seg = LOG_ID、a、b、v（区段 [a, b) 取值 v）, slot = LOG_ID、g、v（每个值的时刻与取值，供最低 MAP））
m_segments <- function(P, IV, win, src_rule, carry_min, art_case = character()) {
  L <- carry_min * 60
  if (!is.null(IV)) {                                                                # D3：有创序列由中位数区间取代（只在有创病例中；引擎规则下有创病例不用袖带）
    Pc <- if (src_rule == "eng") P[src == "cuff" & !(LOG_ID %in% art_case)] else P[src == "cuff"]
    IVu <- if (src_rule == "eng") IV[LOG_ID %in% art_case] else IV
    return(m_segments_d3(Pc, IVu, win, carry_min)) }
  # 全分辨率：引擎规则整台一个来源；规格规则同一时刻（MOVER 规格一侧为同一分钟）两个来源取较高值；沿用只填补到下一个记录值为止
  if (src_rule == "eng") { use_art <- P$LOG_ID %in% art_case; Pt <- P[(use_art & src == "art") | (!use_art & src == "cuff")] } else Pt <- P
  pts <- Pt[, .(v = max(map)), by = .(LOG_ID, g = t)]
  pts <- merge(pts, win, by = "LOG_ID")[g <= we]                                    # 点已在 m_points 中按精确时间戳筛进时间窗；取整后可能早于 ws（同一分钟内），覆盖从 ws 起算
  setorder(pts, LOG_ID, g)
  pts[, ng := shift(g, type = "lead"), by = LOG_ID][is.na(ng), ng := we]
  pts[, cend := pmin(ng, g + L, we)]                                                # 沿用：下一个值、上限、时间窗末端，三者取最早
  seg <- pts[, .(LOG_ID, a = pmax(g, ws), b = cend, v)][b > a]; setorder(seg, LOG_ID, a)
  list(seg = seg, slot = pts[, .(LOG_ID, g, v)]) }

# D3 的覆盖（方案 §5 第 4–6 步）：Pc = 袖带点（每分钟一个值），IV = 有效中位数区间 [t0, t1)。把时间窗按全部边界切成基本区间，每一段：
#   这一分钟有记录的袖带值 → 取它与覆盖这一段的中位数中较高者；否则有中位数 → 中位数；否则在最近一个袖带值的沿用范围内 → 该袖带值；否则未覆盖
#   沿用（第 6 步）：从袖带值的时间戳起，到下一个有记录值的时间（下一个袖带值，或被有效中位数覆盖的第一个时刻）、沿用上限、时间窗末端三者中最早者为止；
#   被中位数覆盖的分钟算作有记录值，沿用在那里停止，不跨过中位数窗口继续填补后面的时段；中位数本身不沿用（2026-10-22 作者更正）
m_segments_d3 <- function(Pc, IV, win, carry_min) {
  L <- carry_min * 60
  cu <- merge(Pc[, .(c = max(map)), by = .(LOG_ID, g = t)], win, by = "LOG_ID")[g <= we]; setorder(cu, LOG_ID, g)
  cu[, ng := shift(g, type = "lead"), by = LOG_ID][is.na(ng), ng := we]
  cu[, `:=`(r0 = pmax(g, ws), r1 = pmin(g + 60, ng, we))]
  iv <- merge(IV[, .(LOG_ID, t0, t1, m = map)], win, by = "LOG_ID")[, `:=`(t0 = pmax(t0, ws), t1 = pmin(t1, we))][t1 > t0]
  cu[, id := .I]                                                                     # 这一分钟之后第一个被中位数覆盖的时刻
  nm <- iv[cu, on = .(LOG_ID, t1 > r1), .(id = i.id, x = pmax(x.t0, i.r1)), nomatch = NULL][, .(nm = min(x)), by = id]
  cu[nm, nm := i.nm, on = "id"]; if (!"nm" %in% names(cu)) cu[, nm := NA_real_]
  # U42 更正（2026-10-30）：这一分钟 [r0, r1) 全部被同一个有效中位数区间覆盖、且中位数 m > c（严格大于）时，较高值规则取中位数，这个袖带值在本分钟没有被采用，
  #   不沿用（e = r1）；m <= c（含相等）照旧沿用；只被部分覆盖的分钟按冻结写法
  lost <- iv[cu, on = .(LOG_ID, t0 <= r0, t1 >= r1), .(id = i.id, m = x.m, c = i.c), nomatch = NULL][m > c, unique(id)]
  cu[, e := fifelse(id %in% lost, r1, pmin(ng, g + L, we, nm, na.rm = TRUE))]
  br <- unique(rbind(win[LOG_ID %in% c(cu$LOG_ID, iv$LOG_ID), .(LOG_ID, x = ws)], win[LOG_ID %in% c(cu$LOG_ID, iv$LOG_ID), .(LOG_ID, x = we)],
                     iv[, .(LOG_ID, x = t0)], iv[, .(LOG_ID, x = t1)], cu[, .(LOG_ID, x = r0)], cu[, .(LOG_ID, x = r1)], cu[, .(LOG_ID, x = e)]))
  br <- merge(br, win, by = "LOG_ID")[x >= ws & x <= we, .(LOG_ID, x)]; setorder(br, LOG_ID, x)
  el <- br[, .(a = head(x, -1), b = tail(x, -1)), by = LOG_ID][b > a][, mid := (a + b) / 2]
  el[iv, med := i.m, on = .(LOG_ID, mid >= t0, mid < t1)]
  el[cu, rec := i.c, on = .(LOG_ID, mid >= r0, mid < r1)]
  el[cu[e > r1], car := i.c, on = .(LOG_ID, mid >= r1, mid < e)]
  for (v in c("med", "rec", "car")) if (!v %in% names(el)) el[, (v) := NA_real_]
  el[, v := fifelse(!is.na(rec), pmax(rec, med, na.rm = TRUE), fifelse(!is.na(med), med, car))]
  seg <- el[!is.na(v), .(LOG_ID, a, b, v)]; setorder(seg, LOG_ID, a)
  slot <- rbind(cu[, .(LOG_ID, g = r0, v = c)], iv[, .(LOG_ID, g = t0, v = m)])
  list(seg = seg, slot = slot) }

# 顺序敏感性分析（第 1 项，规格组合）：每个来源各自沿用，再在每个时刻取较高值
m_segments_separate <- function(P, win, carry_min) {
  sa <- m_segments(P[src == "art"], NULL, win, "spec", carry_min)$seg; sc <- m_segments(P[src == "cuff"], NULL, win, "spec", carry_min)$seg
  s <- rbind(sa, sc); if (!nrow(s)) return(list(seg = s, slot = data.table(LOG_ID = character(), g = numeric(), v = numeric())))
  br <- unique(rbind(s[, .(LOG_ID, x = a)], s[, .(LOG_ID, x = b)])); setorder(br, LOG_ID, x)
  el <- br[, .(a = head(x, -1), b = tail(x, -1)), by = LOG_ID][b > a][, mid := (a + b) / 2]
  y <- s[, .(LOG_ID, a2 = a, b2 = b, v)]; setkey(y, LOG_ID, a2, b2); el[, `:=`(m0 = mid, m1 = mid)]
  j <- foverlaps(el, y, by.x = c("LOG_ID", "m0", "m1"), by.y = c("LOG_ID", "a2", "b2"), nomatch = NULL)[mid >= a2 & mid < b2]
  seg <- j[, .(v = max(v)), by = .(LOG_ID, a, b)]; setorder(seg, LOG_ID, a)
  list(seg = seg, slot = P[, .(LOG_ID, g = t, v = map)]) }

# ---------- 第 7 步：计数 ----------
# H = 低于 65 的分钟；U = 时间窗内没有被任何值覆盖的分钟（区段互不重叠，所以 U = 窗长 − 覆盖）；H55；发作 = 首尾相接的 <65 区段合并后的段数与最长段；最低 MAP = 所有值中的最小值
m_count <- function(S, win) {
  seg <- S$seg; seg[, len := (b - a) / 60]
  h <- seg[, .(H = sum(len[v < THR]), H55 = sum(len[v < THR55]), cov = sum(len)), by = LOG_ID]
  lo <- seg[v < THR][order(LOG_ID, a)]
  if (nrow(lo)) { lo[, brk := c(TRUE, abs(a[-1] - b[-.N]) > 1e-6), by = LOG_ID][, ep := cumsum(brk), by = LOG_ID]
    ep <- lo[, .(el = sum(len)), by = .(LOG_ID, ep)][, .(n_ep = .N, longest = max(el)), by = LOG_ID] } else ep <- data.table(LOG_ID = character(), n_ep = integer(), longest = numeric())
  mn <- S$slot[, .(min_map = min(v)), by = LOG_ID]
  out <- merge(win[, .(LOG_ID, dur = (we - ws) / 60)], h, by = "LOG_ID", all.x = TRUE)
  out <- merge(merge(out, ep, by = "LOG_ID", all.x = TRUE), mn, by = "LOG_ID", all.x = TRUE)
  out[is.na(H), `:=`(H = 0, H55 = 0, cov = 0)][is.na(n_ep), `:=`(n_ep = 0L, longest = 0)]
  out[, U := pmax(dur - cov, 0)]
  out[, `:=`(gt = H > FLAG_MIN, ge = H >= FLAG_MIN,
             gt_bound = fifelse(H > FLAG_MIN, "flag", fifelse(H + U <= FLAG_MIN, "noflag", "indet")),
             ge_bound = fifelse(H >= FLAG_MIN, "flag", fifelse(H + U < FLAG_MIN, "noflag", "indet")))]
  out[] }

# ---------- 一种规则组合的完整计算（第 2–7 步） ----------
# rd：第 1 步的读数；W：m_windows 的结果；win_kind；src_rule；carry_min；res = "full" 或 D3 的起点（0–4）；sep = TRUE 时用「先各自沿用」的顺序
# floor_min：MOVER 规格一侧为 TRUE（见 m_points）；此时 D3 的 5 分钟网格以起点所在的整分钟为基准，使中位数窗口与取整后的读数在同一分钟格上（写法 b 的补充）
m_run <- function(rd, W, win_kind, src_rule, carry_min, res = "full", sep = FALSE, floor_min = FALSE) {
  win <- m_win(W, win_kind); pp <- m_points(rd, win, floor_min)
  art_case <- pp$nrec[src == "art" & n >= ART_MIN_N]$LOG_ID                        # 写法 e：在所用时间窗内计数
  winD3 <- if (floor_min) copy(win)[, ws := floor(ws / 60) * 60] else win
  IV <- if (identical(res, "full")) NULL else m_d3(pp$p[src == "art"], winD3, as.integer(res))
  S <- if (sep) m_segments_separate(pp$p, win, carry_min) else m_segments(pp$p, IV, win, src_rule, carry_min, art_case)
  out <- m_count(S, win); out[, art_src := LOG_ID %in% art_case][] }

# ---------- 比较的度量（§5 第 1 项）：两个分类之间 ----------
kappa2 <- function(a, b) { po <- mean(a == b); pa <- mean(a); pb <- mean(b); pe <- pa * pb + (1 - pa) * (1 - pb); if (pe >= 1) NA_real_ else (po - pe) / (1 - pe) }
boot_net <- function(ref, comp, B, seed) { set.seed(seed); n <- length(ref); d <- replicate(B, { i <- sample.int(n, n, TRUE); mean(comp[i]) - mean(ref[i]) })
  unname(quantile(d, c(.025, .975), type = 7)) }
reclass <- function(ref, comp, eng_min, B = 2000, seed = 1L) {
  ci <- boot_net(ref, comp, B, seed); near <- eng_min >= 10 & eng_min <= 20
  data.table(n = length(ref), ref_flag = sum(ref), comp_flag = sum(comp), flag_to_not = sum(ref & !comp), not_to_flag = sum(!ref & comp),
             reclass_prop = mean(ref != comp), net_diff = mean(comp) - mean(ref), net_lo = ci[1], net_hi = ci[2], kappa = kappa2(ref, comp),
             near_n = sum(near), near_flag_to_not = sum(ref & !comp & near), near_not_to_flag = sum(!ref & comp & near)) }

# ---------- 一个人群的全部计算（§5 第 1–5 项）：驱动脚本 R/U28_m.R 读数据后调用；单元测试用合成数据调用 ----------
# rd：第 1 步的读数；tm：时间界限；art_ref：动脉线病例（引擎条件，引擎时间窗）；eng_ref：LOG_ID、Href（冻结的引擎分钟，用于核对）；fl：MOVER 规格一侧取整
m_population <- function(rd, tm, art_ref, eng_ref, fl, B, seed) {
  ids <- tm$LOG_ID; W <- m_windows(rd, tm); offmin <- unique(rd[t %% 60 != 0]$LOG_ID)
  E <- m_run(rd, W, "eng", "eng", CARRY_ENG, "full", FALSE, FALSE)
  k <- merge(E, eng_ref, by = "LOG_ID"); stopifnot(nrow(k) == nrow(eng_ref), max(abs(k$H - k$Href)) < 1e-9, setequal(E[art_src == TRUE]$LOG_ID, art_ref))   # 引擎组合逐台重现冻结的引擎
  S <- m_run(rd, W, "spec", "spec", CARRY_SPEC, "full", FALSE, fl)
  SP <- m_run(rd, W, "spec", "spec", CARRY_SPEC, "full", TRUE, fl)                # 顺序敏感性分析：先各自沿用、再取较高值
  pp <- m_points(rd, m_win(W, "spec"), fl)$p
  first <- pp[pp[, .I[t == min(t)], by = LOG_ID]$V1][, .(first_map = max(map)), by = LOG_ID]   # 规格时间窗内第一个有效 MAP（两个来源取较高值）
  rda <- rd[LOG_ID %in% art_ref]; Wa <- W[LOG_ID %in% art_ref]
  D3 <- lapply(PHASES, function(p) m_run(rda, Wa, "spec", "spec", CARRY_SPEC, p, FALSE, fl)); names(D3) <- paste0("d3_", PHASES)
  CMB <- CJ(src = c("eng", "spec"), carry = c(CARRY_ENG, CARRY_SPEC), res = c("full", "0"))[, key := sprintf("f_%s_%d_%s", src, carry, res)]
  F8 <- lapply(seq_len(nrow(CMB)), function(i) m_run(rda, Wa, "spec", CMB$src[i], CMB$carry[i], CMB$res[i], FALSE, fl)); names(F8) <- CMB$key
  pick <- function(x, p, cols = c("H", "U", "gt", "ge", "gt_bound", "ge_bound", "H55", "min_map", "n_ep", "longest", "dur")) setnames(x[, c("LOG_ID", cols), with = FALSE], cols, paste0(p, "_", cols))
  cases <- data.table(LOG_ID = ids, art = ids %in% art_ref, offmin = ids %in% offmin, spec_defined = ids %in% W[!is.na(spec_ws)]$LOG_ID)
  cases <- Reduce(function(a, b) merge(a, b, by = "LOG_ID", all.x = TRUE), c(list(cases, pick(E, "eng"), pick(S, "spec"), pick(SP, "sep", c("H", "U", "gt", "ge")), first),
    lapply(names(D3), function(n) pick(D3[[n]], n, c("H", "U", "gt", "ge", "gt_bound", "ge_bound"))), lapply(names(F8), function(n) pick(F8[[n]], n, c("H", "U", "gt", "ge", "gt_bound", "ge_bound")))))
  setorder(cases, LOG_ID)
  sk <- 0L; cmp <- function(ref, comp, em, lab, sub) { sk <<- sk + 1L; cbind(data.table(比较 = lab, 子集 = sub), reclass(ref, comp, em, B, seed + sk)) }
  dd <- cases[spec_defined == TRUE]; subs <- list(全部 = rep(TRUE, nrow(dd)), 动脉线 = dd$art, 其他 = !dd$art)
  it1 <- rbindlist(lapply(names(subs), function(s) { x <- dd[subs[[s]]]; xe <- x[!is.na(first_map) & first_map >= THR]
    rbind(cmp(x$eng_gt, x$spec_gt, x$eng_H, "引擎 >15 vs 规格 >15", s), cmp(x$eng_ge, x$spec_ge, x$eng_H, "引擎 ≥15 vs 规格 ≥15（敏感性）", s),
          cmp(x$eng_gt, x$sep_gt, x$eng_H, "引擎 >15 vs 规格 >15（先各自沿用、再取较高值）", s),
          cmp(xe$eng_gt, xe$spec_gt, xe$eng_H, "引擎 >15 vs 规格 >15（排除规格时间窗内第一个有效 MAP <65 的病例）", s)) }))
  mins <- dd[, .(n = .N, 规格减引擎分钟_中位数 = median(spec_H - eng_H), P25 = quantile(spec_H - eng_H, .25), P75 = quantile(spec_H - eng_H, .75), 均值 = mean(spec_H - eng_H))]
  da <- cases[art == TRUE & spec_defined == TRUE]
  it2 <- rbindlist(lapply(PHASES, function(p) cmp(da$spec_gt, da[[paste0("d3_", p, "_gt")]], da$eng_H, sprintf("规格全分辨率 vs 五分钟中位数（起点 %d 分钟）", p), "动脉线")))
  ref8 <- "f_spec_5_full"
  it3a <- rbindlist(lapply(CMB$key, function(kk) cmp(da[[paste0(ref8, "_gt")]], da[[paste0(kk, "_gt")]], da$eng_H, sprintf("%s vs 规格组合", kk), "动脉线")))
  ab <- CMB[, .(src, carry, res)]
  edges <- rbindlist(lapply(seq_len(nrow(CMB)), function(i) rbindlist(lapply(seq_len(nrow(CMB)), function(j) if (j > i && sum(unlist(ab[i]) != unlist(ab[j])) == 1) data.table(a = CMB$key[i], b = CMB$key[j])))))
  stopifnot(nrow(edges) == 12)
  it3b <- rbindlist(lapply(seq_len(nrow(edges)), function(i) cmp(da[[paste0(edges$a[i], "_gt")]], da[[paste0(edges$b[i], "_gt")]], da$eng_H, sprintf("%s → %s", edges$a[i], edges$b[i]), "动脉线")))
  bnd <- function(x, p, lab, sub) rbindlist(lapply(c("gt", "ge"), function(bb) { v <- x[[paste0(p, "_", bb, "_bound")]]
    data.table(规则 = lab, 子集 = sub, 边界 = if (bb == "gt") ">15" else "≥15", n = length(v), 一定标记 = sum(v == "flag"), 一定不标记 = sum(v == "noflag"), 无法确定 = sum(v == "indet"),
               无法确定比例 = mean(v == "indet"), 标记比例下限 = mean(v == "flag"), 标记比例上限 = mean(v != "noflag")) }))
  it4 <- rbindlist(c(lapply(names(subs), function(s) rbind(bnd(dd[subs[[s]]], "eng", "引擎组合", s), bnd(dd[subs[[s]]], "spec", "规格组合", s))),
                     lapply(PHASES, function(p) bnd(da, paste0("d3_", p), sprintf("规格组合，五分钟中位数（起点 %d）", p), "动脉线")), lapply(CMB$key, function(kk) bnd(da, kk, kk, "动脉线"))))
  it5 <- dd[, .(n = .N, 规格失败_gt15 = sum(spec_gt), 比例_gt15 = mean(spec_gt), 规格失败_ge15 = sum(spec_ge), 比例_ge15 = mean(spec_ge)), keyby = .(监测方式 = fifelse(art, "动脉线", "其他"))]
  meta <- data.table(病例 = length(ids), 规格时间窗无定义 = sum(!cases$spec_defined), 动脉线 = sum(cases$art), 有不在整分钟上记录的病例 = sum(cases$offmin))
  list(cases = cases, item1 = it1, item1_minutes = mins, item2 = it2, item3_vs_spec = it3a, item3_paths = it3b, item4 = it4, item5 = it5, meta = meta) }
# 第 6 项：三个人群的第 1–3 项并列（净差与 CI；方向是否相同、CI 是否重叠；定性）
m6_assemble <- function(L) {
  X <- rbindlist(lapply(names(L), function(p) rbindlist(lapply(c("item1", "item2", "item3_vs_spec", "item3_paths"), function(f) L[[p]][[f]][, .(项 = f, 比较, 子集, 人群 = p, net_diff, net_lo, net_hi)]))))
  W <- dcast(X[, .(项, 比较, 子集, 人群, est = sprintf("%.4f (%.4f to %.4f)", net_diff, net_lo, net_hi), nd = net_diff, lo = net_lo, hi = net_hi)], 项 + 比较 + 子集 ~ 人群, value.var = c("est", "nd", "lo", "hi"))
  W[, `:=`(R0与VitalDB方向相同 = sign(nd_R0) == sign(nd_VDB), C与VitalDB方向相同 = sign(nd_C) == sign(nd_VDB), R0与VitalDB的CI重叠 = lo_R0 <= hi_VDB & lo_VDB <= hi_R0, C与VitalDB的CI重叠 = lo_C <= hi_VDB & lo_VDB <= hi_C)]
  W[, c("项", "比较", "子集", "est_R0", "est_C", "est_VDB", "R0与VitalDB方向相同", "C与VitalDB方向相同", "R0与VitalDB的CI重叠", "C与VitalDB的CI重叠"), with = FALSE] }
