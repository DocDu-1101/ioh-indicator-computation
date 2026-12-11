# ============================================================
# U44a 合成测例（U44a 指令第 2 节，加 Claude 答复第 3.2 节第 6 条的改动；全部用手造的小序列，不碰真实数据，期望值都能手算）
#   用法：Rscript --vanilla tests/test_U44.R <输出文件>（默认 output_safe/U44_dev_tests.md）；输出不含时间，两次独立运行应逐字节相同
#     公开代码包（没有 git 仓库）中：U44_FROZEN_LOCAL=1 Rscript --vanilla tests/test_U44.R <输出文件>（用包内的冻结文件，即 tag u42-d3fix-code-r1 的版本）
#   被测：R/U44_lib.R；计时逻辑来自 tag u42-d3fix-code-r1 的冻结函数（u44_source_frozen()）
# ============================================================
args <- commandArgs(TRUE); OUTF <- if (length(args)) args[1] else file.path("output_safe", "U44_dev_tests.md")
source(file.path("R", "U44_lib.R")); FZ <- if (nzchar(Sys.getenv("U44_FROZEN_LOCAL"))) u44_source_local() else u44_source_frozen()   # 公开代码包中设 U44_FROZEN_LOCAL=1（没有 git 仓库）
M <- 60; REC <- list()
rec <- function(id, what, expected, got, ok) { REC[[length(REC) + 1L]] <<- data.table(id = id, what = what, expected = expected, got = got, result = if (isTRUE(ok)) "PASS" else "FAIL")
  cat(sprintf("[%s] %s %s\n", if (isTRUE(ok)) "PASS" else "FAIL", id, what)) }
mk <- function(id, mins, vals) data.table(LOG_ID = id, t = mins * M, map = vals)
fmt <- function(x) paste(format(x, trim = TRUE, nsmall = 0), collapse = ", ")
HU <- function(r) sprintf("H %g、U %g、%s", r$H, r$U, r$gt_bound)
run <- function(scen, par, ref, P, R1, carries, ...) { pts <- u44_expand(scen, par, ref$ref, P, R1, ...); win <- u44_windows(par, ref$ref); u44_compute(pts, win, carries) }

# ---------- 1 交接示例 ----------
v1 <- c(80, rep(50, 4), 80, rep(80, 5), rep(50, 12), rep(80, 8)); P1 <- mk("T1", 0:30, v1); rf1 <- u44_reference(P1, min_len = 0)
a5 <- run("S3", data.table(LOG_ID = "T1", G = 4, draw = "x", s = 1 * M), rf1, P1, rf1$R1, 5); a1 <- run("S3", data.table(LOG_ID = "T1", G = 4, draw = "x", s = 1 * M), rf1, P1, rf1$R1, 1)
rec("1a", "交接示例：参考 H = 16、U = 0、标记", "Href 16、U_R1 0、flag", sprintf("Href %g、U_R1 %g、%s", rf1$ref$Href, rf1$ref$U_R1, rf1$ref$ref_cls), rf1$ref$Href == 16 && rf1$ref$U_R1 == 0 && rf1$ref$ref_cls == "flag")
rec("1b", "遮挡 t = 1–4，5 分钟上限", "H 12、U 0、noflag", HU(a5), a5$H == 12 && a5$U == 0 && a5$gt_bound == "noflag")
rec("1c", "遮挡 t = 1–4，1 分钟上限（不可判定，且覆盖 Href）", "H 12、U 4、indet；12 ≤ 16 ≤ 16", HU(a1), a1$H == 12 && a1$U == 4 && a1$gt_bound == "indet" && a1$H <= 16 && 16 <= a1$H + a1$U)

# ---------- 2 覆盖性质：1,000 组随机序列与随机遮挡 ----------
set.seed(44002); N2 <- 1000L
P2 <- rbindlist(lapply(seq_len(N2), function(i) { L <- sample(30:120, 1); m <- 0:L; drop <- which(runif(length(m)) < 0.15 & m > 0 & m < L)
  if (length(drop)) { drop <- drop[c(TRUE, diff(drop) > 1)]; m <- m[-drop] }       # 偶尔有 2 分钟的间隔（R1 仍完全覆盖）；空的 drop 不能用逻辑下标
  v <- round(pmin(pmax(65 + cumsum(rnorm(length(m), 0, 4)), 30), 110)); mk(sprintf("R%04d", i), m, v) }))
rf2 <- u44_reference(P2, min_len = 0); stopifnot(all(rf2$ref$U_R1 == 0))
mm2 <- rf2$ref[, .(m = seq(ws, we - M, by = M)), by = LOG_ID]; mm2[, keepp := runif(1), by = LOG_ID]; k2 <- mm2[runif(.N) < keepp, .(LOG_ID, draw = "1", m)]
k2[, map := u44_r1_at(rf2$R1, LOG_ID, m)]; w2 <- u44_windows(data.table(LOG_ID = rf2$ref$LOG_ID, draw = "1"), rf2$ref)
c2 <- merge(u44_compute(k2, w2, c(1, 5, 15)), rf2$ref[, .(LOG_ID, Href)], by = "LOG_ID")[, cov := H <= Href + 1e-9 & Href <= H + U + 1e-9]
p2 <- c2[, .(cov = mean(cov), nc = sum(!cov)), by = carry]
rec("2a", "覆盖性质：1 分钟上限下覆盖率 100%（1,000 组）", "覆盖率 100%", sprintf("%.1f%%（不覆盖 %d 组）", 100 * p2[carry == 1]$cov, p2[carry == 1]$nc), p2[carry == 1]$nc == 0)
rec("2b", "5、15 分钟上限下出现不覆盖（证明测试有效）", "两者都有不覆盖", sprintf("5 分钟 %d 组，15 分钟 %d 组", p2[carry == 5]$nc, p2[carry == 15]$nc), p2[carry == 5]$nc > 0 && p2[carry == 15]$nc > 0)

# ---------- 3 S0 恒等（每分钟都有读数的序列） ----------
set.seed(44003); P3 <- rbindlist(lapply(1:50, function(i) { L <- sample(20:90, 1); mk(sprintf("S%02d", i), 0:L, round(runif(L + 1, 45, 90))) })); rf3 <- u44_reference(P3, min_len = 0)
c3 <- merge(run("S0", data.table(LOG_ID = rf3$ref$LOG_ID, draw = "0"), rf3, P3, rf3$R1, U44$CARRIES), rf3$ref[, .(LOG_ID, Href)], by = "LOG_ID")
rec("3", "S0 恒等：六个沿用上限下 H = Href、U = 0（50 例）", "300 组都相等", sprintf("%d / %d 组相等", sum(abs(c3$H - c3$Href) < 1e-9 & c3$U == 0), nrow(c3)), all(abs(c3$H - c3$Href) < 1e-9 & c3$U == 0))

# ---------- 4 固定时间窗 ----------
P4 <- mk("F1", 0:20, c(50, 50, 50, rep(80, 18))); rf4 <- u44_reference(P4, min_len = 0)
a4 <- run("S3", data.table(LOG_ID = "F1", G = 3, draw = "x", s = 0), rf4, P4, rf4$R1, 5)
rec("4", "遮挡掉开头 3 个读数：时间窗起点不动，0–3 分钟计为 U", "H 0、U 3（时间窗 0–20）", sprintf("%s；时间窗 %g–%g", HU(a4), rf4$ref$ws / M, rf4$ref$we / M), a4$H == 0 && a4$U == 3 && rf4$ref$ws == 0)

# ---------- 5 S2b 不偷看 ----------
mins5 <- 0:61; vA <- ifelse(mins5 %% 3 == 0, 80, 50); vB <- rep(80, length(mins5))
own5 <- data.table(DID = "D5", cls = c("≥65", "≥65", "≥65", "≥65", "<55", "<55", "<55"), len = c(3, 6, 3, 6, 1, 1, 1), cens = FALSE)
pop5 <- data.table(cls = c("≥65", "55–64", "<55"), len = c(1, 1, 1), cens = FALSE)
s2b5 <- function(v) { P <- mk("B5", mins5, v); rf <- u44_reference(P, min_len = 0)
  u44_gen_S2b(data.table(LOG_ID = "B5", draw = 1:5, DID = "D5"), rf$ref, rf$R1, data.table(LOG_ID = "B5", draw = 1:5, m = 0), copy(own5), pop5, seed = 5L)$minutes }
x5a <- s2b5(vA); x5b <- s2b5(vB)
rec("5", "S2b 不偷看：取点时刻都是正常值、中间全是低值，与中间改为正常值时取点相同", "两种序列的取点逐个相同", sprintf("取点 %d 个；相同：%s", nrow(x5a), identical(x5a, x5b)), identical(x5a, x5b) && all(x5a$m %% (3 * M) == 0))

# ---------- 6 S2b 删失（第 6 稿第 3 节 ⑤） ----------
set.seed(44006); sA <- data.table(cls = "≥65", len = c(3, 3, 5, 4), cens = c(FALSE, FALSE, FALSE, TRUE))
dA <- replicate(20000, u44_draw_interval(sA, data.table(cls = "≥65", len = 7, cens = FALSE)))
sA2 <- data.table(cls = "≥65", len = c(4, 5), cens = c(TRUE, FALSE)); dA2 <- replicate(200, u44_draw_interval(sA2, data.table(cls = "≥65", len = 7, cens = FALSE)))
rec("6a", "供体 {3, 3, 5, 删失 4}：抽到删失 4 时只能重抽到 5", "结果只有 3、5（5 的频率 0.5）；{删失 4, 5} 时总是 5", sprintf("取值 {%s}，5 的频率 %.3f；{删失 4, 5}：{%s}", fmt(sort(unique(dA))), mean(dA == 5), fmt(sort(unique(dA2)))),
    setequal(unique(dA), c(3, 5)) && abs(mean(dA == 5) - 0.5) < 0.02 && all(dA2 == 5))
sB <- data.table(cls = "≥65", len = c(7, 7, 7), cens = TRUE); pB <- data.table(cls = "≥65", len = c(2, 9, 10), cens = FALSE); dB <- replicate(500, u44_draw_interval(sB, pB))
rec("6b", "删失间隔是该供体该类别中最长的：转到全体中长于 c 的间隔", "结果只有 9、10", sprintf("取值 {%s}", fmt(sort(unique(dB)))), setequal(unique(dB), c(9, 10)))
sC <- data.table(cls = "≥65", len = c(12, 12, 12), cens = TRUE); dC <- replicate(50, u44_draw_interval(sC, pB))
P6 <- mk("C6", 0:60, rep(80, 61)); rf6 <- u44_reference(P6, min_len = 0)
z6 <- u44_gen_S2b(data.table(LOG_ID = "C6", draw = 1:3, DID = "D6"), rf6$ref, rf6$R1, data.table(LOG_ID = "C6", draw = 1:3, m = 0), data.table(DID = "D6", cls = "≥65", len = c(12, 12, 12), cens = TRUE), pB, seed = 6L)
rec("6c", "全体中也没有长于 c 的间隔：停止取点，计入停止次数", "抽取返回 NA；3 个抽样都只有第一个取点，停止 3 次", sprintf("NA %d / 50；每个抽样的取点 %s；停止 %d 次", sum(is.na(dC)), fmt(z6$minutes[, .N, by = draw]$N), sum(z6$stops$stopped)),
    all(is.na(dC)) && all(z6$minutes[, .N, by = draw]$N == 1) && sum(z6$stops$stopped) == 3)

# ---------- 7 S2c ----------
set.seed(44007); P7 <- mk("E7", 0:90, round(runif(91, 50, 90))); rf7 <- u44_reference(P7, min_len = 0)
z7 <- u44_gen_S2b(data.table(LOG_ID = "E7", draw = 1:4, DID = "D7"), rf7$ref, rf7$R1, data.table(LOG_ID = "E7", draw = 1:4, m = 0),
                  data.table(DID = "D7", cls = rep(c("<55", "55–64", "≥65"), each = 3), len = c(2, 3, 4, 3, 4, 5, 4, 6, 8), cens = FALSE), pop5, seed = 7L)$minutes
c7 <- u44_expand_S2c(u44_gen_S2c(z7), rf7$ref); nb <- z7[, .N, by = draw]; nc <- c7[, .N, by = draw]
ok7 <- identical(nb$N, nc$N) && all(c7[, .(ok = all(m / M == floor((seq_len(.N) - 0.5) * 90 / .N))), by = draw]$ok)
rec("7", "S2c：读数数目与对应的 S2b 抽样相同，并且等间隔（t0 + ⌊(i − 1/2) L / n⌋）", "每个抽样 n 相同、位置符合公式", sprintf("S2b n = %s；S2c n = %s", fmt(nb$N), fmt(nc$N)), ok7)

# ---------- 8 供体对齐 ----------
dwin8 <- data.table(DID = "D8", ws = 0, we = 120 * M); dpts8 <- data.table(DID = "D8", t = c(0:15, seq(20, 120, by = 5)) * M, map = 80)
P8 <- mk("A8", 20:80, rep(80, 61)); rf8 <- u44_reference(P8, min_len = 0); sws8 <- data.table(LOG_ID = "A8", sws = 0)
x8 <- u44_expand("S2", data.table(LOG_ID = "A8", draw = 1L, DID = "D8", delta = 0L), rf8$ref, P8, rf8$R1, spec_ws = sws8, donor_pts = dpts8, donor_win = dwin8)
rec("8", "供体对齐：供体时间窗起点后 0–15 分钟内的读数都不出现在参考病例（监测期从第 20 分钟起）", "取点为 20、25、…、75 分钟（12 个），没有早于 20 的", sprintf("%d 个：%s", nrow(x8), fmt(x8$m / M)),
    nrow(x8) == 12 && all(x8$m / M == seq(20, 75, by = 5)))

# ---------- 9 遮挡表：同一个种子两次生成，SHA-256 相同；六个沿用上限读同一张表 ----------
cand9 <- data.table(LOG_ID = "T9", DID = sprintf("D%03d", 1:5), wlen = 100 + 0:4, rank = 1:5, n_ok = 5L, zero = FALSE); need9 <- data.table(LOG_ID = "T9", need = 90)
g9 <- function() list(S2 = u44_gen_S2("T9", cand9, need9, R = 20), S3 = u44_gen_S3(rf3$ref[1:5], R = 20))
h9a <- vapply(g9(), u44_sha, ""); h9b <- vapply(g9(), u44_sha, "")
tf9 <- tempfile(fileext = ".csv"); par9 <- u44_gen_S3(rf3$ref[1:5], R = 20); fwrite(par9, tf9, eol = "\n"); h_gen <- digest::digest(file = tf9, algo = "sha256")
rd9 <- fread(tf9, colClasses = list(character = c("LOG_ID", "draw"))); h_read <- u44_sha(rd9); r9 <- run("S3", rd9, rf3, P3, rf3$R1, U44$CARRIES)
rec("9", "遮挡表：同一种子两次生成 SHA-256 相同；六个上限读同一张表（读入后的 SHA-256 与生成时相同）", "两次相同；读入 = 生成；六个上限的抽样集合相同",
    sprintf("S2 %s、S3 %s；读入 %s；六个上限的抽样数 %s", if (identical(h9a[1], h9b[1])) "相同" else "不同", if (identical(h9a[2], h9b[2])) "相同" else "不同", if (h_read == h_gen) "= 生成" else "≠ 生成", fmt(r9[, .N, by = carry]$N)),
    identical(h9a, h9b) && h_read == h_gen && length(unique(r9[, .N, by = carry]$N)) == 1)

# ---------- 10 并行与串行逐字节相同 ----------
s10 <- run("S3", rd9, rf3, P3, rf3$R1, U44$CARRIES)
pts10 <- u44_expand("S3", rd9, rf3$ref, P3, rf3$R1); win10 <- u44_windows(rd9, rf3$ref); p10 <- u44_compute(pts10, win10, U44$CARRIES, workers = 1L, frozen_dir = FZ)
rec("10", "并行（1 个工作进程，按沿用上限分块）与串行的结果逐字节相同", "SHA-256 相同", sprintf("串行 %s…，并行 %s…", substr(u44_sha(s10), 1, 12), substr(u44_sha(p10), 1, 12)), u44_sha(s10) == u44_sha(p10))

# ---------- 11 S4：最短翻转中断 ----------
P11 <- mk("G11", 0:60, c(rep(80, 10), rep(50, 18), rep(80, 33))); rf11 <- u44_reference(P11, min_len = 0); s11 <- u44_S4(P11, rf11$ref)
rec("11", "S4：低值在 10–27 分钟（Href 18）；删去 10–12 分钟时，9 分钟的正常值沿用覆盖到 13 分钟，H = 15、U = 0 → 明确未标记；G ≤ 2 时都不翻转",
    "Href 18；最短 G = 3，起点 10 分钟", sprintf("Href %g；最短 G = %s，起点 %s 分钟", rf11$ref$Href, s11$Gmin, s11$s_first / M), rf11$ref$Href == 18 && identical(s11$Gmin, 3L) && s11$s_first == 10 * M)

# ---------- 12 R 规则 ----------
r12 <- vapply(c(30, 100, 127, 88, 225), u44_R_rule, 1L)
rec("12", "R = max(20, ⌈10,000 / 参考标记病例数⌉)", "30 → 334；100 → 100；127 → 79；88 → 114；225 → 45", sprintf("30 → %d；100 → %d；127 → %d；88 → %d；225 → %d", r12[1], r12[2], r12[3], r12[4], r12[5]), identical(r12, c(334L, 100L, 79L, 114L, 45L)))

# ---------- 13 S2b 的第一个取点 ----------
P13 <- mk("H13", 20:80, rep(80, 61)); rf13 <- u44_reference(P13, min_len = 0)
s2m13 <- data.table(LOG_ID = "H13", draw = c(1L, 1L, 1L), m = c(25, 30, 45) * M)
z13 <- u44_gen_S2b(data.table(LOG_ID = "H13", draw = 1:2, DID = "D13"), rf13$ref, rf13$R1, s2m13, data.table(DID = "D13", cls = "≥65", len = c(10, 10, 10), cens = FALSE), pop5, seed = 13L)$minutes
f13 <- z13[, .(f = min(m) / M), by = draw]
rec("13", "S2b 的第一个取点 = 同一抽样 S2 在监测期内的第一个取点；S2 没有取点时 = 监测期起点", "抽样 1：25；抽样 2：20", sprintf("抽样 1：%g；抽样 2：%g", f13[draw == 1]$f, f13[draw == 2]$f), f13[draw == 1]$f == 25 && f13[draw == 2]$f == 20)

# ---------- 14 S2c 的位置 ----------
c14 <- u44_expand_S2c(data.table(LOG_ID = "P14", draw = 1L, n = 4L), data.table(LOG_ID = "P14", ws = 0, len = 100))
rec("14", "S2c 的位置：t0 = 0、L = 100、n = 4", "12、37、62、87", fmt(c14$m / M), identical(c14$m / M, c(12, 37, 62, 87)))

# ---------- 15 供体不足 ----------
dwin15 <- data.table(DID = c("E1", "E2", "E3"), ws = 0, we = c(50, 60, 70) * M); P15 <- mk("Z15", 0:100, rep(80, 101)); rf15 <- u44_reference(P15, min_len = 0)
sws15 <- data.table(LOG_ID = "Z15", sws = 0); need15 <- data.table(LOG_ID = "Z15", need = 100); cand15 <- u44_candidates(need15, dwin15)
par15 <- data.table(LOG_ID = "Z15", draw = 1L, DID = "E3", delta = 0L); dpts15 <- data.table(DID = "E3", t = seq(0, 70, by = 5) * M, map = 80)
x15 <- u44_expand("S2", par15, rf15$ref, P15, rf15$R1, spec_ws = sws15, donor_pts = dpts15, donor_win = dwin15)
c15 <- u44_compute(x15, u44_windows(par15, rf15$ref), 5); af15 <- u44_zero_affected(par15, rf15$ref, sws15, cand15)
d15 <- u44_gen_S2("Z15", cand15, need15, R = 5)
rec("15", "供体候选为 0：用窗长最长的供体；超出供体时间窗的那段计为 U；计数正确；平移 δ = 0",
    "候选 3 个（E3、E2、E1），无合格；U = 25（70–75 由 70 分钟的读数沿用，75–100 未知）；受影响 30 分钟；δ 全为 0",
    sprintf("候选 %s；合格 %d；U = %g；受影响 %g 分钟；δ = %s", fmt(cand15$DID), cand15$n_ok[1], c15$U, af15$affected, fmt(unique(d15$delta))),
    identical(cand15$DID, c("E3", "E2", "E1")) && all(cand15$zero) && cand15$n_ok[1] == 0 && c15$U == 25 && af15$affected == 30 && all(d15$delta == 0))

# ---------- 16 KM 等价 ----------
set.seed(44016); len16 <- c(rep(1:10, times = c(4, 6, 8, 7, 6, 5, 4, 3, 2, 6)), 2, 3, 3, 4, 5, 6, 7, 8, 9); cz16 <- c(rep(FALSE, 51), rep(TRUE, 9))
pop16 <- data.table(cls = "≥65", len = len16, cens = cz16); stopifnot(!pop16[len == max(len)]$cens[1])
d16 <- replicate(100000, u44_draw_interval(pop16, pop16))
km <- local({ tt <- sort(unique(len16[!cz16])); S <- 1; out <- numeric(length(tt))
  for (j in seq_along(tt)) { n <- sum(len16 >= tt[j]); d <- sum(len16 == tt[j] & !cz16); out[j] <- S * d / n; S <- S * (1 - d / n) }; setNames(out, tt) })
fr <- table(factor(d16, levels = names(km))) / length(d16); md <- max(abs(as.numeric(fr) - km))
rec("16", sprintf("KM 等价：60 个间隔（删失 %d 个，%.0f%%），重抽 100,000 次，各取值频率与 Kaplan–Meier 跳跃之差", sum(cz16), 100 * mean(cz16)), "最大差 ≤ 0.006；没有停止",
    sprintf("最大差 %.4f；NA %d 次", md, sum(is.na(d16))), md <= 0.006 && !anyNA(d16))

# ================= U44b 新增的测例 17–20（U44b 指令第 2.2 节；方案第 7 稿） =================
# ---------- 17 分批不变 ----------
# 7 个参考病例（监测期 60–100 分钟，偶有 2 分钟的间隔）、12 个供体（袖带每 2–6 分钟一个点）；R = 6
set.seed(44017); ids17 <- sprintf("Q%d", 1:7)
P17 <- rbindlist(lapply(seq_along(ids17), function(i) { L <- 60 + 6 * i; m <- 0:L; if (i %% 2 == 0) m <- m[-c(10, 31)]
  mk(ids17[i], m + 3 * i, round(pmin(pmax(66 + cumsum(rnorm(length(m), 0, 5)), 35), 110))) }))
rf17 <- u44_reference(P17, min_len = 0); stopifnot(all(rf17$ref$eligible)); REF17 <- rf17$ref; R117 <- rf17$R1
SWS17 <- REF17[, .(LOG_ID, sws = ws - (seq_len(.N) %% 3) * M)]; NEED17 <- merge(REF17[, .(LOG_ID, we)], SWS17, by = "LOG_ID")[, .(LOG_ID, need = (we - floor(sws / 60) * 60) / 60)]
DWIN17 <- data.table(DID = sprintf("D%02d", 1:12), ws = 0, we = (70 + 8 * (1:12)) * M)
DPTS17 <- rbindlist(lapply(1:12, function(j) { tt <- cumsum(c(0, sample(2:6, 60, TRUE))); tt <- tt[tt <= 70 + 8 * j]; data.table(DID = sprintf("D%02d", j), t = tt * M, map = round(runif(length(tt), 45, 95))) }))
CAND17 <- u44_candidates(NEED17, DWIN17, N = 8); DIV17 <- u44_donor_intervals(DPTS17, DWIN17); POP17 <- DIV17[, .(cls, len, cens)]
D17 <- list(REF = REF17, P = P17, R1 = R117, SWS = SWS17, NEED = NEED17, CAND = CAND17, DPTS = DPTS17, DWIN = DWIN17, prep = u44_s2b_prep(DIV17, POP17))
# 不分批、用已有的函数（U44a2 的写法）
o17 <- local({ MK <- list(S0 = data.table(LOG_ID = sort(ids17), draw = "0"), S1 = u44_gen_S1(REF17), S2 = u44_gen_S2(REF17$LOG_ID, CAND17, NEED17, R = 6)); MK$S2s <- MK$S2
  s2m <- u44_expand("S2", MK$S2, REF17, P17, R117, spec_ws = SWS17, donor_pts = DPTS17, donor_win = DWIN17)
  b2 <- u44_gen_S2b(MK$S2, REF17, R117, s2m[, .(LOG_ID, draw = as.integer(draw), m)], copy(DIV17), POP17); MK$S2b <- b2$minutes; MK$S2c <- u44_gen_S2c(b2$minutes); MK$S3 <- u44_gen_S3(REF17, R = 6)
  RS <- lapply(setNames(names(MK), names(MK)), function(s) { pts <- u44_expand(s, MK[[s]], REF17, P17, R117, spec_ws = SWS17, donor_pts = DPTS17, donor_win = DWIN17); u44_compute(pts, u44_windows(MK[[s]], REF17)) })
  list(MK = MK, RS = RS, STOPS = b2$stops, S4 = u44_S4(P17, REF17[Href > 15])) })
h17 <- function(pl) c(vapply(pl$MK[c("S0", "S1", "S2", "S2s", "S2b", "S2c", "S3")], u44_sha, ""), vapply(pl$RS[c("S0", "S1", "S2", "S2s", "S2b", "S2c", "S3")], u44_sha, ""), stops = u44_sha(pl$STOPS), S4 = u44_sha(pl$S4))
d17 <- tempfile("u44_t17_"); ha <- h17(o17)
hb <- h17(u44_pipeline(D17, R = 6, dir = file.path(d17, "all"), batch = Inf)); hc <- h17(u44_pipeline(D17, R = 6, dir = file.path(d17, "b2"), batch = 2))
# 中断再续跑：S2b 做完第 1 批后中断，打乱随机数状态；S3 做完 2 批后再中断，再打乱；第三次运行做完
i1 <- u44_pipeline(D17, R = 6, dir = file.path(d17, "int"), batch = 2, halt = list(scen = "S2b", after = 1)); invisible(runif(17))
i2 <- u44_pipeline(D17, R = 6, dir = file.path(d17, "int"), batch = 2, halt = list(scen = "S3", after = 2)); invisible(runif(23))
hd <- h17(u44_pipeline(D17, R = 6, dir = file.path(d17, "int"), batch = 2)); nb17 <- length(list.files(file.path(d17, "int"), "^S3_b"))
rec("17", "分批不变：7 例，不分批（已有函数；流水线一批）与每批 2 例的遮挡表、结果、S2b 停止与 S4 逐字节相同；S2b、S3 中途两次中断再续跑也相同",
    "四组 SHA-256 全部相同；两次中断都返回 NULL；S3 共 12 批（3 个 G × 4 批）",
    sprintf("流水线一批 = 已有函数：%s；每批 2 例 = 已有函数：%s；中断后续跑 = 已有函数：%s（%d 项）；中断返回 NULL：%s；S3 批数 %d", identical(hb, ha), identical(hc, ha), identical(hd, ha), length(ha), is.null(i1) && is.null(i2), nb17),
    identical(hb, ha) && identical(hc, ha) && identical(hd, ha) && is.null(i1) && is.null(i2) && nb17 == 12L)

# ---------- 18 面板 B 的转移 ----------
# 时间窗 0–60 分钟，只有袖带读数（整分钟）。手算（>15 的边界；H、U 为分钟）：
#   B1 每 10 分钟一个 50：5 分钟上限 H 30 → 标记；15 分钟 H 60 → 标记；1 分钟 H 6、U 54 → 不可判定
#   B2 每 10 分钟一个 80：5 分钟 H 0、U 30 → 不可判定；15 分钟 U 0 → 明确未标记；1 分钟 → 不可判定
#   B3 0、10、20 分钟 50，30、40、50 分钟 80：5 分钟 H 15、U 30 → 不可判定；15 分钟 H 30 → 标记；1 分钟 → 不可判定
#   B4 每 2 分钟一个 80（0–58）：5 分钟、15 分钟 U 0 → 明确未标记；1 分钟 U 30 → 不可判定
#   B5 0、30 分钟 50：5 分钟 H 10、U 50 → 不可判定；15 分钟 H 30 → 标记；1 分钟 → 不可判定
#   B1、B2 记为动脉线病例，其余为其他病例
rd18 <- rbind(data.table(LOG_ID = "B1", t = seq(0, 50, 10) * M, map = 50), data.table(LOG_ID = "B2", t = seq(0, 50, 10) * M, map = 80),
              data.table(LOG_ID = "B3", t = seq(0, 50, 10) * M, map = rep(c(50, 80), each = 3)), data.table(LOG_ID = "B4", t = seq(0, 58, 2) * M, map = 80),
              data.table(LOG_ID = "B5", t = c(0, 30) * M, map = 50))[, `:=`(is_map = TRUE, src = "cuff")]
W18 <- data.table(LOG_ID = paste0("B", 1:5), eng_ws = 0, eng_we = 60 * M, spec_lo = 0, spec_we = 60 * M, spec_ws = 0)
pb18 <- u44_panelB(rd18, W18, TRUE, c("B1", "B2")); ts18 <- u44_trans_summary(u44_panelB_trans(pb18))
cls18 <- dcast(pb18[carry %in% c(1, 5, 15)], LOG_ID ~ carry, value.var = "gt_bound")
exp18 <- data.table(LOG_ID = paste0("B", 1:5), `1` = "indet", `5` = c("flag", "indet", "indet", "noflag", "indet"), `15` = c("flag", "noflag", "flag", "noflag", "flag"))
g18 <- function(a, cr) ts18[art == a & carry == cr]
ok18 <- isTRUE(all.equal(as.data.frame(cls18), as.data.frame(exp18), check.attributes = FALSE)) &&
  g18(TRUE, 15)$indet_to_noflag == 1 && g18(TRUE, 15)$same == 1 && g18(TRUE, 15)$indet_to_flag == 0 && g18(FALSE, 15)$indet_to_flag == 2 && g18(FALSE, 15)$same == 1 &&
  g18(TRUE, 1)$flag_to_indet == 1 && g18(TRUE, 1)$same == 1 && g18(FALSE, 1)$noflag_to_indet == 1 && g18(FALSE, 1)$same == 2 && all(ts18$flag_to_noflag == 0 & ts18$noflag_to_flag == 0)
rec("18", "面板 B 的转移：5 个手造病例，以 5 分钟为基准；15 分钟与 1 分钟两个方向分开计数，按动脉线／其他分层",
    "15 分钟：动脉线 不可判定→明确未标记 1、不变 1；其他 不可判定→标记 2、不变 1。1 分钟：动脉线 标记→不可判定 1、不变 1；其他 明确未标记→不可判定 1、不变 2；标记与明确未标记之间互换 0",
    sprintf("三个上限下的分类与手算相同：%s；15 分钟：动脉线 %d／%d，其他 %d／%d；1 分钟：动脉线 %d／%d，其他 %d／%d", isTRUE(all.equal(as.data.frame(cls18), as.data.frame(exp18), check.attributes = FALSE)),
      g18(TRUE, 15)$indet_to_noflag, g18(TRUE, 15)$same, g18(FALSE, 15)$indet_to_flag, g18(FALSE, 15)$same, g18(TRUE, 1)$flag_to_indet, g18(TRUE, 1)$same, g18(FALSE, 1)$noflag_to_indet, g18(FALSE, 1)$same), ok18)

# ---------- 19 再加权 ----------
# (a) 20,000 例；真实的合格概率在模型族之内（logit 对 log 监测期、log 病例时长、三类与分钟数线性；样条含线性项）。容差：|拟合权重 / (1 / 真实概率) − 1| 的中位数 ≤ 0.03、P99 ≤ 0.15
set.seed(44019); n19 <- 20000L; d19 <- data.table(len = exp(rnorm(n19, log(300), 0.4)), cls_full = sample(c("flag", "noflag", "indet"), n19, TRUE, prob = c(.4, .45, .15)))
d19[, `:=`(dur = len + exp(rnorm(n19, log(60), 0.5)), h_full = rgamma(n19, 1.2, 1 / 15))]
d19[, p_true := plogis(1.2 - 0.8 * (log(len) - log(300)) - 0.5 * (log(dur) - log(360)) + c(flag = 0, noflag = 0.3, indet = -0.4)[cls_full] - 0.02 * h_full)]
d19[, eligible := runif(n19) < p_true]; f19 <- u44_ipw2(d19); re19 <- abs(f19$w[d19$eligible] * d19$p_true[d19$eligible] - 1)
# (b) 手算的加权平均：4 个合格的参考标记病例，合格概率 0.5、0.25、0.8、1.0 → 权重 2、4、1.25、1；「明确未标记」比例 0.1、0.3、0、0.5 → (0.2 + 1.2 + 0 + 0.5) / 8.25 = 0.230303
w19 <- 1 / c(0.5, 0.25, 0.8, 1); e19 <- u44_rstat(matrix(1, 1, 4), w19 * c(0.1, 0.3, 0, 0.5), w19)[["est"]]
# (c) 节点不互异（大多数为 0 分钟）：改用 log(1 + 分钟数)
d19c <- copy(d19)[seq_len(4000)][, h_full := fifelse(seq_len(.N) %% 10 == 0, h_full, 0)]; f19c <- u44_ipw2(d19c)
rec("19", "再加权：(a) 真实合格概率已知时，拟合权重接近 1 / 概率；(b) 加权平均与手算一致；(c) 样条节点不互异时改用 log(1 + 分钟数)",
    "(a) 相对误差中位数 ≤ 0.03、P99 ≤ 0.15，节点互异；(b) 0.230303；(c) 节点不互异，拟合收敛",
    sprintf("(a) 中位数 %.4f、P99 %.4f，节点互异 %s；(b) %.6f；(c) 节点互异 %s，收敛 %s", median(re19), quantile(re19, .99), f19$distinct, e19, f19c$distinct, f19c$converged),
    median(re19) <= 0.03 && quantile(re19, .99) <= 0.15 && f19$distinct && f19$converged && abs(e19 - 1.9 / 8.25) < 1e-12 && !f19c$distinct && f19c$converged)

# ---------- 20 比例之比与蒙特卡洛标准误 ----------
# 3 个病例各 4 个抽样（5 分钟上限）：A（Href 20，标记）flag、noflag、indet、noflag；B（Href 18，标记）flag、flag、flag、noflag；C（Href 5，未标记）noflag、flag、indet、indet
#   已判定者中的错误率 = (0.5 + 0.25 + 0.25) / (0.75 + 1 + 0.5) = 1 / 2.25 = 0.444444；主要指标 = (0.5 + 0.25) / 2 = 0.375
#   MCSE = √(s_A² / 4 + s_B² / 4) / 2，s_A² = var(0, 1, 0, 1) = 1/3，s_B² = var(0, 0, 0, 1) = 1/4 → √(7/48) / 2 = 0.190941
#   重抽样的次数矩阵 (1, 1, 1) 与 (2, 0, 1)：主要指标 0.375 与 0.5 → 百分位 2.5% 0.378125、97.5% 0.496875
b20 <- list(A = c("flag", "noflag", "indet", "noflag"), B = c("flag", "flag", "flag", "noflag"), C = c("noflag", "flag", "indet", "indet"))
res20 <- rbindlist(lapply(names(b20), function(k) data.table(LOG_ID = k, draw = as.character(1:4), carry = 5, gt_bound = b20[[k]])))
res20[, `:=`(H = fifelse(gt_bound == "flag", 20, fifelse(gt_bound == "noflag", 5, 10)), U = fifelse(gt_bound == "indet", 10, 0), cov = 60, carried = 0, ge_bound = gt_bound)]
ref20 <- data.table(LOG_ID = c("A", "B", "C"), Href = c(20, 18, 5), ref_cls = c("flag", "flag", "noflag"))
cm20 <- u44_case_means(res20, ref20); ed20 <- u44_err_decided(cm20); pr20 <- u44_summary(cm20)$primary; mc20 <- u44_mcse(res20, ref20)
cm20 <- cm20[order(LOG_ID)]; bs20 <- u44_rstat(rbind(c(1, 1, 1), c(2, 0, 1)), cm20$p_noflag * (cm20$ref_cls == "flag"), as.numeric(cm20$ref_cls == "flag"))
rec("20", "比例之比与蒙特卡洛标准误：3 个病例各 4 个抽样", "错误率 0.444444；主要指标 0.375；MCSE 0.190941；重抽样区间 0.378125–0.496875",
    sprintf("错误率 %.6f；主要指标 %.6f；MCSE %.6f；区间 %.6f–%.6f", ed20, pr20, mc20, bs20[["lo"]], bs20[["hi"]]),
    abs(ed20 - 1 / 2.25) < 1e-12 && abs(pr20 - 0.375) < 1e-12 && abs(mc20 - sqrt(7 / 48) / 2) < 1e-12 && abs(bs20[["lo"]] - 0.378125) < 1e-12 && abs(bs20[["hi"]] - 0.496875) < 1e-12)

# ---------- 21 末端点（U44b 补充第 2 条）：「保留的读数」只计 [监测期起点, 监测期末端) 内的读数 ----------
# 每分钟一个读数，时刻 0–60，监测期 [0, 60)：S0 在六个上限下沿用分钟数都是 0，读数数目 60；S1 每 3 分钟、起点 0：0, 3, …, 57 共 20 个，5 分钟上限下覆盖 60 分钟，沿用分钟数 40
P21 <- mk("E21", 0:60, rep(c(70, 60), length.out = 61)); rf21 <- u44_reference(P21, min_len = 0)
D21 <- list(REF = rf21$ref, P = P21, R1 = rf21$R1, SWS = data.table(LOG_ID = "E21", sws = 0))
a21 <- u44_comp_batch("S0", data.table(LOG_ID = "E21", draw = "0"), D21); b21 <- u44_comp_batch("S1", u44_gen_S1(rf21$ref)[draw == "k3_p0"], D21)
k21 <- u44_expand("S1", u44_gen_S1(rf21$ref)[draw == "k3_p0"], rf21$ref, P21, rf21$R1)$m / M; b5 <- b21$res[carry == 5]
rec("21", "末端点：每分钟一个读数（0–60）、监测期 [0, 60)；S0 与 S1（每 3 分钟、起点 0）的读数数目与沿用分钟数",
    "监测期 0–60；S0：读数 60、六个上限下沿用 0；S1：取点 0, 3, …, 57 共 20 个，5 分钟上限覆盖 60、沿用 40",
    sprintf("监测期 %g–%g；S0：读数 %d、沿用 %s；S1：取点 %g–%g 共 %d 个，覆盖 %g、沿用 %g", rf21$ref$ws / M, rf21$ref$we / M, a21$own$n_own, fmt(a21$res$carried), min(k21), max(k21), b21$own$n_own, b5$cov, b5$carried),
    rf21$ref$ws == 0 && rf21$ref$we == 60 * M && a21$own$n_own == 60L && all(a21$res$carried == 0) && identical(k21, seq(0, 57, by = 3)) && b21$own$n_own == 20L && b5$cov == 60 && b5$carried == 40)

# ---------- 22 沿用上限的单调性（U44b 补充第 3 条） ----------
# 保留 0、10、20 分钟三个读数（50、80、50），时间窗 [0, 30)：1 分钟 H 2、H + U 29（不可判定）；5 分钟 H 10、H + U 25（不可判定）；15 分钟 H 20、H + U 20（标记）
pts22 <- data.table(LOG_ID = "M22", draw = "1", m = c(0, 10, 20) * M, map = c(50, 80, 50)); w22 <- data.table(KEY = u44_key("M22", "1"), LOG_ID = "M22", draw = "1", ws = 0, we = 30 * M)
r22 <- u44_compute(pts22, w22, c(1, 5, 15)); v22 <- u44_monotone(r22)
bad22 <- copy(r22)[carry == 15, H := 8]; bad22b <- copy(r22)[carry == 1, `:=`(H = 16, U = 0, gt_bound = "flag", ge_bound = "flag")]   # 违反：H 减少；标记变回不可判定
e22 <- vapply(list(bad22, bad22b), function(b) inherits(tryCatch(u44_monotone_stop(b), error = function(e) e), "error"), TRUE)
rec("22", "单调性：手造病例在 1、5、15 分钟上限下 H 增加、H + U 减少，检查通过；两个违反的输入（H 减少；标记变回不可判定）都使检查报错",
    "H 2、10、20；H + U 29、25、20；分类 不可判定、不可判定、标记；违反 0 行；两个违反的输入都报错",
    sprintf("H %s；H + U %s；分类 %s；违反 %d 行；报错 %s", fmt(r22$H), fmt(r22$H + r22$U), paste(r22$gt_bound, collapse = "、"), nrow(v22), paste(e22, collapse = "、")),
    identical(r22$H, c(2, 10, 20)) && identical(r22$H + r22$U, c(29, 25, 20)) && identical(r22$gt_bound, c("indet", "indet", "flag")) && nrow(v22) == 0L && all(e22))

# ---------- 23 S4 的向量写法与已有的 u44_S4 逐字节相同 ----------
# 测例 11 的病例；测例 17 的 7 例；另 40 组随机序列（含 2 分钟的间隔，监测期 40–120 分钟），只取 Href > 15 的
set.seed(44023); P23 <- rbindlist(lapply(1:40, function(i) { L <- sample(40:120, 1); m <- 0:L; d <- which(runif(length(m)) < 0.1 & m > 0 & m < L); if (length(d)) { d <- d[c(TRUE, diff(d) > 1)]; m <- m[-d] }
  mk(sprintf("V%02d", i), m, round(pmin(pmax(62 + cumsum(rnorm(length(m), 0, 4)), 35), 110))) })); rf23 <- u44_reference(P23, min_len = 0); f23 <- rf23$ref[Href > 15]
h23 <- c(identical(u44_S4(P11, rf11$ref), u44_S4_v(P11, rf11$ref)), identical(u44_S4(P17, REF17[Href > 15]), u44_S4_v(P17, REF17[Href > 15])),
         u44_sha(u44_S4(P23, f23)) == u44_sha(u44_S4_v(P23, f23)))
rec("23", sprintf("S4 的向量写法 u44_S4_v 与 u44_S4 的结果相同：测例 11、测例 17 的参考标记病例、%d 组随机序列中的参考标记病例（其中翻转 %d 例）", nrow(f23), sum(!is.na(u44_S4_v(P23, f23)$Gmin))),
    "三组都相同（逐字节）", sprintf("测例 11：%s；测例 17：%s；随机序列：%s", h23[1], h23[2], h23[3]), all(h23))

# ---------- 报告 ----------
T <- rbindlist(REC); np <- sum(T$result == "PASS")
writeLines(c("# U44 合成测例（tests/test_U44.R）", "", "测例 1–16：U44a（方案草案第 6 稿 MD5 826d49ac…；U44a 指令 MD5 b888e47f…与 Claude 答复第 3.2 节）。测例 17–20：U44b 指令第 2.2 节（方案第 7 稿，tag `u44-plan-r1`）；测例 21–22：`U44b_补充_20261101.md` 第 2、3 条；测例 23：S4 的向量写法（开发集核对期间新增）。全部用手造数据，不读任何真实数据或 U42、U43 的输出。计时逻辑调用 tag `u42-d3fix-code-r1` 的冻结函数。", "",
  sprintf("**结论：%d / %d 项通过（%d 条测例）。**", np, nrow(T), uniqueN(sub("[a-z]$", "", T$id))), "", "| 测例 | 内容 | 期望 | 实得 | 结果 |", "|---|---|---|---|---|",
  sprintf("| %s | %s | %s | %s | %s |", T$id, T$what, T$expected, T$got, T$result)), OUTF, useBytes = TRUE)
cat(sprintf("U44 tests: %d / %d PASS\n", np, nrow(T)))
