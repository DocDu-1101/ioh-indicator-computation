# ============================================================
# U27 r2 报告（2026-10-22 18:00）：汇总 derived_local/u27r2_full/ 的模拟结果 → output_safe/U27_power_v2_r2.md
#   由 R/U27_report.R（tag u27-power-r1）复制；第 1–8 节的计算与格式不变，只改输入输出路径、标题与运行记录的写法（r2 没有计时运行；复现核对只重做 S01）
#   新增第 9 节「r1 与 r2 对比」：同一个汇总函数分别作用于 r1（derived_local/u27_full/）与 r2 的结果；r2 的汇总与第 4 节逐项断言一致
#   只读模拟结果（每次重复一行，不含病人行级数据）；人群 C 只读文件的 MD5；不读取任何真实结局
# ============================================================
source("config.R"); source("R/U27r2_lib.R")
pc <- function(x) ifelse(is.na(x), "—", sprintf("%.1f%%", 100 * x)); p3 <- function(x) ifelse(is.na(x), "—", sprintf("%.3f", x))
md <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", strrep(" --- |", ncol(d))),
  apply(as.matrix(d), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
ld <- function(dir) { fs <- list.files(dir, "^S[0-9]{2}_[0-9]{4}_[0-9]{4}[.]rds$", full.names = TRUE); lapply(fs, readRDS) }
ar <- commandArgs(TRUE); RDIR <- if (length(ar) >= 1) ar[1] else "u27r2_full"; OUTF <- if (length(ar) >= 2) ar[2] else file.path(OUT_DIR, "U27_power_v2_r2.md")   # 可选参数只供试跑排错
FL <- ld(file.path(LOCAL_DIR, RDIR)); stopifnot(length(FL) > 0)
R <- rbindlist(lapply(FL, `[[`, "R"), use.names = TRUE, fill = TRUE); setorder(R, scen, rep)
stopifnot(!anyDuplicated(R[, .(scen, rep)]))
done <- R[, .(n = .N, full = .N == 1000 && identical(sort(rep), 1:1000)), by = scen]
SC <- merge(SCEN, done, by.x = "id", by.y = "scen", all.x = TRUE)[order(s)]; SC[is.na(n), `:=`(n = 0L, full = FALSE)]
ids <- SC[n > 0]$id; lab <- setNames(SC$label, SC$id)
CF <- readRDS(file.path(LOCAL_DIR, "U27_r0_coefs.rds"))
pq <- file.path(LOCAL_DIR, "C0b3_confirm_exposure.parquet"); md5 <- unname(tools::md5sum(pq))
# ---------- 检验程序套用到每次重复 ----------
R[, k := .I]
PL <- rbindlist(lapply(seq_len(nrow(R)), function(i) { P <- apply_procs(row_H(R[i])); data.table(k = i, proc = rep(names(P), each = 4), hyp = rep(HY, length(P)), res = unlist(P, use.names = FALSE)) }))
PL[, scen := R$scen[k]]; PN <- names(PROCS)                                          # 程序名保持字符型；排序一律按 PN
# ---------- 第 1 项：单个检验的拒绝率 ----------
I1 <- rbindlist(lapply(HY, function(h) R[, .(hyp = h, rej = mean(get(paste0("st_", h)) == "ok" & get(paste0("p_", h)) < ALPHA & get(paste0("pos_", h)) %in% TRUE),
  rej_any = mean(get(paste0("st_", h)) == "ok" & get(paste0("p_", h)) < ALPHA), skip = mean(get(paste0("st_", h)) == "skip"), fail = mean(get(paste0("st_", h)) == "fail")), by = scen]))
isnull <- function(sid, h) h %in% strsplit(SCEN[id == sid]$null, ",")[[1]]
t1 <- rbindlist(lapply(ids, function(sid) { x <- I1[scen == sid]
  cell <- function(h) { v <- x[hyp == h]; s <- sprintf("%s（%s）", pc(v$rej), pc(v$rej_any)); if (isnull(sid, h)) paste0(s, " †") else s }
  data.table(情景 = sprintf("%s %s", sid, lab[sid]), CH1 = cell("CH1"), CH2 = cell("CH2"), CH3a = cell("CH3a"), CH3b = cell("CH3b"),
             `CH3a 跳过` = pc(x[hyp == "CH3a"]$skip), `CH3b 跳过` = pc(x[hyp == "CH3b"]$skip)) }))
# ---------- 第 2 项：各程序在各情景下 ----------
I2 <- PL[, .(conf = mean(res == "confirmed"), skip = mean(res == "skipped"), nt = mean(res == "not_tested")), by = .(scen, proc, hyp)]
E2 <- PL[, .(nconf = sum(res == "confirmed"), stop = any(res == "not_tested"), all4 = all(res == "confirmed")), by = .(scen, proc, k)][, .(E = mean(nconf), stop = mean(stop), all4 = mean(all4)), by = .(scen, proc)]
t2 <- function(sid) { x <- I2[scen == sid]; e <- E2[scen == sid]
  rbindlist(lapply(PN, function(p) { g <- function(h, v) x[proc == p & hyp == h][[v]]
    data.table(程序 = p, CH1 = pc(g("CH1", "conf")), CH2 = pc(g("CH2", "conf")), CH3a = pc(g("CH3a", "conf")), CH3b = pc(g("CH3b", "conf")),
               期望确认个数 = sprintf("%.2f", e[proc == p]$E), 停止 = pc(e[proc == p]$stop), `跳过（CH3a / CH3b）` = paste(pc(g("CH3a", "skip")), pc(g("CH3b", "skip")), sep = " / "),
               `未检验（CH2 / CH3a / CH3b）` = paste(pc(g("CH2", "nt")), pc(g("CH3a", "nt")), pc(g("CH3b", "nt")), sep = " / ")) })) }
# ---------- 第 3 项：错误确认概率 ----------
NS <- intersect(c("S09", "S10", "S11", "S12", "S13"), ids)
FC <- rbindlist(lapply(NS, function(sid) { nh <- strsplit(SCEN[id == sid]$null, ",")[[1]]
  PL[scen == sid, .(fc = any(res[hyp %in% nh] == "confirmed")), by = .(proc, k)][, .(scen = sid, fc = mean(fc), n = .N), by = proc] }))
MCSE0 <- sqrt(0.05 * 0.95 / 1000); THR <- 0.05 + 2 * MCSE0
FC[, `:=`(thr_est = 0.05 + 2 * sqrt(pmax(fc, 1e-12) * (1 - fc) / n))][, `:=`(ok = fc <= THR, ok_est = fc <= thr_est)]
t3 <- dcast(FC[, .(proc, scen, v = sprintf("%s%s", p3(fc), ifelse(ok, "", " ✗")))], proc ~ scen, value.var = "v")[order(match(proc, PN))]
setnames(t3, "proc", "程序")
# ---------- 第 4 项：选择 ----------
allnull <- length(NS) == 5 && all(SC[id %in% c(NS, "S01")]$full)
EL <- FC[, .(ok = all(ok), ok_est = all(ok_est), worst = max(fc)), by = proc]
Em <- E2[scen == "S01", .(proc, E)]; EL <- merge(EL, Em, by = "proc")[order(match(proc, PN))]
elig <- EL[ok == TRUE]
FIXED1 <- "CH1 → CH2 → CH3a → CH3b"; HOLM <- "CH1 守门 + Holm"
if (nrow(elig) && allnull) { best <- elig[which.max(E)]; cand <- elig[best$E - E < 0.02]
  chosen <- if (FIXED1 %in% cand$proc) FIXED1 else if (HOLM %in% cand$proc) HOLM else as.character(best$proc)
  tie_used <- nrow(cand) > 1
} else { best <- NULL; cand <- elig[0]; chosen <- NA_character_; tie_used <- FALSE }
same_est <- identical(EL$ok, EL$ok_est)
ch2pow <- I1[scen == "S01" & hyp == "CH2"]$rej
# ---------- 第 5 项：调整集 ----------
t5 <- rbindlist(lapply(ids, function(sid) { x <- R[scen == sid]; f <- function(h, s) pc(mean(x[[paste0("set_", h)]] == s))
  ex <- function(h) { b <- x[[paste0("x", tolower(sub("CH", "", h)), "_b")]]; p <- x[[paste0("x", tolower(sub("CH", "", h)), "_p")]]; ns <- sum(x[[paste0("st_", h)]] == "skip")
    if (!ns) return("—"); sprintf("%d 次；OR 中位数 %s；P<0.05 且 OR>1 %s", ns, if (all(is.na(b))) "—" else sprintf("%.3f", exp(median(b, na.rm = TRUE))), pc(mean(p < ALPHA & b > 0, na.rm = TRUE))) }
  data.table(情景 = sprintf("%s %s", sid, lab[sid]), `O2 完整／核心／跳过` = paste(f("CH3a", "full"), f("CH3a", "core"), f("CH3a", "skip"), sep = " / "),
             `O3 完整／核心／跳过` = paste(f("CH3b", "full"), f("CH3b", "core"), f("CH3b", "skip"), sep = " / "),
             `O2 跳过时的探索性 Firth（核心集）` = ex("CH3a"), `O3 跳过时的探索性 Firth（核心集）` = ex("CH3b")) }))
# ---------- 第 6 项：三档相关 ----------
RS <- intersect(c("S07", "S01", "S08"), ids)
t6 <- rbindlist(lapply(PN, function(p) { v <- function(sid, w) { e <- E2[scen == sid & proc == p]; if (!nrow(e)) "—" else if (w == "E") sprintf("%.2f", e$E) else pc(e$all4) }
  data.table(程序 = p, `期望确认个数（ρ = 0 / 0.2 / 0.4）` = paste(v("S07", "E"), v("S01", "E"), v("S08", "E"), sep = " / "),
             `四个都确认（ρ = 0 / 0.2 / 0.4）` = paste(v("S07", "A"), v("S01", "A"), v("S08", "A"), sep = " / ")) }))
t6b <- rbindlist(lapply(RS, function(sid) { x <- R[scen == sid]; data.table(情景 = sprintf("%s（ρ = %.1f）", sid, SCEN[id == sid]$rho),
  `平均 phi（O1–O2 / O1–O3 / O2–O3）` = sprintf("%.3f / %.3f / %.3f", mean(x$phi12, na.rm = TRUE), mean(x$phi13, na.rm = TRUE), mean(x$phi23, na.rm = TRUE)),
  `CH1 / CH2 / CH3a / CH3b 单独拒绝率` = paste(pc(I1[scen == sid]$rej[match(HY, I1[scen == sid]$hyp)]), collapse = " / ")) }))
# ---------- 第 7 项：生成、事件数、不收敛与失败、运行时间、双次运行 ----------
t7a <- rbindlist(lapply(ids, function(sid) { x <- R[scen == sid]; ch <- FL[[which(vapply(FL, function(z) z$R$scen[1] == sid, TRUE))[1]]]
  data.table(情景 = sid, `O1 组截距范围` = sprintf("%.2f 至 %.2f", min(ch$a1), max(ch$a1)), `O2 / O3 截距` = sprintf("%.2f / %.2f", ch$a2, ch$a3),
             `期望比例 O1 / O2 / O3` = sprintf("%.3f / %.4f / %.4f", ch$mp[1], ch$mp[2], ch$mp[3]),
             `模拟事件数均值（SD）O1 / O2 / O3` = sprintf("%.1f (%.1f) / %.1f (%.1f) / %.1f (%.1f)", mean(x$e1), sd(x$e1), mean(x$e2), sd(x$e2), mean(x$e3), sd(x$e3))) }))
cnt <- function(x, v) sum(x == v)
t7b <- rbindlist(lapply(ids, function(sid) { x <- R[scen == sid]
  data.table(情景 = sid, 重复 = nrow(x),
    `CH1 logistic 失败（v1.1 / 只因稳定性 / 运行错误）` = sprintf("%d / %d / %d", cnt(x$why1, "v11"), cnt(x$why1, "stab"), cnt(x$why1, "error")),
    `CH2 a 或 b logistic 失败（v1.1 / 只因稳定性 / 运行错误）` = sprintf("%d / %d / %d", sum(x$why2a == "v11" | x$why2b == "v11"), sum((x$why2a == "stab" | x$why2b == "stab") & !(x$why2a == "v11" | x$why2b == "v11")), sum(x$why2a == "error" | x$why2b == "error")),
    `CH3a logistic 失败（v1.1 / 只因稳定性 / 运行错误）` = sprintf("%d / %d / %d", cnt(x$why3a, "v11"), cnt(x$why3a, "stab"), cnt(x$why3a, "error")),
    `改用 Firth（CH1 / CH2 / CH3a）` = sprintf("%d / %d / %d", cnt(x$m_CH1, "Firth"), cnt(x$m_CH2, "Firth penalized LR"), cnt(x$m_CH3a, "Firth")),
    `记为失败＝已检验未确认（CH1 / CH2 / CH3a / CH3b）` = sprintf("%d / %d / %d / %d", cnt(x$st_CH1, "fail"), cnt(x$st_CH2, "fail"), cnt(x$st_CH3a, "fail"), cnt(x$st_CH3b, "fail")),
    `有警告但未失败的 Firth 拟合` = sum(x$n_fwarn)) }))
sec <- sum(vapply(FL, `[[`, 0, "sec")); rtry <- sum(vapply(FL, `[[`, 0L, "retries"))
TL <- ld(file.path(LOCAL_DIR, "u27r2_time")); TR <- if (length(TL)) rbindlist(lapply(TL, `[[`, "R"), use.names = TRUE, fill = TRUE) else data.table()
tsec <- if (length(TL)) sum(vapply(TL, `[[`, 0, "sec")) else NA_real_
cols <- setdiff(intersect(names(TR), names(R)), c("retries", "k"))                   # 比较全部结果列（不含运行错误重做的累计计数）
dbl <- if (nrow(TR)) rbindlist(lapply(unique(TR$scen), function(sid) { a <- TR[scen == sid, ..cols]; b <- R[scen == sid & rep %in% a$rep, ..cols]; setorder(a, rep); setorder(b, rep)
  data.table(scen = sid, n = nrow(a), same = nrow(b) == nrow(a) && isTRUE(all.equal(a, b, check.attributes = FALSE, tolerance = 0))) })) else data.table()
# 正式运行完整重做一遍（full2，同样的种子）：逐情景、逐列完全相同才算一致
F2 <- ld(file.path(LOCAL_DIR, "u27r2_full2")); R2 <- if (length(F2)) rbindlist(lapply(F2, `[[`, "R"), use.names = TRUE, fill = TRUE) else data.table()
cols2 <- setdiff(intersect(names(R2), names(R)), c("retries", "k")); sec2 <- if (length(F2)) sum(vapply(F2, `[[`, 0, "sec")) else NA_real_
dbl2 <- if (nrow(R2)) rbindlist(lapply(unique(R2$scen), function(sid) { a <- R[scen == sid, ..cols2]; b <- R2[scen == sid, ..cols2]; setorder(a, rep); setorder(b, rep)
  data.table(scen = sid, n = nrow(b), same = nrow(a) == nrow(b) && isTRUE(all.equal(a, b, check.attributes = FALSE, tolerance = 0))) })) else data.table()
endline <- function(m) { f <- file.path(LOCAL_DIR, paste0("u27r2_", m), "run_log.txt"); l <- if (file.exists(f)) readLines(f, encoding = "UTF-8") else character()
  w <- grep(paste0("^.{9}结束 ", m, "："), l, value = TRUE); if (length(w)) trimws(sub("^.{9}", "", w[length(w)])) else character() }
wall <- endline("full"); wall2 <- endline("full2")
stab <- grep("^\\*\\*Stability check \\(added in v2\\.0", readLines("protocol/U4_supplementary_protocol_v2.0.md", encoding = "UTF-8"), value = TRUE); stopifnot(length(stab) == 1)
# ---------- 第 9 节：r1 与 r2 对比（同一个汇总函数；选择规则与第 4 节相同）----------
summ <- function(dir) {
  FLx <- ld(file.path(LOCAL_DIR, dir)); stopifnot(length(FLx) > 0)
  Rx <- rbindlist(lapply(FLx, `[[`, "R"), use.names = TRUE, fill = TRUE); setorder(Rx, scen, rep)
  stopifnot(!anyDuplicated(Rx[, .(scen, rep)]), uniqueN(Rx$scen) == 13, all(Rx[, .N, by = scen]$N == 1000))
  Rx[, k := .I]
  PLx <- rbindlist(lapply(seq_len(nrow(Rx)), function(i) { P <- apply_procs(row_H(Rx[i])); data.table(k = i, proc = rep(names(P), each = 4), hyp = rep(HY, length(P)), res = unlist(P, use.names = FALSE)) }))
  PLx[, scen := Rx$scen[k]]
  rej <- vapply(HY, function(h) Rx[scen == "S01", mean(get(paste0("st_", h)) == "ok" & get(paste0("p_", h)) < ALPHA & get(paste0("pos_", h)) %in% TRUE)], 0)
  E <- PLx[scen == "S01", .(n = sum(res == "confirmed")), by = .(proc, k)][, .(E = mean(n)), by = proc]
  hc <- PLx[scen == "S01" & proc == HOLM, .(conf = mean(res == "confirmed")), by = hyp]
  fc <- rbindlist(lapply(c("S09", "S10", "S11", "S12", "S13"), function(sid) { nh <- strsplit(SCEN[id == sid]$null, ",")[[1]]
    PLx[scen == sid, .(fc = any(res[hyp %in% nh] == "confirmed")), by = .(proc, k)][, .(scen = sid, fc = mean(fc)), by = proc] }))
  el <- merge(fc[, .(ok = all(fc <= THR)), by = proc], E, by = "proc"); eg <- el[ok == TRUE]
  bst <- eg[which.max(E)]; cd <- eg[bst$E - E < 0.02]
  ch <- if (!nrow(eg)) NA_character_ else if (FIXED1 %in% cd$proc) FIXED1 else if (HOLM %in% cd$proc) HOLM else as.character(bst$proc)
  list(R = Rx, rej = rej, E = E, hc = hc, fc = fc, elig = as.character(eg$proc), chosen = ch, tie = nrow(cd) > 1, cand = cd,
       sk = Rx[, .(skip3 = mean(st_CH3b == "skip"), skip2 = mean(st_CH3a == "skip")), by = scen]) }
S1 <- summ("u27_full"); S2 <- summ(RDIR)
stopifnot(identical(S2$chosen, chosen), setequal(S2$elig, as.character(elig$proc)),                       # r2 的汇总与第 4 节一致
          isTRUE(all.equal(S2$E[match(EL$proc, proc)]$E, EL$E, tolerance = 0)))
# 结构核对：核心集只影响 CH3a、CH3b，事件数与 CH1、CH2 应逐列相同
same_cols <- c("scen", "rep", "seed", "e1", "e2", "e3", "phi12", "phi13", "phi23", "why1", "why2a", "why2b", paste0(c("st_", "p_", "pos_", "m_", "set_"), rep(c("CH1", "CH2"), each = 5)))
same12 <- isTRUE(all.equal(S1$R[, ..same_cols], S2$R[, ..same_cols], check.attributes = FALSE, tolerance = 0))
dif3 <- function(h) sum(!mapply(identical, S1$R[[paste0("p_", h)]], S2$R[[paste0("p_", h)]]))
core_n <- function(S, h) sum(S$R[[paste0("set_", h)]] == "core")
cmp <- function(a, b, f = pc) ifelse(f(a) == f(b), f(a), paste0(f(a), " → ", f(b)))
t9a <- data.table(检验 = HY, r1 = pc(S1$rej), r2 = pc(S2$rej))
t9b <- data.table(程序 = PN, r1 = sprintf("%.3f", S1$E[match(PN, proc)]$E), r2 = sprintf("%.3f", S2$E[match(PN, proc)]$E))
t9c <- data.table(假设 = HY, r1 = pc(S1$hc[match(HY, hyp)]$conf), r2 = pc(S2$hc[match(HY, hyp)]$conf))
t9d <- rbindlist(lapply(PN, function(p) { a <- S1$fc[proc == p]; b <- S2$fc[proc == p]
  as.data.table(c(list(程序 = p), setNames(lapply(c("S09", "S10", "S11", "S12", "S13"), function(sid) cmp(a[scen == sid]$fc, b[scen == sid]$fc, p3)), c("S09", "S10", "S11", "S12", "S13")))) }))
t9e <- data.table(情景 = sprintf("%s %s", SC$id, SC$label), `O3 跳过（r1）` = pc(S1$sk[match(SC$id, scen)]$skip3), `O3 跳过（r2）` = pc(S2$sk[match(SC$id, scen)]$skip3))
# ---------- 写报告 ----------
ORc <- function(v) sprintf("%.3f", exp(v))
coef_t <- data.table(协变量 = c("年龄（每岁）", "女性", "ASA 3（对 1–2）", "ASA 4–5（对 1–2）", "腔镜／机器人", "log 手术时长", "高血压", "糖尿病", "慢性肾病", "贫血"),
                     `O1 OR` = ORc(CF$O1), `O2 OR` = ORc(CF$O2), `O3 OR` = ORc(CF$O3))
inc <- SC[full == FALSE]
L <- c("# U27 r2：确认方案 C1 的把握度模拟 v2，按登记方案的术式分组重跑（只用模拟结局）", "",
  sprintf("生成时间：%s。作者指令 2026-10-22 18:00（U27 r2）。计划 `protocol/U27r2_power_plan.md`（与代码在运行之前提交，tag u27-power-r2-plan）。与 r1（tag u27-power-r1，`output_safe/U27_power_v2.md`）相比唯一的改动：核心集的术式分组改为登记方案 §4 的四大类映射（胃肠 577、泌尿 477、子宫切除 413、廓清/减瘤/HIPEC 223；r1 为胃肠 577、泌尿 477、妇科 593、其他 43）。情景、重复次数、种子、结局生成、R0 系数、七个检验程序与选择规则、报告格式都与 r1 相同（r1 的计划与实施说明：`protocol/U27_power_plan.md`、`protocol/U27_implementation_notes.md`）。", format(Sys.time(), "%Y-%m-%d %H:%M")),
  "人群 C 只用暴露与协变量；没有读取、计算或连接人群 C 的任何真实结局。所有结局都是模拟的。本报告中的次数都是模拟重复的次数，不是病人数（<11 的规则针对病人计数）。", "",
  "## 0. 结论摘要", "",
  if (is.na(chosen)) "- **没有得出选择结果**（见第 4 节）。" else sprintf("- 按事先固定的选择规则，选中的检验程序：**%s**%s。", chosen, if (tie_used) "（用到平局规则）" else "（没有用到平局规则）"),
  sprintf("- 主要情景下各假设单独的拒绝率（P < 0.05 且方向为正）：CH1 %s，CH2 %s，CH3a %s，CH3b %s。", pc(I1[scen == "S01" & hyp == "CH1"]$rej), pc(ch2pow), pc(I1[scen == "S01" & hyp == "CH3a"]$rej), pc(I1[scen == "S01" & hyp == "CH3b"]$rej)),
  sprintf("- 原规则所需的数（只作记录）：主要情景下 CH2 的单独把握度 %s，%s 80%%。", pc(ch2pow), if (ch2pow >= 0.8) "≥" else "<"),
  if (nrow(inc)) sprintf("- **没有跑完的情景**：%s。", paste(sprintf("%s（%d / 1,000）", inc$id, inc$n), collapse = "、")) else "- 13 个情景都跑完了 1,000 次重复。", "",
  sprintf("- r1 → r2：选中的程序 %s → %s；主要情景 CH1 守门 + Holm 的期望确认个数 %.3f → %.3f（第 9 节）。", S1$chosen, S2$chosen, S1$E[proc == HOLM]$E, S2$E[proc == HOLM]$E),
  "## 1. 每个情景、每个检验单独的拒绝率（报告第 1 项）", "",
  "每格：P < 0.05 且方向为正的比例（括号内：P < 0.05，不论方向）。† = 该情景中这个假设真实为原假设，这一格是 I 类错误，不是把握度（阶跃情景 S09、S10 中的 CH2 即属此类）。跳过与失败都算未拒绝。蒙特卡洛标准误 ≤ 1.6 个百分点（比例为 50% 时最大）；比例为 5% 时为 0.7 个百分点。", "",
  md(t1), "",
  "## 2. 各检验程序在各情景下（报告第 2 项）", "",
  "每格为 1,000 次重复中的比例。「停止」= 序列在某个未确认的假设处结束、且因此至少有一个假设未检验（CH1 守门 + Holm：CH1 未确认）。「跳过」只发生在 CH3a、CH3b（事件数 < 45）。", "")
for (sid in ids) L <- c(L, sprintf("### %s %s", sid, lab[sid]), "", md(t2(sid)), "")
L <- c(L, "## 3. 原假设与部分原假设情景下的错误确认概率（报告第 3 项）", "",
  sprintf("每格：至少错误确认一个真实为原假设的假设的概率。真实为原假设的假设：S09、S10 = CH2；S11 = 全部四个；S12 = CH3a、CH3b；S13 = CH3b。界值 = 0.05 + 2 × 蒙特卡洛标准误 = 0.05 + 2 × √(0.05 × 0.95 / 1,000) = %.4f；✗ = 超过界值。", THR), "",
  md(t3), "",
  "## 4. 选择规则的结果（报告第 4 项）", "",
  md(EL[, .(程序 = proc, `五个情景都合格` = ifelse(ok, "是", "否"), `最大错误确认概率` = p3(worst), `主要情景期望确认个数` = sprintf("%.3f", E))]), "")
if (!allnull) L <- c(L, "- **原假设、阶跃或主要情景没有跑完，不能应用选择规则。**", "")
if (!is.na(chosen)) L <- c(L,
  sprintf("- 合格的程序：%s。", paste(as.character(elig$proc), collapse = "；")),
  sprintf("- 第一名（合格程序中主要情景期望确认个数最大）：%s（%.3f）。", best$proc, best$E),
  sprintf("- 与第一名之差 < 0.02 的候选：%s。%s", paste(sprintf("%s（%.3f）", cand$proc, cand$E), collapse = "；"),
          if (tie_used) "候选多于一个，用到平局规则（优先 CH1 → CH2 → CH3a → CH3b，其次 CH1 守门 + Holm，其次其余）。" else "只有第一名一个，没有用到平局规则。"),
  sprintf("- **选中：%s。**", chosen),
  sprintf("- 按各自估计比例计算蒙特卡洛标准误时，合格与否的判断%s。", if (same_est) "与按名义水平计算的相同" else "**与按名义水平计算的不同**（见实施说明第 5 节；选择以名义水平为准）"),
  sprintf("- 原规则所需的数（只作记录）：主要情景下 CH2 的单独把握度 %s（%s 80%%）。", pc(ch2pow), if (ch2pow >= 0.8) "≥" else "<"), "",
  "### 写入确认方案 C1 的文字（草稿，由 Claude 按指令起草）", "",
  "确认方案 C1 的文件不在本机的两个仓库中，无法直接修改；下面这段可以原样放入方案的多重性一节：", "",
  paste0("> **Multiplicity.** The four confirmatory hypotheses will be tested with the procedure ", if (chosen == HOLM) "\"CH1 as gatekeeper, then Holm\"" else sprintf("\"fixed sequence %s\"", gsub("→", "->", chosen)),
         ". This procedure was chosen in a simulation study (U27, tag u27-power-r2) that used the confirmation cohort's exposure and covariates with simulated outcomes only, under a selection rule fixed before any simulation result was seen: among the six fixed sequences with CH1 first and CH1-gatekeeper-plus-Holm, procedures were eligible if, in each of three null or partial-null scenarios and two step-only scenarios, the probability of falsely confirming at least one true-null hypothesis was at most 0.05 + 2 Monte Carlo standard errors; the eligible procedure with the largest expected number of confirmed hypotheses under the main scenario was chosen",
         if (tie_used) " (procedures within 0.02 of the best were treated as tied and resolved in the pre-specified order)" else "", ". ",
         if (chosen == HOLM) "CH1 is tested first at alpha = 0.05; if CH1 is not confirmed, CH2, CH3a and CH3b are not tested. If CH1 is confirmed, the hypotheses among CH2, CH3a and CH3b that are not skipped are tested with Holm's procedure at a total alpha of 0.05; a hypothesis whose model fails enters with P = 1. A hypothesis is confirmed only if it is rejected and its effect is in the pre-specified direction (OR > 1; for CH2, a positive coefficient for the linear minutes term)."
         else "Each hypothesis is tested at alpha = 0.05 in this order. A skipped hypothesis (fewer than 45 events) is recorded as skipped and the sequence continues; a hypothesis that is not confirmed (P >= 0.05, effect not in the pre-specified direction, or model failure) stops the sequence, and all later hypotheses are recorded as not tested. A hypothesis is confirmed only if P < 0.05 and its effect is in the pre-specified direction (OR > 1; for CH2, a positive coefficient for the linear minutes term)."), "")
L <- c(L, "## 5. O2、O3 调整集的使用与跳过（报告第 5 项）", "",
  "按模拟事件数选调整集：≥200 完整集（20 df），45–199 核心集（9 df），<45 跳过。跳过时另用 Firth + 核心集做探索性估计，不进入任何检验程序。", "",
  md(t5), "",
  "## 6. 三档相关下的变化（报告第 6 项）", "",
  "相关只改变三个结局在同一病人身上同时发生的程度，不改变各自的边际概率，所以单个检验的拒绝率基本不变；变化体现在多个假设同时被确认的概率上。",
  "平均 phi 是模拟出的 0／1 结局之间的实际相关：ρ = 0 时也不为 0，因为三个结局共用协变量（年龄、ASA、手术时长等）与暴露；ρ 增加的部分来自共同潜变量。", "",
  md(t6b), "", md(t6), "",
  "## 7. 生成方法、种子、运行时间、不收敛与失败（报告第 7 项）", "",
  "### 7.1 数据与系数", "",
  sprintf("- 人群 C：`derived_local/C0b3_confirm_exposure.parquet`（tag c0b-exposure-r3 的输出），MD5 `%s`；只读 14 列暴露与协变量；n = 1,690（载入时核对与 `output_safe/C0b_exposure_r3.md` 第 7 节的暴露分布相同）。", md5),
  "- 核心集的术式分组（r2 唯一的改动）：登记方案 §4 Covariates 的四大类映射（结直肠、上消化道、肝胆胰 → 胃肠 577；膀胱切除、肾或肾输尿管切除、前列腺切除 → 泌尿 477；子宫切除 413；廓清/减瘤/HIPEC 223），由八组 g8 生成，载入时断言台数（`R/U27r2_lib.R`；与冻结的 `R/U28_lib_c1.R` 的映射相同，`tests/test_U27r2.R` 核对）。r1 用的是数据中原有的 big 列（胃肠 577、泌尿 477、妇科 593、其他 43）。完整集（八组）、O1 的组截距（八组）、O2 与 O3 的生成都不用这个分组。",
  sprintf("- R0 系数：已有结果文件只保存了暴露系数，因此在 R0 中按原模型重新拟合（`R/U27_coefs.R`；post hoc；R0 结局早已分析过）。三个暴露 OR 重现已报告值：O1 主分析完整模型 %s；O2 = U24 H3（R0 归类）完整模型 %s；O3 = U24b H2c Firth %s。", CF$check[1], CF$check[2], CF$check[3]),
  "- 模拟用的共有协变量效应（OR）：", "", md(coef_t), "",
  "### 7.2 生成方法", "",
  "- O1：logit p = 术式组截距 + 共有协变量 × R0 主分析完整模型的系数 + log(OR) × 分钟/10 + log(阶跃 OR) × I(分钟 ≥ 15)；任何恶性肿瘤、非择期效应 = 0。8 个术式组的截距在每个情景中数值求解，使组内期望事件比例 = 25%。",
  "- O2、O3：logit p = 共同截距 + 共有协变量 × R0 系数（O2：U24 H3 R0 归类完整模型；O3：U24b H2c Firth）+ log(OR) × 分钟/10；术式组与 R0 没有的协变量（任何恶性肿瘤、非择期）效应 = 0。共同截距在每个情景中数值求解，使人群 C 上的期望边际比例 = 目标事件率。",
  "- **简化：不模拟死亡，全部当作存活者**（R0 的 O2 只在存活者中定义；这里 O2、O3 的事件数按全部 1,690 人计）。",
  "- 相关（高斯 copula）：每名病人一个共同潜变量 U ~ N(0,1)，Z_j = √ρ·U + √(1−ρ)·E_j（E_j 独立 N(0,1)），三个潜在正态变量两两相关 = ρ；Y_j = 1{Φ(Z_j) < p_ij}，所以每个结局的边际概率正好是 p_ij。0／1 结局之间的实际 phi 相关小于 ρ（见第 6 节）。",
  "- 种子：情景 s（S01 = 1 … S13 = 13）第 r 次重复用 `set.seed(27000000 + 10000 × s + r)`，R 默认的 Mersenne-Twister／Inversion／Rejection。", "",
  md(t7a), "",
  "### 7.3 v2.0 稳定性检查的定义（原文引用，`protocol/U4_supplementary_protocol_v2.0.md`）", "", paste0("> ", stab), "",
  "本模拟中对 O1（CH1、CH2 的模型 a 与 b）和 O2（CH3a）的 logistic 拟合逐一做这项检查（再拟合的 epsilon = 1e-14、maxit = 200，阈值 1e-6，与 `U15_stability.R` 相同）；没有通过的改用 Firth。", "",
  "### 7.4 不收敛与失败的次数（每个情景 1,000 次重复中的次数）", "",
  "失败的重复都保留：logistic 失败 → 同一调整集的 Firth；Firth 失败（logistf 自身的收敛标准未达到、P 值所用的约束模型迭代达到上限、或出错）→ 已检验、未确认。", "",
  md(t7b), "",
  sprintf("- 本机 R 的随机运行错误（与数据无关）导致的单个拟合重做：共 %d 次（每次最多重做 3 次）。", rtry), "",
  "### 7.5 运行时间与双次运行一致性", "",
  if (is.na(tsec)) "- r2 没有计时运行（r1 的计时见 `output_safe/U27_power_v2.md` 第 7.5 节；没有并行）。" else sprintf("- 计时运行（每个情景重复 1–20）：模拟计算 %.1f 秒，按此估计正式运行约 %.0f 分钟（不含进程启动），远少于 8 小时，因此没有并行。", tsec, tsec / 20 * 1000 / 60),
  sprintf("- 正式运行（每段 100 次重复、每段一个进程）：模拟计算合计 %.1f 分钟。%s%s实际用时远长于计算时间，来自 130 个进程的启动与本机随机错误后的重试（载入 logistf 时的解压错误等；重试后全部完成）。", sec / 60,
          if (length(wall)) paste0("驱动日志：", wall, "。") else "", if (length(wall2)) paste0("重做一遍（full2）：", wall2, "。") else ""),
  if (nrow(dbl)) sprintf("- 双次运行一致性（一）：计时运行的重复 1–20 与正式运行的重复 1–20 用相同种子，逐列比较（不含运行错误重做的累计计数）%d 个情景中 %d 个完全相同。", nrow(dbl), sum(dbl$same)) else "- 双次运行一致性（一）：没有计时运行结果可比。",
  if (nrow(dbl2)) sprintf("- 复现核对：用同样的种子把主要情景 S01 的 1,000 次重复完整重做一遍（full2，模拟计算 %.1f 分钟），与正式运行逐列比较（不含运行错误重做的累计计数），%s 次重复：%s。",
                          sec2 / 60, format(nrow(R2), big.mark = ","), if (nrow(dbl2) == 1 && dbl2$scen == "S01" && dbl2$n == 1000 && dbl2$same) "**完全相同**" else "**不相同**") else "- 复现核对：没有重做结果。", "",
  "## 8. 理解与写法", "",
  "指令没有逐字规定的地方，按 `protocol/U27_implementation_notes.md` 处理（在正式模拟之前提交）。要点：CH2 在 Firth 下的惩罚似然比检验用 logistf 的嵌套模型检验（同一罚项）；Firth 失败的判定；「O1 改用了 Firth」包括 CH2 的模型 a、b 的 logistic 失败；Holm 用严格小于、方向为负的拒绝不算确认；蒙特卡洛标准误按名义水平 0.05 计算；确认方案 C1 文件不在本机，选择结果写成可放入方案的文字。")
L <- c(L, "", "## 9. r1 与 r2 对比", "",
  "r1 = tag u27-power-r1（核心集分组：胃肠、泌尿、妇科、其他）；r2 = 本次（登记方案的四大类）。两者用同一组种子与同样的结局生成，汇总用同一个函数、同一个选择规则。",
  sprintf("结构核对：核心集只进入 CH3a、CH3b（事件 45–199 时）与跳过时的探索性 Firth，所以两次运行中事件数、结局间相关、CH1 与 CH2 的全部结果列在 13,000 次重复中应逐列相同：**%s**。CH3a 的 P 值不同的重复 %s 次（r2 用核心集 %s 次），CH3b 的 P 值不同的重复 %s 次（r2 用核心集 %s 次）。",
          if (same12) "相同" else "不相同", format(dif3("CH3a"), big.mark = ","), format(core_n(S2, "CH3a"), big.mark = ","), format(dif3("CH3b"), big.mark = ","), format(core_n(S2, "CH3b"), big.mark = ",")), "",
  "### 9.1 主要情景下四个检验的单独拒绝率（P < 0.05 且方向为正）", "", md(t9a), "",
  "### 9.2 主要情景下七个程序各自的期望确认个数", "", md(t9b), "",
  "### 9.3 主要情景下 CH1 守门 + Holm 中各假设的确认概率", "", md(t9c), "",
  sprintf("### 9.4 五个原假设、部分原假设与阶跃情景中各程序的错误确认概率（r1 → r2；相同时只写一个数；界值 %.4f）", THR), "", md(t9d), "",
  "### 9.5 合格的程序与选中的程序", "",
  sprintf("- r1：合格 %s；选中 **%s**%s。", paste(S1$elig, collapse = "；"), S1$chosen, if (S1$tie) sprintf("（平局候选：%s）", paste(S1$cand$proc, collapse = "；")) else "（没有用到平局规则）"),
  sprintf("- r2：合格 %s；选中 **%s**%s。", paste(S2$elig, collapse = "；"), S2$chosen, if (S2$tie) sprintf("（平局候选：%s）", paste(S2$cand$proc, collapse = "；")) else "（没有用到平局规则）"),
  sprintf("- 选中的程序%s。", if (identical(S1$chosen, S2$chosen)) "与 r1 相同" else "**与 r1 不同**"), "",
  "### 9.6 O3 被跳过的比例（事件数 < 45）", "",
  "O3 的生成不用术式分组，同样的种子下模拟事件数与 r1 相同，所以跳过比例必然相同（上面的结构核对已逐列确认）。", "", md(t9e), "")
writeLines(L, OUTF, useBytes = TRUE)
message("完成：", OUTF)
