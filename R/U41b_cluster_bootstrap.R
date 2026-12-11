# ============================================================
# U41 B：U35 全库结果的区间改为按患者整群自助法再估计（计划 protocol/U41_plan.md 第 B 节，运行前提交 34ebd35；事后方法核查，不用结局数据）
#   输入：derived_local/U35/run1（tag u35-r1）每台手术在六种实现方式下的三态分类与患者编号；不重算暴露。患者编号只在内存中用于分组，不写进任何输出
#   分析人群与点估计：与 R/U35_finalize.R 第 19–55 行相同（读入、按同样顺序排除、wil / newc_paired / newc_indep）；
#     重建的表 B、表 C 各行必须与精确数版 manuscript/_supp_parts/U35_results_exact.md 逐字相同，否则停止
#   自助法：2,000 次，set.seed(20261028) 只设一次；每轮先 MOVER 后 VitalDB，各按患者有放回抽样（sample.int），六种实现方式用同一组抽中次数；
#     比例 = Σ 权重 × 指示 / Σ 权重（按手术计）；差在同一轮内计算；两库之差由同一轮编号相减；区间取 2.5% 与 97.5% 分位数（type 7）
#   用法：Rscript R/U41b_cluster_bootstrap.R <输出文件夹> → U41b_U35_cluster_bootstrap.md（只有汇总；计数 1–10 显示为 <11）
# ============================================================
OUT <- commandArgs(TRUE)[1]; stopifnot(!is.na(OUT)); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages(library(data.table))
stopifnot(unname(tools::md5sum("R/U35_finalize.R")) == "4bdcc20b3bbeaead2afa5906c5eaf909")   # 与 tag u35-r1 相同
B <- 2000L; SEED <- 20261028L

# ---------- 分析人群（R/U35_finalize.R 第 19–37 行） ----------
R1 <- file.path("derived_local", "U35", "run1")
DBS <- c(MOVER = "MOVER", VDB = "VitalDB"); MET <- paste0("m", 1:6)
MLAB <- c(m1 = "1. Specification combination (registered approximation)", m2 = "2. Engine combination",
          m3 = "3. Specification combination; sources carried forward separately, then the higher value", m4 = "4. Specification combination; 2020 public artefact rules (U33 G2)",
          m5 = "5. Specification combination; five-minute medians for arterial series (start 0)", m6 = "6. Specification combination; carry-forward limit 15 minutes")
rd <- function(...) fread(file.path(R1, ...), encoding = "UTF-8", colClasses = list(character = "LOG_ID"))
DAT <- lapply(setNames(names(DBS), names(DBS)), function(db) {
  pop <- rd(sprintf("%s_pop.csv", db)); cs <- rbindlist(lapply(sort(list.files(file.path(R1, db), "^c_.*[.]csv$")), function(f) rd(db, f)))
  stopifnot(setequal(pop$LOG_ID, cs$LOG_ID), nrow(pop) == nrow(cs)); list(x = merge(pop, cs, by = "LOG_ID")) })
EXC <- list(c("x_anes", ""), c("x_asa", ""), c("x_base", ""), c("x_labor", ""), c("x_proc", ""), c("x_card", ""), c("x_tx", ""), c("nospec", ""), c("nospec2", ""))
FLOW <- lapply(DAT, function(D) { x <- copy(D$x); x[, `:=`(nospec = !spec_def, nospec2 = spec_def & !spec_def2)]; keep <- rep(TRUE, nrow(x))
  for (e in EXC) keep <- keep & !x[[e[1]]]
  list(keep = keep, x = x) })
AN <- lapply(FLOW, function(F) F$x[F$keep])
for (db in names(AN)) { a <- AN[[db]]; for (m in MET) stopifnot(!anyNA(a[[paste0(m, "_H")]]), !anyNA(a[[paste0(m, "_U")]]), all(a[[paste0(m, "_gt_bound")]] %in% c("flag", "indet", "noflag"))) }

# ---------- 点估计与原区间（R/U35_finalize.R 第 40–55 行的公式，原样） ----------
Z <- qnorm(0.975)
wil <- function(x, n) { p <- x / n; c0 <- (p + Z^2 / (2 * n)) / (1 + Z^2 / n); h <- Z * sqrt(p * (1 - p) / n + Z^2 / (4 * n^2)) / (1 + Z^2 / n); c(p, c0 - h, c0 + h) }
newc_paired <- function(A, B) { n <- length(A); n11 <- sum(A & B); n10 <- sum(A & !B); n01 <- sum(!A & B); n00 <- sum(!A & !B)
  wa <- wil(n11 + n10, n); wb <- wil(n11 + n01, n); den <- sqrt(as.numeric(n11 + n10) * (n01 + n00) * (n11 + n01) * (n10 + n00)); phi <- if (den == 0) 0 else (as.numeric(n11) * n00 - as.numeric(n10) * n01) / den
  th <- wa[1] - wb[1]; dl <- sqrt(max(0, (wa[1] - wa[2])^2 - 2 * phi * (wa[1] - wa[2]) * (wb[3] - wb[1]) + (wb[3] - wb[1])^2))
  eu <- sqrt(max(0, (wa[3] - wa[1])^2 - 2 * phi * (wa[3] - wa[1]) * (wb[1] - wb[2]) + (wb[1] - wb[2])^2)); c(th, th - dl, th + eu) }
newc_indep <- function(x1, n1, x2, n2) { w1 <- wil(x1, n1); w2 <- wil(x2, n2); d <- w1[1] - w2[1]
  c(d, d - sqrt((w1[1] - w1[2])^2 + (w2[3] - w2[1])^2), d + sqrt((w1[3] - w1[1])^2 + (w2[1] - w2[2])^2)) }
EST <- rbindlist(lapply(names(AN), function(db) { a <- AN[[db]]; n <- nrow(a); ref <- a$m1_gt_bound != "flag"
  rbindlist(lapply(MET, function(m) { b <- a[[paste0(m, "_gt_bound")]]; ok <- b != "flag"; w <- wil(sum(ok), n); lb <- wil(sum(b == "noflag"), n); dp <- newc_paired(ok, ref)
    data.table(db = db, method = m, n = n, pass = sum(ok), rate = w[1], lo = w[2], hi = w[3], flag = sum(b == "flag"), indet = sum(b == "indet"), noflag = sum(b == "noflag"),
               lb = lb[1], lb_lo = lb[2], lb_hi = lb[3], diff = dp[1], diff_lo = dp[2], diff_hi = dp[3], reclass = sum(ok != ref), per1000 = 1000 * mean(ok != ref),
               to_pass = sum(ok & !ref), to_fail = sum(!ok & ref), cross = w[1] >= 0.9, cross_lb = lb[1] >= 0.9) })) }))
BTW <- rbindlist(lapply(MET, function(m) { a <- EST[db == "MOVER" & method == m]; b <- EST[db == "VDB" & method == m]; d <- newc_indep(a$pass, a$n, b$pass, b$n)
  data.table(method = m, mover = a$rate, vdb = b$rate, diff = d[1], lo = d[2], hi = d[3]) }))

# ---------- 必须先通过：表 B、表 C 与精确数版逐字相同（R/U35_finalize.R 第 70–103 行的格式，精确数版 mask = FALSE） ----------
cnt <- function(v) format(round(v), big.mark = ",", trim = TRUE)
p1 <- function(x) sprintf("%.1f", 100 * x); p2 <- function(x) sprintf("%+.2f", 100 * x)
ci1 <- function(e, l, h) sprintf("%s (%s–%s)", p1(e), p1(l), p1(h)); ci2 <- function(e, l, h) sprintf("%s (%s to %s)", p2(e), p2(l), p2(h))
ROWS <- c(unlist(lapply(names(DBS), function(D) vapply(MET, function(m) { e <- EST[db == D & method == m]
  sprintf("| %s | %s | %s / %s / %s | %s | %s | %s | %s; %s |", MLAB[[m]], ci1(e$rate, e$lo, e$hi), cnt(e$flag), cnt(e$indet), cnt(e$noflag), ci1(e$lb, e$lb_lo, e$lb_hi),
          if (m == "m1") "reference" else ci2(e$diff, e$diff_lo, e$diff_hi), if (m == "m1") "reference" else sprintf("%s (%.1f); %s / %s", cnt(e$reclass), e$per1000, cnt(e$to_pass), cnt(e$to_fail)),
          if (e$cross) "yes" else "no", if (e$cross_lb) "yes" else "no") }, ""))),
  vapply(MET, function(m) { b <- BTW[method == m]; sprintf("| %s | %s | %s | %s |", MLAB[[m]], p1(b$mover), p1(b$vdb), ci2(b$diff, b$lo, b$hi)) }, ""),
  sprintf("| Range of the difference across implementations | | | %s to %s |", p2(min(BTW$diff)), p2(max(BTW$diff))))
EX <- readLines(file.path("manuscript", "_supp_parts", "U35_results_exact.md"), encoding = "UTF-8", warn = FALSE)
pos <- match(ROWS, EX); POINT_OK <- !anyNA(pos) && !is.unsorted(pos) && !anyDuplicated(pos)
if (!POINT_OK) { writeLines(c("# U41 B：停止", "", sprintf("重建的表 B、表 C 有 %d 行与 U35 精确数版不同（共 %d 行）；没有做自助法。", sum(is.na(pos)), length(ROWS))), file.path(OUT, "U41b_U35_cluster_bootstrap.md"), useBytes = TRUE)
  stop("点估计与 U35 不同：停止") }

# ---------- 按患者整群自助法 ----------
IND <- function(a) { M <- do.call(cbind, lapply(MET, function(m) { b <- a[[paste0(m, "_gt_bound")]]
  cbind(pass = b != "flag", flag = b == "flag", indet = b == "indet", noflag = b == "noflag") * 1 })); colnames(M) <- as.vector(outer(c("pass", "flag", "indet", "noflag"), MET, paste, sep = "_")); M }
PRE <- lapply(AN, function(a) { pid <- as.character(a$pid); up <- sort(unique(pid), method = "radix"); list(X = IND(a), idx = match(pid, up), P = length(up)) })
set.seed(SEED); RNGK <- RNGkind()
BS <- lapply(PRE, function(p) matrix(NA_real_, B, ncol(p$X), dimnames = list(NULL, colnames(p$X))))
for (b in seq_len(B)) for (db in names(PRE)) { p <- PRE[[db]]; w <- tabulate(sample.int(p$P, p$P, replace = TRUE), p$P)[p$idx]
  BS[[db]][b, ] <- as.vector(crossprod(w, p$X)) / sum(w) }
qq <- function(v) unname(quantile(v, c(0.025, 0.975), type = 7))

# ---------- 各个量 ----------
Q <- list(); add <- function(...) Q[[length(Q) + 1]] <<- data.table(...)
for (db in names(AN)) { a <- AN[[db]]; X <- PRE[[db]]$X; n <- nrow(a)
  for (m in MET) for (s in c("pass", "flag", "indet", "noflag")) { k <- sum(X[, paste(s, m, sep = "_")]); o <- wil(k, n); cl <- qq(BS[[db]][, paste(s, m, sep = "_")])
    add(tab = "B", db = db, method = m, what = s, kind = "prop", est = k / n, count = k, o_lo = o[2], o_hi = o[3], c_lo = cl[1], c_hi = cl[2],
        o_src = if (s %in% c("pass", "noflag")) "Wilson（U35 已报告）" else "Wilson（U35 未报告，同一公式）") }
  for (m in MET[-1]) { A <- X[, paste0("pass_", m)] == 1; R <- X[, "pass_m1"] == 1; o <- newc_paired(A, R); cl <- qq(BS[[db]][, paste0("pass_", m)] - BS[[db]][, "pass_m1"])
    add(tab = "B", db = db, method = m, what = "pass_diff", kind = "diff", est = o[1], count = NA_real_, o_lo = o[2], o_hi = o[3], c_lo = cl[1], c_hi = cl[2], o_src = "Newcombe 方法 10（U35 已报告）") }
  for (m in c("m6", "m5")) { if (m == "m5" && db != "VDB") next
    A <- X[, paste0("indet_", m)] == 1; R <- X[, "indet_m1"] == 1; o <- newc_paired(A, R); cl <- qq(BS[[db]][, paste0("indet_", m)] - BS[[db]][, "indet_m1"])
    add(tab = "T", db = db, method = m, what = "indet_diff", kind = "diff", est = o[1], count = NA_real_, o_lo = o[2], o_hi = o[3], c_lo = cl[1], c_hi = cl[2], o_src = "Newcombe 方法 10（U35 未报告，同一公式）") } }
for (m in MET) { e1 <- EST[db == "MOVER" & method == m]; e2 <- EST[db == "VDB" & method == m]; o <- newc_indep(e1$pass, e1$n, e2$pass, e2$n)
  cl <- qq(BS$MOVER[, paste0("pass_", m)] - BS$VDB[, paste0("pass_", m)])
  add(tab = "C", db = "MOVER−VitalDB", method = m, what = "pass_diff_db", kind = "diff", est = o[1], count = NA_real_, o_lo = o[2], o_hi = o[3], c_lo = cl[1], c_hi = cl[2], o_src = "Newcombe 混合得分法（U35 已报告）") }
QQ <- rbindlist(Q)
QQ[, ratio := (c_hi - c_lo) / (o_hi - o_lo)]
QQ[kind == "diff", `:=`(o_zero = o_lo <= 0 & o_hi >= 0, c_zero = c_lo <= 0 & c_hi >= 0)]
# 核对：两库点估计与 U35 的 EST 相同
stopifnot(all(abs(QQ[tab == "B" & what == "pass", est] - EST[order(match(db, names(AN)), match(method, MET)), rate]) < 1e-15))

# ---------- 报告 ----------
PAT <- rbindlist(lapply(names(AN), function(db) { t <- table(AN[[db]]$pid); data.table(db = db, cases = nrow(AN[[db]]), patients = length(t), multi = sum(t > 1), multi_cases = sum(t[t > 1])) }))
cm <- function(v) if (v >= 1 && v <= 10) "<11" else format(v, big.mark = ",", trim = TRUE)
pc <- function(x) sprintf("%.2f", 100 * x); pd <- function(x) sprintf("%+.2f", 100 * x)
WHAT <- c(pass = "Pass rate", flag = "Flagged regardless", indet = "Indeterminate", noflag = "Not flagged regardless", pass_diff = "Pass rate: difference from 1", indet_diff = "Indeterminate: difference from 1", pass_diff_db = "Pass rate: MOVER − VitalDB")
row <- function(r) { masked <- r$kind == "prop" && r$count >= 1 && r$count <= 10; f <- if (r$kind == "prop") pc else pd
  sprintf("| %s | %s | %s | %s | %s (%s to %s) | %s (%s to %s) | %.2f | %s |", if (r$db == "VDB") "VitalDB" else r$db, MLAB[[r$method]], WHAT[[r$what]], if (masked) "<11 例" else f(r$est), f(r$est), f(r$o_lo), f(r$o_hi), f(r$est), f(r$c_lo), f(r$c_hi), r$ratio,
          if (r$kind == "diff") sprintf("%s → %s", if (r$o_zero) "含 0" else "不含 0", if (r$c_zero) "含 0" else "不含 0") else "—") }
HDR <- c("| Database | Implementation | Quantity | Point estimate, % | Original interval (95%) | Patient-cluster bootstrap interval (95%) | Width ratio (cluster / original) | Contains 0: original → cluster |", "|---|---|---|---|---|---|---|---|")
sec <- function(d) c(HDR, vapply(seq_len(nrow(d)), function(i) row(d[i]), ""))
TX <- rbind(QQ[tab == "B" & what == "indet" & method %in% c("m1", "m6", "m5") & !(method == "m5" & db == "MOVER")], QQ[tab == "T"])
TX[, ord := match(paste(db, method, what), c(paste("MOVER", c("m1", "m6"), "indet"), "MOVER m6 indet_diff", paste("VDB", c("m1", "m6"), "indet"), "VDB m6 indet_diff", "VDB m5 indet", "VDB m5 indet_diff"))]; setorder(TX, ord)
flips <- QQ[kind == "diff" & o_zero != c_zero]
L <- c("# U41 B：U35 全库结果按患者整群自助法的区间（事后方法核查）", "",
  "计划 `protocol/U41_plan.md` 第 B 节（运行前提交 34ebd35）。只用 U35 已有的逐台结果（`derived_local/U35/run1`，tag `u35-r1`）中六种实现方式的三态分类与患者编号，不用结局数据，不重算暴露；患者编号只在内存中用于分组。目标量不变：仍按手术计。",
  "", "## 1. 点估计与 U35 逐字相同（必须满足的条件）", "",
  sprintf("用 U35 的同一组公式与格式重建的表 B（两库各 6 行）与表 C（6 行加范围行），共 %d 行，与精确数版 `manuscript/_supp_parts/U35_results_exact.md` 中的对应各行逐字相同、顺序相同：%s。", length(ROWS), if (POINT_OK) "**是**" else "否"), "",
  "## 2. 人群与自助法", "",
  sprintf("| 库 | 手术 | 患者 | 有 ≥2 台手术的患者（其手术） |"), "|---|---|---|---|", sprintf("| %s | %s | %s | %s (%s) |", DBS[PAT$db], vapply(PAT$cases, cm, ""), vapply(PAT$patients, cm, ""), vapply(PAT$multi, cm, ""), vapply(PAT$multi_cases, cm, "")), "",
  sprintf("- %d 次；`set.seed(%d)` 只设一次（RNGkind：%s）；每一轮先 MOVER 后 VitalDB，各按患者有放回抽样（`sample.int(P, P, replace = TRUE)`，患者按编号排序后编号），被抽中患者的全部手术带入，权重 = 抽中次数。", B, SEED, paste(RNGK, collapse = "、")),
  "- 同一轮中六种实现方式用同一组权重；比例 = Σ 权重 × 指示 / Σ 权重（按手术计）；实现方式之间的差在同一轮内计算；两库之差由同一轮编号的两库结果相减。",
  "- 区间：2,000 个值的 2.5% 与 97.5% 分位数（`quantile(type = 7)`）。点估计一律来自原样本。宽度比 = 整群区间宽度 ÷ 原区间宽度。", "",
  "## 3. 一句话", "",
  if (nrow(flips)) sprintf("有 %d 个差的区间由%s：%s。", nrow(flips), "原区间到整群区间改变了是否含 0", paste(sprintf("%s %s %s（%s → %s）", ifelse(flips$db == "VDB", "VitalDB", flips$db), MLAB[flips$method], WHAT[flips$what], ifelse(flips$o_zero, "含 0", "不含 0"), ifelse(flips$c_zero, "含 0", "不含 0")), collapse = "；")) else
    sprintf("没有任何一个差的区间由不含 0 变为含 0，或者反过来（共 %d 个差）。整群区间与原区间的宽度比：比例 %.2f–%.2f，差 %.2f–%.2f。", nrow(QQ[kind == "diff"]), min(QQ[kind == "prop", ratio]), max(QQ[kind == "prop", ratio]), min(QQ[kind == "diff", ratio]), max(QQ[kind == "diff", ratio])), "",
  "## 4. 正文引用的量", "", sec(TX), "",
  "MOVER：indeterminate 在 5 分钟（第 1 种）与 15 分钟（第 6 种）沿用上限下的比例与两者之差；VitalDB：同上，另加聚合前（第 1 种）与五分钟中位数（第 5 种）的比例与两者之差。", "")
for (D in names(AN)) L <- c(L, sprintf("## %d. 表 B（%s）：比例与第 2–6 种减第 1 种的 pass rate 之差", 4 + match(D, names(AN)), DBS[[D]]), "", sec(QQ[tab == "B" & db == D][order(match(method, MET), match(what, c("pass", "flag", "indet", "noflag", "pass_diff")))]), "")
L <- c(L, "## 7. 表 C：MOVER − VitalDB（pass rate）", "", sec(QQ[tab == "C"]), "",
  "## 8. 原区间的来源", "", "| 量 | 原区间 |", "|---|---|", sprintf("| %s | %s |", c("Pass rate、not flagged regardless", "Flagged regardless、indeterminate", "Pass rate 之差（第 k 种 − 第 1 种）", "Indeterminate 之差", "MOVER − VitalDB"),
    c("Wilson（U35 已报告）", "Wilson（U35 未报告，用 U35 的同一公式计算）", "Newcombe (1998) 方法 10（U35 已报告）", "Newcombe 方法 10（U35 未报告，用同一公式计算）", "Newcombe 独立比例差的混合得分法（U35 已报告）")), "",
  "*Post hoc method check after all registered and U35 results had been seen; exposure data only; no outcome data. The target quantities are unchanged (per operation). Point estimates are from the original sample.*")
writeLines(L, file.path(OUT, "U41b_U35_cluster_bootstrap.md"), useBytes = TRUE)
cat(sprintf("U41 B: point estimates identical = %s; quantities %d; sign flips %d\n", POINT_OK, nrow(QQ), nrow(flips)))
