# ============================================================
# 模块 E 的完整分析（方案 v2 第 7 稿 §2.2–§2.5；U15）——real、置换试跑、模拟检查三种模式共用，只有结局来源不同
# 由 U11_moduleE.R source（需要其中的 build_pop、fit1、basis、KNOTS、CS、GRID、SEED、COH 与 U15_stability.R）
#   E1：c = 30、60 对 r = 15 的样条 OR 之比（版本 / 参照），log 比值按起点平均；2,000 次配对 bootstrap（种子 20261009）；§2.4 双重报告分类
#   E2：g 计算的标准化风险；风险差（c − r）；版本减参照之差（百分点），±1 个百分点界限分类
#   E3：0–60 分钟网格上的版本减参照 log OR 曲线之差（各曲线相对于它在 r 的值），逐点 95% 带与最大绝对差；图（PNG）与数据表
#   E5：κ = θ_v / θ_ref（线性模型每 10 分钟 log OR，起点平均）；参照 OR 的 95% CI（同一 bootstrap）含 1 时报告「不可估计」
#   E4：v1.1 已报告的每 10 分钟 OR 之比（起点平均）的 3 次方与 6 次方（30、60 分钟），确定性变换
#   节点敏感性分析：各版本、各起点按自身分位数放节点（规则同 R0：Hmisc::rcspline.eval(nk = 3) 的默认算法）；
#     默认算法不能给出 3 个不同节点（Hmisc 警告或报错）→ 该版本该起点 "not estimable (the R0 knot algorithm could not give three distinct knots)"，不手动放节点（方案 v2.0 §2.2）；Hmisc 此时打印的频数表被屏蔽，不输出
#   支持规则：c 只在两个队列中参照暴露 ≥ c 的病例都 ≥ 20 时报告
#   失败规则（§2.5）：v1.1 规则 + 稳定性检查；bootstrap 失败 > 5% 报告为「不稳定」；「仅因稳定性检查失败」的次数单独报告
# 分段 bootstrap：重抽样下标由种子 20261009 一次生成（n × 2,000 矩阵，同 U10 / U11），第 b 次重抽样只取决于 b，与分段方式无关；
#   b = 0 为全样本点估计。每段结果存 <分段目录>/<队列>_b<首>-<尾>.rds，汇总时检查 0–2,000 全部齐全
# ============================================================
R_E <- 15; MARGIN_P <- c(0.95, 1.05); MARGIN_S <- c(0.90, 1.11); E2_MARGIN <- c(-1, 1); SUPPORT_N <- 20; NBOOT_E <- 2000L; FAIL_MAX <- 0.05
PTS_E <- c(R_E, CS)

# ---------- 规则（单元测试见 tests/test_U15.R） ----------
CAT_LAB <- c(eq = "无差异；实际等价", diff_in = "有差异但在界限内", diff_out = "有差异且可能重要", inc = "无法判断")
cls_dual <- function(lo, hi, null, m) { ex <- lo > null | hi < null; inm <- lo >= m[1] & hi <= m[2]
  ifelse(is.na(lo) | is.na(hi), NA_character_, ifelse(!ex & inm, CAT_LAB[["eq"]], ifelse(ex & inm, CAT_LAB[["diff_in"]], ifelse(ex & !inm, CAT_LAB[["diff_out"]], CAT_LAB[["inc"]])))) }
e5_estimable <- function(ref_lo, ref_hi) !is.na(ref_lo) & !is.na(ref_hi) & (ref_lo > 1 | ref_hi < 1)        # 参照 OR 的 CI 不含 1
e4_rescale <- function(lr_pt, lr_ci) list(r30 = exp(3 * c(lr_pt, lr_ci)), r60 = exp(6 * c(lr_pt, lr_ci)))       # 每 10 分钟的 log 比值 × 3、× 6
# Hmisc 的默认算法在最小值大量重复时会先排除这些重复值再取分位数（所以大量 0 并不导致节点重合）；不同取值极少时它会报警告（改用备用算法）
# 或直接报错。警告、报错、节点不足 3 个或重合，都判为「不可估计」
own_knots <- function(x) { w <- FALSE; k <- NULL
  invisible(utils::capture.output(k <- tryCatch(withCallingHandlers(Hmisc::rcspline.eval(x, nk = 3, knots.only = TRUE),
    warning = function(e) { w <<- TRUE; invokeRestart("muffleWarning") }), error = function(e) NULL)))
  if (w || is.null(k) || length(k) != 3 || anyDuplicated(k) > 0) NULL else as.numeric(k) }

# ---------- 设计（固定节点与自身节点） ----------
prep_full <- function(P) {
  cols <- c(P$ref, unlist(P$fams, use.names = FALSE)); Bp <- basis(PTS_E)
  own <- lapply(setNames(cols, cols), function(v) own_knots(P$d[[v]]))
  list(cols = cols, Bs = lapply(setNames(cols, cols), function(v) basis(P$d[[v]])), Xl = lapply(setNames(cols, cols), function(v) P$d[[v]] / 10),
       Bp = Bp, D = Bp[-1, , drop = FALSE] - matrix(Bp[1, ], length(CS), 2, byrow = TRUE), Bg = basis(GRID), Br = Bp[1, ], pz = ncol(P$Z), own = own,
       Bs_own = lapply(setNames(cols, cols), function(v) if (is.null(own[[v]])) NULL else Hmisc::rcspline.eval(P$d[[v]], knots = own[[v]], inclx = TRUE)),
       D_own = lapply(setNames(cols, cols), function(v) if (is.null(own[[v]])) NULL else { B <- Hmisc::rcspline.eval(PTS_E, knots = own[[v]], inclx = TRUE)
         B[-1, , drop = FALSE] - matrix(B[1, ], length(CS), 2, byrow = TRUE) }))
}
# ---------- 一组患者（行号 i）上的全部估计 ----------
# 返回 list(main = 命名向量或 NULL（主分析任一拟合失败 → NULL）, sens = 节点敏感性分析的命名向量（失败为 NA）, reason = "none" / "v11" / "stab")
estimate_full <- function(P, DS, y, i) {
  Z <- P$Z[i, , drop = FALSE]; yy <- y[i]; pz <- DS$pz; before <- stab_snapshot()
  one <- function(v) {
    cs <- fit1(cbind(Z, DS$Bs[[v]][i, , drop = FALSE]), yy, 2); if (is.null(cs)) return(NULL)
    bs <- cs[-seq_len(pz)]; eta <- drop(Z %*% cs[seq_len(pz)])
    risk <- vapply(seq_along(PTS_E), function(k) mean(plogis(eta + sum(DS$Bp[k, ] * bs))), numeric(1))
    cl <- fit1(cbind(Z, DS$Xl[[v]][i]), yy, 1); if (is.null(cl)) return(NULL)
    list(lor = drop(DS$D %*% bs), rd = risk[-1] - risk[1], curve = drop(DS$Bg %*% bs) - sum(DS$Br * bs), th = unname(cl[pz + 1]))
  }
  R <- one(P$ref); if (is.null(R)) return(list(main = NULL, sens = NULL, reason = stab_reason(before)))
  out <- list(ref = c(setNames(R$lor, paste0("lor_ref_c", CS)), setNames(100 * R$rd, paste0("rd_ref_c", CS)), th_ref = R$th))
  for (f in names(P$fams)) {
    E <- lapply(P$fams[[f]], one); if (any(vapply(E, is.null, logical(1)))) return(list(main = NULL, sens = NULL, reason = stab_reason(before)))
    lor <- rowMeans(sapply(E, `[[`, "lor")); rd <- rowMeans(sapply(E, `[[`, "rd")); curve <- Reduce(`+`, lapply(E, `[[`, "curve")) / length(E); th <- mean(sapply(E, `[[`, "th"))
    dc <- curve - R$curve
    out[[f]] <- c(setNames(lor - R$lor, paste0("E1_c", CS)), setNames(lor, paste0("lor_ver_c", CS)), setNames(100 * rd, paste0("rd_ver_c", CS)),
                  setNames(100 * (rd - R$rd), paste0("E2_c", CS)), E3_max = max(abs(dc)), setNames(dc, paste0("E3_g", GRID)), th_ver = th, kappa = th / R$th)
  }
  main <- unlist(out); reason <- stab_reason(before)
  # 节点敏感性分析（主分析成功后才算；失败只记 NA，不影响主分析）
  so <- function(v) { if (is.null(DS$Bs_own[[v]])) return(rep(NA_real_, length(CS)))
    cs <- fit1(cbind(Z, DS$Bs_own[[v]][i, , drop = FALSE]), yy, 2); if (is.null(cs)) rep(NA_real_, length(CS)) else drop(DS$D_own[[v]] %*% cs[-seq_len(pz)]) }
  lr <- so(P$ref); sens <- c(setNames(lr, paste0("own_ref_c", CS)))
  for (f in names(P$fams)) { L <- matrix(sapply(P$fams[[f]], so), nrow = length(CS))          # 行 = c，列 = 起点
    ph <- sub(".*_", "", P$fams[[f]])
    for (j in seq_along(ph)) sens <- c(sens, setNames(L[, j] - lr, paste0(f, ".own_ph", ph[j], "_c", CS)))
    sens <- c(sens, setNames(rowMeans(L) - lr, paste0(f, ".own_E1_c", CS))) }                  # 任一起点或参照不可估计 / 失败 → NA
  list(main = main, sens = sens, reason = reason)
}
# 一段重抽样（b = 0 为全样本）；结果：每个 b 的 main（NULL 表示失败）、sens、reason
boot_chunk_E <- function(P, DS, y, b_from, b_to) {
  n <- nrow(P$d); set.seed(SEED); idx <- matrix(sample.int(n, n * NBOOT_E, replace = TRUE), n, NBOOT_E)
  lapply(seq(b_from, b_to), function(b) { rows <- if (b == 0) seq_len(n) else idx[, b]
    r <- retry_call(estimate_full, P, DS, y, rows); if (is_retry_fail(r)) r <- list(main = NULL, sens = NULL, reason = "error")
    c(list(b = b), r) })
}
# 汇总一个队列的全部段
assemble_list <- function(R, meta, nboot) {
  bs <- vapply(R, `[[`, numeric(1), "b")
  if (!setequal(bs, 0:nboot) || anyDuplicated(bs)) stop(meta$cohort %||% "", "：bootstrap 分段不齐全或重复（已有 ", length(unique(bs)), " / ", nboot + 1, "）")
  R <- R[order(bs)]; pt <- R[[1]]; B <- R[-1]
  ok <- !vapply(B, function(r) is.null(r$main), logical(1)); rs <- vapply(B, `[[`, character(1), "reason")
  list(pt = pt, BT = if (any(ok)) do.call(rbind, lapply(B[ok], `[[`, "main")) else NULL, SENS = if (any(ok)) do.call(rbind, lapply(B[ok], `[[`, "sens")) else NULL,
       nboot = nboot, fail = mean(!ok), fail_stab = sum(!ok & rs == "stab"), fail_v11 = sum(!ok & rs == "v11"), fail_err = sum(!ok & rs == "error"), meta = meta)
}
assemble_E <- function(dir, co) {
  fs <- list.files(dir, sprintf("^%s_b[0-9]{4}-[0-9]{4}[.]rds$", co), full.names = TRUE); if (!length(fs)) stop(co, "：没有 bootstrap 分段")
  assemble_list(unlist(lapply(fs, function(f) readRDS(f)$res), recursive = FALSE), readRDS(fs[1])$meta, NBOOT_E)
}

# ---------- 模拟检查（U15 第 9 项）：用模拟结局走完整的 real 分析流程，并对规则做独立复核 ----------
# 结局：§3.2 的 γ + 参照暴露的线性 OR 1.10 / 10 分钟，边际风险 0.25；种子 20261600 + 队列序号 × 1000 + 模拟序号；每次 bootstrap 取前 NB 次重抽样（同一下标矩阵）
SEED_CHECK <- 20261600
sim_y_E <- function(P, s, ci) { g <- gamma_for(colnames(P$Z)[-1]); lin <- drop(P$Z[, -1, drop = FALSE] %*% g) + log(1.10) / 10 * P$d[[P$ref]]
  a <- uniroot(function(a) mean(plogis(a + lin)) - 0.25, c(-15, 10), tol = 1e-10)$root; set.seed(SEED_CHECK + ci * 1000 + s); rbinom(nrow(P$d), 1, plogis(a + lin)) }
# 规则的独立复核（与 cls_dual / e5_estimable / 支持规则分开写）
check_rules <- function(RS, SUP) {
  ref_cat <- function(lo, hi, null, m) vapply(seq_along(lo), function(j) { if (is.na(lo[j])) return(NA_character_)
    a <- !(lo[j] <= null && null <= hi[j]); b <- m[1] <= lo[j] && hi[j] <= m[2]
    if (!a && b) "无差异；实际等价" else if (a && b) "有差异但在界限内" else if (a) "有差异且可能重要" else "无法判断" }, character(1))
  E1 <- RS$E1; E2 <- RS$E2; E5 <- RS$E5; KS <- RS$KS
  sup <- vapply(CS, function(cc) min(vapply(SUP, function(s) s[[paste0("c", cc)]], numeric(1))) >= SUPPORT_N, logical(1))
  c(E1_主要界限 = identical(E1$主要界限分类, ref_cat(E1$lo, E1$hi, 1, MARGIN_P)), E1_敏感性界限 = identical(E1$敏感性界限分类, ref_cat(E1$lo, E1$hi, 1, MARGIN_S)),
    E2_界限 = identical(E2$分类, ref_cat(E2$lo, E2$hi, 0, E2_MARGIN)), 支持规则 = identical(unname(RS$support), unname(sup)),
    E5_可估计 = nrow(E5) == 0 || (identical(E5$可估计, !(E5$参照OR_lo <= 1 & E5$参照OR_hi >= 1)) && all(is.na(E5$kappa) == !E5$可估计)),
    节点不可估计 = nrow(KS) == 0 || all(ifelse(grepl("not estimable", KS$起点节点) | KS$参照节点 != "可估计", is.na(KS$ratio), !is.na(KS$ratio))))
}
simcheck_chunk <- function(s_from, s_to, nb, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  PP <- lapply(setNames(COH, COH), function(co) { P <- build_pop(co, with_outcome = FALSE); list(P = P, DS = prep_full(P)) })
  for (s in seq(s_from, s_to)) { f <- file.path(dir, sprintf("sim_%03d.rds", s)); if (file.exists(f)) next
    RES <- lapply(setNames(COH, COH), function(co) { X <- PP[[co]]; y <- sim_y_E(X$P, s, match(co, COH))
      assemble_list(boot_chunk_E(X$P, X$DS, y, 0, nb), c(meta_of(X$P, X$DS), cohort = co), nb) })
    SUP <- lapply(RES, function(X) as.list(X$meta$n_ge)); RS <- results_E(RES, SUP)
    out <- list(s = s, RS = RS, checks = check_rules(RS, SUP), fail = lapply(RES, `[`, c("fail", "fail_stab", "fail_v11", "fail_err")), nb = nb)
    saveRDS(out, paste0(f, ".tmp")); file.rename(paste0(f, ".tmp"), f) }
}
simcheck_report <- function(dir, nsim, out_md, fig) {
  fs <- file.path(dir, sprintf("sim_%03d.rds", seq_len(nsim))); have <- file.exists(fs); S <- lapply(fs[have], readRDS)
  CK <- rbindlist(lapply(S, function(x) as.data.table(as.list(x$checks)))); E4 <- e4_table()
  I <- readRDS(file.path("derived_local", "U6_internal", "real_moduleA.rds"))                     # E4 的独立复算（只比较，不输出数值）
  e4c <- rbindlist(lapply(c("MOVER", "VitalDB"), function(co) { X <- I[[co]]; refc <- if (co == "MOVER") "R1_0" else "Rhi_0"; cols <- setdiff(colnames(X$PT), refc)
    rbindlist(lapply(unique(sub("_[0-9]+$", "", cols)), function(fm) { vs <- cols[startsWith(cols, paste0(fm, "_"))]; l <- mean(X$PT["b", vs]) - X$PT["b", refc]
      lb <- quantile(rowMeans(X$bt_b[, vs, drop = FALSE]) - X$bt_b[, refc], c(.025, .975), na.rm = TRUE, names = FALSE)
      data.table(队列 = co, 版本 = fm, a30 = exp(l)^3, a60 = exp(l)^6, a60_lo = exp(lb[1])^6, a60_hi = exp(lb[2])^6) })) }))
  m4 <- merge(E4, e4c, by = c("队列", "版本")); e4ok <- nrow(m4) == nrow(E4) && max(abs(c(m4$r30 - m4$a30, m4$r60 - m4$a60, m4$r60_lo - m4$a60_lo, m4$r60_hi - m4$a60_hi))) < 1e-12
  CAT <- rbindlist(lapply(S, function(x) x$RS$E1[, .(sim = x$s, 队列, 版本, c, 主要界限分类, 敏感性界限分类)]))
  E5 <- rbindlist(lapply(S, function(x) x$RS$E5[, .(sim = x$s, 队列, 版本, 可估计)]))[, .(参照OR的CI排除1的模拟 = sum(可估计) / uniqueN(版本), 模拟次数 = uniqueN(sim)), by = 队列]
  FL <- rbindlist(lapply(S, function(x) rbindlist(lapply(names(x$fail), function(co) data.table(sim = x$s, 队列 = co, 失败 = x$fail[[co]]$fail, 仅稳定性 = x$fail[[co]]$fail_stab)))))
  KS <- unique(rbindlist(lapply(S, function(x) x$RS$KS[, .(队列, 版本, 起点节点, 参照节点)])))
  if (length(S)) { RS1 <- S[[1]]$RS; report_E(RS1, E4, NULL, "simcheck", tempfile(fileext = ".md"), fig = fig, csv = tempfile(fileext = ".csv")) }
  pct <- function(x) sprintf("%d / %d", sum(x), length(x))
  md <- c("# U15 模块 E：真实结局分支的模拟检查（模拟结局；不是结果）", "",
    paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U11_moduleE.R`（U10E_MODE=simulated，U11E_SIMCHECK=1；函数在 `U15_moduleE_full.R`）"), "",
    sprintf("**设定**：A-MOVER 与 A-VitalDB 的真实暴露与协变量，模拟结局（§3.2 的 γ，参照线性 OR 1.10 / 10 分钟，边际风险 0.25），%d 次模拟（种子 20261600 + 队列序号 × 1000 + 序号），每次 bootstrap %d 次（正式分析 2,000 次）。走的是与 real、置换模式完全相同的代码（E1–E5、节点敏感性分析、分类、支持规则、失败计数），然后用独立写法复核规则。完成 %d / %d 次。",
            nsim, if (length(S)) S[[1]]$nb else NA, length(S), nsim), "",
    "## 规则的独立复核（每次模拟都核对）", "",
    mdt(data.table(项目 = c("E1 分类（主要界限 0.95–1.05）", "E1 分类（敏感性界限 0.90–1.11）", "E2 分类（±1 个百分点）", "支持规则（两库参照暴露 ≥ c 的病例都 ≥ 20）", "E5「不可估计」规则（参照 OR 的 CI 含 1）", "节点重合 → 「不可估计」、无估计值"),
                   一致的模拟 = c(pct(CK$E1_主要界限), pct(CK$E1_敏感性界限), pct(CK$E2_界限), pct(CK$支持规则), pct(CK$E5_可估计), pct(CK$节点不可估计)))), "",
    sprintf("E4：代码中的换算与独立复算（v1.1 每 10 分钟比值的 3 次方、6 次方，含 CI 端点）%s（不输出数值）。", if (e4ok) "**完全一致**（差 < 1e-12）" else "**不一致**"), "",
    "## 分类的分布（每个类别出现的模拟次数；只为确认各分支都被执行）", "",
    mdt(dcast(CAT[, .N, by = .(队列, 版本, c, 主要界限分类)], 队列 + 版本 + c ~ 主要界限分类, value.var = "N", fill = 0)), "",
    "## E5 与节点", "", mdt(E5), "", mdt(KS), "",
    "## 失败计数（每次模拟的 bootstrap）", "", mdt(FL[, .(模拟次数 = .N, 平均失败比例 = sprintf("%.2f%%", 100 * mean(失败)), 仅因稳定性检查失败的重抽样合计 = sum(仅稳定性)), by = 队列]), "",
    sprintf("E3 图（第 1 次模拟，用于检查作图代码）：`%s`。", fig))
  writeLines(md, out_md); invisible(list(CK = CK, e4ok = e4ok))
}
qci <- function(x) if (sum(!is.na(x)) > 1) quantile(x, c(.025, .975), na.rm = TRUE, names = FALSE) else c(NA_real_, NA_real_)

# ---------- E4：v1.1 已报告结果的换算 ----------
e4_table <- function() {
  f <- file.path("derived_local", "U6_internal", "real_moduleA.rds"); if (!file.exists(f)) stop("找不到 v1.1 模块 A 的结果文件（E4）")
  I <- readRDS(f)
  rbindlist(lapply(c("MOVER", "VitalDB"), function(co) { X <- I[[co]]; refc <- if (co == "MOVER") "R1_0" else "Rhi_0"
    cols <- colnames(X$PT); fams <- split(setdiff(cols, refc), sub("_[0-9]+$", "", setdiff(cols, refc)))
    rbindlist(lapply(names(fams), function(fm) { vs <- fams[[fm]]
      lr_pt <- mean(X$PT["b", vs]) - X$PT["b", refc]; lr_bt <- rowMeans(X$bt_b[, vs, drop = FALSE]) - X$bt_b[, refc]; ci <- qci(lr_bt); e4 <- e4_rescale(lr_pt, ci)
      data.table(队列 = co, 版本 = fm, lr10_pt = lr_pt, lr10_lo = ci[1], lr10_hi = ci[2], r30 = e4$r30[1], r30_lo = e4$r30[2], r30_hi = e4$r30[3], r60 = e4$r60[1], r60_lo = e4$r60[2], r60_hi = e4$r60[3]) })) }))
}

# ---------- 报告（real：不打码；permuted：打码；simcheck 另有汇总） ----------
# RES：list(MOVER = assemble_E(...), VitalDB = ...)；SUP：每个队列参照暴露 ≥ c 的人数（只用暴露数据）
results_E <- function(RES, SUP) {
  cs_ok <- vapply(CS, function(cc) all(vapply(names(RES), function(co) SUP[[co]][[paste0("c", cc)]] >= SUPPORT_N, logical(1))), logical(1)); names(cs_ok) <- paste0("c", CS)
  T1 <- list(); T2 <- list(); T3 <- list(); T5 <- list(); TK <- list(); TF <- list(); TG <- list()
  for (co in names(RES)) { X <- RES[[co]]; pt <- X$pt$main; BT <- X$BT; fams <- X$meta$fams
    TF[[co]] <- data.table(队列 = co, n = X$meta$n, bootstrap = X$nboot, 失败 = round(X$fail * X$nboot), 失败比例 = X$fail, 仅因稳定性检查 = X$fail_stab, v1.1规则 = X$fail_v11, 运行错误 = X$fail_err,
                           点估计 = if (is.null(pt)) "失败" else "成功", 不稳定 = X$fail > FAIL_MAX)
    if (is.null(pt) || is.null(BT)) next
    ref_ci <- exp(qci(BT[, "ref.th_ref"])); est5 <- e5_estimable(ref_ci[1], ref_ci[2])
    for (f in fams) {
      for (cc in CS) { k1 <- paste0(f, ".E1_c", cc); ci <- exp(qci(BT[, k1])); k2 <- paste0(f, ".E2_c", cc); ci2 <- qci(BT[, k2])
        T1[[length(T1) + 1]] <- data.table(队列 = co, 版本 = f, c = cc, 支持 = cs_ok[[paste0("c", cc)]], ratio = exp(pt[[k1]]), lo = ci[1], hi = ci[2],
          排除1 = ci[1] > 1 | ci[2] < 1, 在主要界限内 = ci[1] >= MARGIN_P[1] & ci[2] <= MARGIN_P[2], 主要界限分类 = cls_dual(ci[1], ci[2], 1, MARGIN_P),
          在敏感性界限内 = ci[1] >= MARGIN_S[1] & ci[2] <= MARGIN_S[2], 敏感性界限分类 = cls_dual(ci[1], ci[2], 1, MARGIN_S), 主要对比 = f == "D3" & cc == 60)
        rdv <- paste0(f, ".rd_ver_c", cc); rdr <- paste0("ref.rd_ref_c", cc)
        T2[[length(T2) + 1]] <- data.table(队列 = co, 版本 = f, c = cc, 支持 = cs_ok[[paste0("c", cc)]], rd_ver = pt[[rdv]], rd_ver_lo = qci(BT[, rdv])[1], rd_ver_hi = qci(BT[, rdv])[2],
          rd_ref = pt[[rdr]], rd_ref_lo = qci(BT[, rdr])[1], rd_ref_hi = qci(BT[, rdr])[2], diff = pt[[k2]], lo = ci2[1], hi = ci2[2], 分类 = cls_dual(ci2[1], ci2[2], 0, E2_MARGIN)) }
      g <- paste0(f, ".E3_g", GRID); band <- apply(BT[, g, drop = FALSE], 2, qci)
      TG[[length(TG) + 1]] <- data.table(队列 = co, 版本 = f, 分钟 = GRID, 差 = pt[g], lo = band[1, ], hi = band[2, ])
      T3[[length(T3) + 1]] <- data.table(队列 = co, 版本 = f, E3_max = pt[[paste0(f, ".E3_max")]], lo = qci(BT[, paste0(f, ".E3_max")])[1], hi = qci(BT[, paste0(f, ".E3_max")])[2])
      kci <- qci(BT[, paste0(f, ".kappa")])
      T5[[length(T5) + 1]] <- data.table(队列 = co, 版本 = f, 参照OR = exp(pt[["ref.th_ref"]]), 参照OR_lo = ref_ci[1], 参照OR_hi = ref_ci[2], 可估计 = est5,
                                         kappa = if (est5) pt[[paste0(f, ".kappa")]] else NA_real_, lo = if (est5) kci[1] else NA_real_, hi = if (est5) kci[2] else NA_real_)
      vs <- X$meta$fam_cols[[f]]; ph <- sub(".*_", "", vs); okp <- !vapply(X$meta$own[vs], is.null, logical(1)); okr <- !is.null(X$meta$own[[X$meta$ref]])
      for (cc in CS) { kk <- paste0(f, ".own_E1_c", cc); ci <- exp(qci(X$SENS[, kk])); all_ok <- all(okp) && okr
        TK[[length(TK) + 1]] <- data.table(队列 = co, 版本 = f, c = cc, 起点节点 = paste(sprintf("%s：%s", ph, ifelse(okp, "可估计", "not estimable (the R0 knot algorithm could not give three distinct knots)")), collapse = "；"),
          参照节点 = if (okr) "可估计" else "not estimable (the R0 knot algorithm could not give three distinct knots)", ratio = if (all_ok) exp(X$pt$sens[[kk]]) else NA_real_, lo = if (all_ok) ci[1] else NA_real_, hi = if (all_ok) ci[2] else NA_real_,
          失败 = if (all_ok) sum(is.na(X$SENS[, kk])) else NA_integer_) } } }
  list(E1 = rbindlist(T1), E2 = rbindlist(T2), E3 = rbindlist(T3), E3g = rbindlist(TG), E5 = rbindlist(T5), KS = rbindlist(TK), FAIL = rbindlist(TF), support = cs_ok)
}
report_E <- function(RS, E4, SUP, mode, out_md, fig = NULL, csv = NULL) {
  mask <- mode == "permuted"; m <- function(x) if (mask) rep("▪", length(x)) else x
  f3 <- function(x) formatC(x, format = "f", digits = 3); f2 <- function(x) formatC(x, format = "f", digits = 2)
  ci3 <- function(p, l, h) m(ifelse(is.na(p), "—", sprintf("%s (%s–%s)", f3(p), f3(l), f3(h)))); ci2 <- function(p, l, h) m(ifelse(is.na(p), "—", sprintf("%s (%s–%s)", f2(p), f2(l), f2(h))))
  E1 <- RS$E1; E2 <- RS$E2
  md <- c(sprintf("# 模块 E：%s", c(permuted = "置换结局试跑（全部估计值与分类打码）", real = "结果（真实结局）", simcheck = "模拟结局的代码检查（不是结果）")[[mode]]), "",
    paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U11_moduleE.R`（函数在 `U15_moduleE_full.R`）　　bootstrap 2,000 次（种子 20261009）；节点 1.00 / 15.00 / 73.90；r = 15；c = 30、60"), "",
    "## 运行与失败（§2.5：v1.1 规则 + 稳定性检查；失败 > 5% 为不稳定）", "",
    mdt(RS$FAIL[, .(队列, n, bootstrap, 点估计, 失败, 失败比例 = sprintf("%.2f%%", 100 * 失败比例), 其中仅因稳定性检查 = 仅因稳定性检查, 其中v1.1规则 = v1.1规则, 其中运行错误 = 运行错误, 不稳定 = ifelse(不稳定, "**是**", "否"))]), "",
    sprintf("支持规则（两个队列参照暴露 ≥ c 的病例都 ≥ %d）：c = 30 %s；c = 60 %s。", SUPPORT_N, if (RS$support[["c30"]]) "满足" else "**不满足（不报告）**", if (RS$support[["c60"]]) "满足" else "**不满足（不报告）**"), "",
    "## E1：样条 OR 之比（版本 / 参照），c 对 r = 15，起点平均", "",
    "分类（§2.4）：CI 是否排除 1 × CI 是否完全在界限内 → 「无差异；实际等价」「有差异但在界限内」「有差异且可能重要」「无法判断」。主要界限 0.95–1.05，敏感性界限 0.90–1.11。主要对比为 D3、c = 60。", "",
    if (nrow(E1)) mdt(E1[支持 == TRUE, .(队列, 版本, c, 主要对比 = ifelse(主要对比, "**是**", ""), `OR 之比（95% CI）` = ci3(ratio, lo, hi), 排除1 = m(ifelse(排除1, "是", "否")),
                    主要界限分类 = m(主要界限分类), 敏感性界限分类 = m(敏感性界限分类))]) else "（点估计失败）", "",
    "## E2：标准化风险差（c − r，百分点）与版本减参照之差", "", "分类用 ±1 个百分点界限（与 E1 的规则相同，零假设为 0）。", "",
    if (nrow(E2)) mdt(E2[支持 == TRUE, .(队列, 版本, c, 版本风险差 = ci2(rd_ver, rd_ver_lo, rd_ver_hi), 参照风险差 = ci2(rd_ref, rd_ref_lo, rd_ref_hi), `版本 − 参照` = ci2(diff, lo, hi), 分类 = m(分类))]) else "", "",
    "## E3：0–60 分钟 log OR 曲线之差的最大绝对值（描述性）", "", if (nrow(RS$E3)) mdt(RS$E3[, .(队列, 版本, `最大绝对差（95% CI）` = ci3(E3_max, lo, hi))]) else "",
    if (mask) "逐点差值与 95% 带：置换模式不出图、不写数据表。" else sprintf("逐点差值与 95%% 带：图 `%s`，数据表 `%s`。", fig, csv), "",
    "## E5：κ = θ_版本 / θ_参照（线性模型每 10 分钟 log OR，起点平均）", "", "参照 OR（每 10 分钟）的 95% CI 含 1 时报告「不可估计」（§2.3）。表注：95% CI of the reference OR from the same 2,000 paired bootstrap resamples（与 κ 的 CI 来自同一组重抽样）。", "",
    if (nrow(RS$E5)) mdt(RS$E5[, .(队列, 版本, `参照 OR（95% CI）` = ci3(参照OR, 参照OR_lo, 参照OR_hi), κ = m(ifelse(可估计, sprintf("%s (%s–%s)", f3(kappa), f3(lo), f3(hi)), "不可估计（参照 OR 的 CI 含 1）")))]) else "", "",
    "## E4：v1.1 每 10 分钟 OR 之比的换算（确定性变换，不是新的检验）", "", "30 分钟 = 每 10 分钟比值的 3 次方，60 分钟 = 6 次方（点估计与 CI 端点同样换算）。", "",
    mdt(E4[, .(队列, 版本, `30 分钟` = ci3(r30, r30_lo, r30_hi), `60 分钟` = ci3(r60, r60_lo, r60_hi))]), "",
    "## 节点敏感性分析：各版本按自身分位数放节点（规则同 R0）", "", "R0 的节点算法（Hmisc rcspline.eval，3 个节点）不能给出 3 个不同节点（警告或报错）的版本与起点报告 \"not estimable (the R0 knot algorithm could not give three distinct knots)\"，不手动放节点（§2.2）；只有参照和该版本全部起点都可估计时才报告起点平均的 OR 之比。", "",
    if (nrow(RS$KS)) mdt(RS$KS[, .(队列, 版本, c, 起点节点, 参照节点, `OR 之比（95% CI）` = ci3(ratio, lo, hi), bootstrap中拟合失败 = ifelse(is.na(失败), "—", as.character(失败)))]) else "")
  writeLines(md, out_md)
  if (!mask && !is.null(fig) && nrow(RS$E3g)) {
    fwrite(RS$E3g, csv)
    grDevices::png(fig, width = 1800, height = 900, res = 150); on.exit(grDevices::dev.off(), add = TRUE)
    cos <- unique(RS$E3g$队列); graphics::par(mfrow = c(1, length(cos)), mar = c(4, 4, 3, 1))
    for (co in cos) { d <- RS$E3g[队列 == co]; vs <- unique(d$版本); cols <- seq_along(vs) + 1
      graphics::plot(NA, xlim = range(GRID), ylim = range(c(d$lo, d$hi), na.rm = TRUE), xlab = "Minutes with MAP < 65 mmHg", ylab = "Difference in log OR, version − reference (relative to r = 15 min)", main = co)
      graphics::abline(h = 0, lty = 2, col = "grey50"); graphics::abline(v = R_E, lty = 3, col = "grey70")
      for (j in seq_along(vs)) { dj <- d[版本 == vs[j]]; graphics::polygon(c(dj$分钟, rev(dj$分钟)), c(dj$lo, rev(dj$hi)), col = grDevices::adjustcolor(cols[j], 0.15), border = NA)
        graphics::lines(dj$分钟, dj$差, col = cols[j], lwd = 2) }
      graphics::legend("topleft", vs, col = cols, lwd = 2, bty = "n") } }
  invisible(md)
}
