# ============================================================
# U26（2026-10-21 夜）：R0 复合结局（不含 AKI）、成分重叠、模型自由度与确认方案的 R0 参照值（post hoc；全部结果已知之后决定；不登记 OSF）
# 计划：protocol/U26_composite_reference_plan.md（tag u26-plan-r1）；实施说明：protocol/U26_implementation_notes.md
# 只在 R0（730 台）中；不碰确认人群与 VitalDB。结局定义与模型写法逐字沿用 U24（R/U24_clinical_impact.R）、U24b（H2c）、U24c（模型 2、4）
# 运行模式（U26_MODE；规则同 U12_lib.R::u12_mode）：permuted（默认，结局整体置换、结局相关数值打码 → output_safe/U26_dryrun.md）；
#   real：须同时设置 U_REAL_OUTCOME=YES_AFTER_OSF_V2，否则在读取任何数据之前「已拦截」→ output_safe/U26_results.md
# 计数：1–10 写 <11，0 写 0（作者 2026-10-21 的规则），合计公开的一组中只隐藏一格时互补隐藏。双次运行时另存全精度结果并写完成标记。不打印任何行级数据
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
MODE <- u12_mode("U26_MODE")                                                      # real 且口令不对 → 在读取任何数据之前停止（「已拦截」）
if (MODE == "simulated") stop("U26_composite.R 没有模拟模式")
source("R/U24_lib.R"); source("R/U24b_lib.R")
suppressPackageStartupMessages({ library(arrow); library(logistf) })
stopifnot(as.character(packageVersion("logistf")) == "1.26.1")
mask <- MODE == "permuted"; Z975 <- qnorm(0.975); SEED_PERM_M <- 20261030; KN <- c(1, 15, 73.9)
m <- function(x) if (mask) "▪" else x
f2 <- function(x) formatC(x, format = "f", digits = 2); f3 <- function(x) formatC(x, format = "f", digits = 3)
fp <- function(p) vapply(p, function(z) if (is.na(z)) "—" else if (z < 0.001) "<0.001" else f3(z), "")
orci <- function(b, se) sprintf("%s (%s–%s)", f2(exp(b)), f2(exp(b - Z975 * se)), f2(exp(b + Z975 * se)))
vc <- function(f) { W <- f$mu * (1 - f$mu); solve(crossprod(f$X, f$X * W)) }
rt <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) NULL else r }
must <- function(fun, ...) { r <- retry_call(fun, ...); if (is_retry_fail(r)) stop("数据步骤重试 3 次仍失败：", r$msg); r }
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
# 计数格式：0 → "0"；1–10 → "<11"；hide 为互补隐藏标记
c0 <- function(x, hide = FALSE) ifelse(hide & x >= MIN_CELL, "隐藏", ifelse(x == 0, "0", ifelse(x < MIN_CELL, "<11", format(x, big.mark = ",", trim = TRUE))))
comp_hide <- function(x) { h <- x > 0 & x < MIN_CELL; if (sum(h) == 1 && any(!h & x > 0)) { v <- which(!h & x > 0); h[v[which.min(x[v])]] <- TRUE }; h }
# ---------- 模型工具（R/U24_clinical_impact.R 第 39–47 行原文） ----------
thr_rule <- function(ev, n) { mn <- min(ev, n - ev); if (mn >= 50) "full" else if (mn >= 30) "firth" else "counts" }
basis <- function(x) Hmisc::rcspline.eval(x, knots = KN, inclx = TRUE)
fit_spl <- function(Z, x, y) { f <- fit_glm(cbind(Z, basis(x)), y, n_expo = 2); if (is.null(f)) return(NULL); f$k <- ncol(Z) + 1:2; f }
fit_lin <- function(Z, x, y) { f <- fit_glm(cbind(Z, x10 = x / 10), y); if (is.null(f)) return(NULL); k <- ncol(Z) + 1; V <- vc(f); list(b = unname(f$coef[k]), se = sqrt(V[k, k])) }
spl_p <- function(f) { if (is.null(f)) return(NA_real_); wd <- wald_chi2(f$coef[f$k], vc(f)[f$k, f$k]); unname(wd["p"]) }
Hfit <- function(d, y, covs = COV_FULL) { d <- droplevels(d); Z <- zmat(d, covs); yy <- d[[y]]; rule <- thr_rule(sum(yy), length(yy))
  out <- list(n = length(yy), ev = sum(yy), rule = rule, npar = ncol(Z) + 1L)
  if (rule != "full") return(out)
  out$l <- rt(fit_lin, Z, d$H1, yy); out$p_spl <- spl_p(rt(fit_spl, Z, d$H1, yy)); out }
# CH2（U24c 的 fitX 原文）：模型 a = I(≥15) + 协变量；模型 b = 分钟 ÷10 + I(≥15) + 协变量
fitX <- function(Z, X, y) { X <- as.matrix(X); colnames(X) <- paste0("e", seq_len(ncol(X)))
  f <- fit_glm(cbind(Z, X), y, n_expo = ncol(X)); if (is.null(f)) return(NULL)
  k <- ncol(Z) + seq_len(ncol(X)); V <- vc(f); list(b = unname(f$coef[k]), V = unname(V[k, k, drop = FALSE]), dev = f$dev, aic = f$aic) }
# Firth（U24b H2c 的写法）：logistf 默认 profile likelihood 的 CI 与 P；log OR 的标准误取 vcov
firth <- function(d, y, covs) { fd <- as.data.frame(d[, c(y, covs, "H1"), with = FALSE]); fd$x10 <- fd$H1 / 10
  ff <- rt(function() logistf(as.formula(paste(y, "~ x10 +", paste(covs, collapse = " + "))), data = fd)); if (is.null(ff)) return(NULL)
  list(b = unname(coef(ff)["x10"]), se = unname(sqrt(diag(vcov(ff)))[match("x10", names(coef(ff)))]), lo = unname(ff$ci.lower["x10"]), hi = unname(ff$ci.upper["x10"]),
       p = unname(ff$prob["x10"]), n = nrow(fd), ev = sum(fd[[y]]), npar = length(coef(ff))) }
RES <- list()

# ============================================================
# 数据：R0 730 台（U24b 的写法）
# ============================================================
dM <- pop_R0(TRUE)
ex <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), select = c("LOG_ID", "post_los", "death"), colClasses = list(character = "LOG_ID"))
dM <- merge(dM, ex, by = "LOG_ID")
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")
inf <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM", "DISCH_DISP"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
inf <- inf[LOG_ID %in% dM$LOG_ID][, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
dM <- merge(merge(dM, cand, by = "LOG_ID"), inf[, .(LOG_ID, in_or, out_or, DISCH_DISP)], by = "LOG_ID")
crM <- clean_cr(read_parquet(file.path(LOCAL_DIR, "u24_cr_mover.parquet"))); setnames(crM, "MRN", "key")
kM <- must(kdigo, dM[, .(LOG_ID, key = MRN, t_in = as.numeric(in_or), t_out = as.numeric(out_or))], crM)
dM <- merge(dM, kM[, .(LOG_ID, eval, aki2)], by = "LOG_ID")
rp <- as.data.table(read_parquet(file.path(LOCAL_DIR, "u24_reop_mover.parquet"))); rp[, keep2 := h2c_keep(rp)]
dM[, `:=`(reop = as.integer(LOG_ID %in% rp$LOG_ID), reop_major = as.integer(LOG_ID %in% rp[minor == FALSE]$LOG_ID), reop_c = as.integer(LOG_ID %in% rp[keep2 == TRUE]$LOG_ID))]
setorder(dM, LOG_ID); stopifnot(nrow(dM) == 730)
OB_M <- c("primary", "post_los", "death", "DISCH_DISP", "reop", "reop_major", "reop_c", "eval", "aki2")
if (mask) { set.seed(SEED_PERM_M); i <- sample.int(nrow(dM)); dM[, (OB_M) := lapply(.SD, function(z) z[i]), .SDcols = OB_M] }
dM[, `:=`(nh_plan = fifelse(death == 0 & !is.na(DISCH_DISP), as.integer(!grepl("Home", DISCH_DISP)), NA_integer_),
          nh_r0 = fifelse(death == 0 & !is.na(DISCH_DISP), as.integer(!grepl("^Home", DISCH_DISP)), NA_integer_))]
dM[, `:=`(aki2c = as.integer(aki2 %in% 1L), nhp = as.integer(nh_plan %in% 1L), nhr = as.integer(nh_r0 %in% 1L))]
dM[, `:=`(H4 = as.integer(death == 1 | reop == 1 | aki2c == 1 | nhp == 1), H4b_plan = as.integer(death == 1 | reop == 1 | nhp == 1),
          H4b_r0 = as.integer(death == 1 | reop == 1 | nhr == 1), H4c = as.integer(death == 1 | reop_c == 1 | nhr == 1))]
dM[, colorectal := as.integer(proc == "结直肠")]
dSp <- dM[death == 0 & !is.na(nh_plan)]; dSr <- dM[death == 0 & !is.na(nh_r0)]
CORE <- c("age", "asa3", "log_dur", "mis")

# ============================================================
# 1–2 H4、H4b、H4c（完整模型：线性每 10 分钟 + 样条整体 P）
# ============================================================
RES$comp <- list(H4 = Hfit(dM, "H4"), H4b_plan = Hfit(dM, "H4b_plan"), H4b_r0 = Hfit(dM, "H4b_r0"), H4c = Hfit(dM, "H4c"))
# ============================================================
# 3 重叠（只报计数）
# ============================================================
CMP <- c(death = "In-hospital death", reop = "Reoperation (primary definition)", reop_major = "Reoperation excluding minor procedures", reop_c = "Return to the OR (H2c)",
         nhp = "Non-home discharge (U24 plan definition)", nhr = "Non-home discharge (R0 classification)", aki2c = "AKI stage ≥2 (evaluable cases)")
X <- as.matrix(dM[, names(CMP), with = FALSE]); RES$pair <- crossprod(X)
SETS <- list(H4 = c("death", "reop", "aki2c", "nhp"), H4b_plan = c("death", "reop", "nhp"), H4b_r0 = c("death", "reop", "nhr"), H4c = c("death", "reop_c", "nhr"))
RES$sets <- lapply(SETS, function(s) { Y <- as.matrix(dM[, s, with = FALSE]); k <- rowSums(Y)
  list(dist = as.integer(table(factor(k, levels = 0:length(s)))), only = colSums(Y[k == 1, , drop = FALSE]), events = sum(k > 0)) })
# ============================================================
# 4 模型自由度
# ============================================================
h2c <- firth(dM, "reop_c", COV_FULL)
RES$df <- list(H2 = Hfit(dM, "reop"), H2s = Hfit(dM, "reop_major"), H3_plan = Hfit(dSp, "nh_plan"), H3_r0 = Hfit(dSr, "nh_r0"),
               red = list(n = nrow(dSr), ev = sum(dSr$nh_r0), npar = ncol(zmat(droplevels(dSr), c("age", "asa3", "colorectal", "mis"))) + 1L))
# ============================================================
# 5 CH2 的 R0 参照值（主要结局）
# ============================================================
ZM <- zmat(dM, COV_FULL); i15 <- as.integer(dM$H1 >= 15)
ma <- rt(fitX, ZM, cbind(i15), dM$primary); mb <- rt(fitX, ZM, cbind(dM$H1 / 10, i15), dM$primary)
RES$ch2 <- list(n = nrow(dM), ev = sum(dM$primary), a = ma, b = mb, lr = if (!is.null(ma) && !is.null(mb)) ma$dev - mb$dev else NA_real_)
# ============================================================
# 6 与确认方案调整集对应的 R0 参照值
# ============================================================
lin_ref <- function(d, y, covs) { d <- droplevels(d); Z <- zmat(d, covs); f <- rt(fit_lin, Z, d$H1, d[[y]]); list(n = nrow(d), ev = sum(d[[y]]), npar = ncol(Z) + 1L, l = f) }
RES$ref <- list(primary = lin_ref(dM, "primary", COV_FULL), nh_full = lin_ref(dSr, "nh_r0", COV_FULL), nh_core = lin_ref(dSr, "nh_r0", CORE),
                h2c_full = h2c, h2c_core = firth(dM, "reop_c", CORE), h4c_full = lin_ref(dM, "H4c", COV_FULL), h4c_core = lin_ref(dM, "H4c", CORE))
# 真实模式：参照核对（实施说明第 5 条；不符即停止）
chk <- c(primary = if (is.null(RES$ref$primary$l)) "拟合失败" else orci(RES$ref$primary$l$b, RES$ref$primary$l$se),
         H4 = if (is.null(RES$comp$H4$l)) "拟合失败" else orci(RES$comp$H4$l$b, RES$comp$H4$l$se),
         nh_r0 = if (is.null(RES$ref$nh_full$l)) "拟合失败" else orci(RES$ref$nh_full$l$b, RES$ref$nh_full$l$se),
         h2c = if (is.null(h2c)) "拟合失败" else sprintf("%s (%s–%s)", f2(exp(h2c$b)), f2(exp(h2c$lo)), f2(exp(h2c$hi))))
REF <- c(primary = "1.10 (1.04–1.17)", H4 = "1.08 (1.02–1.14)", nh_r0 = "1.12 (1.05–1.20)", h2c = "1.14 (1.04–1.23)")
if (!mask && !identical(unname(chk), unname(REF))) stop("参照核对不符：", paste(names(chk), chk, sep = " = ", collapse = "；"))
RES$chk <- chk
u14_save(RES, "U26_results")

# ============================================================
# 报告
# ============================================================
lin_txt <- function(l) if (is.null(l)) "拟合失败" else m(orci(l$b, l$se))
out <- c(if (mask) "# U26 R0 复合结局、成分重叠、自由度与参照值：置换结局试跑（结局相关数值全部打码）" else "# U26 R0 复合结局、成分重叠、自由度与确认方案的 R0 参照值：结果（真实结局；post hoc）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U26_composite.R`（U26_MODE=", MODE, "）　　计划：tag u26-plan-r1"), "",
  "**事后分析（post hoc）**：R0 的结局早已分析过；本批在全部结果已知之后决定，不登记 OSF，不做多重比较校正，不论结果如何全部报告。只在 R0（730 台）中，不碰确认人群与 VitalDB。计数 1–10 写 <11，0 写 0。",
  sprintf("参照核对（真实模式下不符即停止）：主要结局 %s；H4 %s；非回家出院（R0 归类）%s；H2c %s。", m(chk[["primary"]]), m(chk[["H4"]]), m(chk[["nh_r0"]]), m(chk[["h2c"]])), "",
  "## 1–2 Composite outcomes without AKI (H4b) and the confirmation-protocol definition O4 (H4c)", "",
  "All four use the full R0 model (COV_FULL), linear per 10 minutes (Wald CI) and the restricted cubic spline (knots 1, 15, 73.9; overall Wald P, 2 df), exactly as U24 H4. H4b differs from H4 only by omitting AKI stage ≥2. **H4c is a different definition (death, return to the OR as defined in U24b H2c, non-home discharge by the R0 classification), not a sensitivity analysis of H4.**", "",
  mdt(rbindlist(lapply(names(RES$comp), function(k) { r <- RES$comp[[k]]
    data.table(Outcome = c(H4 = "H4 (U24): death, reoperation, AKI stage ≥2, non-home discharge (plan definition)", H4b_plan = "H4b: death, reoperation, non-home discharge (plan definition)",
                           H4b_r0 = "H4b: death, reoperation, non-home discharge (R0 classification)", H4c = "H4c (other definition, O4): death, return to the OR (H2c), non-home discharge (R0 classification)")[[k]],
               n = fmt_n(r$n), Events = m(c0(r$ev)), `Change vs H4` = if (k %in% c("H4b_plan", "H4b_r0", "H4c")) m(sprintf("%+d", r$ev - RES$comp$H4$ev)) else "—",
               `OR per 10 min (95% CI)` = lin_txt(r$l), `Spline overall P` = m(fp(r$p_spl))) }))), "",
  "H4b (plan definition) minus H4 = minus the patients whose only component was AKI stage ≥2 (see the unique contributions below).", "",
  "## 3 Overlap of the components (counts only)", "",
  "**Pairwise: number of patients with both components (diagonal: patients with the component)**. Non-home discharge is defined among survivors; AKI stage ≥2 among evaluable cases (other cases count as not having it).", "",
  mdt({ P <- RES$pair; tb <- data.table(Component = unname(CMP)); for (j in seq_along(CMP)) set(tb, j = names(CMP)[j], value = vapply(P[, j], function(x) m(c0(x)), "")); setnames(tb, c("Component", unname(CMP))); tb }), "")
for (k in names(SETS)) { s <- RES$sets[[k]]; lab <- c(H4 = "H4", H4b_plan = "H4b (plan definition)", H4b_r0 = "H4b (R0 classification)", H4c = "H4c")[[k]]
  hd <- comp_hide(s$dist); ho <- comp_hide(s$only)
  # 2026-10-21（冻结后、只改报告的隐藏方式，不改任何数值）：「1 个成分」的人数 = 各「只有这一个成分」之和。前者被隐藏时，后者至少再隐藏两格，
  #   否则可由后者相加还原前者，再由事件总数推出被隐藏的「2 个成分」
  while (hd[2] && sum(ho) < 2 && any(!ho & s$only > 0)) { v <- which(!ho & s$only > 0); ho[v[which.min(s$only[v])]] <- TRUE }
  out <- c(out, sprintf("**%s: number of components per patient and unique contributions** (events %s)", lab, m(c0(s$events))), "",
           mdt(data.table(`Number of components` = as.character(0:length(SETS[[k]])), Patients = vapply(seq_along(s$dist), function(i) m(c0(s$dist[i], hd[i])), ""))), "",
           mdt(data.table(`Only this component` = unname(CMP[SETS[[k]]]), Patients = vapply(seq_along(s$only), function(i) m(c0(s$only[i], ho[i])), ""))), "") }
dfrow <- function(lab, r, spline = TRUE) { d <- r$npar - 1L
  data.table(Model = lab, n = fmt_n(r$n), Events = m(c0(r$ev)), `Parameters (incl. intercept)` = r$npar, `df (excl. intercept)` = d, `Events / df` = m(sprintf("%.1f", r$ev / d)),
             `With spline: df` = if (spline) d + 1L else "—", `Events / df (spline)` = if (spline) m(sprintf("%.1f", r$ev / (d + 1L))) else "—") }
out <- c(out, "## 4 Model degrees of freedom (full models; linear exposure)", "",
  "Parameters = columns of the design matrix including the intercept and the exposure; df excludes the intercept; Events / df uses the df without the intercept. The spline model adds one parameter.", "",
  mdt(rbind(dfrow("H2: reoperation (primary definition)", RES$df$H2), dfrow("H2 sensitivity: reoperation excluding minor procedures", RES$df$H2s),
            dfrow("H2c: return to the OR (Firth; linear only)", list(n = h2c$n %||% nrow(dM), ev = h2c$ev %||% sum(dM$reop_c), npar = h2c$npar %||% (ncol(ZM) + 1L)), FALSE),
            dfrow("H3: non-home discharge (plan definition; survivors)", RES$df$H3_plan), dfrow("H3: non-home discharge (R0 classification; survivors)", RES$df$H3_r0),
            dfrow("H4", RES$comp$H4), dfrow("H4b (plan definition)", RES$comp$H4b_plan), dfrow("H4b (R0 classification)", RES$comp$H4b_r0), dfrow("H4c", RES$comp$H4c),
            dfrow("R0 pre-specified reduced model for non-home discharge (exposure, age, ASA, colorectal vs other, approach; 05_main_analysis.R line 432)", RES$df$red, FALSE))), "")
ch <- RES$ch2
out <- c(out, "## 5 CH2 reference value in R0 (primary outcome, full R0 model)", "",
  "Model a: I(cumulative minutes ≥15) + COV_FULL; model b: model a + cumulative minutes per 10 (the U24c model 4). Likelihood ratio = deviance(a) − deviance(b), 1 df.", "",
  if (is.null(ch$b) || is.null(ch$a)) "拟合失败" else c(
    mdt(data.table(n = fmt_n(ch$n), Events = m(c0(ch$ev)), `Model b: OR per 10 min (95% CI)` = m(orci(ch$b$b[1], sqrt(ch$b$V[1, 1]))),
                   `SE of log OR (per 10 min)` = m(sprintf("%.4f", sqrt(ch$b$V[1, 1]))), `Wald P` = m(fp(2 * pnorm(-abs(ch$b$b[1] / sqrt(ch$b$V[1, 1]))))),
                   `LR χ² (b vs a, 1 df)` = m(f2(ch$lr)), `LR P` = m(fp(pchisq(ch$lr, 1, lower.tail = FALSE))))), "",
    if (!mask) sprintf("Expected from Supplementary Table S21a model 4: OR 1.12 (1.04–1.20), P = 0.001, likelihood ratio χ² about 11.2. Reproduced: %s.",
                       if (orci(ch$b$b[1], sqrt(ch$b$V[1, 1])) == "1.12 (1.04–1.20)" && fp(2 * pnorm(-abs(ch$b$b[1] / sqrt(ch$b$V[1, 1])))) %in% c("0.001", "<0.001") && abs(ch$lr - 11.2) < 0.05) "yes" else "**no — see the values above**") else ""), "")
refrow <- function(lab, r, firth_fit = FALSE) { if (firth_fit) { if (is.null(r)) return(data.table(Model = lab, n = "—", Events = "—", `OR per 10 min (95% CI)` = "拟合失败", `SE of log OR` = "—", P = "—", `CI method` = "profile likelihood"))
    return(data.table(Model = lab, n = fmt_n(r$n), Events = m(c0(r$ev)), `OR per 10 min (95% CI)` = m(sprintf("%s (%s–%s)", f2(exp(r$b)), f2(exp(r$lo)), f2(exp(r$hi)))),
                      `SE of log OR` = m(sprintf("%.4f", r$se)), P = m(fp(r$p)), `CI method` = "profile likelihood (Firth)")) }
  l <- r$l; data.table(Model = lab, n = fmt_n(r$n), Events = m(c0(r$ev)), `OR per 10 min (95% CI)` = lin_txt(l), `SE of log OR` = if (is.null(l)) "—" else m(sprintf("%.4f", l$se)),
                       P = if (is.null(l)) "—" else m(fp(2 * pnorm(-abs(l$b / l$se)))), `CI method` = "Wald") }
out <- c(out, "## 6 R0 reference values for the confirmation-protocol adjustment sets", "",
  "Full set = the R0 full model (COV_FULL: age, sex, ASA in three classes, procedure group, approach, log case duration, hypertension, diabetes, chronic kidney disease, anaemia). Core-set analogue = exposure, age (linear), ASA (1–2 / 3 / 4–5), log case duration and approach; the four broad procedure categories are constant in R0 (all gastrointestinal) and are not included.", "",
  mdt(rbind(refrow("Primary outcome: R0 main analysis, linear full model", RES$ref$primary),
            refrow("Non-home discharge (R0 classification; survivors): (i) full model (U24 H3, R0 classification)", RES$ref$nh_full),
            refrow("Non-home discharge (R0 classification; survivors): (ii) core-set analogue", RES$ref$nh_core),
            refrow("Return to the OR (H2c): (i) U24b H2c model (full set)", RES$ref$h2c_full, TRUE), refrow("Return to the OR (H2c): (ii) core-set analogue", RES$ref$h2c_core, TRUE),
            refrow("H4c: full model", RES$ref$h4c_full), refrow("H4c: core-set analogue", RES$ref$h4c_core))), "",
  "## 7 Not done", "", "No new cut-points, subgroups or outcomes (plan item 7).")
writeLines(out, file.path(OUT_DIR, if (mask) "U26_dryrun.md" else "U26_results.md"), useBytes = TRUE)
d14 <- Sys.getenv("U14_RESULT_DIR"); if (nzchar(d14)) { dir.create(d14, showWarnings = FALSE, recursive = TRUE); writeLines("done", file.path(d14, "U26_done_1.flag")) }
message("完成（", MODE, "）")
