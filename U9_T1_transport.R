# ============================================================
# v2.1 第一批 T1：阈值可迁移性（2026-10-11，U 模块真实结果已知后，事后分析；只用暴露数据，不涉及结局）
# 人群：模块 A 的两个人群（构建人数：MOVER 320 例，参照 R1；VitalDB 745 例，参照 R-hi）
# 暴露：MAP<65 累计分钟，各版本在自身观察时间上计算（与模块 A 关联分析所用的暴露相同；U5 已保存的逐例指标）
# 问题：参照「X ≥ t」（t = 5、10、15、30、60 分钟）能否由版本 D1–D4 的某个阈值「W ≥ c」重现
# 换算规则（在推导样本中确定、锁定后用于验证样本）：①等百分位映射；②与参照 κ 最高的版本阈值；另列「不换算（c = t）」作参考，不判定
# 验证：跨队列（MOVER 推导 → VitalDB 验证；反之）；队列内（按患者随机 50/50，种子 20261009，前一半推导、后一半验证）
# 起点：每个起点分别推导与验证，指标取各起点的平均；bootstrap（验证样本患者层面 2,000 次，种子 20261009，规则固定）
#   的每次重抽样同样取起点平均，CI 为百分位法
# 判定（deviations.md 2026-10-11 事先写定）：见 U9_tools.R 的 transport_verdict()
# 输出：output_safe/U9_T1_transport.md、output_safe/U9_tables/U9_T1_transport.csv、U9_T1_by_proc.csv
# ============================================================
source("config.R")
source("U9_tools.R")
options(width = 220)
SEED <- 20261009; B <- 2000; TS <- c(5, 10, 15, 30, 60); VERS <- c("D1", "D2", "D3", "D4")
MET <- c("sens", "spec", "ppv", "npv", "kappa", "mis", "prev_diff")
LABM <- c(sens = "灵敏度", spec = "特异度", ppv = "PPV", npv = "NPV", kappa = "κ", mis = "错分比例", prev_diff = "患病率差（版本 − 参照）")

load_cohort <- function(cohort) {
  if (cohort == "MOVER") {
    met <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds"))$metrics; ref <- "R1"
    pg <- fread(file.path(LOCAL_DIR, "analysis_data.csv"), colClasses = list(character = "LOG_ID"), select = c("LOG_ID", "proc_group"))
    pg <- pg[, .(LOG_ID, proc = proc_group)]
  } else {
    met <- readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds"))$metrics; ref <- "Rhi"
    pg <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main", .(LOG_ID = as.character(caseid), proc = grp)]
  }
  ids <- sort(met[version == ref & phase == 0]$LOG_ID)
  X <- met[version == ref & phase == 0][match(ids, LOG_ID)]$min_below
  W <- lapply(setNames(VERS, VERS), function(v) { ph <- sort(unique(met[version == v]$phase))
    sapply(setNames(ph, ph), function(p) met[version == v & phase == p][match(ids, LOG_ID)]$min_below) })
  stopifnot(!anyNA(X), all(vapply(W, function(m) !anyNA(m), logical(1))))
  list(cohort = cohort, ids = ids, X = X, W = W, proc = pg[match(ids, LOG_ID)]$proc, n = length(ids))
}
CM <- load_cohort("MOVER"); CV <- load_cohort("VitalDB")
stopifnot(CM$n == 320, CV$n == 745)
sub_cohort <- function(C, keep) list(cohort = C$cohort, ids = C$ids[keep], X = C$X[keep], W = lapply(C$W, function(m) m[keep, , drop = FALSE]),
                                     proc = C$proc[keep], n = sum(keep))
split_half <- function(C) { set.seed(SEED); d <- sort(sample.int(C$n, floor(C$n / 2))); k <- seq_len(C$n) %in% d
  list(der = sub_cohort(C, k), val = sub_cohort(C, !k)) }
SM <- split_half(CM); SV <- split_half(CV)
SETTINGS <- list(
  list(lab = "跨队列：MOVER 推导 → VitalDB 验证", der = CM, val = CV),
  list(lab = "跨队列：VitalDB 推导 → MOVER 验证", der = CV, val = CM),
  list(lab = "队列内：MOVER 50/50", der = SM$der, val = SM$val),
  list(lab = "队列内：VitalDB 50/50", der = SV$der, val = SV$val))
RULES <- list(eqpct = rule_eqpct, kappa = rule_kappa, none = function(X, W, t) t)
RLAB <- c(eqpct = "①等百分位映射", kappa = "②κ 最高", none = "参考：不换算（c = t）")

# 小格子（只对 MOVER 验证样本）：比例的分子或其补数（各起点平均计数）<11 时隐藏
num_den <- list(sens = c("tp", "fn"), spec = c("tn", "fp"), ppv = c("tp", "fp"), npv = c("tn", "fn"), mis = c("mis_n", "ok_n"))
fmt3 <- function(x) ifelse(is.na(x), "NA", sprintf("%.3f", x))

run_setting <- function(S) {
  der <- S$der; val <- S$val; nv <- val$n
  set.seed(SEED); idx <- matrix(sample.int(nv, nv * B, replace = TRUE), nv, B)
  Wb <- apply(idx, 2, tabulate, nbins = nv)                                     # nv × B：每次重抽样中各患者的次数
  out <- list()
  for (v in VERS) for (t in TS) for (rn in names(RULES)) {
    phs <- colnames(der$W[[v]])
    per <- lapply(phs, function(p) {
      c_p <- RULES[[rn]](der$X, der$W[[v]][, p], t)
      r <- val$X >= t; w <- val$W[[v]][, p] >= c_p
      I <- cbind(tp = r & w, fn = r & !w, fp = !r & w, tn = !r & !w) * 1
      cnt <- colSums(I); bt <- crossprod(I, Wb)                                   # 4 × B
      list(c = c_p, pt = drop(agree_from_counts(cnt["tp"], cnt["fn"], cnt["fp"], cnt["tn"])), cnt = cnt,
           bt = agree_from_counts(bt["tp", ], bt["fn", ], bt["fp", ], bt["tn", ]))
    })
    pt <- colMeans(do.call(rbind, lapply(per, `[[`, "pt")), na.rm = TRUE)
    btm <- Reduce(`+`, lapply(per, function(z) { m <- z$bt; m[is.na(m)] <- 0; m })) /
           Reduce(`+`, lapply(per, function(z) (!is.na(z$bt)) * 1))               # 起点平均（只平均可计算的起点）
    ci <- apply(btm, 2, quantile, c(.025, .975), na.rm = TRUE, names = FALSE)
    cnt <- colMeans(do.call(rbind, lapply(per, `[[`, "cnt")))
    cnt <- c(cnt, mis_n = unname(cnt["fn"] + cnt["fp"]), ok_n = unname(cnt["tp"] + cnt["tn"]))
    hide <- setNames(rep(FALSE, length(MET)), MET)
    if (val$cohort == "MOVER") for (k in names(num_den)) hide[k] <- min(cnt[num_den[[k]]]) < MIN_CELL
    cs <- vapply(per, `[[`, numeric(1), "c")
    out[[length(out) + 1]] <- data.table(设置 = S$lab, 验证队列 = val$cohort, 验证人数 = val$n, 版本 = v, t = t, 规则 = RLAB[[rn]],
      版本阈值_各起点 = paste(ifelse(is.finite(cs), sprintf("%.1f", cs), "∞"), collapse = " / "),
      参照阳性_起点平均 = if (val$cohort == "MOVER" && (cnt["tp"] + cnt["fn"] < MIN_CELL)) "<11" else sprintf("%.0f", cnt["tp"] + cnt["fn"]),
      t(setNames(sapply(MET, function(k) if (hide[k]) "隐藏（<11）" else sprintf("%s (%s–%s)", fmt3(pt[k]), fmt3(ci[1, k]), fmt3(ci[2, k]))), LABM[MET])),
      判定 = if (rn == "none") "（参考，不判定）" else transport_verdict(pt["kappa"], pt["sens"], pt["spec"]),
      kappa_pt = pt["kappa"], sens_pt = pt["sens"], spec_pt = pt["spec"])
  }
  rbindlist(out)
}
RES <- rbindlist(lapply(SETTINGS, run_setting))
fwrite(RES[, !c("kappa_pt", "sens_pt", "spec_pt")], file.path(U9_DIR, "U9_T1_transport.csv"))

# ---------- 5a. 零值堆积：参照 >0 而版本 = 0 的比例，按参照暴露分层（全体构建人群；起点平均） ----------
STR <- list(`>0 且 <5` = c(0, 5), `5 至 <15` = c(5, 15), `15 至 <30` = c(15, 30), `≥30` = c(30, Inf), `全部 >0` = c(0, Inf))
zero_pile <- function(C) rbindlist(lapply(VERS, function(v) {
  data.table(队列 = C$cohort, 版本 = v, t(sapply(names(STR), function(s) {
    lo <- STR[[s]][1]; hi <- STR[[s]][2]; inS <- C$X > lo & C$X < hi & (lo > 0 | C$X > 0); if (lo > 0) inS <- C$X >= lo & C$X < hi
    n <- sum(inS); z <- mean(colSums(C$W[[v]][inS, , drop = FALSE] == 0))     # 各起点「版本 = 0」人数的平均
    if (C$cohort == "MOVER" && n < MIN_CELL) "n <11" else if (C$cohort == "MOVER" && min(z, n - z) < MIN_CELL) sprintf("隐藏（n = %d）", n)
    else sprintf("%.1f%%（n = %d）", 100 * z / n, n) })))
}))
ZP <- rbind(zero_pile(CM), zero_pile(CV))

# ---------- 5b. 按术式组：跨队列锁定的规则（由另一队列全体推导）用于本队列，各组的 κ（起点平均，点估计） ----------
by_proc <- function(der, val) rbindlist(lapply(VERS, function(v) rbindlist(lapply(TS, function(t) rbindlist(lapply(c("eqpct", "kappa"), function(rn) {
  phs <- colnames(der$W[[v]]); cs <- vapply(phs, function(p) RULES[[rn]](der$X, der$W[[v]][, p], t), numeric(1))
  grp <- sort(unique(val$proc))
  data.table(验证队列 = val$cohort, 版本 = v, t = t, 规则 = RLAB[[rn]], t(sapply(setNames(grp, grp), function(g) {
    k <- val$proc == g; n <- sum(k)
    if (val$cohort == "MOVER" && n < MIN_CELL) return("n <11")
    kp <- mean(vapply(seq_along(phs), function(i) kappa_only(val$X[k] >= t, val$W[[v]][k, i] >= cs[i]), numeric(1)), na.rm = TRUE)
    sprintf("%s（n = %d）", fmt3(kp), n) })))
}))))))
BP <- rbind(by_proc(CV, CM), by_proc(CM, CV), fill = TRUE)
fwrite(BP, file.path(U9_DIR, "U9_T1_by_proc.csv"))

# ---------- 报告 ----------
mdt <- function(dt) { cols <- names(dt); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                                           apply(dt, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
VS <- RES[规则 != RLAB[["none"]], .N, by = .(设置, 规则, 判定)][order(设置, 规则, 判定)]
VT <- dcast(RES[规则 != RLAB[["none"]]], 设置 + 规则 + 版本 ~ t, value.var = "判定")
setnames(VT, as.character(TS), paste0("t = ", TS))
show_cols <- c("设置", "版本", "t", "规则", "版本阈值_各起点", "参照阳性_起点平均", unname(LABM[MET]), "判定")
md <- c("# U9 T1：阈值可迁移性（v2.1 第一批；事后分析，只用暴露数据）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U9_T1_transport.R`（共用函数 `U9_tools.R`）"), "",
  "**问题**：只有某种降级记录（D1–D4）的数据中，能否找到一个版本阈值 c，使「版本 ≥ c 分钟」重现参照记录下的「≥ t 分钟」分类。",
  "暴露为 MAP<65 累计分钟，各版本在自身观察时间上计算（即模块 A 关联分析所用的暴露）。参照：MOVER 为 R1（flowsheet 每分钟有创 MAP），VitalDB 为 R-hi（原始约 2 秒 ART_MBP）。", "",
  "**人群**：模块 A 构建人群，MOVER 320 例、VitalDB 745 例。队列内验证按患者随机 50/50（种子 20261009）：MOVER 推导 160 / 验证 160，VitalDB 推导 372 / 验证 373。", "",
  "**换算规则**（在推导样本中确定，锁定后用于验证样本）：", "",
  "- ①等百分位映射：取 c 使推导样本中「版本 ≥ c」的比例最接近「参照 ≥ t」的比例；",
  "- ②κ 最高：取 c 使推导样本中两种分类的 Cohen κ 最大；",
  "- 两者的候选 c 都是推导样本中版本暴露的全部不同取值（另加「全部判阴」）；并列时取最接近 t 者，距离相同取较小者；",
  "- 另列「不换算（c = t）」作参考，不判定。", "",
  "**起点**：每个起点（D1 为 0–2 分钟，D2–D4 为 0–4 分钟）分别推导与验证，指标取起点平均；「版本阈值_各起点」列出各起点锁定的 c。bootstrap 在验证样本中按患者重抽样 2,000 次（规则固定不重新推导），每次同样取起点平均，95% CI 为百分位法。", "",
  "**判定标准**（运行前写入 deviations.md，按验证样本的起点平均点估计）：κ ≥ 0.80 且灵敏度、特异度都 ≥ 0.90 →「可迁移」；0.60 ≤ κ < 0.80，或 κ ≥ 0.80 但灵敏度或特异度 < 0.90 →「部分可迁移」；κ < 0.60 →「不可迁移」。CI 只作报告，不参与判定。", "",
  "**小格子**：验证样本为 MOVER 时，比例的分子或其补数（起点平均计数）<11 则显示「隐藏（<11）」，判定仍按点估计给出；VitalDB 报告实际数值。", "",
  "## 1. 判定汇总", "", "### 1.1 各设置、各规则的判定个数（4 个版本 × 5 个阈值 = 20 个组合）", "", mdt(VS), "",
  "### 1.2 逐个组合的判定", "", mdt(VT), "",
  "## 2. 验证样本中的一致性指标（起点平均，95% CI）", "",
  "患病率差 = 验证样本中「版本阳性」比例 − 「参照阳性」比例；错分比例 = 两种分类不一致的比例。", "")
for (s in unique(RES$设置)) md <- c(md, paste0("### ", s), "", mdt(RES[设置 == s, ..show_cols][, 设置 := NULL]), "")
md <- c(md, "## 3. 零值堆积：参照 >0 而版本 = 0 的比例（全体构建人群，起点平均）", "",
  "按参照暴露分层；百分比 = 各起点中「版本为 0」人数的平均 ÷ 该层人数。MOVER 层内人数 <11 或分子 / 补数 <11 时隐藏。", "", mdt(ZP), "",
  "## 4. 按术式组的 κ（跨队列锁定的规则用于本队列；起点平均，点估计）", "",
  "规则由另一个队列的全体推导并锁定。正文只列 t = 15 与 t = 30；全部阈值见 `output_safe/U9_tables/U9_T1_by_proc.csv`。MOVER 组内人数 <11 时不报告。", "",
  mdt(BP[t %in% c(15, 30)]), "",
  "## 5. 说明", "",
  "- 本分析在 U 模块真实结果已知后、根据外部评审新增（deviations.md 2026-10-11），只用暴露数据，没有使用结局。",
  "- 两个队列的参照不同（MOVER 的参照本身已是每分钟一次的记录），跨队列验证同时包含「人群不同」与「参照分辨率不同」两种差异。",
  "- 阈值 60 分钟时参照阳性很少，κ 与阳性预测值的 CI 较宽。")
writeLines(md, file.path(OUT_DIR, "U9_T1_transport.md"))
message("完成：output_safe/U9_T1_transport.md")
