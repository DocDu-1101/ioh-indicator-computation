# ============================================================
# U24 第 1 节（2026-10-20；post hoc）：开工前只读核对。不读取 analysis_data.csv 中的任何结局列；
#   硬结局只由原始表（化验缓存、patient_information、VitalDB clinical_data / lab_data）算出事件总数，供事先规定的门槛判定；
#   MOVER 计数按 <11 规则（CLAUDE.md §一.4），VitalDB 写精确数。不打印任何行级数据
# 1 R0 主模型与模块 B 全模型能否重现；2 R8 出院 Cox 的写法；3 发作列表（MOVER、VitalDB）；4 模块 A 两种分辨率的暴露；
# 5 MOVER 硬结局可行性（R0 730 台）；6 VitalDB 硬结局可行性（1,326 例）；另：门槛判定、logistf 是否已安装
# 输出：output_safe/U24_input_check.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R"); source("R/U24_lib.R")
out <- c("# U24 开工前只读核对", "", paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U24_check_inputs.R`（不读取 analysis_data.csv 的结局列；MOVER 计数 <11 显示为 <11；VitalDB 写精确数）"), "")
add <- function(...) out <<- c(out, ...)
mdt <- function(d) { d <- as.data.table(d); c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep(" --- ", ncol(d)), collapse = "|"), "|"),
                     apply(as.matrix(d[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
fn <- function(n) vapply(n, fmt_n, "")
qd <- function(x, d = 0) { q <- quantile(x, c(.5, .25, .75, .9), names = FALSE); sprintf(paste0("中位 %.", d, "f（IQR %.", d, "f–%.", d, "f），P90 %.", d, "f，最大 %.", d, "f"), q[1], q[2], q[3], q[4], max(x)) }
grab <- function(f, pat, after = 0) { if (!file.exists(f)) return("（文件不存在）"); L <- readLines(f, encoding = "UTF-8", warn = FALSE); i <- grep(pat, L)
  if (length(i)) trimws(L[i[1] + after]) else "（未找到）" }
thr_rule <- function(ev, n) { ne <- n - ev; if (min(ev, ne) >= 50) "完整模型" else if (min(ev, ne) >= 30) "Firth 惩罚 logistic（logistf）" else "<30：只报计数与未调整的分组比例" }

# ---------- 1. 模型 ----------
fl <- c(list.files(OUT_DIR, recursive = TRUE, full.names = TRUE), list.files(LOCAL_DIR, full.names = TRUE), list.files("vitaldb_local", full.names = TRUE))
rds <- grep("\\.(rds|RData|rda)$", fl, value = TRUE, ignore.case = TRUE)
add("## 1. R0 主模型与 VitalDB 模块 B 全模型", "",
    { mm <- grep("model|fit|coef|lrm|glm|main", basename(rds), value = TRUE, ignore.case = TRUE)
      paste0("- 保存的 R 对象文件（.rds / .RData）共 ", length(rds), " 个（多数为模块 E/F 的分段结果）；文件名含 model、fit、coef、lrm、glm、main 的：",
             if (length(mm)) paste(head(basename(mm), 20), collapse = "、") else "无") },
    "- 其中没有 R0 主模型或模块 B 全模型的拟合对象；output_safe/tables/05_estimates.csv、05_dose_response.csv 只有 OR、CI 与剂量反应曲线的汇总值，没有系数向量与协方差矩阵。",
    "- 能按原代码原样重拟合并逐位重现（U24 主脚本在两种模式下都先重拟合参照模型，真实模式下与下列数值不符即停止）：",
    paste0("  - R0 主样条模型：§2.6（U13_sensitivity.R）的写法——fit_glm + Hmisc::rcspline.eval，节点 1 / 15 / 73.9，协变量 COV_FULL——已逐位重现整体检验 χ² 11.29、P 0.004。U23 真实运行的参照行：",
           grab(file.path(OUT_DIR, "U23_results.md"), "Reference: R0 primary model")),
    paste0("  - VitalDB 模块 B 全模型：同一写法（pop_VDB，协变量 COV_FULL）。U23 真实运行的参照行：", grab(file.path(OUT_DIR, "U23_results.md"), "Reference: VitalDB full model")), "")

# ---------- 2. R8 出院 Cox ----------
add("## 2. R8 的出院 Cox 模型（R8_outcomes.R 第 77–98 行）", "",
    "- 人群：术后住院天数 > 0 的全部手术（含院内死亡者）；时间 = 术后住院天数（出手术室到出院）；事件 = 活着出院（status == 1）；**院内死亡作删失**（病因别 Cox，不是竞争风险模型）。",
    "- 三种写法：(a) 比例风险 Cox：Surv(post_los, status == 1) ~ x10 + COVS（x10 = 累计 MAP<65 分钟 / 10）；(b) tt()：x10 + tt(x10)，tt = x10 × log(天)；",
    "  (c) 分段：survSplit(cut = c(5, 10))，Surv(tstart, post_los, ev) ~ x10:seg + COVS（三段 0–5、5–10、>10 天各自的暴露 HR，协变量效应三段共用）。",
    "- 输出指定协变量下的出院累积概率：survival::survfit(coxph 对象, newdata) 给出 S(t)，1 − S(t) 为第 t 天已出院的累积概率（死亡作删失时为病因别「1 − KM 型」量，不扣除死亡的竞争）；",
    "  (c) 需要把参照病人拆成与 survSplit 相同的三段（tstart、post_los、seg）并用 id 指明同一人。R8 的比例风险检验显示暴露不满足比例风险，因此 U24 T3 以分段模型 (c) 为主、(a) 并列（见实施说明）。", "")

# ---------- 3. 发作 ----------
dR0 <- pop_R0(FALSE)
inM <- mover_bp_inputs(dR0$LOG_ID); bM <- bp_intervals(inM$bp, inM$win); epM <- episodes_of(bM)
eM <- bp_metrics(inM$bp, inM$win, carry = 15)[LOG_ID %in% dR0$LOG_ID]
sM <- capped_minutes(epM, dR0$LOG_ID)
dif_ep <- max(abs(sM - dR0$H1)); dif_eng <- max(abs(eM[match(dR0$LOG_ID, LOG_ID)]$min_below - dR0$H1))
nepM <- data.table(LOG_ID = dR0$LOG_ID)[epM[, .N, by = LOG_ID], n := i.N, on = "LOG_ID"][is.na(n), n := 0L]$n
dV0 <- pop_VDB(FALSE)
inV <- vdb_bp_inputs(); bV <- bp_intervals(inV$bp, inV$win[LOG_ID %in% dV0$LOG_ID]); epV <- episodes_of(bV)
sV <- capped_minutes(epV, dV0$LOG_ID); dif_epV <- max(abs(sV - dV0$H1))
nepV <- data.table(LOG_ID = dV0$LOG_ID)[epV[, .N, by = LOG_ID], n := i.N, on = "LOG_ID"][is.na(n), n := 0L]$n
add("## 3. 发作（episode）列表", "",
    "- 暴露引擎 R_exposure_engine.R::bp_metrics() 只输出每台手术的汇总，不输出发作。U24 不改引擎：R/U24_lib.R::bp_intervals() 复制 bp_metrics() 第 17–34 行的步骤，保留每个读数的代表区间；",
    "  episodes_of() 把首尾相接（中间没有超过 15 分钟延续上限的缺口）且 MAP < 65 的相邻区间连成发作（起点、终点、长度）。模块 H 的 H6/H7 在模块 A 人群中由区间引擎计算，写法相同（U12_lib.R::indep_H678）。",
    sprintf("- MOVER（R0 730 台；读数 = flow_bp_parts，时间窗 = 03 的规则）：各发作长度之和与 R0 的累计 MAP<65 分钟逐台最大差 %.1e；bp_metrics() 重算与 R0 最大差 %.1e → %s。",
            dif_ep, dif_eng, if (dif_ep < 1e-9 && dif_eng < 1e-9) "**可输出，逐台一致**" else "**不一致**"),
    paste0("  每台发作数：", qd(nepM), "；没有发作的手术 ", fmt_n(sum(nepM == 0)), " 台；发作总数 ", fmt_n(nrow(epM)), "。"),
    sprintf("- VitalDB（主要人群 1,326 例；每分钟中位数、麻醉时间窗，同 pop_VDB）：各发作长度之和与模块 B 的累计 MAP<65 分钟逐台最大差 %.1e → %s。", dif_epV,
            if (dif_epV < 1e-9) "**可输出，逐台一致**" else "**不一致**"),
    paste0("  每台发作数：", qd(nepV), "；没有发作的病例 ", sum(nepV == 0), " 例；发作总数 ", format(nrow(epV), big.mark = ","), "。"), "")

# ---------- 4. 模块 A ----------
modA <- function(code) {
  P <- load_P(code); met <- readRDS(if (code == "P1") file.path(LOCAL_DIR, "U5_moduleA_mover.rds") else file.path("vitaldb_local", "U5_moduleA_vitaldb.rds"))$metrics
  iv <- readRDS(if (code == "P1") file.path(LOCAL_DIR, "U9_moduleA_iv_mover.rds") else file.path("vitaldb_local", "U9_moduleA_iv_vitaldb.rds"))
  ref <- sub("_0$", "", P$ref); ids <- P$d$LOG_ID
  m65 <- iv_metrics(copy(iv$V[[ref]][["0"]]), iv$win); d65 <- max(abs(m65[match(ids, LOG_ID)]$min_below - P$d[[P$ref]]), na.rm = TRUE)
  ok55 <- all(vapply(c(list(iv$V[[ref]][["0"]]), iv$V$D3), function(x) nrow(iv_metrics(copy(x), iv$win, thr = 55)) > 0, logical(1)))
  data.table(人群 = if (code == "P1") "MOVER 动脉监测人群（A-MOVER）" else "VitalDB 动脉监测人群（A-VitalDB）", 人数 = if (code == "P1") fmt_n(nrow(P$d)) else format(nrow(P$d), big.mark = ","),
             已保存的版本 = paste(sort(unique(met$version)), collapse = "、"), `参照（全分辨率）` = ref, `5 分钟中位数版本` = paste0("D3，起点 ", paste(names(iv$V$D3), collapse = "/")),
             `MAP<65 分钟：已保存` = "是（U5_moduleA_*.rds 的 metrics，每个版本与起点）", `MAP<55 分钟` = if (ok55) "未保存，可由已保存的区间（U9_moduleA_iv_*.rds）用 iv_metrics(thr = 55) 算出" else "**无法计算**",
             `区间重算与已保存的参照 MAP<65 最大差` = sprintf("%.1e", d65))
}
add("## 4. 模块 A 的两种分辨率", "", mdt(rbind(modA("P1"), modA("P2"))), "",
    "- 「5 分钟中位数版本」= D3（5 分钟窗口中位数，起点 0–4 分钟共 5 个）。T4 的 2×2 表按起点 0 报告，另报 5 个起点的范围；H1b 的 OR 之比同模块 A：5 个起点的 log OR 之差取平均再取指数。", "")

# ---------- 5. MOVER 硬结局（R0 730 台） ----------
cand <- unique(fread(file.path(LOCAL_DIR, "cohort_candidates.csv"), colClasses = "character")[, .(LOG_ID, MRN)], by = "LOG_ID")[LOG_ID %in% dR0$LOG_ID]
inf <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "IN_OR_DTTM", "OUT_OR_DTTM", "DISCH_DISP"), colClasses = "character", na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")[LOG_ID %in% dR0$LOG_ID]
inf[, `:=`(in_or = parse_dt(IN_OR_DTTM, "IN_OR_DTTM"), out_or = parse_dt(OUT_OR_DTTM, "OUT_OR_DTTM"))]
wM <- merge(cand, inf, by = "LOG_ID")[, .(LOG_ID, key = MRN, t_in = as.numeric(in_or), t_out = as.numeric(out_or), DISCH_DISP)]; stopifnot(nrow(wM) == 730)
crM <- clean_cr(read_parquet(file.path(LOCAL_DIR, "labs_cr_hb.parquet")))[MRN %in% wM$key]; setnames(crM, "MRN", "key")
kM <- kdigo(wM[, .(LOG_ID, key, t_in, t_out)], crM)
pr <- function(n, d = 730) if (n < MIN_CELL) "<11" else sprintf("%s（%.1f%%）", fmt_n(n), 100 * n / d)
rp <- reop_pairs(dR0$LOG_ID)
reop_any <- uniqueN(rp$LOG_ID); reop_major <- uniqueN(rp[minor == FALSE]$LOG_ID)
rnames <- rp[, .(再次手术记录数 = .N, R0手术数 = uniqueN(LOG_ID)), by = .(手术名称 = name2, 敏感性分析中排除 = fifelse(minor, "是", "否"))][order(-再次手术记录数)]
dd <- wM[, .N, by = .(DISCH_DISP)][order(-N)]
cls_r0 <- function(x) fifelse(x %in% "Expired", "院内死亡", fifelse(grepl("^Home", x), "回家", fifelse(is.na(x), "缺失", "非回家")))
cls_u24 <- function(x) fifelse(x %in% "Expired", "院内死亡", fifelse(grepl("Home", x), "回家", fifelse(is.na(x), "缺失", "非回家")))
dd[, `:=`(R0与R8归类 = cls_r0(DISCH_DISP), U24计划文字归类 = cls_u24(DISCH_DISP))]
wM[, `:=`(death = as.integer(DISCH_DISP %in% "Expired"), nh_r0 = as.integer(cls_r0(DISCH_DISP) == "非回家"), nh_u24 = as.integer(cls_u24(DISCH_DISP) == "非回家"))]
wM <- merge(wM, kM[, .(LOG_ID, aki2)], by = "LOG_ID")
wM[, reop := as.integer(LOG_ID %in% rp$LOG_ID)]
wM[, comp := as.integer(death == 1 | reop == 1 | aki2 %in% 1L | nh_u24 == 1)]
nsurv <- sum(wM$death == 0)
add("## 5. MOVER 硬结局的可行性（R0 队列 730 台）", "",
    "### 5.1 肌酐", "",
    "- 化验按 MRN 加时间窗取数，不限 LOG_ID（同 04：patient_labs 按 R0 队列 MRN 筛出全部肌酐行，缓存为 derived_local/labs_cr_hb.parquet；U24 的提取脚本将从原始表重新提取并与缓存核对）。清理规则同 04（umol/L ÷ 88.4，保留 0.1–20 mg/dL）。",
    paste0("- 进手术室前 30 天内有肌酐：", pr(sum(kM$has_base)), "；其中最近一次在 7 天内：", pr(sum(kM$base_7d %in% TRUE))),
    paste0("- 出手术室后 7 天内有任何肌酐：", pr(sum(kM$n_post >= 1)), "；≥2 次：", pr(sum(kM$n_post >= 2))),
    paste0("- 基线 >4 mg/dL：", fmt_n(sum(kM$base > 4, na.rm = TRUE)), "；可评估（有基线且 ≤4、有术后肌酐）：", pr(sum(kM$eval)),
           "；有基线者中没有术后肌酐的比例：", sprintf("%.1f%%", 100 * mean(kM[has_base == TRUE]$n_post == 0))),
    paste0("- AKI（≥1 期）事件：", fmt_n(sum(kM$aki, na.rm = TRUE)), "；≥2 期：", fmt_n(sum(kM$aki2, na.rm = TRUE)), "（可评估者中）"),
    paste0("- 对照 R0（04 报告原文）：", grab(file.path(OUT_DIR, "04_cohort_outcomes.txt"), "## 3b", after = 1), "；", grab(file.path(OUT_DIR, "04_cohort_outcomes.txt"), "## 3b", after = 2)), "",
    "### 5.2 同次住院再次手术", "",
    paste0("- 定义：同一 MRN 的另一个 LOG_ID，IN_OR_DTTM 在本台 OUT_OR_DTTM 之后、本次 HOSP_DISCH_TIME 之前。有再次手术的 R0 手术：", pr(reop_any),
           "；去掉名称匹配次要操作（", paste(c("TRACHEOSTOMY", "GASTROSTOMY", "CENTRAL LINE", "PORT", "CATHETER", "BRONCHOSCOPY", "ENDOSCOPY", "EGD", "COLONOSCOPY", "WOUND VAC", "DRESSING"), collapse = "、"),
           "；整词、不分大小写）后：", pr(reop_major)), "",
    "**再次手术的手术名称**", "", if (nrow(rnames)) mdt(rnames[, .(手术名称, 敏感性分析中排除, 再次手术记录数 = fn(再次手术记录数), R0手术数 = fn(R0手术数))]) else "（没有）", "",
    "### 5.3 出院去向与院内死亡", "",
    mdt(dd[, .(DISCH_DISP = fifelse(is.na(DISCH_DISP), "（缺失）", DISCH_DISP), 手术数 = fn(N), R0与R8归类, U24计划文字归类)]), "",
    paste0("- R0 已有「非回家出院」结局（预设次要结局，05_main_analysis.R 第 430–435 行：精简模型 = 暴露线性项 + 年龄 + ASA 三类 + 结直肠 vs 其他 + 入路）：", grab(file.path(OUT_DIR, "05_results.txt"), "次要结局：非回家出院", after = 1)),
    "  R8 没有单独的非回家出院模型。R0 的归类为「Home 开头 = 回家」；U24 计划文字为「不含 Home = 非回家」——两者只在名称含 Home 但不以 Home 开头的类别（如 Hospice Home）上不同，见上表两列。",
    paste0("- 院内死亡（照抄 04 报告）：", grab(file.path(OUT_DIR, "04_cohort_outcomes.txt"), "其中院内死亡")), "",
    "### 5.4 事件数与门槛判定（事件数与非事件数都 ≥50：完整模型；30–49：Firth；<30：只报计数）", "",
    mdt(rbind(
      data.table(结局 = "H1 AKI ≥1 期", 人群 = "可评估者", n = fmt_n(sum(kM$eval)), 事件 = fmt_n(sum(kM$aki, na.rm = TRUE)), 判定 = thr_rule(sum(kM$aki, na.rm = TRUE), sum(kM$eval))),
      data.table(结局 = "H1 AKI ≥2 期", 人群 = "可评估者", n = fmt_n(sum(kM$eval)), 事件 = fmt_n(sum(kM$aki2, na.rm = TRUE)), 判定 = thr_rule(sum(kM$aki2, na.rm = TRUE), sum(kM$eval))),
      data.table(结局 = "H2 再次手术（主定义）", 人群 = "730", n = "730", 事件 = fmt_n(reop_any), 判定 = thr_rule(reop_any, 730)),
      data.table(结局 = "H2 再次手术（敏感性）", 人群 = "730", n = "730", 事件 = fmt_n(reop_major), 判定 = thr_rule(reop_major, 730)),
      data.table(结局 = "H3 非回家出院（U24 文字）", 人群 = "存活者", n = fmt_n(nsurv), 事件 = fmt_n(sum(wM[death == 0]$nh_u24)), 判定 = thr_rule(sum(wM[death == 0]$nh_u24), nsurv)),
      data.table(结局 = "H3 非回家出院（R0 归类）", 人群 = "存活者", n = fmt_n(nsurv), 事件 = fmt_n(sum(wM[death == 0]$nh_r0)), 判定 = thr_rule(sum(wM[death == 0]$nh_r0), nsurv)),
      data.table(结局 = "H4 复合（死亡、再次手术、AKI ≥2 期、非回家）", 人群 = "730（AKI 不可评估者按无 AKI ≥2 期计）", n = "730", 事件 = fmt_n(sum(wM$comp)), 判定 = thr_rule(sum(wM$comp), 730)))), "")

# ---------- 6. VitalDB 硬结局 ----------
csV <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "opend", "preop_cr"), na.strings = NA_STRINGS)[as.character(caseid) %in% dV0$LOG_ID]
labV <- fread(file.path(VITALDB_DIR, "lab_data.csv"), select = c("caseid", "dt", "name", "result"), na.strings = NA_STRINGS)[name == "cr" & as.character(caseid) %in% dV0$LOG_ID]
labV <- labV[, .(key = as.character(caseid), t = as.numeric(dt), v = suppressWarnings(as.numeric(result)))][!is.na(t) & !is.na(v) & v >= 0.1 & v <= 20]
wV <- csV[, .(LOG_ID = as.character(caseid), key = as.character(caseid), t_in = NA_real_, t_out = as.numeric(opend))]
baseV <- csV[, .(LOG_ID = as.character(caseid), base = suppressWarnings(as.numeric(preop_cr)))]
kV <- kdigo(wV, labV, base = baseV)
A2 <- load_P("P2")$d$LOG_ID; A1 <- load_P("P1")$d$LOG_ID
kA1 <- kM[LOG_ID %in% A1]; kA2 <- kV[LOG_ID %in% A2]
add("## 6. VitalDB 硬结局的可行性（主要人群 1,326 例；精确数）", "",
    paste0("- clinical_data 的 preop_cr 非缺失：", sum(!is.na(baseV$base)), " / ", nrow(baseV), "；>4 mg/dL：", sum(baseV$base > 4, na.rm = TRUE)),
    paste0("- lab_data（name = cr，dt 在 opend 之后 7 天内；保留 0.1–20 mg/dL）：有任何肌酐 ", sum(kV$n_post >= 1), " 例；≥2 次 ", sum(kV$n_post >= 2), " 例；",
           "有 preop_cr 者中没有术后肌酐的比例 ", sprintf("%.1f%%", 100 * mean(kV[has_base == TRUE]$n_post == 0))),
    paste0("- 可评估 ", sum(kV$eval), " 例；AKI（≥1 期）", sum(kV$aki, na.rm = TRUE), " 例；≥2 期 ", sum(kV$aki2, na.rm = TRUE), " 例 → H1 判定：",
           thr_rule(sum(kV$aki, na.rm = TRUE), sum(kV$eval)), "（≥1 期）；", thr_rule(sum(kV$aki2, na.rm = TRUE), sum(kV$eval)), "（≥2 期）"), "",
    "## 7. H1b（模块 A 动脉监测人群中的 AKI）", "",
    paste0("- A-MOVER：", fmt_n(length(A1)), " 台中可评估 ", fmt_n(sum(kA1$eval)), "，AKI ", fmt_n(sum(kA1$aki, na.rm = TRUE)), " → ", thr_rule(sum(kA1$aki, na.rm = TRUE), sum(kA1$eval))),
    paste0("- A-VitalDB：", length(A2), " 例中可评估 ", sum(kA2$eval), "，AKI ", sum(kA2$aki, na.rm = TRUE), " → ", thr_rule(sum(kA2$aki, na.rm = TRUE), sum(kA2$eval))), "",
    "## 8. 软件", "",
    paste0("- logistf（Firth 惩罚 logistic）：", if (requireNamespace("logistf", quietly = TRUE)) "已安装" else "**未安装**（只有当某结局落在 30–49 事件时才需要）"),
    paste0("- survival ", as.character(packageVersion("survival")), "；Hmisc ", as.character(packageVersion("Hmisc")), "；rms ", as.character(packageVersion("rms"))))
writeLines(out, file.path(OUT_DIR, "U24_input_check.md"), useBytes = TRUE)
message("完成：output_safe/U24_input_check.md")
