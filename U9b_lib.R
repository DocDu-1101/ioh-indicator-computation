# ============================================================
# T8a（v2.1）共用函数（只用暴露数据；不读取任何结局字段）
# 需先 source：config.R、U_moduleA_engine.R（冻结的区间引擎）、U9_tools.R
# ============================================================

# ---------- 结局字段保护（T8a 的断言） ----------
# MOVER patient_information 与 VitalDB clinical_data 中属于结局（或可直接推出结局）的字段；T8a 的任何读取都不得包含它们。
# 唯一例外：(d) 的「术后住院 ≥1 天」子集需要出院时间（MOVER HOSP_DISCH_TIME；VitalDB dis），只在 los_flag_* 函数中读取、算出标记后立即丢弃。
OUTCOME_FIELDS_MOVER <- c("DISCH_DISP_C", "DISCH_DISP", "LOS", "ICU_ADMIN_FLAG", "HOSP_DISCH_TIME", "HOSP_ADMSN_TIME")
OUTCOME_FIELDS_VITAL <- c("death_inhosp", "icu_days", "dis", "adm")
assert_no_outcome <- function(cols, forbidden) {
  bad <- intersect(cols, forbidden)
  if (length(bad)) stop("T8a 断言失败：试图读取结局字段 ", paste(bad, collapse = ", "))
  invisible(TRUE)
}
# MOVER：只读出院时间与出手术室时间，返回「术后住院 ≥1 天」标记（LOG_ID, los_ge1），出院时间不返回
los_flag_mover <- function() {
  x <- unique(fread(find_file("patient_information"), select = c("LOG_ID", "OUT_OR_DTTM", "HOSP_DISCH_TIME"), colClasses = "character",
                    na.strings = NA_STRINGS, showProgress = FALSE), by = "LOG_ID")
  x[, los_ge1 := as.numeric(difftime(parse_dt(HOSP_DISCH_TIME), parse_dt(OUT_OR_DTTM), units = "days")) >= 1]
  x[, .(LOG_ID, los_ge1)]
}
# VitalDB：只读 dis 与 opend，返回（caseid, los_ge1）
los_flag_vital <- function() {
  x <- fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = c("caseid", "opend", "dis"), na.strings = NA_STRINGS)
  x[, los_ge1 := (as.numeric(dis) - as.numeric(opend)) / 86400 >= 1]
  x[, .(caseid, los_ge1)]
}

# ---------- 专科（MOVER：手术名称关键词粗分类，未经人工核对；与 U9_T4_feasibility.R 相同） ----------
spec_mover <- function(procedure_name) {
  pn <- tolower(procedure_name)
  gi <- list("消化道：食管" = "esophagectomy|esophagogastrectomy|ivor lewis|mckeown", "消化道：胃" = "gastrectomy",
             "消化道：胰腺" = "pancreaticoduodenectomy|whipple|pancreatectomy",
             "消化道：肝胆" = "hepatectomy|hepatic lobectomy|liver resection|radical cholecystectomy|bile duct excision",
             "消化道：结直肠" = "colectomy|sigmoidectomy|low anterior|abdominoperineal|proctectomy|proctocolectomy|rectal resection|resection, (colon|rectum|rectosigmoid)")
  gi_excl <- "sleeve|bariatric|gastric bypass|roux-en-y gastric|closure, (ileostomy|colostomy)|takedown"
  other <- list("心脏" = "cabg|coronary artery bypass|valve|cardiac|maze|ventricular assist|heart transplant",
                "胸科" = "lobectomy|pneumonectomy|thoracotomy|thoracoscop|segmentectomy|wedge resection, lung",
                "血管" = "aneurysm|endarterectomy|aorto|femoral-popliteal|fem-pop|bypass, (femoral|popliteal)|evar|tevar",
                "神经外科与脊柱" = "craniotomy|craniectomy|laminectomy|discectomy|spinal fusion|fusion, spine|spine",
                "移植（非心脏）" = "transplant",
                "泌尿与妇科大手术" = "nephrectomy|prostatectomy|cystectomy|hysterectomy|oophorectomy",
                "骨科关节" = "arthroplasty|hip replacement|knee replacement")
  out <- rep(NA_character_, length(pn))
  for (g in names(gi)) out[is.na(out) & grepl(gi[[g]], pn) & !grepl(gi_excl, pn)] <- g
  for (g in names(other)) out[is.na(out) & grepl(other[[g]], pn)] <- g
  out[is.na(out)] <- "其他（未归类）"
  out
}

# ---------- 模块 A 版本构建：逐行照抄 U5_moduleA_versions.R（冻结引擎 U_moduleA_engine.R） ----------
M <- 60
make_versions <- function(r1_rd, win, extra = NULL) {
  R1 <- readings_to_iv(r1_rd, win, carry = 2 * M)
  V <- list(R1 = list(`0` = R1))
  V$D1 <- setNames(lapply(0:2, function(p) readings_to_iv(sample_snapshots(R1, win, 3 * M, p * M), win, carry = 3 * M)), 0:2)
  V$D2 <- setNames(lapply(0:4, function(p) readings_to_iv(sample_snapshots(R1, win, 5 * M, p * M), win, carry = 5 * M)), 0:4)
  V$D3 <- setNames(lapply(0:4, function(p) window_medians(R1, r1_rd, win, len = 5 * M, phase = p * M)), 0:4)
  c(extra, V)
}
metrics_all <- function(V, win) rbindlist(lapply(names(V), function(v) rbindlist(lapply(names(V[[v]]), function(p)
  iv_metrics(V[[v]][[p]], win)[, `:=`(version = v, phase = as.integer(p))]))))
common_all <- function(V, ref, win) rbindlist(lapply(setdiff(names(V), ref), function(v) rbindlist(lapply(names(V[[v]]), function(p)
  common_metrics(V[[ref]][["0"]], V[[v]][[p]], win)[, `:=`(version = v, phase = as.integer(p))]))))

# ---------- T2：按参照发作长度分解的丢失分钟（按患者汇总；与 U9_T2_error_sources.R 的定义相同） ----------
EP_BR <- c(0, 3, 5, 10, Inf); EP_LAB <- c("<3 分钟", "3–<5 分钟", "5–<10 分钟", "≥10 分钟")
ref_episodes <- function(ref) {
  d <- copy(ref); setorder(d, LOG_ID, t0); d[, rid := .I]; d[, dur := (t1 - t0) / 60]; d[, low := map < 65]
  d[, contig := abs(t0 - shift(t1, fill = -Inf)) <= 1e-6, by = LOG_ID]
  d[, brk := !low | low != shift(low, fill = FALSE) | !contig, by = LOG_ID]
  d[, ep := cumsum(brk), by = LOG_ID]
  d[low == TRUE, ep_len := sum(dur), by = .(LOG_ID, ep)]
  d[low == TRUE, ep_cls := as.character(cut(ep_len, EP_BR, labels = EP_LAB, right = FALSE))]
  d
}
iv_join <- function(a, b) {
  A <- a[, .(LOG_ID, s = t0, e = t1, map_a = map, rid)]; B <- b[, .(LOG_ID, s = t0, e = t1, map_b = map)]
  setkey(B, LOG_ID, s, e)
  j <- foverlaps(A, B, by.x = c("LOG_ID", "s", "e"), by.y = c("LOG_ID", "s", "e"), nomatch = NULL)
  j[, .(LOG_ID, rid, t0 = pmax(s, i.s), t1 = pmin(e, i.e), map_a, map_b)][t1 > t0]
}
# 返回两张按患者汇总的表：L（LOG_ID, ep_cls, ref_low, lost_obs, lost_unobs）与 G（LOG_ID, gain_obs, gain_unobs）
lost_by_patient <- function(ref_iv, ver_iv) {
  R <- ref_episodes(ref_iv)
  J <- iv_join(R[low == TRUE, .(LOG_ID, t0, t1, map, rid)], ver_iv); J[, dur := (t1 - t0) / 60]
  per <- J[, .(obs_notlow = sum(dur[map_b >= 65]), obs = sum(dur)), by = rid]
  L <- merge(R[low == TRUE, .(rid, LOG_ID, ep_cls, dur)], per, by = "rid", all.x = TRUE)
  L[is.na(obs), `:=`(obs = 0, obs_notlow = 0)]
  L <- L[, .(ref_low = sum(dur), lost_obs = sum(obs_notlow), lost_unobs = sum(pmax(dur - obs, 0))), by = .(LOG_ID, ep_cls)]
  Jg <- iv_join(R[, .(LOG_ID, t0, t1, map, rid)], ver_iv[map < 65])
  G <- merge(ver_iv[map < 65, .(ver_low = sum((t1 - t0) / 60)), by = LOG_ID],
             Jg[, .(gain_obs = sum((t1 - t0)[map_a >= 65]) / 60, ver_low_refobs = sum(t1 - t0) / 60), by = LOG_ID], by = "LOG_ID", all.x = TRUE)
  G[is.na(gain_obs), `:=`(gain_obs = 0, ver_low_refobs = 0)]
  list(L = L, G = G[, .(LOG_ID, gain_obs, gain_unobs = ver_low - ver_low_refobs)])
}
lost_all <- function(V, ref) {
  out <- lapply(setdiff(names(V), ref), function(v) lapply(names(V[[v]]), function(p) {
    r <- lost_by_patient(V[[ref]][["0"]], V[[v]][[p]])
    list(L = r$L[, `:=`(version = v, phase = as.integer(p))], G = r$G[, `:=`(version = v, phase = as.integer(p))]) }))
  out <- unlist(out, recursive = FALSE)
  list(L = rbindlist(lapply(out, `[[`, "L")), G = rbindlist(lapply(out, `[[`, "G")))
}

# ---------- 小格子：比例（分子或其补数 <11 时隐藏；只用于 MOVER） ----------
pct_safe <- function(k, n, mover, d = 1) if (mover && (k < MIN_CELL || n - k < MIN_CELL)) "隐藏（<11）" else sprintf(paste0("%.", d, "f%%"), 100 * k / n)
n_safe <- function(n, mover) if (mover && n > 0 && n < MIN_CELL) "<11" else format(n, big.mark = ",", trim = TRUE)
mdt <- function(dt) { cols <- names(dt); c(paste0("| ", paste(cols, collapse = " | "), " |"), paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |"),
                                           apply(dt, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
