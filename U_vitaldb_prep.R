# ============================================================
# U 系列共用：VitalDB 协变量与结局的构建（补充方案 §4.3–4.4）
# 只构建变量，不打印任何逐行数据；结局变量只在关联分析脚本中使用（真实结局须显式开启，见 U_outcome_guard.R）
# ============================================================
# CKD-EPI 2021（无种族系数），与 04_outcomes_covariates.R 第 288 行相同
ckd_epi_2021 <- function(scr, age, female) {
  k <- ifelse(female, 0.7, 0.9); al <- ifelse(female, -0.241, -0.302)
  142 * pmin(scr / k, 1)^al * pmax(scr / k, 1)^(-1.200) * 0.9938^age * ifelse(female, 1.012, 1)
}

# 协变量（§4.4）：年龄（「>99」按 99）、性别、ASA（6 设为缺失，与 R0 相同）、ASA 三分类、入路、麻醉时长、
# 高血压、糖尿病、eGFR 与 CKD（eGFR <60）、贫血（Hb <13 男 / <12 女）；另附 VitalDB 独有字段
vitaldb_covariates <- function(cs) {
  d <- copy(cs)
  d[, age_num := suppressWarnings(as.numeric(fifelse(grepl("^>", age), "99", as.character(age))))]
  d[, female := fifelse(sex == "F", 1L, fifelse(sex == "M", 0L, NA_integer_))]
  d[, asa_n := suppressWarnings(as.integer(asa))][asa_n == 6, asa_n := NA]
  d[, asa3 := factor(fcase(asa_n <= 2, "1-2", asa_n == 3, "3", asa_n >= 4, "4-5"), levels = c("1-2", "3", "4-5"))]
  d[, mis := fifelse(approach %in% c("Videoscopic", "Robotic"), 1L, fifelse(approach == "Open", 0L, NA_integer_))]
  d[, dur_min := (as.numeric(aneend) - as.numeric(anestart)) / 60]
  d[dur_min <= 0, dur_min := NA]
  d[, log_dur := log(dur_min)]
  d[, `:=`(htn = as.integer(preop_htn), dm = as.integer(preop_dm))]
  d[, egfr := ckd_epi_2021(as.numeric(preop_cr), age_num, female == 1)]
  d[, ckd := as.integer(egfr < 60)]
  d[, anemia := as.integer(fifelse(female == 1, as.numeric(preop_hb) < 12, as.numeric(preop_hb) < 13))]
  d[, `:=`(hb = as.numeric(preop_hb), cr = as.numeric(preop_cr), emop_i = as.integer(emop))]
  d[]
}

# 结局（§4.3）：术后住院 = (dis − opend)/86400；按术式组 P75（quantile 默认 type 7，同 R0），例数 <30 的组并为「其他」；
# 主结局 = 院内死亡或住院时间 > 本组 P75。grp_col 为术式组列名。
vitaldb_outcome <- function(d, grp_col = "grp", min_n = 30) {
  d <- copy(d)
  d[, post_los := (as.numeric(dis) - as.numeric(opend)) / 86400]
  d[post_los < 0, post_los := NA]
  d[, death := as.integer(death_inhosp == 1)]
  gn <- d[, .N, by = c(grp_col)]
  d[, los_grp := fifelse(get(grp_col) %in% gn[N >= min_n][[grp_col]], get(grp_col), "其他")]
  p75 <- d[!is.na(post_los), .(los_p75 = quantile(post_los, .75, names = FALSE)), by = los_grp]
  d <- merge(d, p75, by = "los_grp", all.x = TRUE)
  d[, los_prolonged := as.integer(post_los > los_p75)]
  d[, primary := fifelse(death == 1, 1L, los_prolonged)]
  d[, day14 := as.integer(death == 1 | post_los > 14)]    # 方案 v1.1 §5：住院 >14 天或院内死亡（死亡时间未知）
  d[]
}
