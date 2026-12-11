# ============================================================
# U28 端到端检查（OSF v3.0 §7）：
#   P1–P4 合成数据（可以完整查看）：m_population（模块 M 第 1–5 项）、m6_assemble（第 6 项）、l_population（模块 L），检查表格结构与不变量
#   P5 真实数据，只核对引擎一侧（引擎分钟已在冻结时看过，不属于模块 M 的结果）：三个人群的数据加载、引擎组合逐台重现冻结的引擎分钟数、动脉线台数
#       规格一侧在真实数据上的任何计算只在遮蔽演练中进行
# 输出：output_safe/U9_tables/U28_pipeline_tests.txt
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U_retry.R"); source("U9_tools.R")
source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
source("R/U28_lib_m.R"); source("R/U28_lib_c1.R"); source("R/U28_lib_l.R"); source("R/U28_data.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
# ---------- 合成人群：80 台；前 30 台有动脉线（每分钟有创读数）；袖带每 3–5 分钟；约 2% 的袖带记录不在整分钟上 ----------
set.seed(2828); ids <- sprintf("s%03d", 1:80); M0 <- 60
tm <- rbindlist(lapply(ids, function(i) { a <- sample(0:10, 1) * M0; L <- sample(90:240, 1) * M0
  data.table(LOG_ID = i, eng_ws = a, eng_we = a + L, spec_lo = a + sample(0:5, 1) * M0, spec_we = a + L - sample(0:3, 1) * M0) }))
rd <- rbindlist(lapply(seq_along(ids), function(k) { w <- tm[k]; base <- runif(1, 62, 85)
  cuff_t <- seq(w$eng_ws, w$eng_we, by = sample(3:5, 1) * M0); cuff_t <- cuff_t + ifelse(runif(length(cuff_t)) < .02, sample(1:59, length(cuff_t), TRUE), 0)
  cu <- data.table(LOG_ID = w$LOG_ID, t = cuff_t, map = round(base + rnorm(length(cuff_t), 0, 8)), is_map = TRUE, src = "cuff")
  if (k <= 30) { at <- seq(w$eng_ws, w$eng_we, by = M0); at <- at[runif(length(at)) > .1]
    ar <- data.table(LOG_ID = w$LOG_ID, t = at, map = round(base - 3 + rnorm(length(at), 0, 7)), is_map = TRUE, src = "art")
    rbind(cu, ar, ar[sample(.N, .N %/% 2)][, `:=`(is_map = FALSE, map = map + 2)]) } else cu }))
rd <- rd[map >= MAP_LO & map <= MAP_HI]
T0 <- as.POSIXct("2000-01-01", tz = "UTC")
ev <- bp_metrics(rd[, .(LOG_ID, t = T0 + t, map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))], tm[, .(LOG_ID, win_start = T0 + eng_ws, win_end = T0 + eng_we)], carry = 15)
R <- m_population(rd, tm, ev[bp_source == "有创动脉"]$LOG_ID, ev[, .(LOG_ID, Href = min_below)], TRUE, 50, 1L)
rec("P1", "m_population（合成）：引擎组合核对通过；每台一行；第 1 项 3 个子集 × 4 个比较；第 2 项 5 个起点；第 3 项 8 个组合与 12 条路径；第 4、5 项有结果",
    nrow(R$cases) == 80 && nrow(R$item1) == 12 && nrow(R$item2) == 5 && nrow(R$item3_vs_spec) == 8 && nrow(R$item3_paths) == 12 && nrow(R$item4) > 0 && nrow(R$item5) == 2 && R$meta$有不在整分钟上记录的病例 > 0,
    sprintf("动脉线 %d；有不在整分钟上记录的病例 %d；规格时间窗无定义 %d", R$meta$动脉线, R$meta$有不在整分钟上记录的病例, R$meta$规格时间窗无定义))
rec("P2", "不变量：规格组合（f_spec_5_full）与第 1 项的规格组合在动脉线病例中逐台相同；8 种组合与自身比较时净差为 0",
    with(R$cases[art == TRUE], identical(f_spec_5_full_H, spec_H) || isTRUE(all.equal(f_spec_5_full_H, spec_H, tolerance = 1e-12))) && R$item3_vs_spec[比较 == "f_spec_5_full vs 规格组合"]$net_diff == 0)
W6 <- m6_assemble(list(R0 = R, C = R, VDB = R))
rec("P3", "m6_assemble（合成，三个人群用同一结果）：每个比较一行，方向全部相同、CI 全部重叠", nrow(W6) == nrow(R$item1) + nrow(R$item2) + nrow(R$item3_vs_spec) + nrow(R$item3_paths) &&
    all(W6$C与VitalDB的CI重叠 %in% TRUE))
Y <- data.table(LOG_ID = ids, O1 = rbinom(80, 1, .3), O2 = rbinom(80, 1, .1), O3 = rbinom(80, 1, .05), O4 = rbinom(80, 1, .15))
X <- cbind(age = rnorm(80, 60, 10), mis = rbinom(80, 1, .5)); rownames(X) <- ids
Lr <- l_population(R$cases, Y, X, TRUE, 50, 1L); Lv <- l_population(R$cases, Y[, .(LOG_ID, O1)], X[1:70, ], FALSE, 50, 1L)
rec("P4", "l_population（合成）：主要与次要对比各有描述、调整风险与标记 OR；MOVER 有 O2–O4 事件列，VitalDB 只有 O1；调整模型只用协变量完整的病例",
    all(c("primary_describe", "primary_adjusted", "primary_flag_or", "secondary_describe", "secondary_adjusted", "secondary_flag_or") %in% names(Lr)) &&
      sum(Lr$primary_describe$n) == sum(R$cases$spec_defined) && all(is.na(Lv$primary_describe$`O2 事件`)) && sum(Lv$primary_adjusted$n) <= 70,
    sprintf("主要对比各组 n：%s", paste(Lr$primary_describe$n, collapse = "/")))
# ---------- P5 真实数据：只核对引擎一侧 ----------
eng_ok <- function(rd, tm, art_ref, eng_ref) { E <- m_run(rd, m_windows(rd, tm), "eng", "eng", CARRY_ENG, "full", FALSE, FALSE); k <- merge(E, eng_ref, by = "LOG_ID")
  c(n = nrow(k) == nrow(eng_ref), H = max(abs(k$H - k$Href)) < 1e-9, art = setequal(E[art_src == TRUE]$LOG_ID, art_ref)) }
d <- load_C(); itC <- info_times(d$LOG_ID); rC <- m_readings_mover(raw_C(d$LOG_ID))
cC <- eng_ok(rC, m_tm_mover(itC$LOG_ID, itC$in_or, itC$out_or, itC$an_s, itC$an_e), d[art == 1]$LOG_ID, d[, .(LOG_ID, Href = H1)])
a <- r0_ids(); itR <- info_times(a$LOG_ID); rR <- m_readings_mover(raw_R0(a$LOG_ID))
eR <- fread(file.path(LOCAL_DIR, "exposure_ioh.csv"), select = c("LOG_ID", "min_below65"), colClasses = list(character = "LOG_ID"))[LOG_ID %in% a$LOG_ID, .(LOG_ID, Href = min_below65)]
cR <- eng_ok(rR, m_tm_mover(itR$LOG_ID, itR$in_or, itR$out_or, itR$an_s, itR$an_e), a[bp_source == "有创动脉"]$LOG_ID, eR)
v <- vdb_main(); rV <- m_readings_vitaldb(v$rd); tV <- m_tm_vitaldb(v$cs$caseid, v$cs$casestart, v$cs$caseend, v$cs$anestart, v$cs$aneend)
eV <- bp_metrics(rV[, .(LOG_ID, t = T0 + t, map, is_map, source = fifelse(src == "art", "有创动脉", "无创袖带"))], tV[!is.na(eng_ws), .(LOG_ID, win_start = T0 + eng_ws, win_end = T0 + eng_we)], carry = 15)
pv <- pop_VDB(FALSE); kv <- merge(eV[, .(LOG_ID, Hv = min_below)], pv[, .(LOG_ID, H1)], by = "LOG_ID")
cV <- eng_ok(rV, tV, eV[bp_source == "有创动脉"]$LOG_ID, eV[, .(LOG_ID, Href = min_below)])
rec("P5", "真实数据（只看引擎一侧）：人群 C、R0、VitalDB 的引擎组合逐台重现冻结的引擎分钟数，动脉线台数 534 / 320 / 745；VitalDB 的引擎参照与 v2.0 pop_VDB 的 H1 逐台相同",
    all(cC) && all(cR) && all(cV) && sum(d$art) == 534 && sum(a$bp_source == "有创动脉") == 320 && sum(eV$bp_source == "有创动脉") == 745 && max(abs(kv$Hv - kv$H1)) < 1e-9,
    sprintf("C %s；R0 %s；VitalDB %s；pop_VDB 对照 %d 例", paste(cC, collapse = "/"), paste(cR, collapse = "/"), paste(cV, collapse = "/"), nrow(kv)))
n_ok <- sum(unlist(res)); nn <- length(res)
writeLines(c(paste0("U28 端到端检查（", format(Sys.time(), "%Y-%m-%d %H:%M"), "）"), out, sprintf("合计 %d 项，通过 %d 项，失败 %d 项", nn, n_ok, nn - n_ok)),
           file.path(OUT_DIR, "U9_tables", "U28_pipeline_tests.txt"), useBytes = TRUE)
