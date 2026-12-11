# ============================================================
# U44b：指标与报告代码（R/U44_report.R）的冒烟测试，只用合成数据（不读任何真实数据）
#   目的：在正式运行之前，确认 u44_metrics_pop、u44_fb、u44_build 在三个「队列」上完整运行，报告含第 1–12 节，没有 NA 或报错。
#   不检查数值（数值由 tests/test_U44.R 的测例检查）。用法：Rscript --vanilla tests/smoke_U44_report.R <输出文件夹>
# ============================================================
args <- commandArgs(TRUE); OD <- if (length(args)) args[1] else tempfile("u44_smoke_"); dir.create(OD, recursive = TRUE, showWarnings = FALSE)
source(file.path("R", "U44_lib.R")); source(file.path("R", "U44_report.R")); FZ <- if (nzchar(Sys.getenv("U44_FROZEN_LOCAL"))) u44_source_local() else u44_source_frozen(); M <- 60
mkpop <- function(pop, seed) { set.seed(seed); n_art <- 45L; n_cuff <- 15L
  ids <- sprintf("%s%03d", pop, seq_len(n_art + n_cuff)); art <- ids[seq_len(n_art)]
  rd <- rbindlist(lapply(seq_along(ids), function(i) { L <- sample(70:220, 1); st <- sample(0:5, 1) * M
    cuff <- data.table(LOG_ID = ids[i], t = st + seq(0, L, by = sample(3:5, 1)) * M, src = "cuff")
    a <- if (i <= n_art) { m <- 0:L; if (i %% 4 == 0) m <- m[-(20:24)]; if (i %% 7 == 0) m <- m[m <= 50]; data.table(LOG_ID = ids[i], t = st + m * M, src = "art") }
    x <- rbind(cuff, a); x[, map := round(pmin(pmax(68 + cumsum(rnorm(.N, 0, 3)), 35), 120))]; x[, is_map := TRUE][] }))
  W <- rd[, .(spec_ws = min(t), spec_we = max(t)), by = LOG_ID][, `:=`(eng_ws = spec_ws, eng_we = spec_we, spec_lo = spec_ws)]
  win <- m_win(W, "spec"); PB <- u44_panelB(rd, W, TRUE, art)
  pp <- m_points(rd[LOG_ID %in% art], win[LOG_ID %in% art], TRUE)$p[src == "art", .(LOG_ID, t, map)]
  RF <- u44_reference(pp); el <- RF$ref[eligible == TRUE]$LOG_ID; setorder(pp, LOG_ID, t)
  gap <- pp[, .(maxgap_art = if (.N >= 2) max(diff(t)) / 60 else NA_real_), by = LOG_ID]
  list(PB = PB, P = pp[LOG_ID %in% el], ref_all = RF$ref, R1 = RF$R1[LOG_ID %in% el], art = art, win_art = win[LOG_ID %in% art], gap = gap,
       per = data.table(LOG_ID = art, pid = paste0("P", art)), pid_all = character(), n_case = length(ids)) }
set.seed(4401); DWIN <- data.table(DID = sprintf("D%03d", 1:60), ws = 0, we = sample(80:400, 60, TRUE) * M)
DPTS <- rbindlist(lapply(seq_len(nrow(DWIN)), function(j) { tt <- cumsum(c(0, sample(2:6, 200, TRUE))); tt <- tt[tt * M <= DWIN$we[j]]
  data.table(DID = DWIN$DID[j], t = tt * M, map = round(runif(length(tt), 45, 100))) }))
DIV <- u44_donor_intervals(DPTS, DWIN); PREP <- u44_s2b_prep(DIV, DIV[, .(cls, len, cens)])
MET <- list(); ok <- c()
for (k in seq_along(POPS)) { pop <- POPS[k]; co <- mkpop(pop, 4410 + k); REF <- co$ref_all[eligible == TRUE]; setorder(REF, LOG_ID)
  SWS <- co$win_art[LOG_ID %in% REF$LOG_ID, .(LOG_ID, sws = ws)]; NEED <- merge(REF[, .(LOG_ID, we)], SWS, by = "LOG_ID")[, .(LOG_ID, need = (we - floor(sws / 60) * 60) / 60)]
  D <- list(REF = REF, P = co$P, R1 = co$R1, SWS = SWS, NEED = NEED, CAND = u44_candidates(NEED, DWIN), DPTS = DPTS, DWIN = DWIN, prep = PREP)
  PL <- u44_pipeline(D, 6L, file.path(OD, pop), batch = 7L); CHK <- u44_checks(PL, REF)
  ok[pop] <- all(CHK$n_noncov1 == 0) && all(CHK$n_mono == 0) && all(CHK$s0_bad == 0, na.rm = TRUE)
  PBC <- rbindlist(lapply(c(5, 15), function(cr) data.table(pop = pop, rule = if (cr == 5) "规格组合" else "f_spec_15_full", sub = "动脉线", carry = cr, bnd = ">15", line_s = 1L, line_e = 1L,
    my_n = co$PB[carry == cr & art == TRUE, .N], my_flag = 1L, my_noflag = 1L, my_indet = 1L, ok_s = TRUE, ok_e = TRUE)))
  HASH <- data.table(pop = pop, file = "mask_S0.csv", sha256 = strrep("0", 64), rows = 1L)
  MET[[pop]] <- u44_metrics_pop(pop, co, PL, D, 6L, PBC, HASH, desc_rule = FALSE)
  cat(sprintf("%s：合格 %d 例，参考标记 %d 例；程序检查 %s\n", pop, nrow(REF), sum(REF$Href > 15), ok[pop])) }
FB <- u44_fb(DPTS, DWIN)
for (mask in c(TRUE, FALSE)) { out <- u44_build(MET, FB, mask); f <- file.path(OD, sprintf("report_%s.md", if (mask) "safe" else "exact")); writeLines(out, f, useBytes = TRUE)
  h <- vapply(1:12, function(i) any(startsWith(out, sprintf("## %d. ", i))), TRUE); na <- sum(grepl("(^|[^A-Za-z])NA([^A-Za-z]|$)|NaN|Inf", out))
  ok[sprintf("report_%s", if (mask) "safe" else "exact")] <- all(h) && na == 0L
  cat(sprintf("报告（%s）：%d 行；第 1–12 节都在：%s；含 NA/NaN/Inf 的行：%d\n", if (mask) "safe" else "exact", length(out), all(h), na)) }
# R/U44_finalize.R：两次相同的运行 → 退出码 0、正式文件含第 13、14 节；把第 2 次的 hashes.txt 改一行 → 退出码 3、不写正式文件
fin <- function(base, diff) { for (r in c("run1", "run2")) { o <- file.path(base, "output_safe", "U44_runs", r); e <- file.path(base, "manuscript", "_supp_parts", "U44_runs", r)
    dir.create(o, recursive = TRUE, showWarnings = FALSE); dir.create(e, recursive = TRUE, showWarnings = FALSE)
    writeLines(c(sprintf("# U44（%s）", r), "", u44_build(MET, FB, TRUE)), file.path(o, "U44_results.md"), useBytes = TRUE)
    writeLines(c(sprintf("**U44 (%s)**", r), "", u44_build(MET, FB, FALSE)), file.path(e, "U44_results_exact.md"), useBytes = TRUE)
    writeLines(c(paste(strrep(if (diff && r == "run2") "1" else "0", 64), " C/mask_S0.csv  rows=1"), paste(strrep("2", 64), " C/res_S0.csv  rows=6")), file.path(o, "hashes.txt"))
    fwrite(data.table(step = c("读入病例池", "C S2"), sec = c(1800, 600), peak_mb = c(900, 1200)), file.path(o, "resources.csv")) }
  lg <- file.path(base, "output_safe", "U44_runs", "logs"); dir.create(lg, showWarnings = FALSE)
  writeLines(c("run,attempt,time,event,exit,new_checkpoints", "run1,1,2026-11-01 15:00:00,start,,", "run1,1,2026-11-01 16:00:00,end,1,40", "run1,2,2026-11-01 16:01:00,start,,", "run1,2,2026-11-01 18:00:00,end,0,60",
               "run2,1,2026-11-01 15:30:00,start,,", "run2,1,2026-11-01 18:30:00,end,0,100"), file.path(lg, "attempts.csv"))
  dir.create(file.path(base, "output_safe"), showWarnings = FALSE); dir.create(file.path(base, "manuscript", "_supp_parts"), recursive = TRUE, showWarnings = FALSE)
  st <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", file.path("R", "U44_finalize.R"), base), stdout = FALSE, stderr = FALSE)
  f <- file.path(base, "output_safe", "U44_results.md"); list(st = st, has = file.exists(f), sec = if (file.exists(f)) { x <- readLines(f, encoding = "UTF-8"); any(startsWith(x, "## 13. ")) && any(startsWith(x, "## 14. ")) } else FALSE) }
f1 <- fin(file.path(OD, "fin_same"), FALSE); f2 <- fin(file.path(OD, "fin_diff"), TRUE)
ok["finalize"] <- f1$st == 0 && f1$has && f1$sec && f2$st == 3 && !f2$has
cat(sprintf("汇总：两次相同 → 退出码 %d、正式文件 %s、第 13–14 节 %s；两次不同 → 退出码 %d、正式文件 %s\n", f1$st, f1$has, f1$sec, f2$st, f2$has))
cat(sprintf("U44 report smoke test: %s\n", if (all(ok)) "PASS" else "FAIL")); quit(save = "no", status = if (all(ok)) 0L else 1L)
