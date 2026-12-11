# ============================================================
# U28 模块 C1 的程序检查（OSF v3.0 §7「Simulated outcomes」）：U27 的生成器 + 人群 C 的暴露与协变量（tag c0b-exposure-r3），结局全部模拟
#   情景：主要情景；O3 少于 45 个事件（跳过，Holm 只检验其余两个）；CH1 未确认（其余未检验）；O2 分离（改用 Firth）；
#         Firth 失败（P 记为 1，不确认）；Holm 族中一个假设为负向关联（拒绝但不确认，程序继续）
# 不读取人群 C 的任何真实结局。模拟结果可以完整查看
# 输出：output_safe/U9_tables/U28_c1_tests.txt
# ============================================================
source("config.R"); source("R/U28_lib_c1.R")
suppressPackageStartupMessages(library(arrow))
u27 <- new.env(); sys.source("R/U27_lib.R", envir = u27)                          # U27 的生成器（scen_probs、gen_y）放在单独的环境里，避免与 U28 的同名函数冲突
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
COLS <- c("LOG_ID", "g8", "big", "H1", "age", "female", "asa3", "mis", "log_dur", "dx_htn", "dx_dm", "dx_ckd", "dx_anemia", "neo_any3", "nonelective", "art", "in_n4")
d <- as.data.table(read_parquet(file.path(LOCAL_DIR, "C0b3_confirm_exposure.parquet"), col_select = tidyselect::all_of(COLS))); stopifnot(nrow(d) == 1690)
DS <- c_design(d)                                                                  # 断言：八组台数与四大类 577 / 477 / 413 / 223，完整集 19 df，核心集 8 df
rec("C0", "c_design：八组台数、四大类 577 / 477 / 413 / 223、完整集 19 df、核心集 8 df（断言通过）", TRUE,
    sprintf("四大类 %s", paste(sprintf("%s %d", names(table(DS$big4)), as.integer(table(DS$big4))), collapse = "、")))
DS27 <- u27$make_design(d[, u27$C_COLS, with = FALSE]); CF <- readRDS(file.path(LOCAL_DIR, "U27_r0_coefs.rds"))
sim <- function(seed, a1 = 1.08, a2 = 1.08, a3 = 1.08, q2 = u27$R2_MAIN, q3 = u27$R3_MAIN, rr = 0.2) {   # 参数名不与 SCEN 的列同名（data.table 的作用域）
  sc <- copy(u27$SCEN[id == "S01"]); sc[, `:=`(or1 = a1, or2 = a2, or3 = a3, r2 = q2, r3 = q3, rho = rr)]
  PR <- u27$scen_probs(DS27, CF, sc); set.seed(seed); Yg <- u27$gen_y(PR, DS27$n)
  data.table(O1 = Yg[, 1], O2 = Yg[, 2], O3 = Yg[, 3], O4 = as.integer(Yg[, 2] == 1 | Yg[, 3] == 1)) }   # 模拟中没有死亡：O4 = O2 或 O3
fmt <- function(e) e[, .(假设 = hyp, 状态 = state, 调整集 = set, 方法 = method, 改用Firth = fallback, n, 事件 = events, df,
                         OR = sprintf("%.3f", or), CI = sprintf("%.3f–%.3f", lo, hi), P = formatC(p, format = "g", digits = 3), 相容性 = compat_reading)]
mdt <- function(x) { x <- as.data.table(x); c(paste0("| ", paste(names(x), collapse = " | "), " |"), paste0("|", strrep(" --- |", ncol(x))),
  apply(as.matrix(x[, lapply(.SD, as.character)]), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
TAB <- character(); show <- function(lab, r) TAB <<- c(TAB, paste0("### ", lab), "", mdt(fmt(r$est)), "")

# S1 主要情景（含 AIC 的 bootstrap）
r1 <- c1_analyze(DS, sim(281001), boot = TRUE); show("S1 主要情景（U27 S01）", r1)
rec("C1", "主要情景：四个假设都有状态；O2、O3 按事件数选调整集；AIC 比较与 bootstrap、样条、≥30 分钟、亚组、E 值、排除 33 人都有结果",
    all(r1$est$state[1:4] %in% c("confirmed", "not_confirmed", "skipped", "not_tested")) && nrow(r1$aic) == 2 && all(r1$aic$boot_failed < NBOOT) &&
      nrow(r1$spline) == 3 && nrow(r1$i30) == 2 && nrow(r1$subgroup) == 3 && nrow(r1$evalue) == 4 && nrow(r1$excl33) == 4,
    sprintf("状态 %s；调整集 O2 %s、O3 %s、O4 %s", paste(r1$est$state[1:4], collapse = "/"), r1$sets[["CH3a"]], r1$sets[["CH3b"]], r1$sets[["O4"]]))
# S2 O3 少于 45 个事件
r2 <- c1_analyze(DS, sim(281002, q3 = 0.015), boot = FALSE); show("S2 O3 事件率 1.5%（少于 45 个事件）", r2)
e2 <- r2$est
rec("C2", "O3 少于 45 个事件：CH3b 为跳过（探索性估计：Firth + 核心集）；CH1 确认时 Holm 只检验 CH2、CH3a",
    e2[hyp == "CH3b"]$state == "skipped" && e2[hyp == "CH3b"]$method == "Firth" && e2[hyp == "CH3b"]$set == "core" &&
      (e2[hyp == "CH1"]$state != "confirmed" || all(e2[hyp %in% c("CH2", "CH3a")]$state %in% c("confirmed", "not_confirmed"))),
    sprintf("O3 事件 %d；状态 %s", r2$events[["O3"]], paste(e2$state[1:4], collapse = "/")))
# S3 CH1 未确认（O1 为负向关联）
r3 <- c1_analyze(DS, sim(281003, a1 = 1 / 1.08), boot = FALSE); show("S3 O1 负向关联（OR 1/1.08）", r3)
rec("C3", "CH1 未确认：其余三个都是「未检验」（估计值仍作描述报告）",
    r3$est[hyp == "CH1"]$state == "not_confirmed" && all(r3$est[hyp %in% c("CH2", "CH3a", "CH3b")]$state == "not_tested") && all(!is.na(r3$est[hyp %in% c("CH2", "CH3a")]$or)),
    sprintf("CH1 OR %.3f，P %.3g；状态 %s", r3$est[hyp == "CH1"]$or, r3$est[hyp == "CH1"]$p, paste(r3$est$state[1:4], collapse = "/")))
# S4 O2 在暴露上准完全分离：分钟数 < c 全无事件、> c 全有事件、恰好等于 c 的一半为事件（c 取 5–40 分钟间并列最多的值）→ logistic 失败 → Firth
#   （协变量组内没有事件不会使 logistic 失败：那只让该组的系数发散，暴露系数稳定，按方案的 v1.1 规则与 v2.0 稳定性检查都不算失败）
cut4 <- as.numeric(names(which.max(table(DS$H1[DS$H1 > 5 & DS$H1 < 40])))); Y4 <- sim(281004)
Y4[, O2 := as.integer(DS$H1 > cut4)]; tie4 <- which(DS$H1 == cut4); Y4[tie4, O2 := rep_len(0:1, length(tie4))]
r4 <- c1_analyze(DS, Y4, boot = FALSE); show(sprintf("S4 O2 在暴露上准完全分离（c = %g 分钟，并列 %d 例）", cut4, length(tie4)), r4)
e4 <- r4$est[hyp == "CH3a"]
rec("C4", "O2 分离：CH3a 的 logistic 失败（v1.1 或稳定性检查）→ 改用同一调整集的 Firth；Firth 若也没有达到 logistf 的收敛标准，按方案记为失败（P = 1，CH1 确认时为「未确认」）",
    e4$fallback && e4$method == "Firth" && (e4$fit_ok || (e4$state %in% c("not_confirmed", "not_tested") && is.na(e4$p))),
    sprintf("logistic 失败原因 %s；改用 %s；Firth 收敛 %s；状态 %s", e4$why_logit, e4$method, e4$fit_ok, e4$state))
# S5 Firth 失败：(a) 真实数据上的完全分离（O3 完全由分钟数决定）；(b) 用替换的 Firth 函数让 CH3b 的拟合失败
Y5 <- sim(281005); Y5[, O3 := as.integer(DS$H1 > quantile(DS$H1, 0.95))]
r5 <- c1_analyze(DS, Y5, boot = FALSE); show("S5a O3 完全由分钟数决定（完全分离）", r5)
Y5b <- sim(281001)                                                                 # 只让全体病例上的 O3（CH3b）这一次 Firth 拟合失败，其他调用照常
ff5 <- function(Xc, E, y, test) if (length(y) == nrow(Y5b) && identical(as.integer(y), Y5b$O3)) list(ok = FALSE, why = "firth", method = "Firth") else est_firth(Xc, E, y, test)
r5b <- c1_analyze(DS, Y5b, firth_fun = ff5, boot = FALSE)
show("S5b CH3b 的 Firth 拟合失败（替换的 Firth 函数）", r5b)
st5 <- function(r) { e <- r$est[hyp == "CH3b"]; !e$fit_ok && e$state %in% c("not_confirmed", "not_tested") }
rec("C5", "Firth 失败：该假设的 P 记为 1、状态为「未确认」（CH1 确认时）——(a) 真实数据上完全分离时 logistf 是否判为失败如实列出；(b) 替换的 Firth 函数必然失败",
    st5(r5b) && (r5b$est[hyp == "CH1"]$state != "confirmed" || r5b$est[hyp == "CH3b"]$state == "not_confirmed"),
    sprintf("(a) CH3b 拟合成功 %s、状态 %s；(b) CH3b 拟合成功 %s、状态 %s", r5$est[hyp == "CH3b"]$fit_ok, r5$est[hyp == "CH3b"]$state, r5b$est[hyp == "CH3b"]$fit_ok, r5b$est[hyp == "CH3b"]$state))
# S6 Holm 族中一个假设为负向关联（O3：OR 0.75 每 10 分钟，事件率 8%）
r6 <- c1_analyze(DS, sim(281006, a1 = 1.12, a2 = 1.10, a3 = 0.75, q3 = 0.08), boot = FALSE); show("S6 O3 负向关联（OR 0.75，事件率 8%）", r6)
e6 <- r6$est; k6 <- e6[hyp %in% c("CH2", "CH3a", "CH3b")][order(p)]; m6 <- nrow(k6); rej6 <- k6$p < ALPHA / (m6 - seq_len(m6) + 1); rej6 <- cumprod(rej6) == 1
rec("C6", "Holm 族中 CH3b 为负向关联：被 Holm 拒绝但不确认，程序继续（其后的假设照常按 Holm 判断）",
    e6[hyp == "CH1"]$state == "confirmed" && e6[hyp == "CH3b"]$or < 1 && rej6[k6$hyp == "CH3b"] && e6[hyp == "CH3b"]$state == "not_confirmed" &&
      all(e6[hyp %in% k6$hyp[rej6 & k6$or > 1]]$state == "confirmed"),
    sprintf("Holm 顺序 %s；P %s；拒绝 %s；状态 %s", paste(k6$hyp, collapse = " → "), paste(formatC(k6$p, format = "g", digits = 3), collapse = " / "),
            paste(rej6, collapse = "/"), paste(e6$state[1:4], collapse = "/")))
# C7 检验程序的边界情形（直接构造 P 值与方向）
h <- function(st, p = NA, b = NA) list(st = st, p = p, b = b)
t7 <- list(c1_procedure(list(CH1 = h("ok", .01, 1), CH2 = h("ok", .025, 1), CH3a = h("ok", .05 / 2, 1), CH3b = h("skip"))),
           c1_procedure(list(CH1 = h("ok", .01, 1), CH2 = h("fail"), CH3a = h("ok", .01, 1), CH3b = h("ok", .04, 1))),
           c1_procedure(list(CH1 = h("fail"), CH2 = h("ok", .001, 1), CH3a = h("ok", .001, 1), CH3b = h("ok", .001, 1))))
rec("C7", "严格小于：P = 0.025 恰等于 0.05/2 时不拒绝（随后停止）；失败的假设 P = 1（CH2 失败，CH3a 0.01 < 0.05/3 拒绝，CH3b 0.04 ≥ 0.05/2 停止）；CH1 拟合失败 → 未确认、其余未检验",
    identical(unname(t7[[1]]), c("confirmed", "not_confirmed", "not_confirmed", "skipped")) && identical(unname(t7[[2]]), c("confirmed", "not_confirmed", "confirmed", "not_confirmed")) &&
      identical(unname(t7[[3]]), c("not_confirmed", "not_tested", "not_tested", "not_tested")),
    paste(vapply(t7, paste, "", collapse = "/"), collapse = "；"))
# C9 R0 参照值：全精度（U26 结果文件），四舍五入后与方案常量表一致
rr <- r0_ref_load()
rec("C9", "R0 参照值取 U26 真实结局运行结果文件中的全精度 log OR 与 SE（两次运行的文件相同）；四舍五入后与方案常量表一致；全精度值与两位小数的对数确有差别",
    nrow(rr) == 8 && all(abs(rr$b - log(R0_REF$or)) < 0.005) && any(abs(rr$b - log(R0_REF$or)) > 1e-6) && all(abs(rr$se - R0_REF$se) < 5e-5),
    paste(sprintf("%s/%s %.5f (SE %.5f)", rr$hyp, rr$set, exp(rr$b), rr$se), collapse = "；"))
# C10 E 值的换算规则按观察事件比例逐个结局记录
ev1 <- r1$evalue
rec("C10", "E 值：观察事件比例 ≥15% 时先用平方根换算（主要情景 O1 约 25% → 换算），<15% 时直接用 OR（O2、O3 → 不换算）；规则逐个结局写进输出",
    ev1[outcome == "O1"]$sqrt_transform && !any(ev1[outcome %in% c("O2", "O3")]$sqrt_transform) && all(nzchar(ev1$rule)),
    paste(sprintf("%s %.3f %s", ev1$outcome, ev1$observed_prop, ifelse(ev1$sqrt_transform, "换算", "不换算")), collapse = "；"))
# C11 CH1 未确认、O3 少于 45 个事件：CH3b 的状态为「未检验」，另一列记为「按事件数本应跳过」
r11 <- c1_analyze(DS, sim(281011, a1 = 1 / 1.08, q3 = 0.015), boot = FALSE); show("S11 O1 负向关联且 O3 事件率 1.5%", r11)
e11 <- r11$est[hyp == "CH3b"]
rec("C11", "CH1 未确认时 CH3b 记为「未检验」，同时「按事件数本应跳过」一列为是（事件 <45）",
    r11$est[hyp == "CH1"]$state == "not_confirmed" && e11$state == "not_tested" && e11$skip_by_event_count && r11$events[["O3"]] < 45,
    sprintf("O3 事件 %d；CH3b 状态 %s；按事件数本应跳过 %s", r11$events[["O3"]], e11$state, e11$skip_by_event_count))
# C8 常量与方案一致
rec("C8", "常量：α 0.05；事件阈值 200 / 45；四大类 577 / 477 / 413 / 223；样条节点 1、15、73.9；bootstrap 2,000；R0 参照表 8 行",
    ALPHA == 0.05 && EV_FULL == 200 && EV_CORE == 45 && identical(unname(BIG4_N), c(577L, 477L, 413L, 223L)) && identical(KNOTS, c(1, 15, 73.9)) && NBOOT == 2000 && nrow(R0_REF) == 8)
n_ok <- sum(unlist(res)); n <- length(res)
writeLines(c(paste0("U28 模块 C1 程序检查（模拟结局；", format(Sys.time(), "%Y-%m-%d %H:%M"), "）"), out, sprintf("合计 %d 项，通过 %d 项，失败 %d 项", n, n_ok, n - n_ok), "",
             "## 各情景的完整结果（模拟结局）", "", TAB), file.path(OUT_DIR, "U9_tables", "U28_c1_tests.txt"), useBytes = TRUE)
