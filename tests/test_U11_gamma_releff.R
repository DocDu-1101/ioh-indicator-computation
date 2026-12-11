# ============================================================
# U11 第 4、5 项的单元测试与故障注入测试（模拟结局；不读取真实结局）
#   G1 集中定义的 γ（OR）与方案第 2 稿 §3.2 完全相同：年龄每 10 岁 1.15；ASA 3 对 1–2 1.5；ASA 4–5 对 1–2 2.5；开放对腔镜/机器人 1.5；log 时长每单位 2.0
#   G2 P1、P2 设计矩阵每一列的 γ：上述数值逐项核对（误差 < 1e-12），mis（腔镜/机器人 = 1）的系数为 −log 1.5，术式组为 0，所有列都有定义
#   G3 γ 在结局生成中的方向与大小：P1 中只用 γ 生成结局（叠加 200 份），logistic 拟合的协变量系数与 γ 之差都在 3 个 SE 内
#   G4 模块 E（U11_moduleE.R）与模块 F（U11_T5_dev.R）都通过 gamma_for() 取 γ，脚本中没有另写的 γ 数值
#   G5 敏感性分析用的 γ = 0：zero = TRUE 时全部为 0
#   RE1 相对效率的计算：构造的重复结果中，版本 = 2 × 参照 + 常数 → 相对效率恰为 2；版本 = 参照 → 恰为 1
#   RE2 样条对比与独立写法一致：用 glm() 与 rcspline.eval 直接拟合，参照版本与 D1（逐起点拟合后平均）的 log OR(c 对 r) 之差 < 1e-8
#   RE3 版本暴露与参照完全相同时，各次重复的相对效率恰为 1
#   F3 故障注入：设计矩阵出现未定义 γ 的列（bmi）必须报错；F4 故障注入：把 ASA 3 的 OR 改为 1.6，G1 必须报不一致
# 输出：output_safe/U9_tables/U11_tests.txt
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
SPEC <- c(age_per10y = 1.15, asa3_vs_12 = 1.5, asa45_vs_12 = 2.5, open_vs_mis = 1.5, log_dur_per_unit = 2.0)   # 方案第 2 稿 §3.2 的原文数值
check_g1 <- function(G) identical(names(G), names(SPEC)) && all(G == SPEC)
rec("G1", "集中定义的 γ 与方案 §3.2 完全相同", check_g1(GAMMA_V2_OR), paste(sprintf("%s = %s", names(GAMMA_V2_OR), GAMMA_V2_OR), collapse = "；"))
G4x <- GAMMA_V2_OR; G4x[["asa3_vs_12"]] <- 1.6
rec("F4", "故障注入：ASA 3 的 OR 改为 1.6 后 G1 必须报不一致", !check_g1(G4x))

P1 <- load_P("P1"); P2 <- load_P("P2")
check_g2 <- function(P) { g <- gamma_for(colnames(P$Z)); e <- 1e-12
  pr <- grep("^proc", names(g), value = TRUE)
  ok <- abs(exp(10 * g[["age"]]) - 1.15) < e && abs(exp(g[["asa33"]]) - 1.5) < e && abs(exp(g[["asa34-5"]]) - 2.5) < e &&
        abs(exp(-g[["mis"]]) - 1.5) < e && g[["mis"]] < 0 && abs(exp(g[["log_dur"]]) - 2.0) < e && length(pr) > 0 && all(g[pr] == 0) &&
        identical(names(g), colnames(P$Z))
  list(ok = ok, txt = paste(sprintf("%s %.6f", names(g), g), collapse = "，")) }
for (P in list(P1, P2)) { k <- check_g2(P); rec("G2", paste0(P$code, " 设计矩阵各列的 γ"), k$ok, k$txt) }

# G3：只由 γ 生成结局（无暴露效应），叠加 200 份后拟合
g <- gamma_for(colnames(P1$Z)); eta <- drop(P1$Z %*% g); a <- alpha_for(eta)
set.seed(20261501); n <- nrow(P1$d); K <- 200; Y <- rbinom(n * K, 1, rep(plogis(a + eta), K)); X <- cbind(1, P1$Z)[rep(seq_len(n), K), , drop = FALSE]
f <- glm.fit(X, Y, family = binomial()); W <- f$fitted.values * (1 - f$fitted.values); se <- sqrt(diag(solve(crossprod(X, X * W))))
z <- (f$coefficients[-1] - g) / se[-1]
rec("G3", "P1 中按 γ 生成结局，拟合系数与 γ 一致（|z| < 3）", all(abs(z) < 3), sprintf("最大 |z| = %.2f（%s）；平均风险 %.3f", max(abs(z)), names(z)[which.max(abs(z))], mean(plogis(a + eta))))

src <- function(f) paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
nums <- "1\\.15|\\b2\\.5\\b|log\\(1\\.5\\)|log\\(2(\\.0)?\\)"
g4 <- vapply(c("U11_moduleE.R", "U11_T5_dev.R"), function(f) file.exists(f) && grepl("gamma_for(", src(f), fixed = TRUE) && grepl("U11_gamma.R", src(f), fixed = TRUE) &&
             !grepl(nums, gsub("#[^\n]*", "", src(f))), logical(1))
rec("G4", "模块 E 与模块 F 都从 U11_gamma.R 的 gamma_for() 取 γ，没有另写数值", all(g4), paste(names(g4), ifelse(g4, "是", "否"), collapse = "；"))
rec("G5", "敏感性分析 γ = 0（zero = TRUE）", all(gamma_for(colnames(P1$Z), zero = TRUE) == 0) && all(gamma_for(colnames(P2$Z), zero = TRUE) == 0))
blocked <- tryCatch({ gamma_for(c("age", "bmi")); FALSE }, error = function(e) TRUE)
rec("F3", "故障注入：未定义 γ 的协变量列（bmi）必须报错", blocked)

# RE1：构造的重复结果
set.seed(20261502); base <- CJ(rep = 1:40, r = T5_RS, c = T5_CS); base[, lor := rnorm(.N)]
SP <- rbind(base[, .(rep, version = "ref", r, c, lor)], base[, .(rep, version = "D3", r, c, lor = 2 * lor + 0.3)], base[, .(rep, version = "D1", r, c, lor)])
re <- rel_efficiency(SP, B = 50)
rec("RE1", "相对效率的计算（版本 = 2 × 参照 + 常数 → 2；版本 = 参照 → 1）", all(abs(re[version == "D3"]$rel_eff - 2) < 1e-12) && all(abs(re[version == "D1"]$rel_eff - 1) < 1e-12) &&
    all(re[version == "ref"]$rel_eff == 1), sprintf("D3 %.6f–%.6f；D1 %.6f–%.6f", min(re[version == "D3"]$rel_eff), max(re[version == "D3"]$rel_eff), min(re[version == "D1"]$rel_eff), max(re[version == "D1"]$rel_eff)))

# RE2：与独立写法比较
cal <- calibrate_beta(P1, "M1", gamma = g); pr <- plogis(cal$alpha + drop(P1$Z %*% g) + cal$beta * comp_vec(P1, "M1")); y <- gen_y(pr, 20261503)
sc <- spline_contrasts(P1, y)
indep <- function(v) { B <- Hmisc::rcspline.eval(P1$d[[v]], knots = c(1, 15, 73.9), inclx = TRUE); dd <- data.frame(y = y, P1$Z, s1 = B[, 1], s2 = B[, 2])
  b <- coef(glm(y ~ ., data = dd, family = binomial()))[c("s1", "s2")]
  Bp <- Hmisc::rcspline.eval(c(5, 10, 15, 30, 60), knots = c(1, 15, 73.9), inclx = TRUE); rownames(Bp) <- c(5, 10, 15, 30, 60)
  CJ(r = c(5, 10, 15), c = c(30, 60))[, lor_i := vapply(seq_len(.N), function(k) sum((Bp[as.character(c[k]), ] - Bp[as.character(r[k]), ]) * b), numeric(1))][] }
ir <- indep(P1$ref)[, version := "ref"]; i1 <- rbindlist(lapply(P1$fams$D1, indep))[, .(lor_i = mean(lor_i)), by = .(r, c)][, version := "D1"]
cmp <- merge(sc, rbind(ir, i1), by = c("version", "r", "c"))
rec("RE2", "样条对比与独立写法（glm + rcspline.eval）一致", nrow(cmp) == 12 && max(abs(cmp$lor - cmp$lor_i)) < 1e-8, sprintf("最大差 %.2e（%d 个对比）", max(abs(cmp$lor - cmp$lor_i)), nrow(cmp)))

# RE3：版本暴露与参照相同
P0 <- P1; P0$fams <- list(D3 = c(P1$ref, P1$ref))
SP3 <- rbindlist(lapply(1:10, function(s) spline_contrasts(P0, gen_y(pr, 20261510 + s))[, rep := s]))
re3 <- rel_efficiency(SP3, B = 20)
rec("RE3", "版本暴露与参照相同 → 相对效率恰为 1", all(abs(re3$rel_eff - 1) < 1e-12))

n_fail <- sum(!unlist(res))
writeLines(c(sprintf("U11 γ 与相对效率单元测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)),
           file.path(U9_DIR, "U11_tests.txt"))
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
