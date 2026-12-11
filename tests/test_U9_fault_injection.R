# ============================================================
# v2.1 第一批（U9）的故障注入测试：对关键的比较逻辑人为制造差异，确认检查会报「不一致」
# （术语见 deviations.md 2026-10-11：以前所称的「阴性对照」今后统一称「故障注入测试」）
# 只用合成数据，不读任何患者数据。每项：正常输入 → 应报一致；注入故障 → 必须报不一致
# 运行：Rscript tests/test_U9_fault_injection.R（项目根目录）；输出 output_safe/U9_tables/U9_fault_injection_tests.txt
# ============================================================
suppressPackageStartupMessages({ library(data.table); library(rms) })
source("U9_tools.R"); source("U9_docx_text.R")
res <- list(); out <- character()
check <- function(id, what, inj, got, expect) {
  pass <- identical(got, expect)
  line <- sprintf("%s  [%s] %s｜改动：%s → 检查报告：%s（预期：%s）", if (pass) "PASS" else "FAIL", id, what, inj,
                  if (isTRUE(got)) "一致" else "不一致", if (isTRUE(expect)) "一致" else "不一致")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- pass
}

# 1. 数值比较（0b 的全部核对、点估计复核）
x <- c(0.0035267094, 1.101524, -2.5)
check("F1a", "same_num（容差 1e-10）", "无", same_num(x, x + 0, 1e-10), TRUE)
check("F1b", "same_num（容差 1e-10）", "第 2 个值 +1e-8", same_num(x, x + c(0, 1e-8, 0), 1e-10), FALSE)
check("F1c", "same_num（相对容差 1e-6，用于 7 位有效数字的 csv）", "第 1 个值乘以 (1 + 1e-5)", same_num(x, x * c(1 + 1e-5, 1, 1), 0, 1e-6), FALSE)
check("F1d", "same_num", "长度不同（少一个值）", same_num(x, x[-1], 1e-10), FALSE)

# 2. 稿件显示值 vs 重算值（一致性矩阵）
check("F2a", "same_disp（2 位小数）", "无：显示 1.10，重算 1.101524", same_disp("1.10", 1.101524, 2), TRUE)
check("F2b", "same_disp（2 位小数）", "重算值改为 1.106（应显示 1.11）", same_disp("1.10", 1.106, 2), FALSE)
check("F2c", "same_disp（千分位与负号）", "无：显示 \"1,258\"、\"−2.6\"", same_disp("1,258", 1258, 0) && same_disp("−2.6", -2.6, 1), TRUE)
check("F2d", "same_disp", "符号错误：显示 2.6，重算 −2.6", same_disp("2.6", -2.6, 1), FALSE)

# 3. 手算 Wald χ² 与 rms::anova（合成数据）
set.seed(1); n <- 600; d <- data.frame(xx = rexp(n, 1 / 20), z = rnorm(n)); d$y <- rbinom(n, 1, plogis(-1 + 0.02 * d$xx + 0.3 * d$z))
dd <- datadist(d); options(datadist = "dd")
f <- lrm(y ~ rcs(xx, 3) + z, data = d, x = TRUE, y = TRUE); j <- 2:3; b <- coef(f)[j]; V <- vcov(f)[j, j]
an <- anova(f)["xx", ]
check("F3a", "手算 Wald χ² vs rms::anova", "无", same_num(wald_chi2(b, V)["chi2"], an["Chi-Square"], 1e-8), TRUE)
check("F3b", "手算 Wald χ² vs rms::anova", "第 2 个样条系数 +1e-4", same_num(wald_chi2(b + c(0, 1e-4), V)["chi2"], an["Chi-Square"], 1e-8), FALSE)

# 4. 由基函数复算的对比 vs rms::contrast
kn <- f$Design$parms$xx; ct <- contrast(f, list(xx = c(10, 30, 60)), list(xx = c(0, 0, 0)))
check("F4a", "rcs_contrast vs rms::contrast（log OR 与 SE）", "无", same_num(rcs_contrast(c(10, 30, 60), 0, kn, b, V)[, "est"], ct$Contrast, 1e-10) &&
      same_num(rcs_contrast(c(10, 30, 60), 0, kn, b, V)[, "se"], ct$SE, 1e-10), TRUE)
check("F4b", "rcs_contrast vs rms::contrast", "第 3 个节点 +0.5 分钟", same_num(rcs_contrast(c(10, 30, 60), 0, kn + c(0, 0, 0.5), b, V)[, "est"], ct$Contrast, 1e-10), FALSE)

# 5. 小格子隐藏（0b 第 3 项）：任何 1–10 的组合都不能由公开计数相减得出
cells <- c(z = 149, a = 290, b = 7, c = 200, d = 30, e = 22, f = 32)
Q <- list(`0` = "z", `>0 且 <15` = c("a", "b"), `15 至 <73.9` = c("c", "d", "e"), `≥73.9` = "f", `≥10` = c("b", "c", "d", "e", "f"), `≥30` = c("d", "e", "f"), `≥60` = c("e", "f"))
shown <- suppress_counts(cells, Q)
leak <- function(shown) { vis <- names(shown)[!shown %in% c("<11", "隐藏")]; Mv <- rbind(t(vapply(Q[vis], function(s) as.numeric(names(cells) %in% s), numeric(7))), 1)
  r0 <- qr(Mv)$rank; any(unlist(lapply(1:7, function(k) apply(combn(7, k), 2, function(S) { v <- sum(cells[S]); v >= 1 && v < 11 && qr(rbind(Mv, as.numeric(1:7 %in% S)))$rank == r0 })))) }
check("F5a", "suppress_counts：隐藏后不能相减得出 1–10", "无（[10,15) 格子为 7）", !leak(shown), TRUE)
check("F5b", "suppress_counts：隐藏后不能相减得出 1–10", "关闭隐藏（全部公开）", !leak(setNames(as.character(vapply(Q, function(s) sum(cells[s]), 0)), names(Q))), FALSE)
hp <- hide_part(c(450, 12, 5, 40, 3))
check("F5c", "hide_part：被隐藏格子的合计 ≥11", "无（两个小格子合计 8，须再隐藏一个）", sum(c(450, 12, 5, 40, 3)[hp %in% c("<11", "隐藏")]) >= 11 && sum(hp %in% c("<11", "隐藏")) >= 2, TRUE)
check("F5d", "hide_part：被隐藏格子的合计 ≥11", "改为只按 <11 显示（不补充隐藏）", { s <- ifelse(c(450, 12, 5, 40, 3) < 11, "<11", "x"); sum(c(450, 12, 5, 40, 3)[s == "<11"]) >= 11 }, FALSE)

# 6. 一致性指标（T1）：已知 2×2 表的 κ
k0 <- agree_from_counts(40, 10, 5, 45)                       # po = 0.85，pe = 0.5 → κ = 0.70
check("F6a", "κ、灵敏度、特异度（已知 2×2：40/10/5/45）", "无", same_num(k0[, c("kappa", "sens", "spec")], c(0.70, 0.80, 0.90), 1e-12), TRUE)
check("F6b", "κ、灵敏度、特异度", "交换假阴性与假阳性（10 ↔ 5）", same_num(agree_from_counts(40, 5, 10, 45)[, c("kappa", "sens", "spec")], c(0.70, 0.80, 0.90), 1e-12), FALSE)

# 7. 换算规则：累计计数实现 vs 朴素实现（200 组随机数据，含大量 0 与并列）
set.seed(2)
eqv <- function(rule_fast, rule_naive, bug = 0) all(replicate(200, { n <- sample(30:200, 1)
  X <- round(rexp(n, 1 / 15) * rbinom(n, 1, 0.8)); W <- pmax(0, round(X + rnorm(n, 0, 4))); t <- sample(c(5, 10, 15, 30, 60), 1)
  isTRUE(all.equal(rule_fast(X, W, t) + bug, rule_naive(X, W, t))) }))
check("F7a", "rule_eqpct：累计计数 vs 朴素实现", "无", eqv(rule_eqpct, rule_eqpct_naive), TRUE)
check("F7b", "rule_kappa：累计计数 vs 朴素实现", "无", eqv(rule_kappa, rule_kappa_naive), TRUE)
check("F7c", "rule_kappa：累计计数 vs 朴素实现", "快速实现的阈值 +1 分钟", eqv(rule_kappa, rule_kappa_naive, bug = 1), FALSE)

# 8. 判定规则的边界（deviations.md 2026-10-11 事先写定）
check("F8a", "判定边界", "无：κ 0.80、灵敏度 0.90、特异度 0.90 → 可迁移；κ 0.60 → 部分；κ 0.5999 → 不可；κ 0.85 但灵敏度 0.89 → 部分",
      transport_verdict(0.80, 0.90, 0.90) == "可迁移" && transport_verdict(0.60, 1, 1) == "部分可迁移" && transport_verdict(0.5999, 1, 1) == "不可迁移" &&
      transport_verdict(0.85, 0.89, 0.95) == "部分可迁移", TRUE)
check("F8b", "判定边界", "κ 0.7999（低于 0.80）仍要求判为可迁移", transport_verdict(0.7999, 0.95, 0.95) == "可迁移", FALSE)

# 9. λc（T2）：W = X + 独立误差时 λc ≈ Var(X|Z)/(Var(X|Z) + σ²)；W = X 时 λc = 1
set.seed(3); n <- 20000; Z <- cbind(z1 = rnorm(n), z2 = rbinom(n, 1, 0.4)); X <- 2 * Z[, 1] + rnorm(n, 0, 3); W <- X + rnorm(n, 0, 2)
check("F9a", "lambda_c 与理论值 9/13（容差 0.02）", "无", abs(lambda_c(X, W, Z) - 9 / 13) < 0.02, TRUE)
check("F9b", "lambda_c 与理论值 9/13（容差 0.02）", "W 的误差 SD 由 2 改为 3（理论值应变为 0.5）", abs(lambda_c(X, X + rnorm(n, 0, 3), Z) - 9 / 13) < 0.02, FALSE)
check("F9c", "lambda_c：W = X", "无", same_num(lambda_c(X, X, Z), 1, 1e-10), TRUE)

# 10. 区间重建核对（same_table）：重建结果与已保存结果逐项比较
T0 <- data.table(LOG_ID = rep(c("a", "b"), each = 3), version = "D1", phase = rep(0:2, 2), min_below = c(1, 2, 3, 4, 5, 6), longest_censored = c(TRUE, FALSE, TRUE, TRUE, FALSE, FALSE))
check("F10a", "same_table", "无（行顺序打乱）", same_table(T0, T0[c(6, 1, 5, 2, 4, 3)], c("LOG_ID", "version", "phase")), TRUE)
check("F10b", "same_table", "一个数值 +1e-6", same_table(T0, copy(T0)[2, min_below := min_below + 1e-6], c("LOG_ID", "version", "phase")), FALSE)
check("F10c", "same_table", "删去一行", same_table(T0, T0[-4], c("LOG_ID", "version", "phase")), FALSE)
check("F10d", "same_table", "一个逻辑值翻转", same_table(T0, copy(T0)[1, longest_censored := FALSE], c("LOG_ID", "version", "phase")), FALSE)

# 11. 数字模板定位（一致性矩阵）：稿件原文改动后模板必须找不到；数字记号的切分
txt <- "Of 730 patients, 183 (25.1%) had prolonged stay (1 in-hospital death)."
tr <- tpl_re("Of {730} patients, {183} ({25.1}%) had prolonged stay ({1} in-hospital death)")
check("F11a", "数字模板在原文中定位", "无", grepl(tr$re, txt, perl = TRUE), TRUE)
check("F11b", "数字模板在原文中定位", "原文中 25.1 改为 25.2", grepl(tr$re, sub("25.1", "25.2", txt, fixed = TRUE), perl = TRUE), FALSE)
tk <- num_tokens("OR 1.21 (0.82-1.29); (-2.6 to 16.2); 423-1,258 minutes; ICD-9 150-157 or 159, C15; 57%-83%")$tok
check("F11c", "数字记号切分（区间号不当负号；千分位；字母后的数字不计）", "无",
      identical(tk, c("1.21", "0.82", "1.29", "-2.6", "16.2", "423", "1,258", "9", "150", "157", "159", "57", "83")), TRUE)   # 「ICD-9」中的 9 是记号（矩阵中由排除模板「ICD-{9}」归类）；「C15」中的 15 不是
check("F11d", "数字记号切分", "期望结果中把区间号当作负号（-1.29）", identical(tk[3], "-1.29"), FALSE)

n_fail <- sum(!unlist(res))
writeLines(c(sprintf("U9 故障注入测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)),
           file.path(U9_DIR, "U9_fault_injection_tests.txt"))
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
