# ============================================================
# U28 模块 L 的单元测试（OSF v3.0 §6、§7）：合成数据，不读取任何病人数据
#   L1 四组划分；L2 报告门槛逐组判断（一个不一致组不足 40 人，另一个达标）；L3 零事件组只作描述并改用 Firth；L4 标记 OR 与比值
# 输出：output_safe/U9_tables/U28_l_tests.txt
# ============================================================
source("config.R"); source("R/U28_lib_c1.R"); source("R/U28_lib_l.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
g <- l_group(c(FALSE, TRUE, TRUE, FALSE), c(FALSE, TRUE, FALSE, TRUE))
rec("L1", "四组：都不标记 → 一致未标记；都标记 → 一致标记；只参照 → 只在参照规则下标记；只比较 → 只在比较规则下标记", identical(as.character(g), L_GROUPS))
set.seed(2828); n <- 1200
grp <- factor(c(rep(L_GROUPS[1], 800), rep(L_GROUPS[2], 310), rep(L_GROUPS[3], 30), rep(L_GROUPS[4], 60)), levels = L_GROUPS)
Xc <- cbind(age = rnorm(n, 60, 10), x2 = rbinom(n, 1, .5))
p <- plogis(-1.5 + c(0, .8, .5, .6)[as.integer(grp)] + 0.01 * (Xc[, 1] - 60)); y <- rbinom(n, 1, p)
a2 <- l_adjusted(grp, Xc, y, B = 200, seed = 1)
rec("L2", "报告门槛逐组判断：「只在参照规则下标记」30 人（<40）只作描述，「只在比较规则下标记」60 人且 ≥10 个事件 → 报告；两个一致组都报告",
    a2[组 == L_GROUPS[3]]$报告 != "报告" && is.na(a2[组 == L_GROUPS[3]]$标准化风险) && a2[组 == L_GROUPS[4]]$报告 == "报告" && !is.na(a2[组 == L_GROUPS[4]]$标准化风险) &&
      all(a2[组 %in% L_GROUPS[1:2]]$报告 == "报告"),
    sprintf("事件：%s；报告：%s", paste(a2$事件, collapse = "/"), paste(a2$报告, collapse = "/")))
y3 <- y; y3[grp == L_GROUPS[4]] <- 0L
a3 <- l_adjusted(grp, Xc, y3, B = 100, seed = 2)
rec("L3", "零事件组：模型改用 Firth；该组只作描述（不报标准化风险）", a3$方法[1] == "Firth" && a3[组 == L_GROUPS[4]]$报告 == "零事件，只作描述" && is.na(a3[组 == L_GROUPS[4]]$标准化风险),
    sprintf("方法 %s；%s", a3$方法[1], a3[组 == L_GROUPS[4]]$报告))
fr <- grp %in% L_GROUPS[c(2, 3)]; fc <- grp %in% L_GROUPS[c(2, 4)]
a4 <- l_flag_or(fr, fc, Xc, y, B = 200, seed = 3)
m1 <- glm(y ~ fr + Xc, family = binomial()); m2 <- glm(y ~ fc + Xc, family = binomial())
rec("L4", "标记 OR 与 glm 相同；两个 OR 之比 = OR_比较 / OR_参照；配对 bootstrap 的 CI 包含点估计",
    abs(a4$OR_参照 - exp(coef(m1)[2])) < 1e-6 && abs(a4$OR_比较 - exp(coef(m2)[2])) < 1e-6 && abs(a4$OR_比 - a4$OR_比较 / a4$OR_参照) < 1e-9 && a4$OR_比_lo <= a4$OR_比 && a4$OR_比 <= a4$OR_比_hi,
    sprintf("OR %.3f / %.3f；比 %.3f (%.3f–%.3f)", a4$OR_参照, a4$OR_比较, a4$OR_比, a4$OR_比_lo, a4$OR_比_hi))
rec("L5", "常量：不一致组的报告门槛 ≥40 人且 ≥10 个事件；bootstrap 2,000 次", L_MIN_N == 40 && L_MIN_EV == 10 && NBOOT == 2000)
n_ok <- sum(unlist(res)); nn <- length(res)
writeLines(c(paste0("U28 模块 L 单元测试（", format(Sys.time(), "%Y-%m-%d %H:%M"), "）"), out, sprintf("合计 %d 项，通过 %d 项，失败 %d 项", nn, n_ok, nn - n_ok)),
           file.path(OUT_DIR, "U9_tables", "U28_l_tests.txt"), useBytes = TRUE)
