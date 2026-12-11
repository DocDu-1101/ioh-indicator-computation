# ============================================================
# 重试包装（U_retry.R）单元测试：合成数据，不含任何患者数据
# a. 前两次失败、第三次成功：返回正确结果，重试计数为 2
# b. 三次都失败：返回失败标记，不抛出未捕获的错误
# c. 调用前后 .Random.seed 完全相同（包括被包装函数内部消耗随机数、以及出错重试的情形）
# d. 固定小数据：包装前后 glm / predict / glm.fit 的结果完全相同（差 ≤1e-12）
# ============================================================
suppressPackageStartupMessages(library(data.table))
source("U_retry.R")
res <- list(); out <- character()
check <- function(name, ok) { line <- sprintf("%s  %s", if (isTRUE(ok)) "PASS" else "FAIL", name); out <<- c(out, line); cat(line, "\n"); res[[name]] <<- isTRUE(ok) }

# a
retry_reset(); n_call <- 0L
flaky <- function(x) { n_call <<- n_call + 1L; if (n_call < 3L) stop("cannot change value of locked binding for 'FUN'"); x * 2 }
r <- retry_call(flaky, 21)
check("a1 two failures then success: correct value", identical(r, 42))
check("a2 retry count = 2", RETRY_STATS$retries == 2L && RETRY_STATS$max_retries == 2L && RETRY_STATS$failed == 0L)
check("a3 error messages recorded", length(RETRY_STATS$errors) == 2L && all(grepl("locked binding", RETRY_STATS$errors)))

# b
retry_reset()
r <- tryCatch(retry_call(function() stop("always fails")), error = function(e) "UNCAUGHT")
check("b1 three failures: failure marker returned, no uncaught error", is_retry_fail(r) && !identical(r, "UNCAUGHT"))
check("b2 three failures: retries = 2, failed = 1", RETRY_STATS$retries == 2L && RETRY_STATS$failed == 1L)
check("b3 retry_or_stop stops after three failures", inherits(tryCatch(retry_or_stop(function() stop("x")), error = function(e) e), "error"))

# c
set.seed(20261009); s0 <- .Random.seed
invisible(retry_call(function() glm(c(0, 1, 1, 0, 1) ~ c(1, 2, 3, 4, 5), family = binomial)))
check("c1 .Random.seed unchanged after a successful call", identical(.Random.seed, s0))
n_call <- 0L
invisible(retry_call(function() { runif(5); n_call <<- n_call + 1L; if (n_call < 2L) stop("transient"); 1 }))
check("c2 .Random.seed unchanged even if the wrapped call draws random numbers and is retried", identical(.Random.seed, s0))
invisible(retry_call(function() { runif(3); stop("always") }))
check("c3 .Random.seed unchanged after three failures", identical(.Random.seed, s0))
set.seed(1); a1 <- runif(3); set.seed(1); invisible(retry_call(function() glm(c(0, 1, 1, 0) ~ c(1, 2, 3, 4), family = binomial))); a2 <- runif(3)
check("c4 the random stream continues exactly as without the wrapper", identical(a1, a2))

# d
set.seed(7)
d <- data.table(y = rbinom(200, 1, 0.3), x = rnorm(200), z = factor(sample(c("a", "b", "c"), 200, TRUE)))
g1 <- glm(y ~ x + z, data = d, family = binomial)
g2 <- retry_call(function() glm(y ~ x + z, data = d, family = binomial))
check("d1 glm coefficients identical (≤1e-12)", max(abs(coef(g1) - coef(g2))) <= 1e-12)
nd <- copy(d)[, x := x + 1]
p1 <- predict(g1, nd, type = "response"); p2 <- retry_call(function() predict(g2, nd, type = "response"))
check("d2 predict identical (≤1e-12)", max(abs(p1 - p2)) <= 1e-12)
X <- model.matrix(~ x + z, d)
f1 <- glm.fit(X, d$y, family = binomial()); f2 <- retry_call(function() glm.fit(X, d$y, family = binomial()))
check("d3 glm.fit fitted values identical (≤1e-12)", max(abs(f1$fitted.values - f2$fitted.values)) <= 1e-12)

n_fail <- sum(!unlist(res))
writeLines(c(sprintf("重试包装单元测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)),
           "output_safe/U_retry_tests.txt")
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
