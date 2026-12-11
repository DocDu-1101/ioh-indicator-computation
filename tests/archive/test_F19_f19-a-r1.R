# ============================================================
# F19（方案 protocol/F19_plan.md §4，tag f19-plan-r1）的合成测例：期望值都能手算；不读任何真实数据
#   运行（仓库根目录，经 manuscript/_v18_build/rwait_r5.sh；不加 --vanilla，用项目的 renv 库）：F19_TEST_LABEL=run1 Rscript tests/test_F19.R
#   结果写 output_safe/F19/tests/test_F19_<标签>.txt（不含时间与路径；两次独立运行应逐字节相同）
#   A 部分：T1 kappa 手算；T2 包装与冻结 boot_net 逐字相同、kappa 百分位与直接计算相同；T3 成对差的计数；T4 遮挡；T5 存储写法
# ============================================================
if (nzchar(Sys.getenv("U_REAL_OUTCOME"))) stop("已拦截：测例不设口令，U_REAL_OUTCOME 不应设置")
LABEL <- Sys.getenv("F19_TEST_LABEL"); stopifnot(LABEL %in% c("run1", "run2"))
suppressPackageStartupMessages(library(data.table)); source("R/F19_lib.R")
lib <- tempfile(fileext = ".R"); stopifnot(identical(as.integer(system2("git", c("show", "v3-real-r1:R/U28_lib_m.R"), stdout = lib)), 0L))
EM <- new.env(); sys.source(lib, envir = EM, keep.source = FALSE)                    # 冻结的 boot_net、kappa2、reclass（tag v3-real-r1）
out <- character(); res <- logical()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); res <<- c(res, isTRUE(ok)); cat(line, "\n") }
eq <- function(a, b, tol = 1e-12) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = tol, check.attributes = FALSE))
mk <- function(n11, n10, n01, n00) list(ref = c(rep(TRUE, n11 + n10), rep(FALSE, n01 + n00)), comp = c(rep(TRUE, n11), rep(FALSE, n10), rep(TRUE, n01), rep(FALSE, n00)))

# ---------- T1 kappa 手算 ----------
x <- mk(3, 1, 2, 4)                                                                  # po = 0.7；pa = 0.4，pb = 0.5；pe = 0.5；kappa = 0.4
rec("T1a", "2×2（3、1、2、4）：kappa = 0.4", eq(EM$kappa2(x$ref, x$comp), 0.4), sprintf("%.15f", EM$kappa2(x$ref, x$comp)))
x <- mk(10, 0, 0, 30); rec("T1b", "完全一致（10、0、0、30）：kappa = 1", eq(EM$kappa2(x$ref, x$comp), 1))
x <- mk(0, 5, 5, 0); rec("T1c", "完全不一致且各半（0、5、5、0）：kappa = −1", eq(EM$kappa2(x$ref, x$comp), -1))
x <- mk(20, 0, 0, 0); rec("T1d", "全部同一类：期望一致率为 1，kappa 无定义（NA）", is.na(EM$kappa2(x$ref, x$comp)))
x <- mk(8, 2, 6, 34)                                                                  # n = 50；po = 42/50；pa = 10/50，pb = 14/50；pe = 0.2·0.28 + 0.8·0.72 = 0.632
rec("T1e", "2×2（8、2、6、34）：kappa = (0.84 − 0.632)/(1 − 0.632)", eq(EM$kappa2(x$ref, x$comp), (0.84 - 0.632) / (1 - 0.632)))

# ---------- T2 包装与冻结函数 ----------
set.seed(1); ref <- runif(200) < 0.3; comp <- ifelse(runif(200) < 0.15, !ref, ref)
w <- f19_boot(ref, comp, 2000, 20261102L, EM$kappa2); bn <- EM$boot_net(ref, comp, 2000, 20261102L)
rec("T2a", "包装的净差上下限与冻结 boot_net 逐字相同（identical）", identical(w$net, bn), sprintf("%.15f %.15f", bn[1], bn[2]))
set.seed(20261102L); idx <- replicate(2000, sample.int(200, 200, TRUE), simplify = FALSE)   # 直接计算：同一种子下逐次取下标，再算 kappa
kd <- vapply(idx, function(i) EM$kappa2(ref[i], comp[i]), 0)
rec("T2b", "包装的每次 kappa 与直接计算逐个相同", identical(w$kap, kd))
rec("T2c", "kappa 百分位区间（type 7）与直接计算相同", identical(unname(f19_kci(w$kap)[c("lo", "hi")]), as.list(unname(quantile(kd, c(.025, .975), type = 7)))))
rec("T2d", "包装的净差与直接计算逐个相同", identical(w$d, vapply(idx, function(i) mean(comp[i]) - mean(ref[i]), 0)))
x <- mk(20, 0, 0, 0); kk <- f19_kci(f19_boot(x$ref, x$comp, 50, 1L, EM$kappa2)$kap)
rec("T2e", "kappa 有无定义的重抽样时不给区间，只报次数（全部同一类：50 次都无定义）", !kk$ok && kk$n_undef == 50L && is.na(kk$lo))

# ---------- T3 成对差 ----------
x <- mk(3, 2, 1, 14)                                                                  # n = 20；参照标记 5，比较标记 4；标记变不标记 2，不标记变标记 1
r <- EM$reclass(x$ref, x$comp, rep(12, 20), 200, 7L)
rec("T3a", "冻结 reclass：n 20、参照 5、比较 4、标记变不标记 2、不标记变标记 1", identical(c(r$n, r$ref_flag, r$comp_flag, r$flag_to_not, r$not_to_flag), c(20L, 5L, 4L, 2L, 1L)))
rec("T3b", "差 = (4 − 5)/20 = −0.05", eq(r$net_diff, -0.05))
rec("T3c", "reclass 的区间与同一种子下的包装相同", identical(c(r$net_lo, r$net_hi), f19_boot(x$ref, x$comp, 200, 7L, EM$kappa2)$net))

# ---------- T4、T5 ----------
rec("T4", "遮挡：0、1、10、11、830、NA → 0、<11、<11、11、830、NA", identical(f19_mask(c(0, 1, 10, 11, 830, NA)), c("0", "<11", "<11", "11", "830", "NA")))
rec("T5", "存储写法：fwrite 的文字", identical(f19_txt(c(-0.147940074906367, 0.1, 1/3)), c("-0.147940074906367", "0.1", "0.333333333333333")))

dir.create(file.path("output_safe", "F19", "tests"), recursive = TRUE, showWarnings = FALSE)
writeLines(c("# F19 合成测例（tests/test_F19.R）", "", out, "", sprintf("通过 %d / %d", sum(res), length(res))), file.path("output_safe", "F19", "tests", sprintf("test_F19_%s.txt", LABEL)), useBytes = TRUE)
if (!all(res)) quit(status = 1)
