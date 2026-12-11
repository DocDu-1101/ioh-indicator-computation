# ============================================================
# U12 的单元测试与故障注入测试（合成数据或只读协变量；不读取任何结局）
#   V1–V3 GVIF：单自由度项 = 1/(1 − R²)；分类变量的 GVIF 与对比编码无关；正交设计 = 1
#   C1–C3 Cramér's V：完全关联 = 1；独立 = 0；2×2 表 = |φ|
#   E1 η² = lm 的 R²（单个与三个分类变量）；K1 正交列的条件数 = 1
#   R1–R3 RE_v（方案第 3 稿 §3.5）：(i) 版本与参照相同 → 1；(ii) 真值对比减半、SE 不变 → 0.25；(iii) 对比与 SE 同比例缩放 → 1；R4 ψ_ref = 0（M0）→ 不定义
#   S1 E3（U11_moduleE.R，方案第 3 稿 §2.3）：网格为 0–60 分钟；与独立写法（glm + rcspline.eval，曲线减去其在 r 的值）一致；版本与参照相同 → 0
#   Γ1–Γ3 gamma_for：female（性别）= 0；合并症不声明 → 报错；声明 extra_zero = "^dx_" → 0
#   P1 不读结局的人群加载（pop_R0）不含任何结局列
#   G1–G8 模块 H、I 的结局保护 u12_mode()（同 U10 的 8 项）；G9–G12 以 real 模式运行 U12_moduleH.R / U12_moduleI.R 时，无口令或 v1.1 口令必须在读取数据前被拦截
# 输出：output_safe/U9_tables/U12_tests.txt
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U9_tools.R"); source("U9b_lib.R")
source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
set.seed(20261801)
# ---------- GVIF ----------
n <- 500; x1 <- rnorm(n); x2 <- 0.6 * x1 + rnorm(n); x3 <- 0.3 * x1 - 0.5 * x2 + rnorm(n)
X <- cbind(x1, x2, x3); g <- gvif(X, c("x1", "x2", "x3"))
vif <- vapply(1:3, function(j) 1 / (1 - summary(lm(X[, j] ~ X[, -j]))$r.squared), numeric(1))
rec("V1", "单自由度项：GVIF = 1/(1 − R²)", max(abs(g$GVIF - vif)) < 1e-10, sprintf("最大差 %.1e", max(abs(g$GVIF - vif))))
f <- factor(sample(c("a", "b", "c"), n, TRUE)); x4 <- as.numeric(f == "b") + rnorm(n)
d <- data.frame(f, x1, x4)
M1 <- model.matrix(~ f + x1 + x4, d); M2 <- model.matrix(~ f + x1 + x4, d, contrasts.arg = list(f = "contr.sum"))
a <- c("f", "f", "x1", "x4"); g1 <- gvif(M1[, -1], a); g2 <- gvif(M2[, -1], a)
rec("V2", "分类变量的 GVIF 与对比编码无关（treatment vs sum）", max(abs(g1$GVIF - g2$GVIF)) < 1e-10, sprintf("f 的 GVIF %.4f / %.4f", g1$GVIF[1], g2$GVIF[1]))
Q <- qr.Q(qr(matrix(rnorm(n * 3), n, 3))); Q <- scale(Q, scale = FALSE)
rec("V3", "正交（零相关）设计 → GVIF = 1", max(abs(gvif(svd(Q)$u, c("a", "b", "c"))$GVIF - 1)) < 1e-8)
# ---------- Cramér's V、η²、条件数 ----------
u <- rep(c("p", "q", "r"), each = 30)
rec("C1", "完全关联 → V = 1", abs(cramers_v(u, u) - 1) < 1e-12)
ii <- expand.grid(a = c("p", "q"), b = c("x", "y", "z")); w <- c(10, 30, 20, 60, 5, 15)            # 行比例 1:3，与列独立
A <- rep(ii$a, w); B <- rep(ii$b, w)
rec("C2", "独立（各格 = 行合计 × 列合计 / n）→ V = 0", abs(cramers_v(A, B)) < 1e-12)
t2 <- matrix(c(30, 10, 15, 45), 2); phi <- (t2[1, 1] * t2[2, 2] - t2[1, 2] * t2[2, 1]) / sqrt(prod(rowSums(t2)) * prod(colSums(t2)))
aa <- rep(c(1, 2, 1, 2), c(t2)); bb <- rep(c(1, 1, 2, 2), c(t2))
rec("C3", "2×2 表：V = |φ|", abs(cramers_v(aa, bb) - abs(phi)) < 1e-12, sprintf("V = %.4f，|φ| = %.4f", cramers_v(aa, bb), abs(phi)))
yv <- rnorm(n) + as.numeric(f); f2 <- factor(sample(1:4, n, TRUE)); f3 <- factor(sample(1:2, n, TRUE))
rec("E1", "η² = lm 的 R²（单个与三个分类变量）", abs(eta2(yv, f) - summary(lm(yv ~ f))$r.squared) < 1e-12 &&
    abs(eta2(yv, f, f2, f3) - summary(lm(yv ~ f + f2 + f3))$r.squared) < 1e-12)
rec("K1", "正交列（含截距方向）→ 条件数 = 1", abs(cond_number(qr.Q(qr(cbind(1, matrix(rnorm(n * 3), n, 3))))) - 1) < 1e-8)
# ---------- RE ----------
mk <- function(ver_lor, psi_v) { base <- CJ(rep = 1:60, r = c(5, 10, 15), c = c(30, 60)); set.seed(7); base[, lor := rnorm(.N, 0.4, 0.2)]
  SP <- rbind(base[, .(rep, version = "ref", r, c, lor)], base[, .(rep, version = "D3", r, c, lor = ver_lor(lor))])
  TR <- rbind(unique(base[, .(r, c)])[, .(version = "ref", r, c, psi = 0.4)], unique(base[, .(r, c)])[, .(version = "D3", r, c, psi = psi_v)])
  rel_eff_wald(SP, TR, B = 20)[version == "D3"]$RE }
rec("R1", "(i) 版本与参照完全相同 → RE = 1", all(abs(mk(identity, 0.4) - 1) < 1e-12))
rec("R2", "(ii) 真值对比减半、SE 不变 → RE = 0.25", all(abs(mk(function(l) l + 0.1, 0.2) - 0.25) < 1e-12))
rec("R3", "(iii) 对比与 SE 同比例缩放（× 0.5）→ RE = 1", all(abs(mk(function(l) 0.5 * l, 0.2) - 1) < 1e-12))
base <- CJ(rep = 1:20, r = 15, c = 60); base[, lor := rnorm(.N)]
re0 <- rel_eff_wald(rbind(base[, .(rep, version = "ref", r, c, lor)], base[, .(rep, version = "D3", r, c, lor)]),
                    data.table(version = c("ref", "D3"), r = 15, c = 60, psi = 0), B = 5)
rec("R4", "ψ_ref = 0（M0）→ RE 不定义（NA）", all(is.na(re0$RE)))
# ---------- E3（U11_moduleE.R）----------
Sys.setenv(U11E_LIB_ONLY = "1"); EE <- new.env(); sys.source("U11_moduleE.R", envir = EE); Sys.unsetenv("U11E_LIB_ONLY")
set.seed(20261802); n <- 600; xr <- rgamma(n, 1.2, 1 / 20); z <- rnorm(n)
xv <- pmax(0, xr - 5 + rnorm(n, 0, 4)); xv2 <- pmax(0, xr - 4 + rnorm(n, 0, 4))
y <- rbinom(n, 1, plogis(-1.5 + 0.02 * xr + 0.3 * z))
Pn <- list(d = data.table(R1_0 = xr, D3_1 = xv, D3_2 = xv2), ref = "R1_0", fams = list(D3 = c("D3_1", "D3_2")), Z = cbind(1, z))
DS <- EE$prep_design(Pn); est <- EE$estimate(Pn, DS, y, seq_len(n))
indep <- function(v, r) { B <- Hmisc::rcspline.eval(Pn$d[[v]], knots = c(1, 15, 73.9), inclx = TRUE); b <- coef(glm(y ~ z + B, family = binomial))[3:4]
  G <- Hmisc::rcspline.eval(0:60, knots = c(1, 15, 73.9), inclx = TRUE); Br <- Hmisc::rcspline.eval(r, knots = c(1, 15, 73.9), inclx = TRUE)
  drop(G %*% b) - sum(Br * b) }
e3i <- vapply(c(5, 10, 15), function(r) max(abs((indep("D3_1", r) + indep("D3_2", r)) / 2 - indep("R1_0", r))), numeric(1))
e3c <- est[paste0("D3.E3_maxabs_r", c(5, 10, 15))]
rec("S1", "E3：网格 0–60 分钟，与独立写法一致（版本按起点平均）", identical(EE$GRID, 0:60) && max(abs(e3c - e3i)) < 1e-8, sprintf("最大差 %.1e；E3（r = 15）= %.4f", max(abs(e3c - e3i)), e3c[3]))
P0 <- Pn; P0$fams <- list(D3 = c("R1_0")); DS0 <- EE$prep_design(P0); est0 <- EE$estimate(P0, DS0, y, seq_len(n))
rec("S2", "E3：版本与参照相同 → 0", all(abs(est0[grep("E3_maxabs", names(est0))]) < 1e-12))
# ---------- γ ----------
rec("Γ1", "gamma_for：female（性别）= 0", gamma_for(c("age", "female"))[["female"]] == 0)
rec("Γ2", "gamma_for：合并症未声明 → 报错", tryCatch({ gamma_for(c("age", "dx_htn")); FALSE }, error = function(e) TRUE))
rec("Γ3", "gamma_for：声明 extra_zero = \"^dx_\" → 合并症为 0，其他值不变", all(gamma_for(c("dx_htn", "dx_ckd"), extra_zero = "^dx_") == 0) &&
    identical(unname(gamma_for(c("age", "asa33"), extra_zero = "^dx_")), unname(gamma_for(c("age", "asa33")))))
# ---------- 不读结局 ----------
p0 <- pop_R0(FALSE)
rec("P1", "不读结局的人群加载（pop_R0）不含任何结局列", nrow(p0) == 730 && !any(names(p0) %in% OUTCOME_COLS_ANALYSIS))
# ---------- 结局保护 ----------
R <- file.path(R.home("bin"), "Rscript")
probe <- function(phrase, mode, script = NULL) {
  code <- if (is.null(script)) 'source("U12_lib.R"); m <- tryCatch(u12_mode(), error = function(e) "BLOCKED"); cat("RESULT=", m, "\n", sep = "")'
          else sprintf('r <- tryCatch({ source("%s"); "RAN" }, error = function(e) if (grepl("已拦截", conditionMessage(e))) "BLOCKED" else paste("ERROR", conditionMessage(e))); cat("RESULT=", r, "\n", sep = "")', script)
  tf <- tempfile(fileext = ".R"); writeLines(code, tf)
  if (is.na(phrase)) Sys.unsetenv("U_REAL_OUTCOME") else Sys.setenv(U_REAL_OUTCOME = phrase)
  if (is.na(mode)) Sys.unsetenv("U12_MODE") else Sys.setenv(U12_MODE = mode)
  o <- suppressWarnings(system2(R, tf, stdout = TRUE, stderr = TRUE)); Sys.unsetenv(c("U_REAL_OUTCOME", "U12_MODE"))
  r <- sub("^RESULT=", "", grep("^RESULT=", o, value = TRUE)[1]); if (is.na(r)) "NO_RESULT" else r }
cases <- list(list("G1", "未设置口令，real 模式", NA, "real", "BLOCKED"), list("G2", "v1.1 的口令，real 模式", "YES_AFTER_OSF", "real", "BLOCKED"),
  list("G3", "大小写不对，real 模式", "yes_after_osf_v2", "real", "BLOCKED"), list("G4", "口令后多一个空格，real 模式", "YES_AFTER_OSF_V2 ", "real", "BLOCKED"),
  list("G5", "正确口令，real 模式（只检查放行，不运行）", "YES_AFTER_OSF_V2", "real", "real"), list("G6", "正确口令，模式 permuted", "YES_AFTER_OSF_V2", "permuted", "permuted"),
  list("G7", "未设置模式（默认）", NA, NA, "permuted"), list("G8", "未知模式名", NA, "realx", "BLOCKED"))
for (cs in cases) { got <- probe(cs[[3]], cs[[4]]); rec(cs[[1]], paste0("u12_mode：", cs[[2]]), identical(got, cs[[5]]), paste0("结果 ", got)) }
mt <- function(f) if (file.exists(f)) unname(tools::md5sum(f)) else "无"
before <- vapply(file.path(OUT_DIR, c("U12_moduleH_dryrun.md", "U12_moduleI_dryrun.md", "U12_moduleH_results.md", "U12_moduleI_results.md")), mt, "")
g9 <- probe(NA, "real", "U12_moduleH.R"); g10 <- probe("YES_AFTER_OSF", "real", "U12_moduleH.R")
g11 <- probe(NA, "real", "U12_moduleI.R"); g12 <- probe("YES_AFTER_OSF", "real", "U12_moduleI.R")
after <- vapply(file.path(OUT_DIR, c("U12_moduleH_dryrun.md", "U12_moduleI_dryrun.md", "U12_moduleH_results.md", "U12_moduleI_results.md")), mt, "")
rec("G9", "U12_moduleH.R，real 模式无口令 → 拦截", g9 == "BLOCKED", g9); rec("G10", "U12_moduleH.R，real 模式 v1.1 口令 → 拦截", g10 == "BLOCKED", g10)
rec("G11", "U12_moduleI.R，real 模式无口令 → 拦截", g11 == "BLOCKED", g11); rec("G12", "U12_moduleI.R，real 模式 v1.1 口令 → 拦截", g12 == "BLOCKED", g12)
rec("G13", "被拦截的运行没有写出或改动任何模块 H、I 的输出文件", identical(before, after))
n_fail <- sum(!unlist(res))
writeLines(c(sprintf("U12 单元测试与故障注入测试    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)), file.path(U9_DIR, "U12_tests.txt"))
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
