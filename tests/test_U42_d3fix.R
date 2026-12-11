# ============================================================
# U42：五分钟中位数一侧的沿用（m_segments_d3）的单元测试 M22–M26（计划 protocol/U42_plan.md 第 2.1 节；不改 tests/test_U28_m.R）
#   断言为更正后的结果：袖带值所在的这一分钟全部被同一个有效中位数窗口覆盖、且中位数 > 袖带值时，这个袖带值在本分钟没有被采用，不沿用
#   （方案 v3.0 §5 第 4–6 步；U28 第 4 条）。中位数 ≤ 袖带值（含相等）时照旧沿用
#   被测的 R/U28_lib_m.R 由环境变量 U42_LIB 指定（默认为 HEAD 的 R/U28_lib_m.R）；结果写 output_safe/U9_tables/U42_d3fix_tests_<U42_LABEL>.txt
#   时间单位：秒；窗口与读数都写成「分钟 × 60」。辅助函数 R()、WIN()、run1()、eq()、rec() 与 tests/test_U28_m.R 第 9–16 行相同
# ============================================================
LIB <- Sys.getenv("U42_LIB", file.path("R", "U28_lib_m.R")); LABEL <- Sys.getenv("U42_LABEL", "fixed")
source("config.R"); source("R_exposure_engine.R"); source("U_moduleA_engine.R"); source(LIB)
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
M <- 60
R <- function(id, tmin, map, src = "cuff", is_map = TRUE) data.table(LOG_ID = id, t = tmin * M, map = map, is_map = is_map, src = src)
WIN <- function(id, a, b) data.table(LOG_ID = id, eng_ws = a * M, eng_we = b * M, spec_lo = a * M, spec_we = b * M)
run1 <- function(rd, W, src = "spec", carry = 5, res = "full", sep = FALSE, kind = "eng", floor_min = FALSE) m_run(rd, m_windows(rd, W), kind, src, carry, res, sep, floor_min)
eq <- function(a, b, tol = 1e-9) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = tol, check.attributes = FALSE))
HU <- function(a) sprintf("H %.2f U %.2f", a$H, a$U)

# 共同的输入：时间窗 0–10 分钟；有创 0–4 分钟为 70 → 窗口 0–5 有效（中位数 70），窗口 5–10 无效；袖带值在 4 分钟（窗口 0–5 的最后一分钟）
art04 <- function(id) R(id, 0:4, rep(70, 5), "art")
# M22 未被采用的袖带值：袖带 60 < 中位数 70，4–5 分钟取 70；60 不沿用进 5–10 → H 0，U 5（冻结代码：沿用到 9 分钟，H 4，U 1）
a22 <- run1(rbind(art04("m22"), R("m22", 4, 60, "cuff")), WIN("m22", 0, 10), res = 0)
rec("M22", "未被采用的袖带值（袖带 60 < 中位数 70，在窗口 0–5 的最后一分钟；窗口 5–10 无效）不沿用：H = 0，U = 5", eq(a22$H, 0) && eq(a22$U, 5), HU(a22))
# M23 赢得末分钟的袖带值：袖带 80 > 中位数 70，4–5 分钟取 80，照旧沿用到 9 分钟（不低）→ H 0，U 1（不变）
a23 <- run1(rbind(art04("m23"), R("m23", 4, 80, "cuff")), WIN("m23", 0, 10), res = 0)
rec("M23", "赢得最后一分钟的袖带值（袖带 80 > 中位数 70）照旧沿用到 9 分钟：H = 0，U = 1（不变）", eq(a23$H, 0) && eq(a23$U, 1), HU(a23))
# M24 相等：袖带 70 = 中位数 70，按「袖带值被采用」照旧沿用 → H 0，U 1（不变）
a24 <- run1(rbind(art04("m24"), R("m24", 4, 70, "cuff")), WIN("m24", 0, 10), res = 0)
rec("M24", "袖带值与中位数相等（70）按被采用处理，照旧沿用到 9 分钟：H = 0，U = 1（不变）", eq(a24$H, 0) && eq(a24$U, 1), HU(a24))
# M25 15 分钟上限：M22 的输入，沿用上限 15 → 更正后 H 0，U 5（冻结代码：沿用到 10 分钟，H 5，U 0）
a25 <- run1(rbind(art04("m25"), R("m25", 4, 60, "cuff")), WIN("m25", 0, 10), carry = 15, res = 0)
rec("M25", "M22 的输入、沿用上限 15 分钟：未被采用的袖带值不沿用：H = 0，U = 5", eq(a25$H, 0) && eq(a25$U, 5), HU(a25))
# M26 下一窗口有效：有创 0–9 分钟为 70（两个窗口都有效）；袖带 60 在 4 分钟 → 全部被中位数覆盖：H 0，U 0（不变）
a26 <- run1(rbind(R("m26", 0:9, rep(70, 10), "art"), R("m26", 4, 60, "cuff")), WIN("m26", 0, 10), res = 0)
rec("M26", "下一个窗口有效（有创 0–9 分钟为 70）：袖带 60 不影响任何分钟：H = 0，U = 0（不变）", eq(a26$H, 0) && eq(a26$U, 0), HU(a26))

n_ok <- sum(unlist(res)); n <- length(res)
dir.create(file.path(OUT_DIR, "U9_tables"), showWarnings = FALSE, recursive = TRUE)
writeLines(c(sprintf("U42 m_segments_d3 单元测试（标签 %s；被测文件 %s，MD5 %s）", LABEL, if (LABEL == "frozen") "v3-prereal-freeze-r2:R/U28_lib_m.R（git show 导出）" else LIB, unname(tools::md5sum(LIB))),
             out, sprintf("合计 %d 项，通过 %d 项，失败 %d 项", n, n_ok, n - n_ok)), file.path(OUT_DIR, "U9_tables", sprintf("U42_d3fix_tests_%s.txt", LABEL)), useBytes = TRUE)
