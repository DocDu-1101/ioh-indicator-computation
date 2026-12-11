# ============================================================
# U46：R18 指令第 4 节 S1（U42 的数字）。由 R/U46_supplement.R 读入；输入 C（补充材料）、A（在线档案），在全局中改写，并记下改动的行
#   A 部分：output_safe/U42_old_vs_new.md 中模块 M 的改变的格 → 中文精确数版的行与列 → 英文版同一行的行标签 → v8c 中同一队列小节的行；
#           核对 v8c 显示的值等于原值按同样小数位取整（与中文精确数版相同），再写入新值（同样小数位）。第 6 项的格是「估计值（区间）」整体（G3）
#   B 部分：原精确数版与更正后的精确数版逐行比较；改变的行在两份文件中逐字查找（也试 \_ 的写法），多处时按上下文连续相同的行数取唯一最长者
#   C1、C2：文字中的派生数字（定位表 C 部分）
# ============================================================
CHG <- list(supplement = integer(), archive = integer())
# ---------- A 部分 ----------
ON <- rd("output_safe/U42_old_vs_new.md"); ZH <- rd(file.path(PP, "U29_results_exact.md")); EN <- rd(file.path(PP, "en", "U29_results_exact_en.md")); stopifnot(length(ZH) == length(EN))
ACFG <- list(M_R0_item2.csv = list(item = 2, z = c(135, 144), sec = "##### Discovery cohort R0 (MOVER"), M_C_item2.csv = list(item = 2, z = c(252, 261), sec = "##### Confirmation cohort, population C (MOVER"),
  M_R0_item4.csv = list(item = 4, z = c(175, 217), sec = "##### Discovery cohort R0 (MOVER"), M_C_item4.csv = list(item = 4, z = c(292, 334), sec = "##### Confirmation cohort, population C (MOVER"),
  M_VDB_item4.csv = list(item = 4, z = c(409, 451), sec = "##### VitalDB (primary population"), M6_side_by_side.csv = list(item = 6, z = c(459, 500), sec = "##### Item 6: the databases side by side"))
ndec <- function(s) { m <- regmatches(s, regexpr("\\.[0-9]+", s)); if (length(m)) nchar(m) - 1L else 0L }
hs <- grep("^### `derived_local/U29_real/run1/", ON)
stopifnot(setequal(sub("^### `derived_local/U29_real/run1/([^`]+)`.*$", "\\1", ON[hs]), names(ACFG)))
AM <- list()
for (h in hs) {
  src <- sub("^### `derived_local/U29_real/run1/([^`]+)`.*$", "\\1", ON[h]); cf <- ACFG[[src]]; e <- which(seq_along(ON) > h & grepl("^##", ON))[1] - 1
  rows <- ON[(h + 1):e]; rows <- rows[startsWith(rows, "| ") & !startsWith(rows, "| 行 |")]
  a0 <- one(C, startsWith(C, cf$sec)); a1 <- sec_end(C, a0, 5)
  if (cf$item != 6) { ii <- which(seq_along(C) >= a0 & seq_along(C) <= a1 & startsWith(C, "**Item ")); b0 <- ii[startsWith(C[ii], sprintf("**Item %d: ", cf$item))][1]
    b1 <- ii[ii > b0][1]; a0 <- b0; a1 <- if (is.na(b1)) a1 else b1 - 1 }               # 同一队列小节中只取该项的表
  for (r in rows) {
    R <- cells(r); P <- strsplit(R[1], " / ", fixed = TRUE)[[1]]; k <- if (cf$item == 6) 3 else length(P)
    pre <- paste0("| ", paste(P[1:k], collapse = " | "), " |")
    zi <- seq(cf$z[1], cf$z[2]); zl <- zi[startsWith(ZH[zi], pre)][1]; stopifnot(!is.na(zl))
    hh <- max(zi[zi <= zl & grepl("^\\| (比较|规则|项) \\|", ZH[zi])]); ci <- match(R[2], cells(ZH[hh])); stopifnot(!is.na(ci))
    EC <- cells(EN[zl]); epre <- paste0("| ", paste(EC[1:k], collapse = " | "), " |")
    si <- a0:a1; ok <- startsWith(C[si], epre) | startsWith(C[si], esc(epre))
    if (cf$item == 6) ok <- ok & vapply(C[si], function(s) isTRUE(cells(s)[ci] == R[3]), TRUE)   # 第 6 项：估计值的表（另一张同名行的表是方向与重叠的判定）
    sl <- one(C[si], ok) + a0 - 1
    SC <- cells(C[sl]); stopifnot(rowstr(SC) == C[sl]); shown <- SC[ci]
    if (cf$item == 6) { stopifnot(shown == R[3]); nw <- R[4] } else {
      d <- ndec(shown); fm <- paste0("%.", d, "f"); stopifnot(shown == sprintf(fm, as.numeric(R[3])), cells(ZH[zl])[ci] == shown); nw <- sprintf(fm, as.numeric(R[4])) }
    SC[ci] <- nw; C[sl] <- rowstr(SC); CHG$supplement <- c(CHG$supplement, sl)
    AM[[length(AM) + 1]] <- data.frame(src = src, line_v8c = sl, label = paste(EC[1:k], collapse = " / "), col = cells(EN[hh])[ci], old = shown, new = nw, stringsAsFactors = FALSE)
  }
}
AM <- do.call(rbind, AM); stopifnot(nrow(AM) == 105)
for (j in seq_len(nrow(AM))) logx("S1-A", "supplement", encl(C, AM$line_v8c[j]), paste(AM$label[j], AM$col[j], AM$old[j]), AM$new[j])
# ---------- B 部分 ----------
BP <- list(c("U30_results_exact.md", "U42_rerun/J5/U30_results_exact_d3fix.md"), c("U31F_results_exact.md", "U42_rerun/J7/U31F_results_exact_d3fix.md"),
  c("U33_results_exact.md", "U42_rerun/J8/U33_results_exact_d3fix.md"), c("U34_results_exact.md", "U42_rerun/J9/U34_results_exact_d3fix.md"),
  c("U35_results_exact.md", "U42_rerun/J10/U35_results_exact_d3fix.md"))
DOC <- list(supplement = C, archive = A); BM <- list(); used <- character()
ctx <- function(x, k, O, N, i, dir) { j <- 0; repeat { a <- i + dir * (j + 1); b <- k + dir * (j + 1)
  if (a < 1 || a > length(O) || b < 1 || b > length(x) || !(x[b] %in% c(O[a], esc(O[a]), N[a], esc(N[a])))) break; j <- j + 1 }; j }
for (p in BP) {
  O <- rd(file.path(PP, p[1])); N <- rd(file.path(PP, p[2])); stopifnot(length(O) == length(N))
  for (i in which(O != N)) {
    cand <- do.call(rbind, lapply(names(DOC), function(d) { k <- which(DOC[[d]] == O[i] | DOC[[d]] == esc(O[i]))
      if (!length(k)) return(NULL); data.frame(d = d, k = k, s = sapply(k, function(kk) ctx(DOC[[d]], kk, O, N, i, -1) + ctx(DOC[[d]], kk, O, N, i, 1)), stringsAsFactors = FALSE) }))
    if (is.null(cand)) stop("B 部分：没有找到 ", p[1], " 第 ", i, " 行")
    best <- cand[cand$s == max(cand$s), ]; if (nrow(best) != 1 || best$s < 1) stop("B 部分：位置不唯一 ", p[1], " 第 ", i, " 行")
    key <- paste(best$d, best$k); if (key %in% used) stop("B 部分：同一行被定位两次 ", key); used <- c(used, key)
    x <- DOC[[best$d]]; x[best$k] <- if (x[best$k] == O[i]) N[i] else esc(N[i]); DOC[[best$d]] <- x
    CHG[[best$d]] <- c(CHG[[best$d]], best$k)
    BM[[length(BM) + 1]] <- data.frame(src = p[1], line_src = i, doc = best$d, line_v8c = best$k, context = best$s, n_cand = nrow(cand), stringsAsFactors = FALSE)
    logx("S1-B", best$d, encl(x, best$k), O[i], N[i])
  }
}
BM <- do.call(rbind, BM); stopifnot(nrow(BM) == 53); C <- DOC$supplement; A <- DOC$archive
# ---------- C1、C2 ----------
iC1 <- one(C, grepl("(discovery cohort 4,432, confirmation cohort 4,989, VitalDB 4,048 minutes)", C, fixed = TRUE))
C <- edit1(C, "(discovery cohort 4,432, confirmation cohort 4,989, VitalDB 4,048 minutes)", "(discovery cohort 4,433, confirmation cohort 4,989, VitalDB 4,048 minutes)", "S1-C1", "supplement")
C <- edit1(C, "after aggregation were 1,790, 2,147 and 2,238.", "after aggregation were 1,787, 2,143 and 2,238.", "S1-C1", "supplement")
iC2 <- one(A, grepl("aggregation 186/102/246)", A, fixed = TRUE))
A <- edit1(A, "aggregation 186/102/246)", "aggregation 186/103/245)", "S1-C2", "archive")
CHG$supplement <- c(CHG$supplement, iC1); CHG$archive <- c(CHG$archive, iC2)
# ---------- 有数字被替换的小节（### 一级）；插入在 R/U46_supplement.R 最后、所有替换之后 ----------
SECC <- unique(vapply(CHG$supplement, function(i) encl(C, i), "")); SECA <- unique(vapply(CHG$archive, function(i) encl(A, i), ""))
stopifnot(setequal(sub("^### (S11[.][1-6]) .*$", "\\1", SECC), paste0("S11.", c(1, 3:6))), setequal(sub("^### (A8[.][13]) .*$", "\\1", SECA), c("A8.1", "A8.3")))
# ---------- C3–C7：A12.17 的行号注所写的新行号（更正后的代码中核对） ----------
gsh <- function(tag) system2("git", c("show", paste0(tag, ":R/U28_lib_m.R")), stdout = TRUE)
L0 <- gsh("v3-prereal-freeze-r2"); L1 <- gsh("u42-d3fix-code-r1")
PAIRL <- rbind(c(64, 69), c(67, 72), c(161, 169), c(184, 192), c(185, 193), c(186, 194), c(189, 197), c(191, 199), c(224, 232))
stopifnot(all(L0[PAIRL[, 1]] == L1[PAIRL[, 2]]), startsWith(trimws(L1[69]), "m_points <- function(rd, win, floor_min = FALSE) {"), grepl("sign(nd_R0) == sign(nd_VDB)", L1[232], fixed = TRUE))
