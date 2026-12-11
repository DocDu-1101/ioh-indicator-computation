# ============================================================
# U66（R25 指令第 4 步）：补充材料 S12.0（三个队列的汇总表）逐格核对的函数；由 R/U66_s12_0_check.R 与 99_verify.R 的 V67d 读入（source），本文件只定义函数
#   u66_s12_0(S0, SP, LDIR)：S0 = S12.0 的各行（R25_S12_0_summary_tables.md 或补充材料中 S12.0 一节），SP = 补充材料全文（取 S12.1、S10.2、S3.1、Table S4.0），
#     LDIR = 模块 L 结果所在目录（v3-real-r1：derived_local/U29_real/run1；只读 L_<C|R0|VDB>_<primary|secondary>_<adjusted|flag_or|describe>.csv 这些汇总表）
#   返回每一格一行：表、行名、队列、S12.0 中写的、由模块 L 算出的期望、是否相同、与 S12.1 是否一致
#   取整：四舍五入（.5 进位），同 V8c 与 S12.4（例如 0.835 写 0.83：模块 L 的原值小于 0.835）；比例为百分数一位，OR 两位；粗风险 = S12.1 的事件数 / 人数
#   S12.0c：每一格对照所注出处（S10.2 的 CH1 一行、S3.1 的 OR per 10 minutes 一行、Table S4.0 的 B 与 §2.6 两行）中写的数
# ============================================================
u66_s12_0 <- function(S0, SP, LDIR) {
  rhu <- function(v, d) sign(v) * floor(abs(v) * 10^d + 0.5 + 1e-9) / 10^d
  f1 <- function(x) sprintf("%.1f", rhu(100 * x, 1)); f2 <- function(x) sprintf("%.2f", rhu(x, 2)); f3 <- function(x) sprintf("%.3f", rhu(x, 3))
  fn <- function(x) formatC(as.integer(x), big.mark = ",", format = "d")
  nd <- function(s) gsub("-", "–", s, fixed = TRUE)
  G <- c(un = "一致未标记", fl = "一致标记", ref = "只在参照规则下标记", cmp = "只在比较规则下标记")
  GE <- c(un = "Concordant not flagged", fl = "Concordant flagged", ref = "Flagged only under the reference rule", cmp = "Flagged only under the comparison rule")
  COH <- c(C = "Confirmation cohort (MOVER)", R0 = "Discovery cohort (MOVER)", VDB = "VitalDB")
  S1H <- c(C = "##### Population C (n = 1,690): ", R0 = "##### Discovery cohort R0 (n = 730): ", VDB = "##### VitalDB (n = 1,363): ")
  rdl <- function(p, k, w) data.table::fread(file.path(LDIR, sprintf("L_%s_%s_%s.csv", p, k, w)), encoding = "UTF-8")
  # ---------- S12.1（补充材料）中的三张表 ----------
  a <- which(startsWith(SP, "### S12.1 ")); b <- which(startsWith(SP, "### S12.2 ")); stopifnot(length(a) == 1, length(b) == 1); S12 <- SP[a:(b - 1)]
  tab_after <- function(h, mark, hdr) { t0 <- h + which(S12[(h + 1):length(S12)] == mark)[1]; i <- t0 + 1; while (!startsWith(S12[i], hdr)) i <- i + 1
    i <- i + 2; r <- character(); while (i <= length(S12) && startsWith(S12[i], "| ")) { r <- c(r, S12[i]); i <- i + 1 }; lapply(strsplit(r, "|", fixed = TRUE), function(z) trimws(z)[-1]) }
  s121 <- function(p, k) { h <- which(S12 == paste0(S1H[[p]], k, " contrast")); stopifnot(length(h) == 1)
    d1 <- tab_after(h, "**Description of the four groups**", "| Group | n | Minutes <65"); d2 <- tab_after(h, "**Description of the four groups**", "| Group | n | Lowest one-minute MAP")
    sr <- tab_after(h, "**Standardized risks (g-computation)**", "| Group | n | Events |"); orr <- tab_after(h, "**ORs of the two flags and their ratio**", "| OR, reference flag |")
    list(min65 = setNames(vapply(d1, `[`, "", 3), vapply(d1, `[`, "", 1)), o1 = setNames(vapply(d2, `[`, "", 8), vapply(d2, `[`, "", 1)),
         sr = setNames(lapply(sr, function(z) z[c(2, 3, 5, 6, 7, 9)]), vapply(sr, `[`, "", 1)), or = orr[[1]]) }
  # ---------- 由模块 L 算出每一格 ----------
  E <- list(); X <- list()                                              # E：期望；X：与 S12.1 是否一致（逐格）
  put <- function(tb, row, p, v, x) { E[[length(E) + 1]] <<- data.table::data.table(table = tb, row = row, cohort = p, expected = v, s121 = x) }
  for (k in c("primary", "secondary")) for (p in names(COH)) {
    A <- rdl(p, k, "adjusted"); F <- rdl(p, k, "flag_or"); D <- rdl(p, k, "describe"); S <- s121(p, k); tb <- if (k == "primary") "S12.0a" else "S12.0b"
    stopifnot(nrow(F) == 1, all(A$组 %in% G), all(D$grp %in% G), length(unique(A$bootstrap_failed)) == 1, grepl("^[0-9]+ / [0-9,]+$", D$`O1 风险`))
    nD <- function(g) if (any(D$grp == G[[g]])) D$n[D$grp == G[[g]]] else 0L
    ev <- function(g) as.integer(sub(" / .*$", "", D$`O1 风险`[D$grp == G[[g]]])); nn <- function(g) as.integer(gsub(",", "", sub("^.* / ", "", D$`O1 风险`[D$grp == G[[g]]])))
    crude <- function(g) { stopifnot(nn(g) == nD(g)); sprintf("%s (%d/%s)", f1(ev(g) / nn(g)), ev(g), fn(nn(g))) }
    o1x <- function(g) identical(S$o1[[GE[[g]]]], sprintf("%d / %s", ev(g), fn(nn(g))))
    std <- function(g) { r <- A[A$组 == G[[g]]]; stopifnot(nrow(r) == 1); s <- S$sr[[GE[[g]]]]
      x <- !is.null(s) && as.integer(gsub(",", "", s[1])) == r$n && as.integer(gsub(",", "", s[2])) == r$事件 && as.integer(gsub(",", "", s[6])) == r$bootstrap_failed &&
        (if (is.na(r$标准化风险)) all(s[3:5] == "—") else identical(s[3:5], f3(c(r$标准化风险, r$lo, r$hi))))
      list(v = if (is.na(r$标准化风险)) NA_character_ else sprintf("%s (%s–%s)", f1(r$标准化风险), f1(r$lo), f1(r$hi)), x = x, n = r$n, ev = r$事件) }
    orc <- function(j) { v <- unlist(F[1, j:(j + 2), with = FALSE]); list(v = sprintf("%s (%s–%s)", f2(v[1]), f2(v[2]), f2(v[3])), x = identical(S$or[j:(j + 2)], f3(v))) }
    ok_or <- identical(as.integer(S$or[10]), F$bootstrap_failed)
    fail <- sprintf("%s / %s", fn(A$bootstrap_failed[1]), fn(F$bootstrap_failed)); xf <- ok_or && all(vapply(S$sr, function(s) as.integer(gsub(",", "", s[6])) == A$bootstrap_failed[1], TRUE))
    nallx <- sum(as.integer(gsub(",", "", vapply(S$sr, `[`, "", 1)))) == sum(A$n)
    if (k == "primary") {
      put(tb, "Patients, n", p, fn(sum(D$n)), TRUE)
      put(tb, "Flagged under one rule only, n (engine only / specification only)", p, sprintf("%d (%d / %d)", nD("ref") + nD("cmp"), nD("ref"), nD("cmp")), TRUE)
      put(tb, "Crude risk of O1, % (events/n): concordantly flagged", p, crude("fl"), o1x("fl")); put(tb, "Crude risk of O1, % (events/n): concordantly unflagged", p, crude("un"), o1x("un"))
      s <- std("fl"); put(tb, "Standardized risk of O1, % (95% CI): concordantly flagged", p, s$v, s$x); s <- std("un"); put(tb, "Standardized risk of O1, % (95% CI): concordantly unflagged", p, s$v, s$x)
      o <- orc(1); put(tb, "OR of O1, engine flag (95% CI)", p, o$v, o$x); o <- orc(4); put(tb, "OR of O1, specification flag (95% CI)", p, o$v, o$x)
      o <- orc(7); put(tb, "Ratio of ORs, specification / engine (95% CI)", p, o$v, o$x)
    } else {
      put(tb, "Arterial-line patients, n", p, fn(sum(D$n)), TRUE)
      put(tb, "Flagged at full resolution only (lost the flag on aggregation), n (O1 events)", p, sprintf("%d (%d)", nD("ref"), ev("ref")), o1x("ref"))
      put(tb, "Flagged after aggregation only, n", p, as.character(nD("cmp")), TRUE)
      mm <-c(un = "concordantly unflagged", ref = "lost the flag", fl = "concordantly flagged")
      for (g in names(mm)) put(tb, paste0("Minutes below 65 mmHg at full resolution, median (IQR): ", mm[[g]]), p, D$`<65 分钟（参照规则）`[D$grp == G[[g]]], identical(S$min65[[GE[[g]]]], D$`<65 分钟（参照规则）`[D$grp == G[[g]]]))
      for (g in names(mm)) put(tb, paste0("Crude risk of O1, % (events/n): ", mm[[g]]), p, crude(g), o1x(g))
      for (g in names(mm)) { s <- std(g); put(tb, paste0("Standardized risk of O1, % (95% CI): ", mm[[g]]), p, if (is.na(s$v)) sprintf("not reported (n = %d, events = %d)", s$n, s$ev) else s$v, s$x) }
      o <- orc(1); put(tb, "OR of O1, full-resolution flag (95% CI)", p, o$v, o$x); o <- orc(4); put(tb, "OR of O1, aggregated flag (95% CI)", p, o$v, o$x)
      o <- orc(7); put(tb, "Ratio of ORs, aggregated / full resolution (95% CI)", p, o$v, o$x)
    }
    put(tb, "Failed bootstrap resamples of 2,000 (risks / ORs)", p, fail, xf)
    X[[paste(p, k)]] <- c(n_complete = sum(A$n), s121_n = nallx)
  }
  E <- data.table::rbindlist(E)
  # ---------- S12.0 中写的 ----------
  rows_of <- function(cap) { i <- which(startsWith(S0, cap)); stopifnot(length(i) == 1); i <- i + 1; while (!startsWith(S0[i], "| |")) i <- i + 1
    stopifnot(S0[i] == "| | Confirmation cohort (MOVER) | Discovery cohort (MOVER) | VitalDB |"); i <- i + 2; r <- character(); while (i <= length(S0) && startsWith(S0[i], "| ")) { r <- c(r, S0[i]); i <- i + 1 }
    data.table::rbindlist(lapply(strsplit(r, " | ", fixed = TRUE), function(z) { z[1] <- sub("^\\| ", "", z[1]); z[length(z)] <- sub(" \\|$", "", z[length(z)]); stopifnot(length(z) == 4)
      data.table::data.table(row = z[1], cohort = names(COH), written = z[2:4]) })) }
  W <- data.table::rbindlist(list(cbind(table = "S12.0a", rows_of("**Table S12.0a.")), cbind(table = "S12.0b", rows_of("**Table S12.0b."))))
  R <- merge(W, E, by = c("table", "row", "cohort"), all = TRUE, sort = FALSE)
  R[, ok := !is.na(written) & !is.na(expected) & written == expected]
  nr <- R$table == "S12.0b" & startsWith(R$expected, "not reported (") & !is.na(R$written)        # 未达门槛的格：S12.0 写「not reported (理由)」，理由须与模块 L 的人数、事件数相符
  if (any(nr)) R[nr, ok := vapply(seq_len(sum(nr)), function(j) { w <- written[j]; e <- expected[j]; n <- as.integer(sub("^.*n = ([0-9]+),.*$", "\\1", e)); ev <- as.integer(sub("^.*events = ([0-9]+)\\)$", "\\1", e))
    startsWith(w, "not reported (") && (n < 40 || ev < 10) && (!grepl("10 events", w, fixed = TRUE) || ev < 10) && (!grepl("40 patients", w, fixed = TRUE) || n < 40) &&
      grepl("fewer than (10 events|40 patients)", w) }, TRUE)]                                     # 写出的每个理由（少于 40 人、少于 10 个事件）都须与模块 L 的人数、事件数相符
  # ---------- 说明段：VitalDB 的完整病例数 ----------
  intro <- paste(S0[seq_len(which(startsWith(S0, "**Table S12.0a.")) - 1)], collapse = " ")
  ncc <- sprintf("complete cases (%s patients in the primary contrast and %s in the secondary contrast)", fn(X[["VDB primary"]][["n_complete"]]), fn(X[["VDB secondary"]][["n_complete"]]))
  R <- rbind(R, data.table::data.table(table = "说明段", row = "VitalDB complete cases", cohort = "VDB", written = if (grepl(ncc, intro, fixed = TRUE)) ncc else "（不符）", expected = ncc, s121 = all(vapply(X, function(z) z[["s121_n"]] == 1, TRUE)), ok = grepl(ncc, intro, fixed = TRUE)))
  # ---------- S12.0c：对照所注出处 ----------
  sec <- function(h, nxt) { a <- which(startsWith(SP, h)); stopifnot(length(a) == 1); b <- a + which(grepl(nxt, SP[(a + 1):length(SP)]))[1]; SP[a:(b - 1)] }
  CI <- "([0-9]+[.][0-9]{2} \\([0-9]+[.][0-9]{2}[-–][0-9]+[.][0-9]{2}\\))"
  g1 <- function(x, rx) { m <- regmatches(x, regexec(rx, x)); m <- m[lengths(m) > 0]; stopifnot(length(m) == 1); nd(m[[1]][-1]) }
  s102 <- sec("### S10.2 ", "^### "); s31 <- sec("### S3.1 ", "^### "); t40 <- SP[startsWith(SP, "| B (v1.1) |") | startsWith(SP, "| §2.6 (v2.0) |")]; stopifnot(length(t40) == 2)
  ch1 <- g1(s102, paste0("^\\| CH1 \\| ", CI, " \\|")); r0l <- g1(s31, paste0("^\\| OR per 10 minutes \\[a\\] \\| [^|]+ \\| ", CI, " \\|$"))
  rB <- g1(t40[1], paste0("Common minimal model, OR per 10 minutes ", CI, " in MOVER and ", CI, " in VitalDB"))
  r26 <- g1(t40[2], paste0("Without log case duration, OR per 10 minutes ", CI, " in MOVER and ", CI, " in VitalDB, against ", CI, " and ", CI, " in the full models"))
  C3 <- data.table::data.table(table = "S12.0c", row = rep(c("Adjusted", "Without log case duration"), each = 3), cohort = rep(names(COH), 2),
    expected = c(sprintf("%s; CH1, full covariate set (S10.2)", ch1), sprintf("%s; linear estimate of the discovery analysis (S3.1)", r0l),
                 sprintf("%s, full model; %s, common minimal model of the registered replication (S4, Table S4.0)", r26[4], rB[2]),
                 "—", sprintf("%s (S4, Table S4.0, §2.6)", r26[1]), sprintf("%s (S4, Table S4.0, §2.6)", r26[2])))
  W3 <- rows_of("**Table S12.0c."); C3 <- merge(W3, C3, by = c("row", "cohort"), all = TRUE, sort = FALSE); C3[, `:=`(s121 = NA, ok = !is.na(written) & !is.na(expected) & written == expected)]
  C3[, s121 := r0l == r26[3]]                                                                            # S3.1 的线性估计 = Table S4.0 §2.6 中 MOVER 的全模型（同一个数，出处互证）
  data.table::setcolorder(C3, names(R)); rbind(R, C3)
}
