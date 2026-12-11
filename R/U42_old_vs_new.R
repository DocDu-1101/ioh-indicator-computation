# ============================================================
# U42 第 5 步第 5 条：新旧对照——逐个列出改变的数字（原值 = 冻结版本的原运行，新值 = 更正后的重跑）与它们在 v8c 中的位置（计划 protocol/U42_plan.md 第 5 节）
#   只比较汇总表与报告（不比较逐台文件）。汇总表：改变的格（行键、列、原值、新值、差）；报告：改变的行（所在小节、原行、新行）。不变的文件只写「不变」
#   原运行 = 主项目中的文件；重跑 = C:/mover/repro_20261027/u42-<任务> 克隆中的文件
#   输出：output_safe/U42_old_vs_new.md（计数 1–10 显示为 <11：汇总表中 1–10 的整数一律隐藏；报告用 output_safe 版）；
#         manuscript/_supp_parts/U42_old_vs_new_exact.md（精确数：报告用精确数版）
#   用法：Rscript R/U42_old_vs_new.R
# ============================================================
suppressPackageStartupMessages(library(data.table))
SRC <- "C:/mover/mover_gi_project"; ROOT <- "C:/mover/repro_20261027"
rdc <- function(f) fread(f, colClasses = "character", encoding = "UTF-8", na.strings = NULL)
md5 <- function(f) unname(tools::md5sum(f))
isnum <- function(v) !is.na(suppressWarnings(as.numeric(v)))
# 每个来源：任务、原文件、新文件、v8c 中的位置
LOC <- list(
  item2 = "正文表 2（聚合行）与摘要「6.3–11.6」；补充材料 S11.1（模块 M 第 2 项）、图 S11.1a", item3_vs_spec = "补充材料 S11.1（模块 M 第 3 项：8 种组合中的中位数组合）、图 S11.1a",
  item3_paths = "补充材料 S11.1（模块 M 第 3 项：路径）", item4 = "正文图 2（Q1 的三态分类，中位数一侧）；补充材料 S11.1（模块 M 第 4 项）", M6 = "补充材料 S11.1（模块 M 第 6 项，三个人群并列）",
  U29b = "补充材料 S11.2（U29b B5）", U30 = "补充材料 S11.3（聚合效应的分解）、Box S1；正文中聚合的数字", U30ex = "补充材料 S11.3（合成示例）",
  U31F = "在线档案 A8.1；补充材料 S11.4 中 U31F 的数字", U33 = "补充材料 S11.4（2020 公开版，中位数各行）", U34 = "补充材料 S11.5（无法判定病例，`d3_0` 各行）",
  U35 = "补充材料 S11.6（全库达标率，第 5 种）、图 S11.6a；摘要「−1.0 to +1.8」「−1.8 to +5.8」；正文第 212 行（VitalDB 15.8% → 28.2%）", U41b = "不在 v8c 中（U41 B 在 v8c 之后）", U38c = "不在 v8c 中（公开代码包的合成示例）",
  C1 = "正文表 3（CH1–CH3b，预期不变）；补充材料 S12", L = "正文图 3B–D（模块 L 次要对比）；补充材料 S12.1 与图 S12.1a；主要对比（`_primary_`）预期不变", U29 = "U29 的结果报告（模块 M、C1、L 的汇总）",
  U29c = "补充材料 S12.2（模块 L 自助法的诊断）", U29d = "补充材料 S12.4（模块 L 自助法区间的敏感性）")
PAIRS <- rbindlist(list(
  rbindlist(lapply(c("C", "R0", "VDB"), function(p) rbindlist(lapply(c("item2", "item3_vs_spec", "item3_paths", "item4"), function(it) data.table(job = "J1m", src = it, pop = p,
    old = file.path(SRC, "derived_local/U29_real/run1", sprintf("M_%s_%s.csv", p, it)), new = file.path(ROOT, "u42-J1m/derived_local/U29_real/run1", sprintf("M_%s_%s.csv", p, it)), kind = "csv"))))),
  data.table(job = "J1m", src = "M6", pop = "三个人群", old = file.path(SRC, "derived_local/U29_real/run1/M6_side_by_side.csv"), new = file.path(ROOT, "u42-J1m/derived_local/U29_real/run1/M6_side_by_side.csv"), kind = "csv"),
  data.table(job = "J2", src = "U29b", pop = "—", old = file.path(SRC, "output_safe/U29b_checks.md"), new = file.path(ROOT, "u42-J2/output_safe/U29b_checks.md"), kind = "md"),
  data.table(job = "J5", src = "U30", pop = "—", old = file.path(SRC, "derived_local/U30/run1/U30_tables.csv"), new = file.path(ROOT, "u42-J5/derived_local/U30/run1/U30_tables.csv"), kind = "csv"),
  data.table(job = "J5", src = "U30", pop = "—", old = file.path(SRC, "output_safe/U30_results.md"), new = file.path(ROOT, "u42-J5/output_safe/U30_results.md"), kind = "md"),
  data.table(job = "J6", src = "U30ex", pop = "—", old = file.path(SRC, "manuscript/_supp_parts/U30_examples.md"), new = file.path(ROOT, "u42-J6/manuscript/_supp_parts/U30_examples.md"), kind = "md"),
  rbindlist(lapply(c(J7 = "U31F", J8 = "U33", J9 = "U34"), function(u) { j <- c(U31F = "J7", U33 = "J8", U34 = "J9")[[u]]; o <- file.path(SRC, "derived_local", u, "run1"); n <- file.path(ROOT, paste0("u42-", j), "derived_local", u, "run1")
    fs <- if (dir.exists(n)) sort(list.files(n, "[.]csv$")) else character()
    rbind(if (length(fs)) data.table(job = j, src = u, pop = sub(paste0("^", u, "_([A-Z0-9]+)_.*$"), "\\1", fs), old = file.path(o, fs), new = file.path(n, fs), kind = "csv"),
          data.table(job = j, src = u, pop = "—", old = file.path(SRC, "output_safe", paste0(u, "_results.md")), new = file.path(ROOT, paste0("u42-", j), "output_safe", paste0(u, "_results.md")), kind = "md")) })),
  data.table(job = "J10", src = "U35", pop = "—", old = file.path(SRC, "output_safe/U35_results.md"), new = file.path(ROOT, "u42-J10/output_safe/U35_results.md"), kind = "md"),
  data.table(job = "J10", src = "U41b", pop = "—", old = file.path(SRC, "output_safe/U41b_U35_cluster_bootstrap.md"), new = file.path(ROOT, "u42-J10/output_safe/U41_runs/B_run1/U41b_U35_cluster_bootstrap.md"), kind = "md"),
  data.table(job = "J12", src = "U38c", pop = "—", old = file.path(SRC, "examples/synthetic_bp/out/example_results.md"), new = file.path(ROOT, "u42-J12/examples/synthetic_bp/out/example_results.md"), kind = "md"),
  # 2026-10-31：用真实结局的重跑（J1 真实模式、J3、J4；作者在场时用口令运行）
  rbindlist(lapply(c(sprintf("C1_%s.csv", c("aic", "estimates", "evalues", "excl33", "i30", "outcome_counts", "sets", "spec_exposure", "spline", "subgroups")),
                     as.vector(outer(c("C", "R0", "VDB"), c("primary_adjusted", "primary_describe", "primary_flag_or", "secondary_adjusted", "secondary_describe", "secondary_flag_or"), function(p, q) sprintf("L_%s_%s.csv", p, q)))), function(fn)
    data.table(job = "J1", src = if (grepl("^C1_", fn)) "C1" else "L", pop = if (grepl("^C1_", fn)) "C" else sub("^L_([A-Z0-9]+)_.*$", "\\1", fn),
               old = file.path(SRC, "derived_local/U29_real/run1", fn), new = file.path(ROOT, "u42-J1/derived_local/U29_real/run1", fn), kind = "csv"))),
  data.table(job = "J1", src = "U29", pop = "—", old = file.path(SRC, "output_safe/U29_results.md"), new = file.path(ROOT, "u42-J1/output_safe/U29_results.md"), kind = "md"),
  data.table(job = "J3", src = "U29c", pop = "—", old = file.path(SRC, "output_safe/U29c_lboot_diag.md"), new = file.path(ROOT, "u42-J3/output_safe/U29c_lboot_diag.md"), kind = "md"),
  data.table(job = "J3", src = "U29c", pop = "—", old = file.path(SRC, "output_safe/U29c/reproduction.csv"), new = file.path(ROOT, "u42-J3/output_safe/U29c/reproduction.csv"), kind = "csv"),
  data.table(job = "J4", src = "U29d", pop = "—", old = file.path(SRC, "output_safe/U29d_results.md"), new = file.path(ROOT, "u42-J4/output_safe/U29d_results.md"), kind = "md")), fill = TRUE)
EXACT <- c(U35 = "manuscript/_supp_parts/U35_results_exact.md", U31F = "manuscript/_supp_parts/U31F_results_exact.md", U33 = "manuscript/_supp_parts/U33_results_exact.md",
           U29b = "manuscript/_supp_parts/U29b_checks_exact.md", U30 = "manuscript/_supp_parts/U30_results_exact.md", U34 = "manuscript/_supp_parts/U34_results_exact.md",
           U29d = "manuscript/_supp_parts/U29d_results_exact.md")   # 精确数版的报告（U29 与 U29c 的重跑只重新生成 output_safe 版，克隆中的精确数版是检出时的旧文件，所以这两项用 output_safe 版）
csv_diff <- function(a, b) { x <- rdc(a); y <- rdc(b); if (!identical(names(x), names(y)) || nrow(x) != nrow(y)) return(NULL)
  dc <- names(x)[vapply(names(x), function(n) !identical(x[[n]], y[[n]]), TRUE)]; if (!length(dc)) return(data.table())
  keyc <- names(x)[vapply(names(x), function(n) !any(isnum(x[[n]][x[[n]] != ""])), TRUE)]; keyc <- setdiff(keyc, c("LOG_ID", "caseid"))
  rbindlist(lapply(dc, function(n) { i <- which(x[[n]] != y[[n]]); data.table(rowkey = if (length(keyc)) do.call(paste, c(lapply(keyc, function(k) x[[k]][i]), sep = " / ")) else as.character(i), col = n, old = x[[n]][i], new = y[[n]][i]) })) }
cut9 <- function(z) { i <- grep("^## [0-9]+[.] 两次独立运行", z); if (length(i)) z <- z[seq_len(i[1] - 1L)]; while (length(z) && z[length(z)] == "") z <- z[-length(z)]; z }   # 原文件末尾手工加的「两次独立运行」一节不比较
md_diff <- function(a, b) { x <- cut9(readLines(a, encoding = "UTF-8", warn = FALSE)); y <- cut9(readLines(b, encoding = "UTF-8", warn = FALSE)); if (length(x) != length(y)) return(NULL)
  d <- which(x != y); if (!length(d)) return(data.table())
  hd <- vapply(d, function(i) { h <- which(grepl("^#|^\\*\\*(Table|Figure|表|图)", x[seq_len(i)])); if (length(h)) substr(x[max(h)], 1, 80) else "（开头）" }, "")
  data.table(rowkey = hd, col = sprintf("第 %d 行", d), old = x[d], new = y[d]) }
mask_txt <- function(s) gsub("(?<![0-9.,])([1-9]|10)(?![0-9.,%])", "<11", s, perl = TRUE)     # 汇总表中 1–10 的整数（只用于 output_safe 版）
build <- function(exact) { L <- character(); unchanged <- character(); notrun <- character()
  for (i in seq_len(nrow(PAIRS))) { r <- PAIRS[i]; old <- r$old; new <- r$new
    if (exact && r$kind == "md" && r$src %in% names(EXACT)) { old <- file.path(SRC, EXACT[[r$src]]); new <- file.path(dirname(dirname(r$new)), EXACT[[r$src]]) }
    lab <- sprintf("`%s`（%s，%s）", sub(paste0("^(", SRC, "|", ROOT, "/u42-[A-Za-z0-9]+)/"), "", old), r$job, r$pop)
    if (!file.exists(new)) { notrun <- c(notrun, lab); next }
    if (!file.exists(old)) { L <- c(L, sprintf("### %s", lab), "", "原运行中没有这个文件。", ""); next }
    if (md5(old) == md5(new)) { unchanged <- c(unchanged, lab); next }
    if (r$kind == "csv" && any(c("LOG_ID", "caseid", "MRN", "subjectid") %in% names(fread(old, nrows = 0L)))) { L <- c(L, sprintf("### %s", lab), "", "逐台文件：内容不同（逐台文件不列数值）。", ""); next }
    D <- if (r$kind == "csv") csv_diff(old, new) else md_diff(old, new)
    if (is.null(D)) { L <- c(L, sprintf("### %s", lab), "", sprintf("结构不同（行数或列名改变）；v8c 中的位置：%s。", LOC[[r$src]]), ""); next }
    if (!nrow(D)) { unchanged <- c(unchanged, paste0(lab, "（只差格式）")); next }
    if (r$kind == "csv") { dd <- ifelse(isnum(D$old) & isnum(D$new), sprintf("%+.6g", as.numeric(D$new) - as.numeric(D$old)), "—")
      o <- D$old; n <- D$new; if (!exact) { o <- mask_txt(o); n <- mask_txt(n); dd <- ifelse(o != D$old | n != D$new, "—", dd) }
      L <- c(L, sprintf("### %s", lab), "", sprintf("v8c 中的位置：%s。改变的格 %d 个。", LOC[[r$src]], nrow(D)), "", "| 行 | 列 | 原值（冻结） | 新值（更正） | 差 |", "|---|---|---|---|---|",
             sprintf("| %s | %s | %s | %s | %s |", gsub("\\|", "/", D$rowkey), D$col, o, n, dd), "")
    } else L <- c(L, sprintf("### %s", lab), "", sprintf("v8c 中的位置：%s。改变的行 %d 行。", LOC[[r$src]], nrow(D)), "", "| 小节 | 行 | 原行（冻结） | 新行（更正） |", "|---|---|---|---|",
                  sprintf("| %s | %s | %s | %s |", gsub("\\|", "/", D$rowkey), D$col, gsub("\\|", "/", substr(D$old, 1, 400)), gsub("\\|", "/", substr(D$new, 1, 400))), "") }
  c("## 1. 改变的数字", "", L, "## 2. 不变的文件", "", if (length(unchanged)) paste0("- ", unchanged, "：不变") else "—", "",
    if (all(dir.exists(file.path(ROOT, c("u42-J1", "u42-J3", "u42-J4"))))) c("## 3. 用真实结局的重跑", "", "- J1 真实模式（C1、模块 L）、J3（U29c）、J4（U29d）已于 2026-10-31 由作者授权用口令补跑，结果并入上面两节。")
    else c("## 3. 还没有重跑的（用真实结局，等口令）", "", "- 模块 L 的次要对比（`L_<人群>_secondary_*`；正文图 3B–D、补充材料 S12.1 与图 S12.1a）；C1（CH1–CH3b，预期不变）；U29c（补充材料 S12.2）；U29d（补充材料 S12.4）。作者在场、用口令补跑后再补进本对照。"),
    if (length(notrun)) c("", "另外，下列文件在重跑中没有生成：", "", paste0("- ", notrun)) else character()) }
HDR <- c("原值 = 冻结版本（tag `v3-prereal-freeze-r2`）的原运行；新值 = 更正后（tag `u42-d3fix-code-r1`）在干净克隆中的重跑。只列汇总表与报告中改变的数字；逐台文件不列。不改稿件，怎样写进正文与补充材料由 Claude 另发指令。", "")
writeLines(c("# U42 第 5 步：新旧对照（output_safe 版：计数 1–10 显示为 <11）", "", HDR, build(FALSE)), file.path(SRC, "output_safe", "U42_old_vs_new.md"), useBytes = TRUE)
writeLines(c("**U42: old (frozen) versus new (corrected) numbers (exact; summary tables and reports only).**", "", HDR, build(TRUE)), file.path(SRC, "manuscript", "_supp_parts", "U42_old_vs_new_exact.md"), useBytes = TRUE)
cat("U42 old vs new written\n")
