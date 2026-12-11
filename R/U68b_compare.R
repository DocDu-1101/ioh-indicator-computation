# ============================================================
# U68b 比较（指令第 5 节；计划 protocol/U68b_plan.md）：程序值（output_safe/U68b/，tag u68b-program-r1）对 Claude 的期望值（manuscript/v4_input/U68b_expected/，
#   封存文件 U68b_expected_sealed.zip，在 tag u68b-program-r1 之后才解压）。本脚本在 tag u68b-program-r1 之后编写与首次提交
#   用 R/U68_compare.R 的暴露部分与同样的容差：W、H、NH、U 0.01 分钟；类别完全相同。期望值表没有 art_line 一列，所以不比较 art_line（程序值照样列出）
#   每个期望值行对应比较表的一行：相同 / 不符 / 未运行；不符的行写期望值、程序值、该病例的时间段、冻结代码中对应的行与初步归类
#     (a) 期望值算错；(b) 程序与文字规则不符；(c) 文字规则没有写到的细节。初步归类由 CLASS 表逐行给出（核对时间段与推导之后写入；没有写入的标为「待归类」）
#   作者的手算不由本脚本比较（指令第 5 节：由 Claude 对照作者、程序与期望值三方）。不改任何代码与期望值，不重跑程序。只读合成数据的程序值与期望值
#   输出：output_safe/U68b_comparison.md、output_safe/U68b_comparison_rows.csv。运行：Rscript --vanilla R/U68b_compare.R
# ============================================================
suppressPackageStartupMessages(library(data.table))
md5 <- function(f) unname(tools::md5sum(f))
ZIP <- file.path("manuscript", "v4_input", "U68b_expected_sealed.zip"); stopifnot(md5(ZIP) == "5e08cc826e82e7f6f7272c4e8c3c58a1")
EX <- file.path("manuscript", "v4_input", "U68b_expected"); PG <- file.path("output_safe", "U68b")
zl <- utils::unzip(ZIP, list = TRUE); zl <- zl[!grepl("/$", zl$Name), ]
zsame <- all(vapply(zl$Name, function(n) file.exists(file.path(EX, n)) && file.size(file.path(EX, n)) == zl$Length[zl$Name == n], TRUE))
rdc <- function(d, f) fread(file.path(d, f), colClasses = "character", na.strings = NULL, encoding = "UTF-8")
nul <- function(x) is.na(x) | x %in% c("", "NA", "NaN", "null", "NULL")
num <- function(x) { v <- suppressWarnings(as.numeric(x)); v[nul(x)] <- NA_real_; v }
same_num <- function(e, p, tol) (is.na(e) & is.na(p)) | (!is.na(e) & !is.na(p) & abs(e - p) <= tol + 1e-12)
same_chr <- function(e, p) (is.na(e) & is.na(p)) | (!is.na(e) & !is.na(p) & e == p)
ROWS <- list(); add <- function(...) ROWS[[length(ROWS) + 1]] <<- data.table(...)
# 冻结代码中对应的位置（行号运行时查找；同 R/U68_compare.R）
fl <- function(f, pat) { x <- readLines(f, encoding = "UTF-8", warn = FALSE); i <- grep(pat, x)[1]; sprintf("%s 第 %d 行", f, i) }
LOC <- list(ENG = fl("R_exposure_engine.R", "^bp_metrics <- function"), win = fl("R/U28_lib_m.R", "^m_windows <- function"), pts = fl("R/U28_lib_m.R", "^m_points <- function"),
  seg = fl("R/U28_lib_m.R", "^m_segments <- function"), sep = fl("R/U28_lib_m.R", "^m_segments_separate <- function"), d3 = fl("R/U28_lib_m.R", "^m_d3 <- function"),
  segd3 = fl("R/U28_lib_m.R", "^m_segments_d3 <- function"), cnt = fl("R/U28_lib_m.R", "^m_count <- function"))
IMPL_LOC <- c(ENG = "ENG", SPEC = "seg", SPEC_ORD2 = "sep", SPEC_CF15 = "seg", F_inv_5_full = "seg", F_inv_15_full = "seg", F_hi_5_med0 = "segd3")
loc_of <- function(impl) { k <- IMPL_LOC[[impl]]; paste(c(LOC[[k]], if (impl == "F_hi_5_med0") LOC$d3, if (impl != "ENG") c(LOC$win, LOC$pts, LOC$cnt)), collapse = "；") }

# ---------- 初步归类（逐行；核对时间段与推导之后写入） ----------
CLASS <- list(
  `A|K02|F_hi_5_med0` = c("c", paste0(
    "差的 4 分钟是 10:25–10:29。10:24 的袖带值 70 落在有效中位数窗口 10:20–10:25 的最后一分钟，高于该窗口的中位数 66，按较高值规则被采用；下一窗口 10:25–10:30 的覆盖只有 2 分钟，无效。",
    "程序：照 U42 更正后的 m_segments_d3（R/U28_lib_m.R 第 119–122 行；U42 计划 2.3「m ≤ c（含相等）照旧沿用」）与沿用的定义（方案 §5 第 6 步、U28 第 4 条：从值的时间戳起，到下一个有记录值的分钟、沿用上限或时间窗末端三者中最早者），",
    "其后没有被中位数覆盖或记录袖带值的分钟，所以 70 沿用到 10:29（5 分钟上限），10:29–10:30 为 U。",
    "期望值：rules_check.py 第 206–215 行只沿用中位数窗口之外记录的袖带值，即 U28 第 4 条末句的推论「袖带值落在中位数窗口中间时，只影响它所在的那一分钟；窗口之后的无效窗口，只有其中记录了袖带值才会被覆盖，否则计入 U」，所以 10:25–10:30 全为 U。",
    "这句推论是为窗口中间的袖带值写的；袖带值落在窗口最后一分钟、又被采用时，它与沿用的定义给出不同结果。程序与写明的操作规则（沿用定义与 U42 计划 2.3）一致，不是 (b)；",
    "文字规则在这一情形前后不一致，初步归为 (c)。如认为 U42 计划 2.3 已经写明这一情形，也可视为 (a)（期望值一侧的推导）。由 Claude 裁定")))
cls_of <- function(id) if (!is.null(CLASS[[id]])) CLASS[[id]] else c("待归类", "")
# ---------- Claude 的裁定（2026-11-08，U68b 待决定的答复；照录。初步归类保留作记录） ----------
RULING <- list(
  `A|K02|F_hi_5_med0` = c("a", "期望值算错，错在 Claude。沿用规则（方案 §5 第 6 步；U28 第 4 条 Carry-forward）与 U42 计划 2.3「m ≤ c 照旧沿用」都要求把 10:24 实际采用的袖带值 70 沿用到 10:29；Claude 的推导用了 U28 第 4 条末尾两句 Consequences 的概括，这两句在「高于中位数的袖带值位于有效窗口最后一分钟、其后为无效窗口」时与规则不符。程序与写明的规则一致，不改代码，不改期望值文件，不重跑"))
rul_of <- function(id) if (!is.null(RULING[[id]])) RULING[[id]] else c("", "")

# ---------- A：暴露 ----------
ee <- rdc(EX, "U68b_expected_exposure.csv"); pe <- rdc(PG, "U68_program_exposure.csv"); tr <- rdc(PG, "U68_program_traces.csv")
stopifnot(identical(names(ee), c("case_id", "impl", "W", "H", "NH", "U", "class_gt15", "class_ge15")), !anyDuplicated(ee[, .(case_id, impl)]), !anyDuplicated(pe[, .(case_id, impl)]))
setnames(ee, c("W", "H", "NH", "U"), c("W_min", "H_min", "NH_min", "U_min"))
m <- merge(ee, pe, by = c("case_id", "impl"), all.x = TRUE, suffixes = c("_e", "_p"), sort = FALSE)
NUMC <- c("W_min", "H_min", "NH_min", "U_min")
for (i in seq_len(nrow(m))) { r <- m[i]; id <- sprintf("A|%s|%s", r$case_id, r$impl)
  if (is.na(r$art_line)) { add(part = "A 暴露", row_id = id, result = "未运行", fields = "", expected = "", program = "（程序没有这一行）", class = "", note = "", where = loc_of(r$impl), ruling = ""); next }
  if (startsWith(r$notes, "未运行")) { add(part = "A 暴露", row_id = id, result = "未运行", fields = "", expected = "", program = r$notes, class = "", note = "", where = loc_of(r$impl), ruling = ""); next }
  ok <- c(setNames(vapply(NUMC, function(k) same_num(num(r[[paste0(k, "_e")]]), num(r[[paste0(k, "_p")]]), 0.01), TRUE), NUMC),
          class_gt15 = same_chr(fifelse(nul(r$class_gt15_e), NA_character_, r$class_gt15_e), fifelse(nul(r$class_gt15_p), NA_character_, r$class_gt15_p)),
          class_ge15 = same_chr(fifelse(nul(r$class_ge15_e), NA_character_, r$class_ge15_e), fifelse(nul(r$class_ge15_p), NA_character_, r$class_ge15_p)))
  show <- function(s) paste(sprintf("%s=%s", c(NUMC, "class_gt15", "class_ge15"), unlist(r[, paste0(c(NUMC, "class_gt15", "class_ge15"), s), with = FALSE])), collapse = "; ")
  res <- if (all(ok)) "相同" else "不符"; cl <- if (res == "不符") cls_of(id) else c("", "")
  add(part = "A 暴露", row_id = id, result = res, fields = paste(names(ok)[!ok], collapse = ","), expected = show("_e"), program = paste0("art_line=", r$art_line, "; ", show("_p")), class = cl[1],
      note = paste(c(if (nzchar(r$notes)) paste0("程序注：", r$notes), if (nzchar(cl[2])) paste0("归类理由：", cl[2]), if (nzchar(rul_of(id)[1])) sprintf("Claude 裁定：(%s)（2026-11-08）：%s", rul_of(id)[1], rul_of(id)[2])), collapse = "；"), where = loc_of(r$impl),
      ruling = if (nzchar(rul_of(id)[1])) sprintf("Claude 裁定：(%s)", rul_of(id)[1]) else "") }
TRA <- function(cid, i_impl) { x <- tr[case_id == cid & impl == i_impl]; if (!nrow(x)) return("（没有时间段：程序没有给出结果）")
  paste(sprintf("%s–%s %s%s%s", x$start, x$end, x$state, ifelse(x$value == "", "", paste0(" ", x$value)), ifelse(x$origin == "", "", paste0(" [", x$origin, "]"))), collapse = "；") }

# ---------- 输出 ----------
R <- rbindlist(ROWS); R[, row_id := as.character(row_id)]
fwrite(R, file.path("output_safe", "U68b_comparison_rows.csv"))
mis <- R[result == "不符"]; nr <- R[result == "未运行"]
L <- c("# U68b：程序值与期望值的比较（R/U68b_compare.R 自动生成）", "",
  sprintf("程序值：`output_safe/U68b/`（tag u68b-program-r1）。期望值：`manuscript/v4_input/U68b_expected/`，由封存文件 `U68b_expected_sealed.zip`（MD5 %s，与 `U68b_MD5.txt` 相同）在 tag 之后解压；解压的文件与压缩包中的清单（%d 个文件、大小）一致：%s。", md5(ZIP), nrow(zl), if (zsame) "是" else "**否**"), "",
  "不改任何代码与期望值，不重跑程序。作者的手算不在这里比较（由 Claude 对照作者、程序与期望值三方）。每处不符的初步归类：(a) 期望值算错；(b) 程序与文字规则不符；(c) 文字规则没有写到的细节。由 Claude 逐条裁定。", "",
  "## 1. 行数", "", "| 部分 | 期望值行数 | 比较行数 | 相同 | 不符 | 未运行 | 待归类 |", "|---|---|---|---|---|---|---|",
  sprintf("| A 暴露 | %d | %d | %d | %d | %d | %d |", nrow(ee), nrow(R), sum(R$result == "相同"), sum(R$result == "不符"), sum(R$result == "未运行"), sum(R$class == "待归类")), "",
  "- 容差（同 U68）：W、H、NH、U 0.01 分钟；class_gt15、class_ge15 完全相同。期望值表没有 art_line 一列，不比较（程序值照样列出）。",
  "- 期望值只有暴露一张表；纳入标准（`U68_program_eligibility.csv`）照指令第 4 节照常输出，不比较。", "",
  "## 2. 不符", "", if (!nrow(mis)) "无。" else unlist(lapply(seq_len(nrow(mis)), function(i) { r <- mis[i]; pp <- strsplit(r$row_id, "|", fixed = TRUE)[[1]]
    c(sprintf("### %s", r$row_id), "", sprintf("- 不同的项：%s", r$fields), sprintf("- 期望值：%s", r$expected), sprintf("- 程序值：%s", r$program),
      sprintf("- 程序的时间段：%s", TRA(pp[2], pp[3])), sprintf("- 期望值的推算：`manuscript/v4_input/U68b_expected/U68b_worked_examples.md` 中病例 %s 一节", pp[2]),
      sprintf("- 冻结代码：%s", r$where), sprintf("- 初步归类：**%s**", r$class), if (nzchar(r$ruling)) sprintf("- **%s**（2026-11-08，U68b 待决定的答复）：%s", r$ruling, rul_of(r$row_id)[2]) else character(),
      if (nzchar(r$note)) sprintf("- 说明：%s", r$note) else character(), "") })),
  "## 3. 未运行", "", if (!nrow(nr)) "无。" else c("| 行 | 原因 |", "|---|---|", sprintf("| %s | %s |", nr$row_id, gsub("|", "/", nr$program, fixed = TRUE))), "",
  "## 4. 全部行", "", "| 行 | 结果 | 期望值 | 程序值 |", "|---|---|---|---|", sprintf("| %s | %s | %s | %s |", R$row_id, R$result, R$expected, R$program), "",
  "逐行表：`output_safe/U68b_comparison_rows.csv`（列：part、row_id、result、fields、expected、program、class、note、where、ruling；ruling 为 Claude 的裁定）。")
writeLines(L, file.path("output_safe", "U68b_comparison.md"), useBytes = TRUE)
cat(sprintf("U68b compare: rows %d, same %d, differ %d, not run %d, unclassified %d\n", nrow(R), sum(R$result == "相同"), sum(R$result == "不符"), sum(R$result == "未运行"), sum(R$class == "待归类")))
