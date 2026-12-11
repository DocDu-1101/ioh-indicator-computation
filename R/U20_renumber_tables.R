# ============================================================
# U20（2026-10-16，作者指示第 5 项）：补充表按表本身在 supplement.md 中的位置（表题出现的先后）重编为 Table S5、S6…
# 作者确认：「首次出现」指表本身的位置，不计 S1 表格行与图注中的提及。Table S3（TableS_selection.md）与 S4a/S4b 已在前面，不变；
# 只重编 U19 新增的 Table S5–S11。带字母的子表（如 S6a）随主表号一起改，字母不变。节号 S11–S16 不动。
# 同步改 manuscript.md 与 supplement.md 中所有「Table S#[字母]」引用（一次性按映射替换，避免连环替换）。
# 「旧号 → 新号」对照表（重编前、重编后各一张）追加到 output_safe/U20_progress.md。只处理文本
# ============================================================
MS <- "manuscript"
rd <- function(f) readLines(file.path(MS, f), encoding = "UTF-8", warn = FALSE)
wr <- function(x, f) { con <- file(file.path(MS, f), open = "wb"); writeLines(enc2utf8(x), con, useBytes = TRUE); close(con) }
sp <- rd("supplement.md"); ms <- rd("manuscript.md")
cap_re <- "^\\*\\*Table S([0-9]+)([a-z]?)\\. (.*?)\\*\\*$"
caps <- function(x) { i <- grep(cap_re, x, perl = TRUE)
  data.frame(line = i, num = as.integer(sub(cap_re, "\\1", x[i], perl = TRUE)), sub = sub(cap_re, "\\2", x[i], perl = TRUE),
             title = sub(cap_re, "\\3", x[i], perl = TRUE), sec = vapply(i, function(k) { h <- grep("^## S[0-9]+\\.", x[seq_len(k)], value = TRUE); sub("^## (S[0-9]+)\\..*$", "\\1", tail(h, 1)) }, "")) }
C0 <- caps(sp)
OLD <- 5:11                                                         # U19 新增的表
ord <- unique(C0$num[C0$num %in% OLD])                              # 表题出现的先后
stopifnot(setequal(ord, OLD), all(C0$num[!C0$num %in% OLD] == 4))   # 其余表题只有 S4a、S4b
map <- setNames(as.integer(seq(5, length.out = length(ord))), ord)
stopifnot(identical(unname(map[as.character(c(10, 11, 5, 6, 7, 8, 9))]), 5:11))   # 与作者确认的方案一致
ren <- function(x) {
  m <- gregexpr("Table S([0-9]+)([a-z]?)\\b", x, perl = TRUE)
  regmatches(x, m) <- lapply(regmatches(x, m), function(v) vapply(v, function(t) { n <- sub("^Table S([0-9]+)[a-z]?$", "\\1", t)
    if (n %in% names(map)) sub("S[0-9]+", paste0("S", map[[n]]), t) else t }, "", USE.NAMES = FALSE))
  x }
count_refs <- function(x) { t <- unlist(regmatches(x, gregexpr("Table S([0-9]+)[a-z]?\\b", x, perl = TRUE))); table(factor(sub("^Table S([0-9]+)[a-z]?$", "\\1", t), levels = OLD)) }
before <- list(ms = count_refs(ms), sp = count_refs(sp))
ms2 <- ren(ms); sp2 <- ren(sp)
C1 <- caps(sp2)
stopifnot(identical(unique(C1$num[C1$num >= 5]), 5:11), identical(C1$title, C0$title), identical(C1$sub, C0$sub))   # 重编后按位置连续，表题与字母不变
stopifnot(!any(grepl("Table S(1[2-9]|[2-9][0-9])\\b", c(ms2, sp2))))
wr(ms2, "manuscript.md"); wr(sp2, "supplement.md")
# ---------- 对照表 ----------
main_caps <- C0[C0$num %in% OLD & !duplicated(C0$num), ]
t_before <- c("**重编前（表题在 supplement.md 中的先后；计划的旧号 → 新号）**", "", "| 位置顺序 | 所在节 | 旧号 | 新号 | 子表 | 表题 |", "| --- | --- | --- | --- | --- | --- |",
  sprintf("| %d | %s | Table S%d | Table S%d | %s | %s |", seq_len(nrow(main_caps)), main_caps$sec, main_caps$num, map[as.character(main_caps$num)],
          vapply(main_caps$num, function(n) { s <- C0$sub[C0$num == n & nzchar(C0$sub)]; if (length(s)) paste(s, collapse = "、") else "—" }, ""), main_caps$title))
C1m <- C1[C1$num >= 5 & !duplicated(C1$num), ]
inv <- setNames(as.integer(names(map)), map)
t_after <- c("**重编后（从改后的 supplement.md 重新读取；旧号 → 新号与引用改动数）**", "", "| 位置顺序 | 所在节 | 新号 | 原旧号 | 正文引用（改前 → 改后） | 补充材料中出现次数，含表题（改前 → 改后） |", "| --- | --- | --- | --- | --- | --- |",
  sprintf("| %d | %s | Table S%d | Table S%d | %d → %d | %d → %d |", seq_len(nrow(C1m)), C1m$sec, C1m$num, inv[as.character(C1m$num)],
          before$ms[as.character(inv[as.character(C1m$num)])], count_refs(ms2)[as.character(C1m$num)],
          before$sp[as.character(inv[as.character(C1m$num)])], count_refs(sp2)[as.character(C1m$num)]))
pf <- file.path("output_safe", "U20_progress.md")
cat(paste0("\n## 补充表重编对照（R/U20_renumber_tables.R，", format(Sys.time(), "%Y-%m-%d %H:%M"), "）\n\n"), file = pf, append = TRUE)
cat(paste0(c(t_before, "", t_after, "", "Table S3（TableS_selection.md）与 Table S4a、S4b 位置在前，编号不变；节号 S11–S16 不变。每张表的「改后」引用数等于对应旧号的「改前」引用数（一一对应）。", ""), collapse = "\n"), file = pf, append = TRUE)
message("映射：", paste(sprintf("S%s→S%d", names(map), map), collapse = "，"))
