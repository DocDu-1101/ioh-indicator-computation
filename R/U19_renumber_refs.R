# ============================================================
# U19（2026-10-16）：参考文献按正文首次引用顺序重新编号（做法同 R11_renumber_refs.R）
# 新文献在 R/U19_merge_text.R 中写成占位键（<sup>HUBER</sup>、<sup>LEE22,PHYSIONET,POLLARD</sup> 等）。
# Huber 2025 按指令引在 Introduction（INSPIRE 一句之后），VitalDB 文献引在 Methods，因此「按正文首次出现」编号必然使
# 原第 8 条以后的编号后移（指令写的「25–30」与「顺序按正文首次出现」及 99_verify V10c 不能同时满足；见 U19_待决定.md）。
# 补充材料中引用正文文献编号的句子（S5 的 reference 18、S2 清单的 reference 11、12）同步更新。只处理文本
# ============================================================
MS <- "manuscript"
rd <- function(f) readLines(file.path(MS, f), encoding = "UTF-8", warn = FALSE)
wr <- function(x, f) { con <- file(file.path(MS, f), open = "wb"); writeLines(enc2utf8(x), con, useBytes = TRUE); close(con) }
ms <- rd("manuscript.md")
r0 <- grep("^## References", ms); body <- ms[seq_len(r0)]; tail_ <- ms[(r0 + 1):length(ms)]
is_ref <- grepl("^([0-9]+|[A-Z][A-Z0-9]*)\\. ", tail_)
keys <- sub("^([0-9]+|[A-Z][A-Z0-9]*)\\. .*$", "\\1", tail_[is_ref]); txt <- setNames(sub("^([0-9]+|[A-Z][A-Z0-9]*)\\. ", "", tail_[is_ref]), keys)
stopifnot(!anyDuplicated(keys))
cits <- regmatches(body, gregexpr("<sup>[^<]+</sup>", body))
grp <- unlist(lapply(cits, function(z) gsub("<sup>|</sup>", "", z)))
if (any(grepl("-", grp))) stop("现稿中有范围引用，本脚本不处理")
seen <- unique(trimws(unlist(strsplit(grp, ","))))
stopifnot(setequal(seen, keys))                                  # 每条文献都被引用，每个引用都有文献
newnum <- setNames(seq_along(seen), seen)
fmt <- function(k) { n <- sort(unname(newnum[k])); r <- split(n, cumsum(c(1, diff(n) != 1)))
  paste(vapply(r, function(v) if (length(v) >= 3) paste0(v[1], "-", v[length(v)]) else paste(v, collapse = ","), ""), collapse = ",") }
body <- vapply(body, function(l) { m <- gregexpr("<sup>[^<]+</sup>", l)[[1]]; if (m[1] == -1) return(l)
  s <- regmatches(l, list(m))[[1]]; rep_ <- vapply(s, function(z) paste0("<sup>", fmt(trimws(strsplit(gsub("<sup>|</sup>", "", z), ",")[[1]])), "</sup>"), "")
  regmatches(l, list(m)) <- list(rep_); l }, "", USE.NAMES = FALSE)
refs_new <- paste0(seq_along(seen), ". ", txt[seen])
out <- c(body, "", refs_new, "")
wr(out, "manuscript.md")
map <- data.frame(old = seen, new = seq_along(seen)); map <- map[map$old != as.character(map$new), ]
message("编号变化（旧 → 新）：", paste(sprintf("%s→%d", map$old, map$new), collapse = "，"))

# 补充材料中引用正文文献编号的句子
upd <- function(f, old, new) { x <- rd(f); i <- grep(old, x, fixed = TRUE); if (length(i) != 1) stop(f, "：定位不唯一：", old)
  x[i] <- sub(old, new, x[i], fixed = TRUE); wr(x, f) }
n <- function(k) unname(newnum[[k]])
stopifnot(grepl("^Lipsitch", txt[["18"]]), grepl("^von Elm", txt[["11"]]), grepl("^Benchimol", txt[["12"]]))
upd("supplement.md", "(Lipsitch et al., reference 18 of the main text)", sprintf("(Lipsitch et al., reference %d of the main text)", n("18")))
upd("supplement_S2_checklists.md", "STROBE: von Elm et al. (reference 11 of the main text); RECORD: Benchimol et al. (reference 12).",
    sprintf("STROBE: von Elm et al. (reference %d of the main text); RECORD: Benchimol et al. (reference %d).", n("11"), n("12")))
message("补充材料引用更新：reference 18 → ", n("18"), "；11 → ", n("11"), "；12 → ", n("12"))
