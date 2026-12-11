# ============================================================
# U46（R18 组装）：从指令 `manuscript/v4_input/R18_组装_给ClaudeCode的指令_20261101.md`（MD5 断言）第 2 节的表格中逐字提取 M1–M19 的「原文」与「改为」
#   每行的第一个反引号片段 = 原文，第二个 = 改为；M11 的「改为」取表格下方的引用段；M12 的「改为」只取反引号片段，其中 [l]、[u] 由 R/U46_r18_text.R 填写
#   函数 r18_edits() 返回 data.frame(id, old, new)；不改任何文件
# ============================================================
r18_edits <- function() {
  f <- file.path("manuscript", "v4_input", "R18_组装_给ClaudeCode的指令_20261101.md"); stopifnot(unname(tools::md5sum(f)) == "c9a9544beaa71f821a1286eaa6459b9a")
  L <- readLines(f, encoding = "UTF-8", warn = FALSE)
  rows <- grep("^\\| M(1[0-9]|[1-9]) \\|", L, value = TRUE); stopifnot(length(rows) == 19)
  ids <- sub("^\\| (M[0-9]+) \\|.*$", "\\1", rows); stopifnot(identical(ids, paste0("M", 1:19)))
  spans <- regmatches(rows, gregexpr("`[^`]*`", rows)); spans <- lapply(spans, function(s) substr(s, 2, nchar(s) - 1))
  old <- vapply(spans, `[`, "", 1); new <- vapply(spans, function(s) if (length(s) >= 2) s[2] else NA_character_, "")
  q <- grep("^> With the specification's window and 15-minute carry-forward", L); stopifnot(length(q) == 1)
  new[ids == "M11"] <- sub("^> ", "", L[q])
  stopifnot(!anyNA(new), all(nzchar(old)))
  data.frame(id = ids, old = old, new = new, stringsAsFactors = FALSE) }
