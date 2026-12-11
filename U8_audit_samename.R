# ============================================================
# 审查（2026-10-11，看到真实结果之后；只审查，不改任何分析代码）：data.table 子集 / by 表达式中「外部变量与列名同名」的位置
# 方法（静态扫描 + 人工复核）：
#   1. 用 R 解析器（getParseData）找出每个 `[ ... ]` 表达式中被引用的变量符号（不含被取子集的对象本身）；
#   2. 候选「外部变量」= 本文件中被赋值的名字、函数形参、for 循环变量；
#   3. 「列名全集」= 数据文件表头（只读列名，nrows = 0）+ 各脚本中创建的列名（:=、.(名 = )、data.table(名 = )、setnames）；
#   4. 某符号同时属于 2 和 3 → 列为「同名位置」，逐处人工判断是否真的取错。
# 输出：output_safe/tables/U8b_samename_hits.csv（文件、行号、符号、所在行的代码前 160 字符；不含任何数据）
# ============================================================
source("config.R")
files <- sort(c(list.files(".", "\\.R$"), "tests/test_U_moduleA_engine.R", "tests/test_U_outcome_guard.R", "tests/test_U_retry.R"))
files <- setdiff(files, "U8_audit_samename.R")

# ---------- 列名全集 ----------
hdr <- function(f, ...) tryCatch(names(fread(f, nrows = 0, ...)), error = function(e) character())
heads <- c(
  hdr(file.path(LOCAL_DIR, "analysis_data.csv")), hdr(file.path(LOCAL_DIR, "cohort_candidates.csv")), hdr(file.path(LOCAL_DIR, "exposure_ioh.csv")),
  hdr(find_file("patient_information")), hdr(find_file("patient_visit")), hdr(find_file("patient_history")),
  hdr(find_file("patient_labs")), hdr(find_file("patient_medications")),
  hdr(list_data_files()[grepl("flowsheet", basename(list_data_files()))][1]),
  hdr(file.path(VITALDB_DIR, "clinical_data.csv")), hdr(file.path(VITALDB_DIR, "lab_data.csv")),
  hdr("vitaldb_local/cohort_r2_ids.csv"), hdr("vitaldb_local/cohort_r2_sens_ids.csv"),
  "caseid", "tname", "tid",                                   # trks 通道列表的列（U2 报告）
  unlist(lapply(list.files(file.path(OUT_DIR, "tables"), "\\.csv$", full.names = TRUE), hdr)),
  unlist(lapply(list.files(OUT_DIR, "\\.csv$", full.names = TRUE), hdr)))
created <- unique(unlist(lapply(files, function(f) {
  s <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  c(regmatches(s, gregexpr("[A-Za-z_.][A-Za-z0-9_.]*(?=\\s*:=)", s, perl = TRUE))[[1]],
    regmatches(s, gregexpr("(?<=\\.\\(|, |,|\\()\\s*[A-Za-z_.][A-Za-z0-9_.]*(?=\\s*=[^=])", s, perl = TRUE))[[1]],
    unlist(regmatches(s, gregexpr("(?<=\")[A-Za-z_.][A-Za-z0-9_.]*(?=\"\\s*(,|\\))\\s*:=)", s, perl = TRUE))))
})))
UNIVERSE <- unique(trimws(c(heads, created)))
UNIVERSE <- UNIVERSE[nzchar(UNIVERSE)]

# ---------- 扫描 ----------
scan_file <- function(f) {
  ex <- tryCatch(parse(f, keep.source = TRUE, encoding = "UTF-8"), error = function(e) NULL)
  if (is.null(ex)) return(data.table(file = f, line = NA_integer_, symbol = NA_character_, code = "解析失败"))
  pd <- as.data.table(getParseData(ex))
  src <- readLines(f, encoding = "UTF-8", warn = FALSE)
  # 候选外部变量：被赋值的名字、形参、for 循环变量
  assigned <- pd[token == "SYMBOL" & id %in% pd[token == "expr" & id %in% pd[token %in% c("LEFT_ASSIGN", "EQ_ASSIGN")]$parent]$id]$text
  lhs <- unique(unlist(lapply(pd[token %in% c("LEFT_ASSIGN", "EQ_ASSIGN")]$parent, function(p) {
    ch <- pd[parent == p][order(line1, col1)]; first <- ch[1]
    if (first$token == "expr") pd[parent == first$id & token == "SYMBOL"]$text else character() })))
  formals_ <- pd[token == "SYMBOL_FORMALS"]$text
  forvars <- pd[token == "SYMBOL" & parent %in% pd[token == "forcond"]$id]$text
  cand <- unique(c(lhs, formals_, forvars))
  # 每个 `[` 表达式：父 expr 的子节点中有 '['；取 '[' 之后的全部后代 SYMBOL
  br <- pd[token == "'['"]
  out <- list()
  # 注意：参数不能叫 id——pd 本身有列 id，pd[parent == id] 会比较两列（正是本审查要找的错误；初版即犯此错，扫描结果为 0）
  desc <- function(node) { kids <- pd[parent == node]$id; c(kids, unlist(lapply(kids, desc))) }
  for (j in seq_len(nrow(br))) {
    p <- br$parent[j]; ch <- pd[parent == p][order(line1, col1)]
    after <- ch[(which(ch$id == br$id[j]) + 1):nrow(ch)]
    ids <- unique(c(after$id, unlist(lapply(after$id, desc))))
    sy <- pd[id %in% ids & token == "SYMBOL"]
    hit <- sy[text %in% cand & text %in% UNIVERSE]
    if (nrow(hit)) out[[length(out) + 1]] <- hit[, .(file = f, line = line1, symbol = text, sid = id)]
  }
  r <- unique(rbindlist(out))
  if (!nrow(r)) return(r)
  # 作用域判断：该符号是否为包围它的函数的形参或 for 循环变量（A 类：本意是外部变量，风险最高）
  anc <- function(node) { a <- integer(); p <- pd[id == node]$parent; while (length(p) && p != 0) { a <- c(a, p); p <- pd[id == p]$parent }; a }
  scope_var <- function(node, nm) {
    for (a in anc(node)) {
      kids <- pd[parent == a]
      if (any(kids$token == "FUNCTION") && nm %in% kids[token == "SYMBOL_FORMALS"]$text) return("函数形参")
      if (any(kids$token == "FOR") && nm %in% pd[parent %in% kids[token == "forcond"]$id & token == "SYMBOL"]$text) return("for 循环变量")
    }
    "其他位置赋值"
  }
  r[, scope := mapply(scope_var, sid, symbol)]
  r[, code := substr(trimws(src[line]), 1, 160)]
  r[, sid := NULL]
  unique(r)
}
H <- rbindlist(lapply(files, scan_file), fill = TRUE)
setorder(H, file, line, symbol)
fwrite(H, file.path(OUT_DIR, "tables", "U8b_samename_hits.csv"))
cat("扫描文件", length(files), "个；列名全集", length(UNIVERSE), "个；同名位置", nrow(H), "处（", uniqueN(H[, .(file, line)]), "行）\n")
print(H[, .N, by = .(scope)])
A <- H[scope != "其他位置赋值"]
fwrite(A, file.path(OUT_DIR, "tables", "U8b_samename_hits_scope.csv"))
cat("\n=== A 类（函数形参 / 循环变量与列名同名），共", nrow(A), "处 ===\n")
for (i in seq_len(nrow(A))) cat(sprintf("%s:%d [%s] %s || %s\n", A$file[i], A$line[i], A$scope[i], A$symbol[i], A$code[i]))
