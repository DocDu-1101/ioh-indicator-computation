# ============================================================
# U42 第 5 步第 3 条：回归检查——每个重跑任务的全部输出与原运行逐个比较，只有中位数一侧的结果可以改变（计划 protocol/U42_plan.md 第 5 节）
#   原运行 = 主项目中的文件；重跑 = C:/mover/repro_20261027/u42-<任务> 克隆中的文件。逐台文件只在内存中比较，只输出文件名、列名、行键与计数，不输出数值
#   CSV：相同的列名与行数时，报告改变的列与改变的行（行键取非数值列）；文本：报告改变的行数与所在的小节标题
#   必须不变的量（任何改变都判为「停止」）：
#     J1：C1_*（CH1–CH3b 与次要分析）、M_<人群>_item1*、item5、meta、M_<人群>.md；M_<人群>_cases.csv 中中位数以外的列（引擎、规格全分辨率、先各自沿用、
#         第一个 MAP、全分辨率与有创来源的组合）；item3、item4、M6 中不涉及中位数组合的行；L_<人群>_primary_*（Q2 主要对比）
#     J10：U35 逐台结果中第 1–4、6 种的列（m1、m2、m3、m4、m6），以及动脉线以外病例的第 5 种（与第 1 种相同）
#   其余文件的改变照实列出，由 Claude 判断是否只在中位数一侧
#   用法：Rscript R/U42_regress.R → output_safe/U42_regression.md
# ============================================================
suppressPackageStartupMessages(library(data.table))
SRC <- "C:/mover/mover_gi_project"; ROOT <- "C:/mover/repro_20261027"
MED_COL <- "^(d3_[0-4]|f_spec_(5|15)_0|f_eng_(5|15)_0)_"                      # 中位数组合的列（f_eng_*_0 预期不变，但属于中位数一侧）
MED_ROW <- "中位数|_0 vs|_0 →|→ f_[a-z]+_[0-9]+_0|f_[a-z]+_[0-9]+_0|d3_[0-4]"
md5 <- function(f) unname(tools::md5sum(f))
rdc <- function(f) fread(f, colClasses = "character", encoding = "UTF-8", na.strings = NULL)
cmp_csv <- function(a, b) { x <- rdc(a); y <- rdc(b)
  if (!identical(names(x), names(y)) || nrow(x) != nrow(y)) return(list(kind = "结构不同", cols = character(), rows = character(), nrows = NA_integer_))
  dc <- names(x)[vapply(names(x), function(n) !identical(x[[n]], y[[n]]), TRUE)]
  dr <- if (length(dc)) which(Reduce(`|`, lapply(dc, function(n) x[[n]] != y[[n]]))) else integer()
  keyc <- names(x)[vapply(names(x), function(n) all(is.na(suppressWarnings(as.numeric(x[[n]][x[[n]] != ""])))), TRUE)]
  keyc <- setdiff(keyc, c("LOG_ID", "caseid")); kv <- if (length(keyc) && length(dr)) unique(do.call(paste, c(lapply(keyc, function(n) x[[n]][dr]), sep = " | "))) else character()
  if (any(c("LOG_ID", "caseid") %in% names(x)) && length(dr)) kv <- sprintf("逐台文件：改变的病例 %s 台（不列行键）", if (length(dr) <= 10) "<11" else length(dr))   # 逐台文件只报计数
  list(kind = if (length(dc)) "内容不同" else "相同（只差格式）", cols = dc, rows = kv, nrows = length(dr)) }
cmp_txt <- function(a, b) { x <- readLines(a, encoding = "UTF-8", warn = FALSE); y <- readLines(b, encoding = "UTF-8", warn = FALSE)
  n <- max(length(x), length(y)); length(x) <- n; length(y) <- n; d <- which(!(x == y) | xor(is.na(x), is.na(y)))
  hd <- function(i) { h <- which(grepl("^#|^\\*\\*(Table|Figure|表|图)", x[seq_len(i)])); if (length(h)) substr(x[max(h)], 1, 90) else "（开头）" }
  list(kind = "内容不同", cols = character(), rows = unique(vapply(d, hd, "")), nrows = length(d)) }
cmp_file <- function(a, b) { if (!file.exists(a) && !file.exists(b)) return(list(kind = "两边都没有（脚本不写这个文件）", cols = character(), rows = character(), nrows = NA_integer_))
  if (!file.exists(a)) return(list(kind = "原运行中没有", cols = character(), rows = character(), nrows = NA_integer_))
  if (!file.exists(b)) return(list(kind = "重跑中没有", cols = character(), rows = character(), nrows = NA_integer_))
  if (md5(a) == md5(b)) return(list(kind = "逐字节相同", cols = character(), rows = character(), nrows = 0L))
  if (grepl("[.]csv$", a)) cmp_csv(a, b) else if (grepl("[.](md|txt)$", a)) cmp_txt(a, b) else list(kind = "内容不同（二进制）", cols = character(), rows = character(), nrows = NA_integer_) }
# 保护规则：返回 TRUE = 这一改变允许（只在中位数一侧）
protect_J1 <- function(f, r) { b <- basename(f)
  if (r$kind %in% c("逐字节相同", "相同（只差格式）")) return(TRUE)
  if (grepl("^C1_|_item1|_item5|_meta|^M_[A-Z0-9]+[.]md$|_primary_", b)) return(FALSE)
  if (grepl("_cases[.]csv$", b)) return(r$kind == "内容不同" && all(grepl(MED_COL, r$cols)))
  if (grepl("_item2[.]csv$", b)) return(TRUE)
  if (grepl("_item3_vs_spec|_item3_paths|_item4|^M6_", b)) return(r$kind == "内容不同" && all(grepl(MED_ROW, r$rows)))
  if (grepl("_secondary_", b)) return(TRUE)
  NA }
rows_out <- list(); STOP <- character()
add <- function(job, rel, r, ok) { rows_out[[length(rows_out) + 1L]] <<- data.table(job = job, file = rel, kind = r$kind, nrows = r$nrows,
  cols = paste(head(r$cols, 8), collapse = "、"), rows = paste(head(r$rows, 6), collapse = "；"), verdict = if (isTRUE(ok)) "允许" else if (identical(ok, FALSE)) "**停止**" else "待判断")
  if (identical(ok, FALSE)) STOP <<- c(STOP, sprintf("%s %s", job, rel)) }
walk <- function(job, osub, nsub, prot = function(f, r) NA, skip = "^logs/|(^|/)[.]done") { o <- file.path(SRC, osub); n <- file.path(ROOT, paste0("u42-", job), nsub)
  fs <- sort(union(list.files(o, recursive = TRUE, all.files = TRUE), list.files(n, recursive = TRUE, all.files = TRUE))); fs <- fs[!grepl(skip, fs)]
  for (f in fs) { r <- cmp_file(file.path(o, f), file.path(n, f)); add(job, file.path(nsub, f), r, if (r$kind %in% c("逐字节相同", "相同（只差格式）", "两边都没有（脚本不写这个文件）")) TRUE else prot(f, r)) } }
one <- function(job, rel, prot = function(f, r) NA) { r <- cmp_file(file.path(SRC, rel), file.path(ROOT, paste0("u42-", job), rel)); add(job, rel, r, if (r$kind %in% c("逐字节相同", "相同（只差格式）", "两边都没有（脚本不写这个文件）")) TRUE else prot(rel, r)) }

# ---------- J1：登记的 U29 链条 ----------
if (dir.exists(file.path(ROOT, "u42-J1"))) { walk("J1", "derived_local/U29_real/run1", "derived_local/U29_real/run1", protect_J1)
  for (f in c("output_safe/U29_results.md", "output_safe/U29/compare.txt", "output_safe/U29/meta.txt")) one("J1", f) }
# ---------- J1m（2026-10-30 夜间：只有模块 M 与第 6 项，不调用 u28_mode 的包装；C1 与模块 L 用结局，今晚没有运行）----------
protect_J1m <- function(f, r) { if (grepl("^M_[A-Z0-9]+[.]md$", basename(f))) {                 # 只差第一行（模式标注）
    a <- readLines(file.path(SRC, "derived_local/U29_real/run1", f), encoding = "UTF-8", warn = FALSE); b <- readLines(file.path(ROOT, "u42-J1m/derived_local/U29_real/run1", f), encoding = "UTF-8", warn = FALSE)
    return(identical(a[-1], b[-1])) }; protect_J1(f, r) }
if (dir.exists(file.path(ROOT, "u42-J1m"))) { walk("J1m", "derived_local/U29_real/run1", "derived_local/U29_real/run1", protect_J1m, skip = "^logs/|(^|/)[.]done|^C1_|^L_")
  add("J1m", "derived_local/U29_real/run1/C1_*、L_*", list(kind = "今晚没有运行（用真实结局，等口令）", cols = character(), rows = character(), nrows = NA_integer_), NA)
  one("J1m", "output_safe/U29/compare.txt") }
# ---------- J2–J9 ----------
if (dir.exists(file.path(ROOT, "u42-J2"))) one("J2", "output_safe/U29b_checks.md")
if (dir.exists(file.path(ROOT, "u42-J3"))) { one("J3", "output_safe/U29c_lboot_diag.md"); walk("J3", "output_safe/U29c", "output_safe/U29c") }
if (dir.exists(file.path(ROOT, "u42-J4"))) { walk("J4", "derived_local/U29d/run1", "derived_local/U29d/run1"); one("J4", "output_safe/U29d_runs_compare.md") }
if (dir.exists(file.path(ROOT, "u42-J5"))) { walk("J5", "derived_local/U30/run1", "derived_local/U30/run1"); one("J5", "output_safe/U30_results.md") }
if (dir.exists(file.path(ROOT, "u42-J6"))) { one("J6", "output_safe/U30_examples.md"); one("J6", "manuscript/_supp_parts/U30_examples.md") }
for (j in c("J7", "J8", "J9")) if (dir.exists(file.path(ROOT, paste0("u42-", j)))) { u <- c(J7 = "U31F", J8 = "U33", J9 = "U34")[[j]]
  walk(j, file.path("derived_local", u, "run1"), file.path("derived_local", u, "run1")); one(j, file.path("output_safe", paste0(u, "_results.md"))) }
# ---------- J10：U35（逐台结果的保护列） ----------
if (dir.exists(file.path(ROOT, "u42-J10"))) { for (db in c("MOVER", "VDB")) { o <- file.path(SRC, "derived_local/U35/run1", db); n <- file.path(ROOT, "u42-J10/derived_local/U35/run1", db)
    fs <- sort(list.files(o, "^c_.*[.]csv$")); stopifnot(identical(fs, sort(list.files(n, "^c_.*[.]csv$"))))
    X <- rbindlist(lapply(fs, function(f) rdc(file.path(o, f)))); Y <- rbindlist(lapply(fs, function(f) rdc(file.path(n, f)))); stopifnot(identical(X$LOG_ID, Y$LOG_ID))
    dc <- names(X)[vapply(names(X), function(k) !identical(X[[k]], Y[[k]]), TRUE)]; bad <- dc[!grepl("^m5_", dc)]
    nonart5 <- X$art != "TRUE" & (X$m5_H != Y$m5_H | X$m5_U != Y$m5_U)
    r <- list(kind = if (length(dc)) "内容不同" else "逐字节相同", cols = dc, rows = sprintf("改变的病例 %d 台（动脉线以外 %d 台）", sum(Reduce(`|`, lapply(dc, function(k) X[[k]] != Y[[k]]), init = FALSE)), sum(nonart5)), nrows = NA_integer_)
    add("J10", sprintf("derived_local/U35/run1/%s/c_*.csv（%d 个文件合并）", db, length(fs)), r, !length(bad) && !any(nonart5)) }
  for (f in c("output_safe/U35_results.md", "manuscript/_supp_parts/U35_results_exact.md", "output_safe/U41_runs/B_run1/U41b_U35_cluster_bootstrap.md")) {
    r <- cmp_file(file.path(SRC, if (grepl("U41_runs", f)) "output_safe/U41b_U35_cluster_bootstrap.md" else f), file.path(ROOT, "u42-J10", f)); add("J10", f, r, NA) } }
# ---------- J12 ----------
if (dir.exists(file.path(ROOT, "u42-J12"))) walk("J12", "examples/synthetic_bp/out", "examples/synthetic_bp/out")

# ---------- 两次运行（快照）的比较 ----------
RR <- rbindlist(lapply(c("J2", "J3", "J6", "J12"), function(j) { d <- file.path(ROOT, paste0("u42-", j), "_u42"); if (!dir.exists(file.path(d, "run1"))) return(NULL)
  f1 <- sort(list.files(file.path(d, "run1"), recursive = TRUE)); f2 <- sort(list.files(file.path(d, "run2"), recursive = TRUE))
  m1 <- md5(file.path(d, "run1", f1)); m2 <- md5(file.path(d, "run2", f2)); data.table(job = j, files = length(f1), same = identical(f1, f2) && identical(m1, m2)) }))
O <- rbindlist(rows_out)
L <- c("# U42 第 5 步：回归检查（重跑对原运行）", "", "脚本 `R/U42_regress.R`。原运行 = 主项目中的文件；重跑 = `C:/mover/repro_20261027/u42-<任务>`（tag `u42-d3fix-code-r1`）。只列文件名、列名、行键与计数。", "",
  sprintf("**必须不变的量：%s。**", if (length(STOP)) paste0("有改变——停止（", paste(STOP, collapse = "；"), "）") else "全部不变"), "",
  "| 任务 | 文件 | 比较 | 改变的行数 | 改变的列 | 改变的行（行键或小节） | 判定 |", "|---|---|---|---|---|---|---|",
  sprintf("| %s | `%s` | %s | %s | %s | %s | %s |", O$job, O$file, O$kind, ifelse(is.na(O$nrows), "—", O$nrows), O$cols, gsub("\\|", "/", O$rows), O$verdict), "",
  "## 两次运行（输出写在固定位置的任务，各次运行后的快照）", "", if (!is.null(RR) && nrow(RR)) c("| 任务 | 文件 | 两次逐字节相同 |", "|---|---|---|", sprintf("| %s | %d | %s |", RR$job, RR$files, ifelse(RR$same, "是", "**否**"))) else "—", "",
  "其余任务的两次运行由各自的比较或收尾脚本核对（`output_safe/U29/compare.txt`、`*_runs_compare.md`），复制在 `output_safe/U42/<任务>/`。")
writeLines(L, file.path(SRC, "output_safe", "U42_regression.md"), useBytes = TRUE)
cat(sprintf("U42 regression: %d files compared; stop %d; pending %d\n", nrow(O), length(STOP), sum(O$verdict == "待判断")))
