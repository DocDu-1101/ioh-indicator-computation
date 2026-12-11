# ============================================================
# 投稿前审查：新旧版本主要估计值对照（只读 output_safe 中的汇总表）
# 用法：Rscript R_compare_versions.R <标签>   例如 R2
# 旧版本 = output_safe/archive_v1_pre_review/tables；新版本 = output_safe/tables
# 输出：output_safe/tables/<标签>_compare_v1.csv 与 output_safe/<标签>_compare_v1.txt
# ============================================================
source("config.R")
tag <- commandArgs(trailingOnly = TRUE)[1]; if (is.na(tag)) tag <- "R"
old_dir <- file.path(OUT_DIR, "archive_v1_pre_review", "tables"); new_dir <- file.path(OUT_DIR, "tables")
rd <- function(dir, f) { p <- file.path(dir, f); if (file.exists(p)) fread(p, encoding = "UTF-8") else NULL }
fmt <- function(or, lo, hi) ifelse(is.na(or), "", sprintf("%.2f (%.2f-%.2f)", or, lo, hi))

est_files <- c("05_estimates.csv", "05b_estimates.csv", "05c_estimates.csv", "05d_estimates.csv")
O <- rbindlist(lapply(est_files, function(f) { x <- rd(old_dir, f); if (!is.null(x)) x[, file := f]; x }), fill = TRUE)
N <- rbindlist(lapply(est_files, function(f) { x <- rd(new_dir, f); if (!is.null(x)) x[, file := f]; x }), fill = TRUE)
key <- c("file", "label", "unit")
cmp <- merge(O[, c(key, "or", "lo", "hi", "p", "n"), with = FALSE], N[, c(key, "or", "lo", "hi", "p", "n"), with = FALSE],
             by = key, all = TRUE, suffixes = c("_old", "_new"))
cmp[, `:=`(old = fmt(or_old, lo_old, hi_old), new = fmt(or_new, lo_new, hi_new),
           p_old = signif(p_old, 3), p_new = signif(p_new, 3),
           pct_change_logor = ifelse(is.na(or_old) | is.na(or_new) | or_old == 1, NA,
                                     round(100 * (log(or_new) - log(or_old)) / abs(log(or_old)), 1)))]
out <- cmp[, .(file, label, unit, n_old, n_new, old, new, p_old, p_new, pct_change_logor)]

g_old <- rd(old_dir, "05d_gcomp.csv"); g_new <- rd(new_dir, "05d_gcomp.csv")
gc <- if (!is.null(g_old) && !is.null(g_new)) merge(g_old, g_new, by = c("model", "metric"), suffixes = c("_old", "_new")) else NULL
c_old <- rd(old_dir, "05d_contrasts.csv"); c_new <- rd(new_dir, "05d_contrasts.csv")

fwrite(out, file.path(new_dir, paste0(tag, "_compare_v1.csv")))
con <- file(file.path(OUT_DIR, paste0(tag, "_compare_v1.txt")), "wt", encoding = "UTF-8")
cat("新旧版本估计值对照（", tag, "）\n\n", sep = "", file = con)
cat(table_text(out), "\n\n", file = con)
if (!is.null(gc)) cat("g 计算（风险，百分比）\n", table_text(gc[, .(model, metric, old = sprintf("%.1f (%.1f-%.1f)", 100 * est_old, 100 * lo_old, 100 * hi_old),
                                                                         new = sprintf("%.1f (%.1f-%.1f)", 100 * est_new, 100 * lo_new, 100 * hi_new))]), "\n\n", file = con)
if (!is.null(c_old)) { cat("05d 对比表：旧\n", table_text(c_old), "\n新\n", table_text(c_new), "\n", file = con) }
close(con)
cat(readLines(file.path(OUT_DIR, paste0(tag, "_compare_v1.txt")), encoding = "UTF-8"), sep = "\n")
