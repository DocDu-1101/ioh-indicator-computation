# ============================================================
# U66（R25 指令第 2 步）：图 3（六个分面）的读回核对 → output_safe/U66_figure3_check.md（不符即停）
#   读 R/U66_figure3.R 存下的各分面画出的数据与图注（manuscript/_v16_build/U66_figure3_panels.rds），逐格对照补充材料 v15 S12.1 的「Standardized risks (g-computation)」表：
#   1. 画出的组 = S12.1 中 Reported 一栏为 "Reported" 的组；2. 每个画出的组：n、事件数相同，点估计与 CI 按 S12.1 的位数（比例三位小数，即百分数一位）相同；
#   3. 没画出的组 = 未达门槛的组，分面下方写的组名与 n 与 S12.1 相同；4. 每个分面写的失败重抽样数 = S12.1 的 bootstrap_failed；5. 六个分面，标签 A–F，上行主要对比、下行次要对比，每行依次为确认队列、发现队列、VitalDB
#   运行：Rscript --vanilla R/U66_figure3_check.R
# ============================================================
suppressPackageStartupMessages(library(data.table))
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
S <- rd(file.path("manuscript", "supplement_v15.md")); stopifnot(md5(file.path("manuscript", "supplement_v15.md")) == "a175d9b29815c32ba6155e5601148f3c")
Z <- readRDS(file.path("manuscript", "_v16_build", "U66_figure3_panels.rds")); PAN <- as.data.table(Z$PAN); SEL <- Z$SEL3
stopifnot(identical(names(SEL), LETTERS[1:6]), length(Z$data) == 6)
a <- which(startsWith(S, "### S12.1 ")); b <- which(startsWith(S, "### S12.2 ")); stopifnot(length(a) == 1, length(b) == 1)
S12 <- S[a:(b - 1)]
coh_head <- c(Confirmation = "##### Population C (n = 1,690): ", Discovery = "##### Discovery cohort R0 (n = 730): ", VitalDB = "##### VitalDB (n = 1,363): ")
std_table <- function(coh, ctr) { h <- which(S12 == paste0(coh_head[[coh]], ctr, " contrast")); stopifnot(length(h) == 1)
  t0 <- h + which(S12[(h + 1):length(S12)] == "**Standardized risks (g-computation)**")[1]; rows <- character(); i <- t0 + 1
  while (i <= length(S12) && !startsWith(S12[i], "| Group |")) i <- i + 1
  i <- i + 2; while (i <= length(S12) && startsWith(S12[i], "| ")) { rows <- c(rows, S12[i]); i <- i + 1 }
  rbindlist(lapply(rows, function(r) { cc <- trimws(strsplit(r, "|", fixed = TRUE)[[1]])[-1]
    data.table(grp = cc[1], n = as.integer(gsub(",", "", cc[2])), ev = as.integer(gsub(",", "", cc[3])), risk = cc[5], lo = cc[6], hi = cc[7], reported = cc[8] == "Reported", failed = as.integer(gsub(",", "", cc[9]))) })) }
R <- list(); ok_all <- TRUE
for (k in seq_along(SEL)) { i <- SEL[[k]]; L <- names(SEL)[k]
  coh <- sub("^(Confirmation|Discovery|VitalDB).*$", "\\1", as.character(PAN$cohort[i])); ctr <- if (grepl("^Primary", as.character(PAN$contrast[i]))) "primary" else "secondary"
  pos_ok <- (k <= 3 && ctr == "primary" || k > 3 && ctr == "secondary") && coh == c("Confirmation", "Discovery", "VitalDB")[(k - 1) %% 3 + 1]
  title_ok <- startsWith(Z$title[[k]], paste0(L, "  ")) && grepl(if (coh == "Confirmation") "(pre-specified)" else "(post hoc)", Z$title[[k]], fixed = TRUE)
  T <- std_table(coh, ctr); d <- as.data.table(Z$data[[k]]); d[, grp := as.character(grp)]
  drawn_ok <- setequal(d$grp, T[reported == TRUE]$grp) && nrow(d) == sum(T$reported)
  m <- merge(d, T, by = "grp", suffixes = c("", ".s"))
  val_ok <- nrow(m) == nrow(d) && all(m$n == m$n.s) && all(m$ev == m$ev.s) && all(sprintf("%.3f", m$risk / 100) == m$risk.s) && all(sprintf("%.3f", m$lo / 100) == m$lo.s) && all(sprintf("%.3f", m$hi / 100) == m$hi.s)
  cap <- gsub("\n", " ", Z$caption[[k]])
  fail_ok <- length(unique(T$failed)) == 1 && all(d$failed == T$failed[1]) && grepl(sprintf("Failed resamples: %s of 2,000.", prettyNum(T$failed[1], big.mark = ",")), cap, fixed = TRUE)
  nr <- T[reported == FALSE]
  below_ok <- if (nrow(nr)) grepl(sprintf("Below the reporting rule (not estimated): %s.", paste(sprintf("%s, n = %s", nr$grp, prettyNum(nr$n, big.mark = ",")), collapse = "; ")), cap, fixed = TRUE) else !grepl("Below the reporting rule", cap, fixed = TRUE)
  rule_ok <- all(T[reported == FALSE, n < 40 | ev < 10]) && all(T[reported == TRUE, n >= 40 & ev >= 10])            # S12.1 的门槛：少于 40 人或少于 10 个事件只描述
  ok <- pos_ok && title_ok && drawn_ok && val_ok && fail_ok && below_ok && rule_ok; ok_all <- ok_all && ok
  R[[k]] <- data.table(panel = L, cohort = coh, contrast = ctr, drawn = paste(sprintf("%s %s (%s–%s)", d$grp, sprintf("%.1f", d$risk), sprintf("%.1f", d$lo), sprintf("%.1f", d$hi)), collapse = "; "),
    not_drawn = if (nrow(nr)) paste(sprintf("%s, n = %d", nr$grp, nr$n), collapse = "; ") else "—", failed = T$failed[1],
    pos = pos_ok, title = title_ok, drawn_set = drawn_ok, values = val_ok, failed_ok = fail_ok, below = below_ok, rule = rule_ok) }
R <- rbindlist(R)
F3 <- file.path("manuscript", "figures_v16", paste0("Figure3.", c("png", "pdf", "tif"))); stopifnot(all(file.exists(F3)))
yn <- function(b) ifelse(b, "是", "**否**")
writeLines(c("# U66：图 3（六个分面）的读回核对（R/U66_figure3_check.R 自动生成）", "", sprintf("生成：%s。对照：补充材料 v15 S12.1（MD5 a175d9b29815c32ba6155e5601148f3c）的标准化风险表；分面数据：manuscript/_v16_build/U66_figure3_panels.rds", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  sprintf("结论：%s", if (ok_all) "PASS" else "FAIL"), "",
  "| 分面 | 队列 | 对比 | 画出的组：标准化风险 %（95% CI） | 没画出的组（未达门槛） | 失败的重抽样 | 位置 | 标题（字母、pre-specified / post hoc） | 画出的组 = S12.1 的 Reported | 点估计与 CI 相同 | 失败数相同 | 未达门槛的列表相同 | 门槛规则一致 |", "|---|---|---|---|---|---|---|---|---|---|---|---|---|",
  sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s |", R$panel, R$cohort, R$contrast, R$drawn, R$not_drawn, prettyNum(R$failed, big.mark = ","), yn(R$pos), yn(R$title), yn(R$drawn_set), yn(R$values), yn(R$failed_ok), yn(R$below), yn(R$rule)), "",
  "- 门槛：少于 40 人或少于 10 个事件的组只描述，不估计（S12.1 Reported 一栏）。",
  sprintf("- 图文件：%s", paste(sprintf("%s（MD5 %s）", basename(F3), md5(F3)), collapse = "；")),
  "- 字号：见 output_safe/U66_figure_check.md（同一条作图链计算；图 3 按最终宽度 6.75 英寸最小 8.0 pt）。"), file.path("output_safe", "U66_figure3_check.md"), useBytes = TRUE)
if (!ok_all) stop("图 3 的读回核对不符")
cat("figure 3 check PASS\n")
