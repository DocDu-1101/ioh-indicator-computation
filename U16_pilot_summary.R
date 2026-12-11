# ============================================================
# U16：模块 F 计时试跑的汇总（方案 v2.0 §3.7：试跑结果除用时与失败数外不看）。不计算、不输出任何估计值或表现指标。
# 读取：output_safe/U9_tables/<Dir>/ 的步骤记录（.done：步骤类别、列、用时、校准求值次数）、准备汇总（只看是否存在）、
#   段文件（只取每个重复的失败标志与失败的列）、bootstrap 验证段（只取重复数与失败的重抽样数）；
#   output_safe/U9_tables/<Dir>_status.tsv（每个情形每一步的开始、结束、用时、退出码）；output_safe/U9_tables/U13_chunk_attempts.tsv（每个进程的用时）
# 输出：output_safe/U16_pilot_summary.md（每次运行重写）
#   1. 各情形：准备是否完成（未完成 = 未校准或真值失败）、各步用时、重复数、失败数（方法 × 版本：v1.1 / 仅稳定性 / 运行错误）
#   2. 每个 R 进程的用时（各步的平均与最大），用于检查 ≤ 3 分钟
#   3. 外推：n_sim = 1,000（P3、P4 全人群另算 500）的总用时（准备 + 重复 + bootstrap 验证 100 个重复）；方案 §3.7 的 48 小时规则
# 用法：Rscript U16_pilot_summary.R [Dir，默认 U14F_pilot]
# ============================================================
source("config.R")
a <- commandArgs(trailingOnly = TRUE); DIRN <- if (length(a)) a[1] else "U14F_pilot"
Sys.setenv(U13F_LIB_ONLY = "1"); EF <- new.env(); sys.source("U13_T5_run.R", envir = EF); Sys.unsetenv("U13F_LIB_ONLY")
D <- file.path(U9_DIR, DIRN)                                                       # U9_DIR 在 U9_tools.R（由 U13_T5_run.R 载入）
SC <- EF$SCEN; GROUP <- function(p) ifelse(p %in% c("P1", "P2"), "第 1 组（P1、P2）", ifelse(p %in% c("P3s", "P4s"), "第 2 组（P3s、P4s）", "第 3 组（P3、P4 全人群）"))
st <- if (file.exists(paste0(D, "_status.tsv"))) fread(paste0(D, "_status.tsv"), encoding = "UTF-8") else data.table()
if (nrow(st)) setnames(st, c("scen", "task", "size", "t0", "t1", "secs", "code"))
att <- fread(file.path(U9_DIR, "U13_chunk_attempts.tsv"), header = FALSE, sep = "\t", fill = TRUE, encoding = "UTF-8")[V2 == "U13_T5_run.R" & !grepl("跳过", V4)]   # 已完成而跳过的段不算进程
att[, `:=`(t = as.POSIXct(V1), secs = suppressWarnings(as.numeric(sub(" 秒", "", V6))), ok = grepl("^退出码 0（", V5))]
POP <- list()
popP <- function(p) { if (is.null(POP[[p]])) POP[[p]] <<- EF$load_pop_F(p); POP[[p]] }
rows <- list(); fails <- list(); procs <- list()
for (i in SC$idx) { sc <- SC[i]
  dn <- list.files(D, sprintf("^S%02d_step_[0-9]{3}[.]done$", i), full.names = TRUE)
  if (!length(dn) && !nrow(st[scen == i])) next
  stp <- rbindlist(lapply(dn, function(f) { x <- strsplit(readLines(f, warn = FALSE)[1], "\t")[[1]]; data.table(kind = x[1], secs = as.numeric(x[3]), n_fit = as.integer(x[4])) }))
  nst <- nrow(EF$setup_steps(popP(sc$pop)))
  fr <- list.files(D, sprintf("^S%02d_[0-9]{4}-[0-9]{4}[.]rds$", i), full.names = TRUE)
  R <- unlist(lapply(fr, function(f) readRDS(f)$reps), recursive = FALSE)
  fb <- list.files(D, sprintf("^S%02d_boot_[0-9]{4}-[0-9]{4}[.]rds$", i), full.names = TRUE)
  RB <- unlist(lapply(fb, function(f) readRDS(f)$reps), recursive = FALSE)
  s_t <- function(tk) { x <- st[scen == i & task == tk]; if (nrow(x)) sum(x$secs) else NA_real_ }
  s_c <- function(tk) { x <- st[scen == i & task == tk]; if (nrow(x)) paste(unique(x$code), collapse = ",") else "—" }
  for (tk in c("setup", "reps", "bootval")) { x <- st[scen == i & task == tk]
    if (nrow(x)) { w <- att[t > as.POSIXct(min(x$t0)) & t <= as.POSIXct(max(x$t1)) + 1]   # 进程记录的时间是进程结束时间；与上一步交界的那一行属于上一步
      if (nrow(w)) procs[[length(procs) + 1]] <- data.table(scen = i, pop = sc$pop, task = tk, size = x$size[1], n_proc = nrow(w), n_retry = sum(!w$ok), mean_s = mean(w$secs), max_s = max(w$secs)) } }
  rows[[length(rows) + 1]] <- data.table(情形 = i, 人群 = sc$pop, 机制 = sc$mech, OR = sc$or, γ0 = sc$gamma0, 组 = GROUP(sc$pop),
    准备步骤 = sprintf("%d / %d", nrow(stp), nst), 准备完成 = file.exists(file.path(D, sprintf("S%02d_setup.rds", i))) || nrow(stp) == nst,
    校准用时_秒 = if (nrow(stp[kind == "cal"])) stp[kind == "cal"]$secs[1] else NA_real_, 校准求值次数 = if (nrow(stp[kind == "cal"])) stp[kind == "cal"]$n_fit[1] else NA_integer_,
    真值步骤用时_秒 = sum(stp[kind != "cal"]$secs), 准备总用时_秒 = s_t("setup"), 准备退出码 = s_c("setup"),
    重复数 = length(R), 重复总用时_秒 = s_t("reps"), 重复退出码 = s_c("reps"),
    线性失败 = sum(vapply(R, `[[`, logical(1), "fail_lin")), 样条失败 = sum(vapply(R, `[[`, logical(1), "fail_sp")),
    bootstrap验证重复 = length(RB), bootstrap验证用时_秒 = s_t("bootval"), bootstrap失败重抽样 = if (length(RB)) sum(vapply(RB, `[[`, numeric(1), "boot_fail")) else NA_real_)
  if (length(R)) fails[[length(fails) + 1]] <- cbind(data.table(情形 = i, 人群 = sc$pop, 机制 = sc$mech), EF$fail_by_version(R, popP(sc$pop)))
}
T1 <- rbindlist(rows); FV <- rbindlist(fails); PR <- rbindlist(procs)
if (!nrow(T1)) { writeLines(c("# U16 模块 F 计时试跑汇总（方案 v2.0 §3.7）", "", paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　目录：", DIRN), "", "尚无已运行的情形。"),
                            file.path(OUT_DIR, "U16_pilot_summary.md")); quit(status = 0) }
f0 <- function(x) ifelse(is.na(x), "—", formatC(x, format = "f", digits = 0)); f1 <- function(x) ifelse(is.na(x), "—", formatC(x, format = "f", digits = 1))
mdt <- function(d) { if (!nrow(d)) return("（无）"); h <- names(d); c(paste0("| ", paste(h, collapse = " | "), " |"), paste0("|", paste(rep(" --- ", length(h)), collapse = "|"), "|"),
  apply(d, 1, function(r) paste0("| ", paste(ifelse(is.na(r), "—", r), collapse = " | "), " |"))) }
# 外推（每个情形）：准备用时照计；重复用时按 n / 已完成重复数 线性外推；bootstrap 验证按 100 / 已完成重复数
EX <- T1[, .(情形, 人群, 组, 准备 = 准备总用时_秒, 每重复 = 重复总用时_秒 / pmax(重复数, 1), 每验证重复 = bootstrap验证用时_秒 / pmax(bootstrap验证重复, 1), 重复数)]
EX[, `:=`(n1000 = 准备 + 每重复 * 1000 + ifelse(is.na(每验证重复), 0, 每验证重复 * 100),
          n_rule = 准备 + 每重复 * ifelse(人群 %in% c("P3", "P4"), 500, 1000) + ifelse(is.na(每验证重复), 0, 每验证重复 * 100))]
done_all <- nrow(T1) == nrow(SC) && all(T1$重复数 >= 20)
tot1000 <- sum(EX$n1000, na.rm = TRUE) / 3600; totrule <- sum(EX$n_rule, na.rm = TRUE) / 3600
md <- c("# U16 模块 F 计时试跑汇总（方案 v2.0 §3.7）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U16_pilot_summary.R`　　目录：output_safe/U9_tables/", DIRN, "（逐行真值影响量在 derived_local、vitaldb_local 的同名目录）"), "",
  "**只报告用时与失败数**（方案 §3.7：试跑结果除用时与失败数外不看）。没有计算或查看任何估计值、真值或表现指标；校准只报告是否完成与求值次数。", "",
  sprintf("已运行的情形：%d / 64；完成 20 个重复的情形：%d。", nrow(T1), sum(T1$重复数 >= 20)), "",
  "## 1. 各情形的用时与完成情况", "",
  mdt(T1[, .(情形, 人群, 机制, OR, γ0, 准备步骤, 准备完成 = ifelse(准备完成, "是", "**否**"), 校准用时_秒 = f1(校准用时_秒), 校准求值次数, 真值步骤用时_秒 = f0(真值步骤用时_秒),
             准备总用时_秒 = f0(准备总用时_秒), 重复数, 重复总用时_秒 = f0(重复总用时_秒), 线性失败, 样条失败, bootstrap验证重复, bootstrap验证用时_秒 = f0(bootstrap验证用时_秒), bootstrap失败重抽样)]), "",
  "**未完成准备的情形（未校准或真值失败）**：", if (any(!T1$准备完成)) paste0("情形 ", paste(T1[准备完成 == FALSE]$情形, collapse = "、"), "（见状态表与运行记录）") else "无。", "",
  "## 2. 失败数（方法 × 版本；一个版本在某重复中失败 = 它的任一起点或参照的拟合失败；排除规则：任一列失败，该重复在该方法中整体排除）", "",
  "方法：lin = 线性工作模型；bin = ≥15 分钟二分模型（线性失败时不拟合，记同一原因）；sp = 样条（E1）。", "",
  mdt(if (nrow(FV)) FV[失败 > 0, .(情形, 人群, 机制, 方法, version, n_rep, 失败, v11, 仅稳定性, 运行错误)] else FV), "",
  if (nrow(FV)) sprintf("全部情形合计：失败的（方法 × 版本 × 重复）%d 个；其中 v1.1 规则 %d、仅因稳定性检查 %d、运行错误 %d。未列出的情形与版本没有失败。", sum(FV$失败), sum(FV$v11), sum(FV$仅稳定性), sum(FV$运行错误)) else "", "",
  "## 3. 每个 R 进程的用时（目标：平均 ≤ 3 分钟）", "",
  mdt(if (nrow(PR)) PR[, .(情形 = scen, 人群 = pop, 步骤 = task, 每段大小 = size, 进程数 = n_proc, 失败后重试 = n_retry, 平均_秒 = f0(mean_s), 最长_秒 = f0(max_s))] else PR), "",
  "## 4. 外推到正式试跑（方案 §3.7）", "",
  "每个情形：准备用时（正式试跑重新计算）+ 每个重复的用时 × n_sim + bootstrap 验证（情形 2、6）每个重复的用时 × 100。", "",
  mdt(EX[, .(情形, 人群, 准备_秒 = f0(准备), 每重复_秒 = f1(每重复), 每验证重复_秒 = f1(每验证重复), `n_sim = 1000 合计_小时` = f1(n1000 / 3600), `P3、P4 用 500 合计_小时` = f1(n_rule / 3600))]), "",
  sprintf("**合计**：全部情形 n_sim = 1,000 为 %.1f 小时；P3、P4 全人群改用 500 为 %.1f 小时。", tot1000, totrule),
  if (done_all) sprintf("**方案 §3.7 的规则**：预计总时间 %s 48 小时 → %s。", if (tot1000 > 48) ">" else "≤", if (tot1000 > 48) "P3、P4 全人群的 n_sim 降为 500，并报告 MCSE" else "全部情形 n_sim = 1,000")
  else "**方案 §3.7 的规则**：全部 64 个情形完成后再判定（目前的合计只含已运行的情形）。", "")
writeLines(md, file.path(OUT_DIR, "U16_pilot_summary.md")); cat("完成：output_safe/U16_pilot_summary.md；情形", nrow(T1), "\n")
