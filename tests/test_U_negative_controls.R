# ============================================================
# 阴性对照（2026-10-11）：证明各把关检查在有差异时确实报「不一致 / FAIL」
# 每项同时做阳性对照（不改动 → 应报一致）与阴性对照（改动一处 → 必须报不一致）；所有改动只在内存或临时副本中进行，
# 不改动任何真实的 R0 文件、存档或已保存的结果。只输出「改动了什么 → 检查报告了什么」，不输出任何数值结果。
# 运行：Rscript tests/test_U_negative_controls.R（项目根目录）；输出 output_safe/U_negative_controls.txt
# ============================================================
source("U8_verify_tools.R")
D <- "derived_local/U6_internal"
res <- list(); out <- character()
log_ <- function(item, change, report, expect_ok, lab = c("一致", "不一致")) {
  pass <- identical(report, expect_ok)
  line <- sprintf("%s  [%s] 改动：%s → 检查报告：%s（预期：%s）", if (pass) "PASS" else "FAIL", item, change,
                  if (report) lab[1] else lab[2], if (expect_ok) lab[1] else lab[2])
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- pass
}

# ---------- 1. R9 零分布独立核对 ----------
saved <- as.data.frame(fread("output_safe/tables/R9_null_replicates.csv"))
S <- readRDS(file.path(D, "real_moduleB_mover_spec384.rds"))$S_null
log_("R9 核对", "无（真实主运行的零分布与存档原样比较）", all(check_r9(saved, S)$ok), TRUE)
s1 <- saved; i <- which(s1$family == "all" & s1$rep == 1000); s1$n_sig[i] <- s1$n_sig[i] + 1
log_("R9 核对", "存档副本中 all 组第 1000 次重复的同向显著个数 +1", all(check_r9(s1, S)$ok), FALSE)
s2 <- saved; i <- which(s2$family == "all_presd" & s2$rep == 1); s2$median[i] <- s2$median[i] + 1e-6
log_("R9 核对", "存档副本中 all_presd 组第 1 次重复的中位 log OR +1e-6", all(check_r9(s2, S)$ok), FALSE)
s3 <- saved; i <- which(s3$family == "bin_excl_unbalanced" & s3$rep == 2000); s3$stouffer[i] <- s3$stouffer[i] - 1e-6
log_("R9 核对", "存档副本中 bin_excl_unbalanced 组第 2000 次重复的 Stouffer Z −1e-6", all(check_r9(s3, S)$ok), FALSE)
s4 <- saved[!(saved$family == "cont" & saved$rep == 500), ]
log_("R9 核对", "存档副本中删去 cont 组第 500 次重复（重复数不符）", all(check_r9(s4, S)$ok), FALSE)
# 对照：冻结代码中有缺陷的写法（saved[family == k]）在同样的改动下也报「通过」——说明阴性对照能区分有效与无效的核对
frozen_style <- function(sv_all, S_null) { sv_all <- as.data.table(sv_all); ok <- TRUE
  for (k in unique(sv_all$family)) { sv <- sv_all[family == k][order(rep)]; nw <- S_null[[k]]
    ok <- ok && all(sv$n_sig == nw[, 2]) && all(sv$k == nw[, 4]) && suppressWarnings(max(abs(sv$median - nw[, 1]))) < 1e-9 &&
      suppressWarnings(max(abs(sv$stouffer - nw[, 3]))) < 1e-9 }
  ok }
fs_ok <- frozen_style(s1, S)
out <- c(out, sprintf("说明  [冻结代码的写法] 改动：同上（all 组第 1000 次 +1）→ 有缺陷的写法报告：%s（证实该写法不比较任何重复）", if (fs_ok) "一致" else "不一致"))
cat(tail(out, 1), "\n")
res[[length(res) + 1]] <- isTRUE(fs_ok)   # 预期为「一致」（即缺陷存在），作为对缺陷的确认

# ---------- 2. 点估计复核（差 ≤1e-10） ----------
A0 <- readRDS(file.path(D, "real_moduleA.rds")); A1 <- readRDS(file.path(D, "real_recheck_moduleA.rds"))
log_("点估计复核", "无（主运行与复核运行原样比较，模块 A）", all(cmp_points(A0, A1, POINT_PARTS$moduleA)), TRUE)
A2 <- A1; A2$MOVER$PT["b", "D3_0"] <- A2$MOVER$PT["b", "D3_0"] + 1e-8
log_("点估计复核", "复核结果副本中 MOVER D3 起点 0 的 log OR +1e-8", all(cmp_points(A0, A2, POINT_PARTS$moduleA)), FALSE)
B0 <- readRDS(file.path(D, "real_moduleB_vitaldb.rds")); B1 <- readRDS(file.path(D, "real_recheck_moduleB_vitaldb.rds"))
B2 <- B1; B2$FM$p <- B2$FM$p + 1e-8
log_("点估计复核", "复核结果副本中 VitalDB 主要分析的样条整体 P +1e-8", all(cmp_points(B0, B2, POINT_PARTS$moduleB_vitaldb)), FALSE)
B3 <- B1; B3$SENS[[1]]$b[1] <- B3$SENS[[1]]$b[1] + 1e-9
log_("点估计复核", "复核结果副本中第一个敏感性人群的 log OR +1e-9", all(cmp_points(B0, B3, POINT_PARTS$moduleB_vitaldb)), FALSE)

# ---------- 3. 模块 A 两次独立运行的哈希比较 ----------
V1 <- readRDS(file.path(D, "dryrun_valA1_moduleA.rds")); V2 <- readRDS(file.path(D, "dryrun_valA2_moduleA.rds"))
log_("模块 A 哈希", "无（两次独立运行的 MOVER bootstrap 系数原样比较）", identical(hash_obj(V1$MOVER$bt_b), hash_obj(V2$MOVER$bt_b)), TRUE)
V3 <- V2$MOVER$bt_b; V3[1234, "D2_3"] <- V3[1234, "D2_3"] + 1e-12
log_("模块 A 哈希", "第 2 次运行副本中第 1234 次重抽样、D2 起点 3 的系数 +1e-12", identical(hash_obj(V1$MOVER$bt_b), hash_obj(V3)), FALSE)

# ---------- 4. 结局保护 ----------
Sys.unsetenv("U_REAL_OUTCOME")
g_out <- system2(file.path(R.home("bin"), "Rscript"), "tests/test_U_outcome_guard.R", stdout = TRUE, stderr = TRUE)
g_pass <- any(grepl("全部通过", g_out)) && !any(grepl("^FAIL", g_out))
log_("结局保护", "未设置 U_REAL_OUTCOME（以及设为非口令值 'yes'）时运行结局保护测试（含 G1 默认试跑、G9 只有确切口令才启用）", g_pass, TRUE,
     lab = c("9/9 通过（均拒绝真实结局）", "有失败"))
source("U_outcome_guard.R")
log_("结局保护", "未设置 U_REAL_OUTCOME 时载入 U_outcome_guard.R", isTRUE(U_REAL), FALSE,
     lab = c("启用真实结局", "拒绝真实结局（试跑模式）"))

# ---------- 5. 99_verify 的 MD5 清单（V13a 原代码，作用于临时副本） ----------
v <- readLines("99_verify.R", encoding = "UTF-8")
a <- grep("^# V13a", v); b <- grep("^# V13b", v) - 1
v13a <- v[a:b]
tmpdir <- "output_safe/_U8_negctl_tmp"; dir.create(tmpdir, showWarnings = FALSE)
src0 <- "output_safe/05_results.txt"                                         # 真实 R0 文件只读、不改动
cp <- file.path(tmpdir, "05_results_copy.txt"); invisible(file.copy(src0, cp, overwrite = TRUE))
man <- file.path(tmpdir, "manifest_tmp.md")
writeLines(c("| 文件 | 字节 | MD5 |", "| --- | --- | --- |", sprintf("| %s | %d | %s |", cp, file.size(cp), unname(tools::md5sum(src0)))), man)
run_v13a <- function() {
  env <- new.env(); env$RESULT <- NA
  env$chk <- function(id, desc, ok, detail = "") assign("RESULT", isTRUE(ok), envir = env)
  code <- gsub("\"R0_output_manifest.md\"", sprintf("\"%s\"", man), v13a, fixed = TRUE)
  eval(parse(text = code, encoding = "UTF-8"), envir = env)
  env$RESULT
}
log_("99_verify V13a", "无（临时副本与清单中的 MD5 相同）", run_v13a(), TRUE, lab = c("PASS", "FAIL"))
raw <- readBin(cp, "raw", file.size(cp)); raw[100] <- as.raw(bitwXor(as.integer(raw[100]), 1L)); writeBin(raw, cp)
log_("99_verify V13a", "临时副本第 100 个字节翻转 1 位（真实 R0 文件未改动）", run_v13a(), FALSE, lab = c("PASS", "FAIL"))
unlink(tmpdir, recursive = TRUE)
r0_intact <- identical(unname(tools::md5sum(src0)), sub(".*\\| ([0-9a-f]{32}) \\|$", "\\1", grep(paste0("| ", src0, " |"), readLines("R0_output_manifest.md", encoding = "UTF-8"), value = TRUE, fixed = TRUE)[1]))
log_("99_verify V13a", "（核对）对照后真实 R0 文件 05_results.txt 的 MD5 仍与清单相同", r0_intact, TRUE, lab = c("相同", "不同"))

n_fail <- sum(!unlist(res))
writeLines(c(sprintf("阴性对照    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), out, sprintf("合计：%d 项，失败 %d 项", length(res), n_fail)),
           "output_safe/U_negative_controls.txt")
if (n_fail > 0) stop(n_fail, " 项失败")
cat("全部通过：", length(res), "项\n")
