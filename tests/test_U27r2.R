# ============================================================
# U27 r2 的单元测试（2026-10-22 18:00）：核心集术式分组的唯一改动。不读取任何结局；人群 C 只读暴露与协变量列；不打印行级数据
#   R1 r2 的八组、四大类、映射与台数与冻结的 R/U28_lib_c1.R（登记方案 §4 Covariates）完全相同
#   R2 人群 C：r2 的四大类台数 577 / 477 / 413 / 223（make_design 内断言）；完整集、共有协变量、分钟、八组与 r1 逐元素相同；核心集秩 9，只有四大类的三列与 r1 不同
#   R3 只有核心集改变：主要情景 S01 前 20 次重复（种子与正式运行相同）的结局概率、事件数、CH1、CH2 与 r1 设计逐列相同
#   R4 make_design 遇到八组以外的术式名称即停止
# 输出：output_safe/U9_tables/U27r2_tests.txt
# ============================================================
source("config.R"); source("R/U27r2_lib.R")
res <- list(); out <- character()
rec <- function(id, what, ok, detail = "") { line <- sprintf("%s  [%s] %s%s", if (isTRUE(ok)) "PASS" else "FAIL", id, what, if (nzchar(detail)) paste0("｜", detail) else "")
  out <<- c(out, line); cat(line, "\n"); res[[length(res) + 1]] <<- isTRUE(ok) }
u28 <- new.env(); sys.source("R/U28_lib_c1.R", envir = u28)
rec("R1", "r2 的八组、四大类、映射与台数与冻结的 R/U28_lib_c1.R 相同",
    identical(G8_R2, u28$G8) && identical(BIG4_R2, u28$BIG4) && identical(BIG4_OF_R2, u28$BIG4_OF) && identical(BIG4_N_R2, u28$BIG4_N),
    paste(sprintf("%s %d", names(BIG4_N_R2), BIG4_N_R2), collapse = "、"))
d <- load_C(file.path(LOCAL_DIR, "C0b3_confirm_exposure.parquet"))
D1 <- make_design_r1(d); D2 <- make_design(d)
bc1 <- grepl("^big", colnames(D1$Xc)); bc2 <- grepl("^big", colnames(D2$Xc))
n_r1 <- table(d$big)
rec("R2", "人群 C：完整集、共有协变量、分钟、八组与 r1 逐元素相同；核心集秩 9，非四大类的列相同，四大类的三列不同",
    identical(D1$Xf, D2$Xf) && identical(D1$SH, D2$SH) && identical(D1$x10, D2$x10) && identical(D1$i15, D2$i15) && identical(D1$g8, D2$g8) &&
      qr(D2$Xc)$rank == 9 && sum(bc2) == 3 && identical(unname(D1$Xc[, !bc1]), unname(D2$Xc[, !bc2])) && !identical(unname(D1$Xc[, bc1]), unname(D2$Xc[, bc2])),
    sprintf("r1 的四大类：%s；r2：%s", paste(sprintf("%s %d", names(n_r1), as.integer(n_r1)), collapse = "、"),
            paste(sprintf("%s %d", names(BIG4_N_R2), BIG4_N_R2), collapse = "、")))
CF <- readRDS(file.path(LOCAL_DIR, "U27_r0_coefs.rds"))
sc <- SCEN[id == "S01"]; PR1 <- scen_probs(D1, CF, sc); PR2 <- scen_probs(D2, CF, sc)
keep <- c("seed", "e1", "e2", "e3", "phi12", "phi13", "phi23", "why1", "why2a", "why2b", paste0(c("st_", "p_", "pos_", "m_", "set_"), rep(c("CH1", "CH2"), each = 5)))
A <- rbindlist(lapply(1:20, function(r) one_rep(D1, PR1, rep_seed(sc$s, r)))); B <- rbindlist(lapply(1:20, function(r) one_rep(D2, PR2, rep_seed(sc$s, r))))
n3 <- sum(A$p_CH3a != B$p_CH3a, na.rm = TRUE) + sum(A$p_CH3b != B$p_CH3b, na.rm = TRUE)
rec("R3", "S01 前 20 次重复：结局概率相同；事件数、相关、CH1、CH2 的全部结果列与 r1 设计逐列相同（只有 CH3a、CH3b 可能不同）",
    identical(PR1, PR2) && isTRUE(all.equal(A[, ..keep], B[, ..keep], check.attributes = FALSE, tolerance = 0)),
    sprintf("CH3a 或 CH3b 的 P 值不同的格子 %d 个（共 40 个）", n3))
bad <- copy(d); bad[1, g8 := "不在八组中"]
rec("R4", "make_design 遇到八组以外的术式名称即停止", inherits(tryCatch(make_design(bad), error = function(e) e), "error"))
n_ok <- sum(unlist(res)); n <- length(res)
writeLines(c(paste0("U27 r2 单元测试（", format(Sys.time(), "%Y-%m-%d %H:%M"), "）"), out, sprintf("合计 %d 项，通过 %d 项，失败 %d 项", n, n_ok, n - n_ok)),
           file.path(OUT_DIR, "U9_tables", "U27r2_tests.txt"), useBytes = TRUE)
