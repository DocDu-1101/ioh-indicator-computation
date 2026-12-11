# ============================================================
# U10 第 7 项：模块 E 的设计参数（方案 v2 草稿 §2.3；只用暴露数据与协变量，不读结局）
# 人群：A-MOVER（320）；A-VitalDB（745；协变量完整 738——只用协变量判断完整性：年龄、ASA 三类、术式组、入路、log 时长）
# 参照版本暴露（MOVER R1；VitalDB R-hi）：≤0、≤5、≤10、≤15、≥30、≥60 分钟的人数
# 参照点 r：{0, 5, 10, 15} 中，两个队列都有 ≥20 人暴露 ≤ r 的最小值（VitalDB 用 745 与 738 中较少的一个判断）
# 比较点 c ∈ {30, 60}：两个队列都有 ≥20 人暴露 ≥ c 才报告
# MOVER 计数 <11 隐藏，并防止由相减得出（suppress_counts）
# 输出：output_safe/U9_tables/U10_moduleE_design.txt
# ============================================================
source("config.R"); source("U_vitaldb_prep.R"); source("U9_tools.R"); source("U9b_lib.R")
mov <- readRDS(file.path(LOCAL_DIR, "U5_moduleA_mover.rds")); vit <- readRDS(file.path("vitaldb_local", "U5_moduleA_vitaldb.rds"))
XM <- mov$metrics[version == "R1" & phase == 0]$min_below
XVd <- vit$metrics[version == "Rhi" & phase == 0, .(LOG_ID, X = min_below)]
stopifnot(length(XM) == 320, nrow(XVd) == 745)
COLS <- c("caseid", "age", "sex", "asa", "approach", "anestart", "aneend", "emop", "preop_htn", "preop_dm", "preop_cr", "preop_hb")
assert_no_outcome(COLS, OUTCOME_FIELDS_VITAL)
ids <- fread(file.path("vitaldb_local", "cohort_r2_ids.csv"))[cohort == "main"]
cv <- merge(vitaldb_covariates(fread(file.path(VITALDB_DIR, "clinical_data.csv"), select = COLS, na.strings = NA_STRINGS)[caseid %in% ids$caseid]),
            ids[, .(caseid, grp)], by = "caseid")
cc <- cv[complete.cases(cv[, .(age_num, asa3, grp, mis, log_dur)]), as.character(caseid)]
XV738 <- XVd[LOG_ID %in% cc]$X
stopifnot(length(XV738) == 738)
cells_of <- function(x) c(z = sum(x == 0), a = sum(x > 0 & x <= 5), b = sum(x > 5 & x <= 10), c = sum(x > 10 & x <= 15), d = sum(x > 15 & x < 30), e = sum(x >= 30 & x < 60), f = sum(x >= 60))
Q <- list(`≤0` = "z", `≤5` = c("z", "a"), `≤10` = c("z", "a", "b"), `≤15` = c("z", "a", "b", "c"), `≥30` = c("e", "f"), `≥60` = "f")
exact <- function(x) vapply(Q, function(s) sum(cells_of(x)[s]), numeric(1))
EM <- exact(XM); EV <- exact(XVd$X); EV738 <- exact(XV738)
shownM <- suppress_counts(cells_of(XM), Q)
RS <- c(0, 5, 10, 15); ok_r <- vapply(RS, function(r) sum(XM <= r) >= 20 && min(sum(XVd$X <= r), sum(XV738 <= r)) >= 20, logical(1))
r <- if (any(ok_r)) RS[which(ok_r)[1]] else NA
ok_c <- vapply(c(30, 60), function(cc_) sum(XM >= cc_) >= 20 && min(sum(XVd$X >= cc_), sum(XV738 >= cc_)) >= 20, logical(1))
fmtn <- function(v) ifelse(v > 0 & v < MIN_CELL, "<11", format(v, big.mark = ",", trim = TRUE))   # VitalDB 流程以外的汇总也按 <11 显示（UPGRADE_RULES）
tab <- data.table(暴露 = names(Q), `A-MOVER（320）` = unname(shownM), `A-VitalDB（745）` = fmtn(EV), `A-VitalDB（738，协变量完整）` = fmtn(EV738))
out <- c(sprintf("U10 第 7 项：模块 E 设计参数（参照版本暴露，只用暴露数据）    %s", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
  paste(capture.output(print(tab, row.names = FALSE)), collapse = "\n"), "",
  sprintf("参照点规则：{0, 5, 10, 15} 中两个队列都有 ≥20 人暴露 ≤ r 的最小值。逐项：%s",
          paste(sprintf("r = %d：MOVER %s，VitalDB(745/738) %s", RS, ifelse(vapply(RS, function(r_) sum(XM <= r_) >= 20, logical(1)), "≥20", "<20"),
                        ifelse(vapply(RS, function(r_) min(sum(XVd$X <= r_), sum(XV738 <= r_)) >= 20, logical(1)), "≥20", "<20")), collapse = "；")),
  sprintf("**参照点 r = %s 分钟**", r),
  sprintf("比较点支持（两个队列都有 ≥20 人暴露 ≥ c）：c = 30 %s；c = 60 %s", if (ok_c[1]) "满足" else "不满足", if (ok_c[2]) "满足" else "不满足"))
writeLines(out, file.path(U9_DIR, "U10_moduleE_design.txt")); cat(out, sep = "\n")
