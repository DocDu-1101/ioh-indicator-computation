# ============================================================
# U25c 第 1b 项：VitalDB 完整病例中 ASA 4–5 的人数（只用协变量与暴露数据，不读结局）
#   主要对比：pop_VDB(FALSE) 的完整病例（模块 L 的 VitalDB 人群，1,326；函数内断言不含结局字段）
#   次要对比：其中规格时间窗有定义的动脉线病例（v3-real-r1 的 M_VDB_cases.csv 的 art 与 spec_defined；同 R/U28_lib_l.R::l_population；725 例）
#   与 U29c 由 bootstrap 失败比例按 e^−k 反推的约 2 人（279 / 2,000）、约 1 人（753 / 2,000）对照；另算按实际人数 k 预期的
#   「该水平一个都没抽到」的比例 (1 − k/n)^n，与 U29c 表中「asa34-5｜未被抽到」的次数比较
#   输出：output_safe/U25c_vdb_asa.md（计数 1–10 显示为 <11）；manuscript/_supp_parts/U25c_vdb_asa_exact.md（精确数，供补充材料 S9）
# ============================================================
source("config.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U9b_lib.R"); source("U12_lib.R"); source("R/U28_data.R")
pv <- pop_VDB(FALSE); stopifnot(nrow(pv) == 1326, !any(c("dis", "opend", "death_inhosp", "primary") %in% names(pv)))
mc <- fread(file.path(LOCAL_DIR, "U29_real", "run1", "M_VDB_cases.csv"), select = c("LOG_ID", "art", "spec_defined"), colClasses = list(character = "LOG_ID"))
pv[, `:=`(art = mc$art[match(as.character(LOG_ID), mc$LOG_ID)], spec_defined = mc$spec_defined[match(as.character(LOG_ID), mc$LOG_ID)])]; stopifnot(!anyNA(pv$art), !anyNA(pv$spec_defined))
P <- list(primary = pv[spec_defined == TRUE], secondary = pv[art == TRUE & spec_defined == TRUE])      # 同 R/U28_lib_l.R::l_population（规格时间窗有定义；次要另加动脉线）
nL <- c(primary = sum(fread(file.path(LOCAL_DIR, "U29_real", "run1", "L_VDB_primary_adjusted.csv"), encoding = "UTF-8")$n),
        secondary = sum(fread(file.path(LOCAL_DIR, "U29_real", "run1", "L_VDB_secondary_adjusted.csv"), encoding = "UTF-8")$n))
# 次要对比实际为 725 例（= L_VDB_secondary_adjusted 的 n 之和）；指令与 U29_review.md 写的 738 是 v1.1 模块 A 的 VitalDB 动脉线人群（定义不同），见 U25c 待决定
stopifnot(nrow(P$primary) == 1326, nrow(P$primary) == nL[["primary"]], nrow(P$secondary) == nL[["secondary"]])
k <- vapply(P, function(d) sum(d$asa3 == "4-5", na.rm = TRUE), 0); n <- vapply(P, nrow, 0)
stopifnot(!anyNA(pv$asa3))
fail <- c(primary = 279, secondary = 753); absent <- c(primary = 278, secondary = 739)           # U29c：失败次数（L_VDB_*_adjusted 的 bootstrap_failed）与四组模型「asa34-5｜未被抽到」次数
infer <- c(primary = 2, secondary = 1)                                                            # U29c 按 e^−k 反推的人数
expp <- (1 - k / n)^n
row <- function(m, cnt) sprintf("| %s | %s | %s | %s | 约 %d | %s | %.3f（%s / 2,000） | %d / 2,000（%.3f） | %s |", c(primary = "主要对比（全部完整病例）", secondary = "次要对比（动脉线完整病例）")[[m]],
  format(n[[m]], big.mark = ","), cnt(k[[m]]), sprintf("%.3f", fail[[m]] / 2000), infer[[m]], if (k[[m]] == infer[[m]]) "相符" else "不符", expp[[m]], format(round(2000 * expp[[m]]), big.mark = ","),
  absent[[m]], absent[[m]] / 2000, if (abs(absent[[m]] - 2000 * expp[[m]]) <= 3 * sqrt(2000 * expp[[m]] * (1 - expp[[m]]))) "在随机波动范围内（±3 SD）" else "超出 ±3 SD")
hdr <- c("| 对比 | 完整病例数 | ASA 4–5 人数（直接计数） | U29c 失败比例 | U29c 反推人数 | 直接计数与反推 | 按实际人数预期「未被抽到」的比例 (1 − k/n)^n（预期次数） | U29c「asa34-5｜未被抽到」实际次数 | 预期与实际 |",
         "|---|---|---|---|---|---|---|---|---|")
note <- c("", "说明：只读协变量（pop_VDB(FALSE)，函数内断言不含结局字段）与 v3-real-r1 的暴露汇总（M_VDB_cases.csv 的 art），不读任何结局。",
          "U29c 的「约 2 人」「约 1 人」由 bootstrap 失败比例按 e^−k 反推；这里是直接计数。预期次数 = 2,000 × (1 − k/n)^n；「预期与实际」以二项分布的 ±3 SD 判断。")
mk <- function(v) ifelse(v >= 1 & v <= 10, "<11", format(v, big.mark = ","))
writeLines(c("# U25c 第 1b 项：VitalDB 完整病例中 ASA 4–5 的人数（output_safe 版：计数 1–10 显示为 <11）", "", hdr, row("primary", mk), row("secondary", mk), note), file.path(OUT_DIR, "U25c_vdb_asa.md"), useBytes = TRUE)
dir.create(file.path("manuscript", "_supp_parts"), showWarnings = FALSE)
en <- c("| Contrast | Complete cases | ASA 4–5, n (direct count) | Inferred by U29c from the failure proportion (e^−k) | Agreement | Expected proportion of resamples without any ASA 4–5 case, (1 − k/n)^n | Observed in U29c (four-group model) |",
        "|---|---|---|---|---|---|---|",
        sprintf("| Primary (all complete cases) | %s | %d | about %d (279 / 2,000 = %.3f) | %s | %.3f (%s of 2,000) | %d of 2,000 |", format(n[["primary"]], big.mark = ","), k[["primary"]], infer[["primary"]], 279 / 2000,
                if (k[["primary"]] == infer[["primary"]]) "agrees" else "differs", expp[["primary"]], format(round(2000 * expp[["primary"]]), big.mark = ","), absent[["primary"]]),
        sprintf("| Secondary (arterial-line complete cases) | %s | %d | about %d (753 / 2,000 = %.3f) | %s | %.3f (%s of 2,000) | %d of 2,000 |", format(n[["secondary"]], big.mark = ","), k[["secondary"]], infer[["secondary"]], 753 / 2000,
                if (k[["secondary"]] == infer[["secondary"]]) "agrees" else "differs", expp[["secondary"]], format(round(2000 * expp[["secondary"]]), big.mark = ","), absent[["secondary"]]))
writeLines(c("**ASA physical status 4–5 among VitalDB complete cases (direct count from covariates; no outcome read; U25c).**", "", en), file.path("manuscript", "_supp_parts", "U25c_vdb_asa_exact.md"), useBytes = TRUE)
message(sprintf("ASA 4-5: primary %d / %d; secondary %d / %d; inferred 2 / 1", k[["primary"]], n[["primary"]], k[["secondary"]], n[["secondary"]]))
