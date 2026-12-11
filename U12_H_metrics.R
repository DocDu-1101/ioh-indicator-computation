# ============================================================
# U12 第 11 项：模块 H 的指标 H1–H8（方案 v2 第 3 稿 §2b.2；只用血压数据，不读取任何结局）
# A-MOVER（320）、A-VitalDB（738）：H1–H8（参照版本）；MOVER R0 队列（730）、VitalDB 主要人群（1,326）：H1–H5
# H6–H8 取自模块 F 的成分（U10_T5_lib.R::components_from_iv），pop_A() 中另用独立代码逐例复算并断言一致
# 报告：每个指标的中位数、IQR、为 0 的比例；指标之间的 Spearman 相关矩阵。为 0 的人数或其余人数 < 11 时比例隐藏（两个队列都）
# 输出：output_safe/U12_H_metrics.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U_vitaldb_prep.R"); source("R_exposure_engine.R"); source("U9_tools.R"); source("U9b_lib.R")
source("U10_outcome_guard.R"); source("U10_T5_lib.R"); source("U11_gamma.R"); source("U12_lib.R")
POP <- list(`A-MOVER` = list(d = pop_A("P1"), h = H_ALL), `A-VitalDB` = list(d = pop_A("P2"), h = H_ALL),
            `MOVER R0 队列` = list(d = pop_R0(), h = H_RES), `VitalDB 主要人群` = list(d = pop_VDB(), h = H_RES))
bnd <- vapply(POP[1:2], function(p) sum(unlist(attributes(p$d)[c("H6_boundary", "H7_boundary")])), numeric(1))
f2 <- function(x) formatC(x, format = "f", digits = 2)
DS <- rbindlist(lapply(names(POP), function(nm) { d <- POP[[nm]]$d; n <- nrow(d)
  rbindlist(lapply(POP[[nm]]$h, function(h) { x <- d[[h]]; k <- sum(x == 0); q <- quantile(x, c(.25, .5, .75), names = FALSE)
    data.table(人群 = nm, n = n, 指标 = h, 名称 = H_LAB[[h]], 中位数 = f2(q[2]), IQR = sprintf("%s–%s", f2(q[1]), f2(q[3])), IQR宽度 = f2(q[3] - q[1]),
               为0的比例 = if (k < MIN_CELL || n - k < MIN_CELL) "隐藏（<11）" else sprintf("%.1f%%", 100 * k / n)) })) }))
SP <- lapply(names(POP), function(nm) { d <- POP[[nm]]$d; h <- POP[[nm]]$h
  r <- cor(as.matrix(d[, h, with = FALSE]), method = "spearman"); x <- as.data.table(formatC(r, format = "f", digits = 2)); x[, 指标 := h]; setcolorder(x, "指标"); x })
names(SP) <- names(POP)
md <- c("# U12 模块 H 的指标：分布与相关（只用血压数据，不读取任何结局）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U12_H_metrics.R`（函数在 `U12_lib.R`）"), "",
  "指标定义（方案第 3 稿 §2b.2），均由参照版本按 R0 的伪差与延续规则计算：", "",
  mdt(data.table(代码 = names(H_LAB), 指标 = unname(H_LAB), 人群 = c(rep("全部四个人群", 5), rep("只在模块 A 人群（需要连续动脉数据）", 3)))), "",
  "- 模块 A 人群：H1–H4、H6–H8 取自模块 F 的成分（`components_from_iv`）；H5 由参照区间直接计算（MAP < 55 的分钟）。H6–H8 另用独立代码（不经 `ref_episodes`）逐例复算，全部一致。",
  sprintf("- 发作长度恰在 3 或 10 分钟阈值上（两种求和顺序可能归到阈值两侧，差 < 1e-9 分钟）的患者：A-MOVER %s，A-VitalDB %s；核对按阈值 ± 1e-9 的上下界进行，模块 H 使用模块 F 成分的取值。",
          if (bnd[1] == 0) "0" else "<11", if (bnd[2] == 0) "0" else "<11"),
  "- MOVER R0 队列与 VitalDB 主要人群：H1、H4、H5 为 R0 暴露窗（MOVER）或麻醉时间窗（VitalDB）的累计 MAP<65 分钟、AUC65、累计 MAP<55 分钟，H2、H3 由 H1 计算。", "",
  "## 1. 分布", "", mdt(DS), "",
  "IQR 宽度为 0 的指标无法按 IQR 标准化（§2b.2）；模块 H 代码中改为每 10 个单位并标记，见 U12_待决定.md。", "",
  "## 2. Spearman 相关矩阵", "")
for (nm in names(SP)) md <- c(md, paste0("### ", nm, "（", nrow(POP[[nm]]$d), " 人）"), "", mdt(SP[[nm]]), "")
writeLines(md, file.path(OUT_DIR, "U12_H_metrics.md")); message("完成：output_safe/U12_H_metrics.md")
