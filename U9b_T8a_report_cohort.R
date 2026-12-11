# ============================================================
# T8a（v2.1）报告 1：全库有创队列（流程、按专科人数、术后住院 ≥1 天子集、与第一批对比）
# 只用暴露数据与协变量；「术后住院 ≥1 天」只作为子集筛选。MOVER 计数 <11 隐藏（有合计的一组用 hide_part 防相减）
# 输出：output_safe/U9b_T8a_cohort.md
# ============================================================
source("config.R"); source("U_moduleA_engine.R"); source("U9_tools.R"); source("U9b_lib.R"); source("U9b_lib_analysis.R")
CM <- load_full("MOVER"); CV <- load_full("VitalDB")
rd_txt <- function(f) if (file.exists(f)) readLines(f, encoding = "UTF-8") else "（尚未生成）"
flow_md <- function(f, mover) { if (!file.exists(f)) return("（尚未生成）"); d <- fread(f, encoding = "UTF-8")
  if (mover) d[, (names(d)[-1]) := lapply(.SD, function(x) vapply(x, n_safe, "", mover = TRUE)), .SDcols = names(d)[-1]] else d[, (names(d)[-1]) := lapply(.SD, function(x) format(x, big.mark = ",")), .SDcols = names(d)[-1]]
  mdt(d) }
spec_tab <- function(C) {
  if (is.null(C)) return("（该队列未完成）")
  d <- data.table(spec = C$spec, los = C$los)[, .(n = .N, n_los = sum(los)), by = spec][order(-n)]
  if (C$mover) { d[, 例数 := hide_part(n)]; d[, 术后住院至少1天 := hide_part(n_los)] } else { d[, 例数 := format(n, big.mark = ",")]; d[, 术后住院至少1天 := format(n_los, big.mark = ",")] }
  mdt(rbind(d[, .(专科 = spec, 例数, 术后住院至少1天)], data.table(专科 = "合计", 例数 = format(C$n, big.mark = ","), 术后住院至少1天 = format(sum(C$los), big.mark = ","))))
}
desc <- function(C, lab) { if (is.null(C)) return(NULL)
  q3 <- function(x, d = 0) { s <- quantile(x, c(.25, .5, .75), na.rm = TRUE); sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f)"), s[2], s[1], s[3]) }
  ref <- C$metrics[version == C$ref & phase == 0][match(C$ids, LOG_ID)]
  data.table(队列 = lab, 例数 = format(C$n, big.mark = ","), 年龄 = q3(C$cov$age), 模块A窗口分钟 = q3(C$win[match(C$ids, LOG_ID)]$win_min),
             参照观测分钟 = q3(ref$obs_min), 参照MAP65分钟 = q3(ref$min_below, 1), 参照至少15分钟 = pct_safe(sum(ref$min_below >= 15), C$n, C$mover)) }
first <- data.table(队列 = c("MOVER", "VitalDB"), 第一批 = c("320（消化道肿瘤切除，R0 分析队列中的有创来源手术）", "745（结直肠、胃、胰腺肿瘤切除主分析人群中的有创来源病例）"),
                    全库 = c(if (is.null(CM)) "未完成" else format(CM$n, big.mark = ","), if (is.null(CV)) "未完成" else format(CV$n, big.mark = ",")))
md <- c("# U9b T8a：全库有创队列（只用血压数据）", "",
  paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`U9b_T8a_report_cohort.R`；队列构建 `U9b_T8a_mover_extract.R`、`U9b_T8a_mover_cohort.R`、`U9b_T8a_mover_moduleA.R`、`U9b_T8a_vitaldb.R`"), "",
  "**性质**：U 模块真实结果已知后新增的事后分析（deviations.md 2026-10-12），只用血压暴露数据与协变量；没有读取或使用任何结局字段。「术后住院 ≥1 天」只用住院天数筛选子集，不作为结局分析（代码中有断言限制读取的字段）。MOVER 计数 <11 显示为「<11」或「隐藏」；VitalDB 流程计数报告实际数字。", "",
  "## 1. 纳入规则", "",
  "- **MOVER（EPIC 部分）**：逐个文件重新扫描全部 19 个 flowsheet；按 R0 规则（入/出手术室时间窗，缺失时用麻醉起止；伪差 20–200；直接 MAP 优先；延续 ≤15 分钟；有创读数 ≥10 则整台用有创；≥10 个读数且覆盖 ≥50% 为合格）；年龄 ≥18；同一 MRN 按入室时间保留第一台合格手术。",
  "- **VitalDB**：全部有 Solar8000/ART_MBP 通道的病例；按 U3 的方法补下载数值通道；麻醉时间窗；每分钟中位数版本上做同样的来源选择与质量标准；年龄 ≥18；同一 subjectid 保留 caseid 最小者（VitalDB 没有绝对日期）。",
  "- **模块 A**：冻结引擎与 U5 的构建代码；MOVER 参照 R1，VitalDB 参照 R-hi；D4 分箱值沿用原方案。", "",
  "## 2. 流程", "", "### MOVER", "", flow_md(file.path(U9_DIR, "U9b_T8a_mover_flow.csv"), TRUE), "", rd_txt(file.path(U9_DIR, "U9b_T8a_mover_moduleA.txt")), "",
  "### VitalDB", "", flow_md(file.path(U9_DIR, "U9b_T8a_vitaldb_flow.csv"), FALSE), "", rd_txt(file.path(U9_DIR, "U9b_T8a_vitaldb_moduleA.txt")), "",
  "说明：模块 A 窗口 = 时间窗内首个到末个有效有创读数；少数合格手术的有创读数不足以定义窗口，故模块 A 人数可能略少于队列人数。",
  sprintf("**分析人群**：可定义模块 A 窗口、且所有版本与起点都能算出暴露的患者。某版本某起点没有任何有效观测区间时（如窗口很短，D3 的 5 分钟窗口都达不到 80%% 观测），该版本的暴露无法计算（不是 0），这些患者不进入 T1/T2 与测量误差分析：MOVER %s 例（分析 %s 例），VitalDB %s 例（分析 %s 例）。第一批的 1,065 例全部满足这一条件。",
          if (is.null(CM)) "—" else n_safe(CM$n_incomplete, TRUE), if (is.null(CM)) "—" else format(CM$n, big.mark = ","),
          if (is.null(CV)) "—" else format(CV$n_incomplete, big.mark = ","), if (is.null(CV)) "—" else format(CV$n, big.mark = ",")), "",
  "## 3. 描述（中位数（IQR）；参照版本，各自观察时间）", "", mdt(rbind(desc(CM, "MOVER 全库"), desc(CV, "VitalDB 全库"))), "",
  "## 4. 按专科的人数（MOVER：手术名称关键词粗分类，**未经人工核对**；VitalDB：数据自带的 optype）", "",
  "### MOVER", "", spec_tab(CM), "", "### VitalDB", "", spec_tab(CV), "",
  "## 5. 与第一批的对比", "", mdt(first), "",
  "第一批与全库的重叠部分逐项核对见第 2 节（版本指标须与第一批 U5 已保存的完全相同）。")
writeLines(md, file.path(OUT_DIR, "U9b_T8a_cohort.md"))
message("完成：output_safe/U9b_T8a_cohort.md")
