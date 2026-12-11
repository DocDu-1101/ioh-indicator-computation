# ============================================================
# U29d 第 0 项：Figure 1–4 → manuscript/figures_v4/（PNG 300 dpi；PDF 嵌入字体；TIFF 500 dpi LZW）。作图改为读 output_safe/vitaldb_flow_primary.csv
#   读入 R/U25b_figures.R（不改），先做 U29d 的替换（VitalDB 流程表改读英文 CSV：读表的一行、Figure 1 的 5 个匹配词、来源说明），再做 U25d 的输出设备替换
#   （u25d_fig_src，见 R/U25d_figures.R），然后执行。u29d_fig_src() 供 R/U29d_v8d_check.R 复用。运行：Rscript R/U29d_figures.R
# ============================================================
u29d_fig_src <- function(src) {
  r1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
  src <- r1(src, 'vr <- md_table("output_safe/U3_vitaldb_cohort.md", "### 主分析人群（结直肠 + 胃 + 胰腺）")',
            'vr <- rd("output_safe/vitaldb_flow_primary.csv")[, .(step, excluded = "", remaining = format(remaining, big.mark = ","))]')
  for (p in list(c('pick(vr, "^VitalDB 全部病例", 3)', 'pick(vr, "^All VitalDB cases", 3)'), c('pick(vr, "^opname", 3)', 'pick(vr, "^Operation name on the inclusion whitelist", 3)'),
                 c('pick(vr, "^术式组", 3)', 'pick(vr, "^Procedure group colorectal", 3)'), c('pick(vr, "^排除在本队列中有", 3)', 'pick(vr, "^Excluding patients with two or more operations", 3)'),
                 c('pick(vr, "^麻醉时间窗内血压合格", 3)', 'pick(vr, "^Adequate blood pressure", 3)'))) src <- r1(src, p[1], p[2])
  r1(src, 'output_safe/U3_vitaldb_cohort.md「主分析人群（结直肠 + 胃 + 胰腺）」表', 'output_safe/vitaldb_flow_primary.csv（VitalDB 主分析人群的流程表；U29d 由 U3_vitaldb_cohort.md 中的同一张表生成）') }
if (!exists("U29D_FIG_NO_RUN")) { U25D_FIG_NO_RUN <- TRUE; source("R/U25d_figures.R"); rm(U25D_FIG_NO_RUN)
  eval(parse(text = u25d_fig_src(u29d_fig_src(readLines("R/U25b_figures.R", encoding = "UTF-8", warn = FALSE))), encoding = "UTF-8")) }
