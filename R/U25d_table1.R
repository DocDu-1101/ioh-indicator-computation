# ============================================================
# U25d 第 2 项：Table 1 → manuscript/tables_v4/Table1.md、Table1.csv。读入 R/U25c_table1.R（不改），只在脚注中加一句性别的来源
#   （MOVER 与 VitalDB 中记录的性别字段），其余原样执行。u25d_t1_src() 供 R/U25d_v8d_check.R 复用同一替换。运行：Rscript R/U25d_table1.R
# ============================================================
u25d_t1_src <- function() {
  src <- readLines("R/U25c_table1.R", encoding = "UTF-8", warn = FALSE)
  a <- '  "Hypertension and diabetes: coded from diagnoses in MOVER,'; i <- grep(a, src, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a)
  src[i] <- sub(a, paste0('  "Sex: as recorded in each database (the SEX field of the MOVER patient information; the sex field of the VitalDB clinical data).",\n', a), src[i], fixed = TRUE); src }
if (!exists("U25D_T1_NO_RUN")) eval(parse(text = u25d_t1_src(), encoding = "UTF-8"))
