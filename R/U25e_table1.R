# ============================================================
# U25e 第 3 项：Table 1（稿件 v5）→ manuscript/tables_v5/Table1.md、Table1.csv；细分手术组 → manuscript/_supp_parts/U25e_S8_groups.md（补充材料 S8.9）
#   读入 U25d 的 Table 1 源码（u25d_t1_src()：R/U25c_table1.R + U25d 的性别脚注；两个原脚本都不改），再做三处替换：
#     1. 三个队列的细分手术组区块 → 宽组：确认队列 gastrointestinal / urological / hysterectomy / exenteration, cytoreduction or HIPEC；
#        发现队列与 VitalDB 全部为 gastrointestinal；三个队列都列出其中的 colorectal
#     2. 脚注「Procedure groups are those of each cohort's own analysis…」改为引用补充材料 S8（细分组移到 S8.9）
#     3. 输出目录 tables_v4 → tables_v5；另把细分组（与 v4 Table 1 的细分组各行逐字相同）写成 S8.9 的表
#   其余各行与脚注不变。u25e_t1_src() 供 R/U25e_v8d_check.R 复用同一替换。运行：Rscript R/U25e_table1.R
# ============================================================
u25e_t1_src <- function(od = 'file.path("manuscript", "tables_v5")') {
  U25D_T1_NO_RUN <- TRUE; source("R/U25d_table1.R", local = TRUE); src <- u25d_t1_src()
  r1 <- function(x, a, b) { i <- grep(a, x, fixed = TRUE); if (length(i) != 1) stop("定位不唯一：", a); x[i] <- sub(a, b, x[i], fixed = TRUE); x }
  a <- grep('  row("Procedure group, confirmation cohort", "", DASH, DASH),', src, fixed = TRUE); b <- grep('  rbindlist(lapply(names(EN_V), function(g) row(paste0("  ", EN_V[[g]]), DASH, DASH, cnt(V, bquote(grp == .(g)))))),', src, fixed = TRUE)
  stopifnot(length(a) == 1, length(b) == 1, b - a == 5)
  broad <- c('  row("Procedure group", "", "", ""),',
             '  row("  Gastrointestinal", cnt(C, quote(g8 %in% c("结直肠", "上消化道", "肝胆胰"))), cnt(R0, quote(!is.na(LOG_ID))), cnt(V, quote(!is.na(LOG_ID)))),',
             '  row("  Colorectal (part of gastrointestinal)", cnt(C, quote(g8 == "结直肠")), cnt(R0, quote(as.character(proc) == "结直肠")), cnt(V, quote(grp == "结直肠"))),',
             '  row("  Urological", cnt(C, quote(g8 %in% c("膀胱切除", "肾或肾输尿管切除", "前列腺切除"))), DASH, DASH),',
             '  row("  Hysterectomy", cnt(C, quote(g8 == "子宫切除")), DASH, DASH),',
             '  row("  Exenteration, cytoreduction or HIPEC", cnt(C, quote(g8 == "廓清/减灭/HIPEC")), DASH, DASH),')
  detail <- src[a:b]; detail[length(detail)] <- sub("[)],$", ")", detail[length(detail)])                      # 细分组区块原样保留，供 S8.9
  src <- c(src[seq_len(a - 1)], broad, src[(b + 1):length(src)])
  src <- r1(src, '"Procedure groups are those of each cohort\'s own analysis: eight groups in the confirmation cohort, five in the discovery cohort and three in VitalDB.",',
            '"Procedure groups are shown as broad groups; the detailed groups of each cohort\'s own analysis (eight in the confirmation cohort, five in the discovery cohort and three in VitalDB) are given in Supplementary Material S8.",')
  src <- r1(src, 'od <- file.path("manuscript", "tables_v4")', paste0("od <- ", od))
  src <- r1(src, 'message("Table 1 written: "', paste0('TD <- rbind(', paste(detail, collapse = "\n"), ')\n',
    'stopifnot(all(as.numeric(gsub("[ ,].*$", "", c(TD[[2]][TD[[2]] != DASH & nzchar(TD[[2]])]))) > 0))\n',
    'gs <- c("**Table S8.9a.** Detailed procedure groups of each cohort\'s own analysis (the groups used in the adjusted models). Values are n (%); percentages use all patients of the cohort. — not applicable in that cohort.", "",\n',
    '  paste0("| ", paste(c("Procedure group", names(TD)[-1]), collapse = " | "), " |"), paste0("|", strrep("---|", ncol(TD))), apply(as.matrix(TD), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))\n',
    'if (identical(od, file.path("manuscript", "tables_v5"))) writeLines(gs, file.path("manuscript", "_supp_parts", "U25e_S8_groups.md"), useBytes = TRUE)\n',
    'fwrite(TD, file.path(od, "TableS8_9a_groups.csv"))\n',
    'message("Table 1 written: "'))
  src }
if (!exists("U25E_T1_NO_RUN")) eval(parse(text = u25e_t1_src(), encoding = "UTF-8"))
