# ============================================================
# U25a：精确数值表（供 99_verify V8／V8b 查找；只有汇总数）。直接由 derived_local/U25a_exact_counts_run1.rds（R/U25a_exact_counts.R；两次运行相同）写出，
#   不读稿件。格式与稿件中的写法相同：计数、计数 (百分比)、事件/台数
# 输出：manuscript/U25a_exact_counts_values.md（不放进 output_safe）
# ============================================================
suppressPackageStartupMessages(library(data.table))
V <- readRDS(file.path("derived_local", "U25a_exact_counts_run1.rds")); stopifnot(identical(V, readRDS(file.path("derived_local", "U25a_exact_counts_run2.rds"))))
pct <- function(x, n) sprintf("%s (%.1f%%)", format(x, big.mark = ",", trim = TRUE), 100 * x / n)
M <- V$S17a; L <- character()
for (i in seq_len(nrow(M))) L <- c(L, sprintf("- S17a %s：%s", rownames(M)[i], paste(vapply(1:3, function(j) pct(M[i, j], sum(M[i, ])), ""), collapse = "；")))
L <- c(L, V$S17b[, sprintf("- S17b %s：%d；%d；%s；%s", drug, bol_s, inf_s, format(bol_r, big.mark = ","), format(inf_r, big.mark = ","))],
       sprintf("- S17 数据质量：无剂量单位的记录 %d；只按名称判为输注的手术 %d", V$S17_nounit, V$S17_nameonly), sprintf("- S18c 院内死亡（删失）%d", V$S18c_deaths))
for (k in names(V$S18d)) L <- c(L, sprintf("- S18d %s：%s", k, paste(V$S18d[[k]], collapse = "；")))
L <- c(L, V$S18g[, sprintf("- S18g %s %s：n %d；>30 分钟 %s", grp, lev, n, pct(gt30, n))],
       sprintf("- S19a MOVER AKI ≥2 期 %d", V$S19a$ev2), V$S19a$grp[, sprintf("- S19a MOVER %s：%s", g, pct(ev, n))],
       V$S19a$cmp[, sprintf("- S19a MOVER %s：无基线 %s；有基线无术后 %s", set, pct(nobase, n), pct(nopost, n))],
       sprintf("- S19a A-MOVER AKI %d", V$S19a_A$ev), V$S19a_A$full[, sprintf("- S19a A-MOVER 全分辨率 %s：%d/%d", g, ev, n)], V$S19a_A$d3[, sprintf("- S19a A-MOVER 5 分钟中位 %s：%d/%d", g, ev, n)],
       sprintf("- S19d 组成：死亡 %d；再次手术 %d；AKI ≥2 期 %d；非回家出院 %d；任一 %d", V$S19d[["death"]], V$S19d[["reop"]], V$S19d[["aki2"]], V$S19d[["nonhome"]], V$S19d[["any"]]),
       sprintf("- S20b 肝胆组台数 %d", V$S20b_hepatobiliary$n),
       sprintf("- 正文：术中输血记录 %d 台；无同器官肿瘤诊断的其他手术 %d 台", V$ms_transfusion, V$ms_other_nomatch),
       sprintf("- 事实核对：恰好 15 分钟 %d 人；Hospice Home %d 人", V$exact15, sum(V$nonhome_diff$N)),
       V$bloss[, sprintf("- 出血记录：%s：%d 台", 定义, 台数)])
writeLines(c("# U25a 精确数值表（由 derived_local/U25a_exact_counts_run1.rds 直接写出；只有汇总数）", "",
             paste0("生成时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "　　脚本：`R/U25a_values.R`。用途：99_verify V8／V8b 的查找来源（同 U19_counts.txt 的做法）。"), "", L),
           file.path("manuscript", "U25a_exact_counts_values.md"), useBytes = TRUE)
cat("完成：", length(L), "行\n")
