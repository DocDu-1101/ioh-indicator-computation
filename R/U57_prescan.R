# ============================================================
# U57（夜间任务 11-04 补充 01 的 J9）：公开代码包 r5 打 tag 之前的预扫描。读入 R/U45_prescan.R（不改），只换：
#   比较的基础 u38-release-r3 → u45-release-r4（r5 相对 r4 新增或改动的文件）；报告名 U45_prescan.md → U57_prescan.md；标题与结论中的 r4 / u45-release-r4 → r5 / u57-release-r5
#   扫描函数与判断照旧（R/U25c_release_scan.R；标识符取值只在内存中比对，来源是 MOVER patient_information 的 LOG_ID 与 MRN，不用 EPIC_MRN_PAT_ID.csv）
#   运行：Rscript R/U57_prescan.R（在全部改动提交之后）→ output_safe/U57_prescan.md
# ============================================================
z <- readLines("R/U45_prescan.R", encoding = "UTF-8", warn = FALSE); code <- !startsWith(z, "#")
SW <- c('"u38-release-r3", "HEAD"' = '"u45-release-r4", "HEAD"', "U45_prescan.md" = "U57_prescan.md", "U45：公开代码包 r4 打 tag 之前的预扫描" = "U57：公开代码包 r5 打 tag 之前的预扫描",
  "脚本 `R/U45_prescan.R`" = "脚本 `R/U57_prescan.R`（包装 `R/U45_prescan.R`）", "相对 `u38-release-r3`（公开代码包 r3）" = "相对 `u45-release-r4`（公开代码包 r4）",
  "可以打 tag `u45-release-r4`；打 tag 后由 `R/U45_release_draft.R`" = "可以打 tag `u57-release-r5`；打 tag 后由 `R/U57_release_draft.R`", '"u45_prescan_"' = '"u57_prescan_"')
for (s in names(SW)) { n <- sum(lengths(regmatches(z[code], gregexpr(s, z[code], fixed = TRUE)))); stopifnot(n >= 1); z[code] <- gsub(s, SW[[s]], z[code], fixed = TRUE) }
stopifnot(!any(grepl("EPIC_MRN_PAT_ID", readLines("R/U25c_release_scan.R", encoding = "UTF-8", warn = FALSE)[!startsWith(readLines("R/U25c_release_scan.R", encoding = "UTF-8", warn = FALSE), "#")], fixed = TRUE)))
eval(parse(text = z, encoding = "UTF-8"))
