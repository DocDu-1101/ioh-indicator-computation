# ============================================================
# U38a 第 15 项：V8h（v8b → v8c）→ output_safe/U38_v8h_check.md（99_verify 的 V38h 读这个文件）
#   v8 → v8b 已由 U37 的 V8h 证明（output_safe/U37_v8h_check.md，仍然有效）。这里证明 v8b → v8c：
#   1. v8b 核心补充材料与在线档案的每一行（空行除外），按 R/U38_spelling2.R 的拼写规则换算、再按 R/U38_supplement.R 记录的逐处修改换算之后，逐字出现在 v8c 的同一文件中；
#      例外只有导读（页码重新测得）——全部列出
#   2. v8c 中新加的行：以「[Note added in draft v8c:」开头的注、S6.3 一节、其余新写的文字（Module K 一段、S2.7 两条、S11.1 的推算表与对照表、tag 行、档案开头一句），分别计数列出；
#      不属于这些的新行一律算失败
#   运行：Rscript --vanilla R/U38_v8h_check.R
# ============================================================
source("R/U38_spelling2.R")
rd <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE); md5 <- function(f) unname(tools::md5sum(f))
MS <- "manuscript"; FB <- file.path(MS, "supplement_v8b.md"); FBA <- file.path(MS, "online_archive_v8b.md"); FC <- file.path(MS, "supplement_v8c.md"); FCA <- file.path(MS, "online_archive_v8c.md")
stopifnot(system2("git", c("diff", "--quiet", "ms-draft-v8b-pre", "--", FB, FBA)) == 0)
B <- rd(FB); BA <- rd(FBA); C <- rd(FC); CA <- rd(FCA); REC <- readRDS(file.path(MS, "_v8c_build", "U38_supp_record.rds"))
Bs <- us_apply2(B)$x; BAs <- us_apply2(BA, "## A10. Licence texts as read on 24 October 2026")$x
ED <- REC$EDITS; map <- function(v) { for (k in seq_len(nrow(ED))) v[v == ED$old[k]] <- ED$new[k]; v }
Bm <- map(Bs); BAm <- map(BAs)
g0 <- which(B == "## Guide to the Supplementary Material"); g1 <- which(grepl("^## S1[.] ", B)); GUIDE <- B[g0:(g1 - 1)]
RES <- list(); ok <- function(id, what, pass, detail) RES[[length(RES) + 1]] <<- data.frame(id = id, what = what, res = if (pass) "PASS" else "FAIL", detail = detail, stringsAsFactors = FALSE)
nzB <- which(nzchar(Bm)); missB <- nzB[!(Bm[nzB] %in% C)]; allowB <- missB[B[missB] %in% GUIDE]
ok("V38h.1", "v8b 核心补充材料的每一行（拼写与逐处修改换算后）逐字出现在 v8c 中；例外只有导读（页码重新测得）", length(setdiff(missB, allowB)) == 0,
   sprintf("非空行 %d 行；找不到 %d 行，都在导读中：%d 行%s", length(nzB), length(missB), length(allowB), if (length(setdiff(missB, allowB))) paste0("；其他：", paste(substr(Bm[setdiff(missB, allowB)], 1, 80), collapse = " ｜ ")) else ""))
nzA <- which(nzchar(BAm)); missA <- nzA[!(BAm[nzA] %in% CA)]
ok("V38h.2", "v8b 在线档案（含 A12）的每一行（拼写与逐处修改换算后）逐字出现在 v8c 中", length(missA) == 0, sprintf("非空行 %d 行；找不到 %d 行%s", length(nzA), length(missA), if (length(missA)) paste0("：", paste(substr(BAm[missA], 1, 80), collapse = " ｜ ")) else ""))
# 新加的行
NC <- REC$NEWC; cn <- C[nzchar(C) & !(C %in% Bm)]
cls <- function(l) if (startsWith(l, "[Note added in draft v8c:")) "注" else if (l %in% NC$s63) "S6.3" else if (l %in% NC$guide) "导读" else if (l %in% unlist(NC[c("moduleK", "dev_u29b", "dev_u25d", "note_deriv", "note_compare")])) "其他新写的文字" else if (l %in% ED$new) "逐处修改" else "未登记"
cc <- vapply(cn, cls, ""); tb <- table(factor(cc, levels = c("注", "S6.3", "其他新写的文字", "导读", "逐处修改", "未登记")))
ok("V38h.3", "v8c 核心补充材料中新加的行，只有「[Note added in draft v8c:」开头的注、S6.3、其他登记过的新写文字、导读与逐处修改", tb[["未登记"]] == 0,
   paste(sprintf("%s %d 行", names(tb), tb), collapse = "；"))
an <- CA[nzchar(CA) & !(CA %in% BAm)]; NA_ <- unlist(REC$NEWA); ca <- ifelse(startsWith(an, "[Note added in draft v8c:"), "注", ifelse(an %in% NA_, "其他新写的文字", ifelse(an %in% ED$new, "逐处修改", "未登记")))
ta <- table(factor(ca, levels = c("注", "其他新写的文字", "逐处修改", "未登记")))
ok("V38h.4", "v8c 在线档案中新加的行，只有注（A3 开头）、新的 tag 行与开头一句、逐处修改", ta[["未登记"]] == 0, paste(sprintf("%s %d 行", names(ta), ta), collapse = "；"))
NOTES <- c(C[startsWith(C, "[Note added in draft v8c:")], CA[startsWith(CA, "[Note added in draft v8c:")])
R <- do.call(rbind, RES); pass <- all(R$res == "PASS")
L <- c("# U38a：V8h（v8b → v8c）完整性检查（R/U38_v8h_check.R 自动生成）", "", sprintf("生成时间：%s。v8 → v8b 见 output_safe/U37_v8h_check.md（仍然有效）。", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
       "| 项 | 检查 | 结果 | 说明 |", "|---|---|---|---|", sprintf("| %s | %s | %s | %s |", R$id, R$what, R$res, gsub("\\|", "/", R$detail)), "",
       sprintf("## 以「[Note added in draft v8c:」开头的注（%d 行）", length(NOTES)), "", paste0("- ", substr(NOTES, 1, 220)), "",
       sprintf("## 逐处修改（%d 处，R/U38_supplement.R 记录）", nrow(ED)), "", sprintf("- %s：「%s」→「%s」", ED$where, substr(ED$old, 1, 120), substr(ED$new, 1, 120)), "",
       sprintf("合计：%d 项；PASS %d；FAIL %d", nrow(R), sum(R$res == "PASS"), sum(R$res == "FAIL")), "", sprintf("结论：%s", if (pass) "PASS" else "FAIL"), "",
       "被核对文件：", sprintf("MD5 %s %s", md5(c(FB, FC, FCA)), c(FB, FC, FCA)))
writeLines(L, file.path("output_safe", "U38_v8h_check.md"), useBytes = TRUE)
cat(sprintf("V38h: %d checks; FAIL %d\n", nrow(R), sum(R$res == "FAIL")))
